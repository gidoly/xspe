/* dx12video.c - live Direct3D 12 Video H.264 decode test bit-exact against pure-Lisp H.264 (zero FFmpeg).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Verifies:
 *  1. Unsupported/unimplemented codecs cleanly return CTIL_MEDIA_UNBUILT.
 *  2. Zero-copy GPU-resident mode: decoding without readback leaves media.gpu_tex != NULL,
 *     media.plane[0] == NULL, and media.copies[CTIL_MEDIA_COPY_READBACK] == 0.
 *  3. Bit-exact (0 byte diffs) Y, Cb, Cr match vs XSPE_MEDIA_HOST=lisp (lowered pure-Lisp H.264) across
 *     all 12 H.264 streams in tests/media/data/mfx/.
 *
 * Exits 77 (CTest SKIP) when no D3D12 Video H.264 hardware adapter is available.
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define COBJMACROS
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <d3d12.h>
#include <d3d12sdklayers.h>
#include <d3d12video.h>

#include "h264lisp.h"
#include "mfmt.h"
#include "unix.h"
#include "../media/media.h"

int32_t CTIL_N(meddx12_readback)(uint32_t h);
void CTIL_N(meddx12_set_device)(void *d3d12_device);
int CTIL_N(meddx12_support_ok)(uint32_t support_flags, uint32_t decode_tier, uint32_t cfg_flags);

static const GUID test_IID_ID3D12Debug =
	{0x344488b7, 0x6846, 0x474b, {0xb9, 0x89, 0xf0, 0x27, 0x44, 0x82, 0x45, 0xe0}};
static const GUID test_IID_ID3D12Device =
	{0x189819f1, 0x1db6, 0x4b57, {0xbe, 0x54, 0x18, 0x21, 0x33, 0x9b, 0x85, 0xf7}};
static const GUID test_IID_ID3D12InfoQueue =
	{0x0742a90b, 0xc387, 0x483f, {0xb9, 0x46, 0x30, 0xa7, 0xe4, 0xe6, 0x14, 0x58}};

typedef HRESULT (WINAPI *test_d3d12_get_dbg_fn)(REFIID, void **);
typedef HRESULT (WINAPI *test_d3d12_create_dev_fn)(IUnknown *, D3D_FEATURE_LEVEL, REFIID, void **);

static const char *const streams[] = {
	"i_cavlc.h264", "i_cabac.h264", "p_cavlc.h264", "p_cabac.h264", "b_cabac.h264", "b_tempo.h264",
	"odd_98.h264", "odd_250.h264", "cqm.h264", "cqm_own.h264", "slices.h264", "hd720.h264",
};

#define MAX_FRAMES 64
#define MAX_AUS    256
#define MAX_Y_SIZE (1920u * 1088u)
#define MAX_C_SIZE (960u * 544u)

struct ref_frame {
	uint32_t w, h;
	uint8_t *y, *u, *v;
};

static struct ref_frame g_ref[MAX_FRAMES];
static int g_nref = 0;

static uint8_t *g_stream = NULL;
static uint32_t g_au_off[MAX_AUS], g_au_len[MAX_AUS];
static int g_nau = 0, g_cur_au = 0;

static uint8_t g_got_y[MAX_Y_SIZE];
static uint8_t g_got_u[MAX_C_SIZE];
static uint8_t g_got_v[MAX_C_SIZE];

int32_t H264L_N(host_h264_next_au)(void)
{
	if (g_cur_au >= g_nau)
		return 0;
	return (int32_t)g_au_len[g_cur_au++];
}

uint32_t H264L_N(host_h264_get_byte)(uint32_t idx)
{
	int a = g_cur_au - 1;
	if (a < 0 || idx >= g_au_len[a])
		return 0;
	return g_stream[g_au_off[a] + idx];
}

void H264L_N(host_h264_put_y)(uint32_t idx, uint32_t v)
{
	if (idx < MAX_Y_SIZE)
		g_got_y[idx] = (uint8_t)v;
}

void H264L_N(host_h264_put_u)(uint32_t idx, uint32_t v)
{
	if (idx < MAX_C_SIZE)
		g_got_u[idx] = (uint8_t)v;
}

void H264L_N(host_h264_put_v)(uint32_t idx, uint32_t v)
{
	if (idx < MAX_C_SIZE)
		g_got_v[idx] = (uint8_t)v;
}

int32_t H264L_N(host_h264_check_frame)(uint32_t w, uint32_t h, uint32_t pad)
{
	uint32_t cw = (w + 1u) >> 1, ch = (h + 1u) >> 1;
	struct ref_frame *rf;
	(void)pad;
	if (g_nref >= MAX_FRAMES)
		return -1;
	rf = &g_ref[g_nref++];
	rf->w = w;
	rf->h = h;
	rf->y = (uint8_t *)malloc((size_t)w * h);
	rf->u = (uint8_t *)malloc((size_t)cw * ch);
	rf->v = (uint8_t *)malloc((size_t)cw * ch);
	if (!rf->y || !rf->u || !rf->v)
		return -1;
	memcpy(rf->y, g_got_y, (size_t)w * h);
	memcpy(rf->u, g_got_u, (size_t)cw * ch);
	memcpy(rf->v, g_got_v, (size_t)cw * ch);
	return 0;
}

static void free_refs(void)
{
	int i;
	for (i = 0; i < g_nref; i++) {
		free(g_ref[i].y);
		free(g_ref[i].u);
		free(g_ref[i].v);
	}
	g_nref = 0;
}

static int split_aus(const uint8_t *p, uint32_t n)
{
	uint32_t at = 0, unit = 0, len = 0, start = 0;
	int count = 0, slice = 0;
	while (mfmt_h264_annexb_next(p, n, &at, &unit, &len)) {
		int type = p[unit] & 31, first_mb0 = len > 1 && (p[unit + 1] & 0x80);
		uint32_t prefix = unit >= 4 && p[unit - 4] == 0 ? unit - 4 : unit - 3;
		int vcl = type == 1 || type == 5;
		if (slice && ((type >= 6 && type <= 9) || (vcl && first_mb0))) {
			if (count < MAX_AUS) {
				g_au_off[count] = start;
				g_au_len[count] = prefix - start;
			}
			count++;
			start = prefix;
			slice = 0;
		}
		slice |= vcl;
	}
	if (slice) {
		if (count < MAX_AUS) {
			g_au_off[count] = start;
			g_au_len[count] = n - start;
		}
		count++;
	}
	return count;
}

static uint8_t *read_all(const char *dir, const char *name, uint32_t *out_n)
{
	char path[1024];
	FILE *fp;
	long sz;
	uint8_t *buf;
	snprintf(path, sizeof path, "%s/%s", dir, name);
	fp = fopen(path, "rb");
	if (!fp)
		return NULL;
	fseek(fp, 0, SEEK_END);
	sz = ftell(fp);
	fseek(fp, 0, SEEK_SET);
	buf = (uint8_t *)malloc((size_t)sz + 64u);
	if (!buf || fread(buf, 1, (size_t)sz, fp) != (size_t)sz) {
		free(buf);
		fclose(fp);
		return NULL;
	}
	memset(buf + sz, 0, 64u);
	fclose(fp);
	*out_n = (uint32_t)sz;
	return buf;
}

static int compare_nv12_frame(uint32_t h, int fidx, const char *name)
{
	const struct ctil_media_state *ms = &CTIL_N(media);
	const struct ref_frame *rf;
	uint32_t x, y, cw, ch, diffs = 0;

	if (fidx >= g_nref) {
		fprintf(stderr, "dx12video: %s extra frame %d (lisp had %d)\n", name, fidx, g_nref);
		return -1;
	}
	rf = &g_ref[fidx];
	if (CTIL_N(meddx12_readback)(h) < 0) {
		fprintf(stderr, "dx12video: %s frame %d readback failed\n", name, fidx);
		return -1;
	}
	if (ms->width[h] != rf->w || ms->height[h] != rf->h || ms->layout[h] != CTIL_ML_NV12) {
		fprintf(stderr, "dx12video: %s frame %d dim/layout mismatch (%ux%u vs %ux%u)\n",
			name, fidx, ms->width[h], ms->height[h], rf->w, rf->h);
		return -1;
	}
	{
		uint32_t yd = 0, ud = 0, vd = 0;
		for (y = 0; y < rf->h; y++) {
			const uint8_t *py = ms->plane[0][h] + (size_t)y * (size_t)ms->pitch[0][h];
			const uint8_t *ry = rf->y + (size_t)y * rf->w;
			for (x = 0; x < rf->w; x++)
				if (py[x] != ry[x]) {
					if (yd < 3)
						fprintf(stderr, "  Y[%u,%u] got=%u want=%u\n", x, y, py[x], ry[x]);
					yd++;
				}
		}
		cw = (rf->w + 1u) >> 1;
		ch = (rf->h + 1u) >> 1;
		for (y = 0; y < ch; y++) {
			const uint8_t *puv = ms->plane[1][h] + (size_t)y * (size_t)ms->pitch[1][h];
			const uint8_t *ru = rf->u + (size_t)y * cw;
			const uint8_t *rv = rf->v + (size_t)y * cw;
			for (x = 0; x < cw; x++) {
				if (puv[2 * x] != ru[x]) {
					if (ud < 3)
						fprintf(stderr, "  U[%u,%u] got=%u want=%u\n", x, y, puv[2 * x], ru[x]);
					ud++;
				}
				if (puv[2 * x + 1] != rv[x]) {
					if (vd < 3)
						fprintf(stderr, "  V[%u,%u] got=%u want=%u\n", x, y, puv[2 * x + 1], rv[x]);
					vd++;
				}
			}
		}
		diffs = yd + ud + vd;
		if (diffs) {
			fprintf(stderr, "dx12video: %s frame %d diffs Y=%u U=%u V=%u (pitchY=%d pitchUV=%d)\n",
				name, fidx, yd, ud, vd, ms->pitch[0][h], ms->pitch[1][h]);
			return -1;
		}
	}
	return 0;
}

static int stage_and_decode(uint32_t h, const uint8_t *au, uint32_t len)
{
	uint8_t *dst = CTIL_N(mediab_room)(h, len);
	if (!dst)
		return CTIL_MEDIA_INVALID;
	memcpy(dst, au, len);
	memset(dst + len, 0, CTIL_MEDIA_PAD);
	return CTIL_N(host_media_decode)(h, len);
}

int main(int argc, char **argv)
{
	const char *dir = ".";
	int want_debug = 0;
	int ai;
	HMODULE dbg_dll = NULL;
	ID3D12Device *dbg_dev = NULL;
	ID3D12InfoQueue *dbg_iq = NULL;
	int32_t probe;
	size_t si;
	int total_frames = 0;

	for (ai = 1; ai < argc; ai++) {
		if (!strcmp(argv[ai], "--d3d12-debug"))
			want_debug = 1;
		else
			dir = argv[ai];
	}

	/* 0. Optional D3D12 Debug Layer (pass --d3d12-debug to verify 0 errors/warnings). */
	if (want_debug) {
		test_d3d12_get_dbg_fn get_dbg;
		test_d3d12_create_dev_fn create_dev;
		ID3D12Debug *dbg = NULL;
		dbg_dll = LoadLibraryA("d3d12.dll");
		if (dbg_dll) {
			get_dbg = (test_d3d12_get_dbg_fn)(void *)GetProcAddress(dbg_dll, "D3D12GetDebugInterface");
			create_dev = (test_d3d12_create_dev_fn)(void *)GetProcAddress(dbg_dll, "D3D12CreateDevice");
			if (get_dbg && SUCCEEDED(get_dbg(&test_IID_ID3D12Debug, (void **)&dbg)) && dbg) {
				ID3D12Debug_EnableDebugLayer(dbg);
				ID3D12Debug_Release(dbg);
			}
			if (create_dev && SUCCEEDED(create_dev(NULL, D3D_FEATURE_LEVEL_11_0,
							       &test_IID_ID3D12Device, (void **)&dbg_dev)) && dbg_dev) {
				(void)ID3D12Device_QueryInterface(dbg_dev, &test_IID_ID3D12InfoQueue, (void **)&dbg_iq);
				CTIL_N(meddx12_set_device)(dbg_dev);
			}
		}
		printf("  D3D12 Debug Layer enabled (info_queue=%s)\n", dbg_iq ? "active" : "unavailable");
	}

	/* 0b. Deterministic capability gate checks (Tier 1 & REFERENCE_ONLY_ALLOCATIONS_REQUIRED). */
	if (CTIL_N(meddx12_support_ok)(D3D12_VIDEO_DECODE_SUPPORT_FLAG_SUPPORTED,
				       D3D12_VIDEO_DECODE_TIER_1,
				       D3D12_VIDEO_DECODE_CONFIGURATION_FLAG_NONE) != 0 ||
	    CTIL_N(meddx12_support_ok)(D3D12_VIDEO_DECODE_SUPPORT_FLAG_SUPPORTED,
				       D3D12_VIDEO_DECODE_TIER_2,
				       D3D12_VIDEO_DECODE_CONFIGURATION_FLAG_REFERENCE_ONLY_ALLOCATIONS_REQUIRED) != 0 ||
	    CTIL_N(meddx12_support_ok)(D3D12_VIDEO_DECODE_SUPPORT_FLAG_NONE,
				       D3D12_VIDEO_DECODE_TIER_3,
				       D3D12_VIDEO_DECODE_CONFIGURATION_FLAG_NONE) != 0 ||
	    CTIL_N(meddx12_support_ok)(D3D12_VIDEO_DECODE_SUPPORT_FLAG_SUPPORTED,
				       D3D12_VIDEO_DECODE_TIER_2,
				       D3D12_VIDEO_DECODE_CONFIGURATION_FLAG_NONE) != 1 ||
	    CTIL_N(meddx12_support_ok)(D3D12_VIDEO_DECODE_SUPPORT_FLAG_SUPPORTED,
				       D3D12_VIDEO_DECODE_TIER_3,
				       D3D12_VIDEO_DECODE_CONFIGURATION_FLAG_HEIGHT_ALIGNMENT_MULTIPLE_32_REQUIRED) != 1) {
		fprintf(stderr, "dx12video: meddx12_support_ok Tier 1 / REFERENCE_ONLY gate failed\n");
		return 1;
	}

	/* 0c. Full-range NV12->RGB green channel neutral grey rounding check (BT.709 and BT.601). */
	{
		uint8_t ny[4] = {128, 128, 128, 128};
		uint8_t nuv[2] = {128, 128};
		uint8_t rgb[12];
		uint32_t h = CTIL_MEDIA_MAX - 1;
		int m;
		for (m = 0; m < 2; m++) {
			CTIL_N(media).width[h] = 2;
			CTIL_N(media).height[h] = 2;
			CTIL_N(media).range[h] = CTIL_MEDIA_RANGE_FULL;
			CTIL_N(media).matrix[h] = m ? CTIL_MEDIA_MATRIX_BT709 : CTIL_MEDIA_MATRIX_BT601;
			CTIL_N(media).plane[0][h] = ny;
			CTIL_N(media).plane[1][h] = nuv;
			CTIL_N(media).pitch[0][h] = 2;
			CTIL_N(media).pitch[1][h] = 2;
			memset(rgb, 0, sizeof rgb);
			if (CTIL_N(mediab_convert)(h, rgb, 6, 3) != 0 ||
			    rgb[0] != 128 || rgb[1] != 128 || rgb[2] != 128) {
				fprintf(stderr, "dx12video: full-range grey convert (%s) got RGB=(%u,%u,%u) want (128,128,128)\n",
					m ? "BT.709" : "BT.601", rgb[0], rgb[1], rgb[2]);
				return 1;
			}
		}
		CTIL_N(media).plane[0][h] = NULL;
		CTIL_N(media).plane[1][h] = NULL;
	}

	/* 1. Probe hardware D3D12 Video H.264 support (exit 77 if unavailable). */
	probe = CTIL_N(host_media_open)(CTIL_MEDIA_H264);
	if (probe == CTIL_MEDIA_UNBUILT) {
		printf("dx12video: SKIP (no D3D12 Video H.264 hardware adapter)\n");
		return 77;
	}
	if (probe < 0) {
		fprintf(stderr, "dx12video: unexpected open error %d\n", probe);
		return 1;
	}
	CTIL_N(host_media_close)((uint32_t)probe);

	/* 2. Verify unsupported/unimplemented codecs return CTIL_MEDIA_UNBUILT cleanly. */
	if (CTIL_N(host_media_open)(CTIL_MEDIA_AAC) != CTIL_MEDIA_UNBUILT ||
	    CTIL_N(host_media_open)(CTIL_MEDIA_MP3) != CTIL_MEDIA_UNBUILT) {
		fprintf(stderr, "dx12video: expected CTIL_MEDIA_UNBUILT for AAC/MP3\n");
		return 1;
	}

	/* 3. Verify zero-copy GPU-resident mode (0 readbacks when readback not requested). */
	{
		uint32_t fsz = 0;
		uint8_t *buf = read_all(dir, "hd720.h264", &fsz);
		int32_t h;
		int i, nout = 0;
		if (!buf)
			return 1;
		g_nau = split_aus(buf, fsz);
		h = CTIL_N(host_media_open)(CTIL_MEDIA_H264);
		if (h < 0) {
			free(buf);
			return 1;
		}
		for (i = 0; i < g_nau; i++) {
			int32_t r = stage_and_decode((uint32_t)h, buf + g_au_off[i], g_au_len[i]);
			if (r < 0) {
				fprintf(stderr, "dx12video: zero-copy decode failed on AU %d\n", i);
				CTIL_N(host_media_close)((uint32_t)h);
				free(buf);
				return 1;
			}
			if (r > 0) {
				if (!CTIL_N(media).gpu_tex[h] || CTIL_N(media).plane[0][h] != NULL) {
					fprintf(stderr, "dx12video: zero-copy contract violated\n");
					CTIL_N(host_media_close)((uint32_t)h);
					free(buf);
					return 1;
				}
				nout++;
			}
		}
		while (1) {
			int32_t r = CTIL_N(host_media_flush)((uint32_t)h);
			if (r < 0) {
				CTIL_N(host_media_close)((uint32_t)h);
				free(buf);
				return 1;
			}
			if (r == 0)
				break;
			if (!CTIL_N(media).gpu_tex[h] || CTIL_N(media).plane[0][h] != NULL) {
				fprintf(stderr, "dx12video: zero-copy flush contract violated\n");
				CTIL_N(host_media_close)((uint32_t)h);
				free(buf);
				return 1;
			}
			nout++;
		}
		if (CTIL_N(media).copies[CTIL_MEDIA_COPY_READBACK][h] != 0 || nout == 0) {
			fprintf(stderr, "dx12video: expected 0 readbacks in GPU-resident mode, got %u (nout=%d)\n",
				CTIL_N(media).copies[CTIL_MEDIA_COPY_READBACK][h], nout);
			CTIL_N(host_media_close)((uint32_t)h);
			free(buf);
			return 1;
		}
		/* After flush drain (r == 0), GPU/CPU output state must be cleared cleanly. */
		if (CTIL_N(media).gpu_tex[h] != NULL || CTIL_N(media).gpu_subres[h] != 0 ||
		    CTIL_N(media).gpu_fence_val[h] != 0 || CTIL_N(media).plane[0][h] != NULL ||
		    CTIL_N(media).pitch[0][h] != 0 ||
		    CTIL_N(meddx12_readback)((uint32_t)h) != CTIL_MEDIA_INVALID) {
			fprintf(stderr, "dx12video: stale output state remained after host_media_flush drain\n");
			CTIL_N(host_media_close)((uint32_t)h);
			free(buf);
			return 1;
		}
		printf("  zero-copy GPU-resident mode (hd720.h264): %d frames, readbacks=%u, drain-clear OK\n",
		       nout, CTIL_N(media).copies[CTIL_MEDIA_COPY_READBACK][h]);
		CTIL_N(host_media_close)((uint32_t)h);
		free(buf);
	}

	/* 3b. Verify host_media_target path (triggers lazy readback + copies NV12 into guest target). */
	{
		uint32_t fsz = 0;
		uint8_t *buf = read_all(dir, "b_cabac.h264", &fsz);
		uint8_t *guest = (uint8_t *)calloc(1, 4u << 20);
		uint8_t *saved_mem = CTIL_N(mem);
		int32_t h;
		int i, nout = 0;
		if (!buf || !guest) {
			free(buf);
			free(guest);
			return 1;
		}
		CTIL_N(mem) = guest;
		g_nau = split_aus(buf, fsz);
		h = CTIL_N(host_media_open)(CTIL_MEDIA_H264);
		if (h < 0 || CTIL_N(host_media_target)((uint32_t)h, 0x10000u, 0x100000u) != 0) {
			fprintf(stderr, "dx12video: host_media_target setup failed\n");
			CTIL_N(mem) = saved_mem;
			free(guest);
			free(buf);
			return 1;
		}
		for (i = 0; i < g_nau; i++) {
			int32_t r = stage_and_decode((uint32_t)h, buf + g_au_off[i], g_au_len[i]);
			if (r < 0) {
				fprintf(stderr, "dx12video: host_media_target decode failed on AU %d (r=%d)\n", i, r);
				CTIL_N(host_media_close)((uint32_t)h);
				CTIL_N(mem) = saved_mem;
				free(guest);
				free(buf);
				return 1;
			}
			if (r > 0) {
				if (CTIL_N(media).out_ea[0][h] == 0 || CTIL_N(media).out_ea[1][h] == 0) {
					fprintf(stderr, "dx12video: host_media_target out_ea not populated\n");
					CTIL_N(host_media_close)((uint32_t)h);
					CTIL_N(mem) = saved_mem;
					free(guest);
					free(buf);
					return 1;
				}
				nout++;
			}
		}
		while (1) {
			int32_t r = CTIL_N(host_media_flush)((uint32_t)h);
			if (r < 0) {
				fprintf(stderr, "dx12video: host_media_target flush failed (r=%d)\n", r);
				CTIL_N(host_media_close)((uint32_t)h);
				CTIL_N(mem) = saved_mem;
				free(guest);
				free(buf);
				return 1;
			}
			if (r == 0)
				break;
			if (CTIL_N(media).out_ea[0][h] == 0 || CTIL_N(media).out_ea[1][h] == 0) {
				fprintf(stderr, "dx12video: host_media_target flush out_ea not populated\n");
				CTIL_N(host_media_close)((uint32_t)h);
				CTIL_N(mem) = saved_mem;
				free(guest);
				free(buf);
				return 1;
			}
			nout++;
		}
		if (nout == 0 || CTIL_N(media).copies[CTIL_MEDIA_COPY_PLANES][h] != (uint32_t)nout) {
			fprintf(stderr, "dx12video: host_media_target copy count mismatch (nout=%d planes=%u)\n",
				nout, CTIL_N(media).copies[CTIL_MEDIA_COPY_PLANES][h]);
			CTIL_N(host_media_close)((uint32_t)h);
			CTIL_N(mem) = saved_mem;
			free(guest);
			free(buf);
			return 1;
		}
		printf("  host_media_target (b_cabac.h264): %d frames copied to guest target OK\n", nout);
		CTIL_N(host_media_close)((uint32_t)h);
		CTIL_N(mem) = saved_mem;
		free(guest);
		free(buf);
	}

	/* 4. Bit-exact comparison vs XSPE_MEDIA_HOST=lisp across all 12 H.264 streams. */
	for (si = 0; si < sizeof(streams) / sizeof(streams[0]); si++) {
		const char *name = streams[si];
		uint32_t fsz = 0;
		int32_t h, lr;
		int i, fidx = 0;

		g_stream = read_all(dir, name, &fsz);
		if (!g_stream) {
			fprintf(stderr, "dx12video: cannot read %s/%s\n", dir, name);
			return 1;
		}
		g_nau = split_aus(g_stream, fsz);
		g_cur_au = 0;
		free_refs();

		lr = H264L_N(h264_lisp_run_stream)();
		if (lr != 0 || g_nref <= 0) {
			fprintf(stderr, "dx12video: pure-Lisp reference failed on %s (r=%d, nref=%d)\n",
				name, lr, g_nref);
			free(g_stream);
			return 1;
		}

		h = CTIL_N(host_media_open)(CTIL_MEDIA_H264);
		if (h < 0) {
			fprintf(stderr, "dx12video: open failed on %s\n", name);
			free_refs();
			free(g_stream);
			return 1;
		}
		for (i = 0; i < g_nau; i++) {
			int32_t r = stage_and_decode((uint32_t)h, g_stream + g_au_off[i], g_au_len[i]);
			if (r < 0) {
				fprintf(stderr, "dx12video: decode failed on %s AU %d\n", name, i);
				CTIL_N(host_media_close)((uint32_t)h);
				free_refs();
				free(g_stream);
				return 1;
			}
			if (r > 0) {
				if (compare_nv12_frame((uint32_t)h, fidx++, name) < 0) {
					CTIL_N(host_media_close)((uint32_t)h);
					free_refs();
					free(g_stream);
					return 1;
				}
			}
		}
		while (1) {
			int32_t r = CTIL_N(host_media_flush)((uint32_t)h);
			if (r < 0) {
				fprintf(stderr, "dx12video: flush failed on %s\n", name);
				CTIL_N(host_media_close)((uint32_t)h);
				free_refs();
				free(g_stream);
				return 1;
			}
			if (r == 0)
				break;
			if (compare_nv12_frame((uint32_t)h, fidx++, name) < 0) {
				CTIL_N(host_media_close)((uint32_t)h);
				free_refs();
				free(g_stream);
				return 1;
			}
		}
		CTIL_N(host_media_close)((uint32_t)h);
		if (fidx != g_nref) {
			fprintf(stderr, "dx12video: %s frame count mismatch (dx12=%d, lisp=%d)\n", name, fidx, g_nref);
			free_refs();
			free(g_stream);
			return 1;
		}
		printf("  %-14s %2d frames (%ux%u): 0 byte diffs vs lisp PASS\n",
		       name, fidx, g_ref[0].w, g_ref[0].h);
		total_frames += fidx;
		free_refs();
		free(g_stream);
	}

	/* 5. Live D3D12 Video H.265 (HEVC Main) IDR + P + B reorder decode check */
	{
		static const uint64_t hevc_want[8][3] = {
			{0xFE8936A43ED3F7E0ULL, 0x74B0938ABBE19E5AULL, 0xA3100D83A36AEACEULL},
			{0x39C297C4C058156DULL, 0x529B52236070837BULL, 0x579E245A4EC16A15ULL},
			{0x10AE2882615CAD94ULL, 0x11470353C83AC396ULL, 0x40B1BA6BFE45D54FULL},
			{0xE9B3CC69D3388068ULL, 0xC98A0AAE95E6AF68ULL, 0x0252772F2FE144F7ULL},
			{0x353B1A458359B168ULL, 0x96D3B73546B6F95BULL, 0xE28FDC52A0472D82ULL},
			{0xBE235034DD330C86ULL, 0xD7BE25705B406209ULL, 0xBFC1D5C867D1198FULL},
			{0xC1D9512DFD8517C6ULL, 0x0DB6C69F0406F99FULL, 0xFA9134CF7ACA829CULL},
			{0xDDF9D8A3392C8F2CULL, 0xB905731FCDA24B74ULL, 0x3AF33B31BDBAED8EULL},
		};
		int32_t hh = CTIL_N(host_media_open)(CTIL_MEDIA_H265);
		if (hh == CTIL_MEDIA_UNBUILT) {
			printf("  hevc_main_b.h265: SKIP (adapter lacks D3D12 Video HEVC Main)\n");
		} else if (hh < 0) {
			fprintf(stderr, "dx12video: unexpected H.265 open error %d\n", hh);
			return 1;
		} else {
			uint32_t hlen = 0, at = 0, unit = 0, ulen = 0, start = 0;
			uint8_t *hbuf = read_all(dir, "hevc_main_b.h265", &hlen);
			uint32_t ao[64], al[64];
			int nau = 0, slice = 0, fi = 0, ai;
			if (!hbuf) {
				fprintf(stderr, "dx12video: cannot read hevc_main_b.h265\n");
				CTIL_N(host_media_close)((uint32_t)hh);
				return 1;
			}
			while (mfmt_h265_annexb_next(hbuf, hlen, &at, &unit, &ulen)) {
				uint32_t tp = (hbuf[unit] >> 1) & 0x3Fu;
				int first_sl = ulen > 2 && ((hbuf[unit + 2] & 0x80u) != 0);
				uint32_t pref = unit >= 4 && hbuf[unit - 4] == 0 ? unit - 4 : unit - 3;
				int vcl = tp <= 31u;
				if (slice && ((tp >= 32u && tp <= 35u) || (vcl && first_sl))) {
					ao[nau] = start;
					al[nau] = pref - start;
					nau++;
					start = pref;
					slice = 0;
				}
				slice |= vcl;
			}
			if (slice) {
				ao[nau] = start;
				al[nau] = hlen - start;
				nau++;
			}
			for (ai = 0; ai <= nau; ai++) {
				int32_t r;
				if (ai < nau) {
					r = stage_and_decode((uint32_t)hh, hbuf + ao[ai], al[ai]);
				} else {
					for (;;) {
						r = CTIL_N(host_media_flush)((uint32_t)hh);
						if (r <= 0)
							break;
						if (CTIL_N(meddx12_readback)((uint32_t)hh) < 0 || fi >= 8) {
							fprintf(stderr, "dx12video: H.265 flush readback fail\n");
							free(hbuf);
							CTIL_N(host_media_close)((uint32_t)hh);
							return 1;
						}
						{
							const struct ctil_media_state *ms = &CTIL_N(media);
							uint32_t w = ms->width[hh], h = ms->height[hh], cw = w / 2, ch = h / 2, y, x;
							uint64_t hy = 14695981039346656037ULL, hu = hy, hv = hy;
							for (y = 0; y < h; y++)
								for (x = 0; x < w; x++) {
									hy ^= ms->plane[0][hh][y * (uint32_t)ms->pitch[0][hh] + x];
									hy *= 1099511628211ULL;
								}
							for (y = 0; y < ch; y++)
								for (x = 0; x < cw; x++) {
									hu ^= ms->plane[1][hh][y * (uint32_t)ms->pitch[1][hh] + x * 2];
									hu *= 1099511628211ULL;
									hv ^= ms->plane[1][hh][y * (uint32_t)ms->pitch[1][hh] + x * 2 + 1];
									hv *= 1099511628211ULL;
								}
							if (w != 256 || h != 192 || hy != hevc_want[fi][0] ||
							    hu != hevc_want[fi][1] || hv != hevc_want[fi][2]) {
								fprintf(stderr, "dx12video: hevc_main_b frame %d mismatch\n", fi);
								free(hbuf);
								CTIL_N(host_media_close)((uint32_t)hh);
								return 1;
							}
							fi++;
						}
					}
					break;
				}
				if (r < 0) {
					fprintf(stderr, "dx12video: H.265 decode fail at AU %d (%d)\n", ai, r);
					free(hbuf);
					CTIL_N(host_media_close)((uint32_t)hh);
					return 1;
				}
				if (r > 0) {
					const struct ctil_media_state *ms = &CTIL_N(media);
					uint32_t w, h, cw, ch, y, x;
					uint64_t hy = 14695981039346656037ULL, hu = hy, hv = hy;
					if (CTIL_N(meddx12_readback)((uint32_t)hh) < 0 || fi >= 8) {
						fprintf(stderr, "dx12video: H.265 readback fail\n");
						free(hbuf);
						CTIL_N(host_media_close)((uint32_t)hh);
						return 1;
					}
					w = ms->width[hh];
					h = ms->height[hh];
					cw = w / 2;
					ch = h / 2;
					for (y = 0; y < h; y++)
						for (x = 0; x < w; x++) {
							hy ^= ms->plane[0][hh][y * (uint32_t)ms->pitch[0][hh] + x];
							hy *= 1099511628211ULL;
						}
					for (y = 0; y < ch; y++)
						for (x = 0; x < cw; x++) {
							hu ^= ms->plane[1][hh][y * (uint32_t)ms->pitch[1][hh] + x * 2];
							hu *= 1099511628211ULL;
							hv ^= ms->plane[1][hh][y * (uint32_t)ms->pitch[1][hh] + x * 2 + 1];
							hv *= 1099511628211ULL;
						}
					if (w != 256 || h != 192 || hy != hevc_want[fi][0] ||
					    hu != hevc_want[fi][1] || hv != hevc_want[fi][2]) {
						fprintf(stderr, "dx12video: hevc_main_b frame %d mismatch\n", fi);
						free(hbuf);
						CTIL_N(host_media_close)((uint32_t)hh);
						return 1;
					}
					fi++;
				}
			}
			CTIL_N(host_media_close)((uint32_t)hh);
			free(hbuf);
			if (fi != 8) {
				fprintf(stderr, "dx12video: hevc_main_b expected 8 frames, got %d\n", fi);
				return 1;
			}
			printf("  %-14s %2d frames (256x192): 0-LSB bit-exact HEVC Main IDR+P+B PASS\n",
			       "hevc_main_b", fi);
		}
	}

	/* 6. Live GPU AV1 Profile 0 decode (128x128 SMPTE bars OBU) + VP8 HW/fallback check */
	{
		static const uint8_t av1_128x128_obu[227] = {
			0x12, 0x00, 0x0a, 0x0d, 0x00, 0x00, 0x00, 0x03, 0x37, 0xff, 0xe6, 0xd7, 0xc8, 0x81, 0x01, 0x02,
			0x82, 0x32, 0xcf, 0x01, 0x14, 0x00, 0x23, 0xc0, 0x00, 0x00, 0x24, 0x02, 0xe8, 0xd7, 0xfe, 0xac,
			0xdf, 0xcb, 0xe6, 0x3d, 0xae, 0x8e, 0x20, 0x70, 0xba, 0x3d, 0xc0, 0xa0, 0x30, 0x4d, 0x8c, 0xe2,
			0xfc, 0x10, 0xb3, 0x50, 0xd1, 0x2a, 0x55, 0x3c, 0x9b, 0xb1, 0xe3, 0xed, 0xf3, 0x3c, 0xbe, 0xf0,
			0x10, 0x9c, 0x16, 0xa3, 0x77, 0x08, 0x17, 0xff, 0x48, 0xcf, 0xbf, 0x0c, 0x1d, 0xde, 0x27, 0xb3,
			0x89, 0x33, 0x35, 0x63, 0xe2, 0x36, 0xe0, 0xab, 0x04, 0x9c, 0x98, 0xbf, 0x9f, 0xe9, 0xd8, 0xa8,
			0x85, 0x63, 0x3f, 0x55, 0x88, 0xff, 0x2c, 0xcd, 0xde, 0xf4, 0x15, 0x42, 0xe0, 0x4d, 0x60, 0x35,
			0x54, 0x92, 0x12, 0x4b, 0xa6, 0x60, 0x34, 0x4c, 0x31, 0x90, 0x57, 0x77, 0x5d, 0x03, 0x18, 0x36,
			0x79, 0x3f, 0x2b, 0xa4, 0x83, 0x58, 0xcb, 0x7e, 0x2b, 0x3e, 0xd3, 0xb4, 0xb0, 0x03, 0x5f, 0x1f,
			0xa2, 0x7d, 0xbb, 0x67, 0xf6, 0xbb, 0x7b, 0x57, 0xc5, 0x07, 0xf8, 0xe6, 0xed, 0x15, 0x37, 0xd0,
			0xd4, 0x82, 0x99, 0x4f, 0xa2, 0x88, 0x54, 0x48, 0x00, 0xde, 0x3a, 0x6a, 0x57, 0x5a, 0x94, 0x59,
			0x3e, 0xec, 0xb3, 0xae, 0xc7, 0x8a, 0xe6, 0x46, 0x45, 0xca, 0x22, 0xb9, 0x7c, 0x88, 0x72, 0x1b,
			0x42, 0x1d, 0x75, 0x83, 0x92, 0x30, 0x1a, 0xe9, 0xa2, 0x50, 0x51, 0x64, 0x47, 0x66, 0x1e, 0x93,
			0xce, 0x9d, 0x2b, 0x46, 0xe8, 0xa4, 0x8e, 0x0b, 0xae, 0x32, 0xa7, 0x30, 0xb7, 0x6c, 0x7f, 0x00,
			0x12, 0x5a, 0xc0,
		};
		int32_t ah = CTIL_N(host_media_open)(CTIL_MEDIA_AV1);
		if (ah == CTIL_MEDIA_UNBUILT) {
			printf("  av1 (128x128): host GPU lacks D3D12 AV1 Profile 0 -> UNBUILT fallback OK\n");
		} else if (ah < 0) {
			fprintf(stderr, "dx12video: AV1 open unexpected error %d\n", ah);
			return 1;
		} else {
			int32_t r = stage_and_decode((uint32_t)ah, av1_128x128_obu, (uint32_t)sizeof av1_128x128_obu);
			uint64_t hy = 14695981039346656037ULL, hu = 14695981039346656037ULL, hv = 14695981039346656037ULL;
			uint32_t x, y;
			if (r != 1 || CTIL_N(media).width[ah] != 128u || CTIL_N(media).height[ah] != 128u ||
			    CTIL_N(media).gpu_tex[ah] == NULL) {
				fprintf(stderr, "dx12video: AV1 decode failed (r=%d, %ux%u)\n",
					r, CTIL_N(media).width[ah], CTIL_N(media).height[ah]);
				if (dbg_iq) {
					UINT64 nmsg = ID3D12InfoQueue_GetNumStoredMessagesAllowedByRetrievalFilter(dbg_iq);
					UINT64 mi;
					for (mi = 0; mi < nmsg; mi++) {
						SIZE_T mlen = 0;
						D3D12_MESSAGE *msg;
						ID3D12InfoQueue_GetMessage(dbg_iq, mi, NULL, &mlen);
						msg = mlen ? (D3D12_MESSAGE *)malloc(mlen) : NULL;
						if (msg && SUCCEEDED(ID3D12InfoQueue_GetMessage(dbg_iq, mi, msg, &mlen)))
							fprintf(stderr, "  D3D12 [%d]: %s\n", (int)msg->Severity, msg->pDescription);
						free(msg);
					}
				}
				CTIL_N(host_media_close)((uint32_t)ah);
				return 1;
			}
			if (CTIL_N(meddx12_readback)((uint32_t)ah) < 0) {
				fprintf(stderr, "dx12video: AV1 readback failed\n");
				CTIL_N(host_media_close)((uint32_t)ah);
				return 1;
			}
			for (y = 0; y < 128u; y++) {
				const uint8_t *row = CTIL_N(media).plane[0][ah] + (size_t)y * (size_t)CTIL_N(media).pitch[0][ah];
				for (x = 0; x < 128u; x++) {
					hy ^= row[x];
					hy *= 1099511628211ULL;
				}
			}
			for (y = 0; y < 64u; y++) {
				const uint8_t *row = CTIL_N(media).plane[1][ah] + (size_t)y * (size_t)CTIL_N(media).pitch[1][ah];
				for (x = 0; x < 64u; x++) {
					hu ^= row[2u * x + 0u];
					hu *= 1099511628211ULL;
					hv ^= row[2u * x + 1u];
					hv *= 1099511628211ULL;
				}
			}
			CTIL_N(host_media_close)((uint32_t)ah);
			if (hy != 0x9659fe307a9b74adULL || hu != 0xfa69796398cc9095ULL || hv != 0x97631072bd04253dULL) {
				fprintf(stderr, "dx12video: AV1 128x128 hash mismatch got=(%llx,%llx,%llx)\n",
					(unsigned long long)hy, (unsigned long long)hu, (unsigned long long)hv);
				return 1;
			}
			printf("  av1 (128x128)  1 frame: 0-LSB bit-exact on live D3D12 Video GPU PASS\n");
		}
		/* VP8 HW or clean UNBUILT fallback check */
		{
			int32_t vh = CTIL_N(host_media_open)(CTIL_MEDIA_VP8);
			if (vh == CTIL_MEDIA_UNBUILT) {
				printf("  vp8: host GPU lacks D3D12 VP8 profile -> CTIL_MEDIA_UNBUILT fallback OK\n");
			} else if (vh >= 0) {
				printf("  vp8: host GPU advertised D3D12 VP8 profile -> opened handle %d OK\n", vh);
				CTIL_N(host_media_close)((uint32_t)vh);
			} else {
				fprintf(stderr, "dx12video: VP8 open unexpected error %d\n", vh);
				return 1;
			}
		}
	}

	/* 7. Live VP9 D3D12 Video decode (128x128 keyframe + inter + show_existing_frame + SNXV + Profile 2 guard)
	 *    verified bit-exact against lowered pure-Lisp VP9 oracle (src/lib/media/vp9.lisp). */
	{
		static const uint8_t vp9_f0[44] = {
			0x82, 0x49, 0x83, 0x42, 0x00, 0x07, 0xf0, 0x07, 0xf6, 0x00, 0x38, 0x24, 0x1c, 0x18, 0x42, 0x00,
			0x00, 0x30, 0x60, 0x00, 0x00, 0x67, 0x3f, 0xff, 0xfe, 0x69, 0x95, 0xff, 0xff, 0xff, 0xfe, 0x99,
			0x6b, 0xff, 0xff, 0xff, 0xff, 0x62, 0x98, 0x1d, 0x45, 0x41, 0x42, 0x00
		};
		static const uint8_t vp9_f1[16] = {
			0x86, 0x00, 0x40, 0x92, 0x9c, 0x00, 0x49, 0x40, 0x00, 0x03, 0x20, 0x00, 0x00, 0x5a, 0x04, 0x80
		};
		static const uint8_t vp9_se[1] = {0x88u};
		int32_t vh;
		/* align == 1 (NVDEC decode-order SNXV) must decline HW VP9 so :media-hw falls back */
		if (CTIL_N(host_media_open_config)(CTIL_MEDIA_VP9, 0, 0, 1, 0, 0) != CTIL_MEDIA_UNBUILT) {
			fprintf(stderr, "dx12video: VP9 align=1 did not return CTIL_MEDIA_UNBUILT\n");
			return 1;
		}
		vh = CTIL_N(host_media_open)(CTIL_MEDIA_VP9);
		if (vh == CTIL_MEDIA_UNBUILT) {
			printf("  vp9: SKIP (adapter lacks D3D12_VIDEO_DECODE_PROFILE_VP9)\n");
		} else if (vh < 0) {
			fprintf(stderr, "dx12video: VP9 open failed (%d)\n", vh);
			return 1;
		} else {
			uint8_t combined[sizeof(vp9_f0) + sizeof(vp9_f1) + sizeof(vp9_se)];
			uint8_t snxv_buf[CTIL_MEDIA_NVDEC_VP9_HDR + sizeof(vp9_f0)];
			uint8_t p2_buf[sizeof(vp9_f0)];
			int fi = 0;

			memcpy(combined, vp9_f0, sizeof(vp9_f0));
			memcpy(combined + sizeof(vp9_f0), vp9_f1, sizeof(vp9_f1));
			memcpy(combined + sizeof(vp9_f0) + sizeof(vp9_f1), vp9_se, sizeof(vp9_se));
			g_stream = combined;
			g_au_off[0] = 0; g_au_len[0] = sizeof(vp9_f0);
			g_au_off[1] = sizeof(vp9_f0); g_au_len[1] = sizeof(vp9_f1);
			g_au_off[2] = sizeof(vp9_f0) + sizeof(vp9_f1); g_au_len[2] = sizeof(vp9_se);
			g_nau = 3;
			g_cur_au = 0;
			g_nref = 0;
			if (H264L_N(vp9_lisp_run_stream)() != 0 || g_nref != 3) {
				fprintf(stderr, "dx12video: pure-Lisp VP9 oracle failed (nref=%d)\n", g_nref);
				CTIL_N(host_media_close)((uint32_t)vh);
				free_refs();
				return 1;
			}
			for (fi = 0; fi < 3; fi++) {
				int32_t r = stage_and_decode((uint32_t)vh, combined + g_au_off[fi], g_au_len[fi]);
				if (r != 1 || compare_nv12_frame((uint32_t)vh, fi, "vp9_128x128") < 0) {
					fprintf(stderr, "dx12video: VP9 frame %d failed (r=%d)\n", fi, r);
					if (dbg_dev)
						fprintf(stderr, "dx12video: DeviceRemovedReason=0x%08lx\n",
							(unsigned long)ID3D12Device_GetDeviceRemovedReason(dbg_dev));
					if (dbg_iq) {
						UINT64 nmsg = ID3D12InfoQueue_GetNumStoredMessagesAllowedByRetrievalFilter(dbg_iq);
						UINT64 mi;
						for (mi = 0; mi < nmsg; mi++) {
							SIZE_T mlen = 0;
							D3D12_MESSAGE *msg;
							ID3D12InfoQueue_GetMessage(dbg_iq, mi, NULL, &mlen);
							msg = mlen ? (D3D12_MESSAGE *)malloc(mlen) : NULL;
							if (msg && SUCCEEDED(ID3D12InfoQueue_GetMessage(dbg_iq, mi, msg, &mlen)))
								fprintf(stderr, "D3D12 DBG [%d:%d]: %s\n",
									(int)msg->Severity, (int)msg->ID, msg->pDescription);
							free(msg);
						}
					}
					CTIL_N(host_media_close)((uint32_t)vh);
					free_refs();
					return 1;
				}
			}
			/* SNXV-prefixed keyframe must strip 0xEA8 header and match frame 0 bit-exact */
			memset(snxv_buf, 0, sizeof snxv_buf);
			snxv_buf[0] = 0x56; snxv_buf[1] = 0x58; snxv_buf[2] = 0x4E; snxv_buf[3] = 0x53;
			memcpy(snxv_buf + CTIL_MEDIA_NVDEC_VP9_HDR, vp9_f0, sizeof(vp9_f0));
			if (stage_and_decode((uint32_t)vh, snxv_buf, sizeof(snxv_buf)) != 1 ||
			    compare_nv12_frame((uint32_t)vh, 0, "vp9_snxv") < 0) {
				fprintf(stderr, "dx12video: VP9 SNXV keyframe failed\n");
				CTIL_N(host_media_close)((uint32_t)vh);
				free_refs();
				return 1;
			}
			/* Neon Guard #2: Profile 2 (10-bit) must return CTIL_MEDIA_UNBUILT */
			memcpy(p2_buf, vp9_f0, sizeof(vp9_f0));
			p2_buf[0] = 0x92u;
			if (stage_and_decode((uint32_t)vh, p2_buf, sizeof(p2_buf)) != CTIL_MEDIA_UNBUILT) {
				fprintf(stderr, "dx12video: VP9 Profile 2 did not return CTIL_MEDIA_UNBUILT\n");
				CTIL_N(host_media_close)((uint32_t)vh);
				free_refs();
				return 1;
			}
			/* Non-keyframe upward resize (128x128 -> 256x256) must return CTIL_MEDIA_UNBUILT */
			{
				uint8_t up_buf[24];
				uint32_t bp = 0;
				memset(up_buf, 0, sizeof up_buf);
				/* frame_marker=2 (10), prof=0 (00), se=0, ft=1, sf=1, er=0 -> 0x86 */
				up_buf[0] = 0x86u; bp = 8;
				/* rfc(2)=0, rff(8)=0, 3*(ref(3)+bias(1))=12, 3*found_ref(1)=3 -> 25 zeros (bp=33) */
				bp += 25;
				/* width-1 = 255 (16b) at bit 33, height-1 = 255 (16b) at bit 49 */
				{
					uint32_t k, v = 255u;
					for (k = 0; k < 16; k++, bp++)
						if ((v >> (15u - k)) & 1u) up_buf[bp >> 3] |= (uint8_t)(1u << (7u - (bp & 7u)));
					for (k = 0; k < 16; k++, bp++)
						if ((v >> (15u - k)) & 1u) up_buf[bp >> 3] |= (uint8_t)(1u << (7u - (bp & 7u)));
				}
				/* remaining fields all 0 (render_diff=0, hp_mv=0, filt=0, ctx=0, lf=0, q=0, seg=0, tile=0, hsib=0) */
				if (stage_and_decode((uint32_t)vh, up_buf, sizeof(up_buf)) != CTIL_MEDIA_UNBUILT) {
					fprintf(stderr, "dx12video: VP9 non-keyframe upward resize did not return CTIL_MEDIA_UNBUILT\n");
					CTIL_N(host_media_close)((uint32_t)vh);
					free_refs();
					return 1;
				}
			}
			CTIL_N(host_media_close)((uint32_t)vh);
			printf("  %-14s  4 frames (128x128 kf+inter+show_existing+SNXV): 0 byte diffs vs lisp PASS\n",
			       "vp9_128x128");
			total_frames += 4;
			free_refs();
			g_stream = NULL;
		}
	}

	if (dbg_iq) {
		UINT64 nmsg = ID3D12InfoQueue_GetNumStoredMessagesAllowedByRetrievalFilter(dbg_iq);
		UINT64 mi, bad = 0;
		for (mi = 0; mi < nmsg; mi++) {
			SIZE_T mlen = 0;
			D3D12_MESSAGE *msg;
			ID3D12InfoQueue_GetMessage(dbg_iq, mi, NULL, &mlen);
			if (!mlen)
				continue;
			msg = (D3D12_MESSAGE *)malloc(mlen);
			if (!msg)
				continue;
			if (SUCCEEDED(ID3D12InfoQueue_GetMessage(dbg_iq, mi, msg, &mlen))) {
				if (msg->Severity <= D3D12_MESSAGE_SEVERITY_WARNING) {
					fprintf(stderr, "D3D12 DEBUG [sev=%d id=%d]: %s\n",
						(int)msg->Severity, (int)msg->ID, msg->pDescription);
					bad++;
				}
			}
			free(msg);
		}
		ID3D12InfoQueue_Release(dbg_iq);
		CTIL_N(meddx12_set_device)(NULL);
		if (dbg_dev)
			ID3D12Device_Release(dbg_dev);
		if (dbg_dll)
			FreeLibrary(dbg_dll);
		if (bad > 0) {
			fprintf(stderr, "dx12video: D3D12 Debug Layer reported %llu error(s)/warning(s)\n",
				(unsigned long long)bad);
			return 1;
		}
		printf("  D3D12 Debug Layer: 0 errors, 0 warnings OK\n");
	} else {
		CTIL_N(meddx12_set_device)(NULL);
		if (dbg_dev)
			ID3D12Device_Release(dbg_dev);
		if (dbg_dll)
			FreeLibrary(dbg_dll);
	}

	printf("dx12video: PASS (12 streams, %d frames, 0 byte diffs vs XSPE_MEDIA_HOST=lisp)\n", total_frames);
	return 0;
}
