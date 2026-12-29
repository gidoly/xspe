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

#include "h264lisp.h"
#include "mfmt.h"
#include "unix.h"
#include "../media/media.h"

int32_t CTIL_N(meddx12_readback)(uint32_t h);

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
	const char *dir = argc > 1 ? argv[1] : ".";
	int32_t probe;
	size_t si;
	int total_frames = 0;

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
	if (CTIL_N(host_media_open)(CTIL_MEDIA_VP9) != CTIL_MEDIA_UNBUILT ||
	    CTIL_N(host_media_open)(CTIL_MEDIA_MP3) != CTIL_MEDIA_UNBUILT) {
		fprintf(stderr, "dx12video: expected CTIL_MEDIA_UNBUILT for VP9/MP3\n");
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
		printf("  zero-copy GPU-resident mode (hd720.h264): %d frames, readbacks=%u OK\n",
		       nout, CTIL_N(media).copies[CTIL_MEDIA_COPY_READBACK][h]);
		CTIL_N(host_media_close)((uint32_t)h);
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

	printf("dx12video: PASS (12 streams, %d frames, 0 byte diffs vs XSPE_MEDIA_HOST=lisp)\n", total_frames);
	return 0;
}
