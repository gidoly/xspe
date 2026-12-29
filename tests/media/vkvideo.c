/* vkvideo.c - live GPU integration test for XSPE_MEDIA_HOST=vkvideo (VK_KHR_video_decode_h264)
 * verified 0-LSB bit-exact against the lowered pure-Lisp H.264 oracle (src/lib/media/h264.lisp),
 * with ZERO FFmpeg dependency. Exits 77 (CTest SKIP) if the host GPU lacks VK_KHR_video_decode_h264.
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Usage: media_vkvideo DATA-DIR (tests/media/data/mfx)
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "ctilrt.h"
#include "../media/media.h"
#include "mfmt.h"

uint32_t CTIL_N(medvk_caps)(void);
int CTIL_N(medvk_probe_h264)(void);
int32_t CTIL_N(host_media_open_config)(uint32_t codec, uint32_t ea, uint32_t n, uint32_t align,
				       uint32_t channels, uint32_t rate);
void CTIL_N(host_media_close)(uint32_t h);
void CTIL_N(host_media_put)(uint32_t h, uint32_t off, uint32_t byte);
int32_t CTIL_N(host_media_decode)(uint32_t h, uint32_t n);
int32_t CTIL_N(host_media_flush)(uint32_t h);

/* Lowered pure-Lisp H.264 oracle entry (from tests/media/h264lisp.lisp) */
int32_t CTIL_N(h264_lisp_run_stream)(void);

struct pkt { uint32_t at, n; };
enum { MAX_FRAMES = 128 };

struct frame_hash {
	uint32_t w, h;
	uint64_t hy, hu, hv;
};

static const uint8_t *g_buf;
static struct pkt g_aus[512];
static int g_na, g_ai;
static uint8_t g_y[1920 * 1088];
static uint8_t g_u[960 * 544];
static uint8_t g_v[960 * 544];
static struct frame_hash g_want[MAX_FRAMES];
static int g_nwant;

static uint64_t fnv1a_bytes(const uint8_t *p, size_t n)
{
	uint64_t h = 14695981039346656037ULL;
	size_t i;
	for (i = 0; i < n; i++) {
		h ^= p[i];
		h *= 1099511628211ULL;
	}
	return h;
}

/* Host callbacks invoked by lowered tests/media/h264lisp.lisp */
int32_t CTIL_N(host_h264_next_au)(void)
{
	if (g_ai >= g_na)
		return 0;
	return (int32_t)g_aus[g_ai++].n;
}

uint32_t CTIL_N(host_h264_get_byte)(uint32_t idx)
{
	return g_buf[g_aus[g_ai - 1].at + idx];
}

void CTIL_N(host_h264_put_y)(uint32_t idx, uint32_t v) { g_y[idx] = (uint8_t)v; }
void CTIL_N(host_h264_put_u)(uint32_t idx, uint32_t v) { g_u[idx] = (uint8_t)v; }
void CTIL_N(host_h264_put_v)(uint32_t idx, uint32_t v) { g_v[idx] = (uint8_t)v; }

int32_t CTIL_N(host_h264_check_frame)(uint32_t w, uint32_t h, uint32_t pad)
{
	uint32_t cw = (w + 1u) / 2u, ch = (h + 1u) / 2u;
	(void)pad;
	if (g_nwant < MAX_FRAMES) {
		g_want[g_nwant].w = w;
		g_want[g_nwant].h = h;
		g_want[g_nwant].hy = fnv1a_bytes(g_y, (size_t)w * h);
		g_want[g_nwant].hu = fnv1a_bytes(g_u, (size_t)cw * ch);
		g_want[g_nwant].hv = fnv1a_bytes(g_v, (size_t)cw * ch);
		g_nwant++;
	}
	return 0;
}

static uint8_t *read_file(const char *dir, const char *name, uint32_t *out_n)
{
	char path[1024];
	FILE *fp;
	long sz;
	uint8_t *p;
	snprintf(path, sizeof path, "%s/%s", dir, name);
	fp = fopen(path, "rb");
	if (!fp)
		return NULL;
	fseek(fp, 0, SEEK_END);
	sz = ftell(fp);
	fseek(fp, 0, SEEK_SET);
	if (sz <= 0) {
		fclose(fp);
		return NULL;
	}
	p = (uint8_t *)calloc(1, (size_t)sz + 64);
	if (!p || fread(p, 1, (size_t)sz, fp) != (size_t)sz) {
		free(p);
		fclose(fp);
		return NULL;
	}
	fclose(fp);
	*out_n = (uint32_t)sz;
	return p;
}

static int split_aus(const uint8_t *buf, uint32_t len, struct pkt *out, int max)
{
	uint32_t at = 0, unit = 0, ulen = 0, start = 0;
	int count = 0, slice = 0;
	while (mfmt_h264_annexb_next(buf, len, &at, &unit, &ulen)) {
		int type = buf[unit] & 31;
		int first_mb0 = ulen > 1 && (buf[unit + 1] & 0x80);
		uint32_t prefix = unit >= 4 && buf[unit - 4] == 0 ? unit - 4 : unit - 3;
		int vcl = type == 1 || type == 5;
		if (slice && ((type >= 6 && type <= 9) || (vcl && first_mb0))) {
			if (count < max) {
				out[count].at = start;
				out[count].n = prefix - start;
			}
			count++;
			start = prefix;
			slice = 0;
		}
		slice |= vcl;
	}
	if (slice) {
		if (count < max) {
			out[count].at = start;
			out[count].n = len - start;
		}
		count++;
	}
	return count;
}

static int compare_vk_frame(uint32_t h, int fi)
{
	const struct ctil_media_state *s = &CTIL_N(media);
	uint32_t w = s->width[h], ht = s->height[h], cw = (w + 1u) / 2u, ch = (ht + 1u) / 2u;
	uint32_t y, x;
	uint64_t hy, hu, hv;
	if (fi >= g_nwant || w != g_want[fi].w || ht != g_want[fi].h || s->layout[h] != CTIL_ML_NV12)
		return -1;
	if (!s->gpu_resident[h] || s->gpu_image[h] == 0)
		return -2;
	for (y = 0; y < ht; y++)
		memcpy(g_y + (size_t)y * w, s->plane[0][h] + (size_t)y * s->pitch[0][h], w);
	for (y = 0; y < ch; y++) {
		const uint8_t *row = s->plane[1][h] + (size_t)y * s->pitch[1][h];
		for (x = 0; x < cw; x++) {
			g_u[(size_t)y * cw + x] = row[2u * x];
			g_v[(size_t)y * cw + x] = row[2u * x + 1u];
		}
	}
	hy = fnv1a_bytes(g_y, (size_t)w * ht);
	hu = fnv1a_bytes(g_u, (size_t)cw * ch);
	hv = fnv1a_bytes(g_v, (size_t)cw * ch);
	if (hy != g_want[fi].hy || hu != g_want[fi].hu || hv != g_want[fi].hv) {
		fprintf(stderr, "  frame %d hash mismatch: Y %016llx/%016llx U %016llx/%016llx V %016llx/%016llx\n",
			fi, (unsigned long long)hy, (unsigned long long)g_want[fi].hy,
			(unsigned long long)hu, (unsigned long long)g_want[fi].hu,
			(unsigned long long)hv, (unsigned long long)g_want[fi].hv);
		return -3;
	}
	return 0;
}

static const char *const streams[] = {
	"i_cavlc.h264", "i_cabac.h264", "p_cavlc.h264", "p_cabac.h264",
	"b_cabac.h264", "b_tempo.h264", "odd_98.h264", "odd_250.h264",
	"cqm.h264", "cqm_own.h264", "slices.h264", "hd720.h264"
};

int main(int argc, char **argv)
{
	const char *dir = argc > 1 ? argv[1] : "tests/media/data/mfx";
	uint32_t caps;
	size_t si;
	int fail = 0;
	if (!CTIL_N(medvk_probe_h264)()) {
		printf("SKIP: host GPU lacks VK_KHR_video_decode_h264\n");
		return 77;
	}
	caps = CTIL_N(medvk_caps)();
	printf("Vulkan Video GPU caps: H264=%u H265=%u VP9=%u AV1=%u\n",
	       (caps >> 0) & 1u, (caps >> 1) & 1u, (caps >> 2) & 1u, (caps >> 3) & 1u);

	for (si = 0; si < sizeof streams / sizeof streams[0]; si++) {
		uint32_t n = 0;
		uint8_t *buf = read_file(dir, streams[si], &n);
		int32_t h;
		int i, got = 0, bad = 0;
		if (!buf) {
			fprintf(stderr, "FAIL %s: cannot open in %s\n", streams[si], dir);
			return 1;
		}
		g_buf = buf;
		g_na = split_aus(buf, n, g_aus, 512);
		g_ai = 0;
		g_nwant = 0;
		if (CTIL_N(h264_lisp_run_stream)() != 0 || g_nwant == 0) {
			fprintf(stderr, "FAIL %s: pure-Lisp H.264 oracle failed (nwant=%d)\n", streams[si], g_nwant);
			free(buf);
			return 1;
		}
		h = CTIL_N(host_media_open_config)(CTIL_MEDIA_H264, 0, 0, 0, 0, 0);
		if (h < 0) {
			fprintf(stderr, "FAIL %s: host_media_open_config -> %d\n", streams[si], h);
			free(buf);
			return 1;
		}
		for (i = 0; i < g_na; i++) {
			uint32_t k;
			int32_t r;
			for (k = 0; k < g_aus[i].n; k++)
				CTIL_N(host_media_put)((uint32_t)h, k, buf[g_aus[i].at + k]);
			r = CTIL_N(host_media_decode)((uint32_t)h, g_aus[i].n);
			if (r < 0) {
				fprintf(stderr, "FAIL %s au %d: decode -> %d\n", streams[si], i, r);
				bad = 1;
				break;
			}
			if (r == 1) {
				if (compare_vk_frame((uint32_t)h, got) != 0)
					bad = 1;
				got++;
			}
		}
		while (!bad) {
			int32_t r = CTIL_N(host_media_flush)((uint32_t)h);
			if (r < 0) {
				fprintf(stderr, "FAIL %s flush: %d\n", streams[si], r);
				bad = 1;
				break;
			}
			if (r == 0)
				break;
			if (compare_vk_frame((uint32_t)h, got) != 0)
				bad = 1;
			got++;
		}
		CTIL_N(host_media_close)((uint32_t)h);
		if (bad || got != g_nwant) {
			fprintf(stderr, "FAIL %-14s got=%d want=%d\n", streams[si], got, g_nwant);
			fail++;
		} else {
			printf("PASS %-14s %2d/%2d frames 0-LSB bit-exact vs XSPE_MEDIA_HOST=lisp (GPU-resident)\n",
			       streams[si], got, g_nwant);
		}
		free(buf);
	}
	if (fail) {
		fprintf(stderr, "media_vkvideo: %d stream failures\n", fail);
		return 1;
	}
	printf("PASS: media_vkvideo (all 12 streams 0-LSB bit-exact on live GPU, zero FFmpeg)\n");
	return 0;
}
