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
int CTIL_N(medvk_probe_h265)(void);
int CTIL_N(medvk_probe_vp9)(void);
int CTIL_N(medvk_test_set_mode)(int force_layered_dpb, int force_distinct_out);
int32_t CTIL_N(host_media_open_config)(uint32_t codec, uint32_t ea, uint32_t n, uint32_t align,
				       uint32_t channels, uint32_t rate);
void CTIL_N(host_media_close)(uint32_t h);
void CTIL_N(host_media_put)(uint32_t h, uint32_t off, uint32_t byte);
int32_t CTIL_N(host_media_decode)(uint32_t h, uint32_t n);
int32_t CTIL_N(host_media_flush)(uint32_t h);

/* Lowered pure-Lisp H.264 & VP9 oracle entries (from tests/media/h264lisp.lisp) */
int32_t CTIL_N(h264_lisp_run_stream)(void);
int32_t CTIL_N(vp9_lisp_run_stream)(void);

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

static int run_stream_buf(const char *label, const uint8_t *buf, uint32_t n, int pair_packets)
{
	int32_t h;
	int i, got = 0, bad = 0;
	g_buf = buf;
	g_na = split_aus(buf, n, g_aus, 512);
	g_ai = 0;
	g_nwant = 0;
	if (CTIL_N(h264_lisp_run_stream)() != 0 || g_nwant == 0) {
		fprintf(stderr, "FAIL %s: pure-Lisp H.264 oracle failed (nwant=%d)\n", label, g_nwant);
		return 1;
	}
	h = CTIL_N(host_media_open_config)(CTIL_MEDIA_H264, 0, 0, 0, 0, 0);
	if (h < 0) {
		fprintf(stderr, "FAIL %s: host_media_open_config -> %d\n", label, h);
		return 1;
	}
	for (i = 0; i < g_na; ) {
		uint32_t k, pkt_n = g_aus[i].n;
		int32_t r;
		if (pair_packets && i + 1 < g_na) {
			/* Feed two pictures in one packet */
			uint32_t n0 = g_aus[i].n, n1 = g_aus[i + 1].n;
			for (k = 0; k < n0; k++)
				CTIL_N(host_media_put)((uint32_t)h, k, buf[g_aus[i].at + k]);
			for (k = 0; k < n1; k++)
				CTIL_N(host_media_put)((uint32_t)h, n0 + k, buf[g_aus[i + 1].at + k]);
			pkt_n = n0 + n1;
			i += 2;
		} else {
			for (k = 0; k < pkt_n; k++)
				CTIL_N(host_media_put)((uint32_t)h, k, buf[g_aus[i].at + k]);
			i += 1;
		}
		r = CTIL_N(host_media_decode)((uint32_t)h, pkt_n);
		if (r < 0) {
			fprintf(stderr, "FAIL %s au %d: decode -> %d\n", label, i, r);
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
			fprintf(stderr, "FAIL %s flush: %d\n", label, r);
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
		fprintf(stderr, "FAIL %-18s got=%d want=%d\n", label, got, g_nwant);
		return 1;
	}
	printf("PASS %-18s %2d/%2d frames 0-LSB bit-exact vs XSPE_MEDIA_HOST=lisp\n",
	       label, got, g_nwant);
	return 0;
}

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
		if (!buf) {
			fprintf(stderr, "FAIL %s: cannot open in %s\n", streams[si], dir);
			return 1;
		}
		fail += run_stream_buf(streams[si], buf, n, 0);
		free(buf);
	}

	/* Regression 1: two IDRs with B pictures back-to-back in one stream (b_cabac.h264 x 2) */
	{
		uint32_t n = 0;
		uint8_t *one = read_file(dir, "b_cabac.h264", &n);
		if (!one) {
			fprintf(stderr, "FAIL b_cabac_x2: cannot open in %s\n", dir);
			return 1;
		}
		uint8_t *two = (uint8_t *)calloc(1, (size_t)n * 2u + 64u);
		if (!two) {
			free(one);
			return 1;
		}
		memcpy(two, one, n);
		memcpy(two + n, one, n);
		fail += run_stream_buf("b_cabac_x2", two, n * 2u, 0);
		free(two);
		free(one);
	}

	/* Regression 2: two pictures in one packet (p_cabac.h264 paired AUs) */
	{
		uint32_t n = 0;
		uint8_t *buf = read_file(dir, "p_cabac.h264", &n);
		if (!buf) {
			fprintf(stderr, "FAIL p_cabac_2pic: cannot open in %s\n", dir);
			return 1;
		}
		fail += run_stream_buf("p_cabac_2pic", buf, n, 1);
		free(buf);
	}

	/* Regression 3: exercise single-image layered DPB (+ distinct output when supported) */
	if (CTIL_N(medvk_test_set_mode)(1, 1) || CTIL_N(medvk_test_set_mode)(1, 0)) {
		uint32_t n = 0;
		uint8_t *buf = read_file(dir, "b_cabac.h264", &n);
		if (!buf) {
			fprintf(stderr, "FAIL b_cabac_layered: cannot open in %s\n", dir);
			return 1;
		}
		fail += run_stream_buf("b_cabac_layered", buf, n, 0);
		free(buf);
		CTIL_N(medvk_test_set_mode)(0, 0);
	}

	/* Slice 2: live VK_KHR_video_decode_h265 (HEVC Main IDR + P + B reorder) */
	if (CTIL_N(medvk_probe_h265)()) {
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
		uint32_t hlen = 0, at = 0, unit = 0, ulen = 0, start = 0;
		uint8_t *hbuf = read_file(dir, "hevc_main_b.h265", &hlen);
		uint32_t ao[64], al[64];
		int nau = 0, slice = 0, fi = 0, ai, hbad = 0;
		int32_t hh;
		if (!hbuf) {
			fprintf(stderr, "FAIL hevc_main_b.h265: cannot open in %s\n", dir);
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
		hh = CTIL_N(host_media_open_config)(CTIL_MEDIA_H265, 0, 0, 0, 0, 0);
		if (hh < 0) {
			fprintf(stderr, "FAIL hevc_main_b: open failed (%d)\n", hh);
			free(hbuf);
			return 1;
		}
		for (ai = 0; ai < nau; ai++) {
			uint32_t k;
			int32_t r;
			for (k = 0; k < al[ai]; k++)
				CTIL_N(host_media_put)((uint32_t)hh, k, hbuf[ao[ai] + k]);
			r = CTIL_N(host_media_decode)((uint32_t)hh, al[ai]);
			if (r < 0) {
				fprintf(stderr, "FAIL hevc_main_b AU %d decode: %d\n", ai, r);
				hbad = 1;
				break;
			}
			if (r > 0) {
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
				if (fi >= 8 || w != 256 || h != 192 || hy != hevc_want[fi][0] ||
				    hu != hevc_want[fi][1] || hv != hevc_want[fi][2]) {
					fprintf(stderr, "FAIL hevc_main_b frame %d mismatch\n", fi);
					hbad = 1;
				}
				fi++;
			}
		}
		while (!hbad) {
			int32_t r = CTIL_N(host_media_flush)((uint32_t)hh);
			if (r < 0) {
				fprintf(stderr, "FAIL hevc_main_b flush: %d\n", r);
				hbad = 1;
				break;
			}
			if (r == 0)
				break;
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
				if (fi >= 8 || w != 256 || h != 192 || hy != hevc_want[fi][0] ||
				    hu != hevc_want[fi][1] || hv != hevc_want[fi][2]) {
					fprintf(stderr, "FAIL hevc_main_b flush frame %d mismatch\n", fi);
					hbad = 1;
				}
				fi++;
			}
		}
		CTIL_N(host_media_close)((uint32_t)hh);
		free(hbuf);
		if (hbad || fi != 8) {
			fprintf(stderr, "FAIL hevc_main_b.h265 got=%d want=8\n", fi);
			fail++;
		} else {
			printf("PASS %-18s %2d/ 8 frames 0-LSB bit-exact HEVC Main IDR+P+B\n", "hevc_main_b.h265", fi);
		}
	}

	/* Slice 3: Live GPU VK_KHR_video_decode_av1 (128x128 SMPTE bars OBU) */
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
		int32_t ah = CTIL_N(host_media_open_config)(CTIL_MEDIA_AV1, 0, 0, 0, 0, 0);
		if (ah == CTIL_MEDIA_UNBUILT) {
			printf("SKIP av1_128x128: host GPU/SDK lacks VK_KHR_video_decode_av1 (UNBUILT fallback OK)\n");
		} else if (ah < 0) {
			fprintf(stderr, "FAIL av1_128x128: open error %d\n", ah);
			fail++;
		} else {
			uint32_t k, x, y;
			int32_t r;
			for (k = 0; k < sizeof av1_128x128_obu; k++)
				CTIL_N(host_media_put)((uint32_t)ah, k, av1_128x128_obu[k]);
			r = CTIL_N(host_media_decode)((uint32_t)ah, (uint32_t)sizeof av1_128x128_obu);
			if (r != 1 || CTIL_N(media).width[ah] != 128u || CTIL_N(media).height[ah] != 128u ||
			    !CTIL_N(media).plane[0][ah] || !CTIL_N(media).plane[1][ah]) {
				fprintf(stderr, "FAIL av1_128x128: decode r=%d (%ux%u)\n",
					r, CTIL_N(media).width[ah], CTIL_N(media).height[ah]);
				fail++;
			} else {
				uint64_t hy = 14695981039346656037ULL, hu = 14695981039346656037ULL, hv = 14695981039346656037ULL;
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
				if (hy != 0x9659fe307a9b74adULL || hu != 0xfa69796398cc9095ULL || hv != 0x97631072bd04253dULL) {
					fprintf(stderr, "FAIL av1_128x128: hash mismatch got=(%llx,%llx,%llx)\n",
						(unsigned long long)hy, (unsigned long long)hu, (unsigned long long)hv);
					fail++;
				} else {
					printf("PASS %-18s  1/ 1 frame 0-LSB bit-exact on live VK_KHR_video_decode_av1\n",
					       "av1_128x128");
				}
			}
			CTIL_N(host_media_close)((uint32_t)ah);
		}
	}

	/* VP9 live GPU decode (128x128 keyframe + inter + show_existing_frame + SNXV + Profile 2 & resize guards)
	 * verified 0-LSB bit-exact against lowered pure-Lisp VP9 oracle (src/lib/media/vp9.lisp). */
	if (CTIL_N(medvk_probe_vp9)()) {
		static const uint8_t vp9_f0[44] = {
			0x82, 0x49, 0x83, 0x42, 0x00, 0x07, 0xf0, 0x07, 0xf6, 0x00, 0x38, 0x24, 0x1c, 0x18, 0x42, 0x00,
			0x00, 0x30, 0x60, 0x00, 0x00, 0x67, 0x3f, 0xff, 0xfe, 0x69, 0x95, 0xff, 0xff, 0xff, 0xfe, 0x99,
			0x6b, 0xff, 0xff, 0xff, 0xff, 0x62, 0x98, 0x1d, 0x45, 0x41, 0x42, 0x00
		};
		static const uint8_t vp9_f1[16] = {
			0x86, 0x00, 0x40, 0x92, 0x9c, 0x00, 0x49, 0x40, 0x00, 0x03, 0x20, 0x00, 0x00, 0x5a, 0x04, 0x80
		};
		static const uint8_t vp9_se[1] = {0x88u};
		uint8_t combined[sizeof(vp9_f0) + sizeof(vp9_f1) + sizeof(vp9_se)];
		uint8_t snxv_buf[CTIL_MEDIA_NVDEC_VP9_HDR + sizeof(vp9_f0)];
		uint8_t p2_buf[sizeof(vp9_f0)];
		int32_t vh;
		int fi;
		uint32_t bi;

		memcpy(combined, vp9_f0, sizeof(vp9_f0));
		memcpy(combined + sizeof(vp9_f0), vp9_f1, sizeof(vp9_f1));
		memcpy(combined + sizeof(vp9_f0) + sizeof(vp9_f1), vp9_se, sizeof(vp9_se));
		g_buf = combined;
		g_aus[0].at = 0; g_aus[0].n = sizeof(vp9_f0);
		g_aus[1].at = sizeof(vp9_f0); g_aus[1].n = sizeof(vp9_f1);
		g_aus[2].at = sizeof(vp9_f0) + sizeof(vp9_f1); g_aus[2].n = sizeof(vp9_se);
		g_na = 3; g_ai = 0; g_nwant = 0;
		if (CTIL_N(vp9_lisp_run_stream)() != 0 || g_nwant != 3) {
			fprintf(stderr, "FAIL vp9_128x128: pure-Lisp VP9 oracle failed (nwant=%d)\n", g_nwant);
			fail++;
		} else {
			/* align == 1 (NVDEC decode-order SNXV) must decline HW VP9 so :media-hw falls back */
			if (CTIL_N(host_media_open_config)(CTIL_MEDIA_VP9, 0, 0, 1, 0, 0) != CTIL_MEDIA_UNBUILT) {
				fprintf(stderr, "FAIL vp9_128x128: align=1 did not return CTIL_MEDIA_UNBUILT\n");
				fail++;
			}
			vh = CTIL_N(host_media_open_config)(CTIL_MEDIA_VP9, 0, 0, 0, 0, 0);
			if (vh < 0) {
				fprintf(stderr, "FAIL vp9_128x128: open failed (%d)\n", vh);
				fail++;
			} else {
				int vbad = 0;
				for (fi = 0; fi < 3; fi++) {
					for (bi = 0; bi < g_aus[fi].n; bi++)
						CTIL_N(host_media_put)((uint32_t)vh, bi, combined[g_aus[fi].at + bi]);
					if (CTIL_N(host_media_decode)((uint32_t)vh, g_aus[fi].n) != 1 ||
					    compare_vk_frame((uint32_t)vh, fi) != 0)
						vbad = 1;
				}
				/* SNXV-prefixed keyframe */
				memset(snxv_buf, 0, sizeof snxv_buf);
				snxv_buf[0] = 0x56; snxv_buf[1] = 0x58; snxv_buf[2] = 0x4E; snxv_buf[3] = 0x53;
				memcpy(snxv_buf + CTIL_MEDIA_NVDEC_VP9_HDR, vp9_f0, sizeof(vp9_f0));
				for (bi = 0; bi < sizeof(snxv_buf); bi++)
					CTIL_N(host_media_put)((uint32_t)vh, bi, snxv_buf[bi]);
				if (CTIL_N(host_media_decode)((uint32_t)vh, sizeof(snxv_buf)) != 1 ||
				    compare_vk_frame((uint32_t)vh, 0) != 0)
					vbad = 1;
				/* Neon Guard #2: Profile 2 (10-bit) -> CTIL_MEDIA_UNBUILT */
				memcpy(p2_buf, vp9_f0, sizeof(vp9_f0));
				p2_buf[0] = 0x92u;
				for (bi = 0; bi < sizeof(p2_buf); bi++)
					CTIL_N(host_media_put)((uint32_t)vh, bi, p2_buf[bi]);
				if (CTIL_N(host_media_decode)((uint32_t)vh, sizeof(p2_buf)) != CTIL_MEDIA_UNBUILT)
					vbad = 1;
				/* Non-keyframe upward resize (128x128 -> 256x256) -> CTIL_MEDIA_UNBUILT */
				{
					uint8_t up_buf[24];
					uint32_t bp = 33, k, v = 255u;
					memset(up_buf, 0, sizeof up_buf);
					up_buf[0] = 0x86u;
					for (k = 0; k < 16; k++, bp++)
						if ((v >> (15u - k)) & 1u) up_buf[bp >> 3] |= (uint8_t)(1u << (7u - (bp & 7u)));
					for (k = 0; k < 16; k++, bp++)
						if ((v >> (15u - k)) & 1u) up_buf[bp >> 3] |= (uint8_t)(1u << (7u - (bp & 7u)));
					for (bi = 0; bi < sizeof(up_buf); bi++)
						CTIL_N(host_media_put)((uint32_t)vh, bi, up_buf[bi]);
					if (CTIL_N(host_media_decode)((uint32_t)vh, sizeof(up_buf)) != CTIL_MEDIA_UNBUILT)
						vbad = 1;
				}
				CTIL_N(host_media_close)((uint32_t)vh);
				if (vbad) {
					fprintf(stderr, "FAIL vp9_128x128\n");
					fail++;
				} else {
					printf("PASS %-18s  4/4 frames (kf+inter+show_existing+SNXV) 0-LSB bit-exact vs XSPE_MEDIA_HOST=lisp\n",
					       "vp9_128x128");
				}
			}
		}
	} else {
		printf("SKIP vp9_128x128: host GPU lacks VK_KHR_video_decode_vp9\n");
	}

	if (fail) {
		fprintf(stderr, "media_vkvideo: %d stream failures\n", fail);
		return 1;
	}
	printf("PASS: media_vkvideo (all 12 streams + b_cabac_x2 + p_cabac_2pic 0-LSB bit-exact on live GPU, zero FFmpeg)\n");
	return 0;
}
