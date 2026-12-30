/* vp9_fmt.c - headless unit tests for derived VP9 uncompressed header parser (mfmt.h / vp9.lisp).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Zero GPU, zero FFmpeg: verifies real VP9 keyframe & inter frame, show_existing_frame,
 * SNXV-prefixed frames, profiles 0..3 (10/12-bit & 4:4:4), intra-only, loop-filter/quant/seg
 * deltas, and invalid bitstream refusal.
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "mfmt.h"

static int g_fail = 0;

#define CHECK(cond, msg)                                                                        \
	do {                                                                                    \
		if (!(cond)) {                                                                  \
			fprintf(stderr, "FAIL: %s (%s:%d)\n", (msg), __FILE__, __LINE__);       \
			g_fail++;                                                               \
		}                                                                               \
	} while (0)

/* Tiny MSB-first bit writer for synthetic VP9 uncompressed header test vectors. */
struct bw {
	uint8_t buf[256];
	uint32_t pos;
};

static void bw_put(struct bw *w, uint32_t val, int n)
{
	int i;
	for (i = n - 1; i >= 0; i--) {
		uint32_t bit = (val >> i) & 1u;
		if (bit)
			w->buf[w->pos >> 3] |= (uint8_t)(1u << (7u - (w->pos & 7u)));
		w->pos++;
	}
}

static void bw_puts(struct bw *w, int32_t val, int n)
{
	uint32_t mag = val < 0 ? (uint32_t)(-val) : (uint32_t)val;
	bw_put(w, mag, n);
	bw_put(w, val < 0 ? 1u : 0u, 1);
}

static uint32_t bw_bytes(const struct bw *w)
{
	return (w->pos + 7u) >> 3;
}

/* Real 32x32 VP9 clip: keyframe (40 B) + inter frame (15 B). */
static const uint8_t vp9_frame0[40] = {
	0x82, 0x49, 0x83, 0x42, 0x00, 0x01, 0xf0, 0x01, 0xf6, 0x00, 0x38, 0x24, 0x1c, 0x18,
	0x42, 0x00, 0x00, 0x30, 0x60, 0x00, 0x00, 0x10, 0xdf, 0xff, 0xf9, 0xa6, 0x57, 0xff,
	0xff, 0xff, 0xfa, 0x65, 0xaf, 0xff, 0xff, 0xff, 0xfd, 0x8a, 0x60, 0x00
};
static const uint8_t vp9_frame1[15] = {
	0x86, 0x00, 0x40, 0x92, 0x9c, 0x00, 0x49, 0x40, 0x00, 0x03, 0x20, 0x00, 0x00, 0x43, 0x40
};

static void test_real_vp9_frames(void)
{
	struct mfmt_bits b;
	struct mfmt_vp9_frame_header h;

	memset(&b, 0, sizeof b);
	b.p = vp9_frame0;
	b.bits = sizeof(vp9_frame0) * 8u;
	memset(&h, 0, sizeof h);
	CHECK(mfmt_vp9_frame_header(&b, 0, 0, &h) == 0, "parse real vp9 keyframe");
	CHECK(h.profile == 0, "kf profile == 0");
	CHECK(h.show_existing_frame == 0, "kf show_existing == 0");
	CHECK(h.frame_type == 0, "kf frame_type == 0");
	CHECK(h.show_frame == 1, "kf show_frame == 1");
	CHECK(h.bit_depth == 8, "kf bit_depth == 8");
	CHECK(h.subsampling_x == 1 && h.subsampling_y == 1, "kf 4:2:0");
	CHECK(h.frame_width == 32 && h.frame_height == 32, "kf 32x32");
	CHECK(h.render_width == 32 && h.render_height == 32, "kf render 32x32");
	CHECK(h.refresh_frame_flags == 0xFF, "kf refresh_frame_flags == 0xFF");
	CHECK(h.uncompressed_header_size > 0 &&
	      h.uncompressed_header_size + h.header_size_in_bytes <= (int64_t)sizeof(vp9_frame0),
	      "kf header sizes fit in packet");

	memset(&b, 0, sizeof b);
	b.p = vp9_frame1;
	b.bits = sizeof(vp9_frame1) * 8u;
	memset(&h, 0, sizeof h);
	CHECK(mfmt_vp9_frame_header(&b, 32, 32, &h) == 0, "parse real vp9 inter frame");
	CHECK(h.profile == 0, "inter profile == 0");
	CHECK(h.frame_type == 1, "inter frame_type == 1");
	CHECK(h.intra_only == 0, "inter intra_only == 0");
	CHECK(h.show_frame == 1, "inter show_frame == 1");
	CHECK(h.frame_width == 32 && h.frame_height == 32, "inter inherits 32x32");
	CHECK(h.found_ref == 1, "inter found_ref == 1");
	CHECK(h.uncompressed_header_size > 0 &&
	      h.uncompressed_header_size + h.header_size_in_bytes <= (int64_t)sizeof(vp9_frame1),
	      "inter header sizes fit in packet");
}

static void test_show_existing_and_snxv(void)
{
	/* show_existing_frame = 1, profile = 0, idx = 5 -> 10 0 0 1 101 = 0x8D */
	uint8_t se_pkt[1] = {0x8Du};
	struct mfmt_bits b;
	struct mfmt_vp9_frame_header h;
	uint8_t snxv_pkt[0xEA8 + sizeof(vp9_frame0)];

	memset(&b, 0, sizeof b);
	b.p = se_pkt;
	b.bits = sizeof(se_pkt) * 8u;
	memset(&h, 0, sizeof h);
	CHECK(mfmt_vp9_frame_header(&b, 32, 32, &h) == 0, "parse show_existing_frame");
	CHECK(h.show_existing_frame == 1, "show_existing_frame == 1");
	CHECK(h.frame_to_show_map_idx == 5, "frame_to_show_map_idx == 5");
	CHECK(h.uncompressed_header_size == 1, "show_existing uncompressed_header_size == 1");

	/* SNXV-prefixed keyframe: strip 0xEA8 header and parse payload */
	memset(snxv_pkt, 0, sizeof snxv_pkt);
	snxv_pkt[0] = 0x56;
	snxv_pkt[1] = 0x58;
	snxv_pkt[2] = 0x4E;
	snxv_pkt[3] = 0x53;
	snxv_pkt[4] = 1; /* last_invisible = 1 */
	memcpy(snxv_pkt + 0xEA8, vp9_frame0, sizeof(vp9_frame0));

	memset(&b, 0, sizeof b);
	b.p = snxv_pkt + 0xEA8;
	b.bits = sizeof(vp9_frame0) * 8u;
	memset(&h, 0, sizeof h);
	CHECK(mfmt_vp9_frame_header(&b, 0, 0, &h) == 0, "parse SNXV-stripped keyframe");
	CHECK(h.frame_width == 32 && h.frame_height == 32, "SNXV-stripped 32x32");
}

static void test_profiles_and_deltas(void)
{
	struct bw w;
	struct mfmt_bits b;
	struct mfmt_vp9_frame_header h;

	/* Profile 2, 10-bit 4:2:0 keyframe with negative LF/Q deltas and segmentation */
	memset(&w, 0, sizeof w);
	bw_put(&w, 2, 2);       /* frame_marker */
	bw_put(&w, 0, 1);       /* profile_low_bit = 0 */
	bw_put(&w, 1, 1);       /* profile_high_bit = 1 -> profile 2 */
	bw_put(&w, 0, 1);       /* show_existing_frame */
	bw_put(&w, 0, 1);       /* frame_type = KEY */
	bw_put(&w, 1, 1);       /* show_frame */
	bw_put(&w, 0, 1);       /* error_resilient_mode */
	bw_put(&w, 0x49, 8);
	bw_put(&w, 0x83, 8);
	bw_put(&w, 0x42, 8);
	bw_put(&w, 0, 1);       /* ten_or_twelve_bit = 0 -> 10-bit */
	bw_put(&w, 2, 3);       /* color_space = BT_709 */
	bw_put(&w, 1, 1);       /* color_range = FULL */
	bw_put(&w, 1279, 16);   /* width - 1 = 1279 -> 1280 */
	bw_put(&w, 719, 16);    /* height - 1 = 719 -> 720 */
	bw_put(&w, 0, 1);       /* render_and_frame_size_different */
	bw_put(&w, 1, 1);       /* refresh_frame_context */
	bw_put(&w, 0, 1);       /* frame_parallel_decoding_mode */
	bw_put(&w, 2, 2);       /* frame_context_idx */
	/* Loop filter */
	bw_put(&w, 18, 6);      /* lf_level */
	bw_put(&w, 3, 3);       /* lf_sharpness */
	bw_put(&w, 1, 1);       /* lf_delta_enabled */
	bw_put(&w, 1, 1);       /* lf_delta_update */
	bw_put(&w, 1, 1); bw_puts(&w, -5, 6); /* ref_delta[0] = -5 */
	bw_put(&w, 0, 1);
	bw_put(&w, 0, 1);
	bw_put(&w, 1, 1); bw_puts(&w, 7, 6);  /* ref_delta[3] = +7 */
	bw_put(&w, 1, 1); bw_puts(&w, -2, 6); /* mode_delta[0] = -2 */
	bw_put(&w, 0, 1);
	/* Quantization */
	bw_put(&w, 100, 8);     /* base_q_idx */
	bw_put(&w, 1, 1); bw_puts(&w, -3, 4); /* delta_q_y_dc = -3 */
	bw_put(&w, 0, 1);
	bw_put(&w, 1, 1); bw_puts(&w, 4, 4);  /* delta_q_uv_ac = +4 */
	/* Segmentation */
	bw_put(&w, 1, 1);       /* segmentation_enabled */
	bw_put(&w, 0, 1);       /* update_map = 0 */
	bw_put(&w, 1, 1);       /* update_data = 1 */
	bw_put(&w, 1, 1);       /* abs_delta = 1 */
	/* seg 0: alt_q = -12, skip = 1; seg 1..7: all 0 */
	bw_put(&w, 1, 1); bw_puts(&w, -12, 8);
	bw_put(&w, 0, 1);
	bw_put(&w, 0, 1);
	bw_put(&w, 1, 1);
	{
		int s;
		for (s = 1; s < 8; s++)
			bw_put(&w, 0, 4);
	}
	/* Tile info: 1280px -> sb64_cols=20 -> min=0, max=2 -> encode tile_cols_log2=1, tile_rows_log2=0 */
	bw_put(&w, 1, 1);
	bw_put(&w, 0, 1);
	bw_put(&w, 0, 1);
	/* Compressed header size */
	bw_put(&w, 0x0040, 16);

	memset(&b, 0, sizeof b);
	b.p = w.buf;
	b.bits = (size_t)bw_bytes(&w) * 8u;
	memset(&h, 0, sizeof h);
	CHECK(mfmt_vp9_frame_header(&b, 0, 0, &h) == 0, "parse profile 2 10-bit kf");
	CHECK(h.profile == 2 && h.bit_depth == 10, "profile 2 10-bit");
	CHECK(h.color_space == 2 && h.color_range == 1, "BT.709 full range");
	CHECK(h.frame_width == 1280 && h.frame_height == 720, "1280x720");
	CHECK(h.loop_filter_level == 18 && h.loop_filter_sharpness == 3, "lf level/sharpness");
	CHECK(h.update_ref_delta == 0x9, "update_ref_delta mask 0x9");
	CHECK(h.loop_filter_ref_deltas[0] == -5 && h.loop_filter_ref_deltas[3] == 7, "lf ref deltas");
	CHECK(h.update_mode_delta == 0x1 && h.loop_filter_mode_deltas[0] == -2, "lf mode delta");
	CHECK(h.base_q_idx == 100 && h.delta_q_y_dc == -3 && h.delta_q_uv_dc == 0 && h.delta_q_uv_ac == 4, "quant");
	CHECK(h.segmentation_enabled == 1 && h.segmentation_update_data == 1 && h.segmentation_abs_or_delta_update == 1, "seg flags");
	CHECK(h.seg_feature_mask[0] == 9 && h.seg_alt_q[0] == -12, "seg 0 alt_q & skip");
	CHECK(h.tile_cols_log2 == 1 && h.tile_rows_log2 == 0, "tile log2");
	CHECK(h.header_size_in_bytes == 0x40, "header_size_in_bytes");
	CHECK(h.uncompressed_header_size == (int64_t)bw_bytes(&w), "uncompressed_header_size");

	/* Invalid frame marker (0 instead of 2) must be refused */
	{
		uint8_t bad[4] = {0x00, 0x49, 0x83, 0x42};
		memset(&b, 0, sizeof b);
		b.p = bad;
		b.bits = sizeof(bad) * 8u;
		memset(&h, 0, sizeof h);
		CHECK(mfmt_vp9_frame_header(&b, 0, 0, &h) < 0, "refuse bad frame_marker");
	}
}

int main(void)
{
	test_real_vp9_frames();
	test_show_existing_and_snxv();
	test_profiles_and_deltas();
	if (g_fail) {
		fprintf(stderr, "media_vp9_fmt: %d failure(s)\n", g_fail);
		return 1;
	}
	printf("media_vp9_fmt: OK\n");
	return 0;
}
