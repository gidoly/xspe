/* av1_fmt.c - headless unit tests for derived AV1 OBU / sequence header / frame header parsers (mfmt.h).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Tests:
 *   1. AV1 bit-reader primitives: leb128, uvlc, ns, su (including malformed/overflow/truncation checks).
 *   2. Bounds-safe OBU framing (mfmt_av1_obu_next): forbidden bit, truncated ext, truncated/overlong/overflowing
 *      leb128, and prefix-truncation fuzz across sequence and frame headers (zero OOB reads).
 *   3. Four AOMedia edge cases:
 *      - Non-macroblock-aligned 66x66 (av1-1-b8-01-size-66x66)
 *      - Inter MV + show_existing_frame + ref_frame_idx + use_ref_frame_mvs (av1-1-b8-05-mv)
 *      - Film grain synthesis params (av1-1-b8-23-film_grain-50)
 *      - Monochrome mono_chrome == 1 (av1-1-b8-24-monochrome)
 *   4. 10-bit Profile 0 + 2x2 multi-tile frame header.
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "mfmt.h"

static int g_fail = 0;

#define CHECK(cond, msg)                                                                                   \
	do {                                                                                               \
		if (!(cond)) {                                                                             \
			fprintf(stderr, "FAIL (%s:%d): %s\n", __FILE__, __LINE__, (msg));                  \
			g_fail++;                                                                          \
		}                                                                                          \
	} while (0)

struct bw {
	uint8_t buf[512];
	uint32_t bits;
};

static void bw_init(struct bw *w)
{
	memset(w, 0, sizeof *w);
}

static void bw_u(struct bw *w, uint32_t v, uint32_t n)
{
	uint32_t i;
	for (i = 0; i < n; i++) {
		uint32_t bit = (v >> (n - 1u - i)) & 1u;
		uint32_t pos = w->bits++;
		if (bit)
			w->buf[pos >> 3] |= (uint8_t)(1u << (7u - (pos & 7u)));
	}
}

static void bw_su(struct bw *w, int32_t v, uint32_t n)
{
	uint32_t mask = (n == 32u) ? 0xFFFFFFFFu : ((1u << n) - 1u);
	bw_u(w, (uint32_t)v & mask, n);
}

static void bw_ns(struct bw *w, uint32_t v, uint32_t n)
{
	uint32_t bits = 0, x = n, m;
	if (n <= 1u)
		return;
	while (x > 0u) {
		x >>= 1;
		bits++;
	}
	m = (1u << bits) - n;
	if (v < m) {
		bw_u(w, v, bits - 1u);
	} else {
		uint32_t adj = v + m;
		bw_u(w, adj >> 1, bits - 1u);
		bw_u(w, adj & 1u, 1u);
	}
}

static void bw_align(struct bw *w)
{
	while (w->bits & 7u)
		bw_u(w, 0, 1);
}

static uint32_t bw_bytes(const struct bw *w)
{
	return (w->bits + 7u) >> 3;
}

static uint32_t wrap_obu(uint8_t *dst, uint32_t obu_type, const uint8_t *pay, uint32_t plen)
{
	uint32_t o = 0;
	uint32_t v = plen;
	dst[o++] = (uint8_t)((obu_type << 3) | 0x02u); /* obu_has_size_field = 1 */
	do {
		uint8_t b = (uint8_t)(v & 0x7Fu);
		v >>= 7;
		if (v)
			b |= 0x80u;
		dst[o++] = b;
	} while (v);
	if (plen)
		memcpy(dst + o, pay, plen);
	return o + plen;
}

static int parse_fh(const uint8_t *pay, uint32_t plen, const struct mfmt_av1_seq_header *sh, int64_t skip_allowed,
		    struct mfmt_av1_frame_header *fh)
{
	struct mfmt_bits b = {pay, plen * 8u, 0, 0, 0, NULL};
	return mfmt_av1_frame_header(
		&b, sh->reduced_still_picture_header, sh->decoder_model_info_present_flag,
		sh->frame_id_numbers_present_flag, sh->id_len, (int64_t)sh->delta_frame_id_length_minus_2 + 2,
		(int64_t)sh->frame_width_bits_minus_1 + 1, (int64_t)sh->frame_height_bits_minus_1 + 1,
		sh->max_frame_width, sh->max_frame_height, sh->use_128x128_superblock, sh->enable_order_hint,
		sh->order_hint_bits, sh->enable_superres, sh->enable_cdef, sh->enable_restoration,
		sh->enable_warped_motion, sh->enable_ref_frame_mvs, sh->seq_force_screen_content_tools,
		sh->seq_force_integer_mv, sh->cc_mono_chrome, sh->cc_separate_uv_delta_q, sh->cc_subsampling_x,
		sh->cc_subsampling_y, sh->film_grain_params_present, skip_allowed, fh);
}

/* ---- 1. Bit-reader primitives ---- */
static void test_primitives(void)
{
	/* leb128 */
	{
		const uint8_t ok1[] = {0x00};
		const uint8_t ok2[] = {0x85, 0x02}; /* 5 + (2 << 7) = 261 */
		const uint8_t ok_max[] = {0xFF, 0xFF, 0xFF, 0xFF, 0x0F}; /* UINT32_MAX */
		const uint8_t bad_ovf[] = {0xFF, 0xFF, 0xFF, 0xFF, 0x10}; /* 2^32 */
		const uint8_t bad_long[] = {0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x01};
		const uint8_t bad_trunc[] = {0x80, 0x81};
		struct mfmt_bits b;

		b = (struct mfmt_bits){ok1, 8, 0, 0, 0, NULL};
		CHECK(mfmt_leb128(&b) == 0 && !b.err, "leb128(0)");

		b = (struct mfmt_bits){ok2, 16, 0, 0, 0, NULL};
		CHECK(mfmt_leb128(&b) == 261 && !b.err, "leb128(261)");

		b = (struct mfmt_bits){ok_max, 40, 0, 0, 0, NULL};
		CHECK(mfmt_leb128(&b) == (int64_t)UINT32_MAX && !b.err, "leb128(UINT32_MAX)");

		b = (struct mfmt_bits){bad_ovf, 40, 0, 0, 0, NULL};
		(void)mfmt_leb128(&b);
		CHECK(b.err != 0, "leb128(>UINT32_MAX) must err");

		b = (struct mfmt_bits){bad_long, 72, 0, 0, 0, NULL};
		(void)mfmt_leb128(&b);
		CHECK(b.err != 0, "leb128(>8 bytes) must err");

		b = (struct mfmt_bits){bad_trunc, 16, 0, 0, 0, NULL};
		(void)mfmt_leb128(&b);
		CHECK(b.err != 0, "leb128(truncated) must err");
	}
	/* uvlc */
	{
		struct bw w;
		struct mfmt_bits b;
		bw_init(&w);
		bw_u(&w, 1, 1);    /* 0 */
		bw_u(&w, 0x2, 3);  /* 0 1 0 -> 1 */
		bw_u(&w, 0x3, 3);  /* 0 1 1 -> 2 */
		bw_u(&w, 0x04, 5); /* 00 1 00 -> 3 */
		b = (struct mfmt_bits){w.buf, w.bits, 0, 0, 0, NULL};
		CHECK(mfmt_uvlc(&b) == 0 && !b.err, "uvlc(0)");
		CHECK(mfmt_uvlc(&b) == 1 && !b.err, "uvlc(1)");
		CHECK(mfmt_uvlc(&b) == 2 && !b.err, "uvlc(2)");
		CHECK(mfmt_uvlc(&b) == 3 && !b.err, "uvlc(3)");

		/* z == 32 -> UINT32_MAX without reading trailing value bits ([AV1] 4.10.3) */
		bw_init(&w);
		bw_u(&w, 0, 32);
		bw_u(&w, 1, 1);
		b = (struct mfmt_bits){w.buf, w.bits, 0, 0, 0, NULL};
		CHECK(mfmt_uvlc(&b) == (int64_t)UINT32_MAX && !b.err && b.pos == 33u, "uvlc(z==32)->UINT32_MAX");

		/* z > 32 -> error */
		bw_init(&w);
		bw_u(&w, 0, 32);
		bw_u(&w, 0, 1);
		bw_u(&w, 1, 1);
		b = (struct mfmt_bits){w.buf, w.bits, 0, 0, 0, NULL};
		(void)mfmt_uvlc(&b);
		CHECK(b.err != 0, "uvlc(z>32) must err");

		/* truncated uvlc (missing value bits / missing stop bit) -> error */
		bw_init(&w);
		bw_u(&w, 0, 2);
		bw_u(&w, 1, 1);
		bw_u(&w, 0, 1); /* needs 2 value bits, only 1 present */
		b = (struct mfmt_bits){w.buf, w.bits, 0, 0, 0, NULL};
		(void)mfmt_uvlc(&b);
		CHECK(b.err != 0, "uvlc(truncated value) must err");

		bw_init(&w);
		bw_u(&w, 0, 4); /* no stop bit */
		b = (struct mfmt_bits){w.buf, w.bits, 0, 0, 0, NULL};
		(void)mfmt_uvlc(&b);
		CHECK(b.err != 0, "uvlc(truncated zeros) must err");
	}
	/* ns(n) */
	{
		/* ns(3): 0->0 (1 bit), 1->10 (2 bits), 2->11 (2 bits) */
		const uint8_t d[] = {0x58}; /* 0 | 10 | 11 | 000 */
		struct mfmt_bits b = {d, 8, 0, 0, 0, NULL};
		CHECK(mfmt_ns(&b, 3) == 0 && !b.err, "ns(3)->0");
		CHECK(mfmt_ns(&b, 3) == 1 && !b.err, "ns(3)->1");
		CHECK(mfmt_ns(&b, 3) == 2 && !b.err, "ns(3)->2");
		CHECK(mfmt_ns(&b, 1) == 0 && !b.err, "ns(1)->0");
		(void)mfmt_ns(&b, 0);
		CHECK(b.err != 0, "ns(0) must err");
	}
	/* su(n) */
	{
		struct bw w;
		struct mfmt_bits b;
		bw_init(&w);
		bw_su(&w, -64, 7);
		bw_su(&w, -1, 7);
		bw_su(&w, 63, 7);
		b = (struct mfmt_bits){w.buf, w.bits, 0, 0, 0, NULL};
		CHECK(mfmt_su(&b, 7) == -64 && !b.err, "su(7)->-64");
		CHECK(mfmt_su(&b, 7) == -1 && !b.err, "su(7)->-1");
		CHECK(mfmt_su(&b, 7) == 63 && !b.err, "su(7)->63");
	}
}

/* ---- 2. Malformed & truncated OBU bounds-safety ---- */
static void test_malformed_obu(void)
{
	uint32_t at = 0, unit = 0, len = 0, otype = 0;

	/* empty */
	CHECK(mfmt_av1_obu_next(NULL, 0, &at, &unit, &len, &otype) == 0, "empty OBU EOF");

	/* forbidden bit set */
	{
		const uint8_t bad[] = {0x8A, 0x00};
		at = 0;
		CHECK(mfmt_av1_obu_next(bad, sizeof bad, &at, &unit, &len, &otype) == -1, "forbidden bit");
	}
	/* extension flag set with 0 bytes left */
	{
		const uint8_t bad[] = {0x0E};
		at = 0;
		CHECK(mfmt_av1_obu_next(bad, sizeof bad, &at, &unit, &len, &otype) == -1, "truncated ext");
	}
	/* truncated leb128 */
	{
		const uint8_t bad[] = {0x0A, 0x80, 0x81};
		at = 0;
		CHECK(mfmt_av1_obu_next(bad, sizeof bad, &at, &unit, &len, &otype) == -1, "truncated leb128");
	}
	/* overlong >8-byte leb128 */
	{
		const uint8_t bad[] = {0x0A, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x01};
		at = 0;
		CHECK(mfmt_av1_obu_next(bad, sizeof bad, &at, &unit, &len, &otype) == -1, "overlong leb128");
	}
	/* leb128 payload size > remaining buffer */
	{
		const uint8_t bad[] = {0x0A, 0x50, 0x01, 0x02};
		at = 0;
		CHECK(mfmt_av1_obu_next(bad, sizeof bad, &at, &unit, &len, &otype) == -1, "size > remaining");
	}
	/* leb128 0xFFFFFFFF overflow check */
	{
		const uint8_t bad[] = {0x0A, 0xFF, 0xFF, 0xFF, 0xFF, 0x0F, 0x00};
		at = 0;
		CHECK(mfmt_av1_obu_next(bad, sizeof bad, &at, &unit, &len, &otype) == -1, "size u32 max > remaining");
	}
	/* OBU without size field consumes to end */
	{
		const uint8_t ok[] = {0x10, 0xAA, 0xBB, 0xCC}; /* obu_type=2 (TD), has_size=0 */
		at = 0;
		CHECK(mfmt_av1_obu_next(ok, sizeof ok, &at, &unit, &len, &otype) == 1 && otype == 2 && unit == 1 &&
			      len == 3 && at == 4,
		      "no-size OBU consumes to end");
		CHECK(mfmt_av1_obu_next(ok, sizeof ok, &at, &unit, &len, &otype) == 0, "no-size OBU EOF");
	}
}

/* Helper: encode a standard non-reduced AV1 Sequence Header OBU payload */
static void build_seq_header(struct bw *w, uint32_t max_w, uint32_t max_h, uint32_t high_bd, uint32_t mono,
			     uint32_t order_hint_bits, uint32_t ref_mvs, uint32_t warped, uint32_t film_grain)
{
	bw_init(w);
	bw_u(w, 0, 3); /* seq_profile = 0 (Main) */
	bw_u(w, 0, 1); /* still_picture = 0 */
	bw_u(w, 0, 1); /* reduced_still_picture_header = 0 */
	bw_u(w, 0, 1); /* timing_info_present_flag = 0 */
	bw_u(w, 0, 1); /* initial_display_delay_present_flag = 0 */
	bw_u(w, 0, 5); /* operating_points_cnt_minus_1 = 0 */
	bw_u(w, 0, 12); /* operating_point_idc[0] */
	bw_u(w, 4, 5);  /* seq_level_idx[0] = 4 (3.0) */
	bw_u(w, 15, 4); /* frame_width_bits_minus_1 = 15 (16 bits) */
	bw_u(w, 15, 4); /* frame_height_bits_minus_1 = 15 (16 bits) */
	bw_u(w, max_w - 1u, 16);
	bw_u(w, max_h - 1u, 16);
	bw_u(w, 0, 1); /* frame_id_numbers_present_flag = 0 */
	bw_u(w, 0, 1); /* use_128x128_superblock = 0 */
	bw_u(w, 1, 1); /* enable_filter_intra = 1 */
	bw_u(w, 1, 1); /* enable_intra_edge_filter = 1 */
	bw_u(w, 0, 1); /* enable_interintra_compound = 0 */
	bw_u(w, 0, 1); /* enable_masked_compound = 0 */
	bw_u(w, warped, 1);
	bw_u(w, 0, 1); /* enable_dual_filter = 0 */
	bw_u(w, order_hint_bits ? 1u : 0u, 1);
	if (order_hint_bits) {
		bw_u(w, 0, 1); /* enable_jnt_comp */
		bw_u(w, ref_mvs, 1);
	}
	bw_u(w, 1, 1); /* seq_choose_screen_content_tools = 1 */
	bw_u(w, 1, 1); /* seq_choose_integer_mv = 1 */
	if (order_hint_bits)
		bw_u(w, order_hint_bits - 1u, 3);
	bw_u(w, 0, 1); /* enable_superres = 0 */
	bw_u(w, 1, 1); /* enable_cdef = 1 */
	bw_u(w, 1, 1); /* enable_restoration = 1 */
	/* color_config */
	bw_u(w, high_bd, 1);
	bw_u(w, mono, 1);
	bw_u(w, 1, 1); /* color_description_present_flag = 1 */
	bw_u(w, 1, 8); /* CP_BT_709 */
	bw_u(w, 1, 8); /* TC_BT_709 */
	bw_u(w, 1, 8); /* MC_BT_709 */
	if (mono) {
		bw_u(w, 1, 1); /* color_range = full */
	} else {
		bw_u(w, 0, 1); /* color_range = limited */
		bw_u(w, 1, 2); /* chroma_sample_position = CSP_VERTICAL */
		bw_u(w, 0, 1); /* separate_uv_delta_q = 0 */
	}
	bw_u(w, film_grain, 1);
	bw_align(w);
}

/* ---- 3A. Non-macroblock-aligned 66x66 (av1-1-b8-01-size-66x66) + truncation fuzz ---- */
static void test_case_66x66(void)
{
	struct bw sw, fw;
	uint8_t stream[1024];
	uint32_t slen = 0, at = 0, unit = 0, ulen = 0, otype = 0, p;
	struct mfmt_av1_seq_header sh;
	struct mfmt_av1_frame_header fh;
	struct mfmt_bits b;

	build_seq_header(&sw, 66, 66, 0, 0, 0, 0, 0, 0);
	slen += wrap_obu(stream + slen, 1, sw.buf, bw_bytes(&sw)); /* OBU_SEQUENCE_HEADER */

	/* Keyframe 66x66 */
	bw_init(&fw);
	bw_u(&fw, 0, 1); /* show_existing_frame = 0 */
	bw_u(&fw, 0, 2); /* KEY_FRAME */
	bw_u(&fw, 1, 1); /* show_frame = 1 */
	bw_u(&fw, 0, 1); /* disable_cdf_update = 0 */
	bw_u(&fw, 0, 1); /* allow_screen_content_tools = 0 */
	bw_u(&fw, 0, 1); /* frame_size_override_flag = 0 (inherits 66x66) */
	bw_u(&fw, 0, 1); /* render_and_frame_size_different = 0 */
	bw_u(&fw, 0, 1); /* disable_frame_end_update_cdf = 0 */
	/* tile_info (66x66 -> 2x2 64x64 SBs -> max_log2_tile_cols=1, max_log2_tile_rows=1) */
	bw_u(&fw, 1, 1); /* uniform_tile_spacing_flag = 1 */
	bw_u(&fw, 0, 1); /* inc col = 0 -> 1 col */
	bw_u(&fw, 0, 1); /* inc row = 0 -> 1 row */
	/* quantization */
	bw_u(&fw, 40, 8); /* base_q_idx = 40 */
	bw_u(&fw, 0, 1);  /* y_dc delta = 0 */
	bw_u(&fw, 0, 1);  /* u_dc delta = 0 */
	bw_u(&fw, 0, 1);  /* u_ac delta = 0 */
	bw_u(&fw, 0, 1);  /* using_qmatrix = 0 */
	/* segmentation */
	bw_u(&fw, 0, 1); /* seg_enabled = 0 */
	/* delta_q */
	bw_u(&fw, 0, 1); /* delta_q_present = 0 */
	/* loop_filter */
	bw_u(&fw, 10, 6); /* level[0] */
	bw_u(&fw, 10, 6); /* level[1] */
	bw_u(&fw, 5, 6);  /* level[2] */
	bw_u(&fw, 5, 6);  /* level[3] */
	bw_u(&fw, 0, 3);  /* sharpness */
	bw_u(&fw, 0, 1);  /* delta_enabled */
	/* cdef */
	bw_u(&fw, 2, 2); /* damping_minus_3 */
	bw_u(&fw, 0, 2); /* bits = 0 -> 1 entry */
	bw_u(&fw, 3, 4); /* y_pri */
	bw_u(&fw, 1, 2); /* y_sec */
	bw_u(&fw, 2, 4); /* uv_pri */
	bw_u(&fw, 0, 2); /* uv_sec */
	/* lr */
	bw_u(&fw, 0, 2); /* Y none */
	bw_u(&fw, 0, 2); /* U none */
	bw_u(&fw, 0, 2); /* V none */
	/* tx_mode */
	bw_u(&fw, 1, 1); /* TX_MODE_SELECT */
	/* reduced_tx_set */
	bw_u(&fw, 0, 1);
	uint32_t expect_bits = fw.bits;
	bw_align(&fw);
	slen += wrap_obu(stream + slen, 3, fw.buf, bw_bytes(&fw)); /* OBU_FRAME_HEADER */

	CHECK(mfmt_av1_obu_next(stream, slen, &at, &unit, &ulen, &otype) == 1 && otype == 1, "66x66 seq OBU");
	b = (struct mfmt_bits){stream + unit, ulen * 8u, 0, 0, 0, NULL};
	CHECK(mfmt_av1_seq_header(&b, &sh) == 0, "66x66 seq parse");
	CHECK(sh.max_frame_width == 66 && sh.max_frame_height == 66, "66x66 seq dims");
	CHECK(sh.cc_bit_depth == 8 && sh.cc_mono_chrome == 0 && sh.cc_num_planes == 3, "66x66 color");

	/* Prefix-truncation fuzz on seq header: every truncated byte length must fail cleanly */
	for (p = 0; p + 1 < ulen; p++) {
		struct mfmt_av1_seq_header tmp;
		struct mfmt_bits tb = {stream + unit, p * 8u, 0, 0, 0, NULL};
		CHECK(mfmt_av1_seq_header(&tb, &tmp) < 0 && tb.err != 0, "66x66 truncated seq refused");
	}

	CHECK(mfmt_av1_obu_next(stream, slen, &at, &unit, &ulen, &otype) == 1 && otype == 3, "66x66 fh OBU");
	CHECK(parse_fh(stream + unit, ulen, &sh, 0, &fh) == 0, "66x66 fh parse");
	CHECK(fh.frame_width == 66 && fh.frame_height == 66 && fh.render_width == 66 && fh.render_height == 66,
	      "66x66 frame dims");
	CHECK(fh.ti_tile_cols == 1 && fh.ti_tile_rows == 1, "66x66 tiles");
	CHECK(fh.showable_frame == 0 && fh.disable_frame_end_update_cdf == 0, "66x66 keyframe showable/cdf");
	CHECK(fh.q_base_q_idx == 40 && fh.lf_level_0 == 10 && fh.cdef_y_pri_strength[0] == 3, "66x66 params");
	CHECK(fh.header_bits == (int64_t)expect_bits, "66x66 exact header_bits");

	/* Prefix-truncation fuzz on frame header */
	for (p = 0; p + 1 < ulen; p++) {
		struct mfmt_av1_frame_header tmp;
		CHECK(parse_fh(stream + unit, p, &sh, 0, &tmp) < 0, "66x66 truncated fh refused");
	}
}

/* ---- 3B. Inter MV + show_existing_frame (av1-1-b8-05-mv) ---- */
static void test_case_inter_mv(void)
{
	struct bw sw, fw, sefw;
	struct mfmt_av1_seq_header sh;
	struct mfmt_av1_frame_header fh;
	struct mfmt_bits b;
	uint32_t i;

	build_seq_header(&sw, 320, 240, 0, 0, 7, 1, 1, 0);
	b = (struct mfmt_bits){sw.buf, bw_bytes(&sw) * 8u, 0, 0, 0, NULL};
	CHECK(mfmt_av1_seq_header(&b, &sh) == 0, "inter_mv seq parse");
	CHECK(sh.enable_order_hint == 1 && sh.order_hint_bits == 7 && sh.enable_ref_frame_mvs == 1 &&
		      sh.enable_warped_motion == 1,
	      "inter_mv seq flags");

	/* Inter frame (invisible altref) */
	bw_init(&fw);
	bw_u(&fw, 0, 1);    /* show_existing_frame = 0 */
	bw_u(&fw, 1, 2);    /* INTER_FRAME */
	bw_u(&fw, 0, 1);    /* show_frame = 0 */
	bw_u(&fw, 1, 1);    /* showable_frame = 1 */
	bw_u(&fw, 0, 1);    /* error_resilient_mode = 0 */
	bw_u(&fw, 0, 1);    /* disable_cdf_update = 0 */
	bw_u(&fw, 0, 1);    /* allow_screen_content_tools = 0 */
	bw_u(&fw, 0, 1);    /* frame_size_override_flag = 0 */
	bw_u(&fw, 42, 7);   /* order_hint = 42 */
	bw_u(&fw, 2, 3);    /* primary_ref_frame = 2 */
	bw_u(&fw, 0x08, 8); /* refresh_frame_flags = bit 3 */
	bw_u(&fw, 0, 1);    /* frame_refs_short_signaling = 0 */
	for (i = 0; i < 7; i++)
		bw_u(&fw, i, 3); /* ref_frame_idx[i] = i */
	bw_u(&fw, 0, 1);         /* render_and_frame_size_different = 0 */
	bw_u(&fw, 1, 1);         /* allow_high_precision_mv = 1 */
	bw_u(&fw, 1, 1);         /* is_filter_switchable = 1 -> SWITCHABLE (4) */
	bw_u(&fw, 1, 1);         /* is_motion_mode_switchable = 1 */
	bw_u(&fw, 1, 1);         /* use_ref_frame_mvs = 1 */
	bw_u(&fw, 0, 1);         /* disable_frame_end_update_cdf = 0 */
	/* tile_info (320x240 -> 5x4 64x64 SBs): uniform 1x1 */
	bw_u(&fw, 1, 1); /* uniform */
	bw_u(&fw, 0, 1); /* inc col = 0 */
	bw_u(&fw, 0, 1); /* inc row = 0 */
	/* quantization */
	bw_u(&fw, 80, 8);
	bw_u(&fw, 1, 1);
	bw_su(&fw, -3, 7); /* delta_q_y_dc = -3 */
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1); /* using_qmatrix = 0 */
	/* segmentation: enabled=0 */
	bw_u(&fw, 0, 1);
	/* delta_q: 0 */
	bw_u(&fw, 0, 1);
	/* loop_filter: 0,0 */
	bw_u(&fw, 0, 6);
	bw_u(&fw, 0, 6);
	bw_u(&fw, 0, 3);
	bw_u(&fw, 0, 1);
	/* cdef */
	bw_u(&fw, 0, 2);
	bw_u(&fw, 0, 2);
	bw_u(&fw, 0, 4);
	bw_u(&fw, 0, 2);
	bw_u(&fw, 0, 4);
	bw_u(&fw, 0, 2);
	/* lr */
	bw_u(&fw, 0, 2);
	bw_u(&fw, 0, 2);
	bw_u(&fw, 0, 2);
	/* tx_mode */
	bw_u(&fw, 0, 1);
	/* reference_select = 1 */
	bw_u(&fw, 1, 1);
	/* skip_mode_present = 1 (with skip_mode_allowed = 1) */
	bw_u(&fw, 1, 1);
	/* allow_warped_motion = 1 */
	bw_u(&fw, 1, 1);
	/* reduced_tx_set = 1 */
	bw_u(&fw, 1, 1);
	/* global_motion: 7 refs all IDENTITY (0) */
	for (i = 0; i < 7; i++)
		bw_u(&fw, 0, 1);
	bw_align(&fw);

	CHECK(parse_fh(fw.buf, bw_bytes(&fw), &sh, 1, &fh) == 0, "inter_mv fh parse");
	CHECK(fh.frame_type == 1 && fh.show_frame == 0 && fh.showable_frame == 1, "inter_mv type/show");
	CHECK(fh.order_hint == 42 && fh.primary_ref_frame == 2 && fh.refresh_frame_flags == 0x08, "inter_mv oh/ref");
	CHECK(fh.ref_frame_idx[0] == 0 && fh.ref_frame_idx[6] == 6, "inter_mv ref_frame_idx");
	CHECK(fh.allow_high_precision_mv == 1 && fh.interpolation_filter == 4 && fh.is_motion_mode_switchable == 1 &&
		      fh.use_ref_frame_mvs == 1 && fh.allow_warped_motion == 1 && fh.skip_mode_present == 1,
	      "inter_mv mv flags");
	CHECK(fh.q_delta_q_y_dc == -3, "inter_mv signed delta_q");

	/* show_existing_frame = 1, slot 3 */
	bw_init(&sefw);
	bw_u(&sefw, 1, 1); /* show_existing_frame */
	bw_u(&sefw, 3, 3); /* frame_to_show_map_idx = 3 */
	bw_align(&sefw);
	CHECK(parse_fh(sefw.buf, bw_bytes(&sefw), &sh, 0, &fh) == 0, "show_existing_frame parse");
	CHECK(fh.show_existing_frame == 1 && fh.frame_to_show_map_idx == 3 && fh.refresh_frame_flags == 0,
	      "show_existing_frame idx/refresh");
}

/* ---- 3C. Film Grain Synthesis (av1-1-b8-23-film_grain-50) ---- */
static void test_case_film_grain(void)
{
	struct bw sw, fw;
	struct mfmt_av1_seq_header sh;
	struct mfmt_av1_frame_header fh;
	struct mfmt_bits b;
	uint32_t i;

	build_seq_header(&sw, 128, 128, 0, 0, 0, 0, 0, 1);
	b = (struct mfmt_bits){sw.buf, bw_bytes(&sw) * 8u, 0, 0, 0, NULL};
	CHECK(mfmt_av1_seq_header(&b, &sh) == 0 && sh.film_grain_params_present == 1, "film_grain seq");

	bw_init(&fw);
	bw_u(&fw, 0, 1); /* show_existing_frame = 0 */
	bw_u(&fw, 0, 2); /* KEY_FRAME */
	bw_u(&fw, 1, 1); /* show_frame = 1 */
	bw_u(&fw, 0, 1); /* disable_cdf_update */
	bw_u(&fw, 0, 1); /* allow_screen_content_tools */
	bw_u(&fw, 0, 1); /* frame_size_override */
	bw_u(&fw, 0, 1); /* render_and_frame_size_different */
	bw_u(&fw, 0, 1); /* disable_frame_end_update_cdf */
	/* tile_info (128x128 -> 2x2 SBs): uniform 2x2 tiles */
	bw_u(&fw, 1, 1); /* uniform */
	bw_u(&fw, 1, 1); /* inc col -> 2 cols (max) */
	bw_u(&fw, 1, 1); /* inc row -> 2 rows (max) */
	bw_u(&fw, 2, 2); /* context_update_tile_id = 2 */
	bw_u(&fw, 1, 2); /* tile_size_bytes_minus_1 = 1 -> 2 bytes */
	/* quant */
	bw_u(&fw, 50, 8);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	/* seg, delta_q */
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	/* loop_filter */
	bw_u(&fw, 0, 6);
	bw_u(&fw, 0, 6);
	bw_u(&fw, 0, 3);
	bw_u(&fw, 0, 1);
	/* cdef */
	bw_u(&fw, 0, 2);
	bw_u(&fw, 0, 2);
	bw_u(&fw, 0, 4);
	bw_u(&fw, 0, 2);
	bw_u(&fw, 0, 4);
	bw_u(&fw, 0, 2);
	/* lr */
	bw_u(&fw, 0, 2);
	bw_u(&fw, 0, 2);
	bw_u(&fw, 0, 2);
	/* tx_mode, reduced_tx_set */
	bw_u(&fw, 1, 1);
	bw_u(&fw, 0, 1);
	/* film_grain_params */
	bw_u(&fw, 1, 1);      /* apply_grain = 1 */
	bw_u(&fw, 0xABCD, 16); /* grain_seed */
	bw_u(&fw, 2, 4);      /* num_y_points = 2 */
	bw_u(&fw, 16, 8);
	bw_u(&fw, 20, 8);
	bw_u(&fw, 200, 8);
	bw_u(&fw, 40, 8);
	bw_u(&fw, 0, 1); /* chroma_scaling_from_luma = 0 */
	bw_u(&fw, 1, 4); /* num_cb_points = 1 */
	bw_u(&fw, 32, 8);
	bw_u(&fw, 12, 8);
	bw_u(&fw, 1, 4); /* num_cr_points = 1 */
	bw_u(&fw, 48, 8);
	bw_u(&fw, 14, 8);
	bw_u(&fw, 3, 2); /* grain_scaling_minus_8 = 3 */
	bw_u(&fw, 1, 2); /* ar_coeff_lag = 1 -> num_pos_luma=4, num_pos_chroma=5 */
	for (i = 0; i < 4; i++)
		bw_u(&fw, 128u + i, 8);
	for (i = 0; i < 5; i++)
		bw_u(&fw, 120u + i, 8);
	for (i = 0; i < 5; i++)
		bw_u(&fw, 130u + i, 8);
	bw_u(&fw, 2, 2);   /* ar_coeff_shift_minus_6 = 2 */
	bw_u(&fw, 1, 2);   /* grain_scale_shift = 1 */
	bw_u(&fw, 128, 8); /* cb_mult */
	bw_u(&fw, 192, 8); /* cb_luma_mult */
	bw_u(&fw, 256, 9); /* cb_offset */
	bw_u(&fw, 128, 8); /* cr_mult */
	bw_u(&fw, 192, 8); /* cr_luma_mult */
	bw_u(&fw, 256, 9); /* cr_offset */
	bw_u(&fw, 1, 1);   /* overlap_flag = 1 */
	bw_u(&fw, 1, 1);   /* clip_to_restricted_range = 1 */
	bw_align(&fw);

	CHECK(parse_fh(fw.buf, bw_bytes(&fw), &sh, 0, &fh) == 0, "film_grain fh parse");
	CHECK(fh.ti_tile_cols == 2 && fh.ti_tile_rows == 2 && fh.ti_context_update_tile_id == 2 &&
		      fh.ti_tile_size_bytes == 2,
	      "film_grain 2x2 tiles");
	CHECK(fh.fg_apply_grain == 1 && fh.fg_grain_seed == 0xABCD && fh.fg_num_y_points == 2 &&
		      fh.fg_num_cb_points == 1 && fh.fg_num_cr_points == 1 && fh.fg_ar_coeff_lag == 1 &&
		      fh.fg_cb_offset == 256 && fh.fg_overlap_flag == 1 && fh.fg_clip_to_restricted_range == 1,
	      "film_grain fields");
}

/* ---- 3D. Monochrome mono_chrome == 1 (av1-1-b8-24-monochrome) + 10-bit seq ---- */
static void test_case_monochrome_and_10bit(void)
{
	struct bw sw, fw;
	struct mfmt_av1_seq_header sh;
	struct mfmt_av1_frame_header fh;
	struct mfmt_bits b;

	build_seq_header(&sw, 64, 64, 0, 1, 0, 0, 0, 0);
	b = (struct mfmt_bits){sw.buf, bw_bytes(&sw) * 8u, 0, 0, 0, NULL};
	CHECK(mfmt_av1_seq_header(&b, &sh) == 0, "monochrome seq parse");
	CHECK(sh.cc_mono_chrome == 1 && sh.cc_num_planes == 1 && sh.cc_color_range == 1 &&
		      sh.cc_subsampling_x == 1 && sh.cc_subsampling_y == 1 && sh.cc_separate_uv_delta_q == 0,
	      "monochrome seq fields");

	/* Monochrome keyframe: no chroma fields in quant / lf / cdef / lr */
	bw_init(&fw);
	bw_u(&fw, 0, 1); /* show_existing_frame */
	bw_u(&fw, 0, 2); /* KEY_FRAME */
	bw_u(&fw, 1, 1); /* show_frame */
	bw_u(&fw, 0, 1); /* disable_cdf_update */
	bw_u(&fw, 0, 1); /* allow_screen_content_tools */
	bw_u(&fw, 0, 1); /* frame_size_override */
	bw_u(&fw, 0, 1); /* render_and_frame_size_different */
	bw_u(&fw, 0, 1); /* disable_frame_end_update_cdf */
	/* tile_info (64x64 -> 1x1 SB -> max_log2=0, only uniform flag read) */
	bw_u(&fw, 1, 1);
	/* quant: only base_q_idx + y_dc + using_qmatrix (no u/v deltas!) */
	bw_u(&fw, 32, 8);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	/* seg, delta_q */
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	/* lf: level0/1 > 0, but num_planes==1 so no level2/3! */
	bw_u(&fw, 8, 6);
	bw_u(&fw, 8, 6);
	bw_u(&fw, 0, 3);
	bw_u(&fw, 0, 1);
	/* cdef: only Y strength (no UV!) */
	bw_u(&fw, 1, 2);
	bw_u(&fw, 0, 2);
	bw_u(&fw, 5, 4);
	bw_u(&fw, 2, 2);
	/* lr: only 1 plane (Y) */
	bw_u(&fw, 0, 2);
	/* tx_mode, reduced_tx_set */
	bw_u(&fw, 0, 1);
	bw_u(&fw, 1, 1);
	uint32_t expect_bits = fw.bits;
	bw_align(&fw);

	CHECK(parse_fh(fw.buf, bw_bytes(&fw), &sh, 0, &fh) == 0, "monochrome fh parse");
	CHECK(fh.q_base_q_idx == 32 && fh.lf_level_0 == 8 && fh.lf_level_2 == 0 && fh.cdef_y_pri_strength[0] == 5 &&
		      fh.header_bits == (int64_t)expect_bits,
	      "monochrome fh fields");

	/* 10-bit Profile 0 sequence header */
	build_seq_header(&sw, 1920, 1080, 1, 0, 0, 0, 0, 0);
	b = (struct mfmt_bits){sw.buf, bw_bytes(&sw) * 8u, 0, 0, 0, NULL};
	CHECK(mfmt_av1_seq_header(&b, &sh) == 0 && sh.cc_bit_depth == 10 && sh.max_frame_width == 1920 &&
		      sh.max_frame_height == 1080,
	      "10-bit Profile 0 seq");
}

/* ---- 4. Regression tests for AV1 §5.9 spec edge cases ---- */
static void test_case_spec_regressions(void)
{
	struct bw sw, fw;
	struct mfmt_av1_seq_header sh;
	struct mfmt_av1_frame_header fh;
	struct mfmt_bits b;
	uint32_t i, s, j, expect_bits;

	/* 4A. 128x128 SB + LR (no lr_unit_extra_shift) + non-uniform tiles with min_log2_tiles > 0 */
	build_seq_header(&sw, 4096, 2560, 0, 0, 0, 0, 0, 0);
	b = (struct mfmt_bits){sw.buf, bw_bytes(&sw) * 8u, 0, 0, 0, NULL};
	CHECK(mfmt_av1_seq_header(&b, &sh) == 0, "128sb seq parse");
	sh.use_128x128_superblock = 1; /* 4096x2560 -> 32x20 SBs, area=640 > 576 -> min_log2_tiles=1 */

	bw_init(&fw);
	bw_u(&fw, 0, 1); /* show_existing_frame = 0 */
	bw_u(&fw, 0, 2); /* KEY_FRAME */
	bw_u(&fw, 1, 1); /* show_frame = 1 -> showable_frame = 0 */
	bw_u(&fw, 1, 1); /* disable_cdf_update = 1 -> disable_frame_end_update_cdf = 1 (absent) */
	bw_u(&fw, 0, 1); /* allow_screen_content_tools = 0 */
	bw_u(&fw, 0, 1); /* frame_size_override_flag = 0 */
	bw_u(&fw, 0, 1); /* render_and_frame_size_different = 0 */
	/* disable_frame_end_update_cdf omitted because disable_cdf_update == 1 */
	/* tile_info: non-uniform, min_log2_tiles=1 -> nonu_max_tile_area_sb = (20*32)>>2 = 160 */
	bw_u(&fw, 0, 1);      /* uniform_tile_spacing_flag = 0 */
	bw_ns(&fw, 31u, 32u); /* 1 col of width 32 SBs -> widest_tile_sb = 32, max_tile_height_sb = 160/32 = 5 */
	bw_ns(&fw, 4u, 5u);   /* row 0: height 5 */
	bw_ns(&fw, 4u, 5u);   /* row 1: height 5 */
	bw_ns(&fw, 4u, 5u);   /* row 2: height 5 */
	bw_ns(&fw, 4u, 5u);   /* row 3: height 5 (4 rows total, tile_rows_log2=2) */
	bw_u(&fw, 1, 2);      /* context_update_tile_id (2 bits) */
	bw_u(&fw, 0, 2);      /* tile_size_bytes_minus_1 = 0 */
	/* quantization */
	bw_u(&fw, 32, 8);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	/* seg = 0, delta_q = 0 */
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	/* loop_filter */
	bw_u(&fw, 0, 6);
	bw_u(&fw, 0, 6);
	bw_u(&fw, 0, 3);
	bw_u(&fw, 0, 1);
	/* cdef */
	bw_u(&fw, 0, 2);
	bw_u(&fw, 0, 2);
	bw_u(&fw, 0, 4);
	bw_u(&fw, 0, 2);
	bw_u(&fw, 0, 4);
	bw_u(&fw, 0, 2);
	/* lr: Y=WIENER(1), U=WIENER(1), V=NONE(0); use_128x128_superblock=1 -> lr_us=1, NO extra bit, lr_uvs=1 */
	bw_u(&fw, 1, 2);
	bw_u(&fw, 1, 2);
	bw_u(&fw, 0, 2);
	bw_u(&fw, 1, 1); /* lr_unit_shift = 1 -> unit_shift = 2 (no extra bit!) */
	bw_u(&fw, 1, 1); /* lr_uv_shift = 1 */
	/* tx_mode, reduced_tx_set */
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	expect_bits = fw.bits;
	bw_align(&fw);

	CHECK(parse_fh(fw.buf, bw_bytes(&fw), &sh, 0, &fh) == 0, "128sb+nonu+lr fh parse");
	CHECK(fh.showable_frame == 0 && fh.disable_frame_end_update_cdf == 1, "disable_cdf_update -> dfeuc=1");
	CHECK(fh.ti_tile_cols == 1 && fh.ti_tile_rows == 4 && fh.ti_context_update_tile_id == 1,
	      "non-uniform min_log2_tiles>0 tiles");
	CHECK(fh.lr_uses_lr == 1 && fh.lr_unit_shift == 2 && fh.lr_uv_shift == 1, "128sb lr unit_shift");
	CHECK(fh.header_bits == (int64_t)expect_bits, "128sb+nonu+lr exact header_bits");

	/* 4B. decoder_model_info_present_flag == 1 must fail closed */
	sh.decoder_model_info_present_flag = 1;
	CHECK(parse_fh(fw.buf, bw_bytes(&fw), &sh, 0, &fh) < 0, "decoder_model_info_present_flag=1 refused");
	sh.decoder_model_info_present_flag = 0;

	/* 4C. seg_enabled=1 lossless (base_q_idx=10, all 8 segs ALT_Q=-10 or -256->clamped -255 -> qindex=0) */
	build_seq_header(&sw, 64, 64, 0, 0, 0, 0, 0, 0);
	b = (struct mfmt_bits){sw.buf, bw_bytes(&sw) * 8u, 0, 0, 0, NULL};
	CHECK(mfmt_av1_seq_header(&b, &sh) == 0, "seg lossless seq parse");

	bw_init(&fw);
	bw_u(&fw, 0, 1); /* show_existing_frame = 0 */
	bw_u(&fw, 0, 2); /* KEY_FRAME */
	bw_u(&fw, 1, 1); /* show_frame = 1 */
	bw_u(&fw, 0, 1); /* disable_cdf_update = 0 */
	bw_u(&fw, 0, 1); /* allow_screen_content_tools = 0 */
	bw_u(&fw, 0, 1); /* frame_size_override = 0 */
	bw_u(&fw, 0, 1); /* render_and_frame_size_different = 0 */
	bw_u(&fw, 0, 1); /* disable_frame_end_update_cdf = 0 */
	bw_u(&fw, 1, 1); /* tile_info: 64x64 1x1 uniform */
	/* quant: base_q_idx=10, all deltas 0 */
	bw_u(&fw, 10, 8);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	/* segmentation: enabled=1, primary_ref_frame=7 -> update_data=1 */
	bw_u(&fw, 1, 1);
	for (s = 0; s < 8; s++) {
		bw_u(&fw, 1, 1); /* feature_enabled[s][0] = 1 (ALT_Q) */
		bw_su(&fw, (s == 0) ? -256 : -10, 9);
		for (j = 1; j < 8; j++)
			bw_u(&fw, 0, 1);
	}
	/* delta_q_present = 0 (base_q_idx > 0) */
	bw_u(&fw, 0, 1);
	/* coded_lossless == 1 -> loop_filter, cdef, lr, tx_mode all SKIPPED! Only reduced_tx_set remains */
	bw_u(&fw, 1, 1); /* reduced_tx_set = 1 */
	expect_bits = fw.bits;
	bw_align(&fw);

	CHECK(parse_fh(fw.buf, bw_bytes(&fw), &sh, 0, &fh) == 0, "seg lossless fh parse");
	CHECK(fh.seg_enabled == 1 && fh.seg_all_segs_q0 == 1 && fh.seg_feature_value[0][0] == -255,
	      "seg lossless + clamp(-256 -> -255)");
	CHECK(fh.reduced_tx_set == 1 && fh.header_bits == (int64_t)expect_bits, "seg lossless exact header_bits");

	/* 4D. 4:2:0 film grain with num_y_points == 0 skips num_cb_points / num_cr_points + reduced_still_picture */
	build_seq_header(&sw, 64, 64, 0, 0, 0, 0, 0, 1);
	b = (struct mfmt_bits){sw.buf, bw_bytes(&sw) * 8u, 0, 0, 0, NULL};
	CHECK(mfmt_av1_seq_header(&b, &sh) == 0, "fg y0 seq parse");
	sh.reduced_still_picture_header = 1;

	bw_init(&fw);
	/* reduced_still_picture_header=1: starts directly at disable_cdf_update */
	bw_u(&fw, 0, 1); /* disable_cdf_update = 0 -> disable_frame_end_update_cdf still 1 (reduced)! */
	bw_u(&fw, 0, 1); /* allow_screen_content_tools = 0 */
	bw_u(&fw, 0, 1); /* render_and_frame_size_different = 0 */
	bw_u(&fw, 1, 1); /* tile_info: uniform 1x1 */
	/* quant: base_q_idx=0 -> coded_lossless=1 (skips delta_q, lf, cdef, lr, tx_mode) */
	bw_u(&fw, 0, 8);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1);
	bw_u(&fw, 0, 1); /* seg_enabled = 0 */
	bw_u(&fw, 0, 1); /* reduced_tx_set = 0 */
	/* film_grain: apply_grain=1, seed, num_y_points=0, chroma_scaling_from_luma=0 -> cb/cr points SKIPPED */
	bw_u(&fw, 1, 1);      /* apply_grain = 1 */
	bw_u(&fw, 0x1234, 16); /* grain_seed */
	bw_u(&fw, 0, 4);      /* num_y_points = 0 */
	bw_u(&fw, 0, 1);      /* chroma_scaling_from_luma = 0 */
	bw_u(&fw, 1, 2);      /* grain_scaling_minus_8 = 1 */
	bw_u(&fw, 0, 2);      /* ar_coeff_lag = 0 */
	bw_u(&fw, 0, 2);      /* ar_coeff_shift_minus_6 = 0 */
	bw_u(&fw, 0, 2);      /* grain_scale_shift = 0 */
	bw_u(&fw, 1, 1);      /* overlap_flag = 1 */
	bw_u(&fw, 0, 1);      /* clip_to_restricted_range = 0 */
	expect_bits = fw.bits;
	bw_align(&fw);

	CHECK(parse_fh(fw.buf, bw_bytes(&fw), &sh, 0, &fh) == 0, "fg 420 y0 fh parse");
	CHECK(fh.disable_frame_end_update_cdf == 1, "reduced_still -> dfeuc=1");
	CHECK(fh.fg_apply_grain == 1 && fh.fg_num_y_points == 0 && fh.fg_num_cb_points == 0 &&
		      fh.fg_num_cr_points == 0 && fh.fg_overlap_flag == 1,
	      "fg 420 y0 skips cb/cr points");
	CHECK(fh.header_bits == (int64_t)expect_bits, "fg 420 y0 exact header_bits");

	/* 4E. INTER_FRAME with show_frame=1 -> showable_frame=1, plus global_motion is_global=1 fail-closed */
	build_seq_header(&sw, 64, 64, 0, 0, 0, 0, 0, 0);
	b = (struct mfmt_bits){sw.buf, bw_bytes(&sw) * 8u, 0, 0, 0, NULL};
	CHECK(mfmt_av1_seq_header(&b, &sh) == 0, "inter gm seq parse");

	for (int gm_fail = 0; gm_fail < 2; gm_fail++) {
		bw_init(&fw);
		bw_u(&fw, 0, 1); /* show_existing_frame = 0 */
		bw_u(&fw, 1, 2); /* INTER_FRAME */
		bw_u(&fw, 1, 1); /* show_frame = 1 -> showable_frame = 1 */
		bw_u(&fw, 1, 1); /* error_resilient_mode = 1 */
		bw_u(&fw, 0, 1); /* disable_cdf_update = 0 */
		bw_u(&fw, 0, 1); /* allow_screen_content_tools = 0 */
		bw_u(&fw, 0, 1); /* frame_size_override_flag = 0 */
		bw_u(&fw, 0, 8); /* refresh_frame_flags = 0 */
		for (i = 0; i < 7; i++)
			bw_u(&fw, 0, 3); /* ref_frame_idx[i] */
		bw_u(&fw, 0, 1); /* render_and_frame_size_different = 0 */
		bw_u(&fw, 0, 1); /* allow_high_precision_mv = 0 */
		bw_u(&fw, 1, 1); /* is_filter_switchable = 1 */
		bw_u(&fw, 0, 1); /* is_motion_mode_switchable = 0 */
		bw_u(&fw, 0, 1); /* disable_frame_end_update_cdf = 0 */
		bw_u(&fw, 1, 1); /* tile_info: 1x1 */
		/* quant: base_q_idx=0 -> lossless */
		bw_u(&fw, 0, 8);
		bw_u(&fw, 0, 1);
		bw_u(&fw, 0, 1);
		bw_u(&fw, 0, 1);
		bw_u(&fw, 0, 1);
		bw_u(&fw, 0, 1); /* seg_enabled = 0 */
		bw_u(&fw, 0, 1); /* reference_select = 0 */
		bw_u(&fw, 0, 1); /* reduced_tx_set = 0 */
		/* global_motion: 7 refs */
		for (i = 0; i < 7; i++)
			bw_u(&fw, (gm_fail && i == 2) ? 1u : 0u, 1);
		expect_bits = fw.bits;
		bw_align(&fw);

		if (!gm_fail) {
			CHECK(parse_fh(fw.buf, bw_bytes(&fw), &sh, 0, &fh) == 0, "inter show_frame=1 parse");
			CHECK(fh.showable_frame == 1 && fh.header_bits == (int64_t)expect_bits,
			      "inter show_frame=1 -> showable_frame=1");
		} else {
			CHECK(parse_fh(fw.buf, bw_bytes(&fw), &sh, 0, &fh) < 0, "global_motion is_global=1 refused");
		}
	}

	/* 4F. show_existing_frame=1 with frame_id_numbers_present_flag=1 exposes display_frame_id & refresh=0 */
	sh.frame_id_numbers_present_flag = 1;
	sh.id_len = 15;
	bw_init(&fw);
	bw_u(&fw, 1, 1);      /* show_existing_frame = 1 */
	bw_u(&fw, 5, 3);      /* frame_to_show_map_idx = 5 */
	bw_u(&fw, 0x2A5A, 15); /* display_frame_id */
	expect_bits = fw.bits;
	bw_align(&fw);
	CHECK(parse_fh(fw.buf, bw_bytes(&fw), &sh, 0, &fh) == 0, "show_existing display_frame_id parse");
	CHECK(fh.refresh_frame_flags == 0 && fh.frame_to_show_map_idx == 5 && fh.display_frame_id == 0x2A5A &&
		      fh.header_bits == (int64_t)expect_bits,
	      "show_existing display_frame_id & refresh=0");
}

int main(void)
{
	test_primitives();
	test_malformed_obu();
	test_case_66x66();
	test_case_inter_mv();
	test_case_film_grain();
	test_case_monochrome_and_10bit();
	test_case_spec_regressions();
	if (g_fail) {
		fprintf(stderr, "media_av1_fmt: %d failure(s)\n", g_fail);
		return 1;
	}
	printf("media_av1_fmt: all AV1 OBU/seq/frame-header & bounds-safety checks passed\n");
	return 0;
}
