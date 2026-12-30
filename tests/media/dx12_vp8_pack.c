/* dx12_vp8_pack.c - headless unit test for med_vp8.h (VP8 RFC 6386 header + DXVA_PicParams_VP8 packer).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Zero GPU hardware, zero FFmpeg. Verifies:
 *   1. Exact DXVA_PicParams_VP8 / DXVA_Slice_VPx_Short ABI sizes vs <dxva.h>.
 *   2. Keyframe header parsing (dims, loop filter, quant, skip prob, DPB slot 0 refresh).
 *   3. Interframe header parsing (ref_frame_idx mapping, partial DPB refresh, entropy prob restore).
 *   4. Malformed/truncated frame rejection.
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <dxva.h>
#endif

#include "med_vp8.h"

#ifdef _WIN32
typedef char dxva_vp8_chk_pp[sizeof(struct med_vp8_pic_params) == sizeof(DXVA_PicParams_VP8) ? 1 : -1];
typedef char dxva_vp8_chk_sl[sizeof(struct med_vp8_slice_short) == sizeof(DXVA_Slice_VPx_Short) ? 1 : -1];
#endif

static int g_fail = 0;

#define CHECK(cond, msg)                                                                                   \
	do {                                                                                               \
		if (!(cond)) {                                                                             \
			fprintf(stderr, "FAIL (%s:%d): %s\n", __FILE__, __LINE__, (msg));                  \
			g_fail++;                                                                          \
		}                                                                                          \
	} while (0)

/* Minimal RFC 6386 Section 7.2 boolean encoder for constructing valid test frames. */
struct vp8_benc {
	uint8_t buf[2048];
	uint32_t pos;
	uint32_t low;
	uint32_t range;
	int count;
};

static void benc_init(struct vp8_benc *e)
{
	memset(e, 0, sizeof *e);
	e->range = 255u;
	e->count = -24;
}

static void benc_bit(struct vp8_benc *e, uint32_t bit, uint8_t prob)
{
	uint32_t split = 1u + (((e->range - 1u) * (uint32_t)prob) >> 8);
	if (bit) {
		e->low += split;
		e->range -= split;
	} else {
		e->range = split;
	}
	while (e->range < 128u) {
		e->range <<= 1;
		if (e->low & (1u << 31)) {
			uint32_t i = e->pos;
			while (i > 0u) {
				i--;
				if (e->buf[i] != 0xFFu) {
					e->buf[i]++;
					break;
				}
				e->buf[i] = 0u;
			}
		}
		e->low <<= 1;
		if (++e->count == 0) {
			e->count = -8;
			e->buf[e->pos++] = (uint8_t)(e->low >> 24);
			e->low &= 0x00FFFFFFu;
		}
	}
}

static void benc_lit(struct vp8_benc *e, uint32_t v, int bits)
{
	while (bits-- > 0)
		benc_bit(e, (v >> bits) & 1u, 128u);
}

static uint32_t benc_finish(struct vp8_benc *e)
{
	int i;
	for (i = 0; i < 32; i++)
		benc_bit(e, 0, 128u);
	return e->pos;
}

static uint32_t build_vp8_keyframe(uint8_t *dst, uint32_t w, uint32_t h)
{
	struct vp8_benc e;
	uint32_t fp_len, tag;
	int i, j, k, l;
	benc_init(&e);
	benc_lit(&e, 0, 1);  /* color_space */
	benc_lit(&e, 1, 1);  /* clamp_type = 1 */
	benc_lit(&e, 0, 1);  /* segmentation_enabled = 0 */
	benc_lit(&e, 0, 1);  /* filter_type = 0 */
	benc_lit(&e, 12, 6); /* filter_level = 12 */
	benc_lit(&e, 3, 3);  /* sharpness_level = 3 */
	benc_lit(&e, 0, 1);  /* mode_ref_lf_delta_enabled = 0 */
	benc_lit(&e, 0, 2);  /* log2_nbr_of_dct_partitions = 0 */
	benc_lit(&e, 42, 7); /* base_qindex = 42 */
	for (i = 0; i < 5; i++)
		benc_lit(&e, 0, 1); /* no delta_q */
	benc_lit(&e, 1, 1);         /* refresh_entropy_probs = 1 */
	for (i = 0; i < 4; i++)
		for (j = 0; j < 8; j++)
			for (k = 0; k < 3; k++)
				for (l = 0; l < 11; l++)
					benc_bit(&e, 0, med_vp8_coef_upd[i][j][k][l]);
	benc_lit(&e, 1, 1);   /* mb_no_coeff_skip = 1 */
	benc_lit(&e, 190, 8); /* prob_skip_false = 190 */
	fp_len = benc_finish(&e);

	tag = (0u << 0) | (0u << 1) | (1u << 4) | (fp_len << 5);
	dst[0] = (uint8_t)(tag & 0xFFu);
	dst[1] = (uint8_t)((tag >> 8) & 0xFFu);
	dst[2] = (uint8_t)((tag >> 16) & 0xFFu);
	dst[3] = 0x9Du;
	dst[4] = 0x01u;
	dst[5] = 0x2Au;
	dst[6] = (uint8_t)(w & 0xFFu);
	dst[7] = (uint8_t)((w >> 8) & 0x3Fu);
	dst[8] = (uint8_t)(h & 0xFFu);
	dst[9] = (uint8_t)((h >> 8) & 0x3Fu);
	memcpy(dst + 10, e.buf, fp_len);
	return 10u + fp_len;
}

static uint32_t build_vp8_interframe(uint8_t *dst)
{
	struct vp8_benc e;
	uint32_t fp_len, tag;
	int i, j, k, l;
	benc_init(&e);
	benc_lit(&e, 0, 1);  /* segmentation_enabled = 0 */
	benc_lit(&e, 1, 1);  /* filter_type = 1 */
	benc_lit(&e, 8, 6);  /* filter_level = 8 */
	benc_lit(&e, 1, 3);  /* sharpness_level = 1 */
	benc_lit(&e, 0, 1);  /* mode_ref_lf_delta_enabled = 0 */
	benc_lit(&e, 0, 2);  /* log2_nbr_of_dct_partitions = 0 */
	benc_lit(&e, 55, 7); /* base_qindex = 55 */
	for (i = 0; i < 5; i++)
		benc_lit(&e, 0, 1); /* no delta_q */
	benc_lit(&e, 0, 1);         /* refresh_golden = 0 */
	benc_lit(&e, 0, 1);         /* refresh_alt = 0 */
	benc_lit(&e, 0, 2);         /* copy_golden = 0 */
	benc_lit(&e, 0, 2);         /* copy_alt = 0 */
	benc_lit(&e, 1, 1);         /* sign_bias_golden = 1 */
	benc_lit(&e, 0, 1);         /* sign_bias_alt = 0 */
	benc_lit(&e, 0, 1);         /* refresh_entropy_probs = 0 */
	benc_lit(&e, 1, 1);         /* refresh_last = 1 */
	for (i = 0; i < 4; i++)
		for (j = 0; j < 8; j++)
			for (k = 0; k < 3; k++)
				for (l = 0; l < 11; l++)
					benc_bit(&e, 0, med_vp8_coef_upd[i][j][k][l]);
	benc_lit(&e, 0, 1);   /* mb_no_coeff_skip = 0 */
	benc_lit(&e, 64, 8);  /* prob_intra */
	benc_lit(&e, 128, 8); /* prob_last */
	benc_lit(&e, 192, 8); /* prob_golden */
	benc_lit(&e, 0, 1);   /* intra_16x16_prob_update = 0 */
	benc_lit(&e, 0, 1);   /* intra_chroma_prob_update = 0 */
	for (i = 0; i < 2; i++)
		for (j = 0; j < 19; j++)
			benc_bit(&e, 0, med_vp8_mv_upd[i][j]);
	fp_len = benc_finish(&e);

	tag = (1u << 0) | (0u << 1) | (1u << 4) | (fp_len << 5);
	dst[0] = (uint8_t)(tag & 0xFFu);
	dst[1] = (uint8_t)((tag >> 8) & 0xFFu);
	dst[2] = (uint8_t)((tag >> 16) & 0xFFu);
	memcpy(dst + 3, e.buf, fp_len);
	return 3u + fp_len;
}

int main(void)
{
	struct med_vp8_ctx ctx;
	uint8_t pkt[2048];
	uint32_t plen;

	med_vp8_init(&ctx);

	/* 1. Keyframe 160x120 */
	plen = build_vp8_keyframe(pkt, 160u, 120u);
	CHECK(med_vp8_parse_frame(&ctx, pkt, plen) == 1, "VP8 keyframe parse");
	CHECK(ctx.pp.width == 160u && ctx.pp.height == 120u, "VP8 keyframe dims");
	CHECK(ctx.pp.CurrPic == 0u && ctx.pp.lst_fb_idx == MED_VP8_NONE &&
	      ctx.pp.gld_fb_idx == MED_VP8_NONE && ctx.pp.alt_fb_idx == MED_VP8_NONE, "VP8 keyframe refs");
	CHECK(ctx.pp.base_qindex == 42u && ctx.pp.filter_level == 12u && ctx.pp.sharpness_level == 3u,
	      "VP8 keyframe quant/lf");
	CHECK(ctx.pp.mb_no_coeff_skip == 1u && ctx.pp.prob_skip_false == 190u, "VP8 keyframe skip");
	CHECK(ctx.slice.BSNALunitDataLocation == 0u && ctx.slice.SliceBytesInBuffer == plen, "VP8 slice");
	CHECK(ctx.last_slot == 0u && ctx.golden_slot == 0u && ctx.altref_slot == 0u, "VP8 keyframe DPB refresh");

	/* 2. Interframe */
	plen = build_vp8_interframe(pkt);
	CHECK(med_vp8_parse_frame(&ctx, pkt, plen) == 1, "VP8 interframe parse");
	CHECK(ctx.pp.CurrPic == 1u && ctx.pp.lst_fb_idx == 0u && ctx.pp.gld_fb_idx == 0u && ctx.pp.alt_fb_idx == 0u,
	      "VP8 interframe refs");
	CHECK(ctx.pp.base_qindex == 55u && ctx.pp.filter_type == 1u && ctx.pp.filter_level == 8u,
	      "VP8 interframe quant/lf");
	CHECK(ctx.pp.prob_intra == 64u && ctx.pp.prob_last == 128u && ctx.pp.prob_golden == 192u,
	      "VP8 interframe probs");
	CHECK(ctx.pp.ref_frame_sign_bias_golden == 1u && ctx.pp.ref_frame_sign_bias_altref == 0u,
	      "VP8 interframe sign bias");
	CHECK(ctx.last_slot == 1u && ctx.golden_slot == 0u && ctx.altref_slot == 0u, "VP8 interframe DPB refresh");

	/* 3. Malformed / truncated packets & atomic state preservation on bd.err */
	{
		uint8_t bad[4] = {0, 0, 0, 0};
		uint8_t trunc_kf[14] = {0};
		uint32_t saved_w = ctx.width, saved_h = ctx.height;
		uint8_t saved_last = ctx.last_slot;
		CHECK(med_vp8_parse_frame(&ctx, bad, 2u) < 0, "truncated tag rejected");
		CHECK(med_vp8_parse_frame(&ctx, bad, 4u) < 0, "bad keyframe start code rejected");
		/* Valid 10-byte keyframe header (320x240) with 4-byte truncated first partition -> bd.err */
		trunc_kf[0] = (uint8_t)((4u << 5) & 0xFFu);
		trunc_kf[3] = 0x9Du;
		trunc_kf[4] = 0x01u;
		trunc_kf[5] = 0x2Au;
		trunc_kf[6] = 64u;
		trunc_kf[7] = 1u; /* 320 */
		trunc_kf[8] = 240u;
		trunc_kf[9] = 0u; /* 240 */
		CHECK(med_vp8_parse_frame(&ctx, trunc_kf, sizeof trunc_kf) < 0, "truncated bool partition rejected");
		CHECK(ctx.width == saved_w && ctx.height == saved_h && ctx.last_slot == saved_last,
		      "ctx state unchanged after bd.err");
	}

	/* 4. Real RFC 6386 Section 13.4 default coefficient probabilities (not dummy 128) */
	CHECK(ctx.pp.vp8_coef_update_probs[0][1][0][0] == 253u &&
	      ctx.pp.vp8_coef_update_probs[0][1][0][1] == 136u &&
	      ctx.pp.vp8_coef_update_probs[1][0][0][0] == 198u &&
	      ctx.pp.vp8_coef_update_probs[3][0][0][0] == 202u,
	      "RFC 6386 section 13.4 default coef probs");

	/* 5. pinned_slot never clobbered by med_vp8_alloc_slot */
	{
		struct med_vp8_ctx pc;
		med_vp8_init(&pc);
		pc.last_slot = 0u;
		pc.golden_slot = 1u;
		pc.altref_slot = 3u;
		pc.pinned_slot = 2;
		CHECK(med_vp8_alloc_slot(&pc) == 4, "med_vp8_alloc_slot avoids pinned_slot and all 3 refs");
	}

	if (g_fail) {
		fprintf(stderr, "media_dx12_vp8_pack: %d failures\n", g_fail);
		return 1;
	}
	printf("media_dx12_vp8_pack: PASS (DXVA_PicParams_VP8=%zu, DXVA_Slice_VPx_Short=%zu)\n",
	       sizeof(struct med_vp8_pic_params), sizeof(struct med_vp8_slice_short));
	return 0;
}
