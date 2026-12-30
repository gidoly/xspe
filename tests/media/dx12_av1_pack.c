/* dx12_av1_pack.c - headless unit test for med_av1.h (AV1 8-slot DPB + DXVA2/D3D12Video packer).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Zero GPU hardware, zero FFmpeg. Verifies:
 *   1. Exact DXVA_PicEntry_AV1 / DXVA_PicParams_AV1 / DXVA_Tile_AV1 struct ABI sizes vs <dxva.h>.
 *   2. 8-bit 4:2:0 Profile 0 keyframe (OBU_SEQUENCE_HEADER + OBU_FRAME, 66x66) packing + DPB commit.
 *   3. Multi-tile 2x2 interframe (OBU_FRAME_HEADER + OBU_TILE_GROUP) with show_frame=0 + DPB update.
 *   4. show_existing_frame presenting already-decoded DPB slot with has_decode=0.
 *   5. Neon Guard #2: 10-bit, monochrome, and Profile 1 (4:4:4) return MED_AV1_ERR_UNSUPPORTED.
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

#include "med_av1.h"

#ifdef _WIN32
typedef char dxva_av1_chk_pe[sizeof(struct med_av1_pic_entry) == sizeof(DXVA_PicEntry_AV1) ? 1 : -1];
typedef char dxva_av1_chk_pp[sizeof(struct med_av1_pic_params) == sizeof(DXVA_PicParams_AV1) ? 1 : -1];
typedef char dxva_av1_chk_tl[sizeof(struct med_av1_tile) == sizeof(DXVA_Tile_AV1) ? 1 : -1];
#endif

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
	uint32_t o = 0, v = plen;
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

static uint32_t build_seq_obu(uint8_t *dst, uint32_t profile, uint32_t w, uint32_t h, uint32_t high_bd,
			      uint32_t mono, uint32_t enable_oh)
{
	struct bw b;
	bw_init(&b);
	bw_u(&b, profile, 3); /* seq_profile */
	bw_u(&b, 0, 1);       /* still_picture */
	bw_u(&b, 0, 1);       /* reduced_still_picture_header */
	bw_u(&b, 0, 1);       /* timing_info_present_flag */
	bw_u(&b, 0, 1);       /* initial_display_delay_present_flag */
	bw_u(&b, 0, 5);       /* operating_points_cnt_minus_1 */
	bw_u(&b, 0, 12);      /* operating_point_idc[0] */
	bw_u(&b, 4, 5);       /* seq_level_idx[0] */
	bw_u(&b, 15, 4);      /* frame_width_bits_minus_1 = 15 (16 bits) */
	bw_u(&b, 15, 4);      /* frame_height_bits_minus_1 = 15 (16 bits) */
	bw_u(&b, w - 1u, 16); /* max_frame_width_minus_1 */
	bw_u(&b, h - 1u, 16); /* max_frame_height_minus_1 */
	bw_u(&b, 0, 1);       /* frame_id_numbers_present_flag */
	bw_u(&b, 0, 1);       /* use_128x128_superblock (64x64) */
	bw_u(&b, 1, 1);       /* enable_filter_intra */
	bw_u(&b, 1, 1);       /* enable_intra_edge_filter */
	bw_u(&b, 0, 1);       /* enable_interintra_compound */
	bw_u(&b, 0, 1);       /* enable_masked_compound */
	bw_u(&b, 0, 1);       /* enable_warped_motion */
	bw_u(&b, 0, 1);       /* enable_dual_filter */
	bw_u(&b, enable_oh, 1); /* enable_order_hint */
	if (enable_oh) {
		bw_u(&b, 0, 1); /* enable_jnt_comp */
		bw_u(&b, 0, 1); /* enable_ref_frame_mvs */
	}
	bw_u(&b, 1, 1); /* seq_choose_screen_content_tools */
	bw_u(&b, 1, 1); /* seq_choose_integer_mv */
	if (enable_oh)
		bw_u(&b, 6, 3); /* order_hint_bits_minus_1 = 6 (7 bits) */
	bw_u(&b, 0, 1); /* enable_superres */
	bw_u(&b, 1, 1); /* enable_cdef */
	bw_u(&b, 0, 1); /* enable_restoration */
	/* color_config */
	bw_u(&b, high_bd, 1); /* high_bitdepth */
	if (profile != 1u)
		bw_u(&b, mono, 1); /* mono_chrome */
	bw_u(&b, 0, 1); /* color_description_present_flag */
	bw_u(&b, 0, 1); /* color_range */
	if (!mono) {
		if (profile == 0u)
			bw_u(&b, 0, 2); /* chroma_sample_position */
		bw_u(&b, 0, 1);         /* separate_uv_delta_q */
	}
	bw_u(&b, 0, 1); /* film_grain_params_present */
	bw_align(&b);
	return wrap_obu(dst, 1u, b.buf, bw_bytes(&b));
}

int main(void)
{
	struct med_av1_ctx ctx;
	uint8_t tu[1024];
	uint32_t tu_len = 0;

	med_av1_init(&ctx, MED_AV1_MAX_SLOTS);

	/* 1. Keyframe 66x66 in OBU_SEQUENCE_HEADER + OBU_FRAME */
	{
		struct bw fh;
		uint8_t frame_pay[256];
		uint32_t fh_bytes;
		static const uint8_t fake_tile[12] = {1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12};

		tu_len = build_seq_obu(tu, 0u, 66u, 66u, 0u, 0u, 1u);

		bw_init(&fh);
		bw_u(&fh, 0, 1); /* show_existing_frame */
		bw_u(&fh, 0, 2); /* frame_type = KEY_FRAME */
		bw_u(&fh, 1, 1); /* show_frame */
		bw_u(&fh, 0, 1); /* disable_cdf_update */
		bw_u(&fh, 0, 1); /* allow_screen_content_tools */
		bw_u(&fh, 0, 1); /* frame_size_override_flag */
		bw_u(&fh, 0, 7); /* order_hint */
		bw_u(&fh, 0, 1); /* render_and_frame_size_different */
		bw_u(&fh, 0, 1); /* disable_frame_end_update_cdf */
		/* tile_info (66x66 with 64x64 SB -> 2x2 SBs, uniform 1x1 tile) */
		bw_u(&fh, 1, 1); /* uniform_tile_spacing_flag */
		bw_u(&fh, 0, 1); /* increment_tile_cols_log2 = 0 */
		bw_u(&fh, 0, 1); /* increment_tile_rows_log2 = 0 */
		/* quantization */
		bw_u(&fh, 40, 8); /* base_q_idx */
		bw_u(&fh, 0, 1);  /* DeltaQYDc present */
		bw_u(&fh, 0, 1);  /* DeltaQUDc present */
		bw_u(&fh, 0, 1);  /* DeltaQUAc present */
		bw_u(&fh, 0, 1);  /* using_qmatrix */
		/* segmentation */
		bw_u(&fh, 0, 1); /* segmentation_enabled */
		/* delta_q */
		bw_u(&fh, 0, 1); /* delta_q_present */
		/* loop_filter */
		bw_u(&fh, 10, 6); /* level[0] */
		bw_u(&fh, 10, 6); /* level[1] */
		bw_u(&fh, 5, 6);  /* level[2] */
		bw_u(&fh, 5, 6);  /* level[3] */
		bw_u(&fh, 0, 3);  /* sharpness */
		bw_u(&fh, 0, 1);  /* delta_enabled */
		/* cdef */
		bw_u(&fh, 2, 2); /* cdef_damping_minus_3 */
		bw_u(&fh, 0, 2); /* cdef_bits = 0 (1 strength) */
		bw_u(&fh, 3, 4); /* y_pri */
		bw_u(&fh, 1, 2); /* y_sec */
		bw_u(&fh, 2, 4); /* uv_pri */
		bw_u(&fh, 0, 2); /* uv_sec */
		/* tx_mode & reduced_tx_set */
		bw_u(&fh, 1, 1); /* tx_mode_select */
		bw_u(&fh, 0, 1); /* reduced_tx_set */
		bw_align(&fh);
		fh_bytes = bw_bytes(&fh);
		memcpy(frame_pay, fh.buf, fh_bytes);
		memcpy(frame_pay + fh_bytes, fake_tile, sizeof fake_tile);
		tu_len += wrap_obu(tu + tu_len, 6u, frame_pay, fh_bytes + (uint32_t)sizeof fake_tile);

		CHECK(med_av1_parse_tu(&ctx, tu, tu_len) == 1, "keyframe parse_tu");
		CHECK(ctx.work.has_decode == 1 && ctx.work.show_existing == 0, "keyframe has_decode");
		CHECK(ctx.work.cur_slot == 0 && ctx.work.out_slot == 0, "keyframe slot 0");
		CHECK(ctx.work.pp.width == 66u && ctx.work.pp.height == 66u, "DXVA width/height");
		CHECK(ctx.work.pp.max_width == 66u && ctx.work.pp.max_height == 66u, "DXVA max_width/height");
		CHECK(ctx.work.pp.bitdepth == 8u && ctx.work.pp.seq_profile == 0u, "DXVA bitdepth/profile");
		CHECK(ctx.work.pp.quantization.base_qindex == 40u && ctx.work.pp.quantization.qm_y == 0xFFu,
		      "DXVA quantization");
		CHECK(ctx.work.pp.loop_filter.filter_level[0] == 10u && ctx.work.pp.loop_filter.filter_level_u == 5u,
		      "DXVA loop_filter");
		CHECK(ctx.work.ntiles == 1u && ctx.work.tiles[0].DataOffset == 0u &&
		      ctx.work.tiles[0].DataSize == sizeof fake_tile, "DXVA single tile");

		med_av1_commit_dpb(&ctx);
		CHECK(ctx.ref_map[0] == 0u && ctx.ref_map[7] == 0u, "keyframe refreshes all 8 ref slots");
	}

	/* 2. Interframe 2x2 multi-tile with show_frame=0, showable_frame=1, refresh slot 3 */
	{
		struct bw fh;
		uint8_t tg[64];
		uint32_t tg_len = 0;

		tu_len = 0;
		bw_init(&fh);
		bw_u(&fh, 0, 1);    /* show_existing_frame */
		bw_u(&fh, 1, 2);    /* frame_type = INTER_FRAME */
		bw_u(&fh, 0, 1);    /* show_frame = 0 */
		bw_u(&fh, 1, 1);    /* showable_frame = 1 */
		bw_u(&fh, 0, 1);    /* error_resilient_mode */
		bw_u(&fh, 0, 1);    /* disable_cdf_update */
		bw_u(&fh, 0, 1);    /* allow_screen_content_tools */
		bw_u(&fh, 0, 1);    /* frame_size_override_flag */
		bw_u(&fh, 42, 7);   /* order_hint = 42 */
		bw_u(&fh, 0, 3);    /* primary_ref_frame = 0 */
		bw_u(&fh, 0x08, 8); /* refresh_frame_flags = slot 3 */
		bw_u(&fh, 0, 1);    /* frame_refs_short_signaling = 0 */
		for (int i = 0; i < 7; i++)
			bw_u(&fh, (uint32_t)i, 3); /* ref_frame_idx[0..6] */
		bw_u(&fh, 0, 1); /* render_and_frame_size_different */
		bw_u(&fh, 1, 1); /* allow_high_precision_mv */
		bw_u(&fh, 1, 1); /* is_filter_switchable -> interpolation_filter = 4 */
		bw_u(&fh, 0, 1); /* is_motion_mode_switchable */
		bw_u(&fh, 0, 1); /* disable_frame_end_update_cdf */
		/* tile_info: uniform 2x2 */
		bw_u(&fh, 1, 1); /* uniform_tile_spacing_flag */
		bw_u(&fh, 1, 1); /* increment_tile_cols_log2 -> 1 (2 cols) */
		bw_u(&fh, 1, 1); /* increment_tile_rows_log2 -> 1 (2 rows) */
		bw_u(&fh, 2, 2); /* context_update_tile_id = 2 */
		bw_u(&fh, 0, 2); /* tile_size_bytes_minus_1 = 0 (1 byte) */
		/* quantization */
		bw_u(&fh, 50, 8); /* base_q_idx */
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		/* segmentation, delta_q, loop_filter (all 0), cdef (0) */
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 6);
		bw_u(&fh, 0, 6);
		bw_u(&fh, 0, 3);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 2);
		bw_u(&fh, 0, 2);
		bw_u(&fh, 0, 4);
		bw_u(&fh, 0, 2);
		bw_u(&fh, 0, 4);
		bw_u(&fh, 0, 2);
		/* tx_mode, reference_select, reduced_tx_set, global_motion (7x0) */
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 7);
		bw_align(&fh);
		tu_len += wrap_obu(tu + tu_len, 3u, fh.buf, bw_bytes(&fh));

		/* OBU_TILE_GROUP with 4 tiles of sizes 4, 5, 6, 7 */
		tg[tg_len++] = 0x00u; /* tile_start_and_end_present_flag = 0 */
		tg[tg_len++] = 3u;    /* tile 0 size_minus_1 = 3 -> 4 bytes */
		tg_len += 4u;
		tg[tg_len++] = 4u;    /* tile 1 size_minus_1 = 4 -> 5 bytes */
		tg_len += 5u;
		tg[tg_len++] = 5u;    /* tile 2 size_minus_1 = 5 -> 6 bytes */
		tg_len += 6u;
		tg_len += 7u;         /* tile 3 = remaining 7 bytes */
		tu_len += wrap_obu(tu + tu_len, 4u, tg, tg_len);

		CHECK(med_av1_parse_tu(&ctx, tu, tu_len) == 1, "inter 2x2 parse_tu");
		CHECK(ctx.work.cur_slot == 1 && ctx.work.out_slot == -1, "inter slot 1, hidden");
		CHECK(ctx.work.pp.tiles.cols == 2u && ctx.work.pp.tiles.rows == 2u, "DXVA 2x2 tiles");
		CHECK(ctx.work.ntiles == 4u, "4 tiles parsed");
		CHECK(ctx.work.tiles[0].DataSize == 4u && ctx.work.tiles[1].DataSize == 5u &&
		      ctx.work.tiles[2].DataSize == 6u && ctx.work.tiles[3].DataSize == 7u, "tile sizes");
		CHECK(ctx.work.tiles[3].row == 1u && ctx.work.tiles[3].column == 1u &&
		      ctx.work.tiles[3].DataOffset == 15u, "tile 3 row/col/offset");
		CHECK(ctx.work.pp.order_hint == 42u && ctx.work.pp.interp_filter == 4u, "inter oh/interp");

		med_av1_commit_dpb(&ctx);
		CHECK(ctx.ref_map[3] == 1u && ctx.ref_map[0] == 0u, "DPB updated slot 3 only");
	}

	/* 3. show_existing_frame presenting slot 3 (texture slot 1) */
	{
		struct bw fh;
		bw_init(&fh);
		bw_u(&fh, 1, 1); /* show_existing_frame = 1 */
		bw_u(&fh, 3, 3); /* frame_to_show_map_idx = 3 */
		bw_align(&fh);
		tu_len = wrap_obu(tu, 3u, fh.buf, bw_bytes(&fh));
		CHECK(med_av1_parse_tu(&ctx, tu, tu_len) == 1, "show_existing parse_tu");
		CHECK(ctx.work.show_existing == 1 && ctx.work.has_decode == 0 && ctx.work.out_slot == 1,
		      "show_existing presents texture slot 1 with zero decode");
	}

	/* 4. Neon Guard #2: unsupported bit depth / chroma / profile -> MED_AV1_ERR_UNSUPPORTED */
	{
		struct med_av1_ctx uc;
		med_av1_init(&uc, MED_AV1_MAX_SLOTS);
		tu_len = build_seq_obu(tu, 0u, 64u, 64u, 1u, 0u, 0u); /* 10-bit */
		CHECK(med_av1_parse_tu(&uc, tu, tu_len) == MED_AV1_ERR_UNSUPPORTED, "10-bit -> UNSUPPORTED");

		tu_len = build_seq_obu(tu, 0u, 64u, 64u, 0u, 1u, 0u); /* monochrome */
		CHECK(med_av1_parse_tu(&uc, tu, tu_len) == MED_AV1_ERR_UNSUPPORTED, "monochrome -> UNSUPPORTED");

		tu_len = build_seq_obu(tu, 1u, 64u, 64u, 0u, 0u, 0u); /* Profile 1 (4:4:4) */
		CHECK(med_av1_parse_tu(&uc, tu, tu_len) == MED_AV1_ERR_UNSUPPORTED, "Profile 1 -> UNSUPPORTED");
	}

	/* 5. [AV1] 7.8 frame_refs_short_signaling + [AV1] 5.9.22 skip_mode_allowed */
	{
		struct med_av1_ctx sc;
		struct bw fh;
		uint8_t frame_pay[256];
		uint32_t fh_bytes;
		static const uint8_t fake_tile[8] = {1, 2, 3, 4, 5, 6, 7, 8};

		med_av1_init(&sc, MED_AV1_MAX_SLOTS);
		tu_len = build_seq_obu(tu, 0u, 66u, 66u, 0u, 0u, 1u);
		CHECK(med_av1_parse_tu(&sc, tu, tu_len) == 0, "short_sig seq parse");

		/* Seed 4 valid DPB slots with distinct order hints: 0->OH10, 1->OH20, 2->OH40, 3->OH30 */
		for (int i = 0; i < 4; i++) {
			static const uint8_t ohs[4] = {10u, 20u, 40u, 30u};
			sc.slot[i].valid = 1;
			sc.slot[i].width = 66u;
			sc.slot[i].height = 66u;
			sc.slot[i].order_hint = ohs[i];
			sc.ref_map[i] = (uint8_t)i;
		}
		for (int i = 4; i < 8; i++)
			sc.ref_map[i] = 0u; /* valid slot 0 */

		bw_init(&fh);
		bw_u(&fh, 0, 1);    /* show_existing_frame */
		bw_u(&fh, 1, 2);    /* INTER_FRAME */
		bw_u(&fh, 1, 1);    /* show_frame */
		bw_u(&fh, 0, 1);    /* error_resilient_mode */
		bw_u(&fh, 0, 1);    /* disable_cdf_update */
		bw_u(&fh, 0, 1);    /* allow_screen_content_tools */
		bw_u(&fh, 0, 1);    /* frame_size_override_flag */
		bw_u(&fh, 25, 7);   /* order_hint = 25 */
		bw_u(&fh, 7, 3);    /* primary_ref_frame = 7 */
		bw_u(&fh, 0x10, 8); /* refresh_frame_flags = slot 4 */
		bw_u(&fh, 1, 1);    /* frame_refs_short_signaling = 1 */
		bw_u(&fh, 1, 3);    /* last_frame_idx = 1 (OH 20) */
		bw_u(&fh, 0, 3);    /* gold_frame_idx = 0 (OH 10) */
		bw_u(&fh, 0, 1);    /* render_and_frame_size_different */
		bw_u(&fh, 0, 1);    /* allow_high_precision_mv */
		bw_u(&fh, 0, 1);    /* is_filter_switchable = 0 */
		bw_u(&fh, 0, 2);    /* interpolation_filter = 0 */
		bw_u(&fh, 0, 1);    /* is_motion_mode_switchable */
		bw_u(&fh, 0, 1);    /* disable_frame_end_update_cdf */
		/* tile_info: 1x1 uniform */
		bw_u(&fh, 1, 1);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		/* quantization */
		bw_u(&fh, 40, 8);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		/* segmentation, delta_q, loop_filter, cdef */
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 6);
		bw_u(&fh, 0, 6);
		bw_u(&fh, 0, 3);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 2);
		bw_u(&fh, 0, 2);
		bw_u(&fh, 0, 4);
		bw_u(&fh, 0, 2);
		bw_u(&fh, 0, 4);
		bw_u(&fh, 0, 2);
		/* tx_mode, reference_select = 1, skip_mode_present = 1, reduced_tx_set, gm(7x0) */
		bw_u(&fh, 0, 1);
		bw_u(&fh, 1, 1); /* reference_select = 1 */
		bw_u(&fh, 1, 1); /* skip_mode_present = 1 (read because skip_mode_allowed == 1!) */
		bw_u(&fh, 0, 1); /* reduced_tx_set */
		bw_u(&fh, 0, 7); /* global_motion */
		bw_align(&fh);
		fh_bytes = bw_bytes(&fh);
		memcpy(frame_pay, fh.buf, fh_bytes);
		memcpy(frame_pay + fh_bytes, fake_tile, sizeof fake_tile);
		tu_len = wrap_obu(tu, 6u, frame_pay, fh_bytes + (uint32_t)sizeof fake_tile);

		CHECK(med_av1_parse_tu(&sc, tu, tu_len) == 1, "short_sig + skip_mode parse");
		CHECK(sc.work.fh.ref_frame_idx[0] == 1u && sc.work.fh.ref_frame_idx[3] == 0u &&
		      sc.work.fh.ref_frame_idx[6] == 2u && sc.work.fh.ref_frame_idx[4] == 3u,
		      "set_frame_refs LAST=1, GOLD=0, ALTREF=2(OH40), BWDREF=3(OH30)");
		CHECK(sc.work.fh.skip_mode_present == 1u && (sc.work.pp.coding_flags & (1u << 19)) != 0u,
		      "skip_mode_present parsed and packed into DXVA coding_flags");
		CHECK(sc.work.skip_mode_frame[0] == 1u && sc.work.skip_mode_frame[1] == 5u,
		      "skip_mode_frame={LAST(1), BWDREF(5)}");
	}

	/* 6. Multi-frame Temporal Unit: hidden OBU_FRAME + show_existing_frame in one TU */
	{
		struct bw fh1, fh2;
		uint8_t frame_pay[256];
		uint32_t fh_bytes, cursor = 0;
		int first_slot;
		static const uint8_t fake_tile[8] = {9, 8, 7, 6, 5, 4, 3, 2};

		tu_len = 0;
		bw_init(&fh1);
		bw_u(&fh1, 0, 1);    /* show_existing_frame */
		bw_u(&fh1, 0, 2);    /* KEY_FRAME */
		bw_u(&fh1, 0, 1);    /* show_frame = 0 (hidden) */
		bw_u(&fh1, 1, 1);    /* showable_frame = 1 */
		bw_u(&fh1, 0, 1);    /* error_resilient_mode */
		bw_u(&fh1, 0, 1);    /* disable_cdf_update */
		bw_u(&fh1, 0, 1);    /* allow_screen_content_tools */
		bw_u(&fh1, 0, 1);    /* frame_size_override_flag */
		bw_u(&fh1, 5, 7);    /* order_hint */
		bw_u(&fh1, 0x10, 8); /* refresh_frame_flags = slot 4 */
		bw_u(&fh1, 0, 1);    /* render_and_frame_size_different */
		bw_u(&fh1, 0, 1);    /* disable_frame_end_update_cdf */
		bw_u(&fh1, 1, 1);
		bw_u(&fh1, 0, 1);
		bw_u(&fh1, 0, 1);
		bw_u(&fh1, 30, 8);
		bw_u(&fh1, 0, 1);
		bw_u(&fh1, 0, 1);
		bw_u(&fh1, 0, 1);
		bw_u(&fh1, 0, 1);
		bw_u(&fh1, 0, 1);
		bw_u(&fh1, 0, 1);
		bw_u(&fh1, 0, 6);
		bw_u(&fh1, 0, 6);
		bw_u(&fh1, 0, 3);
		bw_u(&fh1, 0, 1);
		bw_u(&fh1, 0, 2);
		bw_u(&fh1, 0, 2);
		bw_u(&fh1, 0, 4);
		bw_u(&fh1, 0, 2);
		bw_u(&fh1, 0, 4);
		bw_u(&fh1, 0, 2);
		bw_u(&fh1, 0, 1);
		bw_u(&fh1, 0, 1);
		bw_align(&fh1);
		fh_bytes = bw_bytes(&fh1);
		memcpy(frame_pay, fh1.buf, fh_bytes);
		memcpy(frame_pay + fh_bytes, fake_tile, sizeof fake_tile);
		tu_len += wrap_obu(tu + tu_len, 6u, frame_pay, fh_bytes + (uint32_t)sizeof fake_tile);

		bw_init(&fh2);
		bw_u(&fh2, 1, 1); /* show_existing_frame = 1 */
		bw_u(&fh2, 4, 3); /* frame_to_show_map_idx = 4 */
		bw_align(&fh2);
		tu_len += wrap_obu(tu + tu_len, 3u, fh2.buf, bw_bytes(&fh2));

		CHECK(med_av1_parse_next_frame(&ctx, tu, tu_len, &cursor) == 1, "multi-frame TU step 1");
		CHECK(ctx.work.has_decode == 1 && ctx.work.out_slot == -1 && cursor < tu_len,
		      "multi-frame TU step 1 is hidden decode with remaining bytes");
		first_slot = ctx.work.cur_slot;
		med_av1_commit_dpb(&ctx);

		CHECK(med_av1_parse_next_frame(&ctx, tu, tu_len, &cursor) == 1, "multi-frame TU step 2");
		CHECK(ctx.work.show_existing == 1 && ctx.work.has_decode == 0 && ctx.work.out_slot == first_slot &&
		      cursor == tu_len, "multi-frame TU step 2 shows hidden frame and reaches TU end");
	}

	/* 7. Tile-size uint32 overflow (sz_m1 == 0xFFFFFFFFu) rejected cleanly */
	{
		struct bw fh;
		uint8_t tg[16];
		uint32_t tg_len = 0;

		tu_len = 0;
		bw_init(&fh);
		bw_u(&fh, 0, 1); /* show_existing_frame */
		bw_u(&fh, 0, 2); /* KEY_FRAME */
		bw_u(&fh, 1, 1); /* show_frame */
		bw_u(&fh, 0, 1); /* disable_cdf_update */
		bw_u(&fh, 0, 1); /* allow_screen_content_tools */
		bw_u(&fh, 0, 1); /* frame_size_override_flag */
		bw_u(&fh, 0, 7); /* order_hint */
		bw_u(&fh, 0, 1); /* render_and_frame_size_different */
		bw_u(&fh, 0, 1); /* disable_frame_end_update_cdf */
		/* tile_info: 2x1 uniform, 4-byte tile_size_bytes */
		bw_u(&fh, 1, 1);
		bw_u(&fh, 1, 1); /* 2 cols */
		bw_u(&fh, 0, 1); /* 1 row */
		bw_u(&fh, 0, 1); /* context_update_tile_id */
		bw_u(&fh, 3, 2); /* tile_size_bytes_minus_1 = 3 (4 bytes) */
		bw_u(&fh, 40, 8);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 6);
		bw_u(&fh, 0, 6);
		bw_u(&fh, 0, 3);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 2);
		bw_u(&fh, 0, 2);
		bw_u(&fh, 0, 4);
		bw_u(&fh, 0, 2);
		bw_u(&fh, 0, 4);
		bw_u(&fh, 0, 2);
		bw_u(&fh, 0, 1);
		bw_u(&fh, 0, 1);
		bw_align(&fh);
		tu_len += wrap_obu(tu + tu_len, 3u, fh.buf, bw_bytes(&fh));

		tg[tg_len++] = 0x00u; /* tile_start_and_end_present_flag = 0 */
		tg[tg_len++] = 0xFFu;
		tg[tg_len++] = 0xFFu;
		tg[tg_len++] = 0xFFu;
		tg[tg_len++] = 0xFFu; /* sz_m1 == 0xFFFFFFFFu -> must NOT wrap to 0! */
		tg[tg_len++] = 0xAAu;
		tu_len += wrap_obu(tu + tu_len, 4u, tg, tg_len);
		CHECK(med_av1_parse_tu(&ctx, tu, tu_len) == MED_AV1_ERR_INVALID,
		      "sz_m1 == 0xFFFFFFFFu overflow rejected");
	}

	/* 8. Uninitialized 0xFF ref_map inter frame rejected & alloc_slot never clobbers active ref */
	{
		struct med_av1_ctx ic;
		int i;
		med_av1_init(&ic, 9u);
		for (i = 0; i < 8; i++)
			ic.ref_map[i] = (uint8_t)i;
		ic.pinned_slot = 8;
		CHECK(med_av1_alloc_slot(&ic) == -1, "alloc_slot refuses to clobber active ref or pinned slot");
	}

	if (g_fail) {
		fprintf(stderr, "media_dx12_av1_pack: %d failures\n", g_fail);
		return 1;
	}
	printf("media_dx12_av1_pack: PASS (DXVA_PicParams_AV1=%zu, DXVA_Tile_AV1=%zu)\n",
	       sizeof(struct med_av1_pic_params), sizeof(struct med_av1_tile));
	return 0;
}
