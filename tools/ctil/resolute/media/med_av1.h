/* med_av1.h - Shared pure-C99 AV1 8-slot DPB, OBU/tile-group parser, and DXVA2/D3D12Video packer
 * built on derived mfmt.h parsers (src/lib/mediafmt/av1.lisp). Zero FFmpeg, zero OS headers.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Used by both meddx12.c (D3D12_VIDEO_DECODE_PROFILE_AV1_PROFILE0) and medvk.c (VK_KHR_video_decode_av1),
 * and unit-tested headlessly by tests/media/dx12_av1_pack.c.
 */
#ifndef CTIL_MED_AV1_H
#define CTIL_MED_AV1_H

#include <stdint.h>
#include <string.h>

#include "mfmt.h"

enum {
	MED_AV1_REFS = 8,
	MED_AV1_REFS_PER_FRAME = 7,
	MED_AV1_MAX_SLOTS = 10,     /* 8 logical ref_frame_map slots + 1 current + 1 pinned output */
	MED_AV1_MAX_TILES = 256,
	MED_AV1_ERR_INVALID = -1,
	MED_AV1_ERR_UNSUPPORTED = -2
};

/* ---- Packed DXVA2 / D3D12Video AV1 ABI structs (match <dxva.h> byte-for-byte) */

#pragma pack(push, 1)

struct med_av1_pic_entry {
	uint32_t width;
	uint32_t height;
	int32_t wmmat[6];
	uint8_t global_motion_flags; /* bit0: wminvalid, bits1..2: wmtype */
	uint8_t Index;
	uint16_t Reserved16Bits;
};

struct med_av1_pic_params {
	uint32_t width;
	uint32_t height;
	uint32_t max_width;
	uint32_t max_height;
	uint8_t CurrPicTextureIndex;
	uint8_t superres_denom;
	uint8_t bitdepth;
	uint8_t seq_profile;

	struct {
		uint8_t cols;
		uint8_t rows;
		uint16_t context_update_id;
		uint16_t widths[64];
		uint16_t heights[64];
	} tiles;

	uint32_t coding_flags;       /* CodingParamToolFlags */
	uint8_t format_flags;        /* FormatAndPictureInfoFlags */

	uint8_t primary_ref_frame;
	uint8_t order_hint;
	uint8_t order_hint_bits;

	struct med_av1_pic_entry frame_refs[7];
	uint8_t RefFrameMapTextureIndex[8];

	struct {
		uint8_t filter_level[2];
		uint8_t filter_level_u;
		uint8_t filter_level_v;
		uint8_t sharpness_level;
		uint8_t control_flags;
		int8_t ref_deltas[8];
		int8_t mode_deltas[2];
		uint8_t delta_lf_res;
		uint8_t frame_restoration_type[3];
		uint16_t log2_restoration_unit_size[3];
		uint16_t Reserved16Bits;
	} loop_filter;

	struct {
		uint8_t control_flags;
		uint8_t base_qindex;
		int8_t y_dc_delta_q;
		int8_t u_dc_delta_q;
		int8_t v_dc_delta_q;
		int8_t u_ac_delta_q;
		int8_t v_ac_delta_q;
		uint8_t qm_y;
		uint8_t qm_u;
		uint8_t qm_v;
		uint16_t Reserved16Bits;
	} quantization;

	struct {
		uint8_t control_flags;
		uint8_t y_strengths[8];
		uint8_t uv_strengths[8];
	} cdef;

	uint8_t interp_filter;

	struct {
		uint8_t control_flags;
		uint8_t Reserved24Bits[3];
		uint8_t feature_mask[8];
		int16_t feature_data[8][8];
	} segmentation;

	struct {
		uint16_t control_flags;
		uint16_t grain_seed;
		uint8_t scaling_points_y[14][2];
		uint8_t num_y_points;
		uint8_t scaling_points_cb[10][2];
		uint8_t num_cb_points;
		uint8_t scaling_points_cr[10][2];
		uint8_t num_cr_points;
		uint8_t ar_coeffs_y[24];
		uint8_t ar_coeffs_cb[25];
		uint8_t ar_coeffs_cr[25];
		uint8_t cb_mult;
		uint8_t cb_luma_mult;
		uint8_t cr_mult;
		uint8_t cr_luma_mult;
		uint8_t Reserved8Bits;
		int16_t cb_offset;
		int16_t cr_offset;
	} film_grain;

	uint32_t Reserved32Bits;
	uint32_t StatusReportFeedbackNumber;
};

struct med_av1_tile {
	uint32_t DataOffset;
	uint32_t DataSize;
	uint16_t row;
	uint16_t column;
	uint16_t Reserved16Bits;
	uint8_t anchor_frame;
	uint8_t Reserved8Bits;
};

#pragma pack(pop)

/* ---- AV1 DPB slot & per-picture decode work */

struct med_av1_slot {
	uint8_t valid;
	uint8_t frame_type;
	uint8_t order_hint;
	uint8_t ref_frame_sign_bias;
	uint8_t disable_frame_end_update_cdf;
	uint8_t segmentation_enabled;
	uint8_t color_range;
	uint8_t color_matrix;
	uint8_t chroma_pos;
	uint32_t width;
	uint32_t height;
	uint32_t render_w;
	uint32_t render_h;
	uint32_t current_frame_id;
	uint8_t saved_order_hints[8];
	int8_t saved_ref_deltas[8];
	int8_t saved_mode_deltas[2];
	uint8_t saved_seg_mask[8];
	int16_t saved_seg_data[8][8];
	int64_t pts;
};

struct med_av1_work {
	int has_decode;         /* 1 if GPU decode must run for cur_slot */
	int show_existing;      /* 1 if show_existing_frame presents an already-decoded slot */
	int cur_slot;           /* destination DPB texture slot (when has_decode == 1) */
	int out_slot;           /* slot to present immediately, or -1 if show_frame == 0 */
	uint32_t coded_w;
	uint32_t coded_h;
	uint32_t frame_hdr_off; /* offset in input TU buffer */
	uint32_t frame_hdr_len;
	uint32_t ntiles;
	uint32_t tile_src_off[MED_AV1_MAX_TILES]; /* offset in input TU buffer */
	uint32_t tile_src_len[MED_AV1_MAX_TILES];
	uint32_t bitstream_bytes;
	uint8_t skip_mode_frame[2];
	uint8_t ref_frame_sign_bias;
	int8_t lf_ref_deltas[8];
	int8_t lf_mode_deltas[2];
	uint8_t seg_mask[8];
	int16_t seg_data[8][8];
	struct mfmt_av1_frame_header fh;
	struct med_av1_pic_params pp;
	struct med_av1_tile tiles[MED_AV1_MAX_TILES];
};

struct med_av1_ctx {
	uint32_t max_slots;     /* pool size (<= MED_AV1_MAX_SLOTS, >= 9) */
	int has_seq;
	int seq_dirty;
	struct mfmt_av1_seq_header sh;
	struct med_av1_slot slot[MED_AV1_MAX_SLOTS];
	uint8_t ref_map[MED_AV1_REFS]; /* AV1 ref slot 0..7 -> texture slot or 0xFF */
	int pinned_slot;        /* currently exposed GPU-resident output slot, or -1 */
	uint32_t status_seq;
	int64_t next_pts;
	struct med_av1_work work;
};

static inline void med_av1_default_lf_deltas(int8_t ref_d[8], int8_t mode_d[2])
{
	ref_d[0] = 1;
	ref_d[1] = 0;
	ref_d[2] = 0;
	ref_d[3] = 0;
	ref_d[4] = -1;
	ref_d[5] = 0;
	ref_d[6] = -1;
	ref_d[7] = -1;
	mode_d[0] = 0;
	mode_d[1] = 0;
}

static inline void med_av1_init(struct med_av1_ctx *c, uint32_t max_slots)
{
	memset(c, 0, sizeof *c);
	if (max_slots < 9u)
		max_slots = 9u;
	if (max_slots > MED_AV1_MAX_SLOTS)
		max_slots = MED_AV1_MAX_SLOTS;
	c->max_slots = max_slots;
	memset(c->ref_map, 0xFF, sizeof c->ref_map);
	c->pinned_slot = -1;
	c->work.cur_slot = -1;
	c->work.out_slot = -1;
}

/* Clear DPB slots & ref_map on session resize (preserves sequence header & active work). */
static inline void med_av1_reset_dpb(struct med_av1_ctx *c)
{
	uint32_t i;
	for (i = 0; i < MED_AV1_MAX_SLOTS; i++)
		c->slot[i].valid = 0;
	memset(c->ref_map, 0xFF, sizeof c->ref_map);
	c->pinned_slot = -1;
}

/* [AV1] 5.9.10: get_relative_dist(a, b) */
static inline int32_t med_av1_rel_dist(const struct mfmt_av1_seq_header *sh, uint32_t a, uint32_t b)
{
	int32_t diff, m;
	if (!sh->enable_order_hint || sh->order_hint_bits == 0)
		return 0;
	diff = (int32_t)a - (int32_t)b;
	m = 1 << (sh->order_hint_bits - 1);
	diff = (diff & (m - 1)) - (diff & m);
	return diff;
}

/* [AV1] 7.8: set_frame_refs() for frame_refs_short_signaling == 1. */
static inline int med_av1_set_frame_refs(const struct med_av1_ctx *c, struct mfmt_av1_frame_header *fh)
{
	int8_t rf[MED_AV1_REFS_PER_FRAME];
	uint8_t used[MED_AV1_REFS];
	int32_t shifted[MED_AV1_REFS];
	int32_t cur_hint, last_hint, gold_hint;
	uint32_t last_idx = fh->last_frame_idx & 7u;
	uint32_t gold_idx = fh->gold_frame_idx & 7u;
	static const uint8_t ref_list[5] = {1u, 2u, 4u, 5u, 6u}; /* LAST2, LAST3, BWDREF, ALTREF2, ALTREF */
	uint32_t i, r;

	if (!c->sh.enable_order_hint || c->sh.order_hint_bits == 0)
		return MED_AV1_ERR_INVALID;

	for (i = 0; i < MED_AV1_REFS_PER_FRAME; i++)
		rf[i] = -1;
	memset(used, 0, sizeof used);

	rf[0] = (int8_t)last_idx;
	used[last_idx] = 1;
	rf[3] = (int8_t)gold_idx;
	used[gold_idx] = 1;

	cur_hint = 1 << (c->sh.order_hint_bits - 1u);
	for (i = 0; i < MED_AV1_REFS; i++) {
		uint8_t tex = c->ref_map[i];
		uint32_t oh = (tex < c->max_slots && c->slot[tex].valid) ? c->slot[tex].order_hint : 0u;
		shifted[i] = cur_hint + med_av1_rel_dist(&c->sh, oh, fh->order_hint);
	}
	last_hint = shifted[last_idx];
	gold_hint = shifted[gold_idx];
	if (last_hint >= cur_hint || gold_hint >= cur_hint)
		return MED_AV1_ERR_INVALID;

	/* find_latest_backward -> ALTREF (6) */
	{
		int best = -1;
		int32_t best_h = 0;
		for (i = 0; i < MED_AV1_REFS; i++) {
			if (!used[i] && shifted[i] >= cur_hint && (best < 0 || shifted[i] > best_h)) {
				best = (int)i;
				best_h = shifted[i];
			}
		}
		if (best >= 0) {
			rf[6] = (int8_t)best;
			used[best] = 1;
		}
	}
	/* find_earliest_backward -> BWDREF (4), then ALTREF2 (5) */
	for (r = 4u; r <= 5u; r++) {
		int best = -1;
		int32_t best_h = 0;
		for (i = 0; i < MED_AV1_REFS; i++) {
			if (!used[i] && shifted[i] >= cur_hint && (best < 0 || shifted[i] < best_h)) {
				best = (int)i;
				best_h = shifted[i];
			}
		}
		if (best >= 0) {
			rf[r] = (int8_t)best;
			used[best] = 1;
		}
	}
	/* find_latest_forward for remaining slots in Ref_Frame_List */
	for (r = 0; r < 5u; r++) {
		uint8_t slot_id = ref_list[r];
		if (rf[slot_id] < 0) {
			int best = -1;
			int32_t best_h = 0;
			for (i = 0; i < MED_AV1_REFS; i++) {
				if (!used[i] && shifted[i] < cur_hint && (best < 0 || shifted[i] > best_h)) {
					best = (int)i;
					best_h = shifted[i];
				}
			}
			if (best >= 0) {
				rf[slot_id] = (int8_t)best;
				used[best] = 1;
			}
		}
	}
	/* Fallback for any remaining unassigned ref slot: earliest order hint across all 8 slots */
	{
		int earliest = 0;
		for (i = 1u; i < MED_AV1_REFS; i++) {
			if (shifted[i] < shifted[earliest])
				earliest = (int)i;
		}
		for (i = 0; i < MED_AV1_REFS_PER_FRAME; i++) {
			if (rf[i] < 0)
				rf[i] = (int8_t)earliest;
			fh->ref_frame_idx[i] = (uint32_t)rf[i];
		}
	}
	return 0;
}

/* [AV1] 5.9.22: skip_mode_params() - compute skip_mode_allowed and SkipModeFrame[2]. */
static inline int med_av1_compute_skip_mode(const struct med_av1_ctx *c,
					    const struct mfmt_av1_frame_header *fh,
					    uint8_t skip_frame[2])
{
	int fwd_idx = -1, bwd_idx = -1, fwd2_idx = -1;
	uint32_t fwd_hint = 0, bwd_hint = 0, fwd2_hint = 0;
	uint32_t i;

	skip_frame[0] = 0;
	skip_frame[1] = 0;
	if (fh->frame_is_intra || !fh->reference_select || !c->sh.enable_order_hint)
		return 0;

	for (i = 0; i < MED_AV1_REFS_PER_FRAME; i++) {
		uint8_t ridx = (uint8_t)(fh->ref_frame_idx[i] & 7u);
		uint8_t tex = c->ref_map[ridx];
		uint32_t rh;
		int32_t d;
		if (tex >= c->max_slots || !c->slot[tex].valid)
			continue;
		rh = c->slot[tex].order_hint;
		d = med_av1_rel_dist(&c->sh, rh, fh->order_hint);
		if (d < 0) {
			if (fwd_idx < 0 || med_av1_rel_dist(&c->sh, rh, fwd_hint) > 0) {
				fwd_idx = (int)i;
				fwd_hint = rh;
			}
		} else if (d > 0) {
			if (bwd_idx < 0 || med_av1_rel_dist(&c->sh, rh, bwd_hint) < 0) {
				bwd_idx = (int)i;
				bwd_hint = rh;
			}
		}
	}
	if (fwd_idx < 0)
		return 0;
	if (bwd_idx >= 0) {
		int a = fwd_idx < bwd_idx ? fwd_idx : bwd_idx;
		int b = fwd_idx < bwd_idx ? bwd_idx : fwd_idx;
		skip_frame[0] = (uint8_t)(a + 1);
		skip_frame[1] = (uint8_t)(b + 1);
		return 1;
	}
	for (i = 0; i < MED_AV1_REFS_PER_FRAME; i++) {
		uint8_t ridx = (uint8_t)(fh->ref_frame_idx[i] & 7u);
		uint8_t tex = c->ref_map[ridx];
		uint32_t rh;
		if (tex >= c->max_slots || !c->slot[tex].valid)
			continue;
		rh = c->slot[tex].order_hint;
		if (med_av1_rel_dist(&c->sh, rh, fwd_hint) < 0) {
			if (fwd2_idx < 0 || med_av1_rel_dist(&c->sh, rh, fwd2_hint) > 0) {
				fwd2_idx = (int)i;
				fwd2_hint = rh;
			}
		}
	}
	if (fwd2_idx >= 0) {
		int a = fwd_idx < fwd2_idx ? fwd_idx : fwd2_idx;
		int b = fwd_idx < fwd2_idx ? fwd2_idx : fwd_idx;
		skip_frame[0] = (uint8_t)(a + 1);
		skip_frame[1] = (uint8_t)(b + 1);
		return 1;
	}
	return 0;
}

static inline int med_av1_alloc_slot(const struct med_av1_ctx *c)
{
	uint32_t i, r;
	for (i = 0; i < c->max_slots; i++) {
		int in_use = ((int)i == c->pinned_slot);
		for (r = 0; r < MED_AV1_REFS && !in_use; r++) {
			if (c->ref_map[r] == (uint8_t)i)
				in_use = 1;
		}
		if (!in_use)
			return (int)i;
	}
	/* Never clobber an active reference or pinned output slot. */
	return -1;
}

static inline int med_av1_parse_tile_group(struct med_av1_ctx *c, const uint8_t *buf, uint32_t tg_off,
					   uint32_t tg_len)
{
	struct med_av1_work *w = &c->work;
	const struct mfmt_av1_frame_header *fh = &w->fh;
	uint32_t cols = fh->ti_tile_cols ? fh->ti_tile_cols : 1u;
	uint32_t rows = fh->ti_tile_rows ? fh->ti_tile_rows : 1u;
	uint32_t num_tiles = cols * rows;
	uint32_t tg_start = 0, tg_end = num_tiles - 1u;
	uint32_t pos = 0, t;

	if (tg_len == 0)
		return MED_AV1_ERR_INVALID;
	if (num_tiles > 1u) {
		uint32_t tile_bits = fh->ti_tile_cols_log2 + fh->ti_tile_rows_log2;
		uint32_t bit_pos = 0;
		uint8_t flag = (buf[tg_off] >> 7) & 1u;
		bit_pos = 1u;
		if (flag) {
			uint32_t i;
			tg_start = 0;
			tg_end = 0;
			if (((1u + 2u * tile_bits + 7u) >> 3) > tg_len)
				return MED_AV1_ERR_INVALID;
			for (i = 0; i < tile_bits; i++) {
				uint32_t b = (buf[tg_off + (bit_pos >> 3)] >> (7u - (bit_pos & 7u))) & 1u;
				tg_start = (tg_start << 1) | b;
				bit_pos++;
			}
			for (i = 0; i < tile_bits; i++) {
				uint32_t b = (buf[tg_off + (bit_pos >> 3)] >> (7u - (bit_pos & 7u))) & 1u;
				tg_end = (tg_end << 1) | b;
				bit_pos++;
			}
		}
		pos = (bit_pos + 7u) >> 3;
	}
	if (tg_start > tg_end || tg_end >= num_tiles || pos > tg_len)
		return MED_AV1_ERR_INVALID;

	for (t = tg_start; t <= tg_end; t++) {
		uint32_t tsz;
		if (w->ntiles >= MED_AV1_MAX_TILES)
			return MED_AV1_ERR_INVALID;
		if (t == tg_end) {
			if (pos >= tg_len)
				return MED_AV1_ERR_INVALID;
			tsz = tg_len - pos;
		} else {
			uint32_t sb = fh->ti_tile_size_bytes ? fh->ti_tile_size_bytes : 1u;
			uint32_t k, sz_m1 = 0;
			uint64_t tsz64;
			if (sb > 4u || pos > tg_len || sb > tg_len - pos)
				return MED_AV1_ERR_INVALID;
			for (k = 0; k < sb; k++)
				sz_m1 |= (uint32_t)buf[tg_off + pos + k] << (8u * k);
			pos += sb;
			tsz64 = (uint64_t)sz_m1 + 1ull;
			if (tsz64 == 0ull || tsz64 > (uint64_t)(tg_len - pos))
				return MED_AV1_ERR_INVALID;
			tsz = (uint32_t)tsz64;
		}
		if (tsz == 0u || w->bitstream_bytes > UINT32_MAX - tsz)
			return MED_AV1_ERR_INVALID;
		w->tile_src_off[w->ntiles] = tg_off + pos;
		w->tile_src_len[w->ntiles] = tsz;
		memset(&w->tiles[w->ntiles], 0, sizeof w->tiles[w->ntiles]);
		w->tiles[w->ntiles].DataOffset = w->bitstream_bytes;
		w->tiles[w->ntiles].DataSize = tsz;
		w->tiles[w->ntiles].row = (uint16_t)(t / cols);
		w->tiles[w->ntiles].column = (uint16_t)(t % cols);
		w->tiles[w->ntiles].anchor_frame = 0xFFu;
		w->bitstream_bytes += tsz;
		w->ntiles++;
		pos += tsz;
	}
	return 0;
}

static inline void med_av1_pack_dxva(struct med_av1_ctx *c)
{
	struct med_av1_work *w = &c->work;
	const struct mfmt_av1_seq_header *sh = &c->sh;
	const struct mfmt_av1_frame_header *fh = &w->fh;
	struct med_av1_pic_params *pp = &w->pp;
	uint32_t i, j;

	memset(pp, 0, sizeof *pp);
	pp->width = fh->frame_width;
	pp->height = fh->frame_height;
	pp->max_width = sh->max_frame_width ? sh->max_frame_width : pp->width;
	pp->max_height = sh->max_frame_height ? sh->max_frame_height : pp->height;
	pp->CurrPicTextureIndex = (uint8_t)w->cur_slot;
	pp->superres_denom = (uint8_t)(fh->superres_denom ? fh->superres_denom : 8u);
	pp->bitdepth = (uint8_t)(sh->cc_bit_depth ? sh->cc_bit_depth : 8u);
	pp->seq_profile = (uint8_t)sh->seq_profile;

	pp->tiles.cols = (uint8_t)(fh->ti_tile_cols ? fh->ti_tile_cols : 1u);
	pp->tiles.rows = (uint8_t)(fh->ti_tile_rows ? fh->ti_tile_rows : 1u);
	pp->tiles.context_update_id = (uint16_t)fh->ti_context_update_tile_id;
	for (i = 0; i < pp->tiles.cols && i < 64u; i++) {
		pp->tiles.widths[i] = fh->ti_uniform_tile_spacing_flag
			? (uint16_t)fh->ti_col_width_sb[i]
			: (uint16_t)(fh->ti_width_in_sbs_minus_1[i] + 1u);
	}
	for (i = 0; i < pp->tiles.rows && i < 64u; i++) {
		pp->tiles.heights[i] = fh->ti_uniform_tile_spacing_flag
			? (uint16_t)fh->ti_row_height_sb[i]
			: (uint16_t)(fh->ti_height_in_sbs_minus_1[i] + 1u);
	}

	/* CodingParamToolFlags (exact bit layout matching DXVA_PicParams_AV1.coding) */
	pp->coding_flags =
		((uint32_t)(sh->use_128x128_superblock & 1u) << 0) |
		((uint32_t)(sh->enable_intra_edge_filter & 1u) << 1) |
		((uint32_t)(sh->enable_interintra_compound & 1u) << 2) |
		((uint32_t)(sh->enable_masked_compound & 1u) << 3) |
		((uint32_t)(fh->allow_warped_motion & 1u) << 4) |
		((uint32_t)(sh->enable_dual_filter & 1u) << 5) |
		((uint32_t)(sh->enable_jnt_comp & 1u) << 6) |
		((uint32_t)(fh->allow_screen_content_tools & 1u) << 7) |
		((uint32_t)(fh->force_integer_mv & 1u) << 8) |
		((uint32_t)(sh->enable_cdef & 1u) << 9) |
		((uint32_t)(sh->enable_restoration & 1u) << 10) |
		((uint32_t)(sh->film_grain_params_present & 1u) << 11) |
		((uint32_t)(fh->allow_intrabc & 1u) << 12) |
		((uint32_t)(fh->allow_high_precision_mv & 1u) << 13) |
		((uint32_t)(fh->is_motion_mode_switchable & 1u) << 14) |
		((uint32_t)(sh->enable_filter_intra & 1u) << 15) |
		((uint32_t)(fh->disable_frame_end_update_cdf & 1u) << 16) |
		((uint32_t)(fh->disable_cdf_update & 1u) << 17) |
		((uint32_t)(fh->reference_select & 1u) << 18) |
		((uint32_t)(fh->skip_mode_present & 1u) << 19) |
		((uint32_t)(fh->reduced_tx_set & 1u) << 20) |
		((uint32_t)(fh->superres_denom > 8u ? 1u : 0u) << 21) |
		((uint32_t)(fh->tx_mode & 3u) << 22) |
		((uint32_t)(fh->use_ref_frame_mvs & 1u) << 24) |
		((uint32_t)(sh->enable_ref_frame_mvs & 1u) << 25) |
		((uint32_t)(fh->refresh_frame_flags != 0 ? 1u : 0u) << 26);

	/* FormatAndPictureInfoFlags */
	pp->format_flags =
		(uint8_t)(((fh->frame_type & 3u) << 0) |
			  ((fh->show_frame & 1u) << 2) |
			  ((fh->showable_frame & 1u) << 3) |
			  ((sh->cc_subsampling_x & 1u) << 4) |
			  ((sh->cc_subsampling_y & 1u) << 5) |
			  ((sh->cc_mono_chrome & 1u) << 6));

	pp->primary_ref_frame = (uint8_t)fh->primary_ref_frame;
	pp->order_hint = (uint8_t)fh->order_hint;
	pp->order_hint_bits = (uint8_t)(sh->enable_order_hint ? sh->order_hint_bits : 0u);

	for (i = 0; i < MED_AV1_REFS; i++)
		pp->RefFrameMapTextureIndex[i] = c->ref_map[i];

	for (i = 0; i < MED_AV1_REFS_PER_FRAME; i++) {
		uint8_t ridx = fh->frame_is_intra ? 0u : (uint8_t)(fh->ref_frame_idx[i] & 7u);
		uint8_t tex = c->ref_map[ridx];
		pp->frame_refs[i].Index = ridx; /* 0..7 index into RefFrameMapTextureIndex[] */
		if (!fh->frame_is_intra && tex < c->max_slots && c->slot[tex].valid) {
			pp->frame_refs[i].width = c->slot[tex].width;
			pp->frame_refs[i].height = c->slot[tex].height;
		}
		/* Identity global motion (av1.lisp fails closed on non-identity gm) */
		pp->frame_refs[i].wmmat[2] = 1 << 16;
		pp->frame_refs[i].wmmat[5] = 1 << 16;
		pp->frame_refs[i].global_motion_flags = 0;
	}

	/* Loop filter & restoration */
	pp->loop_filter.filter_level[0] = (uint8_t)fh->lf_level_0;
	pp->loop_filter.filter_level[1] = (uint8_t)fh->lf_level_1;
	pp->loop_filter.filter_level_u = (uint8_t)fh->lf_level_2;
	pp->loop_filter.filter_level_v = (uint8_t)fh->lf_level_3;
	pp->loop_filter.sharpness_level = (uint8_t)fh->lf_sharpness;
	pp->loop_filter.control_flags = (uint8_t)(
		((fh->lf_delta_enabled & 1u) << 0) |
		((fh->lf_delta_update & 1u) << 1) |
		((fh->delta_lf_multi & 1u) << 2) |
		((fh->delta_lf_present & 1u) << 3));
	memcpy(pp->loop_filter.ref_deltas, w->lf_ref_deltas, 8);
	memcpy(pp->loop_filter.mode_deltas, w->lf_mode_deltas, 2);
	pp->loop_filter.delta_lf_res = (uint8_t)fh->delta_lf_res;
	for (i = 0; i < 3u; i++) {
		static const uint8_t lr_map[4] = {0, 3, 1, 2}; /* AV1 lr_type -> DXVA restoration type */
		uint32_t rt = fh->lr_uses_lr ? (fh->lr_lr_type[i] & 3u) : 0u;
		pp->loop_filter.frame_restoration_type[i] = lr_map[rt];
		if (rt != 0u) {
			uint32_t l2 = 6u + fh->lr_unit_shift - (i > 0u ? fh->lr_uv_shift : 0u);
			pp->loop_filter.log2_restoration_unit_size[i] = (uint16_t)l2;
		} else {
			pp->loop_filter.log2_restoration_unit_size[i] = 0u;
		}
	}

	/* Quantization */
	pp->quantization.control_flags = (uint8_t)(
		((fh->delta_q_present & 1u) << 0) |
		((fh->delta_q_res & 3u) << 1));
	pp->quantization.base_qindex = (uint8_t)fh->q_base_q_idx;
	pp->quantization.y_dc_delta_q = (int8_t)fh->q_delta_q_y_dc;
	pp->quantization.u_dc_delta_q = (int8_t)fh->q_delta_q_u_dc;
	pp->quantization.v_dc_delta_q = (int8_t)fh->q_delta_q_v_dc;
	pp->quantization.u_ac_delta_q = (int8_t)fh->q_delta_q_u_ac;
	pp->quantization.v_ac_delta_q = (int8_t)fh->q_delta_q_v_ac;
	pp->quantization.qm_y = fh->q_using_qmatrix ? (uint8_t)fh->q_qm_y : 0xFFu;
	pp->quantization.qm_u = fh->q_using_qmatrix ? (uint8_t)fh->q_qm_u : 0xFFu;
	pp->quantization.qm_v = fh->q_using_qmatrix ? (uint8_t)fh->q_qm_v : 0xFFu;

	/* CDEF */
	pp->cdef.control_flags = (uint8_t)(
		((fh->cdef_damping_minus_3 & 3u) << 0) |
		((fh->cdef_bits & 3u) << 2));
	for (i = 0; i < (1u << (fh->cdef_bits & 3u)) && i < 8u; i++) {
		pp->cdef.y_strengths[i] = (uint8_t)((fh->cdef_y_pri_strength[i] & 0x3Fu) |
						    ((fh->cdef_y_sec_strength[i] & 3u) << 6));
		pp->cdef.uv_strengths[i] = (uint8_t)((fh->cdef_uv_pri_strength[i] & 0x3Fu) |
						     ((fh->cdef_uv_sec_strength[i] & 3u) << 6));
	}

	pp->interp_filter = (uint8_t)fh->interpolation_filter;

	/* Segmentation */
	pp->segmentation.control_flags = (uint8_t)(
		((fh->seg_enabled & 1u) << 0) |
		((fh->seg_update_map & 1u) << 1) |
		((fh->seg_update_data & 1u) << 2) |
		((fh->seg_temporal_update & 1u) << 3));
	for (i = 0; i < 8u; i++) {
		pp->segmentation.feature_mask[i] = w->seg_mask[i];
		for (j = 0; j < 8u; j++)
			pp->segmentation.feature_data[i][j] = w->seg_data[i][j];
	}

	/* Film grain */
	if (fh->fg_apply_grain) {
		pp->film_grain.control_flags = (uint16_t)(
			((fh->fg_apply_grain & 1u) << 0) |
			((fh->fg_grain_scaling_minus_8 & 3u) << 1) |
			((fh->fg_chroma_scaling_from_luma & 1u) << 3) |
			((fh->fg_ar_coeff_lag & 3u) << 4) |
			((fh->fg_ar_coeff_shift_minus_6 & 3u) << 6) |
			((fh->fg_grain_scale_shift & 3u) << 8) |
			((fh->fg_overlap_flag & 1u) << 10) |
			((fh->fg_clip_to_restricted_range & 1u) << 11) |
			((sh->cc_matrix_coefficients == 0u ? 1u : 0u) << 12));
		pp->film_grain.grain_seed = (uint16_t)fh->fg_grain_seed;
		pp->film_grain.num_y_points = (uint8_t)fh->fg_num_y_points;
		for (i = 0; i < fh->fg_num_y_points && i < 14u; i++) {
			pp->film_grain.scaling_points_y[i][0] = (uint8_t)fh->fg_point_y_value[i];
			pp->film_grain.scaling_points_y[i][1] = (uint8_t)fh->fg_point_y_scaling[i];
		}
		pp->film_grain.num_cb_points = (uint8_t)fh->fg_num_cb_points;
		for (i = 0; i < fh->fg_num_cb_points && i < 10u; i++) {
			pp->film_grain.scaling_points_cb[i][0] = (uint8_t)fh->fg_point_cb_value[i];
			pp->film_grain.scaling_points_cb[i][1] = (uint8_t)fh->fg_point_cb_scaling[i];
		}
		pp->film_grain.num_cr_points = (uint8_t)fh->fg_num_cr_points;
		for (i = 0; i < fh->fg_num_cr_points && i < 10u; i++) {
			pp->film_grain.scaling_points_cr[i][0] = (uint8_t)fh->fg_point_cr_value[i];
			pp->film_grain.scaling_points_cr[i][1] = (uint8_t)fh->fg_point_cr_scaling[i];
		}
		for (i = 0; i < 24u; i++)
			pp->film_grain.ar_coeffs_y[i] = (uint8_t)fh->fg_ar_coeffs_y_plus_128[i];
		for (i = 0; i < 25u; i++) {
			pp->film_grain.ar_coeffs_cb[i] = (uint8_t)fh->fg_ar_coeffs_cb_plus_128[i];
			pp->film_grain.ar_coeffs_cr[i] = (uint8_t)fh->fg_ar_coeffs_cr_plus_128[i];
		}
		pp->film_grain.cb_mult = (uint8_t)fh->fg_cb_mult;
		pp->film_grain.cb_luma_mult = (uint8_t)fh->fg_cb_luma_mult;
		pp->film_grain.cr_mult = (uint8_t)fh->fg_cr_mult;
		pp->film_grain.cr_luma_mult = (uint8_t)fh->fg_cr_luma_mult;
		pp->film_grain.cb_offset = (int16_t)fh->fg_cb_offset;
		pp->film_grain.cr_offset = (int16_t)fh->fg_cr_offset;
	}

	c->status_seq++;
	if (c->status_seq == 0)
		c->status_seq = 1;
	pp->StatusReportFeedbackNumber = c->status_seq;
}

/* Commit DPB state after a decoded frame (update slot metadata and ref_frame_map). */
static inline void med_av1_commit_dpb(struct med_av1_ctx *c)
{
	struct med_av1_work *w = &c->work;
	const struct mfmt_av1_frame_header *fh = &w->fh;
	const struct mfmt_av1_seq_header *sh = &c->sh;
	struct med_av1_slot *sl;
	uint32_t i;

	if (!w->has_decode || w->cur_slot < 0)
		return;
	sl = &c->slot[w->cur_slot];
	memset(sl, 0, sizeof *sl);
	sl->valid = 1;
	sl->frame_type = (uint8_t)fh->frame_type;
	sl->order_hint = (uint8_t)fh->order_hint;
	sl->ref_frame_sign_bias = w->ref_frame_sign_bias;
	sl->disable_frame_end_update_cdf = (uint8_t)fh->disable_frame_end_update_cdf;
	sl->segmentation_enabled = (uint8_t)fh->seg_enabled;
	sl->color_range = (uint8_t)sh->cc_color_range;
	sl->color_matrix = (uint8_t)sh->cc_matrix_coefficients;
	sl->chroma_pos = (uint8_t)sh->cc_chroma_sample_position;
	sl->width = fh->frame_width;
	sl->height = fh->frame_height;
	sl->render_w = fh->render_width ? fh->render_width : fh->frame_width;
	sl->render_h = fh->render_height ? fh->render_height : fh->frame_height;
	sl->current_frame_id = fh->current_frame_id;
	for (i = 0; i < MED_AV1_REFS_PER_FRAME; i++) {
		uint8_t ridx = (uint8_t)(fh->ref_frame_idx[i] & 7u);
		uint8_t tex = c->ref_map[ridx];
		sl->saved_order_hints[i + 1u] = (!fh->frame_is_intra && tex < c->max_slots && c->slot[tex].valid)
			? c->slot[tex].order_hint : 0u;
	}
	memcpy(sl->saved_ref_deltas, w->lf_ref_deltas, 8);
	memcpy(sl->saved_mode_deltas, w->lf_mode_deltas, 2);
	memcpy(sl->saved_seg_mask, w->seg_mask, 8);
	memcpy(sl->saved_seg_data, w->seg_data, sizeof sl->saved_seg_data);
	sl->pts = c->next_pts++;

	for (i = 0; i < MED_AV1_REFS; i++) {
		if ((fh->refresh_frame_flags >> i) & 1u)
			c->ref_map[i] = (uint8_t)w->cur_slot;
	}
}

static inline int med_av1_call_fh(const struct med_av1_ctx *c, const uint8_t *pay, uint32_t ulen,
				  int64_t skip_allowed, struct mfmt_av1_frame_header *fh)
{
	struct mfmt_bits b = {pay, (uint64_t)ulen * 8u, 0, 0, 0, NULL};
	memset(fh, 0, sizeof *fh);
	return mfmt_av1_frame_header(
		&b, c->sh.reduced_still_picture_header, c->sh.decoder_model_info_present_flag,
		c->sh.frame_id_numbers_present_flag, c->sh.id_len,
		(int64_t)c->sh.delta_frame_id_length_minus_2 + 2,
		(int64_t)c->sh.frame_width_bits_minus_1 + 1,
		(int64_t)c->sh.frame_height_bits_minus_1 + 1,
		c->sh.max_frame_width, c->sh.max_frame_height, c->sh.use_128x128_superblock,
		c->sh.enable_order_hint, c->sh.order_hint_bits, c->sh.enable_superres,
		c->sh.enable_cdef, c->sh.enable_restoration, c->sh.enable_warped_motion,
		c->sh.enable_ref_frame_mvs, c->sh.seq_force_screen_content_tools,
		c->sh.seq_force_integer_mv, c->sh.cc_mono_chrome, c->sh.cc_separate_uv_delta_q,
		c->sh.cc_subsampling_x, c->sh.cc_subsampling_y, c->sh.film_grain_params_present,
		skip_allowed, fh);
}

/* Step one frame from an AV1 Temporal Unit (handles multi-frame TUs in order without dropping or merging frames).
 * Advances *cursor to the start of the next unprocessed OBU.
 * Returns:
 *   1 if a frame is ready to decode (work.has_decode == 1) or present (work.show_existing == 1)
 *   0 if end of TU was reached with only sequence/metadata OBUs
 *   MED_AV1_ERR_UNSUPPORTED (-2) for unsupported profiles/bit depths (>8-bit, mono, non-4:2:0)
 *   MED_AV1_ERR_INVALID (-1) on malformed OBU/frame syntax or invalid inter references.
 */
static inline int med_av1_parse_next_frame(struct med_av1_ctx *c, const uint8_t *buf, uint32_t len,
					   uint32_t *cursor)
{
	struct med_av1_work *w = &c->work;
	uint32_t at = cursor ? *cursor : 0u;
	uint32_t unit = 0, ulen = 0, otype = 0;
	uint32_t expected_tiles = 0;
	int have_fh = 0;

	memset(w, 0, sizeof *w);
	w->cur_slot = -1;
	w->out_slot = -1;

	while (1) {
		uint32_t obu_start = at;
		int nr = mfmt_av1_obu_next(buf, len, &at, &unit, &ulen, &otype);
		if (nr < 0)
			return MED_AV1_ERR_INVALID;
		if (nr == 0) {
			if (cursor)
				*cursor = at;
			break;
		}
		if (otype == 1u) { /* OBU_SEQUENCE_HEADER */
			struct mfmt_bits b = {buf + unit, (uint64_t)ulen * 8u, 0, 0, 0, NULL};
			struct mfmt_av1_seq_header sh;
			if (have_fh) {
				if (cursor)
					*cursor = obu_start;
				break;
			}
			memset(&sh, 0, sizeof sh);
			if (mfmt_av1_seq_header(&b, &sh) < 0)
				return MED_AV1_ERR_INVALID;
			/* Neon Guard #2: HW NV12 path supports 8-bit 4:2:0 Profile 0 only; others -> UNBUILT */
			if (sh.seq_profile != 0u || sh.cc_bit_depth != 8u || sh.cc_mono_chrome != 0u ||
			    sh.cc_subsampling_x != 1u || sh.cc_subsampling_y != 1u)
				return MED_AV1_ERR_UNSUPPORTED;
			c->sh = sh;
			c->has_seq = 1;
			c->seq_dirty = 1;
			if (cursor)
				*cursor = at;
		} else if (otype == 3u || otype == 6u) { /* OBU_FRAME_HEADER or OBU_FRAME */
			struct mfmt_av1_frame_header fh;
			uint8_t skip_frame[2] = {0, 0};
			int skip_allowed = 0;
			uint32_t i, j;

			if (have_fh) {
				/* Multi-frame TU: stop before the next frame so caller decodes & commits this one first. */
				if (cursor)
					*cursor = obu_start;
				break;
			}
			if (!c->has_seq)
				return MED_AV1_ERR_INVALID;
			if (med_av1_call_fh(c, buf + unit, ulen, 0, &fh) < 0)
				return MED_AV1_ERR_INVALID;

			if (fh.show_existing_frame) {
				uint8_t idx = (uint8_t)(fh.frame_to_show_map_idx & 7u);
				uint8_t tex = c->ref_map[idx];
				if (tex >= c->max_slots || !c->slot[tex].valid)
					return MED_AV1_ERR_INVALID;
				w->fh = fh;
				w->show_existing = 1;
				w->has_decode = 0;
				w->out_slot = (int)tex;
				if (c->slot[tex].frame_type == 0u) {
					for (i = 0; i < MED_AV1_REFS; i++)
						c->ref_map[i] = tex;
				}
				if (cursor)
					*cursor = at;
				return 1;
			}

			/* [AV1] 7.8 set_frame_refs() for frame_refs_short_signaling == 1 */
			if (!fh.frame_is_intra && fh.frame_refs_short_signaling) {
				if (med_av1_set_frame_refs(c, &fh) < 0)
					return MED_AV1_ERR_INVALID;
			}
			/* [AV1] 5.9.22 skip_mode_params(): re-parse frame header if skip_mode_allowed == 1 */
			skip_allowed = med_av1_compute_skip_mode(c, &fh, skip_frame);
			if (skip_allowed && fh.reference_select) {
				if (med_av1_call_fh(c, buf + unit, ulen, 1, &fh) < 0)
					return MED_AV1_ERR_INVALID;
				if (!fh.frame_is_intra && fh.frame_refs_short_signaling) {
					if (med_av1_set_frame_refs(c, &fh) < 0)
						return MED_AV1_ERR_INVALID;
				}
			}

			/* Reject inter frames referencing uninitialized (0xFF) or invalid DPB slots. */
			if (!fh.frame_is_intra) {
				for (i = 0; i < MED_AV1_REFS_PER_FRAME; i++) {
					uint8_t ridx = (uint8_t)(fh.ref_frame_idx[i] & 7u);
					uint8_t tex = c->ref_map[ridx];
					if (tex >= c->max_slots || !c->slot[tex].valid)
						return MED_AV1_ERR_INVALID;
				}
			}

			w->fh = fh;
			w->skip_mode_frame[0] = fh.skip_mode_present ? skip_frame[0] : 0u;
			w->skip_mode_frame[1] = fh.skip_mode_present ? skip_frame[1] : 0u;
			have_fh = 1;

			w->cur_slot = med_av1_alloc_slot(c);
			if (w->cur_slot < 0)
				return MED_AV1_ERR_INVALID;
			w->coded_w = c->sh.max_frame_width ? c->sh.max_frame_width : fh.frame_width;
			w->coded_h = c->sh.max_frame_height ? c->sh.max_frame_height : fh.frame_height;
			w->frame_hdr_off = unit;
			w->frame_hdr_len = (uint32_t)((fh.header_bits + 7) >> 3);
			expected_tiles = (fh.ti_tile_cols ? fh.ti_tile_cols : 1u) *
					 (fh.ti_tile_rows ? fh.ti_tile_rows : 1u);

			/* Load loop filter & segmentation defaults or primary_ref_frame inheritance */
			med_av1_default_lf_deltas(w->lf_ref_deltas, w->lf_mode_deltas);
			memset(w->seg_mask, 0, sizeof w->seg_mask);
			memset(w->seg_data, 0, sizeof w->seg_data);
			if (!fh.frame_is_intra && fh.primary_ref_frame < 7u) {
				uint8_t pr_idx = (uint8_t)(fh.ref_frame_idx[fh.primary_ref_frame] & 7u);
				uint8_t pr_tex = c->ref_map[pr_idx];
				if (pr_tex < c->max_slots && c->slot[pr_tex].valid) {
					memcpy(w->lf_ref_deltas, c->slot[pr_tex].saved_ref_deltas, 8);
					memcpy(w->lf_mode_deltas, c->slot[pr_tex].saved_mode_deltas, 2);
					if (fh.seg_enabled && !fh.seg_update_data) {
						memcpy(w->seg_mask, c->slot[pr_tex].saved_seg_mask, 8);
						memcpy(w->seg_data, c->slot[pr_tex].saved_seg_data, sizeof w->seg_data);
					}
				}
			}
			if (fh.lf_delta_enabled && fh.lf_delta_update) {
				for (i = 0; i < 8u; i++) {
					if (fh.lf_update_ref_delta[i])
						w->lf_ref_deltas[i] = (int8_t)fh.lf_ref_deltas[i];
				}
				for (i = 0; i < 2u; i++) {
					if (fh.lf_update_mode_delta[i])
						w->lf_mode_deltas[i] = (int8_t)fh.lf_mode_deltas[i];
				}
			}
			if (fh.seg_enabled && fh.seg_update_data) {
				for (i = 0; i < 8u; i++) {
					uint8_t mask = 0;
					for (j = 0; j < 8u; j++) {
						if (fh.seg_feature_enabled[i][j]) {
							mask |= (uint8_t)(1u << j);
							w->seg_data[i][j] = (int16_t)fh.seg_feature_value[i][j];
						}
					}
					w->seg_mask[i] = mask;
				}
			}

			/* RefFrameSignBias */
			w->ref_frame_sign_bias = 0;
			if (!fh.frame_is_intra && c->sh.enable_order_hint) {
				for (i = 0; i < MED_AV1_REFS_PER_FRAME; i++) {
					uint8_t ridx = (uint8_t)(fh.ref_frame_idx[i] & 7u);
					uint8_t tex = c->ref_map[ridx];
					if (tex < c->max_slots && c->slot[tex].valid &&
					    med_av1_rel_dist(&c->sh, c->slot[tex].order_hint, fh.order_hint) > 0)
						w->ref_frame_sign_bias |= (uint8_t)(1u << (i + 1u));
				}
			}

			if (cursor)
				*cursor = at;
			if (otype == 6u) { /* OBU_FRAME has embedded tile_group after byte-aligned header_bits */
				if (w->frame_hdr_len >= ulen)
					return MED_AV1_ERR_INVALID;
				if (med_av1_parse_tile_group(c, buf, unit + w->frame_hdr_len,
							     ulen - w->frame_hdr_len) < 0)
					return MED_AV1_ERR_INVALID;
				break;
			}
		} else if (otype == 4u) { /* OBU_TILE_GROUP */
			if (!have_fh)
				return MED_AV1_ERR_INVALID;
			if (med_av1_parse_tile_group(c, buf, unit, ulen) < 0)
				return MED_AV1_ERR_INVALID;
			if (cursor)
				*cursor = at;
			if (expected_tiles > 0u && w->ntiles >= expected_tiles)
				break;
		} else {
			if (have_fh && otype == 2u) { /* OBU_TEMPORAL_DELIMITER starts next TU */
				if (cursor)
					*cursor = obu_start;
				break;
			}
			if (cursor)
				*cursor = at;
		}
	}

	if (!have_fh || w->ntiles == 0)
		return 0;

	w->has_decode = 1;
	w->out_slot = w->fh.show_frame ? w->cur_slot : -1;
	med_av1_pack_dxva(c);
	return 1;
}

static inline int med_av1_parse_tu(struct med_av1_ctx *c, const uint8_t *buf, uint32_t len)
{
	uint32_t cursor = 0;
	return med_av1_parse_next_frame(c, buf, len, &cursor);
}

#endif /* CTIL_MED_AV1_H */
