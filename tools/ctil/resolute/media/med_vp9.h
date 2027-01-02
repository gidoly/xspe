/* med_vp9.h - shared VP9 8-slot DPB, SNXV prefix stripping, superframe splitter, and DXVA2/D3D12Video
 * parameter packing over derived mfmt.h (src/lib/mediafmt/vp9.lisp).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Pure C99 header with zero GPU/SDK/FFmpeg dependencies: shared by meddx12.c, medvk.c, and
 * headless unit test tests/media/dx12_vp9_pack.c.
 */
#ifndef CTIL_MED_VP9_H
#define CTIL_MED_VP9_H

#include <stdint.h>
#include <string.h>

#include "mfmt.h"

enum {
	MED_VP9_NUM_REF   = 8,   /* VP9 spec 8 reference frame slots */
	MED_VP9_MAX_SLOTS = 10,  /* up to 8 refs + 1 current + 1 pinned display slot */
	MED_VP9_SNXV_HDR  = 0xEA8u,
	MED_VP9_OK            = 0,
	MED_VP9_SHOW_EXISTING = 1,
	MED_VP9_UNSUPPORTED   = -1, /* maps to CTIL_MEDIA_UNBUILT (Neon Guard #2) */
	MED_VP9_INVALID       = -2  /* maps to CTIL_MEDIA_INVALID */
};

/* Binary-exact DXVA_PicParams_VP9 & DXVA_Slice_VPx_Short (verified against <dxva.h> at compile time). */
#pragma pack(push, 1)

struct med_vp9_pic_entry {
	uint8_t bPicEntry; /* bits 0..6: Index7Bits, bit 7: AssociatedFlag (0xFF = invalid) */
};

struct med_vp9_seg {
	uint8_t wSegmentInfoFlags; /* bit0:enabled, 1:update_map, 2:temporal_update, 3:abs_delta */
	uint8_t tree_probs[7];
	uint8_t pred_probs[3];
	int16_t feature_data[8][4];
	uint8_t feature_mask[8];
};

struct med_vp9_dxva_pic_params {
	struct med_vp9_pic_entry CurrPic;
	uint8_t  profile;
	uint16_t wFormatAndPictureInfoFlags;
	uint32_t width;
	uint32_t height;
	uint8_t  BitDepthMinus8Luma;
	uint8_t  BitDepthMinus8Chroma;
	uint8_t  interp_filter;
	uint8_t  Reserved8Bits;
	struct med_vp9_pic_entry ref_frame_map[8];
	uint32_t ref_frame_coded_width[8];
	uint32_t ref_frame_coded_height[8];
	struct med_vp9_pic_entry frame_refs[3];
	int8_t   ref_frame_sign_bias[4];
	int8_t   filter_level;
	int8_t   sharpness_level;
	uint8_t  wControlInfoFlags; /* bit0:mode_ref_delta_en, 1:mode_ref_delta_upd, 2:use_prev_in_find_mv_refs */
	int8_t   ref_deltas[4];
	int8_t   mode_deltas[2];
	int16_t  base_qindex;
	int8_t   y_dc_delta_q;
	int8_t   uv_dc_delta_q;
	int8_t   uv_ac_delta_q;
	struct med_vp9_seg stVP9Segments;
	uint8_t  log2_tile_cols;
	uint8_t  log2_tile_rows;
	uint16_t uncompressed_header_size_byte_aligned;
	uint16_t first_partition_size;
	uint16_t Reserved16Bits;
	uint32_t Reserved32Bits;
	uint32_t StatusReportFeedbackNumber;
};

struct med_vp9_dxva_slice_short {
	uint32_t BSNALunitDataLocation;
	uint32_t SliceBytesInBuffer;
	uint16_t wBadSliceChopping;
};

#pragma pack(pop)

struct med_vp9_slot {
	uint32_t width, height;
	uint32_t render_width, render_height;
	uint8_t  color_space;
	uint8_t  color_range;
	int64_t  pts;
	int      valid;
};

struct med_vp9_work {
	struct mfmt_vp9_frame_header hdr;
	struct med_vp9_dxva_pic_params pp;
	struct med_vp9_dxva_slice_short sl;
	const uint8_t *bs_data;
	uint32_t bs_len;
	int cur_slot;
	int out_slot;               /* slot to present if show_frame || show_existing, else -1 */
	int needs_submit;           /* 1 for normal decode, 0 for show_existing_frame */
	int show_existing;
	int show_frame;
	int snxv_active;
	int use_prev_frame_mvs;
	uint8_t reset_frame_context;
	int8_t ref_map_snapshot[MED_VP9_NUM_REF];
	int8_t active_ref_slots[3]; /* DPB surface indices for LAST, GOLDEN, ALTREF (-1 if unused) */
	int8_t lf_ref_deltas[4];
	int8_t lf_mode_deltas[2];
	uint8_t seg_tree_probs[7];
	uint8_t seg_pred_probs[3];
	int16_t seg_feature_data[8][4];
	uint8_t seg_feature_mask[8];
	uint8_t seg_abs_delta;
};

struct med_vp9_ctx {
	struct med_vp9_slot slot[MED_VP9_MAX_SLOTS];
	int8_t   ref_map[MED_VP9_NUM_REF];
	int      max_slots;
	int      pinned_slot;
	int8_t   lf_ref_deltas[4];
	int8_t   lf_mode_deltas[2];
	uint8_t  seg_tree_probs[7];
	uint8_t  seg_pred_probs[3];
	int16_t  seg_feature_data[8][4];
	uint8_t  seg_feature_mask[8];
	uint8_t  seg_abs_delta;
	uint32_t prev_w, prev_h;
	int      prev_show_frame;
	int      prev_is_key_or_intra;
	uint32_t status_report_num;
	int64_t  next_pts;
};

static inline void med_vp9_reset_lf_seg(struct med_vp9_ctx *ctx)
{
	ctx->lf_ref_deltas[0] = 1;
	ctx->lf_ref_deltas[1] = 0;
	ctx->lf_ref_deltas[2] = -1;
	ctx->lf_ref_deltas[3] = -1;
	ctx->lf_mode_deltas[0] = 0;
	ctx->lf_mode_deltas[1] = 0;
	memset(ctx->seg_tree_probs, 255, sizeof ctx->seg_tree_probs);
	memset(ctx->seg_pred_probs, 255, sizeof ctx->seg_pred_probs);
	memset(ctx->seg_feature_data, 0, sizeof ctx->seg_feature_data);
	memset(ctx->seg_feature_mask, 0, sizeof ctx->seg_feature_mask);
	ctx->seg_abs_delta = 0;
}

static inline void med_vp9_init(struct med_vp9_ctx *ctx, int max_slots)
{
	int i;
	memset(ctx, 0, sizeof *ctx);
	if (max_slots < 9)
		max_slots = 9;
	if (max_slots > MED_VP9_MAX_SLOTS)
		max_slots = MED_VP9_MAX_SLOTS;
	ctx->max_slots = max_slots;
	ctx->pinned_slot = -1;
	for (i = 0; i < MED_VP9_NUM_REF; i++)
		ctx->ref_map[i] = -1;
	med_vp9_reset_lf_seg(ctx);
	ctx->status_report_num = 1;
}

/* Strip optional 0xEA8-byte Switch NVDEC "SNXV" (0x534E5856 LE) prefix. */
static inline void med_vp9_strip_snxv(const uint8_t *data, uint32_t n,
				      const uint8_t **out_data, uint32_t *out_n,
				      int *out_snxv, uint32_t *out_last_inv)
{
	if (n > MED_VP9_SNXV_HDR &&
	    data[0] == 0x56u && data[1] == 0x58u && data[2] == 0x4Eu && data[3] == 0x53u) {
		uint32_t linv = (uint32_t)data[4] | ((uint32_t)data[5] << 8) |
				((uint32_t)data[6] << 16) | ((uint32_t)data[7] << 24);
		*out_data = data + MED_VP9_SNXV_HDR;
		*out_n = n - MED_VP9_SNXV_HDR;
		*out_snxv = 1;
		*out_last_inv = linv != 0u ? 1u : 0u;
	} else {
		*out_data = data;
		*out_n = n;
		*out_snxv = 0;
		*out_last_inv = 0;
	}
}

/* Split VP9 Annex B superframe into 1..8 sub-frames (returns sub-frame count). */
static inline int med_vp9_split_superframe(const uint8_t *data, uint32_t n,
					   uint32_t off[8], uint32_t len[8])
{
	uint8_t marker;
	if (!data || n == 0)
		return 0;
	marker = data[n - 1u];
	if ((marker & 0xE0u) == 0xC0u) {
		uint32_t nframes = (uint32_t)(marker & 7u) + 1u;
		uint32_t mag = (uint32_t)((marker >> 3) & 3u) + 1u;
		uint32_t idx_sz = 2u + nframes * mag;
		if (n >= idx_sz && data[n - idx_sz] == marker) {
			uint32_t p = n - idx_sz + 1u;
			uint64_t fpos = 0, total = 0;
			uint32_t i, b;
			int ok = 1;
			for (i = 0; i < nframes; i++) {
				uint32_t sz = 0;
				for (b = 0; b < mag; b++)
					sz |= (uint32_t)data[p + b] << (b * 8u);
				p += mag;
				if (sz == 0 || sz > n || fpos > (uint64_t)n) {
					ok = 0;
					break;
				}
				off[i] = (uint32_t)fpos;
				len[i] = sz;
				fpos += (uint64_t)sz;
				total += (uint64_t)sz;
			}
			if (ok && total + (uint64_t)idx_sz <= (uint64_t)n)
				return (int)nframes;
			return -1;
		}
	}
	off[0] = 0;
	len[0] = n;
	return 1;
}

static inline int med_vp9_alloc_slot(const struct med_vp9_ctx *ctx)
{
	uint8_t in_use[MED_VP9_MAX_SLOTS];
	int i;
	memset(in_use, 0, sizeof in_use);
	for (i = 0; i < MED_VP9_NUM_REF; i++) {
		int r = ctx->ref_map[i];
		if (r >= 0 && r < ctx->max_slots)
			in_use[r] = 1;
	}
	if (ctx->pinned_slot >= 0 && ctx->pinned_slot < ctx->max_slots)
		in_use[ctx->pinned_slot] = 1;
	for (i = 0; i < ctx->max_slots; i++)
		if (!in_use[i])
			return i;
	/* Fallback if pinned_slot was the only non-ref slot in a 9-slot pool. */
	if (ctx->pinned_slot >= 0 && ctx->pinned_slot < ctx->max_slots) {
		int ref_uses_pinned = 0;
		for (i = 0; i < MED_VP9_NUM_REF; i++)
			if (ctx->ref_map[i] == ctx->pinned_slot)
				ref_uses_pinned = 1;
		if (!ref_uses_pinned)
			return ctx->pinned_slot;
	}
	return -1;
}

static inline int med_vp9_parse_and_pack(struct med_vp9_ctx *ctx, const uint8_t *pkt, uint32_t pkt_len,
					 int snxv, uint32_t last_inv, int nvdec_order, struct med_vp9_work *w)
{
	struct mfmt_bits b;
	struct mfmt_vp9_frame_header *h = &w->hdr;
	struct med_vp9_dxva_pic_params *pp = &w->pp;
	int i, cur, is_key, is_intra;
	uint8_t rfc;

	if (!pkt || pkt_len == 0)
		return MED_VP9_INVALID;
	memset(w, 0, sizeof *w);
	w->cur_slot = -1;
	w->out_slot = -1;
	w->snxv_active = snxv;
	for (i = 0; i < 3; i++)
		w->active_ref_slots[i] = -1;

	memset(&b, 0, sizeof b);
	b.p = pkt;
	b.bits = (size_t)pkt_len * 8u;
	if (mfmt_vp9_frame_header(&b, (int64_t)ctx->prev_w, (int64_t)ctx->prev_h, h) < 0)
		return MED_VP9_INVALID;

	/* Re-parse with exact referenced dimensions if found_ref inherited from a differently sized ref. */
	if (!h->show_existing_frame && h->found_ref) {
		uint32_t ridx = (uint32_t)h->ref_frame_idx[h->found_ref_idx];
		int rslot = ridx < MED_VP9_NUM_REF ? ctx->ref_map[ridx] : -1;
		if (rslot < 0 || !ctx->slot[rslot].valid)
			return MED_VP9_INVALID;
		if (ctx->slot[rslot].width != ctx->prev_w || ctx->slot[rslot].height != ctx->prev_h) {
			memset(&b, 0, sizeof b);
			b.p = pkt;
			b.bits = (size_t)pkt_len * 8u;
			memset(h, 0, sizeof *h);
			if (mfmt_vp9_frame_header(&b, (int64_t)ctx->slot[rslot].width,
						  (int64_t)ctx->slot[rslot].height, h) < 0)
				return MED_VP9_INVALID;
		}
	}

	/* Neon Guard #2 (early profile check before show_existing_frame): reject Profile 1/2/3. */
	if (h->profile != 0)
		return MED_VP9_UNSUPPORTED;

	/* show_existing_frame: re-emit mapped DPB surface with zero GPU decode submit. */
	if (h->show_existing_frame) {
		int rslot = ctx->ref_map[h->frame_to_show_map_idx & 7];
		if (rslot < 0 || !ctx->slot[rslot].valid)
			return MED_VP9_INVALID;
		w->show_existing = 1;
		w->show_frame = 1;
		w->needs_submit = 0;
		w->out_slot = rslot;
		return MED_VP9_SHOW_EXISTING;
	}

	/* Neon Guard #2: reject 10/12-bit or non-4:2:0 so :media-hw falls back cleanly. */
	if (h->bit_depth != 8 || h->subsampling_x != 1 || h->subsampling_y != 1)
		return MED_VP9_UNSUPPORTED;

	if (h->frame_width <= 0 || h->frame_height <= 0 ||
	    (uint64_t)h->uncompressed_header_size + (uint64_t)h->header_size_in_bytes > (uint64_t)pkt_len)
		return MED_VP9_INVALID;

	is_key = (h->frame_type == 0);
	is_intra = is_key || (h->intra_only != 0);

	/* Compute next loop-filter and segmentation state into work struct (ctx mutated only on commit). */
	if (is_intra || h->error_resilient_mode) {
		w->lf_ref_deltas[0] = 1;
		w->lf_ref_deltas[1] = 0;
		w->lf_ref_deltas[2] = -1;
		w->lf_ref_deltas[3] = -1;
		w->lf_mode_deltas[0] = 0;
		w->lf_mode_deltas[1] = 0;
		memset(w->seg_tree_probs, 255, sizeof w->seg_tree_probs);
		memset(w->seg_pred_probs, 255, sizeof w->seg_pred_probs);
		memset(w->seg_feature_data, 0, sizeof w->seg_feature_data);
		memset(w->seg_feature_mask, 0, sizeof w->seg_feature_mask);
		w->seg_abs_delta = 0;
	} else {
		memcpy(w->lf_ref_deltas, ctx->lf_ref_deltas, sizeof w->lf_ref_deltas);
		memcpy(w->lf_mode_deltas, ctx->lf_mode_deltas, sizeof w->lf_mode_deltas);
		memcpy(w->seg_tree_probs, ctx->seg_tree_probs, sizeof w->seg_tree_probs);
		memcpy(w->seg_pred_probs, ctx->seg_pred_probs, sizeof w->seg_pred_probs);
		memcpy(w->seg_feature_data, ctx->seg_feature_data, sizeof w->seg_feature_data);
		memcpy(w->seg_feature_mask, ctx->seg_feature_mask, sizeof w->seg_feature_mask);
		w->seg_abs_delta = ctx->seg_abs_delta;
	}
	if (h->loop_filter_delta_enabled && h->loop_filter_delta_update) {
		for (i = 0; i < 4; i++)
			if (h->update_ref_delta & (1 << i))
				w->lf_ref_deltas[i] = (int8_t)h->loop_filter_ref_deltas[i];
		for (i = 0; i < 2; i++)
			if (h->update_mode_delta & (1 << i))
				w->lf_mode_deltas[i] = (int8_t)h->loop_filter_mode_deltas[i];
	}
	if (h->segmentation_enabled) {
		if (h->segmentation_update_map) {
			for (i = 0; i < 7; i++)
				w->seg_tree_probs[i] = (uint8_t)h->segmentation_tree_probs[i];
			for (i = 0; i < 3; i++)
				w->seg_pred_probs[i] = (uint8_t)h->segmentation_pred_prob[i];
		}
		if (h->segmentation_update_data) {
			w->seg_abs_delta = (uint8_t)h->segmentation_abs_or_delta_update;
			for (i = 0; i < 8; i++) {
				w->seg_feature_mask[i] = (uint8_t)h->seg_feature_mask[i];
				w->seg_feature_data[i][0] = (int16_t)h->seg_alt_q[i];
				w->seg_feature_data[i][1] = (int16_t)h->seg_alt_lf[i];
				w->seg_feature_data[i][2] = (int16_t)h->seg_ref_frame[i];
				w->seg_feature_data[i][3] = 0;
			}
		}
	}

	cur = med_vp9_alloc_slot(ctx);
	if (cur < 0)
		return MED_VP9_INVALID;

	/* UsePrevFrameMvs & reset_frame_context (with SNXV override). */
	if (snxv) {
		w->use_prev_frame_mvs = (!is_intra && !h->error_resilient_mode && !last_inv) ? 1 : 0;
		rfc = 3u;
	} else {
		w->use_prev_frame_mvs = (!is_intra && !h->error_resilient_mode &&
					 ctx->prev_show_frame && !ctx->prev_is_key_or_intra &&
					 (uint32_t)h->frame_width == ctx->prev_w &&
					 (uint32_t)h->frame_height == ctx->prev_h) ? 1 : 0;
		rfc = (uint8_t)(h->reset_frame_context & 3);
	}
	w->reset_frame_context = rfc;
	w->cur_slot = cur;
	w->needs_submit = 1;
	w->show_frame = h->show_frame ? 1 : 0;
	w->out_slot = (h->show_frame || nvdec_order) ? cur : -1;
	w->bs_data = pkt;
	w->bs_len = pkt_len;

	memcpy(w->ref_map_snapshot, ctx->ref_map, sizeof w->ref_map_snapshot);

	/* Populate binary-exact DXVA_PicParams_VP9. */
	pp->CurrPic.bPicEntry = (uint8_t)(cur & 0x7F);
	pp->profile = (uint8_t)h->profile;
	pp->wFormatAndPictureInfoFlags =
		(uint16_t)(((uint16_t)(h->frame_type & 1) << 0) |
			   ((uint16_t)(h->show_frame & 1) << 1) |
			   ((uint16_t)(h->error_resilient_mode & 1) << 2) |
			   ((uint16_t)(h->subsampling_x & 1) << 3) |
			   ((uint16_t)(h->subsampling_y & 1) << 4) |
			   ((uint16_t)(h->refresh_frame_context & 1) << 6) |
			   ((uint16_t)(h->frame_parallel_decoding_mode & 1) << 7) |
			   ((uint16_t)(h->intra_only & 1) << 8) |
			   ((uint16_t)(h->frame_context_idx & 3) << 9) |
			   ((uint16_t)(rfc & 3) << 11) |
			   ((uint16_t)(h->allow_high_precision_mv & 1) << 13));
	pp->width = (uint32_t)h->frame_width;
	pp->height = (uint32_t)h->frame_height;
	pp->BitDepthMinus8Luma = (uint8_t)(h->bit_depth - 8);
	pp->BitDepthMinus8Chroma = (uint8_t)(h->bit_depth - 8);
	pp->interp_filter = (uint8_t)h->interpolation_filter;
	pp->Reserved8Bits = 0;

	for (i = 0; i < MED_VP9_NUM_REF; i++) {
		int rslot = ctx->ref_map[i];
		if (!is_key && rslot >= 0 && ctx->slot[rslot].valid) {
			pp->ref_frame_map[i].bPicEntry = (uint8_t)(rslot & 0x7F);
			pp->ref_frame_coded_width[i] = ctx->slot[rslot].width;
			pp->ref_frame_coded_height[i] = ctx->slot[rslot].height;
		} else {
			pp->ref_frame_map[i].bPicEntry = 0xFFu;
			pp->ref_frame_coded_width[i] = 0;
			pp->ref_frame_coded_height[i] = 0;
		}
	}

	pp->ref_frame_sign_bias[0] = 0;
	for (i = 0; i < 3; i++) {
		if (!is_intra) {
			uint32_t ridx = (uint32_t)h->ref_frame_idx[i] & 7u;
			int rslot = ctx->ref_map[ridx];
			if (rslot < 0 || !ctx->slot[rslot].valid)
				return MED_VP9_INVALID;
			w->active_ref_slots[i] = (int8_t)rslot;
			pp->frame_refs[i].bPicEntry = (uint8_t)(rslot & 0x7F);
			pp->ref_frame_sign_bias[i + 1] = (int8_t)(h->ref_frame_sign_bias[i] & 1);
		} else {
			w->active_ref_slots[i] = -1;
			pp->frame_refs[i].bPicEntry = 0xFFu;
			pp->ref_frame_sign_bias[i + 1] = 0;
		}
	}

	pp->filter_level = (int8_t)h->loop_filter_level;
	pp->sharpness_level = (int8_t)h->loop_filter_sharpness;
	pp->wControlInfoFlags =
		(uint8_t)(((h->loop_filter_delta_enabled & 1) << 0) |
			  ((h->loop_filter_delta_update & 1) << 1) |
			  ((w->use_prev_frame_mvs & 1) << 2));
	memcpy(pp->ref_deltas, w->lf_ref_deltas, 4);
	memcpy(pp->mode_deltas, w->lf_mode_deltas, 2);
	pp->base_qindex = (int16_t)h->base_q_idx;
	pp->y_dc_delta_q = (int8_t)h->delta_q_y_dc;
	pp->uv_dc_delta_q = (int8_t)h->delta_q_uv_dc;
	pp->uv_ac_delta_q = (int8_t)h->delta_q_uv_ac;

	pp->stVP9Segments.wSegmentInfoFlags =
		(uint8_t)(((h->segmentation_enabled & 1) << 0) |
			  ((h->segmentation_update_map & 1) << 1) |
			  ((h->segmentation_temporal_update & 1) << 2) |
			  ((w->seg_abs_delta & 1) << 3));
	memcpy(pp->stVP9Segments.tree_probs, w->seg_tree_probs, 7);
	memcpy(pp->stVP9Segments.pred_probs, w->seg_pred_probs, 3);
	memcpy(pp->stVP9Segments.feature_data, w->seg_feature_data, sizeof pp->stVP9Segments.feature_data);
	memcpy(pp->stVP9Segments.feature_mask, w->seg_feature_mask, 8);

	pp->log2_tile_cols = (uint8_t)h->tile_cols_log2;
	pp->log2_tile_rows = (uint8_t)h->tile_rows_log2;
	pp->uncompressed_header_size_byte_aligned = (uint16_t)h->uncompressed_header_size;
	pp->first_partition_size = (uint16_t)h->header_size_in_bytes;
	pp->Reserved16Bits = 0;
	pp->Reserved32Bits = 0;
	pp->StatusReportFeedbackNumber = ctx->status_report_num;

	/* DXVA_Slice_VPx_Short: entire VP9 frame in bitstream buffer. */
	w->sl.BSNALunitDataLocation = 0;
	w->sl.SliceBytesInBuffer = pkt_len;
	w->sl.wBadSliceChopping = 0;

	return MED_VP9_OK;
}

static inline void med_vp9_commit(struct med_vp9_ctx *ctx, const struct med_vp9_work *w)
{
	int i;
	if (w->show_existing) {
		if (w->out_slot >= 0 && w->out_slot < ctx->max_slots)
			ctx->slot[w->out_slot].pts = ctx->next_pts++;
		return;
	}
	if (!w->needs_submit)
		return;
	memcpy(ctx->lf_ref_deltas, w->lf_ref_deltas, sizeof ctx->lf_ref_deltas);
	memcpy(ctx->lf_mode_deltas, w->lf_mode_deltas, sizeof ctx->lf_mode_deltas);
	memcpy(ctx->seg_tree_probs, w->seg_tree_probs, sizeof ctx->seg_tree_probs);
	memcpy(ctx->seg_pred_probs, w->seg_pred_probs, sizeof ctx->seg_pred_probs);
	memcpy(ctx->seg_feature_data, w->seg_feature_data, sizeof ctx->seg_feature_data);
	memcpy(ctx->seg_feature_mask, w->seg_feature_mask, sizeof ctx->seg_feature_mask);
	ctx->seg_abs_delta = w->seg_abs_delta;

	ctx->slot[w->cur_slot].width = (uint32_t)w->hdr.frame_width;
	ctx->slot[w->cur_slot].height = (uint32_t)w->hdr.frame_height;
	ctx->slot[w->cur_slot].render_width = (uint32_t)w->hdr.render_width;
	ctx->slot[w->cur_slot].render_height = (uint32_t)w->hdr.render_height;
	ctx->slot[w->cur_slot].color_space = (uint8_t)w->hdr.color_space;
	ctx->slot[w->cur_slot].color_range = (uint8_t)w->hdr.color_range;
	ctx->slot[w->cur_slot].pts = ctx->next_pts++;
	ctx->slot[w->cur_slot].valid = 1;

	ctx->status_report_num++;
	if (ctx->status_report_num == 0)
		ctx->status_report_num = 1;

	for (i = 0; i < MED_VP9_NUM_REF; i++) {
		if (w->hdr.refresh_frame_flags & (1 << i))
			ctx->ref_map[i] = (int8_t)w->cur_slot;
	}
	ctx->prev_w = (uint32_t)w->hdr.frame_width;
	ctx->prev_h = (uint32_t)w->hdr.frame_height;
	ctx->prev_show_frame = w->show_frame;
	ctx->prev_is_key_or_intra = (w->hdr.frame_type == 0 || w->hdr.intra_only != 0) ? 1 : 0;
}

#endif
