/* meddx12_h264.h - pure C99 H.264 decoding process & DXVA/D3D12Video parameter packing over mfmt.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Platform-neutral (zero Win32/D3D12 headers required) so headless unit tests can verify exact DXVA2/D3D12Video
 * H.264 struct ABI sizes, POC/DPB/MMCO state transitions, scaling-list fallback, and short-slice packing on
 * any host without GPU hardware.
 */
#ifndef CTIL_MEDDX12_H264_H
#define CTIL_MEDDX12_H264_H

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "mfmt.h"

enum {
	MEDDX12_H264_SLOTS = 24,      /* DPB picture slots (<= CTIL_MEDIA_SLOTS) */
	MEDDX12_H264_MAX_SLICES = 256,
	MEDDX12_H264_RBSP = 4096
};

/* Binary-exact DXVA2 / D3D12Video H.264 descriptor structs (#pragma pack(1), verified against <dxva.h>). */
#pragma pack(push, 1)

struct meddx12_h264_pic_params {
	uint16_t wFrameWidthInMbsMinus1;
	uint16_t wFrameHeightInMbsMinus1;
	uint8_t CurrPic;
	uint8_t num_ref_frames;
	uint16_t wBitFields;
	uint8_t bit_depth_luma_minus8;
	uint8_t bit_depth_chroma_minus8;
	uint16_t Reserved16Bits;
	uint32_t StatusReportFeedbackNumber;
	uint8_t RefFrameList[16];
	int32_t CurrFieldOrderCnt[2];
	int32_t FieldOrderCntList[16][2];
	int8_t pic_init_qs_minus26;
	int8_t chroma_qp_index_offset;
	int8_t second_chroma_qp_index_offset;
	uint8_t ContinuationFlag;
	int8_t pic_init_qp_minus26;
	uint8_t num_ref_idx_l0_active_minus1;
	uint8_t num_ref_idx_l1_active_minus1;
	uint8_t Reserved8BitsA;
	uint16_t FrameNumList[16];
	uint32_t UsedForReferenceFlags;
	uint16_t NonExistingFrameFlags;
	uint16_t frame_num;
	uint8_t log2_max_frame_num_minus4;
	uint8_t pic_order_cnt_type;
	uint8_t log2_max_pic_order_cnt_lsb_minus4;
	uint8_t delta_pic_order_always_zero_flag;
	uint8_t direct_8x8_inference_flag;
	uint8_t entropy_coding_mode_flag;
	uint8_t pic_order_present_flag;
	uint8_t num_slice_groups_minus1;
	uint8_t slice_group_map_type;
	uint8_t deblocking_filter_control_present_flag;
	uint8_t redundant_pic_cnt_present_flag;
	uint8_t Reserved8BitsB;
	uint16_t slice_group_change_rate_minus1;
	uint8_t SliceGroupMap[810];
};

struct meddx12_h264_qmatrix {
	uint8_t bScalingLists4x4[6][16];
	uint8_t bScalingLists8x8[2][64];
};

struct meddx12_h264_slice_short {
	uint32_t BSNALunitDataLocation;
	uint32_t SliceBytesInBuffer;
	uint16_t wBadSliceChopping;
};

#pragma pack(pop)

/* Compile-time ABI checks (C99-safe typedef array assertions). */
typedef char meddx12_chk_pic_params[sizeof(struct meddx12_h264_pic_params) == 1040 ? 1 : -1];
typedef char meddx12_chk_qmatrix[sizeof(struct meddx12_h264_qmatrix) == 224 ? 1 : -1];
typedef char meddx12_chk_slice_short[sizeof(struct meddx12_h264_slice_short) == 10 ? 1 : -1];

struct meddx12_h264_slot {
	uint8_t ref;               /* 0 unused, 1 short-term, 2 long-term */
	uint8_t out;               /* 1 waiting to be emitted in output order */
	uint32_t epoch;            /* IDR / MMCO-5 GOP epoch for output ordering */
	uint32_t frame_num;
	int32_t frame_num_wrap;
	uint32_t lt_idx;
	int32_t top, bottom, poc;
	int64_t pts;
	uint32_t width, height;    /* cropped dimensions */
	uint32_t crop_x, crop_y;   /* top-left crop offset in pixels */
	uint8_t color_range;       /* 0 unknown, 1 limited, 2 full */
	uint8_t color_matrix;      /* VUI matrix_coefficients */
	uint8_t chroma_loc_present;
	uint8_t chroma_loc_top;
};

struct meddx12_h264_pic_work {
	int cur_slot;
	int ref_slots[16];         /* DPB slot index per RefFrameList[k], or -1 */
	struct meddx12_h264_pic_params pp;
	struct meddx12_h264_qmatrix qm;
	struct meddx12_h264_slice_short slices[MEDDX12_H264_MAX_SLICES];
	uint32_t nslices;
	uint32_t slice_src_off[MEDDX12_H264_MAX_SLICES]; /* byte offset of NAL unit in staged packet */
	uint32_t slice_src_len[MEDDX12_H264_MAX_SLICES]; /* byte length of NAL unit (without start code) */
	uint32_t bitstream_bytes;  /* total packed bitstream bytes (each slice prefixed by 00 00 01) */
	uint32_t width_mbs, height_mbs;
	uint32_t cropped_w, cropped_h;
	uint32_t crop_x, crop_y;
};

struct meddx12_h264_ctx {
	struct mfmt_h264_sps sps[32];
	uint8_t have_sps[32];
	struct mfmt_h264_pps pps[256];
	uint8_t have_pps[256];
	const struct mfmt_h264_sps *as;
	const struct mfmt_h264_pps *ap;

	struct meddx12_h264_slot slot[MEDDX12_H264_SLOTS];
	uint32_t width_mbs, height_mbs;
	int32_t prev_msb, prev_lsb;
	int32_t prev_fn_offset, fn_offset;
	uint32_t prev_frame_num;
	int32_t max_lt;
	uint32_t epoch;
	uint32_t status_num;
	int64_t next_pts;
	int pinned_slot;           /* currently published GPU output slot, protected from DPB reuse */

	/* Current picture assembly state */
	int in_pic;
	int cur;
	uint32_t cur_nal_ref_idc;
	int all_intra;
	struct mfmt_h264_slice_header first_sh;
	struct meddx12_h264_pic_work work;
	uint8_t rbsp[MEDDX12_H264_RBSP];
};

static inline void meddx12_h264_init(struct meddx12_h264_ctx *c)
{
	memset(c, 0, sizeof *c);
	c->max_lt = -1;
	c->cur = -1;
	c->pinned_slot = -1;
}

static inline int32_t meddx12_h264_max_fn(const struct meddx12_h264_ctx *c)
{
	return 1 << (c->as->log2_max_frame_num_minus4 + 4);
}

static inline void meddx12_h264_poc(struct meddx12_h264_ctx *c, const struct mfmt_h264_slice_header *sh,
				    uint32_t nal_ref_idc, struct meddx12_h264_slot *sl)
{
	const struct mfmt_h264_sps *sps = c->as;
	int32_t top, bottom;
	if (sps->pic_order_cnt_type == 0) {
		int32_t max_lsb = 1 << (sps->log2_max_pic_order_cnt_lsb_minus4 + 4);
		int32_t lsb = (int32_t)sh->pic_order_cnt_lsb, msb;
		if (sh->idr)
			c->prev_msb = c->prev_lsb = 0;
		if (lsb < c->prev_lsb && c->prev_lsb - lsb >= max_lsb / 2)
			msb = c->prev_msb + max_lsb;
		else if (lsb > c->prev_lsb && lsb - c->prev_lsb > max_lsb / 2)
			msb = c->prev_msb - max_lsb;
		else
			msb = c->prev_msb;
		top = msb + lsb;
		bottom = top + sh->delta_pic_order_cnt_bottom;
		if (nal_ref_idc) {
			c->prev_msb = msb;
			c->prev_lsb = lsb;
		}
	} else {
		int32_t max_fn = meddx12_h264_max_fn(c);
		if (sh->idr)
			c->fn_offset = 0;
		else if (c->prev_frame_num > sh->frame_num)
			c->fn_offset = c->prev_fn_offset + max_fn;
		else
			c->fn_offset = c->prev_fn_offset;
		if (sps->pic_order_cnt_type == 1) {
			int32_t n = (int32_t)sps->num_ref_frames_in_pic_order_cnt_cycle;
			int32_t abs_fn = n ? c->fn_offset + (int32_t)sh->frame_num : 0;
			int32_t expected = 0, delta = 0, i;
			if (nal_ref_idc == 0 && abs_fn > 0)
				abs_fn--;
			for (i = 0; i < n; i++)
				delta += sps->offset_for_ref_frame[i];
			if (abs_fn > 0) {
				int32_t cycle = (abs_fn - 1) / n, in = (abs_fn - 1) % n;
				expected = cycle * delta;
				for (i = 0; i <= in; i++)
					expected += sps->offset_for_ref_frame[i];
			}
			if (nal_ref_idc == 0)
				expected += sps->offset_for_non_ref_pic;
			top = expected + sh->delta_pic_order_cnt_0;
			bottom = top + sps->offset_for_top_to_bottom_field + sh->delta_pic_order_cnt_1;
		} else {
			top = sh->idr ? 0 : nal_ref_idc ? 2 * (c->fn_offset + (int32_t)sh->frame_num)
				    : 2 * (c->fn_offset + (int32_t)sh->frame_num) - 1;
			bottom = top;
		}
		c->prev_fn_offset = c->fn_offset;
	}
	sl->top = top;
	sl->bottom = bottom;
	sl->poc = top < bottom ? top : bottom;
}

static inline void meddx12_h264_picnums(struct meddx12_h264_ctx *c, uint32_t frame_num)
{
	int i;
	for (i = 0; i < MEDDX12_H264_SLOTS; i++)
		if (c->slot[i].ref == 1)
			c->slot[i].frame_num_wrap = c->slot[i].frame_num > frame_num
				? (int32_t)c->slot[i].frame_num - meddx12_h264_max_fn(c) : (int32_t)c->slot[i].frame_num;
}

static inline int meddx12_h264_find_short(const struct meddx12_h264_ctx *c, int32_t picnum)
{
	int i;
	for (i = 0; i < MEDDX12_H264_SLOTS; i++)
		if (c->slot[i].ref == 1 && c->slot[i].frame_num_wrap == picnum)
			return i;
	return -1;
}

static inline int meddx12_h264_find_long(const struct meddx12_h264_ctx *c, uint32_t ltnum)
{
	int i;
	for (i = 0; i < MEDDX12_H264_SLOTS; i++)
		if (c->slot[i].ref == 2 && c->slot[i].lt_idx == ltnum)
			return i;
	return -1;
}

static inline int meddx12_h264_refs(const struct meddx12_h264_ctx *c, int *shorts)
{
	int i, n = 0;
	*shorts = 0;
	for (i = 0; i < MEDDX12_H264_SLOTS; i++) {
		n += c->slot[i].ref != 0;
		*shorts += c->slot[i].ref == 1;
	}
	return n;
}

/* 8.2.5: decoded reference picture marking; returns 1 if MMCO 5 occurred. */
static inline int meddx12_h264_mark(struct meddx12_h264_ctx *c, const struct mfmt_h264_slice_header *sh)
{
	struct meddx12_h264_slot *cur = &c->slot[c->cur];
	int i, k, mmco5 = 0, long_cur = 0, shorts;
	if (sh->idr) {
		for (i = 0; i < MEDDX12_H264_SLOTS; i++)
			c->slot[i].ref = 0;
		if (sh->drpm_long_term_reference_flag) {
			cur->ref = 2;
			cur->lt_idx = 0;
			c->max_lt = 0;
		} else {
			cur->ref = 1;
			c->max_lt = -1;
		}
	} else if (sh->drpm_adaptive_ref_pic_marking_mode_flag) {
		int32_t fn = (int32_t)sh->frame_num;
		meddx12_h264_picnums(c, sh->frame_num);
		for (k = 0; k < (int)sh->drpm_count; k++) {
			uint32_t op = sh->drpm_memory_management_control_operation[k];
			int32_t x = fn - ((int32_t)sh->drpm_difference_of_pic_nums_minus1[k] + 1);
			int j;
			switch (op) {
			case 1:
				if ((j = meddx12_h264_find_short(c, x)) >= 0)
					c->slot[j].ref = 0;
				break;
			case 2:
				if ((j = meddx12_h264_find_long(c, sh->drpm_long_term_pic_num[k])) >= 0)
					c->slot[j].ref = 0;
				break;
			case 3:
				if ((j = meddx12_h264_find_short(c, x)) >= 0) {
					int o = meddx12_h264_find_long(c, sh->drpm_long_term_frame_idx[k]);
					if (o >= 0)
						c->slot[o].ref = 0;
					c->slot[j].ref = 2;
					c->slot[j].lt_idx = sh->drpm_long_term_frame_idx[k];
				}
				break;
			case 4:
				c->max_lt = (int32_t)sh->drpm_max_long_term_frame_idx_plus1[k] - 1;
				for (i = 0; i < MEDDX12_H264_SLOTS; i++)
					if (c->slot[i].ref == 2 && (int32_t)c->slot[i].lt_idx > c->max_lt)
						c->slot[i].ref = 0;
				break;
			case 5:
				for (i = 0; i < MEDDX12_H264_SLOTS; i++)
					if (i != c->cur)
						c->slot[i].ref = 0;
				c->max_lt = -1;
				mmco5 = 1;
				break;
			case 6:
				if ((j = meddx12_h264_find_long(c, sh->drpm_long_term_frame_idx[k])) >= 0)
					c->slot[j].ref = 0;
				cur->ref = 2;
				cur->lt_idx = sh->drpm_long_term_frame_idx[k];
				long_cur = 1;
				break;
			default:
				break;
			}
		}
		if (!long_cur)
			cur->ref = 1;
	} else {
		uint32_t max_r = c->as->max_num_ref_frames ? c->as->max_num_ref_frames : 1;
		if ((uint32_t)meddx12_h264_refs(c, &shorts) >= max_r && shorts > 0) {
			int oldest = -1;
			meddx12_h264_picnums(c, sh->frame_num);
			for (i = 0; i < MEDDX12_H264_SLOTS; i++)
				if (c->slot[i].ref == 1 && (oldest < 0 || c->slot[i].frame_num_wrap < c->slot[oldest].frame_num_wrap))
					oldest = i;
			if (oldest >= 0)
				c->slot[oldest].ref = 0;
		}
		cur->ref = 1;
	}
	return mmco5;
}

/* 7.4.2.1.1 Table 7-2 scaling list fallback, output in zig-zag order. */
static inline void meddx12_h264_default_list(int i, uint8_t *out)
{
	int k, n = i < 6 ? 16 : 64;
	for (k = 0; k < n; k++)
		out[k] = i < 6 ? (uint8_t)mfmt_tab_h264_default_4x4[(i >= 3) * 16 + k]
			       : (uint8_t)mfmt_tab_h264_default_8x8[((i - 6) & 1) * 64 + k];
}

static inline void meddx12_h264_qlists(const uint32_t *present, const int64_t *use_default,
				       const int64_t (*lists)[64], const uint8_t (*fallback)[64],
				       int n, uint8_t (*out)[64])
{
	int i, k;
	for (i = 0; i < n; i++) {
		int len = i < 6 ? 16 : 64;
		if (!present[i]) {
			if (i == 0 || i == 3 || i >= 6) {
				if (fallback)
					memcpy(out[i], fallback[i], (size_t)len);
				else
					meddx12_h264_default_list(i, out[i]);
			} else {
				memcpy(out[i], out[i - 1], (size_t)len);
			}
		} else if (use_default[i]) {
			meddx12_h264_default_list(i, out[i]);
		} else {
			for (k = 0; k < len; k++)
				out[i][k] = (uint8_t)lists[i][k];
		}
	}
}

static inline void meddx12_h264_scaling(const struct mfmt_h264_sps *sps, const struct mfmt_h264_pps *pps,
					struct meddx12_h264_qmatrix *qm)
{
	uint8_t seq[8][64], pic[8][64];
	int i, k;
	if (sps->seq_scaling_matrix_present_flag)
		meddx12_h264_qlists(sps->seq_scaling_list_present_flag, sps->sl_use_default,
				    sps->sl_scaling_list, NULL, 8, seq);
	else
		memset(seq, 16, sizeof seq);
	if (pps->pic_scaling_matrix_present_flag) {
		int n = pps->transform_8x8_mode_flag ? 8 : 6;
		memcpy(pic, seq, sizeof pic);
		meddx12_h264_qlists(pps->pic_scaling_list_present_flag, pps->sl_use_default,
				    pps->sl_scaling_list,
				    sps->seq_scaling_matrix_present_flag ? (const uint8_t (*)[64])seq : NULL,
				    n, pic);
	} else {
		memcpy(pic, seq, sizeof pic);
	}
	/* DXVA_Qmatrix_H264 stores scaling lists in zig-zag scan order (matching mfmt.h). */
	for (i = 0; i < 6; i++)
		for (k = 0; k < 16; k++)
			qm->bScalingLists4x4[i][k] = pic[i][k];
	for (i = 0; i < 2; i++)
		for (k = 0; k < 64; k++)
			qm->bScalingLists8x8[i][k] = pic[6 + i][k];
}

static inline uint32_t meddx12_h264_held(const struct meddx12_h264_ctx *c)
{
	uint32_t n = 0;
	int i;
	for (i = 0; i < MEDDX12_H264_SLOTS; i++)
		n += c->slot[i].out != 0;
	return n;
}

/* C.4.5.3: lowest-(epoch, POC) output slot ready to be emitted, or -1. */
static inline int meddx12_h264_next_out(const struct meddx12_h264_ctx *c, int all)
{
	uint32_t delay;
	int i, best = -1, n = 0;
	for (i = 0; i < MEDDX12_H264_SLOTS; i++) {
		if (c->slot[i].out) {
			n++;
			if (best < 0 || c->slot[i].epoch < c->slot[best].epoch ||
			    (c->slot[i].epoch == c->slot[best].epoch && c->slot[i].poc < c->slot[best].poc))
				best = i;
		}
	}
	if (!c->as)
		return -1;
	delay = c->as->bitstream_restriction_flag ? c->as->max_num_reorder_frames
	      : c->as->max_num_ref_frames ? c->as->max_num_ref_frames : 1;
	return best >= 0 && (all || (uint32_t)n > delay) ? best : -1;
}

static inline uint32_t meddx12_h264_unescape(struct meddx12_h264_ctx *c, const uint8_t *p, uint32_t n)
{
	return (uint32_t)mfmt_h264_nal_unit_unescape(p, n < MEDDX12_H264_RBSP ? n : MEDDX12_H264_RBSP, c->rbsp);
}

/* Finalize current picture into c->work (DXVA_PicParams_H264, DXVA_Qmatrix_H264, DXVA_Slice_H264_Short[]).
 * Returns 1 if a picture was finalized, 0 if none pending. */
static inline int meddx12_h264_finish_pic(struct meddx12_h264_ctx *c)
{
	struct meddx12_h264_pic_work *w = &c->work;
	struct meddx12_h264_pic_params *pp = &w->pp;
	const struct mfmt_h264_sps *sps = c->as;
	const struct mfmt_h264_pps *pps = c->ap;
	const struct mfmt_h264_slice_header *sh = &c->first_sh;
	struct meddx12_h264_slot *cur;
	int i, ridx = 0;
	uint16_t bf = 0;

	if (!c->in_pic || c->cur < 0 || w->nslices == 0)
		return 0;

	cur = &c->slot[c->cur];
	memset(pp, 0, sizeof *pp);
	pp->wFrameWidthInMbsMinus1 = (uint16_t)(c->width_mbs - 1);
	pp->wFrameHeightInMbsMinus1 = (uint16_t)(c->height_mbs - 1);
	pp->CurrPic = (uint8_t)(c->cur & 0x7Fu);
	pp->num_ref_frames = (uint8_t)sps->max_num_ref_frames;

	/* DXVA_PicParams_H264::wBitFields (exact bit offsets from <dxva.h>) */
	bf |= (uint16_t)((sps->separate_colour_plane_flag & 1u) << 2);
	bf |= (uint16_t)((sps->chroma_format_idc & 3u) << 4);
	bf |= (uint16_t)((c->cur_nal_ref_idc ? 1u : 0u) << 6);
	bf |= (uint16_t)((pps->constrained_intra_pred_flag & 1u) << 7);
	bf |= (uint16_t)((pps->weighted_pred_flag & 1u) << 8);
	bf |= (uint16_t)((pps->weighted_bipred_idc & 3u) << 9);
	bf |= (uint16_t)(1u << 11); /* MbsConsecutiveFlag */
	bf |= (uint16_t)((sps->frame_mbs_only_flag & 1u) << 12);
	bf |= (uint16_t)((pps->transform_8x8_mode_flag & 1u) << 13);
	bf |= (uint16_t)((sps->level_idc >= 31 ? 1u : 0u) << 14); /* MinLumaBipredSize8x8Flag */
	bf |= (uint16_t)((c->all_intra ? 1u : 0u) << 15);
	pp->wBitFields = bf;

	pp->bit_depth_luma_minus8 = (uint8_t)sps->bit_depth_luma_minus8;
	pp->bit_depth_chroma_minus8 = (uint8_t)sps->bit_depth_chroma_minus8;
	pp->Reserved16Bits = 3;
	if (++c->status_num == 0)
		c->status_num = 1;
	pp->StatusReportFeedbackNumber = c->status_num;

	for (i = 0; i < 16; i++) {
		pp->RefFrameList[i] = 0xFFu;
		w->ref_slots[i] = -1;
	}
	/* Populate RefFrameList with active DPB references (empty for IDR pictures per 8.2.5.1). */
	if (!sh->idr) {
		for (i = 0; i < MEDDX12_H264_SLOTS && ridx < 16; i++) {
			if (i == c->cur || !c->slot[i].ref)
				continue;
			pp->RefFrameList[ridx] = (uint8_t)((c->slot[i].ref == 2 ? 0x80u : 0u) | ((uint8_t)i & 0x7Fu));
			pp->FieldOrderCntList[ridx][0] = c->slot[i].top;
			pp->FieldOrderCntList[ridx][1] = c->slot[i].bottom;
			pp->FrameNumList[ridx] = (uint16_t)(c->slot[i].ref == 2 ? c->slot[i].lt_idx : c->slot[i].frame_num);
			pp->UsedForReferenceFlags |= (3u << (2 * ridx));
			w->ref_slots[ridx] = i;
			ridx++;
		}
	}

	pp->CurrFieldOrderCnt[0] = cur->top;
	pp->CurrFieldOrderCnt[1] = cur->bottom;
	pp->pic_init_qs_minus26 = (int8_t)pps->pic_init_qs_minus26;
	pp->chroma_qp_index_offset = (int8_t)pps->chroma_qp_index_offset;
	pp->second_chroma_qp_index_offset = (int8_t)(pps->extension_present ? pps->second_chroma_qp_index_offset
									    : pps->chroma_qp_index_offset);
	pp->ContinuationFlag = 1;
	pp->pic_init_qp_minus26 = (int8_t)pps->pic_init_qp_minus26;
	pp->num_ref_idx_l0_active_minus1 = (uint8_t)pps->num_ref_idx_l0_default_active_minus1;
	pp->num_ref_idx_l1_active_minus1 = (uint8_t)pps->num_ref_idx_l1_default_active_minus1;
	pp->frame_num = (uint16_t)sh->frame_num;
	pp->log2_max_frame_num_minus4 = (uint8_t)sps->log2_max_frame_num_minus4;
	pp->pic_order_cnt_type = (uint8_t)sps->pic_order_cnt_type;
	pp->log2_max_pic_order_cnt_lsb_minus4 = (uint8_t)sps->log2_max_pic_order_cnt_lsb_minus4;
	pp->delta_pic_order_always_zero_flag = (uint8_t)sps->delta_pic_order_always_zero_flag;
	pp->direct_8x8_inference_flag = (uint8_t)sps->direct_8x8_inference_flag;
	pp->entropy_coding_mode_flag = (uint8_t)pps->entropy_coding_mode_flag;
	pp->pic_order_present_flag = (uint8_t)pps->bottom_field_pic_order_in_frame_present_flag;
	pp->num_slice_groups_minus1 = (uint8_t)pps->num_slice_groups_minus1;
	pp->slice_group_map_type = (uint8_t)pps->slice_group_map_type;
	pp->deblocking_filter_control_present_flag = (uint8_t)pps->deblocking_filter_control_present_flag;
	pp->redundant_pic_cnt_present_flag = (uint8_t)pps->redundant_pic_cnt_present_flag;
	pp->slice_group_change_rate_minus1 = (uint16_t)pps->slice_group_change_rate_minus1;

	meddx12_h264_scaling(sps, pps, &w->qm);

	w->cur_slot = c->cur;
	w->width_mbs = c->width_mbs;
	w->height_mbs = c->height_mbs;
	w->cropped_w = cur->width;
	w->cropped_h = cur->height;
	w->crop_x = cur->crop_x;
	w->crop_y = cur->crop_y;

	/* Post-picture DPB reference marking (8.2.5). */
	if (c->cur_nal_ref_idc) {
		int mmco5 = meddx12_h264_mark(c, sh);
		c->prev_frame_num = mmco5 ? 0 : sh->frame_num;
		if (mmco5) {
			int32_t t = cur->poc;
			cur->top -= t;
			cur->bottom -= t;
			cur->poc = 0;
			cur->frame_num = 0;
			c->epoch++;
			cur->epoch = c->epoch;
			c->prev_msb = 0;
			c->prev_lsb = cur->top;
			c->prev_fn_offset = 0;
		}
	} else {
		c->prev_frame_num = sh->frame_num;
	}
	cur->out = 1;
	c->in_pic = 0;
	return 1;
}

/* Parse one Annex-B access unit (DATA, N bytes) into c->work.
 * Returns 1 if a picture was packed into c->work, 0 if only parameter sets/SEI, or -1 on error/unsupported. */
static inline int meddx12_h264_parse_au(struct meddx12_h264_ctx *c, const uint8_t *data, uint32_t n)
{
	uint32_t off = 0, at = 0, len = 0;
	c->in_pic = 0;
	c->cur = -1;
	c->all_intra = 1;
	memset(&c->work, 0, sizeof c->work);

	while (mfmt_h264_annexb_next(data, n, &off, &at, &len)) {
		struct mfmt_bits b;
		struct mfmt_h264_nal_unit nu;
		uint32_t rlen;
		if (len == 0)
			continue;
		memset(&b, 0, sizeof b);
		b.p = data + at;
		b.bits = len * 8u;
		if (mfmt_h264_nal_unit(&b, &nu) < 0)
			return -1;
		if (nu.nal_unit_type == 7) {
			struct mfmt_h264_sps sps;
			rlen = meddx12_h264_unescape(c, data + at + 1, len - 1);
			memset(&b, 0, sizeof b);
			b.p = c->rbsp;
			b.bits = rlen * 8u;
			if (mfmt_h264_sps(&b, &sps) < 0 || sps.seq_parameter_set_id >= 32)
				return -1;
			c->sps[sps.seq_parameter_set_id] = sps;
			c->have_sps[sps.seq_parameter_set_id] = 1;
		} else if (nu.nal_unit_type == 8) {
			struct mfmt_h264_pps pps;
			uint32_t cf = 1;
			int si;
			rlen = meddx12_h264_unescape(c, data + at + 1, len - 1);
			if (c->as)
				cf = c->as->chroma_format_idc;
			else
				for (si = 0; si < 32; si++)
					if (c->have_sps[si]) {
						cf = c->sps[si].chroma_format_idc;
						break;
					}
			memset(&b, 0, sizeof b);
			b.p = c->rbsp;
			b.bits = rlen * 8u;
			if (mfmt_h264_pps(&b, cf, &pps) < 0 || pps.pic_parameter_set_id >= 256)
				return -1;
			if (pps.seq_parameter_set_id < 32 && c->have_sps[pps.seq_parameter_set_id] &&
			    c->sps[pps.seq_parameter_set_id].chroma_format_idc != cf) {
				memset(&b, 0, sizeof b);
				b.p = c->rbsp;
				b.bits = rlen * 8u;
				if (mfmt_h264_pps(&b, c->sps[pps.seq_parameter_set_id].chroma_format_idc, &pps) < 0)
					return -1;
			}
			c->pps[pps.pic_parameter_set_id] = pps;
			c->have_pps[pps.pic_parameter_set_id] = 1;
		} else if (nu.nal_unit_type == 1 || nu.nal_unit_type == 5) {
			struct mfmt_h264_slice_header sh;
			uint32_t pps_id, w_mbs, h_mbs;
			const struct mfmt_h264_pps *pps;
			const struct mfmt_h264_sps *sps;

			rlen = meddx12_h264_unescape(c, data + at + 1, len - 1);
			memset(&b, 0, sizeof b);
			b.p = c->rbsp;
			b.bits = rlen * 8u;
			(void)mfmt_ue(&b);
			(void)mfmt_ue(&b);
			pps_id = (uint32_t)mfmt_ue(&b);
			if (b.err || pps_id >= 256 || !c->have_pps[pps_id])
				return -1;
			pps = &c->pps[pps_id];
			if (pps->seq_parameter_set_id >= 32 || !c->have_sps[pps->seq_parameter_set_id])
				return -1;
			sps = &c->sps[pps->seq_parameter_set_id];

			if (!sps->frame_mbs_only_flag || sps->mb_adaptive_frame_field_flag ||
			    sps->chroma_format_idc != 1 || sps->bit_depth_luma_minus8 != 0 ||
			    sps->bit_depth_chroma_minus8 != 0 || pps->num_slice_groups_minus1 != 0)
				return -1;

			b.pos = 0;
			b.err = 0;
			if (mfmt_h264_slice_header(&b, nu.nal_unit_type, nu.nal_ref_idc, sps->chroma_format_idc,
						   sps->separate_colour_plane_flag,
						   sps->log2_max_frame_num_minus4, sps->frame_mbs_only_flag,
						   sps->pic_order_cnt_type, sps->log2_max_pic_order_cnt_lsb_minus4,
						   sps->delta_pic_order_always_zero_flag,
						   pps->bottom_field_pic_order_in_frame_present_flag,
						   pps->redundant_pic_cnt_present_flag,
						   pps->weighted_pred_flag, pps->weighted_bipred_idc,
						   pps->entropy_coding_mode_flag,
						   pps->deblocking_filter_control_present_flag,
						   pps->num_ref_idx_l0_default_active_minus1,
						   pps->num_ref_idx_l1_default_active_minus1,
						   pps->num_slice_groups_minus1,
						   pps->slice_group_map_type, &sh) < 0)
				return -1;
			if (sh.redundant_pic_cnt)
				continue;
			if (sh.field_pic_flag || sh.kind > 2)
				return -1;

			w_mbs = sps->pic_width_in_mbs_minus1 + 1;
			h_mbs = sps->pic_height_in_map_units_minus1 + 1;

			if (!c->in_pic) {
				int sl = -1, i;
				uint32_t coded_w = w_mbs * 16u;
				uint32_t coded_h = h_mbs * 16u;
				uint32_t crop_x = 0u, crop_y = 0u;
				if (sps->frame_cropping_flag) {
					if (sps->frame_crop_left_offset > coded_w / 2u ||
					    sps->frame_crop_top_offset > coded_h / 2u)
						return -1;
					crop_x = sps->frame_crop_left_offset * 2u;
					crop_y = sps->frame_crop_top_offset * 2u;
				}
				if (sps->width <= 0 || sps->height <= 0 ||
				    (uint32_t)sps->width > coded_w - crop_x ||
				    (uint32_t)sps->height > coded_h - crop_y)
					return -1;
				if (c->width_mbs && (c->width_mbs != w_mbs || c->height_mbs != h_mbs)) {
					for (i = 0; i < MEDDX12_H264_SLOTS; i++)
						if (c->slot[i].out || c->slot[i].ref)
							return -1;
				}
				c->as = sps;
				c->ap = pps;
				c->width_mbs = w_mbs;
				c->height_mbs = h_mbs;
				for (i = 0; i < MEDDX12_H264_SLOTS; i++)
					if (!c->slot[i].ref && !c->slot[i].out && i != c->pinned_slot) {
						sl = i;
						break;
					}
				if (sl < 0)
					return -1;
				if (sh.idr) {
					c->epoch++;
					c->prev_frame_num = 0;
					c->prev_fn_offset = 0;
				}
				c->cur = sl;
				c->cur_nal_ref_idc = nu.nal_ref_idc;
				c->first_sh = sh;
				c->in_pic = 1;
				c->slot[sl].epoch = c->epoch;
				c->slot[sl].frame_num = sh.frame_num;
				c->slot[sl].pts = c->next_pts++;
				c->slot[sl].width = (uint32_t)sps->width;
				c->slot[sl].height = (uint32_t)sps->height;
				c->slot[sl].crop_x = crop_x;
				c->slot[sl].crop_y = crop_y;
				c->slot[sl].color_range = sps->video_signal_type_present_flag
					? (sps->video_full_range_flag ? 2u : 1u) : 1u;
				c->slot[sl].color_matrix = sps->colour_description_present_flag
					? (uint8_t)sps->matrix_coefficients : 2u;
				c->slot[sl].chroma_loc_present = (uint8_t)(sps->chroma_loc_info_present_flag != 0);
				c->slot[sl].chroma_loc_top = (uint8_t)sps->chroma_sample_loc_type_top_field;
				meddx12_h264_poc(c, &sh, nu.nal_ref_idc, &c->slot[sl]);
			}

			if (sh.kind != 2)
				c->all_intra = 0;

			if (c->work.nslices >= MEDDX12_H264_MAX_SLICES)
				return -1;
			{
				uint32_t si = c->work.nslices++;
				c->work.slices[si].BSNALunitDataLocation = c->work.bitstream_bytes;
				c->work.slices[si].SliceBytesInBuffer = 3u + len;
				c->work.slices[si].wBadSliceChopping = 0;
				c->work.slice_src_off[si] = at;
				c->work.slice_src_len[si] = len;
				c->work.bitstream_bytes += 3u + len;
			}
		}
	}
	return meddx12_h264_finish_pic(c);
}

#endif /* CTIL_MEDDX12_H264_H */
