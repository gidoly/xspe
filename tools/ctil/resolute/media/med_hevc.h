/* med_hevc.h - shared H.265 (HEVC) POC/RPS/16-slot DPB & DXVA/Vulkan parameter packer over mfmt.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Pure C99 with zero GPU SDK and zero FFmpeg dependencies:
 *   - Uses derived Annex-B / NAL / VPS / SPS / PPS / slice_segment_header parsers from mfmt.h
 *     (generated from src/lib/mediafmt/h265.lisp).
 *   - Implements ITU-T H.265 7.4.8 (short-term RPS), 8.3.1 (POC), 8.3.2 (RPS & 16-slot DPB + reorder queue),
 *     and 7.4.5 (scaling list derivation).
 *   - Packs binary-exact DXVA_PicParams_HEVC, DXVA_Qmatrix_HEVC, and DXVA_Slice_HEVC_Short for D3D12 Video,
 *     plus direct DPB slot RPS lists for Vulkan Video (VK_KHR_video_decode_h265).
 */
#ifndef CTIL_MED_HEVC_H
#define CTIL_MED_HEVC_H

#include <stdint.h>
#include <string.h>

#include "mfmt.h"

enum {
	MED_HEVC_MAX_VPS    = 16,
	MED_HEVC_MAX_SPS    = 16,
	MED_HEVC_MAX_PPS    = 64,
	MED_HEVC_SLOTS      = 17,   /* 16 DPB references + 1 current reconstructed picture */
	MED_HEVC_MAX_SLICES = 256,
	MED_HEVC_RBSP_CAP   = 8192,
	MED_HEVC_NO_REF     = 0xFF,
	MED_HEVC_ERR_UNSUPPORTED = -2
};

/* Binary-exact DXVA HEVC structures matching <dxva.h> (verified by compile-time sizeof asserts). */
#pragma pack(push, 1)

struct med_hevc_dxva_pic_entry {
	uint8_t bPicEntry; /* Index7Bits : 7, AssociatedFlag : 1 */
};

struct med_hevc_dxva_pic_params {
	uint16_t PicWidthInMinCbsY;
	uint16_t PicHeightInMinCbsY;
	uint16_t wFormatAndSequenceInfoFlags;
	struct med_hevc_dxva_pic_entry CurrPic;
	uint8_t sps_max_dec_pic_buffering_minus1;
	uint8_t log2_min_luma_coding_block_size_minus3;
	uint8_t log2_diff_max_min_luma_coding_block_size;
	uint8_t log2_min_transform_block_size_minus2;
	uint8_t log2_diff_max_min_transform_block_size;
	uint8_t max_transform_hierarchy_depth_inter;
	uint8_t max_transform_hierarchy_depth_intra;
	uint8_t num_short_term_ref_pic_sets;
	uint8_t num_long_term_ref_pics_sps;
	uint8_t num_ref_idx_l0_default_active_minus1;
	uint8_t num_ref_idx_l1_default_active_minus1;
	int8_t init_qp_minus26;
	uint8_t ucNumDeltaPocsOfRefRpsIdx;
	uint16_t wNumBitsForShortTermRPSInSlice;
	uint16_t ReservedBits2;
	uint32_t dwCodingParamToolFlags;
	uint32_t dwCodingSettingPicturePropertyFlags;
	int8_t pps_cb_qp_offset;
	int8_t pps_cr_qp_offset;
	uint8_t num_tile_columns_minus1;
	uint8_t num_tile_rows_minus1;
	uint16_t column_width_minus1[19];
	uint16_t row_height_minus1[21];
	uint8_t diff_cu_qp_delta_depth;
	int8_t pps_beta_offset_div2;
	int8_t pps_tc_offset_div2;
	uint8_t log2_parallel_merge_level_minus2;
	int32_t CurrPicOrderCntVal;
	struct med_hevc_dxva_pic_entry RefPicList[15];
	uint8_t ReservedBits5;
	int32_t PicOrderCntValList[15];
	uint8_t RefPicSetStCurrBefore[8];
	uint8_t RefPicSetStCurrAfter[8];
	uint8_t RefPicSetLtCurr[8];
	uint16_t ReservedBits6;
	uint16_t ReservedBits7;
	uint32_t StatusReportFeedbackNumber;
};

struct med_hevc_dxva_qmatrix {
	uint8_t ucScalingLists0[6][16];
	uint8_t ucScalingLists1[6][64];
	uint8_t ucScalingLists2[6][64];
	uint8_t ucScalingLists3[2][64];
	uint8_t ucScalingListDCCoefSizeID2[6];
	uint8_t ucScalingListDCCoefSizeID3[2];
};

struct med_hevc_dxva_slice_short {
	uint32_t BSNALunitDataLocation;
	uint32_t SliceBytesInBuffer;
	uint16_t wBadSliceChopping;
};

#pragma pack(pop)

/* Derived short-term RPS (ITU-T H.265 7.4.8) */
struct med_hevc_st_rps {
	uint8_t num_neg;
	uint8_t num_pos;
	int32_t delta_poc_s0[16];
	int32_t delta_poc_s1[16];
	uint8_t used_s0[16];
	uint8_t used_s1[16];
};

struct med_hevc_slot {
	uint8_t used;          /* 1 if occupied (either reference or pending output) */
	uint8_t ref;           /* 0 = unused for ref, 1 = short-term ref, 2 = long-term ref */
	uint8_t output_needed; /* 1 if awaiting reorder output */
	int32_t poc;
	uint32_t epoch;
	uint32_t width, height;
	uint32_t crop_x, crop_y;
	uint32_t coded_w, coded_h;
	uint8_t range;         /* 0 unknown, 1 limited, 2 full */
	uint8_t matrix;        /* 0 unknown, 1 BT.601, 2 BT.709, 3 BT.2020 */
	int64_t pts;
};

struct med_hevc_pic_work {
	int cur_slot;
	int ref_slots[15];        /* DPB slot index for each RefPicList[0..14] entry, or -1 */
	uint8_t ref_is_lt[15];    /* 1 if RefPicList[i] is a long-term reference */
	uint8_t vk_st_before[8];  /* direct DPB slot indices (or 0xFF) for Vulkan Video */
	uint8_t vk_st_after[8];
	uint8_t vk_lt_curr[8];
	uint32_t nslices;
	uint32_t slice_src_off[MED_HEVC_MAX_SLICES];
	uint32_t slice_src_len[MED_HEVC_MAX_SLICES];
	uint32_t bitstream_bytes;
	uint32_t coded_w, coded_h;
	uint32_t disp_w, disp_h;
	uint32_t crop_x, crop_y;
	uint8_t has_qmatrix;
	uint8_t is_irap;
	uint8_t is_idr;
	uint8_t is_reference;
	uint8_t st_rps_sps_flag;
	uint8_t vps_id, sps_id, pps_id;
	uint8_t nal_unit_type;
	uint8_t slice_type;
	int32_t poc;
	struct med_hevc_dxva_pic_params pp;
	struct med_hevc_dxva_qmatrix qm;
	struct med_hevc_dxva_slice_short slices[MED_HEVC_MAX_SLICES];
};

struct med_hevc_ctx {
	struct mfmt_h265_vps vps[MED_HEVC_MAX_VPS];
	uint8_t vps_ok[MED_HEVC_MAX_VPS];
	struct mfmt_h265_sps sps[MED_HEVC_MAX_SPS];
	uint8_t sps_ok[MED_HEVC_MAX_SPS];
	struct med_hevc_st_rps sps_rps[MED_HEVC_MAX_SPS][64];
	struct mfmt_h265_pps pps[MED_HEVC_MAX_PPS];
	uint8_t pps_ok[MED_HEVC_MAX_PPS];
	uint8_t ps_dirty; /* set whenever VPS/SPS/PPS is added/updated */

	/* POC state (ITU-T H.265 8.3.1) */
	int32_t prev_poc_msb;
	int32_t prev_poc_lsb;
	uint32_t epoch;
	uint32_t feedback_num;
	int64_t pkt_seq;
	int active_sps;
	int active_pps;
	int pinned_slot;
	int max_slots;

	struct med_hevc_slot slots[MED_HEVC_SLOTS];
	struct med_hevc_pic_work work;
	uint8_t rbsp[MED_HEVC_RBSP_CAP];
};

static inline void med_hevc_init(struct med_hevc_ctx *c)
{
	memset(c, 0, sizeof *c);
	c->active_sps = -1;
	c->active_pps = -1;
	c->pinned_slot = -1;
	c->max_slots = MED_HEVC_SLOTS;
	c->work.cur_slot = -1;
	c->feedback_num = 1;
}

static inline int med_hevc_is_vcl(uint32_t nut)
{
	return nut <= 31u;
}

static inline int med_hevc_is_irap(uint32_t nut)
{
	return nut >= 16u && nut <= 23u;
}

static inline int med_hevc_is_idr(uint32_t nut)
{
	return nut == 19u || nut == 20u;
}

static inline int med_hevc_is_bla(uint32_t nut)
{
	return nut >= 16u && nut <= 18u;
}

static inline int med_hevc_is_slnr(uint32_t nut)
{
	/* Sub-layer non-reference picture NAL unit types (Table 7-1) */
	return nut == 0u || nut == 2u || nut == 4u || nut == 6u || nut == 8u || nut == 9u;
}

/* Check Neon Guard #2: return 0 for Main 8-bit 4:2:0, MED_HEVC_ERR_UNSUPPORTED otherwise. */
static inline int med_hevc_sps_supported(const struct mfmt_h265_sps *sps)
{
	if (sps->chroma_format_idc != 1u)
		return MED_HEVC_ERR_UNSUPPORTED;
	if (sps->bit_depth_luma_minus8 != 0u || sps->bit_depth_chroma_minus8 != 0u)
		return MED_HEVC_ERR_UNSUPPORTED;
	if (sps->ptl_general_profile_idc != 0u && sps->ptl_general_profile_idc != 1u &&
	    !(sps->ptl_general_profile_compatibility_flags & (1u << 30)))
		return MED_HEVC_ERR_UNSUPPORTED;
	return 0;
}

/* Derive one short-term RPS from inter-prediction (ITU-T H.265 7.4.8). */
static inline void med_hevc_derive_st_rps_inter(const struct med_hevc_st_rps *ref, uint32_t delta_rps_sign,
						uint32_t abs_delta_rps_minus1, const uint32_t *used_by_curr,
						const uint32_t *use_delta, struct med_hevc_st_rps *out)
{
	int32_t delta_rps = (1 - 2 * (int32_t)delta_rps_sign) * ((int32_t)abs_delta_rps_minus1 + 1);
	int32_t num_neg = (int32_t)ref->num_neg;
	int32_t num_pos = (int32_t)ref->num_pos;
	int32_t i = 0, j;
	memset(out, 0, sizeof *out);

	/* Negative pictures (S0) */
	for (j = num_pos - 1; j >= 0; j--) {
		int32_t idx = num_neg + j;
		int32_t d_poc = ref->delta_poc_s1[j] + delta_rps;
		uint8_t ubc = (uint8_t)used_by_curr[idx];
		uint8_t ud = ubc ? 1u : (uint8_t)use_delta[idx];
		if (d_poc < 0 && ud && i < 16) {
			out->delta_poc_s0[i] = d_poc;
			out->used_s0[i] = ubc;
			i++;
		}
	}
	if (delta_rps < 0 && i < 16) {
		int32_t idx = num_neg + num_pos;
		uint8_t ubc = (uint8_t)used_by_curr[idx];
		uint8_t ud = ubc ? 1u : (uint8_t)use_delta[idx];
		if (ud) {
			out->delta_poc_s0[i] = delta_rps;
			out->used_s0[i] = ubc;
			i++;
		}
	}
	for (j = 0; j < num_neg; j++) {
		int32_t d_poc = ref->delta_poc_s0[j] + delta_rps;
		uint8_t ubc = (uint8_t)used_by_curr[j];
		uint8_t ud = ubc ? 1u : (uint8_t)use_delta[j];
		if (d_poc < 0 && ud && i < 16) {
			out->delta_poc_s0[i] = d_poc;
			out->used_s0[i] = ubc;
			i++;
		}
	}
	out->num_neg = (uint8_t)i;

	/* Positive pictures (S1) */
	i = 0;
	for (j = num_neg - 1; j >= 0; j--) {
		int32_t d_poc = ref->delta_poc_s0[j] + delta_rps;
		uint8_t ubc = (uint8_t)used_by_curr[j];
		uint8_t ud = ubc ? 1u : (uint8_t)use_delta[j];
		if (d_poc > 0 && ud && i < 16) {
			out->delta_poc_s1[i] = d_poc;
			out->used_s1[i] = ubc;
			i++;
		}
	}
	if (delta_rps > 0 && i < 16) {
		int32_t idx = num_neg + num_pos;
		uint8_t ubc = (uint8_t)used_by_curr[idx];
		uint8_t ud = ubc ? 1u : (uint8_t)use_delta[idx];
		if (ud) {
			out->delta_poc_s1[i] = delta_rps;
			out->used_s1[i] = ubc;
			i++;
		}
	}
	for (j = 0; j < num_pos; j++) {
		int32_t idx = num_neg + j;
		int32_t d_poc = ref->delta_poc_s1[j] + delta_rps;
		uint8_t ubc = (uint8_t)used_by_curr[idx];
		uint8_t ud = ubc ? 1u : (uint8_t)use_delta[idx];
		if (d_poc > 0 && ud && i < 16) {
			out->delta_poc_s1[i] = d_poc;
			out->used_s1[i] = ubc;
			i++;
		}
	}
	out->num_pos = (uint8_t)i;
}

static inline void med_hevc_derive_sps_rps(const struct mfmt_h265_sps *sps, struct med_hevc_st_rps out[64])
{
	uint32_t i, j;
	for (i = 0; i < sps->num_short_term_ref_pic_sets && i < 64u; i++) {
		if (i > 0u && sps->st_rps_inter_pred[i]) {
			med_hevc_derive_st_rps_inter(&out[i - 1u], sps->st_rps_delta_rps_sign[i],
						     sps->st_rps_abs_delta_rps_minus1[i],
						     sps->st_rps_used_by_curr[i], sps->st_rps_use_delta[i], &out[i]);
		} else {
			int32_t prev = 0;
			memset(&out[i], 0, sizeof out[i]);
			out[i].num_neg = (uint8_t)sps->st_rps_num_neg[i];
			out[i].num_pos = (uint8_t)sps->st_rps_num_pos[i];
			for (j = 0; j < sps->st_rps_num_neg[i] && j < 16u; j++) {
				prev -= (int32_t)sps->st_rps_delta_poc_s0_minus1[i][j] + 1;
				out[i].delta_poc_s0[j] = prev;
				out[i].used_s0[j] = (uint8_t)sps->st_rps_used_s0[i][j];
			}
			prev = 0;
			for (j = 0; j < sps->st_rps_num_pos[i] && j < 16u; j++) {
				prev += (int32_t)sps->st_rps_delta_poc_s1_minus1[i][j] + 1;
				out[i].delta_poc_s1[j] = prev;
				out[i].used_s1[j] = (uint8_t)sps->st_rps_used_s1[i][j];
			}
		}
	}
}

/* Derive scaling lists into DXVA_Qmatrix_HEVC (up-right diagonal scan order, ITU-T H.265 7.4.5). */
static inline void med_hevc_fill_default_qmatrix(struct med_hevc_dxva_qmatrix *qm)
{
	int m, k;
	for (m = 0; m < 6; m++) {
		for (k = 0; k < 16; k++)
			qm->ucScalingLists0[m][k] = (uint8_t)mfmt_tab_h265_default_4x4[k];
		for (k = 0; k < 64; k++) {
			uint8_t v = (uint8_t)(m < 3 ? mfmt_tab_h265_default_8x8_intra[k]
						    : mfmt_tab_h265_default_8x8_inter[k]);
			qm->ucScalingLists1[m][k] = v;
			qm->ucScalingLists2[m][k] = v;
		}
		qm->ucScalingListDCCoefSizeID2[m] = 16u;
	}
	for (m = 0; m < 2; m++) {
		for (k = 0; k < 64; k++)
			qm->ucScalingLists3[m][k] = (uint8_t)(m == 0 ? mfmt_tab_h265_default_8x8_intra[k]
								     : mfmt_tab_h265_default_8x8_inter[k]);
		qm->ucScalingListDCCoefSizeID3[m] = 16u;
	}
}

static inline void med_hevc_apply_sl_data(const uint32_t pred_mode[4][6], const uint32_t pred_delta[4][6],
					  const int32_t dc_minus8[4][6], const int64_t sl[4][6][64],
					  struct med_hevc_dxva_qmatrix *qm)
{
	int sid, mid, k;
	med_hevc_fill_default_qmatrix(qm);
	for (sid = 0; sid < 4; sid++) {
		int nmid = (sid == 3) ? 2 : 6;
		int ncoef = (sid == 0) ? 16 : 64;
		for (mid = 0; mid < nmid; mid++) {
			uint8_t *dst = (sid == 0) ? qm->ucScalingLists0[mid]
				     : (sid == 1) ? qm->ucScalingLists1[mid]
				     : (sid == 2) ? qm->ucScalingLists2[mid]
						  : qm->ucScalingLists3[mid];
			if (!pred_mode[sid][mid]) {
				int delta = (int)pred_delta[sid][mid];
				if (delta != 0) {
					int ref_mid = mid - delta;
					if (ref_mid >= 0 && ref_mid < nmid) {
						const uint8_t *src = (sid == 0) ? qm->ucScalingLists0[ref_mid]
								   : (sid == 1) ? qm->ucScalingLists1[ref_mid]
								   : (sid == 2) ? qm->ucScalingLists2[ref_mid]
										: qm->ucScalingLists3[ref_mid];
						memcpy(dst, src, (size_t)ncoef);
						if (sid == 2)
							qm->ucScalingListDCCoefSizeID2[mid] =
								qm->ucScalingListDCCoefSizeID2[ref_mid];
						else if (sid == 3)
							qm->ucScalingListDCCoefSizeID3[mid] =
								qm->ucScalingListDCCoefSizeID3[ref_mid];
					}
				}
			} else {
				for (k = 0; k < ncoef; k++)
					dst[k] = (uint8_t)(sl[sid][mid][k] & 0xFF);
				if (sid == 2)
					qm->ucScalingListDCCoefSizeID2[mid] = (uint8_t)(dc_minus8[sid][mid] + 8);
				else if (sid == 3)
					qm->ucScalingListDCCoefSizeID3[mid] = (uint8_t)(dc_minus8[sid][mid] + 8);
			}
		}
	}
}

static inline void med_hevc_derive_scaling(const struct mfmt_h265_sps *sps, const struct mfmt_h265_pps *pps,
					   struct med_hevc_dxva_qmatrix *qm)
{
	if (!sps->scaling_list_enabled_flag) {
		med_hevc_fill_default_qmatrix(qm);
		return;
	}
	if (pps->pps_scaling_list_data_present_flag) {
		med_hevc_apply_sl_data(pps->sl_pred_mode_flag, pps->sl_pred_matrix_id_delta,
				       pps->sl_dc_coef_minus8, pps->sl_scaling_list, qm);
	} else if (sps->sps_scaling_list_data_present_flag) {
		med_hevc_apply_sl_data(sps->sl_pred_mode_flag, sps->sl_pred_matrix_id_delta,
				       sps->sl_dc_coef_minus8, sps->sl_scaling_list, qm);
	} else {
		med_hevc_fill_default_qmatrix(qm);
	}
}

static inline int med_hevc_find_poc_slot(const struct med_hevc_ctx *c, int32_t poc, uint32_t epoch)
{
	int i;
	for (i = 0; i < MED_HEVC_SLOTS; i++)
		if (c->slots[i].used && c->slots[i].ref && c->slots[i].epoch == epoch && c->slots[i].poc == poc)
			return i;
	return -1;
}

static inline int med_hevc_find_poc_lsb_slot(const struct med_hevc_ctx *c, int32_t poc_lsb, int32_t mask,
					     uint32_t epoch)
{
	int i;
	for (i = 0; i < MED_HEVC_SLOTS; i++)
		if (c->slots[i].used && c->slots[i].ref && c->slots[i].epoch == epoch &&
		    (c->slots[i].poc & mask) == poc_lsb)
			return i;
	return -1;
}

static inline int med_hevc_alloc_slot(struct med_hevc_ctx *c, int max_slots)
{
	int i, best = -1;
	if (max_slots <= 0 || max_slots > MED_HEVC_SLOTS)
		max_slots = MED_HEVC_SLOTS;
	for (i = 0; i < max_slots; i++)
		if (!c->slots[i].used && i != c->pinned_slot)
			return i;
	/* Fallback: reclaim oldest non-reference, unpinned slot */
	for (i = 0; i < max_slots; i++) {
		if (!c->slots[i].ref && i != c->pinned_slot) {
			if (best < 0 || c->slots[i].epoch < c->slots[best].epoch ||
			    (c->slots[i].epoch == c->slots[best].epoch && c->slots[i].poc < c->slots[best].poc))
				best = i;
		}
	}
	if (best >= 0) {
		c->slots[best].used = 0;
		c->slots[best].output_needed = 0;
		return best;
	}
	return -1;
}

static inline int med_hevc_next_out(struct med_hevc_ctx *c, int flush)
{
	int i, best = -1, pending = 0;
	uint32_t max_reorder = 0;
	if (c->active_sps >= 0 && c->sps_ok[c->active_sps]) {
		const struct mfmt_h265_sps *sps = &c->sps[c->active_sps];
		uint32_t tl = sps->sps_max_sub_layers_minus1;
		if (tl > 6u)
			tl = 6u;
		max_reorder = sps->sps_max_num_reorder_pics[tl];
		if (max_reorder > 15u)
			max_reorder = 15u;
	}
	for (i = 0; i < MED_HEVC_SLOTS; i++) {
		if (c->slots[i].used && c->slots[i].output_needed) {
			pending++;
			if (best < 0 || c->slots[i].epoch < c->slots[best].epoch ||
			    (c->slots[i].epoch == c->slots[best].epoch && c->slots[i].poc < c->slots[best].poc))
				best = i;
		}
	}
	if (best < 0)
		return -1;
	if (!flush && c->slots[best].epoch == c->epoch && (uint32_t)pending <= max_reorder)
		return -1;
	c->slots[best].output_needed = 0;
	if (!c->slots[best].ref)
		c->slots[best].used = 0;
	return best;
}

/* Parse one Annex-B HEVC access unit (VPS/SPS/PPS + VCL slices) and populate c->work.
 * Returns: 1 = picture ready in c->work, 0 = parameter sets only (no VCL slices),
 *          MED_HEVC_ERR_UNSUPPORTED (-2) = unsupported profile/bit-depth/chroma, -1 = invalid bitstream. */
static inline int med_hevc_parse_au(struct med_hevc_ctx *c, const uint8_t *au, uint32_t n)
{
	uint32_t at = 0, unit = 0, ulen = 0;
	int have_pic = 0, all_slices_intra = 1;
	struct mfmt_h265_slice_header first_sh;
	uint32_t first_nut = 0, first_tid = 1;
	const struct mfmt_h265_sps *sps = NULL;
	const struct mfmt_h265_pps *pps = NULL;
	struct med_hevc_pic_work *w = &c->work;

	memset(w, 0, sizeof *w);
	w->cur_slot = -1;
	{
		int i;
		for (i = 0; i < 15; i++)
			w->ref_slots[i] = -1;
		memset(w->vk_st_before, MED_HEVC_NO_REF, sizeof w->vk_st_before);
		memset(w->vk_st_after, MED_HEVC_NO_REF, sizeof w->vk_st_after);
		memset(w->vk_lt_curr, MED_HEVC_NO_REF, sizeof w->vk_lt_curr);
	}
	memset(&first_sh, 0, sizeof first_sh);

	while (mfmt_h265_annexb_next(au, n, &at, &unit, &ulen)) {
		struct mfmt_bits b;
		struct mfmt_h265_nal_unit nh;
		uint32_t rlen;
		if (ulen < 2u)
			continue;
		memset(&b, 0, sizeof b);
		b.p = au + unit;
		b.bits = 16u;
		if (mfmt_h265_nal_unit(&b, &nh) < 0)
			return -1;
		if (nh.nuh_layer_id != 0u)
			continue; /* base layer only */

		if (nh.nal_unit_type == 32u) {
			struct mfmt_h265_vps vps;
			uint32_t in_len = ulen - 2u;
			if (in_len > MED_HEVC_RBSP_CAP)
				in_len = MED_HEVC_RBSP_CAP;
			rlen = mfmt_h265_nal_unit_unescape(au + unit + 2u, in_len, c->rbsp);
			memset(&b, 0, sizeof b);
			b.p = c->rbsp;
			b.bits = rlen * 8u;
			if (mfmt_h265_vps(&b, &vps) < 0)
				return -1;
			if (vps.vps_video_parameter_set_id < MED_HEVC_MAX_VPS) {
				c->vps[vps.vps_video_parameter_set_id] = vps;
				c->vps_ok[vps.vps_video_parameter_set_id] = 1u;
				c->ps_dirty = 1u;
			}
		} else if (nh.nal_unit_type == 33u) {
			struct mfmt_h265_sps tmp;
			uint32_t in_len = ulen - 2u;
			if (in_len > MED_HEVC_RBSP_CAP)
				in_len = MED_HEVC_RBSP_CAP;
			rlen = mfmt_h265_nal_unit_unescape(au + unit + 2u, in_len, c->rbsp);
			memset(&b, 0, sizeof b);
			b.p = c->rbsp;
			b.bits = rlen * 8u;
			if (mfmt_h265_sps(&b, &tmp) < 0)
				return -1;
			if (med_hevc_sps_supported(&tmp) < 0)
				return MED_HEVC_ERR_UNSUPPORTED;
			if (tmp.sps_seq_parameter_set_id < MED_HEVC_MAX_SPS) {
				uint32_t sid = tmp.sps_seq_parameter_set_id;
				c->sps[sid] = tmp;
				c->sps_ok[sid] = 1u;
				med_hevc_derive_sps_rps(&c->sps[sid], c->sps_rps[sid]);
				c->ps_dirty = 1u;
			}
		} else if (nh.nal_unit_type == 34u) {
			struct mfmt_h265_pps tmp;
			uint32_t in_len = ulen - 2u;
			if (in_len > MED_HEVC_RBSP_CAP)
				in_len = MED_HEVC_RBSP_CAP;
			rlen = mfmt_h265_nal_unit_unescape(au + unit + 2u, in_len, c->rbsp);
			memset(&b, 0, sizeof b);
			b.p = c->rbsp;
			b.bits = rlen * 8u;
			if (mfmt_h265_pps(&b, &tmp) < 0)
				return -1;
			if (tmp.pps_pic_parameter_set_id < MED_HEVC_MAX_PPS) {
				c->pps[tmp.pps_pic_parameter_set_id] = tmp;
				c->pps_ok[tmp.pps_pic_parameter_set_id] = 1u;
				c->ps_dirty = 1u;
			}
		} else if (med_hevc_is_vcl(nh.nal_unit_type)) {
			uint32_t slice_bytes = 3u + ulen;
			if (!have_pic) {
				struct mfmt_h265_slice_header sh;
				uint32_t pps_id, sps_id;
				int64_t ref_ndp = 0;
				uint32_t pay_len = ulen - 2u;
				if (pay_len > MED_HEVC_RBSP_CAP)
					pay_len = MED_HEVC_RBSP_CAP;
				rlen = mfmt_h265_nal_unit_unescape(au + unit + 2u, pay_len, c->rbsp);

				/* Peek first_slice_segment_in_pic_flag, optional no_output_of_prior_pics_flag, pps_id */
				memset(&b, 0, sizeof b);
				b.p = c->rbsp;
				b.bits = rlen * 8u;
				(void)mfmt_u(&b, 1);
				if (med_hevc_is_irap(nh.nal_unit_type))
					(void)mfmt_u(&b, 1);
				pps_id = (uint32_t)mfmt_ue(&b);
				if (b.err || pps_id >= MED_HEVC_MAX_PPS || !c->pps_ok[pps_id])
					return -1;
				pps = &c->pps[pps_id];
				sps_id = pps->pps_seq_parameter_set_id;
				if (sps_id >= MED_HEVC_MAX_SPS || !c->sps_ok[sps_id])
					return -1;
				sps = &c->sps[sps_id];
				if (med_hevc_sps_supported(sps) < 0)
					return MED_HEVC_ERR_UNSUPPORTED;

				if (sps->num_short_term_ref_pic_sets > 0u)
					ref_ndp = sps->st_rps_num_delta_pocs[sps->num_short_term_ref_pic_sets - 1u];

				memset(&b, 0, sizeof b);
				b.p = c->rbsp;
				b.bits = rlen * 8u;
				if (mfmt_h265_slice_header(&b, (int64_t)nh.nal_unit_type,
							   (int64_t)pps->dependent_slice_segments_enabled_flag,
							   (int64_t)pps->output_flag_present_flag,
							   (int64_t)pps->num_extra_slice_header_bits,
							   sps->pic_size_in_ctbs_y,
							   (int64_t)sps->log2_max_pic_order_cnt_lsb_minus4 + 4,
							   (int64_t)sps->num_short_term_ref_pic_sets,
							   (int64_t)sps->long_term_ref_pics_present_flag,
							   (int64_t)sps->num_long_term_ref_pics_sps,
							   (int64_t)sps->sps_temporal_mvp_enabled_flag,
							   ref_ndp, &sh) < 0) {
					/* Retry if inline inter-predicted RPS referenced an earlier SPS RPS */
					if (sh.st_rps_inter_pred && sh.st_rps_delta_idx_minus1 > 0u &&
					    sh.st_rps_delta_idx_minus1 < sps->num_short_term_ref_pic_sets) {
						uint32_t ridx = sps->num_short_term_ref_pic_sets - 1u -
								sh.st_rps_delta_idx_minus1;
						memset(&b, 0, sizeof b);
						b.p = c->rbsp;
						b.bits = rlen * 8u;
						if (mfmt_h265_slice_header(
							    &b, (int64_t)nh.nal_unit_type,
							    (int64_t)pps->dependent_slice_segments_enabled_flag,
							    (int64_t)pps->output_flag_present_flag,
							    (int64_t)pps->num_extra_slice_header_bits,
							    sps->pic_size_in_ctbs_y,
							    (int64_t)sps->log2_max_pic_order_cnt_lsb_minus4 + 4,
							    (int64_t)sps->num_short_term_ref_pic_sets,
							    (int64_t)sps->long_term_ref_pics_present_flag,
							    (int64_t)sps->num_long_term_ref_pics_sps,
							    (int64_t)sps->sps_temporal_mvp_enabled_flag,
							    sps->st_rps_num_delta_pocs[ridx], &sh) < 0)
							return -1;
					} else {
						return -1;
					}
				} else if (sh.st_rps_inter_pred && sh.st_rps_delta_idx_minus1 > 0u &&
					   sh.st_rps_delta_idx_minus1 < sps->num_short_term_ref_pic_sets) {
					uint32_t ridx =
						sps->num_short_term_ref_pic_sets - 1u - sh.st_rps_delta_idx_minus1;
					memset(&b, 0, sizeof b);
					b.p = c->rbsp;
					b.bits = rlen * 8u;
					if (mfmt_h265_slice_header(
						    &b, (int64_t)nh.nal_unit_type,
						    (int64_t)pps->dependent_slice_segments_enabled_flag,
						    (int64_t)pps->output_flag_present_flag,
						    (int64_t)pps->num_extra_slice_header_bits,
						    sps->pic_size_in_ctbs_y,
						    (int64_t)sps->log2_max_pic_order_cnt_lsb_minus4 + 4,
						    (int64_t)sps->num_short_term_ref_pic_sets,
						    (int64_t)sps->long_term_ref_pics_present_flag,
						    (int64_t)sps->num_long_term_ref_pics_sps,
						    (int64_t)sps->sps_temporal_mvp_enabled_flag,
						    sps->st_rps_num_delta_pocs[ridx], &sh) < 0)
						return -1;
				}

				first_sh = sh;
				first_nut = nh.nal_unit_type;
				first_tid = nh.nuh_temporal_id_plus1 - 1u;
				c->active_sps = (int)sps_id;
				c->active_pps = (int)pps_id;
				if (sh.slice_type != 2u)
					all_slices_intra = 0;
				have_pic = 1;
			} else if (sps && pps && all_slices_intra) {
				/* Track IntraPicFlag across all independent VCL slices in the picture. */
				uint32_t pay_len = ulen - 2u;
				int64_t fsf, dep = 0;
				if (pay_len > 64u)
					pay_len = 64u;
				rlen = mfmt_h265_nal_unit_unescape(au + unit + 2u, pay_len, c->rbsp);
				memset(&b, 0, sizeof b);
				b.p = c->rbsp;
				b.bits = rlen * 8u;
				fsf = mfmt_u(&b, 1);
				if (med_hevc_is_irap(nh.nal_unit_type))
					(void)mfmt_u(&b, 1);
				(void)mfmt_ue(&b);
				if (!fsf) {
					if (pps->dependent_slice_segments_enabled_flag)
						dep = mfmt_u(&b, 1);
					if (sps->pic_size_in_ctbs_y > 1)
						(void)mfmt_u(&b, mfmt_ceil_log2(sps->pic_size_in_ctbs_y));
				}
				if (!dep && !b.err) {
					uint32_t eb;
					for (eb = 0; eb < pps->num_extra_slice_header_bits; eb++)
						(void)mfmt_u(&b, 1);
					if (!b.err && mfmt_ue(&b) != 2)
						all_slices_intra = 0;
				}
			}

			if (w->nslices >= MED_HEVC_MAX_SLICES)
				return -1;
			w->slice_src_off[w->nslices] = unit;
			w->slice_src_len[w->nslices] = ulen;
			w->slices[w->nslices].BSNALunitDataLocation = w->bitstream_bytes;
			w->slices[w->nslices].SliceBytesInBuffer = slice_bytes;
			w->slices[w->nslices].wBadSliceChopping = 0;
			w->bitstream_bytes += slice_bytes;
			w->nslices++;
		}
	}

	if (!have_pic || !sps || !pps)
		return 0;

	/* ---- 1. ITU-T H.265 8.3.1: PicOrderCntVal derivation ---- */
	{
		int32_t max_poc_lsb = 1 << (sps->log2_max_pic_order_cnt_lsb_minus4 + 4u);
		int32_t poc_lsb = (int32_t)first_sh.slice_pic_order_cnt_lsb;
		int32_t poc_msb = 0;
		int is_idr = med_hevc_is_idr(first_nut);
		int is_bla = med_hevc_is_bla(first_nut);

		if (is_idr) {
			poc_lsb = 0;
			poc_msb = 0;
			c->epoch++;
		} else if (is_bla) {
			/* ITU-T H.265 8.3.1: BLA resets PicOrderCntMsb = 0 and begins a new CVS/epoch. */
			poc_msb = 0;
			c->epoch++;
		} else {
			/* CRA (nut == 21) is open-GOP: do not bump epoch so RASL/trailing refs remain valid. */
			if ((poc_lsb < c->prev_poc_lsb) && ((c->prev_poc_lsb - poc_lsb) >= (max_poc_lsb / 2)))
				poc_msb = c->prev_poc_msb + max_poc_lsb;
			else if ((poc_lsb > c->prev_poc_lsb) && ((poc_lsb - c->prev_poc_lsb) > (max_poc_lsb / 2)))
				poc_msb = c->prev_poc_msb - max_poc_lsb;
			else
				poc_msb = c->prev_poc_msb;
		}
		w->poc = poc_msb + poc_lsb;
		if (first_tid == 0u && !med_hevc_is_slnr(first_nut) && !(first_nut >= 6u && first_nut <= 9u)) {
			c->prev_poc_msb = poc_msb;
			c->prev_poc_lsb = poc_lsb;
		}
	}

	/* ---- 2. ITU-T H.265 8.3.2: RPS & 16-slot DPB marking ---- */
	{
		struct med_hevc_st_rps active_rps;
		uint8_t keep_ref[MED_HEVC_SLOTS];
		int32_t st_before_slot[8], st_after_slot[8], lt_curr_slot[8];
		int n_st_before = 0, n_st_after = 0, n_lt_curr = 0;
		int i;
		uint8_t num_delta_pocs_ref = 0;

		memset(&active_rps, 0, sizeof active_rps);
		memset(keep_ref, 0, sizeof keep_ref);
		for (i = 0; i < 8; i++)
			st_before_slot[i] = st_after_slot[i] = lt_curr_slot[i] = -1;

		if (!med_hevc_is_idr(first_nut)) {
			if (first_sh.short_term_ref_pic_set_sps_flag) {
				uint32_t ridx = first_sh.short_term_ref_pic_set_idx;
				if (ridx < sps->num_short_term_ref_pic_sets && ridx < 64u) {
					active_rps = c->sps_rps[c->active_sps][ridx];
					num_delta_pocs_ref = (uint8_t)sps->st_rps_num_delta_pocs[ridx];
				}
			} else if (first_sh.st_rps_inter_pred && sps->num_short_term_ref_pic_sets > 0u) {
				uint32_t ridx = sps->num_short_term_ref_pic_sets - 1u;
				if (first_sh.st_rps_delta_idx_minus1 <= ridx)
					ridx -= first_sh.st_rps_delta_idx_minus1;
				med_hevc_derive_st_rps_inter(&c->sps_rps[c->active_sps][ridx],
							     first_sh.st_rps_delta_rps_sign,
							     first_sh.st_rps_abs_delta_rps_minus1,
							     first_sh.st_rps_used_by_curr, first_sh.st_rps_use_delta,
							     &active_rps);
				num_delta_pocs_ref = (uint8_t)sps->st_rps_num_delta_pocs[ridx];
			} else {
				uint32_t j;
				int32_t prev = 0;
				active_rps.num_neg = (uint8_t)first_sh.st_rps_num_neg;
				active_rps.num_pos = (uint8_t)first_sh.st_rps_num_pos;
				for (j = 0; j < first_sh.st_rps_num_neg && j < 16u; j++) {
					prev -= (int32_t)first_sh.st_rps_delta_poc_s0_minus1[j] + 1;
					active_rps.delta_poc_s0[j] = prev;
					active_rps.used_s0[j] = (uint8_t)first_sh.st_rps_used_s0[j];
				}
				prev = 0;
				for (j = 0; j < first_sh.st_rps_num_pos && j < 16u; j++) {
					prev += (int32_t)first_sh.st_rps_delta_poc_s1_minus1[j] + 1;
					active_rps.delta_poc_s1[j] = prev;
					active_rps.used_s1[j] = (uint8_t)first_sh.st_rps_used_s1[j];
				}
			}

			/* Match Short-Term S0 (Before) */
			for (i = 0; i < (int)active_rps.num_neg; i++) {
				int32_t rpoc = w->poc + active_rps.delta_poc_s0[i];
				int sl = med_hevc_find_poc_slot(c, rpoc, c->epoch);
				if (sl >= 0) {
					keep_ref[sl] = 1u;
					if (active_rps.used_s0[i] && n_st_before < 8)
						st_before_slot[n_st_before++] = sl;
				}
			}
			/* Match Short-Term S1 (After) */
			for (i = 0; i < (int)active_rps.num_pos; i++) {
				int32_t rpoc = w->poc + active_rps.delta_poc_s1[i];
				int sl = med_hevc_find_poc_slot(c, rpoc, c->epoch);
				if (sl >= 0) {
					keep_ref[sl] = 1u;
					if (active_rps.used_s1[i] && n_st_after < 8)
						st_after_slot[n_st_after++] = sl;
				}
			}
			/* Match Long-Term references */
			if (sps->long_term_ref_pics_present_flag) {
				uint32_t nlt = first_sh.num_long_term_sps + first_sh.num_long_term_pics;
				int64_t max_poc_lsb = (int64_t)1 << (sps->log2_max_pic_order_cnt_lsb_minus4 + 4u);
				int64_t delta_msb = 0;
				uint32_t j;
				for (j = 0; j < nlt && j < 16u; j++) {
					int32_t lsb;
					uint8_t used;
					int sl;
					if (j < first_sh.num_long_term_sps) {
						uint32_t lidx = first_sh.lt_idx_sps[j];
						if (lidx >= 32u)
							lidx = 0u;
						lsb = (int32_t)sps->lt_ref_pic_poc_lsb_sps[lidx];
						used = (uint8_t)sps->used_by_curr_pic_lt_sps_flag[lidx];
					} else {
						lsb = (int32_t)first_sh.poc_lsb_lt[j];
						used = (uint8_t)first_sh.used_by_curr_pic_lt_flag[j];
					}
					if (j == 0u || j == first_sh.num_long_term_sps)
						delta_msb = 0;
					if (first_sh.delta_poc_msb_present_flag[j]) {
						int64_t dcyc = (int64_t)first_sh.delta_poc_msb_cycle_lt[j];
						int64_t rpoc64;
						if (dcyc > (INT64_MAX / max_poc_lsb) - delta_msb)
							return -1;
						delta_msb += dcyc;
						rpoc64 = (int64_t)w->poc - delta_msb * max_poc_lsb -
							 ((int64_t)w->poc & (max_poc_lsb - 1)) + (int64_t)lsb;
						if (rpoc64 < INT32_MIN || rpoc64 > INT32_MAX)
							return -1;
						sl = med_hevc_find_poc_slot(c, (int32_t)rpoc64, c->epoch);
					} else {
						sl = med_hevc_find_poc_lsb_slot(c, lsb, (int32_t)(max_poc_lsb - 1),
										c->epoch);
					}
					if (sl >= 0) {
						keep_ref[sl] = 2u;
						if (used && n_lt_curr < 8)
							lt_curr_slot[n_lt_curr++] = sl;
					}
				}
			}
		}

		/* Mark DPB slots not in current RPS as unused for reference */
		for (i = 0; i < MED_HEVC_SLOTS; i++) {
			if (c->slots[i].used) {
				c->slots[i].ref = keep_ref[i];
				if (!c->slots[i].ref && !c->slots[i].output_needed)
					c->slots[i].used = 0;
			}
		}

		/* Allocate slot for current reconstructed picture */
		if (sps->width <= 0 || sps->height <= 0)
			return -1;
		w->cur_slot = med_hevc_alloc_slot(c, c->max_slots);
		if (w->cur_slot < 0)
			return -1;
		w->coded_w = sps->pic_width_in_luma_samples;
		w->coded_h = sps->pic_height_in_luma_samples;
		w->disp_w = (uint32_t)sps->width;
		w->disp_h = (uint32_t)sps->height;
		w->crop_x = (uint32_t)sps->crop_x;
		w->crop_y = (uint32_t)sps->crop_y;
		w->is_irap = (uint8_t)med_hevc_is_irap(first_nut);
		w->is_idr = (uint8_t)med_hevc_is_idr(first_nut);
		w->is_reference = (uint8_t)(!med_hevc_is_slnr(first_nut));
		w->st_rps_sps_flag = (uint8_t)first_sh.short_term_ref_pic_set_sps_flag;
		w->vps_id = (uint8_t)sps->sps_video_parameter_set_id;
		w->sps_id = (uint8_t)c->active_sps;
		w->pps_id = (uint8_t)c->active_pps;
		w->nal_unit_type = (uint8_t)first_nut;
		w->slice_type = (uint8_t)first_sh.slice_type;

		{
			struct med_hevc_slot *cs = &c->slots[w->cur_slot];
			cs->used = 1u;
			cs->ref = 1u; /* newly decoded picture is short-term reference until next RPS drops it */
			cs->output_needed = (uint8_t)(pps->output_flag_present_flag ? first_sh.pic_output_flag : 1u);
			cs->poc = w->poc;
			cs->epoch = c->epoch;
			cs->width = w->disp_w;
			cs->height = w->disp_h;
			cs->crop_x = w->crop_x;
			cs->crop_y = w->crop_y;
			cs->coded_w = w->coded_w;
			cs->coded_h = w->coded_h;
			cs->range = (uint8_t)(sps->vui_parameters_present_flag && sps->video_signal_type_present_flag
						      ? (sps->video_full_range_flag ? 2u : 1u)
						      : 1u);
			cs->matrix = 0u;
			if (sps->vui_parameters_present_flag && sps->colour_description_present_flag) {
				if (sps->matrix_coeffs == 1u)
					cs->matrix = 2u; /* BT.709 */
				else if (sps->matrix_coeffs == 9u || sps->matrix_coeffs == 10u)
					cs->matrix = 3u; /* BT.2020 */
				else if (sps->matrix_coeffs == 5u || sps->matrix_coeffs == 6u)
					cs->matrix = 1u; /* BT.601 */
			}
			cs->pts = c->pkt_seq++;
		}

		/* ---- 3. Pack DXVA_PicParams_HEVC & Vulkan direct RPS indices ---- */
		{
			struct med_hevc_dxva_pic_params *pp = &w->pp;
			uint32_t min_cb = 1u << (sps->log2_min_luma_coding_block_size_minus3 + 3u);
			uint32_t tl = sps->sps_max_sub_layers_minus1 <= 6u ? sps->sps_max_sub_layers_minus1 : 6u;
			int nref = 0, slot_to_rpl[MED_HEVC_SLOTS];

			memset(pp, 0, sizeof *pp);
			for (i = 0; i < MED_HEVC_SLOTS; i++)
				slot_to_rpl[i] = -1;

			pp->PicWidthInMinCbsY = (uint16_t)(sps->pic_width_in_luma_samples / min_cb);
			pp->PicHeightInMinCbsY = (uint16_t)(sps->pic_height_in_luma_samples / min_cb);
			pp->wFormatAndSequenceInfoFlags = (uint16_t)(
				(sps->chroma_format_idc & 3u) |
				((sps->separate_colour_plane_flag & 1u) << 2) |
				((sps->bit_depth_luma_minus8 & 7u) << 3) |
				((sps->bit_depth_chroma_minus8 & 7u) << 6) |
				((sps->log2_max_pic_order_cnt_lsb_minus4 & 15u) << 9) |
				((sps->sps_max_num_reorder_pics[tl] == 0u ? 1u : 0u) << 13));
			pp->CurrPic.bPicEntry = (uint8_t)(w->cur_slot & 0x7F);
			pp->sps_max_dec_pic_buffering_minus1 = (uint8_t)sps->sps_max_dec_pic_buffering_minus1[tl];
			pp->log2_min_luma_coding_block_size_minus3 = (uint8_t)sps->log2_min_luma_coding_block_size_minus3;
			pp->log2_diff_max_min_luma_coding_block_size =
				(uint8_t)sps->log2_diff_max_min_luma_coding_block_size;
			pp->log2_min_transform_block_size_minus2 =
				(uint8_t)sps->log2_min_luma_transform_block_size_minus2;
			pp->log2_diff_max_min_transform_block_size =
				(uint8_t)sps->log2_diff_max_min_luma_transform_block_size;
			pp->max_transform_hierarchy_depth_inter = (uint8_t)sps->max_transform_hierarchy_depth_inter;
			pp->max_transform_hierarchy_depth_intra = (uint8_t)sps->max_transform_hierarchy_depth_intra;
			pp->num_short_term_ref_pic_sets = (uint8_t)sps->num_short_term_ref_pic_sets;
			pp->num_long_term_ref_pics_sps = (uint8_t)sps->num_long_term_ref_pics_sps;
			pp->num_ref_idx_l0_default_active_minus1 = (uint8_t)pps->num_ref_idx_l0_default_active_minus1;
			pp->num_ref_idx_l1_default_active_minus1 = (uint8_t)pps->num_ref_idx_l1_default_active_minus1;
			pp->init_qp_minus26 = (int8_t)pps->init_qp_minus26;
			pp->ucNumDeltaPocsOfRefRpsIdx = num_delta_pocs_ref;
			pp->wNumBitsForShortTermRPSInSlice =
				(uint16_t)(!first_sh.short_term_ref_pic_set_sps_flag
						   ? (first_sh.st_rps_bit_end - first_sh.st_rps_bit_start)
						   : 0);

			pp->dwCodingParamToolFlags =
				(sps->scaling_list_enabled_flag & 1u) |
				((sps->amp_enabled_flag & 1u) << 1) |
				((sps->sample_adaptive_offset_enabled_flag & 1u) << 2) |
				((sps->pcm_enabled_flag & 1u) << 3) |
				((sps->pcm_sample_bit_depth_luma_minus1 & 15u) << 4) |
				((sps->pcm_sample_bit_depth_chroma_minus1 & 15u) << 8) |
				((sps->log2_min_pcm_luma_coding_block_size_minus3 & 3u) << 12) |
				((sps->log2_diff_max_min_pcm_luma_coding_block_size & 3u) << 14) |
				((sps->pcm_loop_filter_disabled_flag & 1u) << 16) |
				((sps->long_term_ref_pics_present_flag & 1u) << 17) |
				((sps->sps_temporal_mvp_enabled_flag & 1u) << 18) |
				((sps->strong_intra_smoothing_enabled_flag & 1u) << 19) |
				((pps->dependent_slice_segments_enabled_flag & 1u) << 20) |
				((pps->output_flag_present_flag & 1u) << 21) |
				((pps->num_extra_slice_header_bits & 7u) << 22) |
				((pps->sign_data_hiding_enabled_flag & 1u) << 25) |
				((pps->cabac_init_present_flag & 1u) << 26);

			pp->dwCodingSettingPicturePropertyFlags =
				(pps->constrained_intra_pred_flag & 1u) |
				((pps->transform_skip_enabled_flag & 1u) << 1) |
				((pps->cu_qp_delta_enabled_flag & 1u) << 2) |
				((pps->pps_slice_chroma_qp_offsets_present_flag & 1u) << 3) |
				((pps->weighted_pred_flag & 1u) << 4) |
				((pps->weighted_bipred_flag & 1u) << 5) |
				((pps->transquant_bypass_enabled_flag & 1u) << 6) |
				((pps->tiles_enabled_flag & 1u) << 7) |
				((pps->entropy_coding_sync_enabled_flag & 1u) << 8) |
				((pps->uniform_spacing_flag & 1u) << 9) |
				((pps->loop_filter_across_tiles_enabled_flag & 1u) << 10) |
				((pps->pps_loop_filter_across_slices_enabled_flag & 1u) << 11) |
				((pps->deblocking_filter_override_enabled_flag & 1u) << 12) |
				((pps->pps_deblocking_filter_disabled_flag & 1u) << 13) |
				((pps->lists_modification_present_flag & 1u) << 14) |
				((pps->slice_segment_header_extension_present_flag & 1u) << 15) |
				((w->is_irap & 1u) << 16) |
				((w->is_idr & 1u) << 17) |
				((all_slices_intra ? 1u : 0u) << 18);

			pp->pps_cb_qp_offset = (int8_t)pps->pps_cb_qp_offset;
			pp->pps_cr_qp_offset = (int8_t)pps->pps_cr_qp_offset;
			pp->num_tile_columns_minus1 = (uint8_t)pps->num_tile_columns_minus1;
			pp->num_tile_rows_minus1 = (uint8_t)pps->num_tile_rows_minus1;
			for (i = 0; i < 19; i++)
				pp->column_width_minus1[i] = (uint16_t)pps->column_width_minus1[i];
			for (i = 0; i < 21; i++)
				pp->row_height_minus1[i] = (uint16_t)pps->row_height_minus1[i];
			pp->diff_cu_qp_delta_depth = (uint8_t)pps->diff_cu_qp_delta_depth;
			pp->pps_beta_offset_div2 = (int8_t)pps->pps_beta_offset_div2;
			pp->pps_tc_offset_div2 = (int8_t)pps->pps_tc_offset_div2;
			pp->log2_parallel_merge_level_minus2 = (uint8_t)pps->log2_parallel_merge_level_minus2;
			pp->CurrPicOrderCntVal = w->poc;

			/* Populate RefPicList[15] with active reference slots */
			for (i = 0; i < 15; i++) {
				pp->RefPicList[i].bPicEntry = MED_HEVC_NO_REF;
				pp->PicOrderCntValList[i] = 0;
			}
			for (i = 0; i < MED_HEVC_SLOTS && nref < 15; i++) {
				if (i == w->cur_slot || !keep_ref[i])
					continue;
				slot_to_rpl[i] = nref;
				w->ref_slots[nref] = i;
				w->ref_is_lt[nref] = (uint8_t)(keep_ref[i] == 2u ? 1u : 0u);
				pp->RefPicList[nref].bPicEntry =
					(uint8_t)((i & 0x7F) | (keep_ref[i] == 2u ? 0x80u : 0u));
				pp->PicOrderCntValList[nref] = c->slots[i].poc;
				nref++;
			}

			memset(pp->RefPicSetStCurrBefore, MED_HEVC_NO_REF, 8);
			memset(pp->RefPicSetStCurrAfter, MED_HEVC_NO_REF, 8);
			memset(pp->RefPicSetLtCurr, MED_HEVC_NO_REF, 8);
			for (i = 0; i < n_st_before; i++) {
				int sl = st_before_slot[i];
				if (sl >= 0 && slot_to_rpl[sl] >= 0) {
					pp->RefPicSetStCurrBefore[i] = (uint8_t)slot_to_rpl[sl];
					w->vk_st_before[i] = (uint8_t)sl;
				}
			}
			for (i = 0; i < n_st_after; i++) {
				int sl = st_after_slot[i];
				if (sl >= 0 && slot_to_rpl[sl] >= 0) {
					pp->RefPicSetStCurrAfter[i] = (uint8_t)slot_to_rpl[sl];
					w->vk_st_after[i] = (uint8_t)sl;
				}
			}
			for (i = 0; i < n_lt_curr; i++) {
				int sl = lt_curr_slot[i];
				if (sl >= 0 && slot_to_rpl[sl] >= 0) {
					pp->RefPicSetLtCurr[i] = (uint8_t)slot_to_rpl[sl];
					w->vk_lt_curr[i] = (uint8_t)sl;
				}
			}

			pp->StatusReportFeedbackNumber = c->feedback_num++;
			if (c->feedback_num == 0u)
				c->feedback_num = 1u;

			w->has_qmatrix = (uint8_t)(sps->scaling_list_enabled_flag ? 1u : 0u);
			if (w->has_qmatrix)
				med_hevc_derive_scaling(sps, pps, &w->qm);
		}
	}

	return 1;
}

#endif /* CTIL_MED_HEVC_H */
