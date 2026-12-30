/* med_vp8.h - Pure-C99 VP8 (RFC 6386) uncompressed + boolean-coded frame header parser,
 * 4-slot DPB, and DXVA2/D3D12Video packer (DXVA_PicParams_VP8 + DXVA_Slice_VPx_Short).
 * Zero FFmpeg, zero OS headers.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef CTIL_MED_VP8_H
#define CTIL_MED_VP8_H

#include <stdint.h>
#include <string.h>

enum {
	MED_VP8_SLOTS = 5, /* last, golden, altref, pinned output, current */
	MED_VP8_NONE = 0x7Fu
};

/* ---- Packed DXVA2 / D3D12Video VP8 ABI structs (match <dxva.h> byte-for-byte) */

#pragma pack(push, 1)

struct med_vp8_seg {
	uint8_t wSegmentFlags;
	int8_t segment_feature_data[2][4];
	uint8_t mb_segment_tree_probs[3];
};

struct med_vp8_pic_params {
	uint32_t first_part_size;
	uint32_t width;
	uint32_t height;
	uint8_t CurrPic;
	uint8_t wFrameTagFlags;
	struct med_vp8_seg stVP8Segments;
	uint8_t filter_type;
	uint8_t filter_level;
	uint8_t sharpness_level;
	uint8_t mode_ref_lf_delta_enabled;
	uint8_t mode_ref_lf_delta_update;
	int8_t ref_lf_deltas[4];
	int8_t mode_lf_deltas[4];
	uint8_t log2_nbr_of_dct_partitions;
	uint8_t base_qindex;
	int8_t y1dc_delta_q;
	int8_t y2dc_delta_q;
	int8_t y2ac_delta_q;
	int8_t uvdc_delta_q;
	int8_t uvac_delta_q;
	uint8_t alt_fb_idx;
	uint8_t gld_fb_idx;
	uint8_t lst_fb_idx;
	uint8_t ref_frame_sign_bias_golden;
	uint8_t ref_frame_sign_bias_altref;
	uint8_t refresh_entropy_probs;
	uint8_t vp8_coef_update_probs[4][8][3][11];
	uint8_t mb_no_coeff_skip;
	uint8_t prob_skip_false;
	uint8_t prob_intra;
	uint8_t prob_last;
	uint8_t prob_golden;
	uint8_t intra_16x16_prob[4];
	uint8_t intra_chroma_prob[3];
	uint8_t vp8_mv_update_probs[2][19];
	uint16_t ReservedBits1;
	uint16_t ReservedBits2;
	uint16_t ReservedBits3;
	uint32_t StatusReportFeedbackNumber;
};

struct med_vp8_slice_short {
	uint32_t BSNALunitDataLocation;
	uint32_t SliceBytesInBuffer;
	uint16_t wBadSliceChopping;
};

#pragma pack(pop)

/* ---- RFC 6386 Section 7.3 Boolean decoder */

struct med_vp8_bool {
	const uint8_t *buf;
	uint32_t pos;
	uint32_t end;
	uint32_t range;
	uint32_t value;
	int bit_count;
	int err;
};

static inline void med_vp8_bool_init(struct med_vp8_bool *bd, const uint8_t *buf, uint32_t len)
{
	bd->buf = buf;
	bd->pos = 0;
	bd->end = len;
	bd->range = 255u;
	bd->value = 0;
	bd->bit_count = 0;
	bd->err = 0;
	if (len < 2u) {
		bd->err = 1;
		return;
	}
	bd->value = ((uint32_t)buf[0] << 8) | (uint32_t)buf[1];
	bd->pos = 2u;
}

static inline uint32_t med_vp8_bool_bit(struct med_vp8_bool *bd, uint8_t prob)
{
	uint32_t split = 1u + (((bd->range - 1u) * (uint32_t)prob) >> 8);
	uint32_t bigsplit = split << 8;
	uint32_t bit = 0;
	if (bd->err)
		return 0;
	if (bd->value >= bigsplit) {
		bit = 1u;
		bd->range -= split;
		bd->value -= bigsplit;
	} else {
		bd->range = split;
	}
	while (bd->range < 128u) {
		bd->range <<= 1;
		bd->value <<= 1;
		bd->bit_count++;
		if (bd->bit_count == 8) {
			bd->bit_count = 0;
			if (bd->pos < bd->end)
				bd->value |= bd->buf[bd->pos++];
			else
				bd->err = 1;
		}
	}
	return bit;
}

static inline uint32_t med_vp8_bool_lit(struct med_vp8_bool *bd, int bits)
{
	uint32_t v = 0;
	while (bits-- > 0)
		v = (v << 1) | med_vp8_bool_bit(bd, 128u);
	return v;
}

static inline int32_t med_vp8_bool_signed(struct med_vp8_bool *bd, int bits)
{
	int32_t v = (int32_t)med_vp8_bool_lit(bd, bits);
	return med_vp8_bool_bit(bd, 128u) ? -v : v;
}

/* RFC 6386 Section 13.4 default coefficient probabilities (4 block types x 8 bands x 3 ctx x 11 tokens = 1056 bytes). */
static const uint8_t med_vp8_coef_def[1056] = {
	128,128,128,128,128,128,128,128,128,128,128, 128,128,128,128,128,128,128,128,128,128,128,
	128,128,128,128,128,128,128,128,128,128,128, 253,136,254,255,228,219,128,128,128,128,128,
	189,129,242,255,227,213,255,219,128,128,128, 106,126,227,252,214,209,255,255,128,128,128,
	  1, 98,248,255,236,226,255,255,128,128,128, 181,133,238,254,221,234,255,154,128,128,128,
	 78,134,202,247,198,180,255,219,128,128,128,   1,185,249,255,243,255,128,128,128,128,128,
	184,150,247,255,236,224,128,128,128,128,128,  77,110,216,255,236,230,128,128,128,128,128,
	  1,101,251,255,241,255,128,128,128,128,128, 170,139,241,252,236,209,255,255,128,128,128,
	 37,116,196,243,228,255,255,255,128,128,128,   1,204,254,255,245,255,128,128,128,128,128,
	207,160,250,255,238,128,128,128,128,128,128, 102,103,231,255,211,171,128,128,128,128,128,
	  1,152,252,255,240,255,128,128,128,128,128, 177,135,243,255,234,225,128,128,128,128,128,
	 80,129,211,255,194,224,128,128,128,128,128,   1,  1,255,128,128,128,128,128,128,128,128,
	246,  1,255,128,128,128,128,128,128,128,128, 255,128,128,128,128,128,128,128,128,128,128,
	198, 35,237,223,193,187,162,160,145,155, 62, 131, 45,198,221,172,176,220,157,252,221,  1,
	 68, 47,146,208,149,167,221,162,255,223,128,   1,149,241,255,221,224,255,255,128,128,128,
	184,141,234,253,222,220,255,199,128,128,128,  81, 99,181,242,176,190,249,202,255,255,128,
	  1,129,232,253,214,197,242,196,255,255,128,  99,121,210,250,201,198,255,202,128,128,128,
	 23, 91,163,242,170,187,247,210,255,255,128,   1,200,246,255,234,255,128,128,128,128,128,
	109,178,241,255,231,245,255,255,128,128,128,  44,130,201,253,205,192,255,255,128,128,128,
	  1,132,239,251,219,209,255,165,128,128,128,  94,136,225,251,218,190,255,255,128,128,128,
	 22,100,174,245,186,161,255,199,128,128,128,   1,182,249,255,232,235,128,128,128,128,128,
	124,143,241,255,227,234,128,128,128,128,128,  35, 77,181,251,193,211,255,205,128,128,128,
	  1,157,247,255,236,231,255,255,128,128,128, 121,141,235,255,225,227,255,255,128,128,128,
	 45, 99,188,251,195,217,255,224,128,128,128,   1,  1,251,255,213,255,128,128,128,128,128,
	203,  1,248,255,255,128,128,128,128,128,128, 137,  1,177,255,224,255,128,128,128,128,128,
	253,  9,248,251,207,208,255,192,128,128,128, 175, 13,224,243,193,185,249,198,255,255,128,
	 73, 17,171,221,161,179,236,167,255,234,128,   1, 95,247,253,212,183,255,255,128,128,128,
	239, 90,244,250,211,209,255,255,128,128,128, 155, 77,195,248,188,195,255,255,128,128,128,
	  1, 24,239,251,218,219,255,205,128,128,128, 201, 51,219,255,196,186,128,128,128,128,128,
	 69, 46,190,239,201,218,255,228,128,128,128,   1,191,251,255,255,128,128,128,128,128,128,
	223,165,249,255,213,255,128,128,128,128,128, 141,124,248,255,255,128,128,128,128,128,128,
	  1, 16,248,255,255,128,128,128,128,128,128, 190, 36,230,255,236,255,128,128,128,128,128,
	149,  1,255,128,128,128,128,128,128,128,128,   1,226,255,128,128,128,128,128,128,128,128,
	247,192,255,128,128,128,128,128,128,128,128, 240,128,255,128,128,128,128,128,128,128,128,
	  1,134,252,255,255,128,128,128,128,128,128, 213, 62,250,255,255,128,128,128,128,128,128,
	 55, 93,255,128,128,128,128,128,128,128,128, 128,128,128,128,128,128,128,128,128,128,128,
	128,128,128,128,128,128,128,128,128,128,128, 128,128,128,128,128,128,128,128,128,128,128,
	202, 24,213,235,186,191,220,160,240,175,255, 126, 38,182,232,169,184,228,174,255,187,128,
	 61, 46,138,219,151,178,240,170,255,216,128,   1,112,230,250,199,191,247,159,255,255,128,
	166,109,228,252,211,215,255,174,128,128,128,  39, 77,162,232,172,180,245,178,255,255,128,
	  1, 52,220,246,198,199,249,220,255,255,128, 124, 74,191,243,183,193,250,221,255,255,128,
	 24, 71,130,219,154,170,243,182,255,255,128,   1,182,225,249,219,240,255,224,128,128,128,
	149,150,226,252,216,205,255,171,128,128,128,  28,108,170,242,183,194,254,223,255,255,128,
	  1, 81,230,252,204,203,255,192,128,128,128, 123,102,209,247,188,196,255,233,128,128,128,
	 20, 95,153,243,164,173,255,203,128,128,128,   1,222,248,255,216,213,128,128,128,128,128,
	168,175,246,252,235,205,255,255,128,128,128,  47,116,215,255,211,212,255,255,128,128,128,
	  1,121,236,253,212,214,255,255,128,128,128, 141, 84,213,252,201,202,255,219,128,128,128,
	 42, 80,160,240,162,185,255,205,128,128,128,   1,  1,255,128,128,128,128,128,128,128,128,
	244,  1,255,128,128,128,128,128,128,128,128, 238,  1,255,128,128,128,128,128,128,128,128
};

static inline void med_vp8_default_coef_probs(uint8_t probs[4][8][3][11])
{
	memcpy(probs, med_vp8_coef_def, sizeof med_vp8_coef_def);
}

static inline void med_vp8_default_mv_probs(uint8_t mv[2][19])
{
	static const uint8_t def[2][19] = {
		{162, 128, 225, 146, 172, 147, 214, 39, 156, 128, 129, 132, 75, 145, 178, 206, 239, 254, 254},
		{164, 128, 204, 170, 119, 235, 140, 230, 228, 128, 130, 130, 74, 148, 180, 203, 236, 254, 254}
	};
	memcpy(mv, def, sizeof def);
}

/* RFC 6386 Section 13.4 coefficient update probabilities */
static const uint8_t med_vp8_coef_upd[4][8][3][11] = {
	{
		{{255,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}},
		{{176,246,255,255,255,255,255,255,255,255,255},{223,241,252,255,255,255,255,255,255,255,255},{249,253,253,255,255,255,255,255,255,255,255}},
		{{255,244,252,255,255,255,255,255,255,255,255},{234,254,254,255,255,255,255,255,255,255,255},{253,255,255,255,255,255,255,255,255,255,255}},
		{{255,246,254,255,255,255,255,255,255,255,255},{239,253,254,255,255,255,255,255,255,255,255},{254,255,254,255,255,255,255,255,255,255,255}},
		{{255,248,254,255,255,255,255,255,255,255,255},{251,255,254,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}},
		{{255,253,254,255,255,255,255,255,255,255,255},{251,254,254,255,255,255,255,255,255,255,255},{254,255,254,255,255,255,255,255,255,255,255}},
		{{255,254,253,255,254,255,255,255,255,255,255},{250,255,254,255,254,255,255,255,255,255,255},{254,255,255,255,255,255,255,255,255,255,255}},
		{{255,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}}
	},
	{
		{{217,255,255,255,255,255,255,255,255,255,255},{225,252,241,253,255,255,254,255,255,255,255},{234,250,241,250,253,255,253,254,255,255,255}},
		{{255,254,255,255,255,255,255,255,255,255,255},{223,254,254,255,255,255,255,255,255,255,255},{238,253,254,254,255,255,255,255,255,255,255}},
		{{255,248,254,255,255,255,255,255,255,255,255},{249,254,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}},
		{{255,253,255,255,255,255,255,255,255,255,255},{247,254,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}},
		{{255,253,254,255,255,255,255,255,255,255,255},{252,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}},
		{{255,254,254,255,255,255,255,255,255,255,255},{253,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}},
		{{255,254,253,255,255,255,255,255,255,255,255},{250,255,255,255,255,255,255,255,255,255,255},{254,255,255,255,255,255,255,255,255,255,255}},
		{{255,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}}
	},
	{
		{{186,251,250,255,255,255,255,255,255,255,255},{234,251,244,254,255,255,255,255,255,255,255},{251,251,243,253,254,255,254,255,255,255,255}},
		{{255,253,254,255,255,255,255,255,255,255,255},{236,253,254,255,255,255,255,255,255,255,255},{251,253,253,254,254,255,255,255,255,255,255}},
		{{255,254,254,255,255,255,255,255,255,255,255},{254,254,254,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}},
		{{255,254,255,255,255,255,255,255,255,255,255},{254,254,255,255,255,255,255,255,255,255,255},{254,255,255,255,255,255,255,255,255,255,255}},
		{{255,255,255,255,255,255,255,255,255,255,255},{254,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}},
		{{255,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}},
		{{255,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}},
		{{255,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}}
	},
	{
		{{248,255,255,255,255,255,255,255,255,255,255},{250,254,252,254,255,255,255,255,255,255,255},{248,254,249,253,255,255,255,255,255,255,255}},
		{{255,253,253,255,255,255,255,255,255,255,255},{246,253,253,255,255,255,255,255,255,255,255},{252,254,251,254,254,255,255,255,255,255,255}},
		{{255,254,252,255,255,255,255,255,255,255,255},{248,254,253,255,255,255,255,255,255,255,255},{253,255,254,254,255,255,255,255,255,255,255}},
		{{255,251,254,255,255,255,255,255,255,255,255},{245,251,254,255,255,255,255,255,255,255,255},{253,253,254,255,255,255,255,255,255,255,255}},
		{{255,251,253,255,255,255,255,255,255,255,255},{252,253,254,255,255,255,255,255,255,255,255},{255,254,255,255,255,255,255,255,255,255,255}},
		{{255,252,255,255,255,255,255,255,255,255,255},{249,255,254,255,255,255,255,255,255,255,255},{255,255,254,255,255,255,255,255,255,255,255}},
		{{255,255,253,255,255,255,255,255,255,255,255},{250,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}},
		{{255,255,255,255,255,255,255,255,255,255,255},{254,255,255,255,255,255,255,255,255,255,255},{255,255,255,255,255,255,255,255,255,255,255}}
	}
};

static const uint8_t med_vp8_mv_upd[2][19] = {
	{237, 246, 253, 253, 254, 254, 254, 254, 254, 254, 254, 254, 254, 254, 250, 250, 252, 254, 254},
	{231, 243, 245, 253, 254, 254, 254, 254, 254, 254, 254, 254, 254, 254, 251, 251, 254, 254, 254}
};

struct med_vp8_ctx {
	uint32_t width;
	uint32_t height;
	uint8_t last_slot;
	uint8_t golden_slot;
	uint8_t altref_slot;
	int pinned_slot;
	int cur_slot;
	int show_frame;
	struct med_vp8_seg seg;
	int8_t ref_lf_deltas[4];
	int8_t mode_lf_deltas[4];
	uint8_t coef_probs[4][8][3][11];
	uint8_t mv_probs[2][19];
	uint8_t intra_16x16_prob[4];
	uint8_t intra_chroma_prob[3];
	uint32_t status_seq;
	int64_t next_pts;
	struct med_vp8_pic_params pp;
	struct med_vp8_slice_short slice;
};

static inline void med_vp8_init(struct med_vp8_ctx *c)
{
	static const uint8_t def_y[4] = {112, 86, 140, 37};
	static const uint8_t def_uv[3] = {162, 101, 204};
	memset(c, 0, sizeof *c);
	c->last_slot = MED_VP8_NONE;
	c->golden_slot = MED_VP8_NONE;
	c->altref_slot = MED_VP8_NONE;
	c->pinned_slot = -1;
	c->cur_slot = -1;
	med_vp8_default_coef_probs(c->coef_probs);
	med_vp8_default_mv_probs(c->mv_probs);
	memcpy(c->intra_16x16_prob, def_y, 4);
	memcpy(c->intra_chroma_prob, def_uv, 3);
}

static inline int med_vp8_alloc_slot(const struct med_vp8_ctx *c)
{
	int i;
	for (i = 0; i < MED_VP8_SLOTS; i++) {
		if (i != c->pinned_slot &&
		    (uint8_t)i != c->last_slot && (uint8_t)i != c->golden_slot && (uint8_t)i != c->altref_slot)
			return i;
	}
	return -1;
}

static inline int med_vp8_parse_frame(struct med_vp8_ctx *c, const uint8_t *buf, uint32_t len)
{
	struct med_vp8_bool bd;
	struct med_vp8_pic_params pp;
	struct med_vp8_seg tmp_seg;
	int8_t tmp_ref_lf[4], tmp_mode_lf[4];
	uint8_t tmp_coef[4][8][3][11];
	uint8_t tmp_mv[2][19];
	uint8_t tmp_y[4], tmp_uv[3];
	uint32_t tmp_w, tmp_h;
	uint32_t tag, frame_type, version, show_frame, first_part_size, hdr_off;
	uint32_t refresh_golden = 1, refresh_alt = 1, copy_golden = 0, copy_alt = 0, refresh_last = 1;
	uint32_t clamp_type = 0;
	int cur_slot;
	int i, j, k, l;

	if (!buf || len < 3u)
		return -1;
	tag = (uint32_t)buf[0] | ((uint32_t)buf[1] << 8) | ((uint32_t)buf[2] << 16);
	frame_type = tag & 1u;
	version = (tag >> 1) & 7u;
	show_frame = (tag >> 4) & 1u;
	first_part_size = tag >> 5;

	if (frame_type == 0u) {
		static const uint8_t def_y[4] = {112, 86, 140, 37};
		static const uint8_t def_uv[3] = {162, 101, 204};
		if (len < 10u || buf[3] != 0x9Du || buf[4] != 0x01u || buf[5] != 0x2Au)
			return -1;
		tmp_w = ((uint32_t)buf[6] | ((uint32_t)buf[7] << 8)) & 0x3FFFu;
		tmp_h = ((uint32_t)buf[8] | ((uint32_t)buf[9] << 8)) & 0x3FFFu;
		if (tmp_w == 0 || tmp_h == 0)
			return -1;
		hdr_off = 10u;
		memset(&tmp_seg, 0, sizeof tmp_seg);
		memset(tmp_ref_lf, 0, sizeof tmp_ref_lf);
		memset(tmp_mode_lf, 0, sizeof tmp_mode_lf);
		med_vp8_default_coef_probs(tmp_coef);
		med_vp8_default_mv_probs(tmp_mv);
		memcpy(tmp_y, def_y, 4);
		memcpy(tmp_uv, def_uv, 3);
	} else {
		if (c->width == 0 || c->height == 0)
			return -1;
		tmp_w = c->width;
		tmp_h = c->height;
		hdr_off = 3u;
		tmp_seg = c->seg;
		memcpy(tmp_ref_lf, c->ref_lf_deltas, 4);
		memcpy(tmp_mode_lf, c->mode_lf_deltas, 4);
		memcpy(tmp_coef, c->coef_probs, sizeof tmp_coef);
		memcpy(tmp_mv, c->mv_probs, sizeof tmp_mv);
		memcpy(tmp_y, c->intra_16x16_prob, 4);
		memcpy(tmp_uv, c->intra_chroma_prob, 3);
	}
	if (hdr_off + first_part_size > len || first_part_size < 2u)
		return -1;

	med_vp8_bool_init(&bd, buf + hdr_off, first_part_size);
	memset(&pp, 0, sizeof pp);

	if (frame_type == 0u) {
		(void)med_vp8_bool_lit(&bd, 1); /* color_space */
		clamp_type = med_vp8_bool_lit(&bd, 1);
	}

	/* Segmentation (RFC 6386 9.3) */
	{
		uint32_t seg_en = med_vp8_bool_lit(&bd, 1);
		uint32_t upd_map = 0, upd_data = 0, abs_delta = (tmp_seg.wSegmentFlags >> 3) & 1u;
		if (seg_en) {
			upd_map = med_vp8_bool_lit(&bd, 1);
			upd_data = med_vp8_bool_lit(&bd, 1);
			if (upd_data) {
				abs_delta = med_vp8_bool_lit(&bd, 1);
				for (i = 0; i < 4; i++)
					tmp_seg.segment_feature_data[0][i] = med_vp8_bool_lit(&bd, 1)
						? (int8_t)med_vp8_bool_signed(&bd, 7) : 0;
				for (i = 0; i < 4; i++)
					tmp_seg.segment_feature_data[1][i] = med_vp8_bool_lit(&bd, 1)
						? (int8_t)med_vp8_bool_signed(&bd, 6) : 0;
			}
			if (upd_map) {
				for (i = 0; i < 3; i++)
					tmp_seg.mb_segment_tree_probs[i] = med_vp8_bool_lit(&bd, 1)
						? (uint8_t)med_vp8_bool_lit(&bd, 8) : 255u;
			}
		}
		tmp_seg.wSegmentFlags = (uint8_t)((seg_en & 1u) | ((upd_map & 1u) << 1) |
						  ((upd_data & 1u) << 2) | ((abs_delta & 1u) << 3));
		pp.stVP8Segments = tmp_seg;
	}

	/* Loop filter (RFC 6386 9.4) */
	pp.filter_type = (uint8_t)med_vp8_bool_lit(&bd, 1);
	pp.filter_level = (uint8_t)med_vp8_bool_lit(&bd, 6);
	pp.sharpness_level = (uint8_t)med_vp8_bool_lit(&bd, 3);
	pp.mode_ref_lf_delta_enabled = (uint8_t)med_vp8_bool_lit(&bd, 1);
	if (pp.mode_ref_lf_delta_enabled) {
		pp.mode_ref_lf_delta_update = (uint8_t)med_vp8_bool_lit(&bd, 1);
		if (pp.mode_ref_lf_delta_update) {
			for (i = 0; i < 4; i++)
				if (med_vp8_bool_lit(&bd, 1))
					tmp_ref_lf[i] = (int8_t)med_vp8_bool_signed(&bd, 6);
			for (i = 0; i < 4; i++)
				if (med_vp8_bool_lit(&bd, 1))
					tmp_mode_lf[i] = (int8_t)med_vp8_bool_signed(&bd, 6);
		}
	}
	memcpy(pp.ref_lf_deltas, tmp_ref_lf, 4);
	memcpy(pp.mode_lf_deltas, tmp_mode_lf, 4);

	/* Partitions & Quantization (RFC 6386 9.5, 9.6) */
	pp.log2_nbr_of_dct_partitions = (uint8_t)med_vp8_bool_lit(&bd, 2);
	pp.base_qindex = (uint8_t)med_vp8_bool_lit(&bd, 7);
	pp.y1dc_delta_q = med_vp8_bool_lit(&bd, 1) ? (int8_t)med_vp8_bool_signed(&bd, 4) : 0;
	pp.y2dc_delta_q = med_vp8_bool_lit(&bd, 1) ? (int8_t)med_vp8_bool_signed(&bd, 4) : 0;
	pp.y2ac_delta_q = med_vp8_bool_lit(&bd, 1) ? (int8_t)med_vp8_bool_signed(&bd, 4) : 0;
	pp.uvdc_delta_q = med_vp8_bool_lit(&bd, 1) ? (int8_t)med_vp8_bool_signed(&bd, 4) : 0;
	pp.uvac_delta_q = med_vp8_bool_lit(&bd, 1) ? (int8_t)med_vp8_bool_signed(&bd, 4) : 0;

	/* Reference frame refresh (RFC 6386 9.7, 9.8) */
	if (frame_type != 0u) {
		refresh_golden = med_vp8_bool_lit(&bd, 1);
		refresh_alt = med_vp8_bool_lit(&bd, 1);
		if (!refresh_golden)
			copy_golden = med_vp8_bool_lit(&bd, 2);
		if (!refresh_alt)
			copy_alt = med_vp8_bool_lit(&bd, 2);
		pp.ref_frame_sign_bias_golden = (uint8_t)med_vp8_bool_lit(&bd, 1);
		pp.ref_frame_sign_bias_altref = (uint8_t)med_vp8_bool_lit(&bd, 1);
	}
	pp.refresh_entropy_probs = (uint8_t)med_vp8_bool_lit(&bd, 1);
	if (frame_type != 0u)
		refresh_last = med_vp8_bool_lit(&bd, 1);

	/* Token probability updates (RFC 6386 9.9) */
	for (i = 0; i < 4; i++)
		for (j = 0; j < 8; j++)
			for (k = 0; k < 3; k++)
				for (l = 0; l < 11; l++)
					if (med_vp8_bool_bit(&bd, med_vp8_coef_upd[i][j][k][l]))
						tmp_coef[i][j][k][l] = (uint8_t)med_vp8_bool_lit(&bd, 8);
	memcpy(pp.vp8_coef_update_probs, tmp_coef, sizeof pp.vp8_coef_update_probs);

	pp.mb_no_coeff_skip = (uint8_t)med_vp8_bool_lit(&bd, 1);
	if (pp.mb_no_coeff_skip)
		pp.prob_skip_false = (uint8_t)med_vp8_bool_lit(&bd, 8);

	if (frame_type != 0u) {
		pp.prob_intra = (uint8_t)med_vp8_bool_lit(&bd, 8);
		pp.prob_last = (uint8_t)med_vp8_bool_lit(&bd, 8);
		pp.prob_golden = (uint8_t)med_vp8_bool_lit(&bd, 8);
		if (med_vp8_bool_lit(&bd, 1)) {
			for (i = 0; i < 4; i++)
				tmp_y[i] = (uint8_t)med_vp8_bool_lit(&bd, 8);
		}
		if (med_vp8_bool_lit(&bd, 1)) {
			for (i = 0; i < 3; i++)
				tmp_uv[i] = (uint8_t)med_vp8_bool_lit(&bd, 8);
		}
		for (i = 0; i < 2; i++)
			for (j = 0; j < 19; j++)
				if (med_vp8_bool_bit(&bd, med_vp8_mv_upd[i][j]))
					tmp_mv[i][j] = (uint8_t)(med_vp8_bool_lit(&bd, 7) << 1);
	}
	memcpy(pp.intra_16x16_prob, tmp_y, 4);
	memcpy(pp.intra_chroma_prob, tmp_uv, 3);
	memcpy(pp.vp8_mv_update_probs, tmp_mv, sizeof pp.vp8_mv_update_probs);

	/* Fail atomically on boolean decoder error: zero partial mutation of ctx state. */
	if (bd.err)
		return -1;
	cur_slot = med_vp8_alloc_slot(c);
	if (cur_slot < 0)
		return -1;

	/* Commit validated parser state */
	c->width = tmp_w;
	c->height = tmp_h;
	c->seg = tmp_seg;
	memcpy(c->ref_lf_deltas, tmp_ref_lf, 4);
	memcpy(c->mode_lf_deltas, tmp_mode_lf, 4);
	if (frame_type == 0u || pp.refresh_entropy_probs) {
		memcpy(c->coef_probs, tmp_coef, sizeof tmp_coef);
		memcpy(c->mv_probs, tmp_mv, sizeof tmp_mv);
		memcpy(c->intra_16x16_prob, tmp_y, 4);
		memcpy(c->intra_chroma_prob, tmp_uv, 3);
	}

	c->cur_slot = cur_slot;
	c->show_frame = (int)show_frame;
	pp.first_part_size = first_part_size;
	pp.width = c->width;
	pp.height = c->height;
	pp.CurrPic = (uint8_t)c->cur_slot;
	pp.wFrameTagFlags = (uint8_t)((frame_type & 1u) | ((version & 7u) << 1) |
				      ((show_frame & 1u) << 4) | ((clamp_type & 1u) << 5));
	pp.lst_fb_idx = (frame_type == 0u) ? MED_VP8_NONE : c->last_slot;
	pp.gld_fb_idx = (frame_type == 0u) ? MED_VP8_NONE : c->golden_slot;
	pp.alt_fb_idx = (frame_type == 0u) ? MED_VP8_NONE : c->altref_slot;

	c->status_seq++;
	if (c->status_seq == 0)
		c->status_seq = 1;
	pp.StatusReportFeedbackNumber = c->status_seq;
	c->pp = pp;

	c->slice.BSNALunitDataLocation = 0;
	c->slice.SliceBytesInBuffer = len;
	c->slice.wBadSliceChopping = 0;

	/* Update reference slots for next frame */
	{
		uint8_t prev_last = c->last_slot;
		uint8_t prev_gold = c->golden_slot;
		uint8_t prev_alt = c->altref_slot;
		if (frame_type == 0u) {
			c->last_slot = (uint8_t)c->cur_slot;
			c->golden_slot = (uint8_t)c->cur_slot;
			c->altref_slot = (uint8_t)c->cur_slot;
		} else {
			if (refresh_alt)
				c->altref_slot = (uint8_t)c->cur_slot;
			else if (copy_alt == 1u)
				c->altref_slot = prev_last;
			else if (copy_alt == 2u)
				c->altref_slot = prev_gold;

			if (refresh_golden)
				c->golden_slot = (uint8_t)c->cur_slot;
			else if (copy_golden == 1u)
				c->golden_slot = prev_last;
			else if (copy_golden == 2u)
				c->golden_slot = prev_alt;

			if (refresh_last)
				c->last_slot = (uint8_t)c->cur_slot;
		}
	}
	c->next_pts++;
	return 1;
}

#endif /* CTIL_MED_VP8_H */
