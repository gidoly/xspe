/* medvt_avcc.h - pure C99 H.264 Annex-B -> AVCC framing and SPS/PPS parameter-set extractor for VideoToolbox
 * (XSPE_MEDIA_HOST=vt), reusing the derived mfmt.h parsers (src/lib/mediafmt/h264.lisp) with zero FFmpeg and
 * zero Apple SDK headers.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included by medvt.m on Apple hosts and tested directly on Windows/Linux/macOS CI by tests/media/vt_avcc.c.
 */
#ifndef CTIL_MEDVT_AVCC_H
#define CTIL_MEDVT_AVCC_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>

#include "mfmt.h"

enum {
	MEDVT_PS_MAX = 512,           /* max raw bytes for a single H.264 SPS or PPS NAL unit */
	MEDVT_NAL_NON_IDR = 1,
	MEDVT_NAL_IDR = 5,
	MEDVT_NAL_SEI = 6,
	MEDVT_NAL_SPS = 7,
	MEDVT_NAL_PPS = 8,
	MEDVT_NAL_AUD = 9,
	MEDVT_NAL_FILLER = 12
};

/* colour metadata values matching media.h's CTIL_MEDIA_SITING_ / RANGE_ / MATRIX_ enums */
enum {
	MEDVT_SITING_UNKNOWN = 0, MEDVT_SITING_LEFT = 1, MEDVT_SITING_CENTER = 2, MEDVT_SITING_TOPLEFT = 3,
	MEDVT_RANGE_UNKNOWN = 0, MEDVT_RANGE_LIMITED = 1, MEDVT_RANGE_FULL = 2,
	MEDVT_MATRIX_UNKNOWN = 0, MEDVT_MATRIX_BT601 = 1, MEDVT_MATRIX_BT709 = 2, MEDVT_MATRIX_BT2020 = 3,
	MEDVT_MATRIX_RGB = 4
};

struct medvt_h264_state {
	uint8_t sps[MEDVT_PS_MAX];
	uint32_t sps_len;
	uint8_t has_sps;
	uint8_t pps[MEDVT_PS_MAX];
	uint32_t pps_len;
	uint8_t has_pps;
	uint8_t param_changed;        /* 1 when SPS or PPS changed on the last call */
	uint8_t session_dirty;        /* latched to 1 on SPS/PPS change; cleared by caller after session rebuild */
	uint8_t chroma_format_idc;
	uint32_t width;               /* cropped picture width from SPS */
	uint32_t height;              /* cropped picture height from SPS */
	uint8_t siting;
	uint8_t range;
	uint8_t matrix;
};

static inline void medvt_h264_reset(struct medvt_h264_state *st)
{
	memset(st, 0, sizeof(*st));
}

static inline uint8_t medvt_h264_vui_matrix(int64_t mc)
{
	switch (mc) {
	case 0: return MEDVT_MATRIX_RGB;
	case 1: return MEDVT_MATRIX_BT709;
	case 5:
	case 6: return MEDVT_MATRIX_BT601;
	case 9:
	case 10: return MEDVT_MATRIX_BT2020;
	default: return MEDVT_MATRIX_UNKNOWN;
	}
}

static inline uint8_t medvt_h264_vui_siting(int64_t loc)
{
	switch (loc) {
	case 0: return MEDVT_SITING_LEFT;
	case 1: return MEDVT_SITING_CENTER;
	case 2: return MEDVT_SITING_TOPLEFT;
	default: return MEDVT_SITING_UNKNOWN;
	}
}

/* Parse an H.264 Annex-B access unit (or raw stream chunk) IN[0..IN_LEN) using mfmt.h:
 * - Updates ST's cached raw SPS/PPS NAL bytes (pre-unescape, as CMVideoFormatDescriptionCreateFromH264ParameterSets
 *   requires), parsed cropped width/height, and VUI colour metadata.
 * - Sets ST->param_changed = 1 if SPS or PPS bytes changed during this call (0 otherwise).
 * - Writes all VCL (types 1..5) and SEI (type 6) NAL units into OUT[0..OUT_CAP) with 4-byte big-endian AVCC
 *   length prefixes; AUD (9) and filler (12) are stripped.
 * Returns 0 on success, -1 on malformed NAL/SPS/PPS syntax, -2 if OUT_CAP is too small. */
static inline int medvt_h264_annexb_to_avcc(struct medvt_h264_state *st, const uint8_t *in, uint32_t in_len,
					    uint8_t *out, uint32_t out_cap, uint32_t *out_len, uint32_t *vcl_nals)
{
	uint32_t at = 0, uoff = 0, ulen = 0, pos = 0, vcl = 0;
	uint8_t rbsp[MEDVT_PS_MAX];

	if (!st || (!in && in_len > 0))
		return -1;
	st->param_changed = 0;

	while (mfmt_h264_annexb_next(in, in_len, &at, &uoff, &ulen)) {
		struct mfmt_bits nb;
		struct mfmt_h264_nal_unit nal;
		uint32_t hdr_bytes;

		if (ulen == 0 || uoff > in_len || ulen > in_len - uoff)
			return -1;
		nb.p = in + uoff;
		nb.bits = (size_t)ulen * 8u;
		nb.pos = 0;
		nb.err = 0;
		nb.why = NULL;
		if (mfmt_h264_nal_unit(&nb, &nal) < 0)
			return -1;
		hdr_bytes = (uint32_t)(nb.pos / 8u);
		if (hdr_bytes > ulen)
			return -1;

		if (nal.nal_unit_type == MEDVT_NAL_SPS) {
			struct mfmt_bits sb;
			struct mfmt_h264_sps sps;
			uint32_t rlen;

			if (ulen > MEDVT_PS_MAX)
				return -1;
			rlen = mfmt_h264_nal_unit_unescape(in + uoff + hdr_bytes, ulen - hdr_bytes, rbsp);
			sb.p = rbsp;
			sb.bits = (size_t)rlen * 8u;
			sb.pos = 0;
			sb.err = 0;
			sb.why = NULL;
			if (mfmt_h264_sps(&sb, &sps) < 0 || sps.width <= 0 || sps.height <= 0)
				return -1;

			st->width = (uint32_t)sps.width;
			st->height = (uint32_t)sps.height;
			st->chroma_format_idc = (uint8_t)sps.chroma_format_idc;
			st->range = MEDVT_RANGE_UNKNOWN;
			st->matrix = MEDVT_MATRIX_UNKNOWN;
			st->siting = MEDVT_SITING_UNKNOWN;
			if (sps.vui_parameters_present_flag) {
				if (sps.video_signal_type_present_flag) {
					st->range = sps.video_full_range_flag ? MEDVT_RANGE_FULL : MEDVT_RANGE_LIMITED;
					if (sps.colour_description_present_flag)
						st->matrix = medvt_h264_vui_matrix(sps.matrix_coefficients);
				}
				if (sps.chroma_loc_info_present_flag)
					st->siting = medvt_h264_vui_siting(sps.chroma_sample_loc_type_top_field);
			}
			if (!st->has_sps || st->sps_len != ulen || memcmp(st->sps, in + uoff, ulen) != 0) {
				memcpy(st->sps, in + uoff, ulen);
				st->sps_len = ulen;
				st->has_sps = 1;
				st->param_changed = 1;
				st->session_dirty = 1;
			}
		} else if (nal.nal_unit_type == MEDVT_NAL_PPS) {
			struct mfmt_bits pb;
			struct mfmt_h264_pps pps;
			uint32_t rlen;

			if (ulen > MEDVT_PS_MAX)
				return -1;
			rlen = mfmt_h264_nal_unit_unescape(in + uoff + hdr_bytes, ulen - hdr_bytes, rbsp);
			pb.p = rbsp;
			pb.bits = (size_t)rlen * 8u;
			pb.pos = 0;
			pb.err = 0;
			pb.why = NULL;
			if (mfmt_h264_pps(&pb, st->has_sps ? (int64_t)st->chroma_format_idc : 1, &pps) < 0)
				return -1;
			if (!st->has_pps || st->pps_len != ulen || memcmp(st->pps, in + uoff, ulen) != 0) {
				memcpy(st->pps, in + uoff, ulen);
				st->pps_len = ulen;
				st->has_pps = 1;
				st->param_changed = 1;
				st->session_dirty = 1;
			}
		} else if (nal.nal_unit_type == MEDVT_NAL_AUD || nal.nal_unit_type == MEDVT_NAL_FILLER) {
			continue;
		} else {
			if (out) {
				if (pos > out_cap || out_cap - pos < 4u || out_cap - pos - 4u < ulen)
					return -2;
				out[pos + 0] = (uint8_t)(ulen >> 24);
				out[pos + 1] = (uint8_t)(ulen >> 16);
				out[pos + 2] = (uint8_t)(ulen >> 8);
				out[pos + 3] = (uint8_t)(ulen);
				memcpy(out + pos + 4u, in + uoff, ulen);
				pos += 4u + ulen;
			}
			if (nal.nal_unit_type >= MEDVT_NAL_NON_IDR && nal.nal_unit_type <= MEDVT_NAL_IDR)
				vcl++;
		}
	}

	if (out_len)
		*out_len = pos;
	if (vcl_nals)
		*vcl_nals = vcl;
	return 0;
}

#endif /* CTIL_MEDVT_AVCC_H */
