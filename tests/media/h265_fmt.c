/* h265_fmt.c - headless unit test for derived H.265 (HEVC) bitstream parsers (mfmt.h).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Zero GPU, zero FFmpeg: verifies Annex-B framing, 2-byte HEVC NAL header, RBSP unescaping,
 * VPS, SPS (profile_tier_level, cropping, short-term & long-term RPS, scaling lists, VUI),
 * PPS, and slice_segment_header on both synthetic edge cases and real HEVC Main Annex-B data.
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

static void bw_ue(struct bw *w, uint32_t v)
{
	uint32_t code = v + 1u;
	uint32_t bits = 0, t = code;
	while (t > 1u) {
		t >>= 1;
		bits++;
	}
	bw_u(w, 0, bits);
	bw_u(w, code, bits + 1u);
}

static void bw_se(struct bw *w, int32_t v)
{
	uint32_t code = (v <= 0) ? (uint32_t)(-2 * v) : (uint32_t)(2 * v - 1);
	bw_ue(w, code);
}

static void bw_rbsp_end(struct bw *w)
{
	bw_u(w, 1, 1);
	while (w->bits & 7u)
		bw_u(w, 0, 1);
}

static uint32_t bw_bytes(const struct bw *w)
{
	return (w->bits + 7u) >> 3;
}

static void test_nal_and_rbsp(void)
{
	/* 1. Valid NAL header: IDR_W_RADL (type 19), layer 0, tid+1 = 1 -> bytes: (19<<1)=0x26, 0x01 */
	{
		uint8_t raw[2] = {0x26, 0x01};
		struct mfmt_bits b = {raw, 16, 0, 0, 0, NULL};
		struct mfmt_h265_nal_unit nh;
		CHECK(mfmt_h265_nal_unit(&b, &nh) == 0, "valid HEVC NAL header");
		CHECK(nh.forbidden_zero_bit == 0, "forbidden_zero_bit == 0");
		CHECK(nh.nal_unit_type == 19, "nal_unit_type == 19");
		CHECK(nh.nuh_layer_id == 0, "nuh_layer_id == 0");
		CHECK(nh.nuh_temporal_id_plus1 == 1, "nuh_temporal_id_plus1 == 1");
	}
	/* 2. Reject forbidden_zero_bit == 1 */
	{
		uint8_t raw[2] = {0xA6, 0x01};
		struct mfmt_bits b = {raw, 16, 0, 0, 0, NULL};
		struct mfmt_h265_nal_unit nh;
		CHECK(mfmt_h265_nal_unit(&b, &nh) < 0, "reject forbidden_zero_bit == 1");
	}
	/* 3. Reject nuh_temporal_id_plus1 == 0 */
	{
		uint8_t raw[2] = {0x26, 0x00};
		struct mfmt_bits b = {raw, 16, 0, 0, 0, NULL};
		struct mfmt_h265_nal_unit nh;
		CHECK(mfmt_h265_nal_unit(&b, &nh) < 0, "reject temporal_id_plus1 == 0");
	}
	/* 4. RBSP unescaping: 00 00 03 01 -> 00 00 01 */
	{
		uint8_t in[8] = {0x00, 0x00, 0x03, 0x01, 0xAA, 0x00, 0x00, 0x03};
		uint8_t out[8];
		uint32_t rn = mfmt_h265_nal_unit_unescape(in, 8, out);
		CHECK(rn == 6, "rbsp unescape length == 6");
		CHECK(out[0] == 0x00 && out[1] == 0x00 && out[2] == 0x01 && out[3] == 0xAA, "rbsp unescape bytes");
	}
}

static void bw_ptl_main(struct bw *w, uint32_t profile_idc, uint32_t level_idc)
{
	bw_u(w, 0, 2);                /* general_profile_space */
	bw_u(w, 0, 1);                /* general_tier_flag */
	bw_u(w, profile_idc, 5);      /* general_profile_idc (1=Main) */
	bw_u(w, 1u << 30, 32);        /* general_profile_compatibility_flags */
	bw_u(w, 1, 1);                /* progressive */
	bw_u(w, 0, 1);                /* interlaced */
	bw_u(w, 0, 1);                /* non_packed */
	bw_u(w, 1, 1);                /* frame_only */
	bw_u(w, 0, 12);               /* constraint hi */
	bw_u(w, 0, 32);               /* constraint lo */
	bw_u(w, level_idc, 8);        /* general_level_idc */
}

static void test_synthetic_vps_sps_pps_slice(void)
{
	struct bw w;
	struct mfmt_h265_vps vps;
	struct mfmt_h265_sps sps;
	struct mfmt_h265_pps pps;
	struct mfmt_h265_slice_header sh;
	struct mfmt_bits b;

	/* Synthetic VPS */
	bw_init(&w);
	bw_u(&w, 0, 4);               /* vps_id */
	bw_u(&w, 1, 1);               /* base_layer_internal */
	bw_u(&w, 1, 1);               /* base_layer_available */
	bw_u(&w, 0, 6);               /* max_layers_minus1 */
	bw_u(&w, 0, 3);               /* max_sub_layers_minus1 */
	bw_u(&w, 1, 1);               /* temporal_id_nesting */
	bw_u(&w, 0xFFFF, 16);         /* reserved_0xffff */
	bw_ptl_main(&w, 1, 93);       /* Main, Level 3.1 */
	bw_u(&w, 0, 1);               /* sub_layer_ordering_info_present */
	bw_ue(&w, 3);                 /* max_dec_pic_buffering_minus1 */
	bw_ue(&w, 2);                 /* max_num_reorder_pics */
	bw_ue(&w, 0);                 /* max_latency_increase_plus1 */
	bw_u(&w, 0, 6);               /* max_layer_id */
	bw_ue(&w, 0);                 /* num_layer_sets_minus1 */
	bw_u(&w, 0, 1);               /* timing_info_present */
	bw_rbsp_end(&w);
	memset(&b, 0, sizeof b);
	b.p = w.buf;
	b.bits = bw_bytes(&w) * 8u;
	CHECK(mfmt_h265_vps(&b, &vps) == 0, "parse synthetic VPS");
	CHECK(vps.ptl_general_profile_idc == 1 && vps.ptl_general_level_idc == 93, "VPS profile/level");
	CHECK(vps.vps_max_num_reorder_pics[0] == 2, "VPS reorder pics");

	/* Synthetic SPS: 160x128 cropped to 156x120, 2 short-term RPS (2nd inter-predicted) */
	bw_init(&w);
	bw_u(&w, 0, 4);               /* sps_vps_id */
	bw_u(&w, 0, 3);               /* sps_max_sub_layers_minus1 */
	bw_u(&w, 1, 1);               /* sps_temporal_id_nesting */
	bw_ptl_main(&w, 1, 93);
	bw_ue(&w, 0);                 /* sps_id */
	bw_ue(&w, 1);                 /* chroma_format_idc = 4:2:0 */
	bw_ue(&w, 160);               /* pic_width */
	bw_ue(&w, 128);               /* pic_height */
	bw_u(&w, 1, 1);               /* conformance_window_flag */
	bw_ue(&w, 0);                 /* left */
	bw_ue(&w, 2);                 /* right (4 px) */
	bw_ue(&w, 0);                 /* top */
	bw_ue(&w, 4);                 /* bottom (8 px) */
	bw_ue(&w, 0);                 /* bit_depth_luma_minus8 */
	bw_ue(&w, 0);                 /* bit_depth_chroma_minus8 */
	bw_ue(&w, 4);                 /* log2_max_poc_lsb_minus4 -> 8 bits */
	bw_u(&w, 0, 1);               /* sub_layer_ordering */
	bw_ue(&w, 4);                 /* max_dec_pic_buffering_minus1 */
	bw_ue(&w, 2);                 /* max_num_reorder_pics */
	bw_ue(&w, 0);                 /* max_latency_increase_plus1 */
	bw_ue(&w, 0);                 /* log2_min_cb_minus3 (8) */
	bw_ue(&w, 3);                 /* log2_diff_max_min_cb (64) */
	bw_ue(&w, 0);                 /* log2_min_tb_minus2 (4) */
	bw_ue(&w, 3);                 /* log2_diff_max_min_tb (32) */
	bw_ue(&w, 0);                 /* max_transform_hierarchy_depth_inter */
	bw_ue(&w, 0);                 /* max_transform_hierarchy_depth_intra */
	bw_u(&w, 0, 1);               /* scaling_list_enabled */
	bw_u(&w, 1, 1);               /* amp_enabled */
	bw_u(&w, 1, 1);               /* sao_enabled */
	bw_u(&w, 0, 1);               /* pcm_enabled */
	bw_ue(&w, 2);                 /* num_short_term_ref_pic_sets = 2 */
	/* RPS[0]: 1 neg pic (-1, used=1), 0 pos */
	bw_ue(&w, 1); bw_ue(&w, 0);
	bw_ue(&w, 0); bw_u(&w, 1, 1);
	/* RPS[1]: inter_pred = 1, delta_rps_sign = 0, abs_delta_rps_minus1 = 0 (+1), j=0..1 */
	bw_u(&w, 1, 1);
	bw_u(&w, 0, 1);
	bw_ue(&w, 0);
	bw_u(&w, 1, 1);               /* j=0: used_by_curr=1 */
	bw_u(&w, 1, 1);               /* j=1: used_by_curr=1 */
	bw_u(&w, 0, 1);               /* long_term_ref_pics_present */
	bw_u(&w, 1, 1);               /* sps_temporal_mvp_enabled */
	bw_u(&w, 1, 1);               /* strong_intra_smoothing_enabled */
	bw_u(&w, 0, 1);               /* vui_parameters_present */
	bw_rbsp_end(&w);
	memset(&b, 0, sizeof b);
	b.p = w.buf;
	b.bits = bw_bytes(&w) * 8u;
	CHECK(mfmt_h265_sps(&b, &sps) == 0, "parse synthetic SPS");
	CHECK(sps.width == 156 && sps.height == 120, "SPS derived cropped dimensions 156x120");
	CHECK(sps.pic_size_in_ctbs_y == 6, "SPS pic_size_in_ctbs_y == 3*2 == 6");
	CHECK(sps.st_rps_num_delta_pocs[0] == 1 && sps.st_rps_num_delta_pocs[1] == 2, "SPS inter-pred RPS counts");

	/* Synthetic PPS */
	bw_init(&w);
	bw_ue(&w, 0);                 /* pps_id */
	bw_ue(&w, 0);                 /* sps_id */
	bw_u(&w, 0, 1);               /* dependent_slice_segments */
	bw_u(&w, 0, 1);               /* output_flag_present */
	bw_u(&w, 0, 3);               /* num_extra_slice_header_bits */
	bw_u(&w, 1, 1);               /* sign_data_hiding */
	bw_u(&w, 1, 1);               /* cabac_init_present */
	bw_ue(&w, 0);                 /* num_ref_idx_l0_default_active_minus1 */
	bw_ue(&w, 0);                 /* num_ref_idx_l1_default_active_minus1 */
	bw_se(&w, -2);                /* init_qp_minus26 */
	bw_u(&w, 0, 1);               /* constrained_intra_pred */
	bw_u(&w, 0, 1);               /* transform_skip */
	bw_u(&w, 1, 1);               /* cu_qp_delta_enabled */
	bw_ue(&w, 0);                 /* diff_cu_qp_delta_depth */
	bw_se(&w, 0); bw_se(&w, 0);   /* cb/cr qp offset */
	bw_u(&w, 0, 1);               /* pps_slice_chroma_qp_offsets_present */
	bw_u(&w, 0, 1); bw_u(&w, 0, 1); /* weighted_pred / bipred */
	bw_u(&w, 0, 1);               /* transquant_bypass */
	bw_u(&w, 0, 1); bw_u(&w, 0, 1); /* tiles / entropy_coding_sync */
	bw_u(&w, 1, 1);               /* loop_filter_across_slices */
	bw_u(&w, 0, 1);               /* deblocking_filter_control_present */
	bw_u(&w, 0, 1);               /* pps_scaling_list_data_present */
	bw_u(&w, 0, 1);               /* lists_modification_present */
	bw_ue(&w, 0);                 /* log2_parallel_merge_level_minus2 */
	bw_u(&w, 0, 1);               /* slice_segment_header_extension_present */
	bw_u(&w, 0, 1);               /* pps_extension_present */
	bw_rbsp_end(&w);
	memset(&b, 0, sizeof b);
	b.p = w.buf;
	b.bits = bw_bytes(&w) * 8u;
	CHECK(mfmt_h265_pps(&b, &pps) == 0, "parse synthetic PPS");
	CHECK(pps.init_qp_minus26 == -2 && pps.sign_data_hiding_enabled_flag == 1, "PPS fields");

	/* Synthetic non-IDR P-slice header referencing SPS RPS[0] */
	bw_init(&w);
	bw_u(&w, 1, 1);               /* first_slice_segment_in_pic_flag */
	bw_ue(&w, 0);                 /* pps_id */
	bw_ue(&w, 1);                 /* slice_type = P */
	bw_u(&w, 4, 8);               /* slice_pic_order_cnt_lsb = 4 */
	bw_u(&w, 1, 1);               /* short_term_ref_pic_set_sps_flag = 1 */
	bw_u(&w, 0, 1);               /* short_term_ref_pic_set_idx = 0 (ceil_log2(2) = 1 bit) */
	bw_u(&w, 1, 1);               /* slice_temporal_mvp_enabled_flag */
	bw_rbsp_end(&w);
	memset(&b, 0, sizeof b);
	b.p = w.buf;
	b.bits = bw_bytes(&w) * 8u;
	CHECK(mfmt_h265_slice_header(&b, 1, 0, 0, 0, sps.pic_size_in_ctbs_y, 8, 2, 0, 0, 1, 2, &sh) == 0,
	      "parse synthetic P-slice header");
	/* Synthetic SPS with malformed negative conformance window must be rejected */
	bw_init(&w);
	bw_u(&w, 0, 4);               /* sps_vps_id */
	bw_u(&w, 0, 3);               /* sps_max_sub_layers_minus1 */
	bw_u(&w, 1, 1);               /* sps_temporal_id_nesting */
	bw_ptl_main(&w, 1, 93);
	bw_ue(&w, 0);                 /* sps_id */
	bw_ue(&w, 1);                 /* chroma_format_idc = 4:2:0 */
	bw_ue(&w, 64);                /* pic_width = 64 */
	bw_ue(&w, 64);                /* pic_height = 64 */
	bw_u(&w, 1, 1);               /* conformance_window_flag */
	bw_ue(&w, 20);                /* left = 20 (40 px) */
	bw_ue(&w, 20);                /* right = 20 (40 px) -> width = 64 - 80 = -16 <= 0 */
	bw_ue(&w, 0);
	bw_ue(&w, 0);
	bw_ue(&w, 0); bw_ue(&w, 0);   /* bit_depth */
	bw_ue(&w, 4);                 /* log2_max_poc_lsb_minus4 */
	bw_u(&w, 0, 1); bw_ue(&w, 1); bw_ue(&w, 0); bw_ue(&w, 0);
	bw_ue(&w, 0); bw_ue(&w, 3); bw_ue(&w, 0); bw_ue(&w, 3);
	bw_ue(&w, 0); bw_ue(&w, 0);
	bw_u(&w, 0, 1); bw_u(&w, 1, 1); bw_u(&w, 1, 1); bw_u(&w, 0, 1);
	bw_ue(&w, 0);                 /* num_short_term_ref_pic_sets = 0 */
	bw_u(&w, 0, 1); bw_u(&w, 0, 1); bw_u(&w, 0, 1); bw_u(&w, 0, 1);
	bw_rbsp_end(&w);
	memset(&b, 0, sizeof b);
	b.p = w.buf;
	b.bits = bw_bytes(&w) * 8u;
	CHECK(mfmt_h265_sps(&b, &sps) < 0, "reject malformed SPS with negative conformance window");

	/* Synthetic >256-byte RBSP slice header (inline ST RPS + 16 LT pics + emulation prevention) */
	{
		static uint8_t big_nal[1024], big_rbsp[1024];
		uint32_t ni = 0, ri, j;
		struct bw lw;
		bw_init(&lw);
		bw_u(&lw, 1, 1);      /* first_slice_segment_in_pic_flag */
		bw_ue(&lw, 0);        /* pps_id */
		bw_ue(&lw, 1);        /* slice_type = P */
		bw_u(&lw, 7, 8);      /* slice_pic_order_cnt_lsb = 7 */
		bw_u(&lw, 0, 1);      /* short_term_ref_pic_set_sps_flag = 0 (inline) */
		bw_u(&lw, 0, 1);      /* inter_pred = 0 */
		bw_ue(&lw, 16);       /* num_neg = 16 */
		bw_ue(&lw, 0);        /* num_pos = 0 */
		for (j = 0; j < 16; j++) {
			bw_ue(&lw, 32767); /* 31-bit ue(v) each */
			bw_u(&lw, 1, 1);
		}
		bw_ue(&lw, 16);       /* num_long_term_pics = 16 (when num_long_term_ref_pics_sps == 0) */
		for (j = 0; j < 16; j++) {
			bw_u(&lw, j, 8);   /* poc_lsb_lt */
			bw_u(&lw, 1, 1);   /* used_by_curr_pic_lt_flag */
			bw_u(&lw, 1, 1);   /* delta_poc_msb_present_flag */
			bw_ue(&lw, 65535); /* 33-bit ue(v) each */
		}
		bw_u(&lw, 1, 1);      /* slice_temporal_mvp_enabled_flag */
		bw_rbsp_end(&lw);
		/* Escape RBSP into NAL payload with 0x03 bytes so raw payload > 256 bytes */
		for (j = 0; j < bw_bytes(&lw); j++) {
			if (ni >= 2 && big_nal[ni - 2] == 0 && big_nal[ni - 1] == 0 && lw.buf[j] <= 3)
				big_nal[ni++] = 3;
			big_nal[ni++] = lw.buf[j];
		}
		/* Pad trailing zero bytes with 0x03 emulation prevention to ensure NAL > 280B */
		while (ni < 280) {
			big_nal[ni++] = 0;
			big_nal[ni++] = 0;
			big_nal[ni++] = 3;
		}
		ri = mfmt_h265_nal_unit_unescape(big_nal, ni, big_rbsp);
		memset(&b, 0, sizeof b);
		b.p = big_rbsp;
		b.bits = ri * 8u;
		CHECK(mfmt_h265_slice_header(&b, 1, 0, 0, 0, 6, 8, 1, 1, 0, 1, 1, &sh) == 0,
		      "parse >256B slice header RBSP without truncation");
		CHECK(sh.slice_temporal_mvp_enabled_flag == 1 && sh.num_long_term_pics == 16 &&
		      sh.slice_pic_order_cnt_lsb == 7, ">256B slice header fields intact");
	}
}

static void test_real_stream(const char *dir)
{
	char path[1024];
	FILE *fp;
	long sz;
	uint8_t *buf;
	uint32_t at = 0, unit = 0, ulen = 0;
	int nvps = 0, nsps = 0, npps = 0, nvcl = 0;
	struct mfmt_h265_sps sps;
	struct mfmt_h265_pps pps;
	static uint8_t rbsp[8192];

	snprintf(path, sizeof path, "%s/hevc_main_b.h265", dir);
	fp = fopen(path, "rb");
	CHECK(fp != NULL, "open hevc_main_b.h265");
	if (!fp)
		return;
	fseek(fp, 0, SEEK_END);
	sz = ftell(fp);
	fseek(fp, 0, SEEK_SET);
	buf = (uint8_t *)malloc((size_t)sz + 64u);
	CHECK(buf != NULL && fread(buf, 1, (size_t)sz, fp) == (size_t)sz, "read hevc_main_b.h265");
	fclose(fp);
	if (!buf)
		return;
	memset(buf + sz, 0, 64u);
	memset(&sps, 0, sizeof sps);
	memset(&pps, 0, sizeof pps);

	while (mfmt_h265_annexb_next(buf, (uint32_t)sz, &at, &unit, &ulen)) {
		struct mfmt_bits b = {buf + unit, 16, 0, 0, 0, NULL};
		struct mfmt_h265_nal_unit nh;
		uint32_t rlen;
		CHECK(mfmt_h265_nal_unit(&b, &nh) == 0, "real stream NAL header");
		if (nh.nal_unit_type == 32) {
			struct mfmt_h265_vps vps;
			rlen = mfmt_h265_nal_unit_unescape(buf + unit + 2, ulen - 2, rbsp);
			memset(&b, 0, sizeof b);
			b.p = rbsp;
			b.bits = rlen * 8u;
			CHECK(mfmt_h265_vps(&b, &vps) == 0, "real stream VPS");
			nvps++;
		} else if (nh.nal_unit_type == 33) {
			rlen = mfmt_h265_nal_unit_unescape(buf + unit + 2, ulen - 2, rbsp);
			memset(&b, 0, sizeof b);
			b.p = rbsp;
			b.bits = rlen * 8u;
			CHECK(mfmt_h265_sps(&b, &sps) == 0, "real stream SPS");
			CHECK(sps.width == 256 && sps.height == 192, "real stream SPS 256x192");
			nsps++;
		} else if (nh.nal_unit_type == 34) {
			rlen = mfmt_h265_nal_unit_unescape(buf + unit + 2, ulen - 2, rbsp);
			memset(&b, 0, sizeof b);
			b.p = rbsp;
			b.bits = rlen * 8u;
			CHECK(mfmt_h265_pps(&b, &pps) == 0, "real stream PPS");
			npps++;
		} else if (nh.nal_unit_type <= 31) {
			struct mfmt_h265_slice_header sh;
			uint32_t plen = ulen - 2u;
			if (plen > (uint32_t)sizeof rbsp)
				plen = (uint32_t)sizeof rbsp;
			rlen = mfmt_h265_nal_unit_unescape(buf + unit + 2, plen, rbsp);
			memset(&b, 0, sizeof b);
			b.p = rbsp;
			b.bits = rlen * 8u;
			CHECK(mfmt_h265_slice_header(&b, (int64_t)nh.nal_unit_type,
						     (int64_t)pps.dependent_slice_segments_enabled_flag,
						     (int64_t)pps.output_flag_present_flag,
						     (int64_t)pps.num_extra_slice_header_bits,
						     sps.pic_size_in_ctbs_y,
						     (int64_t)sps.log2_max_pic_order_cnt_lsb_minus4 + 4,
						     (int64_t)sps.num_short_term_ref_pic_sets,
						     (int64_t)sps.long_term_ref_pics_present_flag,
						     (int64_t)sps.num_long_term_ref_pics_sps,
						     (int64_t)sps.sps_temporal_mvp_enabled_flag, 0, &sh) == 0,
			      "real stream slice header");
			nvcl++;
		}
	}
	CHECK(nvps >= 1 && nsps >= 1 && npps >= 1 && nvcl == 8, "real stream 1 VPS/SPS/PPS + 8 VCL slices");
	free(buf);
}

int main(int argc, char **argv)
{
	test_nal_and_rbsp();
	test_synthetic_vps_sps_pps_slice();
	if (argc > 1)
		test_real_stream(argv[1]);
	if (g_fail) {
		fprintf(stderr, "media_h265_fmt: %d failures\n", g_fail);
		return 1;
	}
	printf("media_h265_fmt: PASS\n");
	return 0;
}
