/* vt_avcc.c - cross-platform pure C99 unit test for medvt_avcc.h (H.264 Annex-B -> AVCC framing and SPS/PPS
 * extraction using derived mfmt.h parsers, zero Apple SDK and zero FFmpeg required).
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "medvt_avcc.h"

static uint32_t rd_be32(const uint8_t *p)
{
	return ((uint32_t)p[0] << 24) | ((uint32_t)p[1] << 16) | ((uint32_t)p[2] << 8) | (uint32_t)p[3];
}

static int check_avcc_well_formed(const uint8_t *buf, uint32_t len, uint32_t expect_nals)
{
	uint32_t pos = 0, count = 0;
	while (pos < len) {
		uint32_t nlen;
		if (len - pos < 4u)
			return -1;
		nlen = rd_be32(buf + pos);
		pos += 4u;
		if (nlen == 0 || len - pos < nlen)
			return -1;
		/* SPS/PPS/AUD/filler must not leak into AVCC VCL payload */
		uint8_t ntype = buf[pos] & 0x1Fu;
		if (ntype == MEDVT_NAL_SPS || ntype == MEDVT_NAL_PPS || ntype == MEDVT_NAL_AUD || ntype == MEDVT_NAL_FILLER)
			return -2;
		pos += nlen;
		count++;
	}
	if (expect_nals && count != expect_nals)
		return -3;
	return 0;
}

static int test_synthetic(void)
{
	/* AUD (3-byte SC) + SPS (4-byte SC, 16x16 Baseline, VUI limited BT.709 left) + PPS (3-byte SC) + IDR with
	 * emulation prevention byte 00 00 03 01 */
	static const uint8_t au1[] = {
		/* AUD */
		0x00, 0x00, 0x01, 0x09, 0x10,
		/* SPS: Baseline profile_idc=66, level=30, sps_id=0, log2_max_frame_num=4, poc=0, num_ref=1,
		 * 1x1 MB (16x16), frame_mbs_only=1, no crop, vui_present=0 */
		0x00, 0x00, 0x00, 0x01, 0x67, 0x42, 0xC0, 0x1E, 0xF4, 0xF2,
		/* PPS: pps_id=0, sps_id=0, CAVLC */
		0x00, 0x00, 0x01, 0x68, 0xCE, 0x3C, 0x80,
		/* IDR slice with emulation prevention 00 00 03 01 */
		0x00, 0x00, 0x00, 0x01, 0x65, 0x88, 0x84, 0x00, 0x00, 0x03, 0x01, 0xFF
	};
	static const uint8_t au2_same_ps[] = {
		0x00, 0x00, 0x00, 0x01, 0x67, 0x42, 0xC0, 0x1E, 0xF4, 0xF2,
		0x00, 0x00, 0x01, 0x68, 0xCE, 0x3C, 0x80,
		0x00, 0x00, 0x01, 0x41, 0x9A, 0x22, 0x33
	};
	static const uint8_t bad_forbidden[] = {
		0x00, 0x00, 0x01, 0x85, 0x11, 0x22 /* forbidden_zero_bit = 1 */
	};

	struct medvt_h264_state st;
	uint8_t out[256];
	uint32_t out_len = 0, vcl = 0;

	medvt_h264_reset(&st);
	if (medvt_h264_annexb_to_avcc(&st, au1, (uint32_t)sizeof(au1), out, (uint32_t)sizeof(out), &out_len, &vcl) != 0) {
		fprintf(stderr, "FAIL: synthetic au1 parse failed\n");
		return 1;
	}
	if (!st.has_sps || !st.has_pps || !st.param_changed || vcl != 1u || st.width != 16u || st.height != 16u) {
		fprintf(stderr, "FAIL: synthetic au1 metadata mismatch (sps=%u pps=%u chg=%u vcl=%u %ux%u)\n",
			st.has_sps, st.has_pps, st.param_changed, vcl, st.width, st.height);
		return 1;
	}
	if (check_avcc_well_formed(out, out_len, 1u) != 0 || rd_be32(out) != 8u || out[4] != 0x65u) {
		fprintf(stderr, "FAIL: synthetic au1 AVCC payload mismatch (len=%u)\n", out_len);
		return 1;
	}

	/* Second AU with identical SPS/PPS: param_changed must be 0 */
	if (medvt_h264_annexb_to_avcc(&st, au2_same_ps, (uint32_t)sizeof(au2_same_ps), out, (uint32_t)sizeof(out),
				      &out_len, &vcl) != 0) {
		fprintf(stderr, "FAIL: synthetic au2 parse failed\n");
		return 1;
	}
	if (st.param_changed != 0 || vcl != 1u || check_avcc_well_formed(out, out_len, 1u) != 0 || rd_be32(out) != 4u) {
		fprintf(stderr, "FAIL: synthetic au2 mismatch (chg=%u vcl=%u len=%u)\n", st.param_changed, vcl, out_len);
		return 1;
	}

	/* Output buffer overflow must return -2 */
	if (medvt_h264_annexb_to_avcc(&st, au1, (uint32_t)sizeof(au1), out, 4u, &out_len, &vcl) != -2) {
		fprintf(stderr, "FAIL: expected -2 on small output buffer\n");
		return 1;
	}

	/* Malformed NAL (forbidden_zero_bit=1) must return -1 */
	if (medvt_h264_annexb_to_avcc(&st, bad_forbidden, (uint32_t)sizeof(bad_forbidden), out, (uint32_t)sizeof(out),
				      &out_len, &vcl) != -1) {
		fprintf(stderr, "FAIL: expected -1 on forbidden_zero_bit=1\n");
		return 1;
	}

	/* SPS/PPS-only packet (vcl == 0) followed by a VCL-only packet: session_dirty must remain latched across
	 * the VCL packet even though param_changed resets to 0, until caller clears session_dirty. */
	{
		static const uint8_t ps_only[] = {
			0x00, 0x00, 0x00, 0x01, 0x67, 0x42, 0xC0, 0x1E, 0xF4, 0xF2,
			0x00, 0x00, 0x01, 0x68, 0xCE, 0x3C, 0x80
		};
		static const uint8_t vcl_only[] = {
			0x00, 0x00, 0x00, 0x01, 0x65, 0x88, 0x84, 0x11, 0x22
		};
		medvt_h264_reset(&st);
		if (medvt_h264_annexb_to_avcc(&st, ps_only, (uint32_t)sizeof(ps_only), out, (uint32_t)sizeof(out),
					      &out_len, &vcl) != 0 ||
		    vcl != 0 || out_len != 0 || !st.param_changed || !st.session_dirty) {
			fprintf(stderr, "FAIL: ps_only packet state mismatch (vcl=%u len=%u chg=%u dirty=%u)\n",
				vcl, out_len, st.param_changed, st.session_dirty);
			return 1;
		}
		if (medvt_h264_annexb_to_avcc(&st, vcl_only, (uint32_t)sizeof(vcl_only), out, (uint32_t)sizeof(out),
					      &out_len, &vcl) != 0 ||
		    vcl != 1u || st.param_changed != 0 || st.session_dirty != 1u) {
			fprintf(stderr, "FAIL: vcl_only after ps_only lost session_dirty (vcl=%u chg=%u dirty=%u)\n",
				vcl, st.param_changed, st.session_dirty);
			return 1;
		}
		st.session_dirty = 0;
		if (medvt_h264_annexb_to_avcc(&st, vcl_only, (uint32_t)sizeof(vcl_only), out, (uint32_t)sizeof(out),
					      &out_len, &vcl) != 0 ||
		    st.session_dirty != 0) {
			fprintf(stderr, "FAIL: session_dirty unexpectedly re-set on unchanged VCL\n");
			return 1;
		}
	}

	/* out == NULL with leading SEI + SPS + PPS + IDR: must skip writes (not return -2), extract SPS/PPS,
	 * set session_dirty, and count VCL NALs cleanly. */
	{
		static const uint8_t sei_and_ps[] = {
			0x00, 0x00, 0x01, 0x06, 0x05, 0x01, 0xAA, 0x80, /* leading SEI */
			0x00, 0x00, 0x00, 0x01, 0x67, 0x42, 0xC0, 0x1E, 0xF4, 0xF2,
			0x00, 0x00, 0x01, 0x68, 0xCE, 0x3C, 0x80,
			0x00, 0x00, 0x01, 0x65, 0x88, 0x84
		};
		medvt_h264_reset(&st);
		if (medvt_h264_annexb_to_avcc(&st, sei_and_ps, (uint32_t)sizeof(sei_and_ps), NULL, 0,
					      &out_len, &vcl) != 0 ||
		    !st.has_sps || !st.has_pps || !st.session_dirty || out_len != 0 || vcl != 1u) {
			fprintf(stderr, "FAIL: out==NULL with leading SEI failed (sps=%u pps=%u dirty=%u len=%u vcl=%u)\n",
				st.has_sps, st.has_pps, st.session_dirty, out_len, vcl);
			return 1;
		}
	}
	return 0;
}

static int test_stream_file(const char *dir, const char *name, uint32_t expect_w, uint32_t expect_h)
{
	char path[1024];
	FILE *f;
	long sz;
	uint8_t *in, *out;
	struct medvt_h264_state st;
	uint32_t out_len = 0, vcl = 0;

	snprintf(path, sizeof(path), "%s/%s", dir, name);
	f = fopen(path, "rb");
	if (!f) {
		fprintf(stderr, "FAIL: cannot open %s\n", path);
		return 1;
	}
	fseek(f, 0, SEEK_END);
	sz = ftell(f);
	fseek(f, 0, SEEK_SET);
	if (sz <= 0) {
		fclose(f);
		fprintf(stderr, "FAIL: empty file %s\n", path);
		return 1;
	}
	in = (uint8_t *)malloc((size_t)sz);
	out = (uint8_t *)malloc((size_t)sz + 4096u);
	if (!in || !out || fread(in, 1, (size_t)sz, f) != (size_t)sz) {
		fclose(f);
		free(in);
		free(out);
		fprintf(stderr, "FAIL: read failed for %s\n", path);
		return 1;
	}
	fclose(f);

	medvt_h264_reset(&st);
	if (medvt_h264_annexb_to_avcc(&st, in, (uint32_t)sz, out, (uint32_t)sz + 4096u, &out_len, &vcl) != 0) {
		fprintf(stderr, "FAIL: %s annexb->avcc failed\n", name);
		free(in);
		free(out);
		return 1;
	}
	if (!st.has_sps || !st.has_pps || vcl == 0 || check_avcc_well_formed(out, out_len, 0) != 0) {
		fprintf(stderr, "FAIL: %s bad output (sps=%u pps=%u vcl=%u out_len=%u)\n",
			name, st.has_sps, st.has_pps, vcl, out_len);
		free(in);
		free(out);
		return 1;
	}
	if ((expect_w && st.width != expect_w) || (expect_h && st.height != expect_h)) {
		fprintf(stderr, "FAIL: %s size %ux%u != expected %ux%u\n", name, st.width, st.height, expect_w, expect_h);
		free(in);
		free(out);
		return 1;
	}
	printf("PASS: %s (%ux%u, sps=%uB pps=%uB vcl=%u avcc=%uB)\n",
	       name, st.width, st.height, st.sps_len, st.pps_len, vcl, out_len);
	free(in);
	free(out);
	return 0;
}

int main(int argc, char **argv)
{
	if (test_synthetic() != 0)
		return 1;
	printf("PASS: synthetic Annex-B -> AVCC framing & error cases\n");
	if (argc > 1) {
		static const struct {
			const char *name;
			uint32_t w, h;
		} streams[] = {
			{"i_cavlc.h264", 0, 0},
			{"i_cabac.h264", 0, 0},
			{"p_cabac.h264", 0, 0},
			{"b_cabac.h264", 0, 0},
			{"hd720.h264", 1280, 720},
			{"odd_250.h264", 250, 0},
			{"slices.h264", 0, 0},
		};
		for (size_t i = 0; i < sizeof(streams) / sizeof(streams[0]); i++) {
			if (test_stream_file(argv[1], streams[i].name, streams[i].w, streams[i].h) != 0)
				return 1;
		}
	}
	return 0;
}
