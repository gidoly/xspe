/* dx12_hevc_pack.c - headless unit test for med_hevc.h (H.265 POC/RPS/DPB + DXVA/Vulkan packing).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Zero GPU, zero FFmpeg:
 *   1. Compile-time ABI sizeof checks against <dxva.h> (DXVA_PicParams_HEVC, DXVA_Qmatrix_HEVC, DXVA_Slice_HEVC_Short).
 *   2. Neon Guard #2: rejects >8-bit (Main10) and non-4:2:0 profiles with MED_HEVC_ERR_UNSUPPORTED.
 *   3. Verifies ITU-T H.265 8.3.1 POC, 8.3.2 RPS (RefPicSetStCurrBefore/After/LtCurr), 16-slot DPB,
 *      B-frame reorder queue output order, and Vulkan direct DPB slot indices on real hevc_main_b.h265.
 *   4. Verifies scaling list derivation (default + pred_matrix_id_delta + custom DC).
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

#include "med_hevc.h"

#ifdef _WIN32
typedef char dxva_chk_hevc_pp[sizeof(struct med_hevc_dxva_pic_params) == sizeof(DXVA_PicParams_HEVC) ? 1 : -1];
typedef char dxva_chk_hevc_qm[sizeof(struct med_hevc_dxva_qmatrix) == sizeof(DXVA_Qmatrix_HEVC) ? 1 : -1];
typedef char dxva_chk_hevc_sl[sizeof(struct med_hevc_dxva_slice_short) == sizeof(DXVA_Slice_HEVC_Short) ? 1 : -1];
#endif

static int g_fail = 0;

#define CHECK(cond, msg)                                                                                   \
	do {                                                                                               \
		if (!(cond)) {                                                                             \
			fprintf(stderr, "FAIL (%s:%d): %s\n", __FILE__, __LINE__, (msg));                  \
			g_fail++;                                                                          \
		}                                                                                          \
	} while (0)

struct pkt {
	uint32_t at, n;
};

static int split_hevc_aus(const uint8_t *p, uint32_t n, struct pkt *out, int max)
{
	uint32_t at = 0, unit = 0, len = 0, start = 0;
	int count = 0, slice = 0;
	while (mfmt_h265_annexb_next(p, n, &at, &unit, &len)) {
		uint32_t type = (p[unit] >> 1) & 0x3Fu;
		int first_slice = len > 2 && ((p[unit + 2] & 0x80u) != 0);
		uint32_t prefix = unit >= 4 && p[unit - 4] == 0 ? unit - 4 : unit - 3;
		int vcl = type <= 31u;
		if (slice && ((type >= 32u && type <= 35u) || (vcl && first_slice))) {
			if (count < max) {
				out[count].at = start;
				out[count].n = prefix - start;
			}
			count++;
			start = prefix;
			slice = 0;
		}
		slice |= vcl;
	}
	if (slice) {
		if (count < max) {
			out[count].at = start;
			out[count].n = n - start;
		}
		count++;
	}
	return count;
}

static void test_unsupported_profiles(void)
{
	struct mfmt_h265_sps sps;
	memset(&sps, 0, sizeof sps);
	sps.chroma_format_idc = 1;
	sps.ptl_general_profile_idc = 1;
	CHECK(med_hevc_sps_supported(&sps) == 0, "Main 8-bit 4:2:0 supported");

	sps.bit_depth_luma_minus8 = 2; /* 10-bit */
	CHECK(med_hevc_sps_supported(&sps) == MED_HEVC_ERR_UNSUPPORTED, "10-bit luma rejected as UNSUPPORTED");

	sps.bit_depth_luma_minus8 = 0;
	sps.chroma_format_idc = 2; /* 4:2:2 */
	CHECK(med_hevc_sps_supported(&sps) == MED_HEVC_ERR_UNSUPPORTED, "4:2:2 rejected as UNSUPPORTED");
}

static void test_scaling_lists(void)
{
	static struct mfmt_h265_sps sps;
	static struct mfmt_h265_pps pps;
	struct med_hevc_dxva_qmatrix qm;
	int k;

	memset(&sps, 0, sizeof sps);
	memset(&pps, 0, sizeof pps);
	sps.scaling_list_enabled_flag = 1;
	med_hevc_derive_scaling(&sps, &pps, &qm);
	CHECK(qm.ucScalingLists0[0][0] == 16 && qm.ucScalingLists1[0][63] == 115 && qm.ucScalingLists1[3][63] == 91,
	      "default H.265 scaling lists");
	CHECK(qm.ucScalingListDCCoefSizeID2[0] == 16 && qm.ucScalingListDCCoefSizeID3[1] == 16, "default DC == 16");

	pps.pps_scaling_list_data_present_flag = 1;
	pps.sl_pred_mode_flag[0][0] = 1;
	for (k = 0; k < 16; k++)
		pps.sl_scaling_list[0][0][k] = 42;
	pps.sl_pred_mode_flag[0][1] = 0;
	pps.sl_pred_matrix_id_delta[0][1] = 1; /* copy from mid 0 */
	pps.sl_pred_mode_flag[2][0] = 1;
	pps.sl_dc_coef_minus8[2][0] = 24; /* DC = 32 */
	for (k = 0; k < 64; k++)
		pps.sl_scaling_list[2][0][k] = 55;
	med_hevc_derive_scaling(&sps, &pps, &qm);
	CHECK(qm.ucScalingLists0[0][0] == 42 && qm.ucScalingLists0[1][0] == 42, "PPS custom + delta copy scaling list");
	CHECK(qm.ucScalingListDCCoefSizeID2[0] == 32 && qm.ucScalingLists2[0][10] == 55, "PPS custom DC & 16x16 list");
}

static void test_real_hevc_stream(const char *dir)
{
	char path[1024];
	FILE *fp;
	long sz;
	uint8_t *buf;
	struct pkt aus[64];
	int nau, i, nout = 0;
	int32_t out_pocs[64];
	int saw_st_before = 0, saw_st_after = 0;
	static struct med_hevc_ctx ctx;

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

	nau = split_hevc_aus(buf, (uint32_t)sz, aus, 64);
	CHECK(nau == 8, "hevc_main_b.h265 has 8 access units");

	med_hevc_init(&ctx);
	for (i = 0; i < nau; i++) {
		int pr = med_hevc_parse_au(&ctx, buf + aus[i].at, aus[i].n);
		int sl;
		CHECK(pr == 1, "parse AU succeeds");
		if (pr == 1) {
			const struct med_hevc_pic_work *w = &ctx.work;
			CHECK(w->coded_w == 256 && w->coded_h == 192, "coded dims 256x192");
			CHECK(w->pp.PicWidthInMinCbsY == 32 && w->pp.PicHeightInMinCbsY == 24, "PicWidth/HeightInMinCbsY");
			CHECK(w->nslices >= 1 && w->bitstream_bytes > 0, "short slice packed");
			if (w->pp.RefPicSetStCurrBefore[0] != MED_HEVC_NO_REF) {
				uint8_t ri = w->pp.RefPicSetStCurrBefore[0];
				CHECK(ri < 15 && w->vk_st_before[0] == (w->pp.RefPicList[ri].bPicEntry & 0x7Fu),
				      "DXVA RefPicSetStCurrBefore matches Vulkan direct DPB slot");
				saw_st_before = 1;
			}
			if (w->pp.RefPicSetStCurrAfter[0] != MED_HEVC_NO_REF) {
				uint8_t ri = w->pp.RefPicSetStCurrAfter[0];
				CHECK(ri < 15 && w->vk_st_after[0] == (w->pp.RefPicList[ri].bPicEntry & 0x7Fu),
				      "DXVA RefPicSetStCurrAfter matches Vulkan direct DPB slot");
				saw_st_after = 1;
			}
		}
		while ((sl = med_hevc_next_out(&ctx, 0)) >= 0)
			out_pocs[nout++] = ctx.slots[sl].poc;
	}
	{
		int sl;
		while ((sl = med_hevc_next_out(&ctx, 1)) >= 0)
			out_pocs[nout++] = ctx.slots[sl].poc;
	}
	CHECK(saw_st_before && saw_st_after, "B-frame stream exercises both StCurrBefore and StCurrAfter");
	CHECK(nout == 8, "all 8 reordered frames emitted");
	for (i = 0; i < nout; i++)
		CHECK(out_pocs[i] == i, "display order POC is strictly 0..7");
	free(buf);
}

static void test_cra_bla_and_dpb_safety(void)
{
	static struct med_hevc_ctx ctx;
	uint8_t au[128];
	uint32_t n;
	int pr;

	med_hevc_init(&ctx);
	/* Seed a valid SPS/PPS (8-bit POC LSB -> max_poc_lsb = 256, 256x192, 0 ST RPS) */
	ctx.sps_ok[0] = 1;
	ctx.sps[0].chroma_format_idc = 1;
	ctx.sps[0].ptl_general_profile_idc = 1;
	ctx.sps[0].pic_width_in_luma_samples = 256;
	ctx.sps[0].pic_height_in_luma_samples = 192;
	ctx.sps[0].width = 256;
	ctx.sps[0].height = 192;
	ctx.sps[0].pic_size_in_ctbs_y = 12;
	ctx.sps[0].log2_max_pic_order_cnt_lsb_minus4 = 4; /* 8 bits -> 256 */
	ctx.pps_ok[0] = 1;
	ctx.pps[0].pps_seq_parameter_set_id = 0;

	/* Seed prior state: epoch=1, prev_poc_msb=256, prev_poc_lsb=10, slot 0 holds ref POC=266 in epoch 1 */
	ctx.epoch = 1;
	ctx.prev_poc_msb = 256;
	ctx.prev_poc_lsb = 10;
	ctx.slots[0].used = 1;
	ctx.slots[0].ref = 1;
	ctx.slots[0].poc = 266;
	ctx.slots[0].epoch = 1;

	/* 1. CRA_NUT (nal_unit_type = 21) with poc_lsb = 12: open-GOP must NOT bump epoch!
	 *    Header: 00 00 01, (21<<1)=0x2A, 0x01.
	 *    RBSP bits: first_slice=1, no_output_prior=0, pps_id=0(1), slice_type=2(I:011), poc_lsb=12(00001100),
	 *               st_rps_sps=0, num_neg=1(010), num_pos=0(1), delta_s0_m1=1(010 -> -2), used_s0=1 ->
	 *               1 0 1 011 00001100 0 010 1 010 1 + rbsp_stop(1)
	 *    Bytes: 10101100=0xAC, 00110000=0x30, 10101011=0xAB */
	n = 0;
	au[n++] = 0x00; au[n++] = 0x00; au[n++] = 0x01;
	au[n++] = (uint8_t)(21u << 1); au[n++] = 0x01;
	au[n++] = 0xAC; au[n++] = 0x30; au[n++] = 0xAB;
	pr = med_hevc_parse_au(&ctx, au, n);
	CHECK(pr == 1, "CRA AU parsed");
	CHECK(ctx.epoch == 1, "CRA must NOT bump epoch (open-GOP)");
	CHECK(ctx.work.poc == 268, "CRA POC derives from prev_poc_msb (256 + 12 = 268)");
	CHECK(ctx.work.pp.RefPicSetStCurrBefore[0] != MED_HEVC_NO_REF, "CRA retains open-GOP ref POC 266 in epoch 1");

	/* 2. BLA_W_LP (nal_unit_type = 16) with poc_lsb = 14: must reset poc_msb = 0 AND bump epoch!
	 *    Header: 00 00 01, (16<<1)=0x20, 0x01.
	 *    RBSP bits: first_slice=1, no_output_prior=0, pps_id=0(1), slice_type=2(011), poc_lsb=14(00001110),
	 *               st_rps_sps=0, num_neg=0(1), num_pos=0(1) + stop(1)
	 *    Bytes: 10101100=0xAC, 00111001=0x39, 11000000=0xC0 */
	n = 0;
	au[n++] = 0x00; au[n++] = 0x00; au[n++] = 0x01;
	au[n++] = (uint8_t)(16u << 1); au[n++] = 0x01;
	au[n++] = 0xAC; au[n++] = 0x39; au[n++] = 0xC0;
	pr = med_hevc_parse_au(&ctx, au, n);
	CHECK(pr == 1, "BLA AU parsed");
	CHECK(ctx.epoch == 2, "BLA bumps epoch");
	CHECK(ctx.work.poc == 14, "BLA resets poc_msb = 0 (POC == poc_lsb == 14)");

	/* 3. Safe DPB eviction: when all max_slots are active refs or pinned, alloc_slot returns -1 (never 0) */
	med_hevc_init(&ctx);
	ctx.max_slots = 3;
	ctx.slots[0].used = 1; ctx.slots[0].ref = 1;
	ctx.slots[1].used = 1; ctx.slots[1].ref = 1;
	ctx.slots[2].used = 1; ctx.slots[2].ref = 0;
	ctx.pinned_slot = 2;
	CHECK(med_hevc_alloc_slot(&ctx, 3) == -1, "alloc_slot returns -1 when all slots are ref or pinned");
}

int main(int argc, char **argv)
{
	test_unsupported_profiles();
	test_scaling_lists();
	test_cra_bla_and_dpb_safety();
	if (argc > 1)
		test_real_hevc_stream(argv[1]);
	if (g_fail) {
		fprintf(stderr, "media_dx12_hevc_pack: %d failures\n", g_fail);
		return 1;
	}
	printf("media_dx12_hevc_pack: PASS\n");
	return 0;
}
