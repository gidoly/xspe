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

int main(int argc, char **argv)
{
	test_unsupported_profiles();
	test_scaling_lists();
	if (argc > 1)
		test_real_hevc_stream(argv[1]);
	if (g_fail) {
		fprintf(stderr, "media_dx12_hevc_pack: %d failures\n", g_fail);
		return 1;
	}
	printf("media_dx12_hevc_pack: PASS\n");
	return 0;
}
