/* dx12_h264_pack.c - headless unit test for meddx12_h264.h (DXVA2 / D3D12Video H.264 packing over mfmt.h).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Runs with zero GPU hardware and zero FFmpeg: verifies exact DXVA struct ABI sizes, DPB/POC ordering,
 * RefFrameList population, scaling matrix derivation, crop dimensions, and short-slice packing across all
 * 12 H.264 streams in tests/media/data/mfx/.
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

#include "meddx12_h264.h"

#ifdef _WIN32
typedef char dxva_chk_pp[sizeof(struct meddx12_h264_pic_params) == sizeof(DXVA_PicParams_H264) ? 1 : -1];
typedef char dxva_chk_qm[sizeof(struct meddx12_h264_qmatrix) == sizeof(DXVA_Qmatrix_H264) ? 1 : -1];
typedef char dxva_chk_sl[sizeof(struct meddx12_h264_slice_short) == sizeof(DXVA_Slice_H264_Short) ? 1 : -1];
#endif

static const char *const streams[] = {
	"i_cavlc.h264", "i_cabac.h264", "p_cavlc.h264", "p_cabac.h264", "b_cabac.h264", "b_tempo.h264",
	"odd_98.h264", "odd_250.h264", "cqm.h264", "cqm_own.h264", "slices.h264", "hd720.h264",
};

struct pkt {
	uint32_t at, n;
};

static int split_h264_aus(const uint8_t *p, uint32_t n, struct pkt *out, int max)
{
	uint32_t at = 0, unit = 0, len = 0, start = 0;
	int count = 0, slice = 0;
	while (mfmt_h264_annexb_next(p, n, &at, &unit, &len)) {
		int type = p[unit] & 31, first_mb0 = len > 1 && (p[unit + 1] & 0x80);
		uint32_t prefix = unit >= 4 && p[unit - 4] == 0 ? unit - 4 : unit - 3;
		int vcl = type == 1 || type == 5;
		if (slice && ((type >= 6 && type <= 9) || (vcl && first_mb0))) {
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

static uint8_t *read_all(const char *dir, const char *name, uint32_t *out_n)
{
	char path[1024];
	FILE *fp;
	long sz;
	uint8_t *buf;
	snprintf(path, sizeof path, "%s/%s", dir, name);
	fp = fopen(path, "rb");
	if (!fp)
		return NULL;
	fseek(fp, 0, SEEK_END);
	sz = ftell(fp);
	fseek(fp, 0, SEEK_SET);
	buf = (uint8_t *)malloc((size_t)sz + 64u);
	if (!buf || fread(buf, 1, (size_t)sz, fp) != (size_t)sz) {
		free(buf);
		fclose(fp);
		return NULL;
	}
	memset(buf + sz, 0, 64u);
	fclose(fp);
	*out_n = (uint32_t)sz;
	return buf;
}

static int test_h264_spec_regressions(const char *dir)
{
	/* 1. ITU-T H.264 Table 7-2 Fall-back Rule B: PPS overrides i=0/3 and omits i=1,2/4,5. */
	{
		static struct mfmt_h264_sps sps;
		static struct mfmt_h264_pps pps;
		struct meddx12_h264_qmatrix qm;
		int i, k;
		memset(&sps, 0, sizeof sps);
		memset(&pps, 0, sizeof pps);
		sps.seq_scaling_matrix_present_flag = 1;
		for (i = 0; i < 8; i++) {
			sps.seq_scaling_list_present_flag[i] = 1;
			for (k = 0; k < 64; k++)
				sps.sl_scaling_list[i][k] = 10 + i * 10;
		}
		pps.pic_scaling_matrix_present_flag = 1;
		pps.transform_8x8_mode_flag = 1;
		pps.pic_scaling_list_present_flag[0] = 1;
		pps.pic_scaling_list_present_flag[3] = 1;
		for (k = 0; k < 16; k++) {
			pps.sl_scaling_list[0][k] = 77;
			pps.sl_scaling_list[3][k] = 88;
		}
		meddx12_h264_scaling(&sps, &pps, &qm);
		if (qm.bScalingLists4x4[0][0] != 77 || qm.bScalingLists4x4[1][0] != 77 ||
		    qm.bScalingLists4x4[2][0] != 77 || qm.bScalingLists4x4[3][0] != 88 ||
		    qm.bScalingLists4x4[4][0] != 88 || qm.bScalingLists4x4[5][0] != 88 ||
		    qm.bScalingLists8x8[0][0] != 70 || qm.bScalingLists8x8[1][0] != 80) {
			fprintf(stderr, "dx12_h264_pack: Table 7-2 Fall-back Rule B failed "
				"(4x4=%u,%u,%u,%u,%u,%u 8x8=%u,%u)\n",
				qm.bScalingLists4x4[0][0], qm.bScalingLists4x4[1][0],
				qm.bScalingLists4x4[2][0], qm.bScalingLists4x4[3][0],
				qm.bScalingLists4x4[4][0], qm.bScalingLists4x4[5][0],
				qm.bScalingLists8x8[0][0], qm.bScalingLists8x8[1][0]);
			return -1;
		}
	}

	/* 2. POC type 2: prev_frame_num must update on non-reference pictures (8.2.1.2/3) +
	 *    StatusReportFeedbackNumber must never wrap to 0. */
	{
		static struct meddx12_h264_ctx ctx;
		struct mfmt_h264_slice_header sh;
		meddx12_h264_init(&ctx);
		ctx.have_sps[0] = 1;
		ctx.have_pps[0] = 1;
		ctx.sps[0].pic_order_cnt_type = 2;
		ctx.sps[0].log2_max_frame_num_minus4 = 0; /* max_fn = 16 */
		ctx.sps[0].frame_mbs_only_flag = 1;
		ctx.sps[0].width = 16;
		ctx.sps[0].height = 16;
		ctx.as = &ctx.sps[0];
		ctx.ap = &ctx.pps[0];
		ctx.width_mbs = 1;
		ctx.height_mbs = 1;
		ctx.cur = 0;
		ctx.cur_nal_ref_idc = 0; /* non-reference picture */
		ctx.in_pic = 1;
		ctx.work.nslices = 1;
		ctx.first_sh.frame_num = 15;
		ctx.status_num = UINT32_MAX;
		if (meddx12_h264_finish_pic(&ctx) != 1) {
			fprintf(stderr, "dx12_h264_pack: POC type 2 finish_pic failed\n");
			return -1;
		}
		if (ctx.prev_frame_num != 15) {
			fprintf(stderr, "dx12_h264_pack: prev_frame_num not updated for non-ref pic (got %u)\n",
				ctx.prev_frame_num);
			return -1;
		}
		if (ctx.work.pp.StatusReportFeedbackNumber == 0) {
			fprintf(stderr, "dx12_h264_pack: StatusReportFeedbackNumber wrapped to 0\n");
			return -1;
		}
		memset(&sh, 0, sizeof sh);
		sh.frame_num = 0; /* wrapped past 15 -> fn_offset must advance by 16 */
		meddx12_h264_poc(&ctx, &sh, 1, &ctx.slot[1]);
		if (ctx.fn_offset != 16 || ctx.slot[1].poc != 32) {
			fprintf(stderr, "dx12_h264_pack: POC type 2 wrap failed (fn_offset=%d poc=%d)\n",
				ctx.fn_offset, ctx.slot[1].poc);
			return -1;
		}
	}

	/* 3. Unvalidated / out-of-bounds crop dimensions must be rejected cleanly. */
	{
		uint32_t fsz = 0;
		uint8_t *buf = read_all(dir, "p_cavlc.h264", &fsz);
		struct pkt aus[16];
		static struct meddx12_h264_ctx ctx;
		int nau;
		if (!buf)
			return -1;
		nau = split_h264_aus(buf, fsz, aus, 16);
		if (nau < 2) {
			free(buf);
			return -1;
		}
		meddx12_h264_init(&ctx);
		if (meddx12_h264_parse_au(&ctx, buf + aus[0].at, aus[0].n) != 1) {
			free(buf);
			return -1;
		}
		/* Clear slot 0 so second AU has room, then corrupt SPS crop bounds. */
		ctx.slot[0].out = 0;
		ctx.slot[0].ref = 0;
		ctx.sps[0].frame_cropping_flag = 1;
		ctx.sps[0].frame_crop_left_offset = 10000;
		if (meddx12_h264_parse_au(&ctx, buf + aus[1].at, aus[1].n) != -1) {
			fprintf(stderr, "dx12_h264_pack: expected -1 for OOB crop_x\n");
			free(buf);
			return -1;
		}
		ctx.sps[0].frame_crop_left_offset = 0;
		ctx.sps[0].width = 0;
		if (meddx12_h264_parse_au(&ctx, buf + aus[1].at, aus[1].n) != -1) {
			fprintf(stderr, "dx12_h264_pack: expected -1 for zero width\n");
			free(buf);
			return -1;
		}
		free(buf);
	}
	return 0;
}

int main(int argc, char **argv)
{
	const char *dir = argc > 1 ? argv[1] : ".";
	size_t si;
	int total_pics = 0;

	if (sizeof(struct meddx12_h264_pic_params) != 1040 ||
	    sizeof(struct meddx12_h264_qmatrix) != 224 ||
	    sizeof(struct meddx12_h264_slice_short) != 10) {
		fprintf(stderr, "dx12_h264_pack: ABI size mismatch\n");
		return 1;
	}

	for (si = 0; si < sizeof(streams) / sizeof(streams[0]); si++) {
		const char *name = streams[si];
		uint32_t fsz = 0;
		uint8_t *buf = read_all(dir, name, &fsz);
		struct pkt aus[256];
		static struct meddx12_h264_ctx ctx;
		int nau, i, pics = 0, out_cnt = 0;
		uint32_t max_slices = 0, max_refs = 0, prev_status = 0;
		int saw_nonflat_qm = 0;
		uint32_t last_epoch = 0;
		int32_t last_poc = -2147483647 - 1;

		if (!buf) {
			fprintf(stderr, "dx12_h264_pack: cannot read %s/%s\n", dir, name);
			return 1;
		}
		nau = split_h264_aus(buf, fsz, aus, 256);
		if (nau <= 0) {
			fprintf(stderr, "dx12_h264_pack: %s has no AUs\n", name);
			free(buf);
			return 1;
		}
		meddx12_h264_init(&ctx);

		for (i = 0; i < nau; i++) {
			int r = meddx12_h264_parse_au(&ctx, buf + aus[i].at, aus[i].n);
			int oi;
			if (r < 0) {
				fprintf(stderr, "dx12_h264_pack: %s AU %d parse failed\n", name, i);
				free(buf);
				return 1;
			}
			if (r > 0) {
				const struct meddx12_h264_pic_work *w = &ctx.work;
				uint32_t k, refs = 0;
				pics++;
				if (w->pp.ContinuationFlag != 1 || !(w->pp.wBitFields & (1u << 11))) {
					fprintf(stderr, "dx12_h264_pack: %s bad flags\n", name);
					free(buf);
					return 1;
				}
				if (w->pp.StatusReportFeedbackNumber <= prev_status) {
					fprintf(stderr, "dx12_h264_pack: %s non-monotonic status number\n", name);
					free(buf);
					return 1;
				}
				prev_status = w->pp.StatusReportFeedbackNumber;
				if (w->nslices > max_slices)
					max_slices = w->nslices;
				for (k = 0; k < w->nslices; k++) {
					if (k > 0 && w->slices[k].BSNALunitDataLocation <= w->slices[k - 1].BSNALunitDataLocation) {
						fprintf(stderr, "dx12_h264_pack: %s non-increasing slice offset\n", name);
						free(buf);
						return 1;
					}
				}
				for (k = 0; k < 16; k++)
					if (w->pp.RefFrameList[k] != 0xFFu) {
						refs++;
						if (((w->pp.UsedForReferenceFlags >> (2 * k)) & 3u) != 3u) {
							fprintf(stderr, "dx12_h264_pack: %s ref flag mismatch\n", name);
							free(buf);
							return 1;
						}
					}
				if (refs > max_refs)
					max_refs = refs;
				for (k = 0; k < 16; k++)
					if (w->qm.bScalingLists4x4[0][k] != 16)
						saw_nonflat_qm = 1;
			}
			while ((oi = meddx12_h264_next_out(&ctx, 0)) >= 0) {
				if (ctx.slot[oi].epoch == last_epoch && ctx.slot[oi].poc < last_poc) {
					fprintf(stderr, "dx12_h264_pack: %s out-of-order POC\n", name);
					free(buf);
					return 1;
				}
				last_epoch = ctx.slot[oi].epoch;
				last_poc = ctx.slot[oi].poc;
				ctx.slot[oi].out = 0;
				out_cnt++;
			}
		}
		while (1) {
			int oi = meddx12_h264_next_out(&ctx, 1);
			if (oi < 0)
				break;
			if (ctx.slot[oi].epoch == last_epoch && ctx.slot[oi].poc < last_poc) {
				fprintf(stderr, "dx12_h264_pack: %s flush out-of-order POC\n", name);
				free(buf);
				return 1;
			}
			last_epoch = ctx.slot[oi].epoch;
			last_poc = ctx.slot[oi].poc;
			ctx.slot[oi].out = 0;
			out_cnt++;
		}

		if (pics == 0 || out_cnt != pics) {
			fprintf(stderr, "dx12_h264_pack: %s pics=%d out=%d\n", name, pics, out_cnt);
			free(buf);
			return 1;
		}
		if (strcmp(name, "slices.h264") == 0 && max_slices < 2) {
			fprintf(stderr, "dx12_h264_pack: slices.h264 expected >=2 slices, got %u\n", max_slices);
			free(buf);
			return 1;
		}
		if ((strcmp(name, "b_cabac.h264") == 0 || strcmp(name, "b_tempo.h264") == 0) && max_refs < 2) {
			fprintf(stderr, "dx12_h264_pack: %s expected >=2 refs, got %u\n", name, max_refs);
			free(buf);
			return 1;
		}
		if ((strcmp(name, "cqm.h264") == 0 || strcmp(name, "cqm_own.h264") == 0) && !saw_nonflat_qm) {
			fprintf(stderr, "dx12_h264_pack: %s expected non-flat qmatrix\n", name);
			free(buf);
			return 1;
		}
		if (strcmp(name, "odd_98.h264") == 0 && ctx.work.cropped_w != 98) {
			fprintf(stderr, "dx12_h264_pack: odd_98 cropped_w=%u\n", ctx.work.cropped_w);
			free(buf);
			return 1;
		}
		if (strcmp(name, "odd_250.h264") == 0 && ctx.work.cropped_w != 250) {
			fprintf(stderr, "dx12_h264_pack: odd_250 cropped_w=%u\n", ctx.work.cropped_w);
			free(buf);
			return 1;
		}
		printf("  %-14s %2d pics, max_slices=%u, max_refs=%u, %ux%u OK\n",
		       name, pics, max_slices, max_refs, ctx.work.cropped_w, ctx.work.cropped_h);
		total_pics += pics;
		free(buf);
	}
	if (test_h264_spec_regressions(dir) < 0)
		return 1;
	printf("dx12_h264_pack: PASS (12 streams, %d pics, spec regressions OK, PicParams=%zu Qmatrix=%zu SliceShort=%zu)\n",
	       total_pics, sizeof(struct meddx12_h264_pic_params), sizeof(struct meddx12_h264_qmatrix),
	       sizeof(struct meddx12_h264_slice_short));
	return 0;
}
