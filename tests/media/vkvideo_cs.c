/* vkvideo_cs.c - headless unit test for the Vulkan Video H.264 back end's parameter packing and
 * DPB/POC state machine (tools/ctil/resolute/media/medvk.c): no GPU, no FFmpeg.
 * Verifies all 12 streams in tests/media/data/mfx/ parse cleanly via derived mfmt.h into
 * StdVideoH264SequenceParameterSet / PictureParameterSet / DecodeH264PictureInfo.
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Usage: media_vkvideo_cs DATA-DIR (tests/media/data/mfx)
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define VK_NO_PROTOTYPES
#include <vulkan/vulkan.h>

#include "ctilrt.h"
#include "mfmt.h"

uint8_t *CTIL_N(mem);
#if CTIL_SOFT_ALIAS
uint8_t **CTIL_N(fmem_soft);
#endif

int CTIL_N(medvk_headless_parse)(const uint8_t *au, uint32_t n,
				 StdVideoH264SequenceParameterSet *out_sps,
				 StdVideoH264PictureParameterSet *out_pps,
				 StdVideoDecodeH264PictureInfo *out_pic,
				 uint32_t *out_refs, uint32_t *out_slices);
uint32_t CTIL_N(medvk_test_hevc_st_rps_use_delta)(const struct mfmt_h265_sps *sps, uint32_t rps_idx);

struct pkt { uint32_t at, n; };

static const char *const streams[] = {
	"i_cavlc.h264", "i_cabac.h264", "p_cavlc.h264", "p_cabac.h264",
	"b_cabac.h264", "b_tempo.h264", "odd_98.h264", "odd_250.h264",
	"cqm.h264", "cqm_own.h264", "slices.h264", "hd720.h264"
};

static uint8_t *read_file(const char *dir, const char *name, uint32_t *out_n)
{
	char path[1024];
	FILE *fp;
	long sz;
	uint8_t *p;
	snprintf(path, sizeof path, "%s/%s", dir, name);
	fp = fopen(path, "rb");
	if (!fp)
		return NULL;
	fseek(fp, 0, SEEK_END);
	sz = ftell(fp);
	fseek(fp, 0, SEEK_SET);
	if (sz <= 0) {
		fclose(fp);
		return NULL;
	}
	p = (uint8_t *)calloc(1, (size_t)sz + 64);
	if (!p || fread(p, 1, (size_t)sz, fp) != (size_t)sz) {
		free(p);
		fclose(fp);
		return NULL;
	}
	fclose(fp);
	*out_n = (uint32_t)sz;
	return p;
}

static int split_aus(const uint8_t *buf, uint32_t len, struct pkt *out, int max)
{
	uint32_t at = 0, unit = 0, ulen = 0, start = 0;
	int count = 0, slice = 0;
	while (mfmt_h264_annexb_next(buf, len, &at, &unit, &ulen)) {
		int type = buf[unit] & 31;
		int first_mb0 = ulen > 1 && (buf[unit + 1] & 0x80);
		uint32_t prefix = unit >= 4 && buf[unit - 4] == 0 ? unit - 4 : unit - 3;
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
			out[count].n = len - start;
		}
		count++;
	}
	return count;
}

int main(int argc, char **argv)
{
	const char *dir = argc > 1 ? argv[1] : "tests/media/data/mfx";
	size_t si;
	int fail = 0;
	for (si = 0; si < sizeof streams / sizeof streams[0]; si++) {
		uint32_t n = 0;
		uint8_t *buf = read_file(dir, streams[si], &n);
		struct pkt aus[512];
		int na, i, pics = 0, max_refs = 0, max_slices = 0, saw_idr = 0;
		StdVideoH264SequenceParameterSet sps;
		StdVideoH264PictureParameterSet pps;
		StdVideoDecodeH264PictureInfo pic;
		if (!buf) {
			fprintf(stderr, "FAIL %s: cannot open in %s\n", streams[si], dir);
			return 1;
		}
		na = split_aus(buf, n, aus, 512);
		CTIL_N(medvk_headless_parse)(NULL, 0, NULL, NULL, NULL, NULL, NULL);
		for (i = 0; i < na; i++) {
			uint32_t refs = 0, slices = 0;
			int r = CTIL_N(medvk_headless_parse)(buf + aus[i].at, aus[i].n,
							     &sps, &pps, &pic, &refs, &slices);
			if (r < 0) {
				fprintf(stderr, "FAIL %s au %d: parse error\n", streams[si], i);
				fail++;
				break;
			}
			if (r == 1) {
				pics++;
				if (pic.flags.IdrPicFlag)
					saw_idr = 1;
				if ((int)refs > max_refs)
					max_refs = (int)refs;
				if ((int)slices > max_slices)
					max_slices = (int)slices;
			}
		}
		if (pics == 0 || !saw_idr) {
			fprintf(stderr, "FAIL %s: pics=%d idr=%d\n", streams[si], pics, saw_idr);
			fail++;
		} else if (strcmp(streams[si], "slices.h264") == 0 && max_slices < 4) {
			fprintf(stderr, "FAIL %s: expected >=4 slices/pic, got %d\n", streams[si], max_slices);
			fail++;
		} else if ((streams[si][0] == 'p' || streams[si][0] == 'b') && max_refs == 0) {
			fprintf(stderr, "FAIL %s: expected active refs > 0\n", streams[si]);
			fail++;
		} else {
			printf("PASS %-14s pics=%2d max_refs=%d max_slices=%d mbs=%ux%u cabac=%u\n",
			       streams[si], pics, max_refs, max_slices,
			       sps.pic_width_in_mbs_minus1 + 1u,
			       sps.pic_height_in_map_units_minus1 + 1u,
			       pps.flags.entropy_coding_mode_flag);
		}
		free(buf);
	}
	/* Verify HEVC StdVideoH265ShortTermRefPicSet::use_delta_flag sets bit when used_by_curr_pic_flag == 1 */
	{
		static struct mfmt_h265_sps hsps;
		uint32_t ud;
		memset(&hsps, 0, sizeof hsps);
		hsps.num_short_term_ref_pic_sets = 2;
		hsps.st_rps_inter_pred[1] = 1;
		hsps.st_rps_used_by_curr[1][0] = 1;
		hsps.st_rps_use_delta[1][0] = 0; /* inferred 1 per H.265 7.4.8 */
		hsps.st_rps_used_by_curr[1][1] = 0;
		hsps.st_rps_use_delta[1][1] = 1;
		hsps.st_rps_used_by_curr[1][2] = 0;
		hsps.st_rps_use_delta[1][2] = 0;
		ud = CTIL_N(medvk_test_hevc_st_rps_use_delta)(&hsps, 1);
		if (ud != 0x3u) {
			fprintf(stderr, "FAIL hevc use_delta_flag: got=0x%x want=0x3\n", ud);
			fail++;
		} else {
			printf("PASS hevc_st_rps_use_delta (0x%x)\n", ud);
		}
	}
	if (fail) {
		fprintf(stderr, "media_vkvideo_cs: %d failures\n", fail);
		return 1;
	}
	printf("PASS: media_vkvideo_cs (all 12 streams packed cleanly, zero FFmpeg)\n");
	return 0;
}
