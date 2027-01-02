/* dx12_vp9_pack.c - headless unit test for med_vp9.h (VP9 8-slot DPB, SNXV stripping, DXVA2/D3D12Video packing).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Zero GPU, zero FFmpeg: verifies compile-time ABI match with <dxva.h>, 8-slot DPB tracking,
 * show_existing_frame zero-submit re-emission, SNXV UsePrevFrameMvs & reset_frame_context=3,
 * Neon Guard #2 (Profile 2/3 10/12-bit -> MED_VP9_UNSUPPORTED), and Annex B superframe splitting.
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

#include "med_vp9.h"

#ifdef _WIN32
typedef char dxva_vp9_chk_pp[sizeof(struct med_vp9_dxva_pic_params) == sizeof(DXVA_PicParams_VP9) ? 1 : -1];
typedef char dxva_vp9_chk_sl[sizeof(struct med_vp9_dxva_slice_short) == sizeof(DXVA_Slice_VPx_Short) ? 1 : -1];
typedef char dxva_vp9_chk_sg[sizeof(struct med_vp9_seg) == sizeof(DXVA_segmentation_VP9) ? 1 : -1];
#endif

static int g_fail = 0;

#define CHECK(cond, msg)                                                                        \
	do {                                                                                    \
		if (!(cond)) {                                                                  \
			fprintf(stderr, "FAIL: %s (%s:%d)\n", (msg), __FILE__, __LINE__);       \
			g_fail++;                                                               \
		}                                                                               \
	} while (0)

/* Real 32x32 VP9 clip: keyframe (40 B) + inter frame (15 B). */
static const uint8_t vp9_frame0[40] = {
	0x82, 0x49, 0x83, 0x42, 0x00, 0x01, 0xf0, 0x01, 0xf6, 0x00, 0x38, 0x24, 0x1c, 0x18,
	0x42, 0x00, 0x00, 0x30, 0x60, 0x00, 0x00, 0x10, 0xdf, 0xff, 0xf9, 0xa6, 0x57, 0xff,
	0xff, 0xff, 0xfa, 0x65, 0xaf, 0xff, 0xff, 0xff, 0xfd, 0x8a, 0x60, 0x00
};
static const uint8_t vp9_frame1[15] = {
	0x86, 0x00, 0x40, 0x92, 0x9c, 0x00, 0x49, 0x40, 0x00, 0x03, 0x20, 0x00, 0x00, 0x43, 0x40
};

static void test_dpb_and_show_existing(void)
{
	struct med_vp9_ctx ctx;
	struct med_vp9_work w;
	uint8_t se_pkt[1] = {0x88u}; /* show_existing_frame = 1, idx = 0 */
	int i, kf_slot, inter_slot;

	med_vp9_init(&ctx, 10);

	/* Frame 0: Keyframe -> occupies slot 0, refreshes all 8 ref_map entries */
	CHECK(med_vp9_parse_and_pack(&ctx, vp9_frame0, sizeof(vp9_frame0), 0, 0, 0, &w) == MED_VP9_OK,
	      "pack keyframe");
	CHECK(w.needs_submit == 1 && w.show_frame == 1 && w.show_existing == 0, "kf submit & show");
	CHECK(w.pp.width == 32 && w.pp.height == 32, "kf pp 32x32");
	CHECK(w.pp.CurrPic.bPicEntry == (uint8_t)w.cur_slot, "kf CurrPic");
	CHECK(w.pp.frame_refs[0].bPicEntry == 0xFFu, "kf frame_refs invalid");
	CHECK(w.sl.BSNALunitDataLocation == 0 && w.sl.SliceBytesInBuffer == sizeof(vp9_frame0), "kf slice");
	kf_slot = w.cur_slot;
	med_vp9_commit(&ctx, &w);
	for (i = 0; i < 8; i++)
		CHECK(ctx.ref_map[i] == kf_slot, "kf refreshed all 8 ref slots");

	/* Frame 1: Inter frame -> allocates a distinct slot (not kf_slot), references kf_slot */
	CHECK(med_vp9_parse_and_pack(&ctx, vp9_frame1, sizeof(vp9_frame1), 0, 0, 0, &w) == MED_VP9_OK,
	      "pack inter frame");
	CHECK(w.needs_submit == 1 && w.cur_slot != kf_slot, "inter allocates distinct slot");
	CHECK(w.active_ref_slots[0] == kf_slot, "inter active_ref_slots[0] == kf_slot");
	CHECK(w.pp.frame_refs[0].bPicEntry == (uint8_t)kf_slot, "inter pp.frame_refs[0] == kf_slot");
	CHECK(w.pp.ref_frame_coded_width[0] == 32 && w.pp.ref_frame_coded_height[0] == 32, "ref coded dims");
	inter_slot = w.cur_slot;
	med_vp9_commit(&ctx, &w);
	CHECK(inter_slot != kf_slot, "inter slot distinct");

	/* Frame 2: show_existing_frame(0) -> zero GPU submit, returns mapped slot */
	CHECK(med_vp9_parse_and_pack(&ctx, se_pkt, sizeof(se_pkt), 0, 0, 0, &w) == MED_VP9_SHOW_EXISTING,
	      "show_existing_frame");
	CHECK(w.needs_submit == 0 && w.show_existing == 1 && w.out_slot == ctx.ref_map[0],
	      "show_existing zero-submit out_slot");

	/* Hidden frame (show_frame = 0): out_slot == -1 normally, out_slot == cur_slot when nvdec_order != 0 */
	{
		uint8_t hidden_kf[sizeof(vp9_frame0)];
		memcpy(hidden_kf, vp9_frame0, sizeof(vp9_frame0));
		hidden_kf[0] = (uint8_t)(hidden_kf[0] & ~0x02u); /* clear show_frame bit on keyframe */
		CHECK(med_vp9_parse_and_pack(&ctx, hidden_kf, sizeof(hidden_kf), 0, 0, 0, &w) == MED_VP9_OK,
		      "pack hidden kf display-order");
		CHECK(w.show_frame == 0 && w.out_slot == -1, "hidden kf display-order suppresses out_slot");
		CHECK(med_vp9_parse_and_pack(&ctx, hidden_kf, sizeof(hidden_kf), 0, 0, 1, &w) == MED_VP9_OK,
		      "pack hidden kf nvdec-order");
		CHECK(w.show_frame == 0 && w.out_slot == w.cur_slot && w.out_slot >= 0,
		      "hidden kf nvdec-order preserves out_slot");
	}
}

static void test_snxv_and_profile_guard(void)
{
	struct med_vp9_ctx ctx;
	struct med_vp9_work w;
	uint8_t snxv_kf[MED_VP9_SNXV_HDR + sizeof(vp9_frame0)];
	uint8_t snxv_inter[MED_VP9_SNXV_HDR + sizeof(vp9_frame1)];
	const uint8_t *bs = NULL;
	uint32_t bs_len = 0, last_inv = 0;
	int is_snxv = 0;

	/* SNXV keyframe + SNXV inter (last_inv=0 vs last_inv=1) */
	memset(snxv_kf, 0, sizeof snxv_kf);
	snxv_kf[0] = 0x56; snxv_kf[1] = 0x58; snxv_kf[2] = 0x4E; snxv_kf[3] = 0x53;
	memcpy(snxv_kf + MED_VP9_SNXV_HDR, vp9_frame0, sizeof(vp9_frame0));

	med_vp9_strip_snxv(snxv_kf, sizeof(snxv_kf), &bs, &bs_len, &is_snxv, &last_inv);
	CHECK(is_snxv == 1 && bs_len == sizeof(vp9_frame0) && last_inv == 0, "strip SNXV kf");

	med_vp9_init(&ctx, 9);
	CHECK(med_vp9_parse_and_pack(&ctx, bs, bs_len, is_snxv, last_inv, 0, &w) == MED_VP9_OK, "pack SNXV kf");
	CHECK(w.reset_frame_context == 3, "SNXV reset_frame_context == 3");
	CHECK(((w.pp.wFormatAndPictureInfoFlags >> 11) & 3u) == 3u, "DXVA pp reset_frame_context == 3");
	med_vp9_commit(&ctx, &w);

	/* SNXV inter with last_inv = 0 -> UsePrevFrameMvs = 1 */
	memset(snxv_inter, 0, sizeof snxv_inter);
	snxv_inter[0] = 0x56; snxv_inter[1] = 0x58; snxv_inter[2] = 0x4E; snxv_inter[3] = 0x53;
	snxv_inter[4] = 0;
	memcpy(snxv_inter + MED_VP9_SNXV_HDR, vp9_frame1, sizeof(vp9_frame1));
	med_vp9_strip_snxv(snxv_inter, sizeof(snxv_inter), &bs, &bs_len, &is_snxv, &last_inv);
	CHECK(med_vp9_parse_and_pack(&ctx, bs, bs_len, is_snxv, last_inv, 0, &w) == MED_VP9_OK, "pack SNXV inter linv=0");
	CHECK(w.use_prev_frame_mvs == 1 && (w.pp.wControlInfoFlags & 4u) != 0, "SNXV UsePrevFrameMvs == 1");
	CHECK(w.reset_frame_context == 3, "SNXV inter reset_frame_context == 3");

	/* SNXV inter with last_inv = 1 -> UsePrevFrameMvs = 0 */
	snxv_inter[4] = 1;
	med_vp9_strip_snxv(snxv_inter, sizeof(snxv_inter), &bs, &bs_len, &is_snxv, &last_inv);
	CHECK(is_snxv == 1 && last_inv == 1, "strip SNXV linv=1");
	CHECK(med_vp9_parse_and_pack(&ctx, bs, bs_len, is_snxv, last_inv, 0, &w) == MED_VP9_OK, "pack SNXV inter linv=1");
	CHECK(w.use_prev_frame_mvs == 0 && (w.pp.wControlInfoFlags & 4u) == 0, "SNXV UsePrevFrameMvs == 0 when linv=1");

	/* Neon Guard #2: Profile 2 (10-bit) must return MED_VP9_UNSUPPORTED and leave ctx untouched */
	{
		struct med_vp9_ctx before = ctx;
		uint8_t p2_kf[sizeof(vp9_frame0)];
		uint8_t p2_se[1] = {0x98u}; /* frame_marker=2, profile=2, show_existing=1, idx=0 */
		memcpy(p2_kf, vp9_frame0, sizeof(vp9_frame0));
		p2_kf[0] = 0x92u;
		CHECK(med_vp9_parse_and_pack(&ctx, p2_kf, sizeof(p2_kf), 0, 0, 0, &w) == MED_VP9_UNSUPPORTED,
		      "Neon Guard #2: Profile 2 returns MED_VP9_UNSUPPORTED");
		CHECK(memcmp(&ctx, &before, sizeof ctx) == 0, "rejected frame leaves ctx untouched");
		CHECK(med_vp9_parse_and_pack(&ctx, p2_se, sizeof(p2_se), 0, 0, 0, &w) == MED_VP9_UNSUPPORTED,
		      "Profile 2 show_existing_frame returns MED_VP9_UNSUPPORTED");
		CHECK(memcmp(&ctx, &before, sizeof ctx) == 0, "rejected show_existing leaves ctx untouched");
	}
}

static void test_superframe_split(void)
{
	uint8_t sf[sizeof(vp9_frame0) + sizeof(vp9_frame1) + 4];
	uint32_t off[8], len[8];
	int nf;
	memcpy(sf, vp9_frame0, sizeof(vp9_frame0));
	memcpy(sf + sizeof(vp9_frame0), vp9_frame1, sizeof(vp9_frame1));
	/* Marker: 0xC0 | ((1-1)<<3) | (2-1) = 0xC1 (2 frames, 1-byte sizes) */
	sf[sizeof(vp9_frame0) + sizeof(vp9_frame1) + 0] = 0xC1u;
	sf[sizeof(vp9_frame0) + sizeof(vp9_frame1) + 1] = (uint8_t)sizeof(vp9_frame0);
	sf[sizeof(vp9_frame0) + sizeof(vp9_frame1) + 2] = (uint8_t)sizeof(vp9_frame1);
	sf[sizeof(vp9_frame0) + sizeof(vp9_frame1) + 3] = 0xC1u;

	nf = med_vp9_split_superframe(sf, sizeof(sf), off, len);
	CHECK(nf == 2, "superframe split 2 frames");
	CHECK(off[0] == 0 && len[0] == sizeof(vp9_frame0), "sf frame 0");
	CHECK(off[1] == sizeof(vp9_frame0) && len[1] == sizeof(vp9_frame1), "sf frame 1");

	/* Crafted uint32_t overflow superframe: 2 frames, 4-byte sizes (0xFFFFFFFC + 0x00000010 wraps 32-bit) */
	{
		uint8_t bad_sf[24];
		memset(bad_sf, 0, sizeof bad_sf);
		/* Marker: 0xC0 | ((4-1)<<3) | (2-1) = 0xD9 (2 frames, 4-byte sizes, idx_sz = 10) */
		bad_sf[14] = 0xD9u;
		bad_sf[15] = 0xFCu; bad_sf[16] = 0xFFu; bad_sf[17] = 0xFFu; bad_sf[18] = 0xFFu; /* 0xFFFFFFFC */
		bad_sf[19] = 0x10u; bad_sf[20] = 0x00u; bad_sf[21] = 0x00u; bad_sf[22] = 0x00u; /* 0x00000010 */
		bad_sf[23] = 0xD9u;
		CHECK(med_vp9_split_superframe(bad_sf, sizeof(bad_sf), off, len) < 0,
		      "reject uint32_t overflow superframe");
	}
}

int main(void)
{
	test_dpb_and_show_existing();
	test_snxv_and_profile_guard();
	test_superframe_split();
	if (g_fail) {
		fprintf(stderr, "media_dx12_vp9_pack: %d failure(s)\n", g_fail);
		return 1;
	}
	printf("media_dx12_vp9_pack: OK\n");
	return 0;
}
