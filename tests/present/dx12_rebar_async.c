/* dx12_rebar_async.c - live GPU test for DX12 256 MiB ReBAR/UMA upload ring
 * and 2-in-flight async headless pipelining with lazy readback.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#include "dx12.h"
#include "setting.h"

static void fail(const char *msg)
{
	fprintf(stderr, "FAIL: %s\n", msg);
	exit(1);
}

static void clear_target_rgba(uint64_t cl, uint32_t img, float r, float g, float b, float a)
{
	float rgba[4];
	uint64_t rtv = CTIL_N(host_dx12p_image_view)(img);
	rgba[0] = r;
	rgba[1] = g;
	rgba[2] = b;
	rgba[3] = a;
	CTIL_N(host_dx12p_image_use)(img, 0u);
	CTIL_N(host_dx12_cmd_clear_render_target_view)(cl, rtv, (uint64_t)(uintptr_t)rgba, 0u, 0u);
}

static uint32_t make_clear_target(float r, float g, float b, float a)
{
	Dx12ClearValue cv;
	cv.format = DX12_FORMAT_R8G8B8A8_UNORM;
	cv.color[0] = r;
	cv.color[1] = g;
	cv.color[2] = b;
	cv.color[3] = a;
	return CTIL_N(host_dx12p_image_clear)(64u, 64u, DX12_FORMAT_R8G8B8A8_UNORM, &cv);
}

static int run_cycle(const char *label, uint32_t mode)
{
	uint32_t up_sz;
	uint32_t img_r, img_g, img_b, img_def;
	uint64_t cl;
	uint32_t px;
	int32_t rc;
	int32_t errs;

	rc = CTIL_N(host_dx12p_open)(64u, 64u, mode);
	if (rc < 0) {
		fprintf(stderr, "FAIL: %s host_dx12p_open returned %d\n", label, (int)rc);
		return 1;
	}
	up_sz = CTIL_N(host_dx12p_upload_size)();
	if (up_sz < (1u * 1024u * 1024u) || up_sz > (256u * 1024u * 1024u)) {
		fprintf(stderr, "FAIL: %s unexpected upload_size=%u\n", label, up_sz);
		CTIL_N(host_dx12p_close)();
		return 1;
	}

	img_r = make_clear_target(1.0f, 0.0f, 0.0f, 1.0f);
	img_g = make_clear_target(0.0f, 1.0f, 0.0f, 1.0f);
	img_b = make_clear_target(0.0f, 0.0f, 1.0f, 1.0f);
	img_def = CTIL_N(host_dx12p_image)(64u, 64u, DX12_FORMAT_R8G8B8A8_UNORM);
	if (!img_r || !img_g || !img_b || !img_def) {
		fprintf(stderr, "FAIL: %s host_dx12p_image_clear failed\n", label);
		CTIL_N(host_dx12p_close)();
		return 1;
	}

	/* Frame 1: clear red, end frame without PRESENT_DUMP (async), then lazy pixel readback */
	cl = CTIL_N(host_dx12p_frame_begin)();
	if (!cl)
		fail("frame_begin 1");
	clear_target_rgba(cl, img_r, 1.0f, 0.0f, 0.0f, 1.0f);
	if (CTIL_N(host_dx12p_frame_end)(img_r) != 0)
		fail("frame_end 1");
	px = CTIL_N(host_dx12p_pixel)(16u, 16u);
	if (px != 0xFF0000FFu) {
		fprintf(stderr, "FAIL: %s frame 1 expected 0xFF0000FF got 0x%08X\n", label, px);
		CTIL_N(host_dx12p_close)();
		return 1;
	}

	/* Frames 2 & 3: two consecutive async frame_end calls with no pixel() between them */
	cl = CTIL_N(host_dx12p_frame_begin)();
	if (!cl)
		fail("frame_begin 2");
	clear_target_rgba(cl, img_g, 0.0f, 1.0f, 0.0f, 1.0f);
	if (CTIL_N(host_dx12p_frame_end)(img_g) != 0)
		fail("frame_end 2");

	cl = CTIL_N(host_dx12p_frame_begin)();
	if (!cl)
		fail("frame_begin 3");
	clear_target_rgba(cl, img_b, 0.0f, 0.0f, 1.0f, 1.0f);
	if (CTIL_N(host_dx12p_frame_end)(img_b) != 0)
		fail("frame_end 3");

	/* Free while read_stale is set: must materialize last frame before releasing */
	CTIL_N(host_dx12p_image_free)(img_b);
	px = CTIL_N(host_dx12p_pixel)(8u, 8u);
	if (px != 0x0000FFFFu) {
		fprintf(stderr, "FAIL: %s post-free expected 0x0000FFFF got 0x%08X\n", label, px);
		CTIL_N(host_dx12p_close)();
		return 1;
	}

	/* Frame 4: clear default-optimized-clear-value RT to a non-default color (id=820 check) */
	cl = CTIL_N(host_dx12p_frame_begin)();
	if (!cl)
		fail("frame_begin 4");
	clear_target_rgba(cl, img_def, 1.0f, 0.0f, 1.0f, 1.0f);
	if (CTIL_N(host_dx12p_frame_end)(img_def) != 0)
		fail("frame_end 4");
	px = CTIL_N(host_dx12p_pixel)(16u, 16u);
	if (px != 0xFF00FFFFu) {
		fprintf(stderr, "FAIL: %s frame 4 expected 0xFF00FFFF got 0x%08X\n", label, px);
		CTIL_N(host_dx12p_close)();
		return 1;
	}

	/* Frame 5: aligned 64x64 RGBA8 (src_row_bytes=256, offset=0) -> zero-copy direct CopyTextureRegion */
	{
		uint32_t tex64 = CTIL_N(host_dx12p_image)(64u, 64u, DX12_FORMAT_R8G8B8A8_UNORM);
		uint32_t tex16 = CTIL_N(host_dx12p_image)(16u, 16u, DX12_FORMAT_R8G8B8A8_UNORM);
		uint32_t pixels64[64u * 64u];
		uint32_t pixels16[16u * 16u];
		uint32_t i, used_after_aligned, used_f6, used_f7, used_f8;
		if (!tex64 || !tex16) {
			fprintf(stderr, "FAIL: %s texture alloc failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		for (i = 0; i < 64u * 64u; i++)
			pixels64[i] = 0xFF336699u;
		for (i = 0; i < 16u * 16u; i++)
			pixels16[i] = 0xFF112233u;

		CTIL_N(host_dx12p_put_bytes)(0u, pixels64, (uint32_t)sizeof pixels64);
		cl = CTIL_N(host_dx12p_frame_begin)();
		if (!cl)
			fail("frame_begin 5");
		CTIL_N(host_dx12p_texture_copy)(tex64, 0u, 0u, 64u, 64u, 1u, 0u);
		used_after_aligned = CTIL_N(host_dx12p_tex_stage_used)();
		if (used_after_aligned != 0u) {
			fprintf(stderr, "FAIL: %s aligned 64x64 used tex_stage=%u (expected 0)\n", label,
				used_after_aligned);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		if (CTIL_N(host_dx12p_frame_end)(tex64) != 0)
			fail("frame_end 5");
		px = CTIL_N(host_dx12p_pixel)(16u, 16u);
		if (px != 0x996633FFu) {
			fprintf(stderr, "FAIL: %s frame 5 zero-copy expected 0x996633FF got 0x%08X\n", label, px);
			CTIL_N(host_dx12p_close)();
			return 1;
		}

		/* Frames 6 & 7: unaligned 16x16 RGBA8 (src_row_bytes=64 != 256) across 2 async frames */
		CTIL_N(host_dx12p_put_bytes)(0u, pixels16, (uint32_t)sizeof pixels16);
		cl = CTIL_N(host_dx12p_frame_begin)();
		if (!cl)
			fail("frame_begin 6");
		CTIL_N(host_dx12p_texture_copy)(tex16, 0u, 0u, 16u, 16u, 1u, 0u);
		used_f6 = CTIL_N(host_dx12p_tex_stage_used)();
		if (used_f6 == 0u) {
			fprintf(stderr, "FAIL: %s frame 6 unaligned 16x16 did not stage\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		if (CTIL_N(host_dx12p_frame_end)(img_r) != 0)
			fail("frame_end 6");

		cl = CTIL_N(host_dx12p_frame_begin)();
		if (!cl)
			fail("frame_begin 7");
		CTIL_N(host_dx12p_texture_copy)(tex16, 0u, 0u, 16u, 16u, 1u, 0u);
		used_f7 = CTIL_N(host_dx12p_tex_stage_used)();
		if (used_f7 == 0u) {
			fprintf(stderr, "FAIL: %s frame 7 unaligned 16x16 did not stage\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		if (CTIL_N(host_dx12p_frame_end)(img_g) != 0)
			fail("frame_end 7");

		/* Frame 8: wraps back to frame 6's slot -> per-slot tex_stage_used must reset to 0 */
		cl = CTIL_N(host_dx12p_frame_begin)();
		if (!cl)
			fail("frame_begin 8");
		used_f8 = CTIL_N(host_dx12p_tex_stage_used)();
		if (used_f8 != 0u) {
			fprintf(stderr, "FAIL: %s frame 8 slot wrap expected tex_stage_used=0 got %u\n", label,
				used_f8);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_texture_copy)(tex16, 0u, 0u, 16u, 16u, 1u, 0u);
		if (CTIL_N(host_dx12p_frame_end)(img_g) != 0)
			fail("frame_end 8");

		CTIL_N(host_dx12p_image_free)(tex16);
		CTIL_N(host_dx12p_image_free)(tex64);
	}

	/* Frame 9-11: RT pool reuse + barrier batching + pass_barrier dedup check */
	{
		uint32_t pool_a = CTIL_N(host_dx12p_image)(64u, 64u, DX12_FORMAT_R8G8B8A8_UNORM);
		uint32_t pool_b, pool_c;
		if (!pool_a)
			fail("pool_a alloc");
		cl = CTIL_N(host_dx12p_frame_begin)();
		if (!cl)
			fail("frame_begin 9");
		clear_target_rgba(cl, pool_a, 0.0f, 1.0f, 1.0f, 1.0f);
		CTIL_N(host_dx12p_pass_barrier)();
		CTIL_N(host_dx12p_pass_barrier)();
		if (CTIL_N(host_dx12p_frame_end)(pool_a) != 0)
			fail("frame_end 9");
		CTIL_N(host_dx12p_image_free)(pool_a);

		/* Finish 2 frames so drain_retire moves pool_a into the 48 MiB GPU-idle RT pool */
		cl = CTIL_N(host_dx12p_frame_begin)();
		if (!cl)
			fail("frame_begin 10");
		clear_target_rgba(cl, img_r, 1.0f, 0.0f, 0.0f, 1.0f);
		if (CTIL_N(host_dx12p_frame_end)(img_r) != 0)
			fail("frame_end 10");

		cl = CTIL_N(host_dx12p_frame_begin)();
		if (!cl)
			fail("frame_begin 11");
		clear_target_rgba(cl, img_g, 0.0f, 1.0f, 0.0f, 1.0f);
		if (CTIL_N(host_dx12p_frame_end)(img_g) != 0)
			fail("frame_end 11");

		/* Re-create identical (64x64, RGBA8) RT: should hit RT pool without CreateCommittedResource */
		pool_b = CTIL_N(host_dx12p_image)(64u, 64u, DX12_FORMAT_R8G8B8A8_UNORM);
		pool_c = CTIL_N(host_dx12p_image)(64u, 64u, DX12_FORMAT_R8G8B8A8_UNORM);
		if (!pool_b || !pool_c)
			fail("pool_b/pool_c alloc");

		cl = CTIL_N(host_dx12p_frame_begin)();
		if (!cl)
			fail("frame_begin 12");
		clear_target_rgba(cl, pool_b, 1.0f, 1.0f, 0.0f, 1.0f);
		CTIL_N(host_dx12p_copy_image_rect)(pool_c, pool_b, 0u, 0u, 64u, 64u);
		if (CTIL_N(host_dx12p_frame_end)(pool_c) != 0)
			fail("frame_end 12");
		px = CTIL_N(host_dx12p_pixel)(16u, 16u);
		if (px != 0xFFFF00FFu) {
			fprintf(stderr, "FAIL: %s pool reuse expected 0xFFFF00FF got 0x%08X\n", label, px);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_image_free)(pool_c);
		CTIL_N(host_dx12p_image_free)(pool_b);
	}

	CTIL_N(host_dx12p_image_free)(img_def);
	CTIL_N(host_dx12p_image_free)(img_g);
	CTIL_N(host_dx12p_image_free)(img_r);
	errs = CTIL_N(host_dx12p_debug_errors)();
	CTIL_N(host_dx12p_close)();
	if (errs != 0) {
		fprintf(stderr, "FAIL: %s debug_errors=%d\n", label, (int)errs);
		return 1;
	}
	printf("OK %s upload_mib=%u errs=%d\n", label, up_sz / (1024u * 1024u), (int)errs);
	return 0;
}

const struct ctil_state_var CTIL_N(state)[] = { { NULL, NULL, 0 } };

int64_t CTIL_N(main)(void)
{
	/* 1) Headless + mode 16 (ReBAR / UMA upload ring enabled) */
	if (CTIL_N(setting_put)("DX12_UPLOAD_HOST", NULL, "0") != 0)
		fail("setting_put DX12_UPLOAD_HOST=0");
	if (run_cycle("rebar", 2u | 16u) != 0)
		return 1;

	/* 2) Headless + mode 16 with DX12_UPLOAD_HOST=1 kill-switch (forces standard UPLOAD heap) */
	if (CTIL_N(setting_put)("DX12_UPLOAD_HOST", NULL, "1") != 0)
		fail("setting_put DX12_UPLOAD_HOST=1");
	if (run_cycle("host_fallback", 2u | 16u) != 0)
		return 1;

	return 0;
}
