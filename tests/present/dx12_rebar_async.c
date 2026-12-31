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
	if (up_sz < (1u * 1024u * 1024u) || up_sz > (512u * 1024u * 1024u)) {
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

	/* Default DX12_DEBUG must be off unless explicitly requested. */
	if (CTIL_N(host_dx12_debug_active)()) {
		fprintf(stderr, "FAIL: %s debug layer active by default\n", label);
		CTIL_N(host_dx12p_close)();
		return 1;
	}

	/* Aligned 256-byte row pitch + 512-byte offset must bypass tex_stage_buf, including via tex_cpu_begin. */
	{
		uint32_t tex = CTIL_N(host_dx12p_texture)(64u, 4u, 1u, 1u, 1u, DX12_FORMAT_R8G8B8A8_UNORM, 0u);
		uint32_t i, got;
		if (!tex) {
			fprintf(stderr, "FAIL: %s aligned texture create failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		cl = CTIL_N(host_dx12p_frame_begin)();
		if (!cl)
			fail("frame_begin tex direct");
		CTIL_N(host_dx12p_tex_cpu_begin)(0u, 64u * 4u * 4u);
		for (i = 0u; i < 64u * 4u; i++)
			CTIL_N(host_dx12p_put32)(i * 4u, 0xFF112233u);
		CTIL_N(host_dx12p_texture_copy)(tex, 0u, 0u, 64u, 4u, 1u, 0u);
		CTIL_N(host_dx12p_tex_cpu_end)();
		if (CTIL_N(host_dx12p_tex_stage_used)() != 0u) {
			fprintf(stderr, "FAIL: %s aligned upload used tex_stage (%u bytes)\n", label,
				CTIL_N(host_dx12p_tex_stage_used)());
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		if (CTIL_N(host_dx12p_read_image_rect)(tex, 0u, 0u, 64u, 4u, 0u, 4u, 0u) != 0)
			fail("read aligned tex");
		CTIL_N(host_dx12p_flush)();
		CTIL_N(host_dx12p_wait)();
		got = CTIL_N(host_dx12p_get)(0u, 4u);
		if (got != 0xFF112233u) {
			fprintf(stderr, "FAIL: %s aligned tex_cpu expected 0xFF112233 got 0x%08X\n", label, got);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_image_free)(tex);
	}

	/* Unaligned row pitch via tex_cpu_begin must stage from CPU-cached scratch without reading WC upload_ptr. */
	{
		uint32_t tex = CTIL_N(host_dx12p_texture)(16u, 4u, 1u, 1u, 1u, DX12_FORMAT_R8G8B8A8_UNORM, 0u);
		uint32_t i, got0, got_last;
		if (!tex) {
			fprintf(stderr, "FAIL: %s unaligned texture create failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		cl = CTIL_N(host_dx12p_frame_begin)();
		if (!cl)
			fail("frame_begin tex unaligned");
		CTIL_N(host_dx12p_tex_cpu_begin)(512u, 16u * 4u * 4u);
		for (i = 0u; i < 16u * 4u; i++)
			CTIL_N(host_dx12p_put32)(512u + i * 4u, 0xFF336699u);
		CTIL_N(host_dx12p_texture_copy)(tex, 0u, 0u, 16u, 4u, 1u, 512u);
		CTIL_N(host_dx12p_tex_cpu_end)();
		if (CTIL_N(host_dx12p_read_image_rect)(tex, 0u, 0u, 16u, 4u, 0u, 4u, 0u) != 0)
			fail("read unaligned tex");
		CTIL_N(host_dx12p_flush)();
		CTIL_N(host_dx12p_wait)();
		got0 = CTIL_N(host_dx12p_get)(0u, 4u);
		got_last = CTIL_N(host_dx12p_get)((16u * 4u - 1u) * 4u, 4u);
		if (got0 != 0xFF336699u || got_last != 0xFF336699u) {
			fprintf(stderr, "FAIL: %s unaligned tex_cpu expected 0xFF336699 got 0x%08X / 0x%08X\n",
				label, got0, got_last);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		/* Out-of-range copy against active staged CPU scratch must be refused cleanly without touching tex. */
		CTIL_N(host_dx12p_tex_cpu_begin)(512u, 64u);
		CTIL_N(host_dx12p_put32)(512u, 0xDEADBEEFu);
		CTIL_N(host_dx12p_texture_copy)(tex, 0u, 0u, 16u, 4u, 1u, 512u);
		CTIL_N(host_dx12p_tex_cpu_end)();
		if (CTIL_N(host_dx12p_read_image_rect)(tex, 0u, 0u, 16u, 4u, 0u, 4u, 0u) != 0)
			fail("read unaligned tex after refused copy");
		CTIL_N(host_dx12p_flush)();
		CTIL_N(host_dx12p_wait)();
		got0 = CTIL_N(host_dx12p_get)(0u, 4u);
		if (got0 != 0xFF336699u) {
			fprintf(stderr, "FAIL: %s refused out-of-range copy modified tex (got 0x%08X)\n", label, got0);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_image_free)(tex);
	}

	/* Bulk upload zero helper must clear target upload range without error. */
	CTIL_N(host_dx12p_zero)(0u, 1024u);
	CTIL_N(host_dx12p_put_wmem)(0u, 0u, 0u);

	/* Multi-RT batched writeback: enqueue two RTs into ONE submit + ONE fence wait. */
	{
		uint32_t off_g = 64u * 64u * 4u;
		uint32_t pr, pg;
		if (CTIL_N(host_dx12p_read_image_rect)(img_r, 0u, 0u, 64u, 64u, 0u, 4u, 0u) != 0 ||
		    CTIL_N(host_dx12p_read_image_rect)(img_g, 0u, 0u, 64u, 64u, off_g, 4u, 0u) != 0) {
			fprintf(stderr, "FAIL: %s multi-RT read_image_rect enqueue failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_flush)();
		CTIL_N(host_dx12p_wait)();
		pr = CTIL_N(host_dx12p_get)(0u, 4u);
		pg = CTIL_N(host_dx12p_get)(off_g, 4u);
		if (pr != 0xFF0000FFu || pg != 0xFF00FF00u) {
			fprintf(stderr, "FAIL: %s multi-RT wb got r=0x%08X g=0x%08X\n", label, pr, pg);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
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

	/* 3) Headless + ASYNC_REC=0 kill-switch (inline recording fallback) */
	if (CTIL_N(setting_put)("DX12_UPLOAD_HOST", NULL, "0") != 0)
		fail("setting_put DX12_UPLOAD_HOST=0");
	if (CTIL_N(setting_put)("ASYNC_REC", NULL, "0") != 0)
		fail("setting_put ASYNC_REC=0");
	if (run_cycle("async_rec_off", 2u | 16u) != 0)
		return 1;

	/* 4) Headless + ASYNC_REC=1 with deterministic mode bit 32 (inline recording) */
	if (CTIL_N(setting_put)("ASYNC_REC", NULL, "1") != 0)
		fail("setting_put ASYNC_REC=1");
	if (run_cycle("async_rec_det", 2u | 16u | 32u) != 0)
		return 1;

	return 0;
}
