/* dx12_rebar_async.c - live GPU test for DX12 256 MiB ReBAR/UMA upload ring
 * and 2-in-flight async headless pipelining with lazy readback.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#ifndef COBJMACROS
#define COBJMACROS
#endif
#include <windows.h>
#include <d3dcommon.h>
#endif

#include "dx12.h"
#include "setting.h"

#ifdef _WIN32
typedef HRESULT(WINAPI *pfn_d3d_compile)(LPCVOID, SIZE_T, LPCSTR, const D3D_SHADER_MACRO *, ID3DInclude *, LPCSTR,
	LPCSTR, UINT, UINT, ID3DBlob **, ID3DBlob **);

static uint64_t make_texdec_mips_pso(void)
{
	static const char cs_src[] =
		"cbuffer C : register(b0) { uint4 c0; };\n"
		"RWByteAddressBuffer detile : register(u1);\n"
		"RWByteAddressBuffer texdec : register(u2);\n"
		"[numthreads(1, 1, 1)]\n"
		"void main(uint3 tid : SV_DispatchThreadID) {\n"
		"  uint base0 = detile.Load(72) * 4;\n"
		"  uint base1 = detile.Load(104) * 4;\n"
		"  uint lut = texdec.Load(0);\n"
		"  uint y, x;\n"
		"  for (y = 0; y < 4; y++)\n"
		"    for (x = 0; x < 4; x++)\n"
		"      detile.Store(base0 + y * 256 + x * 4, c0.x ^ lut);\n"
		"  for (y = 0; y < 2; y++)\n"
		"    for (x = 0; x < 2; x++)\n"
		"      detile.Store(base1 + y * 256 + x * 4, c0.y ^ lut);\n"
		"}\n";
	HMODULE d3dcomp;
	pfn_d3d_compile compile_fn;
	ID3DBlob *cs_blob = NULL, *err_blob = NULL;
	uint64_t pso = 0;

	d3dcomp = LoadLibraryA("d3dcompiler_47.dll");
	if (!d3dcomp)
		return 0;
	compile_fn = (pfn_d3d_compile)(uintptr_t)GetProcAddress(d3dcomp, "D3DCompile");
	if (!compile_fn) {
		FreeLibrary(d3dcomp);
		return 0;
	}
	if (FAILED(compile_fn(cs_src, sizeof(cs_src) - 1u, "texdec_mips.hlsl", NULL, NULL, "main", "cs_5_0", 0u, 0u,
			      &cs_blob, &err_blob))) {
		if (err_blob)
			ID3D10Blob_Release(err_blob);
		FreeLibrary(d3dcomp);
		return 0;
	}
	if (err_blob)
		ID3D10Blob_Release(err_blob);
	pso = CTIL_N(host_dx12p_detile_pso)((uint64_t)(uintptr_t)ID3D10Blob_GetBufferPointer(cs_blob),
					    (uint32_t)ID3D10Blob_GetBufferSize(cs_blob));
	ID3D10Blob_Release(cs_blob);
	FreeLibrary(d3dcomp);
	return pso;
}
#endif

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

static int run_cycle(const char *label, uint32_t mode, int expect_debug)
{
	uint32_t up_sz;
	uint32_t img_r, img_g, img_b, img_def;
	uint64_t cl;
	uint32_t px;
	int32_t rc;
	int32_t errs;
	int32_t dbg_active;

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

	/* Verify D3D12 debug layer state matches the requested setting. */
	dbg_active = CTIL_N(host_dx12_debug_active)();
	if (expect_debug ? !dbg_active : dbg_active) {
		fprintf(stderr, "FAIL: %s unexpected debug_active=%d (expected %d)\n",
			label, (int)dbg_active, expect_debug);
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

	/* Regression: queued async_rec draw/copy burst immediately followed by
	 * direct SSBO (coalesced read_ssbo_at) and image rect readbacks must
	 * serialize cleanly with exact data and zero debug-layer errors. */
	{
		uint32_t k, got_a, got_b, got_px;
		cl = CTIL_N(host_dx12p_frame_begin)();
		if (!cl)
			fail("frame_begin async_rec readback");
		for (k = 0u; k < 8u; k++)
			clear_target_rgba(cl, img_def, 0.0f, 1.0f, 1.0f, 1.0f);
		for (k = 0u; k < 8u; k++)
			CTIL_N(host_dx12p_put32)(2048u + k * 4u, 0xA5000000u + k);
		if (CTIL_N(host_dx12p_copy_up_to_ssbo)(0u, 2048u, 32u) == 0) {
			fprintf(stderr, "FAIL: %s copy_up_to_ssbo failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		if (CTIL_N(host_dx12p_copy_ssbo)(64u, 0u, 32u) == 0) {
			fprintf(stderr, "FAIL: %s copy_ssbo failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		if (CTIL_N(host_dx12p_read_ssbo_at)(0u, 0u, 16u, 32u) != 0 ||
		    CTIL_N(host_dx12p_read_ssbo_at)(64u + 16u, 16u, 16u, 32u) != 0) {
			fprintf(stderr, "FAIL: %s coalesced read_ssbo_at failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_flush)();
		CTIL_N(host_dx12p_wait)();
		got_a = CTIL_N(host_dx12p_get)(0u, 4u);
		got_b = CTIL_N(host_dx12p_get)(28u, 4u);
		if (got_a != 0xA5000000u || got_b != 0xA5000007u) {
			fprintf(stderr, "FAIL: %s read_ssbo_at got 0x%08X / 0x%08X\n", label, got_a, got_b);
			CTIL_N(host_dx12p_close)();
			return 1;
		}

		cl = CTIL_N(host_dx12p_frame_begin)();
		if (!cl)
			fail("frame_begin async_rec image readback");
		for (k = 0u; k < 8u; k++)
			clear_target_rgba(cl, img_def, 1.0f, 1.0f, 0.0f, 1.0f);
		if (CTIL_N(host_dx12p_read_image_rect)(img_def, 0u, 0u, 16u, 16u, 0u, 4u, 0u) != 0) {
			fprintf(stderr, "FAIL: %s async_rec read_image_rect failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_flush)();
		CTIL_N(host_dx12p_wait)();
		got_px = CTIL_N(host_dx12p_get)(0u, 4u);
		if (got_px != 0xFF00FFFFu) {
			fprintf(stderr, "FAIL: %s async_rec read_image_rect expected 0xFF00FFFF got 0x%08X\n",
				label, got_px);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
	}

#ifdef _WIN32
	/* Regression: queued async_rec burst immediately followed by
	 * host_dx12p_texdec_dispatch_mips_to_tex must route all P.cl commands
	 * through dx12r_* without racing the async_rec worker thread. */
	{
		uint64_t dec_pso = make_texdec_mips_pso();
		uint32_t mip_tex, k, got0, got1;
		if (!dec_pso) {
			fprintf(stderr, "FAIL: %s make_texdec_mips_pso failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_zero)(3584u, 256u);
		CTIL_N(host_dx12p_put32)(3584u, 0x00110022u);
		if (CTIL_N(host_dx12p_texdec_init_pool)(3584u, 256u) == 0u) {
			fprintf(stderr, "FAIL: %s texdec_init_pool failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		mip_tex = CTIL_N(host_dx12p_texture)(4u, 4u, 1u, 1u, 2u, DX12_FORMAT_R8G8B8A8_UNORM, 0u);
		if (!mip_tex) {
			fprintf(stderr, "FAIL: %s mip_tex create failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_zero)(4096u, 512u);
		CTIL_N(host_dx12p_put32)(4096u + 18u * 4u, 512u / 4u);
		CTIL_N(host_dx12p_put32)(4096u + 26u * 4u, 1536u / 4u);
		CTIL_N(host_dx12p_put32)(4352u + 0u, 0xFF102030u);
		CTIL_N(host_dx12p_put32)(4352u + 4u, 0xFF405060u);
		cl = CTIL_N(host_dx12p_frame_begin)();
		if (!cl)
			fail("frame_begin texdec_mips");
		for (k = 0u; k < 8u; k++)
			clear_target_rgba(cl, img_def, 0.25f, 0.5f, 0.75f, 1.0f);
		if (CTIL_N(host_dx12p_texdec_dispatch_mips_to_tex)(dec_pso, 4096u, 256u, 4352u, 1u, 1u,
								   mip_tex, 0u, 2u, 0u) == 0u) {
			fprintf(stderr, "FAIL: %s texdec_dispatch_mips_to_tex failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		if (CTIL_N(host_dx12p_read_image_rect)(mip_tex, 0u, 0u, 4u, 4u, 0u, 4u, 0u) != 0) {
			fprintf(stderr, "FAIL: %s texdec_mips read_image_rect failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_flush)();
		CTIL_N(host_dx12p_wait)();
		got0 = CTIL_N(host_dx12p_get)(0u, 4u);
		got1 = CTIL_N(host_dx12p_get)((4u * 4u - 1u) * 4u, 4u);
		if (got0 != 0xFF012012u || got1 != 0xFF012012u) {
			fprintf(stderr, "FAIL: %s texdec_mips expected 0xFF012012 got 0x%08X / 0x%08X\n",
				label, got0, got1);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_image_free)(mip_tex);
	}
#endif

	/* Idle & mid-frame deferred retirement: SO buffer, persistent buffer,
	 * DX12P_FLAG_NO_POOL shared image, slab-placed image, and frame_prepare
	 * (resize-while-recording path) under both ASYNC_RETIRE=1 and =0. */
	{
		uint64_t so_idle, pb_idle, so_mid, pb_mid;
		uint32_t img_nopool, img_slab, img_big;
		so_idle = CTIL_N(host_dx12p_so_buf_make)(4096u);
		pb_idle = CTIL_N(host_dx12p_pbuf_alloc)(4096u);
		if (!so_idle || !pb_idle) {
			fprintf(stderr, "FAIL: %s idle so/pbuf alloc failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_so_buf_free)(so_idle);
		CTIL_N(host_dx12p_pbuf_free)(pb_idle);

		so_mid = CTIL_N(host_dx12p_so_buf_make)(4096u);
		pb_mid = CTIL_N(host_dx12p_pbuf_alloc)(4096u);
		img_nopool = CTIL_N(host_dx12p_image_shared)(64u, 64u, DX12_FORMAT_R8G8B8A8_UNORM);
		img_slab = CTIL_N(host_dx12p_image)(64u, 64u, DX12_FORMAT_R8G8B8A8_UNORM);
		img_big = CTIL_N(host_dx12p_image)(128u, 128u, DX12_FORMAT_R8G8B8A8_UNORM);
		if (!so_mid || !pb_mid || !img_nopool || !img_slab || !img_big) {
			fprintf(stderr, "FAIL: %s mid-frame retire alloc failed\n", label);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		cl = CTIL_N(host_dx12p_frame_begin)();
		if (!cl)
			fail("frame_begin mid-frame retire");
		clear_target_rgba(cl, img_nopool, 0.25f, 0.5f, 0.75f, 1.0f);
		clear_target_rgba(cl, img_slab, 0.75f, 0.5f, 0.25f, 1.0f);
		CTIL_N(host_dx12p_so_buf_free)(so_mid);
		CTIL_N(host_dx12p_pbuf_free)(pb_mid);
		CTIL_N(host_dx12p_image_free)(img_nopool);
		CTIL_N(host_dx12p_image_free)(img_slab);
		if (CTIL_N(host_dx12p_frame_prepare)(img_big) != 0)
			fail("frame_prepare while recording");
		CTIL_N(host_dx12p_flush)();
		CTIL_N(host_dx12p_wait)();
		CTIL_N(host_dx12p_image_free)(img_big);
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
	printf("OK %s upload_mib=%u debug_active=%d errs=%d\n",
	       label, up_sz / (1024u * 1024u), (int)dbg_active, (int)errs);
	return 0;
}

const struct ctil_state_var CTIL_N(state)[] = { { NULL, NULL, 0 } };

int64_t CTIL_N(main)(void)
{
	/* 1) Headless + mode 16 (ReBAR / UMA upload ring + ASYNC_RETIRE=1 enabled) */
	if (CTIL_N(setting_put)("ASYNC_RETIRE", NULL, "1") != 0)
		fail("setting_put ASYNC_RETIRE=1");
	if (CTIL_N(setting_put)("DX12_UPLOAD_HOST", NULL, "0") != 0)
		fail("setting_put DX12_UPLOAD_HOST=0");
	if (run_cycle("rebar", 2u | 16u, 0) != 0)
		return 1;

	/* 2) Headless + mode 16 with DX12_UPLOAD_HOST=1 kill-switch (forces standard UPLOAD heap) */
	if (CTIL_N(setting_put)("DX12_UPLOAD_HOST", NULL, "1") != 0)
		fail("setting_put DX12_UPLOAD_HOST=1");
	if (run_cycle("host_fallback", 2u | 16u, 0) != 0)
		return 1;

	/* 3) Headless + ASYNC_REC=0 kill-switch (inline recording fallback) */
	if (CTIL_N(setting_put)("DX12_UPLOAD_HOST", NULL, "0") != 0)
		fail("setting_put DX12_UPLOAD_HOST=0");
	if (CTIL_N(setting_put)("ASYNC_REC", NULL, "0") != 0)
		fail("setting_put ASYNC_REC=0");
	if (run_cycle("async_rec_off", 2u | 16u, 0) != 0)
		return 1;

	/* 4) Headless + ASYNC_REC=1 with deterministic mode bit 32 (inline recording) */
	if (CTIL_N(setting_put)("ASYNC_REC", NULL, "1") != 0)
		fail("setting_put ASYNC_REC=1");
	if (run_cycle("async_rec_det", 2u | 16u | 32u, 0) != 0)
		return 1;

	/* 5) Headless + ASYNC_REC=1 (worker thread) + DX12_DEBUG=1 live debug-layer verification */
	if (CTIL_N(setting_put)("DX12_DEBUG", NULL, "1") != 0)
		fail("setting_put DX12_DEBUG=1");
	if (run_cycle("debug_layer", 2u | 16u, 1) != 0)
		return 1;

	/* 6) Headless + ASYNC_RETIRE=0 kill-switch (inline retirement fallback) */
	if (CTIL_N(setting_put)("DX12_DEBUG", NULL, "0") != 0)
		fail("setting_put DX12_DEBUG=0");
	if (CTIL_N(setting_put)("ASYNC_RETIRE", NULL, "0") != 0)
		fail("setting_put ASYNC_RETIRE=0");
	if (run_cycle("async_retire_off", 2u | 16u, 0) != 0)
		return 1;

	return 0;
}
