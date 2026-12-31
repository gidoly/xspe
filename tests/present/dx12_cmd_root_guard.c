/* dx12_cmd_root_guard.c - regression test for DX12 graphics root-sig/PSO
 * guards and concurrent frame_begin/frame_end vs root-CBV/draw calls.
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
#include "dx12_priv.h"
#include "setting.h"

#ifdef _WIN32
struct worker_ctx {
	uint64_t cl;
	uint64_t rs;
	volatile LONG stop;
};

static DWORD WINAPI cmd_worker(LPVOID arg)
{
	struct worker_ctx *ctx = (struct worker_ctx *)arg;
	uint64_t va = CTIL_N(host_dx12p_upload_gpu_va)(0u);
	uint32_t i = 0;

	while (!InterlockedCompareExchange(&ctx->stop, 0, 0)) {
		if ((i & 7u) == 0u)
			CTIL_N(host_dx12_cmd_set_graphics_root_signature)(ctx->cl, ctx->rs);
		CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(ctx->cl, 0u, va);
		CTIL_N(host_dx12_cmd_set_graphics_root_shader_resource_view)(ctx->cl, 0u, va);
		CTIL_N(host_dx12_cmd_draw_instanced)(ctx->cl, 3u, 1u, 0u, 0u);
		CTIL_N(host_dx12_cmd_draw_indexed_instanced)(ctx->cl, 3u, 1u, 0u, 0, 0u);
		i++;
	}
	return 0;
}

typedef HRESULT(WINAPI *pfn_d3d_compile)(LPCVOID, SIZE_T, LPCSTR, const D3D_SHADER_MACRO *, ID3DInclude *, LPCSTR,
	LPCSTR, UINT, UINT, ID3DBlob **, ID3DBlob **);

static uint64_t make_minimal_pso(uint64_t dev, uint64_t rs)
{
	static const char vs_src[] =
		"float4 main(uint id : SV_VertexID) : SV_Position { return float4(0.0, 0.0, 0.0, 1.0); }\n";
	static const char ps_src[] = "float4 main() : SV_Target { return float4(1.0, 0.0, 0.0, 1.0); }\n";
	HMODULE d3dcomp;
	pfn_d3d_compile compile_fn;
	ID3DBlob *vs_blob = NULL, *ps_blob = NULL, *err_blob = NULL;
	Dx12GraphicsPipelineDesc desc;
	uint64_t pso = 0;

	d3dcomp = LoadLibraryA("d3dcompiler_47.dll");
	if (!d3dcomp)
		return 0;
	compile_fn = (pfn_d3d_compile)(void *)GetProcAddress(d3dcomp, "D3DCompile");
	if (!compile_fn) {
		FreeLibrary(d3dcomp);
		return 0;
	}
	if (FAILED(compile_fn(vs_src, sizeof(vs_src) - 1u, "vs.hlsl", NULL, NULL, "main", "vs_5_0", 0u, 0u, &vs_blob,
			      &err_blob))) {
		if (err_blob)
			ID3D10Blob_Release(err_blob);
		FreeLibrary(d3dcomp);
		return 0;
	}
	if (err_blob) {
		ID3D10Blob_Release(err_blob);
		err_blob = NULL;
	}
	if (FAILED(compile_fn(ps_src, sizeof(ps_src) - 1u, "ps.hlsl", NULL, NULL, "main", "ps_5_0", 0u, 0u, &ps_blob,
			      &err_blob))) {
		if (err_blob)
			ID3D10Blob_Release(err_blob);
		ID3D10Blob_Release(vs_blob);
		FreeLibrary(d3dcomp);
		return 0;
	}
	if (err_blob)
		ID3D10Blob_Release(err_blob);

	memset(&desc, 0, sizeof desc);
	desc.root_signature = rs;
	desc.vs_bytecode = ID3D10Blob_GetBufferPointer(vs_blob);
	desc.vs_size = (uint64_t)ID3D10Blob_GetBufferSize(vs_blob);
	desc.ps_bytecode = ID3D10Blob_GetBufferPointer(ps_blob);
	desc.ps_size = (uint64_t)ID3D10Blob_GetBufferSize(ps_blob);
	desc.primitive_topology_type = 3u; /* D3D12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE */
	desc.num_render_targets = 1u;
	desc.rtv_formats[0] = DX12_FORMAT_R8G8B8A8_UNORM;
	desc.sample_count = 1u;
	pso = CTIL_N(host_dx12_create_graphics_pipeline_state)(dev, (uint64_t)(uintptr_t)&desc);

	ID3D10Blob_Release(ps_blob);
	ID3D10Blob_Release(vs_blob);
	FreeLibrary(d3dcomp);
	return pso;
}

struct locked_ctx {
	uint64_t pr_cmd;
	uint64_t rs;
	uint64_t pso;
	uint64_t rtv;
	uint64_t va;
	uint32_t img;
	volatile LONG stop;
	volatile LONG draws;
};

static DWORD WINAPI locked_draw_worker(LPVOID arg)
{
	struct locked_ctx *ctx = (struct locked_ctx *)arg;
	Dx12Viewport vp = { 0.0f, 0.0f, 64.0f, 64.0f, 0.0f, 1.0f };
	Dx12Rect sc = { 0, 0, 64, 64 };

	while (!InterlockedCompareExchange(&ctx->stop, 0, 0)) {
		CTIL_N(host_dx12_cmd_lock)();
		if (ctx->pr_cmd == 0u)
			ctx->pr_cmd = CTIL_N(host_dx12p_frame_begin)();
		if (ctx->pr_cmd != 0u) {
			CTIL_N(host_dx12p_image_use)(ctx->img, 0u);
			CTIL_N(host_dx12_cmd_om_set_render_targets)(ctx->pr_cmd, 1u, (uint64_t)(uintptr_t)&ctx->rtv,
								    0u, 0u);
			CTIL_N(host_dx12_cmd_rs_set_viewports)(ctx->pr_cmd, 1u, (uint64_t)(uintptr_t)&vp);
			CTIL_N(host_dx12_cmd_rs_set_scissor_rects)(ctx->pr_cmd, 1u, (uint64_t)(uintptr_t)&sc);
			CTIL_N(host_dx12_cmd_ia_set_primitive_topology)(ctx->pr_cmd, 4u);
			CTIL_N(host_dx12_cmd_set_graphics_root_signature)(ctx->pr_cmd, ctx->rs);
			CTIL_N(host_dx12_cmd_set_pipeline_state)(ctx->pr_cmd, ctx->pso);
			CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(ctx->pr_cmd, 0u, ctx->va);
			CTIL_N(host_dx12_cmd_draw_instanced)(ctx->pr_cmd, 3u, 1u, 0u, 0u);
			InterlockedIncrement(&ctx->draws);
		}
		CTIL_N(host_dx12_cmd_unlock)();
	}
	return 0;
}
#endif

const struct ctil_state_var CTIL_N(state)[] = { { NULL, NULL, 0 } };

int64_t CTIL_N(main)(void)
{
#ifndef _WIN32
	printf("SKIP dx12_cmd_root_guard (windows only)\n");
	return 0;
#else
	uint64_t dev, cl, rs, va, pso, rtv;
	struct worker_ctx ctx;
	struct locked_ctx lctx;
	HANDLE th;
	int32_t errs;
	uint32_t f, img, drops_before, drops_after;

	if (CTIL_N(host_dx12p_open)(64u, 64u, 2u | 16u) < 0) {
		fprintf(stderr, "FAIL: host_dx12p_open\n");
		return 1;
	}
	dev = CTIL_N(host_dx12p_device)();
	rs = CTIL_N(host_dx12p_root_signature)();
	cl = CTIL_N(host_dx12p_frame_begin)();
	if (!dev || !cl || !rs) {
		fprintf(stderr, "FAIL: frame_begin or root_signature returned 0\n");
		CTIL_N(host_dx12p_close)();
		return 1;
	}
	va = CTIL_N(host_dx12p_upload_gpu_va)(0u);

	/* 1) No root signature bound right after frame_begin: must not crash or emit D3D12 errors. */
	CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(cl, 0u, va);
	CTIL_N(host_dx12_cmd_set_graphics_root_shader_resource_view)(cl, 0u, va);
	CTIL_N(host_dx12_cmd_set_graphics_root_descriptor_table)(cl, 0u, 0u);
	CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3u, 1u, 0u, 0u);
	CTIL_N(host_dx12_cmd_draw_indexed_instanced)(cl, 3u, 1u, 0u, 0, 0u);

	/* 2) After frame_end closes & resets command-list state: stale calls must be ignored safely. */
	if (CTIL_N(host_dx12p_frame_end)(0u) != 0) {
		fprintf(stderr, "FAIL: frame_end 1\n");
		CTIL_N(host_dx12p_close)();
		return 1;
	}
	CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(cl, 0u, va);
	CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3u, 1u, 0u, 0u);

	/* 3) Concurrent frame_begin/frame_end vs unlocked graphics root CBV/draw calls. */
	ctx.cl = cl;
	ctx.rs = rs;
	ctx.stop = 0;
	th = CreateThread(NULL, 0, cmd_worker, &ctx, 0, NULL);
	if (!th) {
		fprintf(stderr, "FAIL: CreateThread\n");
		CTIL_N(host_dx12p_close)();
		return 1;
	}
	for (f = 0; f < 64u; f++) {
		if (!CTIL_N(host_dx12p_frame_begin)()) {
			fprintf(stderr, "FAIL: frame_begin loop %u\n", f);
			InterlockedExchange(&ctx.stop, 1);
			WaitForSingleObject(th, INFINITE);
			CloseHandle(th);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		Sleep(0);
		if (CTIL_N(host_dx12p_frame_end)(0u) != 0) {
			fprintf(stderr, "FAIL: frame_end loop %u\n", f);
			InterlockedExchange(&ctx.stop, 1);
			WaitForSingleObject(th, INFINITE);
			CloseHandle(th);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
	}
	InterlockedExchange(&ctx.stop, 1);
	WaitForSingleObject(th, INFINITE);
	CloseHandle(th);

	/* 4) Locked draw/submit/present loop respecting pr-cmd semantics: ZERO draws may be dropped. */
	img = CTIL_N(host_dx12p_image)(64u, 64u, DX12_FORMAT_R8G8B8A8_UNORM);
	rtv = img ? CTIL_N(host_dx12p_image_view)(img) : 0u;
	pso = make_minimal_pso(dev, rs);
	if (!img || !rtv || !pso) {
		fprintf(stderr, "FAIL: phase 4 setup (img=%u rtv=%llu pso=%llu)\n", img, (unsigned long long)rtv,
			(unsigned long long)pso);
		if (pso)
			CTIL_N(host_dx12_release)(pso);
		if (img)
			CTIL_N(host_dx12p_image_free)(img);
		CTIL_N(host_dx12p_close)();
		return 1;
	}

	drops_before = CTIL_N(host_dx12p_guard_drops)();
	memset(&lctx, 0, sizeof lctx);
	lctx.rs = rs;
	lctx.pso = pso;
	lctx.rtv = rtv;
	lctx.va = va;
	lctx.img = img;
	th = CreateThread(NULL, 0, locked_draw_worker, &lctx, 0, NULL);
	if (!th) {
		fprintf(stderr, "FAIL: CreateThread phase 4\n");
		CTIL_N(host_dx12_release)(pso);
		CTIL_N(host_dx12p_image_free)(img);
		CTIL_N(host_dx12p_close)();
		return 1;
	}
	for (f = 0; f < 64u; f++) {
		int32_t rc;
		if (CTIL_N(host_dx12p_frame_prepare)(img) != 0) {
			fprintf(stderr, "FAIL: phase 4 frame_prepare %u\n", f);
			InterlockedExchange(&lctx.stop, 1);
			WaitForSingleObject(th, INFINITE);
			CloseHandle(th);
			CTIL_N(host_dx12_release)(pso);
			CTIL_N(host_dx12p_image_free)(img);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12_cmd_lock)();
		if (lctx.pr_cmd == 0u)
			lctx.pr_cmd = CTIL_N(host_dx12p_frame_begin)();
		rc = CTIL_N(host_dx12p_frame_submit)(img);
		lctx.pr_cmd = 0u;
		CTIL_N(host_dx12_cmd_unlock)();
		if (rc != 0 || CTIL_N(host_dx12p_frame_present)() != 0) {
			fprintf(stderr, "FAIL: phase 4 submit/present %u\n", f);
			InterlockedExchange(&lctx.stop, 1);
			WaitForSingleObject(th, INFINITE);
			CloseHandle(th);
			CTIL_N(host_dx12_release)(pso);
			CTIL_N(host_dx12p_image_free)(img);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		Sleep(0);
	}
	InterlockedExchange(&lctx.stop, 1);
	WaitForSingleObject(th, INFINITE);
	CloseHandle(th);

	/* Finish any command list opened by the worker after the last submit. */
	CTIL_N(host_dx12_cmd_lock)();
	if (lctx.pr_cmd != 0u) {
		int32_t rc = CTIL_N(host_dx12p_frame_submit)(img);
		lctx.pr_cmd = 0u;
		CTIL_N(host_dx12_cmd_unlock)();
		if (rc != 0 || CTIL_N(host_dx12p_frame_present)() != 0) {
			fprintf(stderr, "FAIL: phase 4 final submit/present\n");
			CTIL_N(host_dx12_release)(pso);
			CTIL_N(host_dx12p_image_free)(img);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
	} else {
		CTIL_N(host_dx12_cmd_unlock)();
	}

	drops_after = CTIL_N(host_dx12p_guard_drops)();
	CTIL_N(host_dx12p_wait)();
	CTIL_N(host_dx12_release)(pso);
	CTIL_N(host_dx12p_image_free)(img);

	if (lctx.draws <= 0) {
		fprintf(stderr, "FAIL: phase 4 recorded 0 draws\n");
		CTIL_N(host_dx12p_close)();
		return 1;
	}
	if (drops_after != drops_before) {
		fprintf(stderr, "FAIL: phase 4 dropped %u draw/cmd call(s) (before=%u after=%u)\n",
			drops_after - drops_before, drops_before, drops_after);
		CTIL_N(host_dx12p_close)();
		return 1;
	}

	/* 5) Stale RTV handle after image_free + wait must be dropped, not passed to D3D12. */
	{
		uint32_t stale_img = CTIL_N(host_dx12p_image)(64u, 64u, DX12_FORMAT_R8G8B8A8_UNORM);
		uint64_t stale_rtv = stale_img ? CTIL_N(host_dx12p_image_view)(stale_img) : 0u;
		uint32_t drops5_before, drops5_after;
		uint64_t cl5;
		if (!stale_img || !stale_rtv) {
			fprintf(stderr, "FAIL: phase 5 setup (img=%u rtv=%llu)\n", stale_img,
				(unsigned long long)stale_rtv);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_image_free)(stale_img);
		CTIL_N(host_dx12p_wait)();
		drops5_before = CTIL_N(host_dx12p_guard_drops)();
		CTIL_N(host_dx12_cmd_lock)();
		cl5 = CTIL_N(host_dx12p_frame_begin)();
		if (cl5 != 0u)
			CTIL_N(host_dx12_cmd_om_set_render_targets)(cl5, 1u, (uint64_t)(uintptr_t)&stale_rtv, 0u, 0u);
		CTIL_N(host_dx12_cmd_unlock)();
		drops5_after = CTIL_N(host_dx12p_guard_drops)();
		if (cl5 == 0u || drops5_after <= drops5_before) {
			fprintf(stderr, "FAIL: phase 5 stale RTV not dropped (cl=%llu before=%u after=%u)\n",
				(unsigned long long)cl5, drops5_before, drops5_after);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
	}

	/* 6) Present-layer graphics descriptor-table binds after frame_begin (NULL pRootSignature)
	 *    must be dropped before SetGraphicsRootDescriptorTable, with 0 debug-layer errors. */
	{
		uint32_t drops6_before, drops6_after;
		uint64_t cbv_vas[1] = { CTIL_N(host_dx12p_upload_gpu_va)(0u) };
		uint32_t cbv_offs[1] = { 0u };
		uint32_t cbv_szs[1] = { 256u };
		uint32_t inline_slots[1] = { 0u };
		uint64_t inline_gvas[1] = { 0u };
		uint32_t srvs[16];
		uint32_t smps[16];
		uint32_t uav_imgs[8];
		uint32_t uav_dims[8];
		int32_t uav_rc;
		uint32_t so_rc;
		uint64_t cl6;
		memset(srvs, 0, sizeof srvs);
		memset(smps, 0, sizeof smps);
		memset(uav_imgs, 0, sizeof uav_imgs);
		memset(uav_dims, 0, sizeof uav_dims);
		CTIL_N(host_dx12p_flush)();
		CTIL_N(host_dx12p_wait)();
		drops6_before = CTIL_N(host_dx12p_guard_drops)();
		cl6 = CTIL_N(host_dx12p_frame_begin)();
		if (cl6 == 0u) {
			fprintf(stderr, "FAIL: phase 6 frame_begin\n");
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_bind_inline_cbvs)(1u, inline_slots, cbv_offs, inline_gvas);
		CTIL_N(host_dx12p_bind_cbv_table)(31u, 0u, 1u, cbv_vas, cbv_szs);
		CTIL_N(host_dx12p_bind_textures)(0u, srvs, smps);
		uav_rc = CTIL_N(host_dx12p_gfx_bind_uavs)(1u, uav_imgs, uav_dims);
		so_rc = CTIL_N(host_dx12p_so_bind)(0u, 0u, 0u, 0u, 0u);
		CTIL_N(host_dx12p_flush)();
		CTIL_N(host_dx12p_wait)();
		drops6_after = CTIL_N(host_dx12p_guard_drops)();
		if (uav_rc != 0 || so_rc != 0u || drops6_after < drops6_before + 3u) {
			fprintf(stderr,
				"FAIL: phase 6 present root-table guard (uav_rc=%d so_rc=%u before=%u after=%u)\n",
				(int)uav_rc, so_rc, drops6_before, drops6_after);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
	}

	/* 7) Multi-entry CBV table cache hit on alternating A->B->A pattern + RS-change re-bind. */
	{
		Dx12DescriptorRangeDesc cbv_range;
		Dx12RootParamDesc cbv_param;
		Dx12RootSignatureDesc cbv_rs_desc;
		uint64_t cbv_rs, cl7;
		uint64_t vas_a[2];
		uint64_t vas_b[2];
		uint64_t vas_c[2];
		uint32_t szs[2] = { 256u, 256u };
		uint32_t u0, u1, u2, u3, u4, u5, u6;

		vas_a[0] = CTIL_N(host_dx12p_upload_gpu_va)(0u);
		vas_a[1] = CTIL_N(host_dx12p_upload_gpu_va)(256u);
		vas_b[0] = CTIL_N(host_dx12p_upload_gpu_va)(512u);
		vas_b[1] = CTIL_N(host_dx12p_upload_gpu_va)(768u);
		vas_c[0] = CTIL_N(host_dx12p_cb_gpu_va)(0u);
		vas_c[1] = CTIL_N(host_dx12p_ssbo_gpu_va)(0u);
		if (!vas_c[0])
			vas_c[0] = vas_a[0];
		if (!vas_c[1])
			vas_c[1] = vas_b[0];

		memset(&cbv_range, 0, sizeof cbv_range);
		cbv_range.range_type = DX12_DESCRIPTOR_RANGE_TYPE_CBV;
		cbv_range.num_descriptors = 18u;
		cbv_range.base_shader_register = 14u;
		memset(&cbv_param, 0, sizeof cbv_param);
		cbv_param.parameter_type = DX12_ROOT_PARAMETER_TYPE_DESCRIPTOR_TABLE;
		cbv_param.shader_visibility = DX12_SHADER_VISIBILITY_ALL;
		cbv_param.ranges = &cbv_range;
		cbv_param.num_ranges = 1u;
		memset(&cbv_rs_desc, 0, sizeof cbv_rs_desc);
		cbv_rs_desc.parameters = &cbv_param;
		cbv_rs_desc.num_parameters = 1u;
		cbv_rs = CTIL_N(host_dx12_create_root_signature)(dev, (uint64_t)(uintptr_t)&cbv_rs_desc);
		cl7 = CTIL_N(host_dx12p_frame_begin)();
		if (!cbv_rs || !cl7) {
			fprintf(stderr, "FAIL: phase 7 setup (cbv_rs=%llu cl7=%llu)\n",
				(unsigned long long)cbv_rs, (unsigned long long)cl7);
			if (cbv_rs)
				CTIL_N(host_dx12_release)(cbv_rs);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12_cmd_set_graphics_root_signature)(cl7, cbv_rs);
		u0 = CTIL_N(dx12p_cbv_desc_used_for_test)();
		CTIL_N(host_dx12p_bind_cbv_table)(0u, 0u, 2u, vas_a, szs);
		u1 = CTIL_N(dx12p_cbv_desc_used_for_test)();
		CTIL_N(host_dx12p_bind_cbv_table)(0u, 0u, 2u, vas_b, szs);
		u2 = CTIL_N(dx12p_cbv_desc_used_for_test)();
		CTIL_N(host_dx12p_bind_cbv_table)(0u, 0u, 2u, vas_a, szs);
		u3 = CTIL_N(dx12p_cbv_desc_used_for_test)();
		CTIL_N(host_dx12p_bind_cbv_table)(0u, 0u, 2u, vas_b, szs);
		CTIL_N(host_dx12p_bind_cbv_table)(0u, 0u, 2u, vas_b, szs);
		u4 = CTIL_N(dx12p_cbv_desc_used_for_test)();
		CTIL_N(host_dx12p_bind_cbv_table)(0u, 0u, 2u, vas_c, szs);
		u5 = CTIL_N(dx12p_cbv_desc_used_for_test)();
		CTIL_N(host_dx12p_bind_cbv_table)(0u, 0u, 2u, vas_c, szs);
		u6 = CTIL_N(dx12p_cbv_desc_used_for_test)();
		CTIL_N(host_dx12p_flush)();
		CTIL_N(host_dx12p_wait)();
		CTIL_N(host_dx12_release)(cbv_rs);
		if (u0 != 0u || u1 != 2u || u2 != 4u || u3 != 4u || u4 != 4u ||
		    (vas_c[0] != vas_a[0] && (u5 != 6u || u6 != 6u))) {
			fprintf(stderr, "FAIL: phase 7 CBV cache A->B->A->B->C->C used=(%u %u %u %u %u %u %u)\n",
				u0, u1, u2, u3, u4, u5, u6);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
	}

	/* 8) Verify host_dx12p_slot() and host_dx12p_cmd() accurately report C-internal flushes
	 *    (including host_dx12p_read_ssbo_at reopening P.cl on the next slot). */
	{
		uint32_t s0, s1, s2;
		uint64_t cl8, cl8_after;
		cl8 = CTIL_N(host_dx12p_frame_begin)();
		s0 = CTIL_N(host_dx12p_slot)();
		if (!cl8 || CTIL_N(host_dx12p_cmd)() != cl8) {
			fprintf(stderr, "FAIL: phase 8 frame_begin cmd mismatch cl8=%llu cmd=%llu\n",
				(unsigned long long)cl8, (unsigned long long)CTIL_N(host_dx12p_cmd)());
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		/* First read_ssbo_at ensures wb_staging and sets wb_pending=1 (dst_off + bytes == total_bytes). */
		if (CTIL_N(host_dx12p_read_ssbo_at)(0u, 0u, 256u, 256u) != 0) {
			fprintf(stderr, "FAIL: phase 8 first host_dx12p_read_ssbo_at\n");
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		s0 = CTIL_N(host_dx12p_slot)();
		/* Second read_ssbo_at with dst_off=0 triggers exactly one C-internal flush + reopen. */
		if (CTIL_N(host_dx12p_read_ssbo_at)(256u, 0u, 256u, 256u) != 0) {
			fprintf(stderr, "FAIL: phase 8 second host_dx12p_read_ssbo_at\n");
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		s1 = CTIL_N(host_dx12p_slot)();
		cl8_after = CTIL_N(host_dx12p_cmd)();
		{
			uint32_t infl = CTIL_N(host_dx12p_in_flight)();
			uint32_t want_s1 = infl ? (s0 + 1u) % infl : 0u;
			if (s1 != want_s1 || cl8_after == 0u) {
				fprintf(stderr, "FAIL: phase 8 expected C-internal flush slot=%u (got %u, infl=%u) and reopened cmd (%llu)\n",
					want_s1, s1, infl, (unsigned long long)cl8_after);
				CTIL_N(host_dx12p_close)();
				return 1;
			}
			CTIL_N(host_dx12p_flush)();
			s2 = CTIL_N(host_dx12p_slot)();
			if (CTIL_N(host_dx12p_cmd)() != 0u || s2 != (infl ? (s1 + 1u) % infl : 0u)) {
				fprintf(stderr, "FAIL: phase 8 post-flush state slot=%u (was %u, infl=%u) cmd=%llu\n",
					s2, s1, infl, (unsigned long long)CTIL_N(host_dx12p_cmd)());
				CTIL_N(host_dx12p_close)();
				return 1;
			}
		}
		CTIL_N(host_dx12p_wait)();
	}

	/* 9) Intra-frame flush preserves SRV/sampler/CBV descriptor-table caches per slot;
	 *    texture/sampler destruction invalidates cached tables; hi_unit prefix trimming works cleanly. */
	{
		Dx12DescriptorRangeDesc ranges9[4];
		Dx12RootParamDesc params9[4];
		Dx12RootSignatureDesc rs9_desc;
		Dx12SamplerDesc sdesc;
		uint64_t rs9, cl9;
		uint32_t img, img2, smp, smp2, infl, i;
		uint32_t srvs[32], smps[32];
		uint32_t offs_p9[2] = { 1024u, 1280u };
		uint32_t szs_p9[2] = { 256u, 256u };
		uint32_t srv_b, srv_a, smp_b, smp_a, cbv_b, cbv_a;

		memset(ranges9, 0, sizeof ranges9);
		ranges9[0].range_type = DX12_DESCRIPTOR_RANGE_TYPE_CBV;
		ranges9[0].num_descriptors = 18u;
		ranges9[0].base_shader_register = 14u;
		ranges9[1].range_type = DX12_DESCRIPTOR_RANGE_TYPE_SRV;
		ranges9[1].num_descriptors = 32u;
		ranges9[1].base_shader_register = 0u;
		ranges9[2].range_type = DX12_DESCRIPTOR_RANGE_TYPE_SAMPLER;
		ranges9[2].num_descriptors = 32u;
		ranges9[2].base_shader_register = 0u;
		ranges9[3].range_type = DX12_DESCRIPTOR_RANGE_TYPE_UAV;
		ranges9[3].num_descriptors = 16u;
		ranges9[3].base_shader_register = 0u;
		memset(params9, 0, sizeof params9);
		for (i = 0u; i < 4u; i++) {
			params9[i].parameter_type = DX12_ROOT_PARAMETER_TYPE_DESCRIPTOR_TABLE;
			params9[i].shader_visibility = DX12_SHADER_VISIBILITY_ALL;
			params9[i].ranges = &ranges9[i];
			params9[i].num_ranges = 1u;
		}
		memset(&rs9_desc, 0, sizeof rs9_desc);
		rs9_desc.parameters = params9;
		rs9_desc.num_parameters = 4u;
		rs9 = CTIL_N(host_dx12_create_root_signature)(dev, (uint64_t)(uintptr_t)&rs9_desc);

		img = CTIL_N(host_dx12p_image)(16u, 16u, 28u /* DXGI_FORMAT_R8G8B8A8_UNORM */);
		memset(&sdesc, 0, sizeof sdesc);
		sdesc.filter = 0u;
		sdesc.address_u = 3u;
		sdesc.address_v = 3u;
		sdesc.address_w = 3u;
		sdesc.max_anisotropy = 1u;
		sdesc.max_lod = 1000.0f;
		smp = CTIL_N(host_dx12p_sampler_make)((uint64_t)(uintptr_t)&sdesc);
		if (!rs9 || !img || !smp) {
			fprintf(stderr, "FAIL: phase 9 setup (rs9=%llu img=%u smp=%u)\n",
				(unsigned long long)rs9, img, smp);
			if (rs9) CTIL_N(host_dx12_release)(rs9);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		CTIL_N(host_dx12p_texture_slots)(1u, 2u);
		memset(srvs, 0, sizeof srvs);
		memset(smps, 0, sizeof smps);
		srvs[0] = img;
		srvs[2] = img;
		smps[0] = smp;
		smps[2] = smp;

		infl = CTIL_N(host_dx12p_in_flight)();
		if (infl == 0u) infl = 1u;
		/* Warm up every in-flight slot across intra-frame flushes. */
		for (i = 0u; i < infl; i++) {
			cl9 = CTIL_N(host_dx12p_frame_begin)();
			if (!cl9) {
				fprintf(stderr, "FAIL: phase 9 warmup frame_begin %u\n", i);
				CTIL_N(host_dx12p_texture_slots)(2u, 3u);
				CTIL_N(host_dx12_release)(rs9);
				CTIL_N(host_dx12p_close)();
				return 1;
			}
			CTIL_N(host_dx12_cmd_set_graphics_root_signature)(cl9, rs9);
			CTIL_N(host_dx12p_bind_textures)(0x5u, srvs, smps);
			CTIL_N(host_dx12p_bind_cbv_table)(0u, 0u, 2u, offs_p9, szs_p9);
			CTIL_N(host_dx12p_flush)();
		}

		/* Re-enter warmed slot: SRV, sampler, and CBV caches must HIT across flush. */
		cl9 = CTIL_N(host_dx12p_frame_begin)();
		if (!cl9) {
			fprintf(stderr, "FAIL: phase 9 verify frame_begin\n");
			CTIL_N(host_dx12p_texture_slots)(2u, 3u);
			CTIL_N(host_dx12_release)(rs9);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		srv_b = CTIL_N(dx12p_srv_tbl_used_for_test)();
		smp_b = CTIL_N(dx12p_smp_tbl_count_for_test)();
		cbv_b = CTIL_N(dx12p_cbv_desc_used_for_test)();
		CTIL_N(host_dx12_cmd_set_graphics_root_signature)(cl9, rs9);
		CTIL_N(host_dx12p_bind_textures)(0x5u, srvs, smps);
		CTIL_N(host_dx12p_bind_textures)(0u, srvs, smps);
		CTIL_N(host_dx12p_bind_cbv_table)(0u, 0u, 2u, offs_p9, szs_p9);
		srv_a = CTIL_N(dx12p_srv_tbl_used_for_test)();
		smp_a = CTIL_N(dx12p_smp_tbl_count_for_test)();
		cbv_a = CTIL_N(dx12p_cbv_desc_used_for_test)();
		if (srv_b == 0u || smp_b == 0u || cbv_b == 0u ||
		    srv_a != srv_b || smp_a != smp_b || cbv_a != cbv_b) {
			fprintf(stderr, "FAIL: phase 9 cache persist miss srv=(%u->%u) smp=(%u->%u) cbv=(%u->%u)\n",
				srv_b, srv_a, smp_b, smp_a, cbv_b, cbv_a);
			CTIL_N(host_dx12p_flush)();
			CTIL_N(host_dx12p_wait)();
			CTIL_N(host_dx12p_texture_slots)(2u, 3u);
			CTIL_N(host_dx12_release)(rs9);
			CTIL_N(host_dx12p_close)();
			return 1;
		}

		/* Destroy + recreate image: SRV cache must miss (gen bumped), sampler must still hit. */
		CTIL_N(host_dx12p_image_free)(img);
		img2 = CTIL_N(host_dx12p_image)(16u, 16u, 28u);
		srvs[0] = img2;
		srvs[2] = img2;
		CTIL_N(host_dx12p_bind_textures)(0x5u, srvs, smps);
		if (CTIL_N(dx12p_srv_tbl_used_for_test)() != srv_a + 1u ||
		    CTIL_N(dx12p_smp_tbl_count_for_test)() != smp_a) {
			fprintf(stderr, "FAIL: phase 9 image recreate invalidation srv=%u (want %u) smp=%u (want %u)\n",
				CTIL_N(dx12p_srv_tbl_used_for_test)(), srv_a + 1u,
				CTIL_N(dx12p_smp_tbl_count_for_test)(), smp_a);
			CTIL_N(host_dx12p_flush)();
			CTIL_N(host_dx12p_wait)();
			CTIL_N(host_dx12p_texture_slots)(2u, 3u);
			CTIL_N(host_dx12_release)(rs9);
			CTIL_N(host_dx12p_close)();
			return 1;
		}

		/* Destroy + recreate sampler: sampler cache must miss (smp_gen bumped), SRV must still hit. */
		CTIL_N(host_dx12p_sampler_free)(smp);
		smp2 = CTIL_N(host_dx12p_sampler_make)((uint64_t)(uintptr_t)&sdesc);
		smps[0] = smp2;
		smps[2] = smp2;
		CTIL_N(host_dx12p_bind_textures)(0x5u, srvs, smps);
		if (CTIL_N(dx12p_srv_tbl_used_for_test)() != srv_a + 1u ||
		    CTIL_N(dx12p_smp_tbl_count_for_test)() != smp_a + 1u) {
			fprintf(stderr, "FAIL: phase 9 sampler recreate invalidation srv=%u (want %u) smp=%u (want %u)\n",
				CTIL_N(dx12p_srv_tbl_used_for_test)(), srv_a + 1u,
				CTIL_N(dx12p_smp_tbl_count_for_test)(), smp_a + 1u);
			CTIL_N(host_dx12p_flush)();
			CTIL_N(host_dx12p_wait)();
			CTIL_N(host_dx12p_texture_slots)(2u, 3u);
			CTIL_N(host_dx12_release)(rs9);
			CTIL_N(host_dx12p_close)();
			return 1;
		}

		CTIL_N(host_dx12p_flush)();
		CTIL_N(host_dx12p_wait)();
		CTIL_N(host_dx12p_texture_slots)(2u, 3u);
		CTIL_N(host_dx12p_image_free)(img2);
		CTIL_N(host_dx12p_sampler_free)(smp2);
		CTIL_N(host_dx12_release)(rs9);
	}

	/* 9) 14-slot batched inline CBV bind (mixing upload offsets + direct GPU VAs) with 0 debug errors. */
	{
		Dx12RootParamDesc params[14];
		Dx12RootSignatureDesc rs_desc;
		uint64_t cbv14_rs, cl9;
		uint32_t slots[14], offs[14], i;
		uint64_t gvas[14];
		uint32_t drops9_before, drops9_after;

		memset(params, 0, sizeof params);
		for (i = 0u; i < 14u; i++) {
			params[i].parameter_type = DX12_ROOT_PARAMETER_TYPE_CBV;
			params[i].shader_visibility = DX12_SHADER_VISIBILITY_ALL;
			params[i].shader_register = i;
			slots[i] = i;
			offs[i] = i * 256u;
			gvas[i] = (i & 1u) ? (va + (uint64_t)(i * 256u)) : 0u;
		}
		memset(&rs_desc, 0, sizeof rs_desc);
		rs_desc.parameters = params;
		rs_desc.num_parameters = 14u;
		cbv14_rs = CTIL_N(host_dx12_create_root_signature)(dev, (uint64_t)(uintptr_t)&rs_desc);
		cl9 = CTIL_N(host_dx12p_frame_begin)();
		if (!cbv14_rs || !cl9) {
			fprintf(stderr, "FAIL: phase 9 setup (rs=%llu cl9=%llu)\n",
				(unsigned long long)cbv14_rs, (unsigned long long)cl9);
			if (cbv14_rs)
				CTIL_N(host_dx12_release)(cbv14_rs);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
		drops9_before = CTIL_N(host_dx12p_guard_drops)();
		CTIL_N(host_dx12_cmd_set_graphics_root_signature)(cl9, cbv14_rs);
		CTIL_N(host_dx12p_bind_inline_cbvs)(14u, slots, offs, gvas);
		CTIL_N(host_dx12p_flush)();
		CTIL_N(host_dx12p_wait)();
		drops9_after = CTIL_N(host_dx12p_guard_drops)();
		CTIL_N(host_dx12_release)(cbv14_rs);
		if (drops9_after != drops9_before) {
			fprintf(stderr, "FAIL: phase 9 batched inline CBVs dropped (%u -> %u)\n",
				drops9_before, drops9_after);
			CTIL_N(host_dx12p_close)();
			return 1;
		}
	}

	errs = CTIL_N(host_dx12p_debug_errors)();
	CTIL_N(host_dx12p_close)();
	if (errs != 0) {
		fprintf(stderr, "FAIL: debug_errors=%d\n", (int)errs);
		return 1;
	}
	printf("OK dx12_cmd_root_guard frames=64 locked_draws=%ld drops_phase4=0 phase5=ok phase6=ok phase7=ok phase8=ok phase9=ok errs=%d\n",
	       (long)lctx.draws, (int)errs);
	return 0;
#endif
}
