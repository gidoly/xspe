/* dx12_cmd_root_guard.c - regression test for DX12 graphics root-sig/PSO
 * guards and concurrent frame_begin/frame_end vs root-CBV/draw calls.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#ifdef _WIN32
#include <windows.h>
#endif

#include "dx12.h"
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
#endif

const struct ctil_state_var CTIL_N(state)[] = { { NULL, NULL, 0 } };

int64_t CTIL_N(main)(void)
{
#ifndef _WIN32
	printf("SKIP dx12_cmd_root_guard (windows only)\n");
	return 0;
#else
	uint64_t cl, rs, va;
	struct worker_ctx ctx;
	HANDLE th;
	int32_t errs;
	uint32_t f;

	if (CTIL_N(host_dx12p_open)(64u, 64u, 2u | 16u) < 0) {
		fprintf(stderr, "FAIL: host_dx12p_open\n");
		return 1;
	}
	rs = CTIL_N(host_dx12p_root_signature)();
	cl = CTIL_N(host_dx12p_frame_begin)();
	if (!cl || !rs) {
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

	/* 3) Concurrent frame_begin/frame_end vs graphics root CBV/draw calls. */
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

	errs = CTIL_N(host_dx12p_debug_errors)();
	CTIL_N(host_dx12p_close)();
	if (errs != 0) {
		fprintf(stderr, "FAIL: debug_errors=%d\n", (int)errs);
		return 1;
	}
	printf("OK dx12_cmd_root_guard frames=64 errs=%d\n", (int)errs);
	return 0;
#endif
}
