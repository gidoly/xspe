/* resolute_test.c - pure C99 D3D12 resolute verification test (dx12_resolute).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled with -std=c99 -Wall -Wextra -Werror and linked against
 * -ld3d12 -ldxgi -ldxguid. Exercises offscreen D3D12 presenter open,
 * ID3D12Debug + ID3D12InfoQueue validation, upload ring, clear pass,
 * vertex-colored triangle draw, textured triangle draw, writeback readback,
 * pixel query, PPM dump, and clean shutdown with 0 debug-layer errors/warnings.
 */
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef COBJMACROS
#define COBJMACROS
#endif
#include <windows.h>
#include <d3dcommon.h>

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "dx12.h"

void CTIL_N(trap)(const char *what, const char *where)
{
	fprintf(stderr, "trap: %s at %s\n", what ? what : "", where ? where : "");
	abort();
}

typedef HRESULT(WINAPI *pfn_D3DCompile)(const void *src, SIZE_T src_size, const char *src_name,
	const void *defines, void *include, const char *entrypoint, const char *target, UINT flags1, UINT flags2,
	ID3DBlob **code, ID3DBlob **errors);

static pfn_D3DCompile load_d3dcompile(HMODULE *out_mod)
{
	HMODULE mod = LoadLibraryA("d3dcompiler_47.dll");
	union {
		FARPROC raw;
		pfn_D3DCompile fn;
	} u;
	if (!mod) {
		fprintf(stderr, "LoadLibraryA(d3dcompiler_47.dll) failed (%lu)\n", (unsigned long)GetLastError());
		return NULL;
	}
	u.raw = GetProcAddress(mod, "D3DCompile");
	if (!u.fn) {
		fprintf(stderr, "GetProcAddress(D3DCompile) failed\n");
		FreeLibrary(mod);
		return NULL;
	}
	*out_mod = mod;
	return u.fn;
}

static ID3DBlob *compile_hlsl(pfn_D3DCompile fn, const char *src, const char *entry, const char *target)
{
	ID3DBlob *code = NULL;
	ID3DBlob *errs = NULL;
	HRESULT hr = fn(src, strlen(src), "dx12_resolute.hlsl", NULL, NULL, entry, target, 0, 0, &code, &errs);
	if (FAILED(hr) || !code) {
		fprintf(stderr, "D3DCompile(%s, %s) failed (0x%08lX): %s\n", entry, target, (unsigned long)hr,
			errs ? (const char *)ID3D10Blob_GetBufferPointer(errs) : "(no message)");
		if (errs)
			ID3D10Blob_Release(errs);
		if (code)
			ID3D10Blob_Release(code);
		return NULL;
	}
	if (errs)
		ID3D10Blob_Release(errs);
	return code;
}

struct test_vertex {
	float x, y;
	float r, g, b, a;
	float u, v;
};

static const char g_hlsl_src[] =
	"cbuffer ModeCB : register(b0) {\n"
	"    uint use_tex;\n"
	"    uint3 pad;\n"
	"};\n"
	"Texture2D tex0 : register(t0);\n"
	"SamplerState smp0 : register(s0);\n"
	"struct VSIn {\n"
	"    float2 pos : POSITION;\n"
	"    float4 col : COLOR;\n"
	"    float2 uv  : TEXCOORD0;\n"
	"};\n"
	"struct PSIn {\n"
	"    float4 pos : SV_POSITION;\n"
	"    float4 col : COLOR;\n"
	"    float2 uv  : TEXCOORD0;\n"
	"};\n"
	"PSIn VSMain(VSIn i) {\n"
	"    PSIn o;\n"
	"    o.pos = float4(i.pos, 0.0f, 1.0f);\n"
	"    o.col = i.col;\n"
	"    o.uv  = i.uv;\n"
	"    return o;\n"
	"}\n"
	"float4 PSMain(PSIn i) : SV_TARGET {\n"
	"    if (use_tex != 0u)\n"
	"        return tex0.Sample(smp0, i.uv);\n"
	"    return i.col;\n"
	"}\n";

int main(int argc, char **argv)
{
	HMODULE comp_dll = NULL;
	pfn_D3DCompile compile_fn = NULL;
	ID3DBlob *vs_blob = NULL;
	ID3DBlob *ps_blob = NULL;
	uint64_t dev = 0, root_sig = 0, pso = 0, pso_st_write = 0, pso_st_test = 0, smp_gpu = 0;
	uint32_t color_img = 0, draw_img = 0, depth_img = 0, ds_img = 0, st_img = 0, tex_img = 0;
	uint32_t px;
	Dx12ClearValue cv1, cv2;
	int rc = 1;

	if (CTIL_N(host_dx12p_open)(64, 64, 2) != 0) {
		fprintf(stderr, "host_dx12p_open failed\n");
		return 1;
	}
	printf("dx12 adapter: %s\n", CTIL_N(host_dx12p_adapter_name)());
	printf("dx12 debug layer: %s\n", CTIL_N(host_dx12_debug_active)() ? "active" : "off");
	if (!CTIL_N(host_dx12_debug_active)()) {
		fprintf(stderr, "D3D12 debug layer is not active\n");
		goto cleanup;
	}

	dev = CTIL_N(host_dx12p_device)();
	root_sig = CTIL_N(host_dx12p_root_signature)();
	if (!dev || !CTIL_N(host_dx12p_queue)() || !root_sig || !CTIL_N(host_dx12p_srv_heap)() ||
	    !CTIL_N(host_dx12p_sampler_heap)()) {
		fprintf(stderr, "missing presenter D3D12 objects\n");
		goto cleanup;
	}
	if (CTIL_N(host_dx12p_in_flight)() < 1 || CTIL_N(host_dx12p_upload_size)() < (1u << 20) ||
	    CTIL_N(host_dx12p_upload_buffer)(0) == 0 || CTIL_N(host_dx12p_upload_gpu_va)(0) == 0) {
		fprintf(stderr, "upload ring check failed\n");
		goto cleanup;
	}

	memset(&cv1, 0, sizeof cv1);
	cv1.format = DX12_FORMAT_R8G8B8A8_UNORM;
	cv1.color[0] = 1.0f;
	cv1.color[1] = 64.0f / 255.0f;
	cv1.color[2] = 128.0f / 255.0f;
	cv1.color[3] = 1.0f;

	memset(&cv2, 0, sizeof cv2);
	cv2.format = DX12_FORMAT_R8G8B8A8_UNORM;
	cv2.color[0] = 0.0f;
	cv2.color[1] = 0.0f;
	cv2.color[2] = 64.0f / 255.0f;
	cv2.color[3] = 1.0f;

	color_img = CTIL_N(host_dx12p_image_clear)(64, 64, DX12_FORMAT_R8G8B8A8_UNORM, &cv1);
	draw_img = CTIL_N(host_dx12p_image_clear)(64, 64, DX12_FORMAT_R8G8B8A8_UNORM, &cv2);
	depth_img = CTIL_N(host_dx12p_image)(64, 64, DX12_FORMAT_D32_FLOAT);
	ds_img = CTIL_N(host_dx12p_image)(64, 64, DX12_FORMAT_D24_UNORM_S8_UINT);
	st_img = CTIL_N(host_dx12p_image_clear)(64, 64, DX12_FORMAT_R8G8B8A8_UNORM, &cv2);
	tex_img = CTIL_N(host_dx12p_texture)(4, 4, 1, 1, 1, DX12_FORMAT_R8G8B8A8_UNORM, 0);
	if (!color_img || !draw_img || !depth_img || !ds_img || !st_img || !tex_img) {
		fprintf(stderr, "image/texture allocation failed (%u, %u, %u, %u, %u, %u)\n", color_img, draw_img,
			depth_img, ds_img, st_img, tex_img);
		goto cleanup;
	}

	/* ---- Pass 1: offscreen clear + readback check ---- */
	{
		uint64_t cl = CTIL_N(host_dx12p_frame_begin)();
		uint64_t rtv = CTIL_N(host_dx12p_image_view)(color_img);
		uint64_t dsv = CTIL_N(host_dx12p_image_view)(depth_img);
		float clear_col[4];
		clear_col[0] = 1.0f;
		clear_col[1] = 64.0f / 255.0f;
		clear_col[2] = 128.0f / 255.0f;
		clear_col[3] = 1.0f;
		if (!cl || !rtv || !dsv) {
			fprintf(stderr, "frame_begin or view failed\n");
			goto cleanup;
		}
		CTIL_N(host_dx12_cmd_clear_render_target_view)(cl, rtv, (uint64_t)(uintptr_t)clear_col, 0, 0);
		CTIL_N(host_dx12_cmd_clear_depth_stencil_view)(cl, dsv, DX12_CLEAR_FLAG_DEPTH, 1.0f, 0, 0, 0);
		if (CTIL_N(host_dx12p_frame_end)(color_img) != 0) {
			fprintf(stderr, "frame_end (clear) failed\n");
			goto cleanup;
		}
		px = CTIL_N(host_dx12p_pixel)(10, 10);
		if (px != 0xFF4080FFu) {
			fprintf(stderr, "clear pixel mismatch: got 0x%08X, expected 0xFF4080FF\n", px);
			goto cleanup;
		}
	}

	/* ---- Pass 2: triangle + textured triangle draw ---- */
	compile_fn = load_d3dcompile(&comp_dll);
	if (!compile_fn)
		goto cleanup;
	vs_blob = compile_hlsl(compile_fn, g_hlsl_src, "VSMain", "vs_5_0");
	ps_blob = compile_hlsl(compile_fn, g_hlsl_src, "PSMain", "ps_5_0");
	if (!vs_blob || !ps_blob)
		goto cleanup;

	{
		Dx12InputElementDesc elems[3];
		Dx12GraphicsPipelineDesc pd;
		Dx12SamplerDesc sd;
		memset(elems, 0, sizeof elems);
		elems[0].semantic_name = "POSITION";
		elems[0].format = DX12_FORMAT_R32G32_FLOAT;
		elems[0].aligned_byte_offset = 0;
		elems[1].semantic_name = "COLOR";
		elems[1].format = DX12_FORMAT_R32G32B32A32_FLOAT;
		elems[1].aligned_byte_offset = 8;
		elems[2].semantic_name = "TEXCOORD";
		elems[2].format = DX12_FORMAT_R32G32_FLOAT;
		elems[2].aligned_byte_offset = 24;

		memset(&pd, 0, sizeof pd);
		pd.root_signature = root_sig;
		pd.vs_bytecode = ID3D10Blob_GetBufferPointer(vs_blob);
		pd.vs_size = (uint64_t)ID3D10Blob_GetBufferSize(vs_blob);
		pd.ps_bytecode = ID3D10Blob_GetBufferPointer(ps_blob);
		pd.ps_size = (uint64_t)ID3D10Blob_GetBufferSize(ps_blob);
		pd.input_elements = elems;
		pd.num_input_elements = 3;
		pd.primitive_topology_type = DX12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE;
		pd.fill_mode = DX12_FILL_MODE_SOLID;
		pd.cull_mode = DX12_CULL_MODE_NONE;
		pd.num_render_targets = 1;
		pd.rtv_formats[0] = DX12_FORMAT_R8G8B8A8_UNORM;
		pd.dsv_format = DX12_FORMAT_D32_FLOAT;
		pd.sample_count = 1;
		pso = CTIL_N(host_dx12_create_graphics_pipeline_state)(dev, (uint64_t)(uintptr_t)&pd);
		if (!pso) {
			fprintf(stderr, "create_graphics_pipeline_state failed\n");
			goto cleanup;
		}

		memset(&sd, 0, sizeof sd);
		sd.filter = DX12_FILTER_MIN_MAG_MIP_POINT;
		sd.address_u = DX12_TEXTURE_ADDRESS_MODE_CLAMP;
		sd.address_v = DX12_TEXTURE_ADDRESS_MODE_CLAMP;
		sd.address_w = DX12_TEXTURE_ADDRESS_MODE_CLAMP;
		sd.max_anisotropy = 1;
		sd.comparison_func = DX12_COMPARISON_FUNC_NEVER;
		sd.max_lod = 1000.0f;
		smp_gpu = CTIL_N(host_dx12p_sampler_create)(&sd);
		if (!smp_gpu) {
			fprintf(stderr, "sampler_create failed\n");
			goto cleanup;
		}
	}

	{
		/* Upload 4x4 orange RGBA8 texture (255, 128, 0, 255) at offset 0 */
		uint32_t texels[16];
		uint32_t i;
		/* Left green triangle + right textured triangle */
		struct test_vertex verts[6] = {
			{ -0.80f, -0.60f, 0.0f, 1.0f, 0.0f, 1.0f, 0.0f, 0.0f },
			{ -0.45f, 0.70f, 0.0f, 1.0f, 0.0f, 1.0f, 0.0f, 0.0f },
			{ -0.10f, -0.60f, 0.0f, 1.0f, 0.0f, 1.0f, 0.0f, 0.0f },
			{ 0.10f, -0.60f, 1.0f, 1.0f, 1.0f, 1.0f, 0.25f, 0.75f },
			{ 0.45f, 0.70f, 1.0f, 1.0f, 1.0f, 1.0f, 0.50f, 0.25f },
			{ 0.80f, -0.60f, 1.0f, 1.0f, 1.0f, 1.0f, 0.75f, 0.75f },
		};
		uint32_t cb_solid[4] = { 0u, 0u, 0u, 0u };
		uint32_t cb_tex[4] = { 1u, 0u, 0u, 0u };
		uint32_t tex_off = 0u;
		uint32_t vb_off = 512u;
		uint32_t cb0_off = 1024u;
		uint32_t cb1_off = 1280u;
		uint64_t cl;
		uint64_t rtv = CTIL_N(host_dx12p_image_view)(draw_img);
		uint64_t dsv = CTIL_N(host_dx12p_image_view)(depth_img);
		uint64_t heaps[2];
		Dx12Viewport vp;
		Dx12Rect sc;
		Dx12VertexBufferView vbv;
		float bg[4] = { 0.0f, 0.0f, 64.0f / 255.0f, 1.0f };

		for (i = 0; i < 16; i++)
			texels[i] = 0xFF0080FFu; /* little-endian RGBA = (255, 128, 0, 255) */
		CTIL_N(host_dx12p_put_bytes)(tex_off, texels, sizeof texels);
		CTIL_N(host_dx12p_put_bytes)(vb_off, verts, sizeof verts);
		CTIL_N(host_dx12p_put_constants)(cb0_off, cb_solid, sizeof cb_solid);
		CTIL_N(host_dx12p_put_constants)(cb1_off, cb_tex, sizeof cb_tex);

		cl = CTIL_N(host_dx12p_frame_begin)();
		CTIL_N(host_dx12p_texture_copy)(tex_img, 0, 0, 4, 4, 1, tex_off);
		CTIL_N(host_dx12p_image_use)(tex_img, 1);
		CTIL_N(host_dx12p_image_use)(draw_img, 0);

		CTIL_N(host_dx12_cmd_clear_render_target_view)(cl, rtv, (uint64_t)(uintptr_t)bg, 0, 0);
		CTIL_N(host_dx12_cmd_clear_depth_stencil_view)(cl, dsv, DX12_CLEAR_FLAG_DEPTH, 1.0f, 0, 0, 0);
		CTIL_N(host_dx12_cmd_om_set_render_targets)(cl, 1, (uint64_t)(uintptr_t)&rtv, 0,
							    (uint64_t)(uintptr_t)&dsv);

		memset(&vp, 0, sizeof vp);
		vp.width = 64.0f;
		vp.height = 64.0f;
		vp.max_depth = 1.0f;
		sc.left = 0;
		sc.top = 0;
		sc.right = 64;
		sc.bottom = 64;
		CTIL_N(host_dx12_cmd_rs_set_viewports)(cl, 1, (uint64_t)(uintptr_t)&vp);
		CTIL_N(host_dx12_cmd_rs_set_scissor_rects)(cl, 1, (uint64_t)(uintptr_t)&sc);

		heaps[0] = CTIL_N(host_dx12p_srv_heap)();
		heaps[1] = CTIL_N(host_dx12p_sampler_heap)();
		CTIL_N(host_dx12_cmd_set_descriptor_heaps)(cl, 2, (uint64_t)(uintptr_t)heaps);
		CTIL_N(host_dx12_cmd_set_graphics_root_signature)(cl, root_sig);
		CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso);
		CTIL_N(host_dx12_cmd_ia_set_primitive_topology)(cl, DX12_PRIMITIVE_TOPOLOGY_TRIANGLELIST);

		vbv.buffer_location = CTIL_N(host_dx12p_upload_gpu_va)(vb_off);
		vbv.size_in_bytes = (uint32_t)sizeof verts;
		vbv.stride_in_bytes = (uint32_t)sizeof(struct test_vertex);
		CTIL_N(host_dx12_cmd_ia_set_vertex_buffers)(cl, 0, 1, (uint64_t)(uintptr_t)&vbv);

		CTIL_N(host_dx12_cmd_set_graphics_root_descriptor_table)(cl, 2,
									 CTIL_N(host_dx12p_image_srv_gpu)(tex_img));
		CTIL_N(host_dx12_cmd_set_graphics_root_descriptor_table)(cl, 3, smp_gpu);

		/* Draw 1: vertex-colored green triangle */
		CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(
			cl, 0, CTIL_N(host_dx12p_upload_gpu_va)(cb0_off));
		CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 0, 0);

		/* Draw 2: textured orange triangle */
		CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(
			cl, 0, CTIL_N(host_dx12p_upload_gpu_va)(cb1_off));
		CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 3, 0);

		/* Also test read_image -> writeback buffer */
		if (CTIL_N(host_dx12p_read_image)(tex_img, 4, 4, 0, 4) != 0) {
			fprintf(stderr, "host_dx12p_read_image failed\n");
			goto cleanup;
		}
		if (CTIL_N(host_dx12p_frame_end)(draw_img) != 0) {
			fprintf(stderr, "frame_end (draw) failed\n");
			goto cleanup;
		}
	}

	/* Verify writeback buffer content from read_image */
	if (CTIL_N(host_dx12p_get)(0, 4) != 0xFF0080FFu) {
		fprintf(stderr, "writeback texel mismatch: got 0x%08X, expected 0xFF0080FF\n",
			CTIL_N(host_dx12p_get)(0, 4));
		goto cleanup;
	}

	/* Verify corner (background), left triangle (green), right triangle (textured orange) */
	px = CTIL_N(host_dx12p_pixel)(2, 2);
	if (px != 0x000040FFu) {
		fprintf(stderr, "bg pixel (2,2) mismatch: got 0x%08X, expected 0x000040FF\n", px);
		goto cleanup;
	}
	px = CTIL_N(host_dx12p_pixel)(18, 36);
	if (px != 0x00FF00FFu) {
		fprintf(stderr, "left triangle pixel (18,36) mismatch: got 0x%08X, expected 0x00FF00FF\n", px);
		goto cleanup;
	}
	px = CTIL_N(host_dx12p_pixel)(46, 36);
	if (px != 0xFF8000FFu) {
		fprintf(stderr, "right textured triangle pixel (46,36) mismatch: got 0x%08X, expected 0xFF8000FF\n", px);
		goto cleanup;
	}

	if (argc > 1 && CTIL_N(host_dx12p_dump)(argv[1]) != 0) {
		fprintf(stderr, "host_dx12p_dump(%s) failed\n", argv[1]);
		goto cleanup;
	}

	/* ---- Pass 3: stencil mask + depth bias pass ---- */
	{
		Dx12InputElementDesc elems[3];
		Dx12GraphicsPipelineDesc pd;
		struct test_vertex verts[6] = {
			/* Left mask triangle (stencil=0x55) */
			{ -0.80f, -0.60f, 0.0f, 1.0f, 0.0f, 1.0f, 0.0f, 0.0f },
			{ -0.45f, 0.70f, 0.0f, 1.0f, 0.0f, 1.0f, 0.0f, 0.0f },
			{ -0.10f, -0.60f, 0.0f, 1.0f, 0.0f, 1.0f, 0.0f, 0.0f },
			/* Full-viewport blue triangle (drawn only where stencil == 0x55) */
			{ -1.0f, -1.0f, 0.0f, 0.0f, 1.0f, 1.0f, 0.0f, 0.0f },
			{ 0.0f, 3.0f, 0.0f, 0.0f, 1.0f, 1.0f, 0.0f, 0.0f },
			{ 3.0f, -1.0f, 0.0f, 0.0f, 1.0f, 1.0f, 0.0f, 0.0f },
		};
		uint32_t cb_solid[4] = { 0u, 0u, 0u, 0u };
		uint32_t vb_off = 2048u;
		uint32_t cb_off = 2560u;
		uint64_t cl;
		uint64_t rtv = CTIL_N(host_dx12p_image_view)(st_img);
		uint64_t dsv = CTIL_N(host_dx12p_image_view)(ds_img);
		Dx12Viewport vp;
		Dx12Rect sc;
		Dx12VertexBufferView vbv;
		float bg[4] = { 0.0f, 0.0f, 64.0f / 255.0f, 1.0f };

		memset(elems, 0, sizeof elems);
		elems[0].semantic_name = "POSITION";
		elems[0].format = DX12_FORMAT_R32G32_FLOAT;
		elems[0].aligned_byte_offset = 0;
		elems[1].semantic_name = "COLOR";
		elems[1].format = DX12_FORMAT_R32G32B32A32_FLOAT;
		elems[1].aligned_byte_offset = 8;
		elems[2].semantic_name = "TEXCOORD";
		elems[2].format = DX12_FORMAT_R32G32_FLOAT;
		elems[2].aligned_byte_offset = 24;

		memset(&pd, 0, sizeof pd);
		pd.root_signature = root_sig;
		pd.vs_bytecode = ID3D10Blob_GetBufferPointer(vs_blob);
		pd.vs_size = (uint64_t)ID3D10Blob_GetBufferSize(vs_blob);
		pd.ps_bytecode = ID3D10Blob_GetBufferPointer(ps_blob);
		pd.ps_size = (uint64_t)ID3D10Blob_GetBufferSize(ps_blob);
		pd.input_elements = elems;
		pd.num_input_elements = 3;
		pd.primitive_topology_type = DX12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE;
		pd.fill_mode = DX12_FILL_MODE_SOLID;
		pd.cull_mode = DX12_CULL_MODE_NONE;
		pd.depth_enable = 1;
		pd.depth_write = 1;
		pd.depth_func = DX12_COMPARISON_FUNC_LESS_EQUAL;
		pd.stencil_enable = 1;
		pd.stencil_read_mask = 0xFF;
		pd.stencil_write_mask = 0xFF;
		pd.front_face.stencil_fail_op = DX12_STENCIL_OP_KEEP;
		pd.front_face.stencil_depth_fail_op = DX12_STENCIL_OP_KEEP;
		pd.front_face.stencil_pass_op = DX12_STENCIL_OP_REPLACE;
		pd.front_face.stencil_func = DX12_COMPARISON_FUNC_ALWAYS;
		pd.back_face = pd.front_face;
		pd.rt_blend[0].write_mask_none = 1;
		pd.num_render_targets = 1;
		pd.rtv_formats[0] = DX12_FORMAT_R8G8B8A8_UNORM;
		pd.dsv_format = DX12_FORMAT_D24_UNORM_S8_UINT;
		pd.sample_count = 1;
		pso_st_write = CTIL_N(host_dx12_create_graphics_pipeline_state)(dev, (uint64_t)(uintptr_t)&pd);
		if (!pso_st_write) {
			fprintf(stderr, "create_graphics_pipeline_state (stencil write) failed\n");
			goto cleanup;
		}

		pd.depth_bias = -1;
		pd.depth_bias_clamp = 0.0f;
		pd.slope_scaled_depth_bias = -1.0f;
		pd.depth_write = 0;
		pd.stencil_write_mask = 0;
		pd.stencil_write_mask_zero = 1;
		pd.front_face.stencil_pass_op = DX12_STENCIL_OP_KEEP;
		pd.front_face.stencil_func = DX12_COMPARISON_FUNC_EQUAL;
		pd.back_face.stencil_pass_op = DX12_STENCIL_OP_KEEP;
		pd.back_face.stencil_func = DX12_COMPARISON_FUNC_EQUAL;
		pd.rt_blend[0].write_mask_none = 0;
		pd.rt_blend[0].write_mask = 0xF;
		pso_st_test = CTIL_N(host_dx12_create_graphics_pipeline_state)(dev, (uint64_t)(uintptr_t)&pd);
		if (!pso_st_test) {
			fprintf(stderr, "create_graphics_pipeline_state (stencil test + depth bias) failed\n");
			goto cleanup;
		}

		CTIL_N(host_dx12p_put_bytes)(vb_off, verts, sizeof verts);
		CTIL_N(host_dx12p_put_constants)(cb_off, cb_solid, sizeof cb_solid);

		cl = CTIL_N(host_dx12p_frame_begin)();
		CTIL_N(host_dx12p_image_use)(st_img, 0);
		CTIL_N(host_dx12_cmd_clear_render_target_view)(cl, rtv, (uint64_t)(uintptr_t)bg, 0, 0);
		CTIL_N(host_dx12_cmd_clear_depth_stencil_view)(cl, dsv,
								DX12_CLEAR_FLAG_DEPTH | DX12_CLEAR_FLAG_STENCIL,
								1.0f, 0, 0, 0);
		CTIL_N(host_dx12_cmd_om_set_render_targets)(cl, 1, (uint64_t)(uintptr_t)&rtv, 0,
							    (uint64_t)(uintptr_t)&dsv);

		memset(&vp, 0, sizeof vp);
		vp.width = 64.0f;
		vp.height = 64.0f;
		vp.max_depth = 1.0f;
		sc.left = 0;
		sc.top = 0;
		sc.right = 64;
		sc.bottom = 64;
		CTIL_N(host_dx12_cmd_rs_set_viewports)(cl, 1, (uint64_t)(uintptr_t)&vp);
		CTIL_N(host_dx12_cmd_rs_set_scissor_rects)(cl, 1, (uint64_t)(uintptr_t)&sc);
		CTIL_N(host_dx12_cmd_set_graphics_root_signature)(cl, root_sig);
		CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(
			cl, 0, CTIL_N(host_dx12p_upload_gpu_va)(cb_off));
		CTIL_N(host_dx12_cmd_ia_set_primitive_topology)(cl, DX12_PRIMITIVE_TOPOLOGY_TRIANGLELIST);

		vbv.buffer_location = CTIL_N(host_dx12p_upload_gpu_va)(vb_off);
		vbv.size_in_bytes = (uint32_t)sizeof verts;
		vbv.stride_in_bytes = (uint32_t)sizeof(struct test_vertex);
		CTIL_N(host_dx12_cmd_ia_set_vertex_buffers)(cl, 0, 1, (uint64_t)(uintptr_t)&vbv);

		CTIL_N(host_dx12_cmd_om_set_stencil_ref)(cl, 0x55u);
		CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso_st_write);
		CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 0, 0);

		CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso_st_test);
		CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 3, 0);

		if (CTIL_N(host_dx12p_frame_end)(st_img) != 0) {
			fprintf(stderr, "frame_end (stencil) failed\n");
			goto cleanup;
		}
		px = CTIL_N(host_dx12p_pixel)(2, 2);
		if (px != 0x000040FFu) {
			fprintf(stderr, "stencil bg pixel (2,2) mismatch: got 0x%08X, expected 0x000040FF\n", px);
			goto cleanup;
		}
		px = CTIL_N(host_dx12p_pixel)(18, 36);
		if (px != 0x0000FFFFu) {
			fprintf(stderr, "stencil masked pixel (18,36) mismatch: got 0x%08X, expected 0x0000FFFF\n", px);
			goto cleanup;
		}
		px = CTIL_N(host_dx12p_pixel)(46, 36);
		if (px != 0x000040FFu) {
			fprintf(stderr, "stencil outside pixel (46,36) mismatch: got 0x%08X, expected 0x000040FF\n", px);
			goto cleanup;
		}
	}

	if (CTIL_N(host_dx12p_debug_errors)() != 0) {
		fprintf(stderr, "D3D12 debug layer reported %d errors/warnings\n",
			(int)CTIL_N(host_dx12p_debug_errors)());
		goto cleanup;
	}

	rc = 0;

cleanup:
	if (pso_st_test)
		CTIL_N(host_dx12_release)(pso_st_test);
	if (pso_st_write)
		CTIL_N(host_dx12_release)(pso_st_write);
	if (pso)
		CTIL_N(host_dx12_release)(pso);
	if (vs_blob)
		ID3D10Blob_Release(vs_blob);
	if (ps_blob)
		ID3D10Blob_Release(ps_blob);
	if (comp_dll)
		FreeLibrary(comp_dll);
	if (tex_img)
		CTIL_N(host_dx12p_image_free)(tex_img);
	if (st_img)
		CTIL_N(host_dx12p_image_free)(st_img);
	if (ds_img)
		CTIL_N(host_dx12p_image_free)(ds_img);
	if (depth_img)
		CTIL_N(host_dx12p_image_free)(depth_img);
	if (draw_img)
		CTIL_N(host_dx12p_image_free)(draw_img);
	if (color_img)
		CTIL_N(host_dx12p_image_free)(color_img);
	if (CTIL_N(host_dx12p_debug_errors)() != 0)
		rc = 1;
	CTIL_N(host_dx12p_close)();
	if (rc == 0)
		printf("dx12_resolute ok (0 debug errors/warnings)\n");
	return rc;
}
