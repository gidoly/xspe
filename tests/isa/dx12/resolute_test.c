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
#include "setting.h"

/* the settings a kit's platform keeps (common/setting.h), as dx12.c and present.c read them: --dx12-debug's
 * value, the first arguments (resolute_test [--dx12-debug V] [PPM]) */
static const char *t_dx12_debug;
static const char *t_dx12_off;
static const char *t_dx12_upload_host;

const char *CTIL_N(setting)(const char *name)
{
	if (!strcmp(name, "DX12_DEBUG"))
		return t_dx12_debug;
	if (!strcmp(name, "DX12_OFF"))
		return t_dx12_off;
	if (!strcmp(name, "DX12_UPLOAD_HOST"))
		return t_dx12_upload_host;
	return NULL;
}

const char *CTIL_N(setting_said)(const char *name)
{
	if (!strcmp(name, "DX12_DEBUG"))
		return "--dx12-debug";
	if (!strcmp(name, "DX12_OFF"))
		return "--dx12-off";
	return name;
}

void CTIL_N(trap)(const char *what, const char *where)
{
	fprintf(stderr, "trap: %s at %s\n", what ? what : "", where ? where : "");
	abort();
}

int32_t CTIL_N(host_blobcache_get)(uint64_t key_lo, uint64_t key_hi, uint8_t *dst, uint32_t cap)
{
	(void)key_lo;
	(void)key_hi;
	(void)dst;
	(void)cap;
	return 0;
}

int32_t CTIL_N(host_blobcache_put)(uint64_t key_lo, uint64_t key_hi, const uint8_t *src, uint32_t len)
{
	(void)key_lo;
	(void)key_hi;
	(void)src;
	(void)len;
	return 0;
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
	if (argc > 2 && !strcmp(argv[1], "--dx12-debug")) {
		t_dx12_debug = argv[2];
		argv += 2;
		argc -= 2;
	}
	HMODULE comp_dll = NULL;
	pfn_D3DCompile compile_fn = NULL;
	ID3DBlob *vs_blob = NULL;
	ID3DBlob *ps_blob = NULL;
	uint64_t dev = 0, root_sig = 0, pso = 0, pso_st_write = 0, pso_st_test = 0, pred_buf = 0, smp_gpu = 0;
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

	/* ---- Feature probe & host_dx12_on verification on live D3D12 device ---- */
	{
		const Dx12Features *f = CTIL_N(dx12_features)();
		char hex_buf[32];
		if (!f || !f->probed) {
			fprintf(stderr, "dx12_features not probed after host_dx12p_open\n");
			goto cleanup;
		}
		printf("dx12_features live: sm=0x%x rs=%u rbt=%u cr=%u rov=%u vpno_gs=%u wave=%u(%u..%u) i64=%u db=%u psp=%u "
		       "bary=%u f16=%u rp=%u vsr=%u mesh=%u a64=%u/%u eb=%u pitch=%u vtx=%u ist=%u ibcut=%u ddb=%u "
		       "gpuup=%u uma=%u ccuma=%u\n",
		       f->shader_model, f->root_signature_version, f->resource_binding_tier,
		       f->conservative_rasterization_tier, f->rovs, f->vp_rt_array_index_no_gs, f->wave_ops,
		       f->wave_lane_count_min, f->wave_lane_count_max, f->int64_shader_ops, f->depth_bounds_test,
		       f->programmable_sample_positions_tier, f->barycentrics, f->native_16bit_shader_ops,
		       f->render_passes_tier, f->variable_shading_rate_tier, f->mesh_shader_tier,
		       f->atomic_int64_typed_resource, f->atomic_int64_group_shared, f->enhanced_barriers,
		       f->unrestricted_copy_pitch, f->unrestricted_vertex_alignment, f->independent_stencil_ref_mask,
		       f->dynamic_index_buffer_strip_cut, f->dynamic_depth_bias, f->gpu_upload_heap, f->uma, f->cc_uma);
		if (f->shader_model < 0x51u || f->root_signature_version < 1u || f->resource_binding_tier < 1u) {
			fprintf(stderr, "unexpected baseline feature probe values (sm=0x%x rs=%u rbt=%u)\n",
				f->shader_model, f->root_signature_version, f->resource_binding_tier);
			goto cleanup;
		}
		if (f->uma != CTIL_N(host_dx12_is_uma)() || f->cc_uma != CTIL_N(host_dx12_is_cc_uma)()) {
			fprintf(stderr, "UMA feature probe mismatch\n");
			goto cleanup;
		}
		{
			uint32_t expect_wave32 =
				(f->shader_model >= 0x66u && f->wave_ops && f->wave_lane_count_min > 0u &&
				 f->wave_lane_count_min <= 32u && f->wave_lane_count_max >= 32u)
					? 1u
					: 0u;
			uint32_t expect_dynres =
				(f->shader_model >= 0x66u && f->resource_binding_tier >= 3u) ? 1u : 0u;
			if (CTIL_N(host_dx12_on)(dx12_cap_hash("resource-binding-tier1")) != 1u ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("shader-model-5-1")) != 1u ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("root-signature-1-0")) != 1u ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("wave-size-32")) != expect_wave32 ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("dynamic-resources")) != expect_dynres ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("vp-rt-array-index-no-gs")) !=
				    (f->vp_rt_array_index_no_gs ? 1u : 0u) ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("set-predication")) != 1u ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList::SetPredication")) != 1u ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("native-16bit-shader-ops")) !=
				    (f->native_16bit_shader_ops ? 1u : 0u) ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("int64-shader-ops")) !=
				    (f->int64_shader_ops ? 1u : 0u) ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("atomic-int64-typed-resource")) !=
				    (f->atomic_int64_typed_resource ? 1u : 0u) ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("atomic-int64-group-shared")) !=
				    (f->atomic_int64_group_shared ? 1u : 0u) ||
			    CTIL_N(host_dx12_wave_lane_count_min)() != (f->wave_ops ? f->wave_lane_count_min : 0u) ||
			    CTIL_N(host_dx12_wave_lane_count_max)() != (f->wave_ops ? f->wave_lane_count_max : 0u) ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("enhanced-barriers")) !=
				    (f->enhanced_barriers ? 1u : 0u) ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("gpu-upload-heap")) != (f->gpu_upload_heap ? 1u : 0u) ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList9::RSSetDepthBias")) !=
				    (f->dynamic_depth_bias ? 1u : 0u) ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList7::Barrier")) !=
				    (f->enhanced_barriers ? 1u : 0u) ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("unmapped-baseline-command")) != 1u) {
				fprintf(stderr, "host_dx12_on live capability mapping mismatch\n");
				goto cleanup;
			}
			printf("dx12_caps live: wave32=%u dynres=%u vpno_gs=%u pred=%u lanes=%u..%u\n",
			       CTIL_N(host_dx12_on)(dx12_cap_hash("wave-size-32")),
			       CTIL_N(host_dx12_on)(dx12_cap_hash("dynamic-resources")),
			       CTIL_N(host_dx12_on)(dx12_cap_hash("vp-rt-array-index-no-gs")),
			       CTIL_N(host_dx12_on)(dx12_cap_hash("set-predication")),
			       CTIL_N(host_dx12_wave_lane_count_min)(), CTIL_N(host_dx12_wave_lane_count_max)());
		}
		/* DX12_OFF override precedence by name and by 0x hex hash */
		t_dx12_off = "shader-model-5-1,resource-binding-tier1";
		if (CTIL_N(host_dx12_on)(dx12_cap_hash("shader-model-5-1")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("resource-binding-tier1")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("root-signature-1-0")) != 1u) {
			t_dx12_off = NULL;
			fprintf(stderr, "DX12_OFF name override failed\n");
			goto cleanup;
		}
		snprintf(hex_buf, sizeof hex_buf, "0x%08x", dx12_cap_hash("root-signature-1-0"));
		t_dx12_off = hex_buf;
		if (CTIL_N(host_dx12_on)(dx12_cap_hash("root-signature-1-0")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("shader-model-5-1")) != 1u) {
			t_dx12_off = NULL;
			fprintf(stderr, "DX12_OFF hex override failed\n");
			goto cleanup;
		}
		t_dx12_off = NULL;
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
		/* LogicOp + BlendEnable + IndependentBlend normalization (D3D12 CreateBlendState id=403):
		 * 1) COPY + Blend + IndependentBlend -> COPY suppressed, PSO succeeds with 0 debug errors.
		 * 2) XOR (on RT1) + Blend + IndependentBlend -> IndependentBlend/Blend cleared, RT0 carries XOR. */
		{
			Dx12GraphicsPipelineDesc pd_lo = pd;
			uint64_t pso_copy = 0, pso_xor = 0;
			pd_lo.independent_blend = 1;
			pd_lo.rt_blend[0].blend_enable = 1;
			pd_lo.rt_blend[0].logic_op_enable = 1;
			pd_lo.rt_blend[0].logic_op = 2u; /* D3D12_LOGIC_OP_COPY */
			pso_copy = CTIL_N(host_dx12_create_graphics_pipeline_state)(dev, (uint64_t)(uintptr_t)&pd_lo);
			if (!pso_copy) {
				fprintf(stderr, "create_graphics_pipeline_state (COPY + Blend + IndependentBlend) failed\n");
				goto cleanup;
			}
			CTIL_N(host_dx12_release)(pso_copy);

			pd_lo = pd;
			pd_lo.ps_bytecode = 0;
			pd_lo.ps_size = 0;
			pd_lo.rtv_formats[0] = 30u; /* DXGI_FORMAT_R8G8B8A8_UINT (logic-op capable) */
			pd_lo.independent_blend = 1;
			pd_lo.rt_blend[0].blend_enable = 1;
			pd_lo.rt_blend[0].logic_op_enable = 0;
			pd_lo.rt_blend[1].blend_enable = 1;
			pd_lo.rt_blend[1].logic_op_enable = 1;
			pd_lo.rt_blend[1].logic_op = 10u; /* D3D12_LOGIC_OP_XOR */
			pso_xor = CTIL_N(host_dx12_create_graphics_pipeline_state)(dev, (uint64_t)(uintptr_t)&pd_lo);
			if (!pso_xor) {
				fprintf(stderr, "create_graphics_pipeline_state (XOR + Blend + IndependentBlend) failed\n");
				goto cleanup;
			}
			CTIL_N(host_dx12_release)(pso_xor);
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

		/* Exercise live DX12 dynamic-state ops (CommandList1/8/9) + DX12_OFF fallback with 0 debug errors */
		cl = CTIL_N(host_dx12p_frame_begin)();
		CTIL_N(host_dx12p_image_use)(st_img, 0);
		CTIL_N(host_dx12_cmd_clear_render_target_view)(cl, rtv, (uint64_t)(uintptr_t)bg, 0, 0);
		CTIL_N(host_dx12_cmd_clear_depth_stencil_view)(cl, dsv,
								DX12_CLEAR_FLAG_DEPTH | DX12_CLEAR_FLAG_STENCIL,
								1.0f, 0, 0, 0);
		CTIL_N(host_dx12_cmd_om_set_render_targets)(cl, 1, (uint64_t)(uintptr_t)&rtv, 0,
							    (uint64_t)(uintptr_t)&dsv);
		CTIL_N(host_dx12_cmd_rs_set_viewports)(cl, 1, (uint64_t)(uintptr_t)&vp);
		CTIL_N(host_dx12_cmd_rs_set_scissor_rects)(cl, 1, (uint64_t)(uintptr_t)&sc);
		CTIL_N(host_dx12_cmd_set_graphics_root_signature)(cl, root_sig);
		CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(
			cl, 0, CTIL_N(host_dx12p_upload_gpu_va)(cb_off));
		CTIL_N(host_dx12_cmd_ia_set_primitive_topology)(cl, DX12_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
		CTIL_N(host_dx12_cmd_ia_set_vertex_buffers)(cl, 0, 1, (uint64_t)(uintptr_t)&vbv);
		CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso_st_write);
		CTIL_N(host_dx12_cmd_om_set_depth_bounds)(cl, 0.0f, 1.0f);
		CTIL_N(host_dx12_cmd_om_set_front_and_back_stencil_ref)(cl, 0x55u, 0xAAu);
		CTIL_N(host_dx12_cmd_rs_set_depth_bias)(cl, -1.0f, 0.0f, -1.0f);
		CTIL_N(host_dx12_cmd_ia_set_index_buffer_strip_cut_value)(
			cl, DX12_INDEX_BUFFER_STRIP_CUT_VALUE_0xFFFF);
		CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 0, 0);
		/* Verify DX12_OFF cleanly disables dynamic commands / falls back to OMSetStencilRef */
		t_dx12_off = "depth-bounds-test,independent-stencil-ref-mask,dynamic-depth-bias,dynamic-index-buffer-strip-cut";
		CTIL_N(host_dx12_cmd_om_set_depth_bounds)(cl, 0.2f, 0.8f);
		CTIL_N(host_dx12_cmd_om_set_front_and_back_stencil_ref)(cl, 0x55u, 0x33u);
		CTIL_N(host_dx12_cmd_rs_set_depth_bias)(cl, 2.0f, 0.0f, 2.0f);
		CTIL_N(host_dx12_cmd_ia_set_index_buffer_strip_cut_value)(
			cl, DX12_INDEX_BUFFER_STRIP_CUT_VALUE_DISABLED);
		t_dx12_off = NULL;
		CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso_st_test);
		CTIL_N(host_dx12_cmd_rs_set_depth_bias)(cl, -1.0f, 0.0f, -1.0f);
		CTIL_N(host_dx12_cmd_ia_set_index_buffer_strip_cut_value)(
			cl, DX12_INDEX_BUFFER_STRIP_CUT_VALUE_DISABLED);
		CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 3, 0);
		if (CTIL_N(host_dx12p_frame_end)(st_img) != 0) {
			fprintf(stderr, "frame_end (dynamic state ops) failed\n");
			goto cleanup;
		}
		px = CTIL_N(host_dx12p_pixel)(18, 36);
		if (px != 0x0000FFFFu) {
			fprintf(stderr, "dynamic-state masked pixel (18,36) mismatch: got 0x%08X, expected 0x0000FFFF\n",
				px);
			goto cleanup;
		}

		/* Exercise Root Signature 1_1 + ID3D12Device2::CreatePipelineState (PSO stream)
		 * and DX12_OFF fallback to Root Signature 1_0 + CreateGraphicsPipelineState */
		{
			Dx12DescriptorRangeDesc rs_srv_range;
			Dx12DescriptorRangeDesc rs_smp_range;
			Dx12RootParamDesc rs_params[3];
			Dx12RootSignatureDesc rs_desc;
			Dx12GraphicsPipelineDesc pd_rs = pd;
			uint64_t rs11 = 0, pso_stream = 0, rs10 = 0, pso_legacy = 0;

			memset(&rs_srv_range, 0, sizeof rs_srv_range);
			rs_srv_range.range_type = DX12_DESCRIPTOR_RANGE_TYPE_SRV;
			rs_srv_range.num_descriptors = 1;
			rs_srv_range.base_shader_register = 0;
			memset(&rs_smp_range, 0, sizeof rs_smp_range);
			rs_smp_range.range_type = DX12_DESCRIPTOR_RANGE_TYPE_SAMPLER;
			rs_smp_range.num_descriptors = 1;
			rs_smp_range.base_shader_register = 0;

			memset(rs_params, 0, sizeof rs_params);
			rs_params[0].parameter_type = DX12_ROOT_PARAMETER_TYPE_CBV;
			rs_params[0].shader_visibility = DX12_SHADER_VISIBILITY_ALL;
			rs_params[0].shader_register = 0;
			rs_params[1].parameter_type = DX12_ROOT_PARAMETER_TYPE_DESCRIPTOR_TABLE;
			rs_params[1].shader_visibility = DX12_SHADER_VISIBILITY_ALL;
			rs_params[1].ranges = &rs_srv_range;
			rs_params[1].num_ranges = 1;
			rs_params[2].parameter_type = DX12_ROOT_PARAMETER_TYPE_DESCRIPTOR_TABLE;
			rs_params[2].shader_visibility = DX12_SHADER_VISIBILITY_ALL;
			rs_params[2].ranges = &rs_smp_range;
			rs_params[2].num_ranges = 1;

			memset(&rs_desc, 0, sizeof rs_desc);
			rs_desc.parameters = rs_params;
			rs_desc.num_parameters = 3;
			rs_desc.flags = DX12_ROOT_SIGNATURE_FLAG_ALLOW_INPUT_ASSEMBLER_INPUT_LAYOUT;

			/* 1. Root Signature 1_1 + PSO Stream (ID3D12Device2::CreatePipelineState) */
			rs11 = CTIL_N(host_dx12_create_root_signature)(dev, (uint64_t)(uintptr_t)&rs_desc);
			if (!rs11) {
				fprintf(stderr, "create_root_signature (1_1) failed\n");
				goto cleanup;
			}
			pd_rs.root_signature = rs11;
			pd_rs.stencil_enable = 0;
			pd_rs.depth_enable = 1;
			pd_rs.depth_write = 1;
			pd_rs.depth_func = DX12_COMPARISON_FUNC_LESS_EQUAL;
			pd_rs.rt_blend[0].write_mask_none = 0;
			pd_rs.rt_blend[0].write_mask = 0xF;
			pso_stream = CTIL_N(host_dx12_create_graphics_pipeline_state)(
				dev, (uint64_t)(uintptr_t)&pd_rs);
			if (!pso_stream) {
				CTIL_N(host_dx12_release)(rs11);
				fprintf(stderr, "create_graphics_pipeline_state (PSO stream) failed\n");
				goto cleanup;
			}

			cl = CTIL_N(host_dx12p_frame_begin)();
			CTIL_N(host_dx12p_image_use)(st_img, 0);
			CTIL_N(host_dx12_cmd_clear_render_target_view)(cl, rtv, (uint64_t)(uintptr_t)bg, 0, 0);
			CTIL_N(host_dx12_cmd_clear_depth_stencil_view)(
				cl, dsv, DX12_CLEAR_FLAG_DEPTH | DX12_CLEAR_FLAG_STENCIL, 1.0f, 0, 0, 0);
			CTIL_N(host_dx12_cmd_om_set_render_targets)(
				cl, 1, (uint64_t)(uintptr_t)&rtv, 0, (uint64_t)(uintptr_t)&dsv);
			CTIL_N(host_dx12_cmd_rs_set_viewports)(cl, 1, (uint64_t)(uintptr_t)&vp);
			CTIL_N(host_dx12_cmd_rs_set_scissor_rects)(cl, 1, (uint64_t)(uintptr_t)&sc);
			CTIL_N(host_dx12_cmd_set_graphics_root_signature)(cl, rs11);
			CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(
				cl, 0, CTIL_N(host_dx12p_upload_gpu_va)(cb_off));
			CTIL_N(host_dx12_cmd_ia_set_primitive_topology)(cl, DX12_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
			CTIL_N(host_dx12_cmd_ia_set_vertex_buffers)(cl, 0, 1, (uint64_t)(uintptr_t)&vbv);
			CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso_stream);
			CTIL_N(host_dx12_cmd_om_set_depth_bounds)(cl, 0.0f, 1.0f);
			CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 3, 0);
			if (CTIL_N(host_dx12p_frame_end)(st_img) != 0) {
				CTIL_N(host_dx12_release)(pso_stream);
				CTIL_N(host_dx12_release)(rs11);
				fprintf(stderr, "frame_end (RS 1_1 + PSO stream) failed\n");
				goto cleanup;
			}
			px = CTIL_N(host_dx12p_pixel)(18, 36);
			if (px != 0x0000FFFFu) {
				CTIL_N(host_dx12_release)(pso_stream);
				CTIL_N(host_dx12_release)(rs11);
				fprintf(stderr, "RS 1_1 + PSO stream pixel (18,36) mismatch: got 0x%08X\n", px);
				goto cleanup;
			}

			/* 2. DX12_OFF fallback to Root Signature 1_0 + CreateGraphicsPipelineState */
			t_dx12_off = "root-signature-1-1,pso-stream";
			if (CTIL_N(host_dx12_on)(dx12_cap_hash("root-signature-1-1")) != 0u ||
			    CTIL_N(host_dx12_on)(dx12_cap_hash("pso-stream")) != 0u) {
				t_dx12_off = NULL;
				CTIL_N(host_dx12_release)(pso_stream);
				CTIL_N(host_dx12_release)(rs11);
				fprintf(stderr, "DX12_OFF did not disable root-signature-1-1 / pso-stream\n");
				goto cleanup;
			}
			rs10 = CTIL_N(host_dx12_create_root_signature)(dev, (uint64_t)(uintptr_t)&rs_desc);
			if (rs10) {
				pd_rs.root_signature = rs10;
				pso_legacy = CTIL_N(host_dx12_create_graphics_pipeline_state)(
					dev, (uint64_t)(uintptr_t)&pd_rs);
			}
			t_dx12_off = NULL;
			if (!rs10 || !pso_legacy) {
				if (pso_legacy)
					CTIL_N(host_dx12_release)(pso_legacy);
				if (rs10)
					CTIL_N(host_dx12_release)(rs10);
				CTIL_N(host_dx12_release)(pso_stream);
				CTIL_N(host_dx12_release)(rs11);
				fprintf(stderr, "DX12_OFF fallback RS 1_0 / legacy PSO creation failed\n");
				goto cleanup;
			}

			cl = CTIL_N(host_dx12p_frame_begin)();
			CTIL_N(host_dx12p_image_use)(st_img, 0);
			CTIL_N(host_dx12_cmd_clear_render_target_view)(cl, rtv, (uint64_t)(uintptr_t)bg, 0, 0);
			CTIL_N(host_dx12_cmd_clear_depth_stencil_view)(
				cl, dsv, DX12_CLEAR_FLAG_DEPTH | DX12_CLEAR_FLAG_STENCIL, 1.0f, 0, 0, 0);
			CTIL_N(host_dx12_cmd_om_set_render_targets)(
				cl, 1, (uint64_t)(uintptr_t)&rtv, 0, (uint64_t)(uintptr_t)&dsv);
			CTIL_N(host_dx12_cmd_rs_set_viewports)(cl, 1, (uint64_t)(uintptr_t)&vp);
			CTIL_N(host_dx12_cmd_rs_set_scissor_rects)(cl, 1, (uint64_t)(uintptr_t)&sc);
			CTIL_N(host_dx12_cmd_set_graphics_root_signature)(cl, rs10);
			CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(
				cl, 0, CTIL_N(host_dx12p_upload_gpu_va)(cb_off));
			CTIL_N(host_dx12_cmd_ia_set_primitive_topology)(cl, DX12_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
			CTIL_N(host_dx12_cmd_ia_set_vertex_buffers)(cl, 0, 1, (uint64_t)(uintptr_t)&vbv);
			CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso_legacy);
			CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 3, 0);
			if (CTIL_N(host_dx12p_frame_end)(st_img) != 0) {
				CTIL_N(host_dx12_release)(pso_legacy);
				CTIL_N(host_dx12_release)(rs10);
				CTIL_N(host_dx12_release)(pso_stream);
				CTIL_N(host_dx12_release)(rs11);
				fprintf(stderr, "frame_end (RS 1_0 + legacy PSO fallback) failed\n");
				goto cleanup;
			}
			px = CTIL_N(host_dx12p_pixel)(18, 36);
			CTIL_N(host_dx12_release)(pso_legacy);
			CTIL_N(host_dx12_release)(rs10);
			CTIL_N(host_dx12_release)(pso_stream);
			CTIL_N(host_dx12_release)(rs11);
			if (px != 0x0000FFFFu) {
				fprintf(stderr, "RS 1_0 + legacy PSO pixel (18,36) mismatch: got 0x%08X\n", px);
				goto cleanup;
			}
		}

		/* Exercise live SetPredication (EQUAL_ZERO skips draw, NULL clears predication) */
		pred_buf = CTIL_N(host_dx12_create_committed_buffer)(
			dev, DX12_HEAP_TYPE_UPLOAD, 256, DX12_RESOURCE_FLAG_NONE, DX12_RESOURCE_STATE_GENERIC_READ);
		if (!pred_buf) {
			fprintf(stderr, "create_committed_buffer (predication) failed\n");
			goto cleanup;
		}
		{
			uint64_t mapped = CTIL_N(host_dx12_resource_map)(pred_buf, 0);
			if (!mapped) {
				fprintf(stderr, "resource_map (predication) failed\n");
				goto cleanup;
			}
			((uint64_t *)(uintptr_t)mapped)[0] = 0u;
			((uint64_t *)(uintptr_t)mapped)[1] = 1u;
			CTIL_N(host_dx12_resource_unmap)(pred_buf, 0);
		}
		/* Frame A: predicate == 0 with EQUAL_ZERO skips pso_st_test draw -> pixel remains bg */
		cl = CTIL_N(host_dx12p_frame_begin)();
		CTIL_N(host_dx12p_image_use)(st_img, 0);
		CTIL_N(host_dx12_cmd_clear_render_target_view)(cl, rtv, (uint64_t)(uintptr_t)bg, 0, 0);
		CTIL_N(host_dx12_cmd_clear_depth_stencil_view)(cl, dsv,
								DX12_CLEAR_FLAG_DEPTH | DX12_CLEAR_FLAG_STENCIL,
								1.0f, 0, 0, 0);
		CTIL_N(host_dx12_cmd_om_set_render_targets)(cl, 1, (uint64_t)(uintptr_t)&rtv, 0,
							    (uint64_t)(uintptr_t)&dsv);
		CTIL_N(host_dx12_cmd_rs_set_viewports)(cl, 1, (uint64_t)(uintptr_t)&vp);
		CTIL_N(host_dx12_cmd_rs_set_scissor_rects)(cl, 1, (uint64_t)(uintptr_t)&sc);
		CTIL_N(host_dx12_cmd_set_graphics_root_signature)(cl, root_sig);
		CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(
			cl, 0, CTIL_N(host_dx12p_upload_gpu_va)(cb_off));
		CTIL_N(host_dx12_cmd_ia_set_primitive_topology)(cl, DX12_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
		CTIL_N(host_dx12_cmd_ia_set_vertex_buffers)(cl, 0, 1, (uint64_t)(uintptr_t)&vbv);
		CTIL_N(host_dx12_cmd_om_set_stencil_ref)(cl, 0x55u);
		CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso_st_write);
		CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 0, 0);
		CTIL_N(host_dx12_cmd_set_predication)(cl, pred_buf, 0, DX12_PREDICATION_OP_EQUAL_ZERO);
		CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso_st_test);
		CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 3, 0);
		CTIL_N(host_dx12_cmd_set_predication)(cl, 0, 0, DX12_PREDICATION_OP_EQUAL_ZERO);
		if (CTIL_N(host_dx12p_frame_end)(st_img) != 0) {
			fprintf(stderr, "frame_end (predicated skip) failed\n");
			goto cleanup;
		}
		px = CTIL_N(host_dx12p_pixel)(18, 36);
		if (px != 0x000040FFu) {
			fprintf(stderr, "predicated-skip pixel (18,36) mismatch: got 0x%08X, expected 0x000040FF\n", px);
			goto cleanup;
		}
		/* Frame B: set EQUAL_ZERO then clear with NULL -> pso_st_test draw executes */
		cl = CTIL_N(host_dx12p_frame_begin)();
		CTIL_N(host_dx12p_image_use)(st_img, 0);
		CTIL_N(host_dx12_cmd_clear_render_target_view)(cl, rtv, (uint64_t)(uintptr_t)bg, 0, 0);
		CTIL_N(host_dx12_cmd_clear_depth_stencil_view)(cl, dsv,
								DX12_CLEAR_FLAG_DEPTH | DX12_CLEAR_FLAG_STENCIL,
								1.0f, 0, 0, 0);
		CTIL_N(host_dx12_cmd_om_set_render_targets)(cl, 1, (uint64_t)(uintptr_t)&rtv, 0,
							    (uint64_t)(uintptr_t)&dsv);
		CTIL_N(host_dx12_cmd_rs_set_viewports)(cl, 1, (uint64_t)(uintptr_t)&vp);
		CTIL_N(host_dx12_cmd_rs_set_scissor_rects)(cl, 1, (uint64_t)(uintptr_t)&sc);
		CTIL_N(host_dx12_cmd_set_graphics_root_signature)(cl, root_sig);
		CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(
			cl, 0, CTIL_N(host_dx12p_upload_gpu_va)(cb_off));
		CTIL_N(host_dx12_cmd_ia_set_primitive_topology)(cl, DX12_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
		CTIL_N(host_dx12_cmd_ia_set_vertex_buffers)(cl, 0, 1, (uint64_t)(uintptr_t)&vbv);
		CTIL_N(host_dx12_cmd_om_set_stencil_ref)(cl, 0x55u);
		CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso_st_write);
		CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 0, 0);
		CTIL_N(host_dx12_cmd_set_predication)(cl, pred_buf, 0, DX12_PREDICATION_OP_EQUAL_ZERO);
		CTIL_N(host_dx12_cmd_set_predication)(cl, 0, 0, DX12_PREDICATION_OP_EQUAL_ZERO);
		t_dx12_off = "set-predication";
		CTIL_N(host_dx12_cmd_set_predication)(cl, pred_buf, 0, DX12_PREDICATION_OP_EQUAL_ZERO);
		t_dx12_off = NULL;
		CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso_st_test);
		CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 3, 0);
		if (CTIL_N(host_dx12p_frame_end)(st_img) != 0) {
			fprintf(stderr, "frame_end (predication cleared) failed\n");
			goto cleanup;
		}
		px = CTIL_N(host_dx12p_pixel)(18, 36);
		if (px != 0x0000FFFFu) {
			fprintf(stderr, "predication-cleared pixel (18,36) mismatch: got 0x%08X, expected 0x0000FFFF\n",
				px);
			goto cleanup;
		}

		/* ---- Pass 3b: D3D12 Render Passes (CommandList4::BeginRenderPass/EndRenderPass + DX12_OFF fallback) ---- */
		{
			Dx12RenderPassRtDesc rp_rt;
			Dx12RenderPassDsDesc rp_ds;

			/* 3b-1: Live BeginRenderPass (CLEAR -> PRESERVE color, CLEAR -> DISCARD depth/stencil) + draw + EndRenderPass */
			memset(&rp_rt, 0, sizeof rp_rt);
			rp_rt.cpu_descriptor = rtv;
			rp_rt.begin_access = DX12_RENDER_PASS_BEGIN_CLEAR;
			rp_rt.end_access = DX12_RENDER_PASS_END_PRESERVE;
			rp_rt.clear_value.format = DX12_FORMAT_R8G8B8A8_UNORM;
			rp_rt.clear_value.color[0] = 0.0f;
			rp_rt.clear_value.color[1] = 64.0f / 255.0f;
			rp_rt.clear_value.color[2] = 0.0f;
			rp_rt.clear_value.color[3] = 1.0f;

			memset(&rp_ds, 0, sizeof rp_ds);
			rp_ds.cpu_descriptor = dsv;
			rp_ds.depth_begin_access = DX12_RENDER_PASS_BEGIN_CLEAR;
			rp_ds.stencil_begin_access = DX12_RENDER_PASS_BEGIN_CLEAR;
			rp_ds.depth_end_access = DX12_RENDER_PASS_END_DISCARD;
			rp_ds.stencil_end_access = DX12_RENDER_PASS_END_DISCARD;
			rp_ds.depth_clear_value.format = DX12_FORMAT_D24_UNORM_S8_UINT;
			rp_ds.depth_clear_value.depth = 1.0f;
			rp_ds.depth_clear_value.stencil = 0;
			rp_ds.depth_clear_value.is_depth = 1;
			rp_ds.stencil_clear_value = rp_ds.depth_clear_value;

			cl = CTIL_N(host_dx12p_frame_begin)();
			CTIL_N(host_dx12p_image_use)(st_img, 0);
			CTIL_N(host_dx12_cmd_begin_render_pass)(cl, 1, (uint64_t)(uintptr_t)&rp_rt,
								(uint64_t)(uintptr_t)&rp_ds,
								DX12_RENDER_PASS_FLAG_NONE);
			CTIL_N(host_dx12_cmd_rs_set_viewports)(cl, 1, (uint64_t)(uintptr_t)&vp);
			CTIL_N(host_dx12_cmd_rs_set_scissor_rects)(cl, 1, (uint64_t)(uintptr_t)&sc);
			CTIL_N(host_dx12_cmd_set_graphics_root_signature)(cl, root_sig);
			CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(
				cl, 0, CTIL_N(host_dx12p_upload_gpu_va)(cb_off));
			CTIL_N(host_dx12_cmd_ia_set_primitive_topology)(cl, DX12_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
			CTIL_N(host_dx12_cmd_ia_set_vertex_buffers)(cl, 0, 1, (uint64_t)(uintptr_t)&vbv);
			CTIL_N(host_dx12_cmd_om_set_stencil_ref)(cl, 0x55u);
			CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso_st_write);
			CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 0, 0);
			CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso_st_test);
			CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 3, 0);
			CTIL_N(host_dx12_cmd_end_render_pass)(cl);

			/* 3b-2: Second BeginRenderPass (PRESERVE -> PRESERVE color, NO_ACCESS -> NO_ACCESS depth/stencil) */
			rp_rt.begin_access = DX12_RENDER_PASS_BEGIN_PRESERVE;
			rp_rt.end_access = DX12_RENDER_PASS_END_PRESERVE;
			rp_ds.depth_begin_access = DX12_RENDER_PASS_BEGIN_NO_ACCESS;
			rp_ds.stencil_begin_access = DX12_RENDER_PASS_BEGIN_NO_ACCESS;
			rp_ds.depth_end_access = DX12_RENDER_PASS_END_NO_ACCESS;
			rp_ds.stencil_end_access = DX12_RENDER_PASS_END_NO_ACCESS;
			CTIL_N(host_dx12_cmd_begin_render_pass)(cl, 1, (uint64_t)(uintptr_t)&rp_rt,
								(uint64_t)(uintptr_t)&rp_ds,
								DX12_RENDER_PASS_FLAG_NONE);
			CTIL_N(host_dx12_cmd_end_render_pass)(cl);

			if (CTIL_N(host_dx12p_frame_end)(st_img) != 0) {
				fprintf(stderr, "frame_end (render pass) failed\n");
				goto cleanup;
			}
			px = CTIL_N(host_dx12p_pixel)(2, 2);
			if (px != 0x004000FFu) {
				fprintf(stderr, "render-pass bg pixel (2,2) mismatch: got 0x%08X, expected 0x004000FF\n",
					px);
				goto cleanup;
			}
			px = CTIL_N(host_dx12p_pixel)(18, 36);
			if (px != 0x0000FFFFu) {
				fprintf(stderr,
					"render-pass masked pixel (18,36) mismatch: got 0x%08X, expected 0x0000FFFF\n",
					px);
				goto cleanup;
			}
			px = CTIL_N(host_dx12p_pixel)(46, 36);
			if (px != 0x004000FFu) {
				fprintf(stderr,
					"render-pass outside pixel (46,36) mismatch: got 0x%08X, expected 0x004000FF\n",
					px);
				goto cleanup;
			}

			/* 3b-3: DX12_OFF="render-passes" fallback to OMSetRenderTargets + ClearRenderTargetView/ClearDepthStencilView */
			t_dx12_off = "render-passes";
			if (CTIL_N(host_dx12_on)(dx12_cap_hash("render-passes")) != 0u) {
				t_dx12_off = NULL;
				fprintf(stderr, "DX12_OFF=\"render-passes\" did not disable render-passes\n");
				goto cleanup;
			}
			rp_rt.begin_access = DX12_RENDER_PASS_BEGIN_CLEAR;
			rp_rt.end_access = DX12_RENDER_PASS_END_PRESERVE;
			rp_rt.clear_value.color[0] = 64.0f / 255.0f;
			rp_rt.clear_value.color[1] = 0.0f;
			rp_rt.clear_value.color[2] = 0.0f;
			rp_rt.clear_value.color[3] = 1.0f;
			rp_ds.depth_begin_access = DX12_RENDER_PASS_BEGIN_CLEAR;
			rp_ds.stencil_begin_access = DX12_RENDER_PASS_BEGIN_CLEAR;
			rp_ds.depth_end_access = DX12_RENDER_PASS_END_DISCARD;
			rp_ds.stencil_end_access = DX12_RENDER_PASS_END_DISCARD;

			cl = CTIL_N(host_dx12p_frame_begin)();
			CTIL_N(host_dx12p_image_use)(st_img, 0);
			CTIL_N(host_dx12_cmd_begin_render_pass)(cl, 1, (uint64_t)(uintptr_t)&rp_rt,
								(uint64_t)(uintptr_t)&rp_ds,
								DX12_RENDER_PASS_FLAG_NONE);
			CTIL_N(host_dx12_cmd_rs_set_viewports)(cl, 1, (uint64_t)(uintptr_t)&vp);
			CTIL_N(host_dx12_cmd_rs_set_scissor_rects)(cl, 1, (uint64_t)(uintptr_t)&sc);
			CTIL_N(host_dx12_cmd_set_graphics_root_signature)(cl, root_sig);
			CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(
				cl, 0, CTIL_N(host_dx12p_upload_gpu_va)(cb_off));
			CTIL_N(host_dx12_cmd_ia_set_primitive_topology)(cl, DX12_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
			CTIL_N(host_dx12_cmd_ia_set_vertex_buffers)(cl, 0, 1, (uint64_t)(uintptr_t)&vbv);
			CTIL_N(host_dx12_cmd_om_set_stencil_ref)(cl, 0x55u);
			CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso_st_write);
			CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 0, 0);
			CTIL_N(host_dx12_cmd_set_pipeline_state)(cl, pso_st_test);
			CTIL_N(host_dx12_cmd_draw_instanced)(cl, 3, 1, 3, 0);
			CTIL_N(host_dx12_cmd_end_render_pass)(cl);
			t_dx12_off = NULL;

			if (CTIL_N(host_dx12p_frame_end)(st_img) != 0) {
				fprintf(stderr, "frame_end (render pass fallback) failed\n");
				goto cleanup;
			}
			px = CTIL_N(host_dx12p_pixel)(2, 2);
			if (px != 0x400000FFu) {
				fprintf(stderr,
					"render-pass fallback bg pixel (2,2) mismatch: got 0x%08X, expected 0x400000FF\n",
					px);
				goto cleanup;
			}
			px = CTIL_N(host_dx12p_pixel)(18, 36);
			if (px != 0x0000FFFFu) {
				fprintf(stderr,
					"render-pass fallback masked pixel (18,36) mismatch: got 0x%08X, expected 0x0000FFFF\n",
					px);
				goto cleanup;
			}
			px = CTIL_N(host_dx12p_pixel)(46, 36);
			if (px != 0x400000FFu) {
				fprintf(stderr,
					"render-pass fallback outside pixel (46,36) mismatch: got 0x%08X, expected 0x400000FF\n",
					px);
				goto cleanup;
			}
		}
	}

	/* ---- Pass 4: Enhanced Barriers (CommandList7::Barrier) + DX12_OFF fallback ---- */
	{
		uint64_t cl;
		uint64_t rtv = CTIL_N(host_dx12p_image_view)(color_img);
		uint64_t res = CTIL_N(host_dx12p_image_handle)(color_img);
		uint64_t ubuf = CTIL_N(host_dx12p_upload_buffer)(0);
		float c_enh[4] = { 32.0f / 255.0f, 128.0f / 255.0f, 192.0f / 255.0f, 1.0f };
		float c_leg[4] = { 192.0f / 255.0f, 64.0f / 255.0f, 32.0f / 255.0f, 1.0f };
		uint32_t px;

		/* 4a. Enhanced Barriers active (CommandList7::Barrier when supported) */
		cl = CTIL_N(host_dx12p_frame_begin)();
		CTIL_N(host_dx12p_image_use)(color_img, 0);
		CTIL_N(host_dx12_cmd_clear_render_target_view)(cl, rtv, (uint64_t)(uintptr_t)c_enh, 0, 0);
		CTIL_N(host_dx12_cmd_barrier_global)(cl, DX12_BARRIER_SYNC_ALL_SHADING, DX12_BARRIER_SYNC_ALL_SHADING,
						     DX12_BARRIER_ACCESS_UNORDERED_ACCESS,
						     DX12_BARRIER_ACCESS_UNORDERED_ACCESS);
		CTIL_N(host_dx12_cmd_barrier_buffer)(cl, ubuf, DX12_BARRIER_SYNC_COPY, DX12_BARRIER_SYNC_ALL_SHADING,
						     DX12_BARRIER_ACCESS_COPY_SOURCE,
						     DX12_BARRIER_ACCESS_SHADER_RESOURCE, 0u, ~(uint64_t)0u);
		CTIL_N(host_dx12_cmd_barrier_texture)(
			cl, res, DX12_BARRIER_SYNC_RENDER_TARGET, DX12_BARRIER_SYNC_PIXEL_SHADING,
			DX12_BARRIER_ACCESS_RENDER_TARGET, DX12_BARRIER_ACCESS_SHADER_RESOURCE,
			DX12_BARRIER_LAYOUT_RENDER_TARGET, DX12_BARRIER_LAYOUT_SHADER_RESOURCE, 0xFFFFFFFFu, 0u, 0u, 0u,
			0u, 0u, DX12_TEXTURE_BARRIER_FLAG_NONE);
		CTIL_N(host_dx12_cmd_barrier_texture)(
			cl, res, DX12_BARRIER_SYNC_PIXEL_SHADING, DX12_BARRIER_SYNC_RENDER_TARGET,
			DX12_BARRIER_ACCESS_SHADER_RESOURCE, DX12_BARRIER_ACCESS_RENDER_TARGET,
			DX12_BARRIER_LAYOUT_SHADER_RESOURCE, DX12_BARRIER_LAYOUT_RENDER_TARGET, 0xFFFFFFFFu, 0u, 0u, 0u,
			0u, 0u, DX12_TEXTURE_BARRIER_FLAG_NONE);
		if (CTIL_N(host_dx12p_frame_end)(color_img) != 0) {
			fprintf(stderr, "frame_end (enhanced barriers) failed\n");
			goto cleanup;
		}
		px = CTIL_N(host_dx12p_pixel)(8, 8);
		if (px != 0x2080C0FFu) {
			fprintf(stderr, "enhanced-barriers pixel (8,8) mismatch: got 0x%08X, expected 0x2080C0FF\n", px);
			goto cleanup;
		}

		/* 4b. DX12_OFF="enhanced-barriers" forces legacy ResourceBarrier fallback */
		t_dx12_off = "enhanced-barriers";
		if (CTIL_N(host_dx12_on)(dx12_cap_hash("enhanced-barriers")) != 0u) {
			t_dx12_off = NULL;
			fprintf(stderr, "DX12_OFF=enhanced-barriers did not disable enhanced-barriers\n");
			goto cleanup;
		}
		{
			uint32_t leg_img = CTIL_N(host_dx12p_image)(64, 64, DX12_FORMAT_R8G8B8A8_UNORM);
			uint64_t leg_rtv = leg_img ? CTIL_N(host_dx12p_image_view)(leg_img) : 0u;
			uint64_t leg_res = leg_img ? CTIL_N(host_dx12p_image_handle)(leg_img) : 0u;
			if (!leg_img || !leg_rtv || !leg_res) {
				t_dx12_off = NULL;
				if (leg_img)
					CTIL_N(host_dx12p_image_free)(leg_img);
				fprintf(stderr, "legacy fallback image allocation failed\n");
				goto cleanup;
			}
			cl = CTIL_N(host_dx12p_frame_begin)();
			CTIL_N(host_dx12p_image_use)(leg_img, 0);
			CTIL_N(host_dx12_cmd_clear_render_target_view)(cl, leg_rtv, (uint64_t)(uintptr_t)c_leg, 0, 0);
			CTIL_N(host_dx12_cmd_barrier_global)(cl, DX12_BARRIER_SYNC_ALL_SHADING,
							     DX12_BARRIER_SYNC_ALL_SHADING,
							     DX12_BARRIER_ACCESS_UNORDERED_ACCESS,
							     DX12_BARRIER_ACCESS_UNORDERED_ACCESS);
			CTIL_N(host_dx12_cmd_barrier_buffer)(cl, ubuf, DX12_BARRIER_SYNC_COPY,
							     DX12_BARRIER_SYNC_ALL_SHADING,
							     DX12_BARRIER_ACCESS_COPY_SOURCE,
							     DX12_BARRIER_ACCESS_SHADER_RESOURCE, 0u, ~(uint64_t)0u);
			CTIL_N(host_dx12_cmd_barrier_texture)(
				cl, leg_res, DX12_BARRIER_SYNC_RENDER_TARGET, DX12_BARRIER_SYNC_PIXEL_SHADING,
				DX12_BARRIER_ACCESS_RENDER_TARGET, DX12_BARRIER_ACCESS_SHADER_RESOURCE,
				DX12_BARRIER_LAYOUT_RENDER_TARGET, DX12_BARRIER_LAYOUT_SHADER_RESOURCE, 0xFFFFFFFFu, 0u,
				0u, 0u, 0u, 0u, DX12_TEXTURE_BARRIER_FLAG_NONE);
			CTIL_N(host_dx12_cmd_barrier_texture)(
				cl, leg_res, DX12_BARRIER_SYNC_PIXEL_SHADING, DX12_BARRIER_SYNC_RENDER_TARGET,
				DX12_BARRIER_ACCESS_SHADER_RESOURCE, DX12_BARRIER_ACCESS_RENDER_TARGET,
				DX12_BARRIER_LAYOUT_SHADER_RESOURCE, DX12_BARRIER_LAYOUT_RENDER_TARGET, 0xFFFFFFFFu, 0u,
				0u, 0u, 0u, 0u, DX12_TEXTURE_BARRIER_FLAG_NONE);
			if (CTIL_N(host_dx12p_frame_end)(leg_img) != 0) {
				t_dx12_off = NULL;
				CTIL_N(host_dx12p_image_free)(leg_img);
				fprintf(stderr, "frame_end (legacy ResourceBarrier fallback) failed\n");
				goto cleanup;
			}
			CTIL_N(host_dx12p_image_free)(leg_img);
			t_dx12_off = NULL;
			px = CTIL_N(host_dx12p_pixel)(8, 8);
			if (px != 0xC04020FFu) {
				fprintf(stderr,
					"legacy-barrier fallback pixel (8,8) mismatch: got 0x%08X, expected 0xC04020FF\n",
					px);
				goto cleanup;
			}
		}

		/* 4d. Live GPU SSBO->texture copy (host_dx12p_copy_ssbo_to_tex + pixel readback + gates). */
		{
			uint32_t cwb_tex = CTIL_N(host_dx12p_texture)(64u, 64u, 1u, 1u, 1u, DX12_FORMAT_R8G8B8A8_UNORM, 0u);
			uint32_t x, y, cpx;
			if (!cwb_tex) {
				fprintf(stderr, "cwb_tex allocation failed\n");
				goto cleanup;
			}
			if (!CTIL_N(host_dx12p_frame_begin)()) {
				CTIL_N(host_dx12p_image_free)(cwb_tex);
				fprintf(stderr, "frame_begin (cwb copy) failed\n");
				goto cleanup;
			}
			for (y = 0u; y < 64u; y++) {
				for (x = 0u; x < 64u; x++) {
					uint32_t v = 0xFF000000u | ((y & 0xFFu) << 16) | ((x & 0xFFu) << 8) | 0xA5u;
					CTIL_N(host_dx12p_put32)((y * 64u + x) * 4u, v);
				}
			}
			CTIL_N(host_dx12p_bind_uav_u1)(512u, 0u, 64u * 256u);
			/* Negative gates: level >= 32 (no UB shift), unaligned 512B offset, unaligned 256B pitch. */
			if (CTIL_N(host_dx12p_copy_ssbo_to_tex)(cwb_tex, 32u, 0u, 64u, 64u, 1u, 512u, 256u) != 0 ||
			    CTIL_N(host_dx12p_copy_ssbo_to_tex)(cwb_tex, 0u, 0u, 64u, 64u, 1u, 516u, 256u) != 0 ||
			    CTIL_N(host_dx12p_copy_ssbo_to_tex)(cwb_tex, 0u, 0u, 64u, 64u, 1u, 512u, 252u) != 0) {
				CTIL_N(host_dx12p_image_free)(cwb_tex);
				fprintf(stderr, "host_dx12p_copy_ssbo_to_tex negative gate failed\n");
				goto cleanup;
			}
			if (CTIL_N(host_dx12p_copy_ssbo_to_tex)(cwb_tex, 0u, 0u, 64u, 64u, 1u, 512u, 256u) != 1) {
				CTIL_N(host_dx12p_image_free)(cwb_tex);
				fprintf(stderr, "host_dx12p_copy_ssbo_to_tex failed\n");
				goto cleanup;
			}
			if (CTIL_N(host_dx12p_frame_end)(cwb_tex) != 0) {
				CTIL_N(host_dx12p_image_free)(cwb_tex);
				fprintf(stderr, "frame_end (cwb copy) failed\n");
				goto cleanup;
			}
			CTIL_N(host_dx12p_image_free)(cwb_tex);
			cpx = CTIL_N(host_dx12p_pixel)(0u, 0u);
			if (cpx != 0xA50000FFu) {
				fprintf(stderr, "cwb_copy pixel (0,0) mismatch: got 0x%08X, expected 0xA50000FF\n", cpx);
				goto cleanup;
			}
			cpx = CTIL_N(host_dx12p_pixel)(13u, 27u);
			if (cpx != (0xA50000FFu | (13u << 16) | (27u << 8))) {
				fprintf(stderr, "cwb_copy pixel (13,27) mismatch: got 0x%08X\n", cpx);
				goto cleanup;
			}
			cpx = CTIL_N(host_dx12p_pixel)(63u, 63u);
			if (cpx != (0xA50000FFu | (63u << 16) | (63u << 8))) {
				fprintf(stderr, "cwb_copy pixel (63,63) mismatch: got 0x%08X\n", cpx);
				goto cleanup;
			}
		}

		/* 4c. Regression: depth RT -> DEPTH_READ | PIXEL_SHADER_RESOURCE | NON_PIXEL_SHADER_RESOURCE
		 *     (id=1331 DIRECT_QUEUE_GENERIC_READ) and newly created RT / depth / copy-dest textures
		 *     transitioned via enhanced barriers (id=1351 initial layout). */
		{
			uint32_t eb_rt = CTIL_N(host_dx12p_image)(32, 32, DX12_FORMAT_R8G8B8A8_UNORM);
			uint32_t eb_depth = CTIL_N(host_dx12p_image)(32, 32, DX12_FORMAT_D32_FLOAT);
			uint32_t eb_tex = CTIL_N(host_dx12p_texture)(32, 32, 1, 1, 1, DX12_FORMAT_R8G8B8A8_UNORM, 0);
			uint64_t eb_rtv = eb_rt ? CTIL_N(host_dx12p_image_view)(eb_rt) : 0u;
			uint64_t eb_dsv = eb_depth ? CTIL_N(host_dx12p_image_view)(eb_depth) : 0u;
			if (!eb_rt || !eb_depth || !eb_tex || !eb_rtv || !eb_dsv) {
				if (eb_tex)
					CTIL_N(host_dx12p_image_free)(eb_tex);
				if (eb_depth)
					CTIL_N(host_dx12p_image_free)(eb_depth);
				if (eb_rt)
					CTIL_N(host_dx12p_image_free)(eb_rt);
				fprintf(stderr, "enhanced-barriers layout/initial-state texture allocation failed\n");
				goto cleanup;
			}
			cl = CTIL_N(host_dx12p_frame_begin)();
			/* Newly created RT (RENDER_TARGET) -> SHADER_RESOURCE -> COPY_SOURCE -> RENDER_TARGET */
			CTIL_N(host_dx12_cmd_clear_render_target_view)(cl, eb_rtv, (uint64_t)(uintptr_t)c_enh, 0, 0);
			CTIL_N(host_dx12p_image_use)(eb_rt, 1);
			CTIL_N(host_dx12p_image_use)(eb_rt, 2);
			CTIL_N(host_dx12p_image_use)(eb_rt, 0);
			/* Newly created depth RT (DEPTH_WRITE) -> DEPTH_READ | PS/NON_PS_SRV (use=1) -> COPY_SOURCE -> DEPTH_WRITE */
			CTIL_N(host_dx12_cmd_clear_depth_stencil_view)(cl, eb_dsv, 1u, 1.0f, 0u, 0, 0);
			CTIL_N(host_dx12p_image_use)(eb_depth, 1);
			CTIL_N(host_dx12p_image_use)(eb_depth, 2);
			CTIL_N(host_dx12p_image_use)(eb_depth, 0);
			/* Newly created copy-dest texture (COPY_DEST) -> SHADER_RESOURCE -> COPY_SOURCE -> COPY_DEST */
			CTIL_N(host_dx12p_image_use)(eb_tex, 1);
			CTIL_N(host_dx12p_image_use)(eb_tex, 2);
			CTIL_N(host_dx12p_image_use)(eb_tex, 3);
			if (CTIL_N(host_dx12p_frame_end)(eb_rt) != 0) {
				CTIL_N(host_dx12p_image_free)(eb_tex);
				CTIL_N(host_dx12p_image_free)(eb_depth);
				CTIL_N(host_dx12p_image_free)(eb_rt);
				fprintf(stderr, "frame_end (enhanced barriers depth/init-layout regression) failed\n");
				goto cleanup;
			}
			CTIL_N(host_dx12p_image_free)(eb_tex);
			CTIL_N(host_dx12p_image_free)(eb_depth);
			CTIL_N(host_dx12p_image_free)(eb_rt);
		}
	}

	/* PR #5170 review regression: RT + cube texture (flags=4) + shared RT pool recycling & accounting */
	{
		uint32_t rt1 = CTIL_N(host_dx12p_image)(64, 64, 28);
		uint32_t cube1 = CTIL_N(host_dx12p_texture)(32, 32, 1, 6, 1, 28, 4);
		uint32_t sh1 = CTIL_N(host_dx12p_image_shared)(64, 64, 28);
		if (!rt1 || !cube1 || !sh1) {
			fprintf(stderr, "pool regression image creation failed (rt=%u cube=%u sh=%u)\n", rt1, cube1, sh1);
			goto cleanup;
		}
		CTIL_N(host_dx12p_image_free)(rt1);
		CTIL_N(host_dx12p_image_free)(cube1);
		CTIL_N(host_dx12p_image_free)(sh1);
		{
			uint32_t rt2 = CTIL_N(host_dx12p_image)(64, 64, 28);
			uint32_t cube2 = CTIL_N(host_dx12p_texture)(32, 32, 1, 6, 1, 28, 4);
			if (!rt2 || !cube2) {
				fprintf(stderr, "pool regression recycle failed (rt2=%u cube2=%u)\n", rt2, cube2);
				goto cleanup;
			}
			CTIL_N(host_dx12p_image_free)(rt2);
			CTIL_N(host_dx12p_image_free)(cube2);
		}
		/* Deferred-retire path while a frame is recording: exercises P.retire[s] -> drain_retire -> P.res_pool */
		if (CTIL_N(host_dx12p_frame_begin)() != 0) {
			uint32_t drt = CTIL_N(host_dx12p_image)(64, 64, 28);
			uint32_t dcube = CTIL_N(host_dx12p_texture)(32, 32, 1, 6, 1, 28, 4);
			uint32_t dsh = CTIL_N(host_dx12p_image_shared)(64, 64, 28);
			if (!drt || !dcube || !dsh) {
				fprintf(stderr, "deferred pool regression creation failed (%u %u %u)\n", drt, dcube, dsh);
				CTIL_N(host_dx12p_flush)();
				CTIL_N(host_dx12p_wait)();
				goto cleanup;
			}
			CTIL_N(host_dx12p_image_free)(drt);
			CTIL_N(host_dx12p_image_free)(dcube);
			CTIL_N(host_dx12p_image_free)(dsh);
			CTIL_N(host_dx12p_flush)();
			CTIL_N(host_dx12p_wait)();
			{
				uint32_t drt2 = CTIL_N(host_dx12p_image)(64, 64, 28);
				uint32_t dcube2 = CTIL_N(host_dx12p_texture)(32, 32, 1, 6, 1, 28, 4);
				if (!drt2 || !dcube2) {
					fprintf(stderr, "deferred pool regression recycle failed (%u %u)\n", drt2, dcube2);
					goto cleanup;
				}
				CTIL_N(host_dx12p_image_free)(drt2);
				CTIL_N(host_dx12p_image_free)(dcube2);
			}
		}
	}

	if (CTIL_N(host_dx12p_debug_errors)() != 0) {
		fprintf(stderr, "D3D12 debug layer reported %d errors/warnings\n",
			(int)CTIL_N(host_dx12p_debug_errors)());
		goto cleanup;
	}

	rc = 0;

cleanup:
	if (pred_buf)
		CTIL_N(host_dx12_release)(pred_buf);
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
	if (rc == 0) {
		/* Deterministic synthetic feature-table coverage after device close */
		Dx12Features syn;
		if (CTIL_N(dx12_features)()->probed != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("enhanced-barriers")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("gpu-upload-heap")) != 0u) {
			fprintf(stderr, "dx12_features not reset after host_dx12p_close\n");
			return 1;
		}
		memset(&syn, 0, sizeof syn);
		syn.probed = 1u;
		syn.rovs = 1u;
		syn.conservative_rasterization_tier = 2u;
		syn.resource_binding_tier = 3u;
		syn.output_merger_logic_op = 1u;
		syn.ps_specified_stencil_ref = 1u;
		syn.vp_rt_array_index_no_gs = 1u;
		syn.wave_ops = 1u;
		syn.wave_lane_count_min = 32u;
		syn.wave_lane_count_max = 32u;
		syn.int64_shader_ops = 1u;
		syn.depth_bounds_test = 1u;
		syn.programmable_sample_positions_tier = 1u;
		syn.barycentrics = 1u;
		syn.native_16bit_shader_ops = 1u;
		syn.render_passes_tier = 1u;
		syn.variable_shading_rate_tier = 2u;
		syn.mesh_shader_tier = 10u;
		syn.atomic_int64_typed_resource = 1u;
		syn.atomic_int64_group_shared = 1u;
		syn.enhanced_barriers = 1u;
		syn.unrestricted_copy_pitch = 1u;
		syn.unrestricted_vertex_alignment = 1u;
		syn.independent_stencil_ref_mask = 1u;
		syn.dynamic_index_buffer_strip_cut = 1u;
		syn.dynamic_depth_bias = 1u;
		syn.gpu_upload_heap = 1u;
		syn.shader_model = 0x67u;
		syn.root_signature_version = 2u;
		syn.pso_stream = 1u;
		syn.uma = 1u;
		syn.cc_uma = 0u;
		CTIL_N(dx12_features_set)(&syn);
		if (CTIL_N(host_dx12_on)(dx12_cap_hash("rasterizer-ordered-views")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("conservative-rasterization-tier2")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("conservative-rasterization-tier3")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("resource-binding-tier3")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("output-merger-logic-op")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("ps-specified-stencil-ref")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("vp-rt-array-index-no-gs")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("wave-ops")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("wave-size-32")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("dynamic-resources")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("set-predication")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList::SetPredication")) != 1u ||
		    CTIL_N(host_dx12_wave_lane_count_min)() != 32u ||
		    CTIL_N(host_dx12_wave_lane_count_max)() != 32u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("int64-shader-ops")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("depth-bounds-test")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList1::OMSetDepthBounds")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("programmable-sample-positions-tier1")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("programmable-sample-positions-tier2")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList1::SetSamplePositions")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("barycentrics")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("native-16bit-shader-ops")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("render-passes-tier1")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("render-passes-tier2")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList4::BeginRenderPass")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("variable-shading-rate-tier2")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList5::RSSetShadingRateImage")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("mesh-shader-tier1")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList6::DispatchMesh")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("atomic-int64-typed-resource")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("atomic-int64-group-shared")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("enhanced-barriers")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("unrestricted-copy-pitch")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("unrestricted-vertex-alignment")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("independent-stencil-ref-mask")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList8::OMSetFrontAndBackStencilRef")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("dynamic-index-buffer-strip-cut")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList9::IASetIndexBufferStripCutValue")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("dynamic-depth-bias")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList9::RSSetDepthBias")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("gpu-upload-heap")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("shader-model-6-7")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("shader-model-6-8")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("root-signature-1-1")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("root-signature-1-2")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("pso-stream")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12Device2::CreatePipelineState")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("uma")) != 1u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("cc-uma")) != 0u) {
			fprintf(stderr, "synthetic dx12_features mapping check failed\n");
			CTIL_N(dx12_features_set)(NULL);
			return 1;
		}
		t_dx12_off = "gpu-upload-heap,ID3D12GraphicsCommandList6::DispatchMesh,root-signature-1-1,pso-stream,wave-ops,wave-size-32,dynamic-resources,vp-rt-array-index-no-gs,set-predication";
		if (CTIL_N(host_dx12_on)(dx12_cap_hash("gpu-upload-heap")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList6::DispatchMesh")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("root-signature-1-1")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("pso-stream")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("wave-size-32")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("dynamic-resources")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("vp-rt-array-index-no-gs")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("set-predication")) != 0u ||
		    CTIL_N(host_dx12_wave_lane_count_min)() != 0u ||
		    CTIL_N(host_dx12_wave_lane_count_max)() != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("mesh-shader-tier1")) != 1u) {
			t_dx12_off = NULL;
			CTIL_N(dx12_features_set)(NULL);
			fprintf(stderr, "synthetic DX12_OFF precedence check failed\n");
			return 1;
		}
		t_dx12_off = NULL;
		/* Negative derived-cap checks: SM 6.5 disables wave-size-32 & dynamic-resources; RBT2 disables dynamic-resources */
		syn.shader_model = 0x65u;
		CTIL_N(dx12_features_set)(&syn);
		if (CTIL_N(host_dx12_on)(dx12_cap_hash("wave-size-32")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("dynamic-resources")) != 0u) {
			CTIL_N(dx12_features_set)(NULL);
			fprintf(stderr, "synthetic SM 6.5 derived-cap gating failed\n");
			return 1;
		}
		syn.shader_model = 0x66u;
		syn.resource_binding_tier = 2u;
		syn.wave_lane_count_min = 64u;
		syn.wave_lane_count_max = 64u;
		CTIL_N(dx12_features_set)(&syn);
		if (CTIL_N(host_dx12_on)(dx12_cap_hash("wave-size-32")) != 0u ||
		    CTIL_N(host_dx12_on)(dx12_cap_hash("dynamic-resources")) != 0u) {
			CTIL_N(dx12_features_set)(NULL);
			fprintf(stderr, "synthetic RBT2 / wave64-only derived-cap gating failed\n");
			return 1;
		}
		CTIL_N(dx12_features_set)(NULL);
		/* Table-full (>128 keys) fallback and >260-byte DX12_OFF must still honor disabled keys */
		{
			char long_off[320];
			uint32_t k;
			memset(long_off, 'a', 260);
			memcpy(long_off + 260, ",gpu-upload-heap", 17);
			t_dx12_off = long_off;
			syn.probed = 1u;
			syn.gpu_upload_heap = 1u;
			CTIL_N(dx12_features_set)(&syn);
			if (CTIL_N(host_dx12_on)(dx12_cap_hash("gpu-upload-heap")) != 0u) {
				t_dx12_off = NULL;
				CTIL_N(dx12_features_set)(NULL);
				fprintf(stderr, "long DX12_OFF (>255B) tail key was ignored\n");
				return 1;
			}
			t_dx12_off = "gpu-upload-heap";
			for (k = 1u; k <= 260u; k++)
				(void)CTIL_N(host_dx12_on)(0x90000000u + k);
			if (CTIL_N(host_dx12_on)(dx12_cap_hash("gpu-upload-heap")) != 0u) {
				t_dx12_off = NULL;
				CTIL_N(dx12_features_set)(NULL);
				fprintf(stderr, "host_dx12_on table-full fallback ignored DX12_OFF\n");
				return 1;
			}
			t_dx12_off = NULL;
			CTIL_N(dx12_features_set)(NULL);
		}
		/* Declarative BAR upload cap parity: ReBAR (mode 16) must never shrink upload_size below host UPLOAD */
		{
			uint32_t rebar_sz = 0u, host_sz = 0u;
			int32_t dbg_errs = 0;
			t_dx12_upload_host = "0";
			if (CTIL_N(host_dx12p_open)(64, 64, 2 | 16) != 0) {
				fprintf(stderr, "rebar mode 16 host_dx12p_open failed\n");
				return 1;
			}
			rebar_sz = CTIL_N(host_dx12p_upload_size)();
			dbg_errs += CTIL_N(host_dx12p_debug_errors)();
			CTIL_N(host_dx12p_close)();

			t_dx12_upload_host = "1";
			if (CTIL_N(host_dx12p_open)(64, 64, 2 | 16) != 0) {
				fprintf(stderr, "host upload fallback host_dx12p_open failed\n");
				return 1;
			}
			host_sz = CTIL_N(host_dx12p_upload_size)();
			dbg_errs += CTIL_N(host_dx12p_debug_errors)();
			CTIL_N(host_dx12p_close)();
			t_dx12_upload_host = NULL;

			if (dbg_errs != 0) {
				fprintf(stderr, "upload BAR cap parity check had %d debug errors\n", (int)dbg_errs);
				return 1;
			}
			if (rebar_sz < host_sz) {
				fprintf(stderr, "rebar upload_size=%u shrank below host UPLOAD=%u\n", rebar_sz, host_sz);
				return 1;
			}
		}
		/* Non-debug open exercises dx12_try_enable_unsigned_dxil() safely whether Developer Mode is on or off */
		{
			const char *prev_dbg = t_dx12_debug;
			uint8_t signed_dxbc[32];
			uint64_t sh;
			memset(signed_dxbc, 0, sizeof signed_dxbc);
			memcpy(signed_dxbc, "DXBC", 4);
			signed_dxbc[4] = 0x5Au;
			t_dx12_debug = "0";
			if (CTIL_N(host_dx12p_open)(64, 64, 2) != 0) {
				t_dx12_debug = prev_dbg;
				fprintf(stderr, "non-debug host_dx12p_open failed\n");
				return 1;
			}
			if (CTIL_N(host_dx12_debug_active)() != 0u) {
				CTIL_N(host_dx12p_close)();
				t_dx12_debug = prev_dbg;
				fprintf(stderr, "expected debug layer inactive when --dx12-debug 0\n");
				return 1;
			}
			sh = CTIL_N(host_dx12p_shader_make)(signed_dxbc, (uint32_t)sizeof signed_dxbc);
			if (!sh || ((const uint8_t *)(uintptr_t)sh)[4] != 0x5Au) {
				CTIL_N(host_dx12p_shader_free)(sh);
				CTIL_N(host_dx12p_close)();
				t_dx12_debug = prev_dbg;
				fprintf(stderr, "host_dx12p_shader_make pre-signed DXBC check failed\n");
				return 1;
			}
			CTIL_N(host_dx12p_shader_free)(sh);
			CTIL_N(host_dx12p_close)();
			t_dx12_debug = prev_dbg;
		}
		printf("dx12_resolute ok (0 debug errors/warnings)\n");
	}
	return rc;
}
