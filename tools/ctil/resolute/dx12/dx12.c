/* dx12.c - pure C99 D3D12 runtime resolute over COBJMACROS.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled with -std=c99 -Wall -Wextra -Werror on Windows (MSYS2 UCRT64 /
 * Windows SDK), linking -ld3d12 -ldxgi -ldxguid. Implements D3D12 debug layer
 * + ID3D12InfoQueue validation, DXGI adapter selection, command queues,
 * allocators, command lists, fences, heaps, buffers, textures, descriptor
 * heaps, views, root signatures, PSOs, and command recording wrappers.
 */
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "dx12_priv.h"
#include "../common/setting.h" /* --dx12-*, --dxil-dll: the platform's store */

/* C99 compile-time layout and enum checks against d3d12.h / dxgiformat.h */
#define DX12_CASSERT(name, cond) typedef char dx12_assert_##name[(cond) ? 1 : -1]

DX12_CASSERT(vp_size, sizeof(Dx12Viewport) == sizeof(D3D12_VIEWPORT));
DX12_CASSERT(rect_size, sizeof(Dx12Rect) == sizeof(D3D12_RECT));
DX12_CASSERT(vbv_size, sizeof(Dx12VertexBufferView) == sizeof(D3D12_VERTEX_BUFFER_VIEW));
DX12_CASSERT(ibv_size, sizeof(Dx12IndexBufferView) == sizeof(D3D12_INDEX_BUFFER_VIEW));
DX12_CASSERT(fmt_rgba8, (unsigned)DX12_FORMAT_R8G8B8A8_UNORM == (unsigned)DXGI_FORMAT_R8G8B8A8_UNORM);
DX12_CASSERT(fmt_bgra8, (unsigned)DX12_FORMAT_B8G8R8A8_UNORM == (unsigned)DXGI_FORMAT_B8G8R8A8_UNORM);
DX12_CASSERT(fmt_d32f, (unsigned)DX12_FORMAT_D32_FLOAT == (unsigned)DXGI_FORMAT_D32_FLOAT);
DX12_CASSERT(fmt_d24s8, (unsigned)DX12_FORMAT_D24_UNORM_S8_UINT == (unsigned)DXGI_FORMAT_D24_UNORM_S8_UINT);
DX12_CASSERT(fmt_d16, (unsigned)DX12_FORMAT_D16_UNORM == (unsigned)DXGI_FORMAT_D16_UNORM);
DX12_CASSERT(heap_default, (unsigned)DX12_HEAP_TYPE_DEFAULT == (unsigned)D3D12_HEAP_TYPE_DEFAULT);
DX12_CASSERT(heap_upload, (unsigned)DX12_HEAP_TYPE_UPLOAD == (unsigned)D3D12_HEAP_TYPE_UPLOAD);
DX12_CASSERT(heap_readback, (unsigned)DX12_HEAP_TYPE_READBACK == (unsigned)D3D12_HEAP_TYPE_READBACK);
DX12_CASSERT(heap_flag_shared, (unsigned)DX12_HEAP_FLAG_SHARED == (unsigned)D3D12_HEAP_FLAG_SHARED);
DX12_CASSERT(res_flag_simul,
	     (unsigned)DX12_RESOURCE_FLAG_ALLOW_SIMULTANEOUS_ACCESS ==
		     (unsigned)D3D12_RESOURCE_FLAG_ALLOW_SIMULTANEOUS_ACCESS);
DX12_CASSERT(bar_sync_all, (unsigned)DX12_BARRIER_SYNC_ALL == (unsigned)D3D12_BARRIER_SYNC_ALL);
DX12_CASSERT(bar_sync_rt, (unsigned)DX12_BARRIER_SYNC_RENDER_TARGET == (unsigned)D3D12_BARRIER_SYNC_RENDER_TARGET);
DX12_CASSERT(bar_sync_copy, (unsigned)DX12_BARRIER_SYNC_COPY == (unsigned)D3D12_BARRIER_SYNC_COPY);
DX12_CASSERT(bar_sync_all_shading,
	     (unsigned)DX12_BARRIER_SYNC_ALL_SHADING == (unsigned)D3D12_BARRIER_SYNC_ALL_SHADING);
DX12_CASSERT(bar_acc_rt, (unsigned)DX12_BARRIER_ACCESS_RENDER_TARGET == (unsigned)D3D12_BARRIER_ACCESS_RENDER_TARGET);
DX12_CASSERT(bar_acc_uav,
	     (unsigned)DX12_BARRIER_ACCESS_UNORDERED_ACCESS == (unsigned)D3D12_BARRIER_ACCESS_UNORDERED_ACCESS);
DX12_CASSERT(bar_acc_no, (unsigned)DX12_BARRIER_ACCESS_NO_ACCESS == (unsigned)D3D12_BARRIER_ACCESS_NO_ACCESS);
DX12_CASSERT(bar_lay_rt, (unsigned)DX12_BARRIER_LAYOUT_RENDER_TARGET == (unsigned)D3D12_BARRIER_LAYOUT_RENDER_TARGET);
DX12_CASSERT(bar_lay_srv,
	     (unsigned)DX12_BARRIER_LAYOUT_SHADER_RESOURCE == (unsigned)D3D12_BARRIER_LAYOUT_SHADER_RESOURCE);
DX12_CASSERT(bar_lay_undef, (unsigned)DX12_BARRIER_LAYOUT_UNDEFINED == (unsigned)D3D12_BARRIER_LAYOUT_UNDEFINED);
DX12_CASSERT(res_state_pred,
	     (unsigned)DX12_RESOURCE_STATE_PREDICATION == (unsigned)D3D12_RESOURCE_STATE_PREDICATION);
DX12_CASSERT(pred_op_eq0,
	     (unsigned)DX12_PREDICATION_OP_EQUAL_ZERO == (unsigned)D3D12_PREDICATION_OP_EQUAL_ZERO);
DX12_CASSERT(pred_op_ne0,
	     (unsigned)DX12_PREDICATION_OP_NOT_EQUAL_ZERO == (unsigned)D3D12_PREDICATION_OP_NOT_EQUAL_ZERO);
DX12_CASSERT(rp_beg_discard,
	     (unsigned)DX12_RENDER_PASS_BEGIN_DISCARD == (unsigned)D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_DISCARD);
DX12_CASSERT(rp_beg_preserve,
	     (unsigned)DX12_RENDER_PASS_BEGIN_PRESERVE == (unsigned)D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_PRESERVE);
DX12_CASSERT(rp_beg_clear,
	     (unsigned)DX12_RENDER_PASS_BEGIN_CLEAR == (unsigned)D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_CLEAR);
DX12_CASSERT(rp_beg_no_access,
	     (unsigned)DX12_RENDER_PASS_BEGIN_NO_ACCESS == (unsigned)D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_NO_ACCESS);
DX12_CASSERT(rp_end_discard,
	     (unsigned)DX12_RENDER_PASS_END_DISCARD == (unsigned)D3D12_RENDER_PASS_ENDING_ACCESS_TYPE_DISCARD);
DX12_CASSERT(rp_end_preserve,
	     (unsigned)DX12_RENDER_PASS_END_PRESERVE == (unsigned)D3D12_RENDER_PASS_ENDING_ACCESS_TYPE_PRESERVE);
DX12_CASSERT(rp_end_resolve,
	     (unsigned)DX12_RENDER_PASS_END_RESOLVE == (unsigned)D3D12_RENDER_PASS_ENDING_ACCESS_TYPE_RESOLVE);
DX12_CASSERT(rp_end_no_access,
	     (unsigned)DX12_RENDER_PASS_END_NO_ACCESS == (unsigned)D3D12_RENDER_PASS_ENDING_ACCESS_TYPE_NO_ACCESS);
DX12_CASSERT(rp_flag_uav,
	     (unsigned)DX12_RENDER_PASS_FLAG_ALLOW_UAV_WRITES == (unsigned)D3D12_RENDER_PASS_FLAG_ALLOW_UAV_WRITES);
DX12_CASSERT(rp_flag_ro_depth,
	     (unsigned)DX12_RENDER_PASS_FLAG_BIND_READ_ONLY_DEPTH ==
		     (unsigned)D3D12_RENDER_PASS_FLAG_BIND_READ_ONLY_DEPTH);
DX12_CASSERT(rp_flag_ro_stencil,
	     (unsigned)DX12_RENDER_PASS_FLAG_BIND_READ_ONLY_STENCIL ==
		     (unsigned)D3D12_RENDER_PASS_FLAG_BIND_READ_ONLY_STENCIL);

ID3D12Device *CTIL_N(dx12_device) = NULL;
ID3D12PipelineLibrary *CTIL_N(dx12_pso_lib) = NULL;
int CTIL_N(dx12_pso_lib_dirty) = 0;
struct async_pso *CTIL_N(dx12_pso_q) = NULL;

static ID3D12Debug *g_debug = NULL;
static ID3D12InfoQueue *g_info_queue = NULL;
static int g_debug_requested = 0;
static int g_debug_enabled = 0;
static int32_t g_debug_errors = 0;
#ifdef CTIL_HAVE_HOST_VAR_DX12_STATE
#define g_is_uma (CTIL_N(dx12_state).is_uma)
#define g_is_cc_uma (CTIL_N(dx12_state).is_cc_uma)
#else
static uint32_t g_is_uma = 0;
static uint32_t g_is_cc_uma = 0;
#endif

static const GUID DX12_IID_ID3D12Device2 = {
	0x30baa41eu, 0xb15bu, 0x475cu, { 0xa0u, 0xbbu, 0x1au, 0xf5u, 0xc5u, 0xb6u, 0x43u, 0x28u }
};
static const GUID DX12_IID_ID3D12PipelineLibrary1 = {
	0x80eabf42u, 0x2568u, 0x4e5eu, { 0xbdu, 0x82u, 0xc3u, 0x7fu, 0x86u, 0x96u, 0x1du, 0xc3u }
};

static Dx12Features g_dx12_features;
#define DX12_ON_CACHE_CAP 256u
#define DX12_ON_CACHE_MASK (DX12_ON_CACHE_CAP - 1u)
static uint32_t g_dx12_on_gen = 1u;
static uint32_t g_dx12_on_built_gen = 0u;
static uint8_t g_dx12_on_off_set = 0u;
static char g_dx12_on_off_buf[256];
static uint32_t g_dx12_on_key[DX12_ON_CACHE_CAP];
static uint8_t g_dx12_on_val[DX12_ON_CACHE_CAP]; /* 0 = empty, 1 = off, 2 = on */

const Dx12Features *CTIL_N(dx12_features)(void)
{
	return &g_dx12_features;
}

void CTIL_N(dx12_features_set)(const Dx12Features *features)
{
	if (features) {
		g_dx12_features = *features;
		g_is_uma = g_dx12_features.uma ? 1u : 0u;
		g_is_cc_uma = (g_dx12_features.uma && g_dx12_features.cc_uma) ? 1u : 0u;
	} else {
		memset(&g_dx12_features, 0, sizeof g_dx12_features);
		g_is_uma = 0;
		g_is_cc_uma = 0;
	}
	g_dx12_on_gen++;
}

void CTIL_N(dx12_reset_architecture)(void)
{
	g_is_uma = 0;
	g_is_cc_uma = 0;
	g_dx12_features.uma = 0;
	g_dx12_features.cc_uma = 0;
	g_dx12_on_gen++;
}

void CTIL_N(dx12_query_architecture)(ID3D12Device *dev)
{
	D3D12_FEATURE_DATA_ARCHITECTURE1 arch1;
	D3D12_FEATURE_DATA_ARCHITECTURE arch;
	g_is_uma = 0;
	g_is_cc_uma = 0;
	g_dx12_features.uma = 0;
	g_dx12_features.cc_uma = 0;
	g_dx12_on_gen++;
	if (!dev)
		return;
	memset(&arch1, 0, sizeof arch1);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, D3D12_FEATURE_ARCHITECTURE1, &arch1, sizeof arch1))) {
		g_is_uma = arch1.UMA ? 1u : 0u;
		g_is_cc_uma = (arch1.UMA && arch1.CacheCoherentUMA) ? 1u : 0u;
		g_dx12_features.uma = g_is_uma;
		g_dx12_features.cc_uma = g_is_cc_uma;
		return;
	}
	memset(&arch, 0, sizeof arch);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, D3D12_FEATURE_ARCHITECTURE, &arch, sizeof arch))) {
		g_is_uma = arch.UMA ? 1u : 0u;
		g_is_cc_uma = (arch.UMA && arch.CacheCoherentUMA) ? 1u : 0u;
		g_dx12_features.uma = g_is_uma;
		g_dx12_features.cc_uma = g_is_cc_uma;
	}
}

/* ABI-exact compat structs for D3D12_FEATURE_D3D12_OPTIONS5..16 so MinGW and older Windows SDK
 * headers compile cleanly with -std=c99 -Wall -Wextra -Werror without depending on SDK enum names. */
struct dx12_compat_opt5 {
	BOOL SRVOnlyTiledResourceTier3;
	UINT RenderPassesTier;
	UINT RaytracingTier;
};
struct dx12_compat_opt6 {
	BOOL AdditionalShadingRatesSupported;
	BOOL PerPrimitiveShadingRateSupportedWithViewportIndexing;
	UINT VariableShadingRateTier;
	UINT ShadingRateImageTileSize;
	BOOL BackgroundProcessingSupported;
};
struct dx12_compat_opt7 {
	UINT MeshShaderTier;
	UINT SamplerFeedbackTier;
};
struct dx12_compat_opt9 {
	BOOL MeshShaderPipelineStatsSupported;
	BOOL MeshShaderSupportsFullRangeRenderTargetArrayIndex;
	BOOL AtomicInt64OnTypedResourceSupported;
	BOOL AtomicInt64OnGroupSharedSupported;
	BOOL DerivativesInMeshAndAmplificationShadersSupported;
	UINT WaveMMATier;
};
struct dx12_compat_opt12 {
	INT MSPrimitivesPipelineStatisticIncludesCulledPrimitives;
	BOOL EnhancedBarriersSupported;
	BOOL RelaxedFormatCastingSupported;
};
struct dx12_compat_opt13 {
	BOOL UnrestrictedBufferTextureCopyPitchSupported;
	BOOL UnrestrictedVertexElementAlignmentSupported;
	BOOL InvertedViewportHeightFlipsYSupported;
	BOOL InvertedViewportDepthFlipsZSupported;
	BOOL TextureCopyBetweenDimensionsSupported;
	BOOL AlphaBlendFactorSupported;
};
struct dx12_compat_opt14 {
	BOOL AdvancedTextureOpsSupported;
	BOOL WriteableMSAATexturesSupported;
	BOOL IndependentFrontAndBackStencilRefMaskSupported;
};
struct dx12_compat_opt15 {
	BOOL TriangleFanSupported;
	BOOL DynamicIndexBufferStripCutSupported;
};
struct dx12_compat_opt16 {
	BOOL DynamicDepthBiasSupported;
	BOOL GPUUploadHeapSupported;
};

void CTIL_N(dx12_reset_features)(void)
{
	memset(&g_dx12_features, 0, sizeof g_dx12_features);
	CTIL_N(dx12_reset_architecture)();
	g_dx12_on_gen++;
}

void CTIL_N(dx12_query_features)(ID3D12Device *dev)
{
	D3D12_FEATURE_DATA_D3D12_OPTIONS opt0;
	D3D12_FEATURE_DATA_D3D12_OPTIONS1 opt1;
	D3D12_FEATURE_DATA_D3D12_OPTIONS2 opt2;
	D3D12_FEATURE_DATA_D3D12_OPTIONS3 opt3;
	D3D12_FEATURE_DATA_D3D12_OPTIONS4 opt4;
	struct dx12_compat_opt5 opt5;
	struct dx12_compat_opt6 opt6;
	struct dx12_compat_opt7 opt7;
	struct dx12_compat_opt9 opt9;
	struct dx12_compat_opt12 opt12;
	struct dx12_compat_opt13 opt13;
	struct dx12_compat_opt14 opt14;
	struct dx12_compat_opt15 opt15;
	struct dx12_compat_opt16 opt16;
	D3D12_FEATURE_DATA_SHADER_MODEL sm;
	D3D12_FEATURE_DATA_ROOT_SIGNATURE rs;
	static const uint32_t sm_candidates[] = {
		0x68u, 0x67u, 0x66u, 0x65u, 0x64u, 0x63u, 0x62u, 0x61u, 0x60u, 0x51u
	};
	static const uint32_t rs_candidates[] = { 3u, 2u, 1u };
	size_t i;

	memset(&g_dx12_features, 0, sizeof g_dx12_features);
	g_dx12_on_gen++;
	if (!dev) {
		CTIL_N(dx12_reset_architecture)();
		return;
	}
	g_dx12_features.probed = 1u;

	memset(&opt0, 0, sizeof opt0);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, D3D12_FEATURE_D3D12_OPTIONS, &opt0, sizeof opt0))) {
		g_dx12_features.rovs = opt0.ROVsSupported ? 1u : 0u;
		g_dx12_features.conservative_rasterization_tier = (uint32_t)opt0.ConservativeRasterizationTier;
		g_dx12_features.resource_binding_tier = (uint32_t)opt0.ResourceBindingTier;
		g_dx12_features.output_merger_logic_op = opt0.OutputMergerLogicOp ? 1u : 0u;
		g_dx12_features.ps_specified_stencil_ref = opt0.PSSpecifiedStencilRefSupported ? 1u : 0u;
		g_dx12_features.vp_rt_array_index_no_gs =
			opt0.VPAndRTArrayIndexFromAnyShaderFeedingRasterizerSupportedWithoutGSEmulation ? 1u : 0u;
	}

	memset(&opt1, 0, sizeof opt1);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, D3D12_FEATURE_D3D12_OPTIONS1, &opt1, sizeof opt1))) {
		g_dx12_features.wave_ops = opt1.WaveOps ? 1u : 0u;
		g_dx12_features.wave_lane_count_min = (uint32_t)opt1.WaveLaneCountMin;
		g_dx12_features.wave_lane_count_max = (uint32_t)opt1.WaveLaneCountMax;
		g_dx12_features.int64_shader_ops = opt1.Int64ShaderOps ? 1u : 0u;
	}

	memset(&opt2, 0, sizeof opt2);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, D3D12_FEATURE_D3D12_OPTIONS2, &opt2, sizeof opt2))) {
		g_dx12_features.depth_bounds_test = opt2.DepthBoundsTestSupported ? 1u : 0u;
		g_dx12_features.programmable_sample_positions_tier = (uint32_t)opt2.ProgrammableSamplePositionsTier;
	}

	memset(&opt3, 0, sizeof opt3);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, D3D12_FEATURE_D3D12_OPTIONS3, &opt3, sizeof opt3))) {
		g_dx12_features.barycentrics = opt3.BarycentricsSupported ? 1u : 0u;
	}

	memset(&opt4, 0, sizeof opt4);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, D3D12_FEATURE_D3D12_OPTIONS4, &opt4, sizeof opt4))) {
		g_dx12_features.native_16bit_shader_ops = opt4.Native16BitShaderOpsSupported ? 1u : 0u;
	}

	memset(&opt5, 0, sizeof opt5);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, (D3D12_FEATURE)27, &opt5, sizeof opt5))) {
		g_dx12_features.render_passes_tier = (uint32_t)opt5.RenderPassesTier;
	}

	memset(&opt6, 0, sizeof opt6);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, (D3D12_FEATURE)30, &opt6, sizeof opt6))) {
		g_dx12_features.variable_shading_rate_tier = (uint32_t)opt6.VariableShadingRateTier;
	}

	memset(&opt7, 0, sizeof opt7);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, (D3D12_FEATURE)32, &opt7, sizeof opt7))) {
		g_dx12_features.mesh_shader_tier = (uint32_t)opt7.MeshShaderTier;
	}

	memset(&opt9, 0, sizeof opt9);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, (D3D12_FEATURE)37, &opt9, sizeof opt9))) {
		g_dx12_features.atomic_int64_typed_resource = opt9.AtomicInt64OnTypedResourceSupported ? 1u : 0u;
		g_dx12_features.atomic_int64_group_shared = opt9.AtomicInt64OnGroupSharedSupported ? 1u : 0u;
	}

	memset(&opt12, 0, sizeof opt12);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, (D3D12_FEATURE)41, &opt12, sizeof opt12))) {
		g_dx12_features.enhanced_barriers = opt12.EnhancedBarriersSupported ? 1u : 0u;
	}

	memset(&opt13, 0, sizeof opt13);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, (D3D12_FEATURE)42, &opt13, sizeof opt13))) {
		g_dx12_features.unrestricted_copy_pitch = opt13.UnrestrictedBufferTextureCopyPitchSupported ? 1u : 0u;
		g_dx12_features.unrestricted_vertex_alignment = opt13.UnrestrictedVertexElementAlignmentSupported ? 1u : 0u;
	}

	memset(&opt14, 0, sizeof opt14);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, (D3D12_FEATURE)43, &opt14, sizeof opt14))) {
		g_dx12_features.independent_stencil_ref_mask =
			opt14.IndependentFrontAndBackStencilRefMaskSupported ? 1u : 0u;
	}

	memset(&opt15, 0, sizeof opt15);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, (D3D12_FEATURE)44, &opt15, sizeof opt15))) {
		g_dx12_features.dynamic_index_buffer_strip_cut = opt15.DynamicIndexBufferStripCutSupported ? 1u : 0u;
	}

	memset(&opt16, 0, sizeof opt16);
	if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, (D3D12_FEATURE)45, &opt16, sizeof opt16))) {
		g_dx12_features.dynamic_depth_bias = opt16.DynamicDepthBiasSupported ? 1u : 0u;
		g_dx12_features.gpu_upload_heap = opt16.GPUUploadHeapSupported ? 1u : 0u;
	}

	for (i = 0; i < sizeof sm_candidates / sizeof sm_candidates[0]; i++) {
		memset(&sm, 0, sizeof sm);
		sm.HighestShaderModel = (D3D_SHADER_MODEL)sm_candidates[i];
		if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, D3D12_FEATURE_SHADER_MODEL, &sm, sizeof sm))) {
			g_dx12_features.shader_model = (uint32_t)sm.HighestShaderModel;
			break;
		}
	}

	for (i = 0; i < sizeof rs_candidates / sizeof rs_candidates[0]; i++) {
		memset(&rs, 0, sizeof rs);
		rs.HighestVersion = (D3D_ROOT_SIGNATURE_VERSION)rs_candidates[i];
		if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(dev, D3D12_FEATURE_ROOT_SIGNATURE, &rs, sizeof rs))) {
			g_dx12_features.root_signature_version = (uint32_t)rs.HighestVersion;
			break;
		}
	}

	{
		ID3D12Device2 *dev2 = NULL;
		if (SUCCEEDED(ID3D12Device_QueryInterface(dev, &DX12_IID_ID3D12Device2, (void **)&dev2)) && dev2) {
			g_dx12_features.pso_stream = 1u;
			ID3D12Device2_Release(dev2);
		}
	}

	CTIL_N(dx12_query_architecture)(dev);
}

#ifndef CTIL_HOST_BODY_HOST_DX12_IS_UMA
uint32_t CTIL_N(host_dx12_is_uma)(void)
{
	return g_is_uma;
}
#endif

#ifndef CTIL_HOST_BODY_HOST_DX12_IS_CC_UMA
uint32_t CTIL_N(host_dx12_is_cc_uma)(void)
{
	return g_is_cc_uma;
}
#endif

uint32_t CTIL_N(host_dx12_wave_lane_count_min)(void)
{
	if (!CTIL_N(host_dx12_on)(dx12_cap_hash("wave-ops")))
		return 0u;
	return g_dx12_features.wave_lane_count_min;
}

uint32_t CTIL_N(host_dx12_wave_lane_count_max)(void)
{
	if (!CTIL_N(host_dx12_on)(dx12_cap_hash("wave-ops")))
		return 0u;
	return g_dx12_features.wave_lane_count_max;
}

static ID3D12DescriptorHeap *g_null_rtv_heap = NULL;
static ID3D12Device *g_null_rtv_dev = NULL;
static D3D12_CPU_DESCRIPTOR_HANDLE g_null_rtv_cpu = { 0 };

static void dx12_release_null_rtv(void)
{
	if (g_null_rtv_heap) {
		ID3D12DescriptorHeap_Release(g_null_rtv_heap);
		g_null_rtv_heap = NULL;
	}
	g_null_rtv_dev = NULL;
	g_null_rtv_cpu.ptr = 0;
}

static D3D12_CPU_DESCRIPTOR_HANDLE dx12_get_null_rtv(ID3D12GraphicsCommandList *cl)
{
	ID3D12Device *dev = CTIL_N(dx12_device);
	ID3D12Device *cl_dev = NULL;
	if (!dev && cl) {
		if (SUCCEEDED(ID3D12GraphicsCommandList_GetDevice(cl, &IID_ID3D12Device, (void **)&cl_dev)))
			dev = cl_dev;
	}
	if (!dev)
		return g_null_rtv_cpu;
	if (g_null_rtv_heap && g_null_rtv_dev == dev) {
		if (cl_dev)
			ID3D12Device_Release(cl_dev);
		return g_null_rtv_cpu;
	}
	dx12_release_null_rtv();
	{
		D3D12_DESCRIPTOR_HEAP_DESC hd;
		memset(&hd, 0, sizeof hd);
		hd.Type = D3D12_DESCRIPTOR_HEAP_TYPE_RTV;
		hd.NumDescriptors = 1;
		hd.Flags = D3D12_DESCRIPTOR_HEAP_FLAG_NONE;
		if (SUCCEEDED(ID3D12Device_CreateDescriptorHeap(dev, &hd, &IID_ID3D12DescriptorHeap,
								(void **)&g_null_rtv_heap))) {
			D3D12_RENDER_TARGET_VIEW_DESC rtvd;
			g_null_rtv_cpu = ID3D12DescriptorHeap_GetCPUDescriptorHandleForHeapStart(g_null_rtv_heap);
			memset(&rtvd, 0, sizeof rtvd);
			rtvd.Format = DXGI_FORMAT_R8G8B8A8_UNORM;
			rtvd.ViewDimension = D3D12_RTV_DIMENSION_TEXTURE2D;
			rtvd.Texture2D.MipSlice = 0;
			rtvd.Texture2D.PlaneSlice = 0;
			ID3D12Device_CreateRenderTargetView(dev, NULL, &rtvd, g_null_rtv_cpu);
			g_null_rtv_dev = dev;
		}
	}
	if (cl_dev)
		ID3D12Device_Release(cl_dev);
	return g_null_rtv_cpu;
}

static uint32_t dx12_key_hash(const char *s, size_t len)
{
	uint32_t h = 0x811C9DC5u;
	size_t i;
	for (i = 0; i < len; i++) {
		h ^= (uint8_t)s[i];
		h *= 0x01000193u;
	}
	return h;
}

static int dx12_debug_wanted(int *explicit_on)
{
	const char *v = CTIL_N(setting)("DX12_DEBUG");
	*explicit_on = 0;
	if (!v || !v[0])
		return 0; /* off by default; opt in with --dx12-debug 1 */
	if (strcmp(v, "0") == 0 || strcmp(v, "false") == 0 || strcmp(v, "off") == 0)
		return 0;
	*explicit_on = 1;
	return 1;
}

uint64_t CTIL_N(host_dx12_arena_base)(uint8_t *bytes)
{
	return (uint64_t)(uintptr_t)bytes;
}

static int dx12_feature_lookup(uint32_t key, uint32_t *out_supported)
{
	const Dx12Features *f = &g_dx12_features;
	struct dx12_cap_entry {
		const char *name;
		uint32_t on;
	};
	const struct dx12_cap_entry caps[] = {
		/* D3D12_FEATURE_D3D12_OPTIONS (0) */
		{ "rasterizer-ordered-views",                       f->rovs != 0u },
		{ "conservative-rasterization-tier1",               f->conservative_rasterization_tier >= 1u },
		{ "conservative-rasterization-tier2",               f->conservative_rasterization_tier >= 2u },
		{ "conservative-rasterization-tier3",               f->conservative_rasterization_tier >= 3u },
		{ "resource-binding-tier1",                         f->resource_binding_tier >= 1u },
		{ "resource-binding-tier2",                         f->resource_binding_tier >= 2u },
		{ "resource-binding-tier3",                         f->resource_binding_tier >= 3u },
		{ "output-merger-logic-op",                         f->output_merger_logic_op != 0u },
		{ "ps-specified-stencil-ref",                       f->ps_specified_stencil_ref != 0u },
		{ "vp-rt-array-index-no-gs",                        f->vp_rt_array_index_no_gs != 0u },
		/* D3D12_FEATURE_D3D12_OPTIONS1 (8) */
		{ "wave-ops",                                       f->wave_ops != 0u },
		{ "wave-size-32",                                   f->shader_model >= 0x66u && f->wave_ops != 0u &&
		                                                    f->wave_lane_count_min > 0u &&
		                                                    f->wave_lane_count_min <= 32u &&
		                                                    f->wave_lane_count_max >= 32u },
		{ "int64-shader-ops",                               f->int64_shader_ops != 0u },
		/* D3D12_FEATURE_D3D12_OPTIONS2 (18) */
		{ "depth-bounds-test",                              f->depth_bounds_test != 0u },
		{ "ID3D12GraphicsCommandList1::OMSetDepthBounds",   f->depth_bounds_test != 0u },
		{ "programmable-sample-positions-tier1",            f->programmable_sample_positions_tier >= 1u },
		{ "programmable-sample-positions-tier2",            f->programmable_sample_positions_tier >= 2u },
		{ "ID3D12GraphicsCommandList1::SetSamplePositions", f->programmable_sample_positions_tier >= 1u },
		/* D3D12_FEATURE_D3D12_OPTIONS3 (21) */
		{ "barycentrics",                                   f->barycentrics != 0u },
		/* D3D12_FEATURE_D3D12_OPTIONS4 (23) */
		{ "native-16bit-shader-ops",                        f->native_16bit_shader_ops != 0u },
		/* D3D12_FEATURE_D3D12_OPTIONS5 (27) */
		{ "render-passes-tier1",                            f->render_passes_tier >= 1u },
		{ "render-passes-tier2",                            f->render_passes_tier >= 2u },
		{ "ID3D12GraphicsCommandList4::BeginRenderPass",    f->render_passes_tier >= 1u },
		{ "ID3D12GraphicsCommandList4::EndRenderPass",      f->render_passes_tier >= 1u },
		/* D3D12_FEATURE_D3D12_OPTIONS6 (30) */
		{ "variable-shading-rate-tier1",                    f->variable_shading_rate_tier >= 1u },
		{ "variable-shading-rate-tier2",                    f->variable_shading_rate_tier >= 2u },
		{ "ID3D12GraphicsCommandList5::RSSetShadingRate",   f->variable_shading_rate_tier >= 1u },
		{ "ID3D12GraphicsCommandList5::RSSetShadingRateImage", f->variable_shading_rate_tier >= 2u },
		/* D3D12_FEATURE_D3D12_OPTIONS7 (32) */
		{ "mesh-shader-tier1",                              f->mesh_shader_tier >= 10u },
		{ "ID3D12GraphicsCommandList6::DispatchMesh",       f->mesh_shader_tier >= 10u },
		/* D3D12_FEATURE_D3D12_OPTIONS9 (37) */
		{ "atomic-int64-typed-resource",                    f->atomic_int64_typed_resource != 0u },
		{ "atomic-int64-group-shared",                      f->atomic_int64_group_shared != 0u },
		/* D3D12_FEATURE_D3D12_OPTIONS12 (41) */
		{ "enhanced-barriers",                              f->enhanced_barriers != 0u },
		{ "ID3D12GraphicsCommandList7::Barrier",            f->enhanced_barriers != 0u },
		/* D3D12_FEATURE_D3D12_OPTIONS13 (42) */
		{ "unrestricted-copy-pitch",                        f->unrestricted_copy_pitch != 0u },
		{ "unrestricted-vertex-alignment",                  f->unrestricted_vertex_alignment != 0u },
		/* D3D12_FEATURE_D3D12_OPTIONS14 (43) */
		{ "independent-stencil-ref-mask",                   f->independent_stencil_ref_mask != 0u },
		{ "ID3D12GraphicsCommandList8::OMSetFrontAndBackStencilRef", f->independent_stencil_ref_mask != 0u },
		/* D3D12_FEATURE_D3D12_OPTIONS15 (44) */
		{ "dynamic-index-buffer-strip-cut",                 f->dynamic_index_buffer_strip_cut != 0u },
		{ "ID3D12GraphicsCommandList9::IASetIndexBufferStripCutValue", f->dynamic_index_buffer_strip_cut != 0u },
		/* D3D12_FEATURE_D3D12_OPTIONS16 (45) */
		{ "dynamic-depth-bias",                             f->dynamic_depth_bias != 0u },
		{ "ID3D12GraphicsCommandList9::RSSetDepthBias",     f->dynamic_depth_bias != 0u },
		{ "gpu-upload-heap",                                f->gpu_upload_heap != 0u },
		/* D3D12_FEATURE_SHADER_MODEL (7) */
		{ "shader-model-5-1",                               f->shader_model >= 0x51u },
		{ "shader-model-6-0",                               f->shader_model >= 0x60u },
		{ "shader-model-6-1",                               f->shader_model >= 0x61u },
		{ "shader-model-6-2",                               f->shader_model >= 0x62u },
		{ "shader-model-6-3",                               f->shader_model >= 0x63u },
		{ "shader-model-6-4",                               f->shader_model >= 0x64u },
		{ "shader-model-6-5",                               f->shader_model >= 0x65u },
		{ "shader-model-6-6",                               f->shader_model >= 0x66u },
		{ "shader-model-6-7",                               f->shader_model >= 0x67u },
		{ "shader-model-6-8",                               f->shader_model >= 0x68u },
		/* Derived SM 6.6 bindless descriptor heap indexing (ResourceDescriptorHeap / SamplerDescriptorHeap) */
		{ "dynamic-resources",                              f->shader_model >= 0x66u &&
		                                                    f->resource_binding_tier >= 3u },
		/* Core ID3D12GraphicsCommandList conditional rendering */
		{ "set-predication",                                f->probed != 0u },
		{ "ID3D12GraphicsCommandList::SetPredication",      f->probed != 0u },
		/* D3D12_FEATURE_ROOT_SIGNATURE (12) */
		{ "root-signature-1-0",                             f->root_signature_version >= 1u },
		{ "root-signature-1-1",                             f->root_signature_version >= 2u },
		{ "root-signature-1-2",                             f->root_signature_version >= 3u },
		/* ID3D12Device2::CreatePipelineState (D3D12_PIPELINE_STATE_STREAM_DESC) */
		{ "pso-stream",                                     f->pso_stream != 0u },
		{ "ID3D12Device2::CreatePipelineState",             f->pso_stream != 0u },
		/* D3D12_FEATURE_ARCHITECTURE1 / ARCHITECTURE (16 / 1) */
		{ "uma",                                            f->uma != 0u },
		{ "cc-uma",                                         f->cc_uma != 0u }
	};
	size_t i;
	for (i = 0; i < sizeof caps / sizeof caps[0]; i++) {
		if (dx12_key_hash(caps[i].name, strlen(caps[i].name)) == key) {
			*out_supported = caps[i].on ? 1u : 0u;
			return 1;
		}
	}
	return 0;
}

static uint32_t dx12_on_eval(uint32_t key, const char *off)
{
	const char *p = off;
	uint32_t res = 1u, supported = 1u;
	while (p && *p) {
		const char *sep = strchr(p, ',');
		size_t len = sep ? (size_t)(sep - p) : strlen(p);
		if (len > 0) {
			if (len > 2 && p[0] == '0' && (p[1] == 'x' || p[1] == 'X')) {
				char buf[32];
				size_t copy = len < sizeof buf - 1 ? len : sizeof buf - 1;
				memcpy(buf, p, copy);
				buf[copy] = '\0';
				if ((uint32_t)strtoul(buf, NULL, 16) == key) {
					res = 0u;
					break;
				}
			} else if (dx12_key_hash(p, len) == key) {
				res = 0u;
				break;
			}
		}
		p = sep ? sep + 1 : NULL;
	}
	if (res != 0u && dx12_feature_lookup(key, &supported))
		res = supported;
	return res;
}

uint32_t CTIL_N(host_dx12_on)(uint32_t key)
{
	const char *off = CTIL_N(setting)("DX12_OFF");
	uint8_t off_now = (off && *off) ? 1u : 0u;
	size_t off_len = off_now ? strlen(off) : 0u;
	uint32_t slot, step;
	if (off_len >= sizeof g_dx12_on_off_buf)
		return dx12_on_eval(key, off);
	if (g_dx12_on_built_gen != g_dx12_on_gen || off_now != g_dx12_on_off_set ||
	    (off_now && strcmp(off, g_dx12_on_off_buf) != 0)) {
		memset(g_dx12_on_val, 0, sizeof g_dx12_on_val);
		g_dx12_on_built_gen = g_dx12_on_gen;
		g_dx12_on_off_set = off_now;
		if (off_now) {
			memcpy(g_dx12_on_off_buf, off, off_len + 1u);
		} else {
			g_dx12_on_off_buf[0] = '\0';
		}
	}
	slot = (key ^ (key >> 8) ^ (key >> 16)) & DX12_ON_CACHE_MASK;
	for (step = 0u; step < DX12_ON_CACHE_CAP; step++) {
		uint32_t idx = (slot + step) & DX12_ON_CACHE_MASK;
		uint8_t v = g_dx12_on_val[idx];
		if (v == 0u) {
			uint32_t res = dx12_on_eval(key, off);
			g_dx12_on_key[idx] = key;
			g_dx12_on_val[idx] = res ? 2u : 1u;
			return res;
		}
		if (g_dx12_on_key[idx] == key)
			return (v == 2u) ? 1u : 0u;
	}
	return dx12_on_eval(key, off);
}

/* ---- DXIL runtime in-place signing via dxil.dll IDxcValidator ------------------------------ */

typedef HRESULT (__stdcall *Dx12DxcCreateInstanceProc)(const GUID *rclsid, const GUID *riid, void **ppv);

static const GUID DX12_CLSID_DxcValidator = {
	0x8ca3e215u, 0xf728u, 0x4cf3u, { 0x8cu, 0xddu, 0x88u, 0xafu, 0x91u, 0x75u, 0x87u, 0xa1u }
};
static const GUID DX12_IID_IDxcValidator = {
	0xA6E82BD2u, 0x1FD7u, 0x4826u, { 0x98u, 0x11u, 0x28u, 0x57u, 0xE7u, 0x97u, 0xF4u, 0x9Au }
};
static const GUID DX12_IID_IDxcBlob = {
	0x8BA5FB08u, 0x5195u, 0x40e2u, { 0xACu, 0x58u, 0x0Du, 0x98u, 0x9Cu, 0x3Au, 0x01u, 0x02u }
};

typedef struct Dx12DxilBlob Dx12DxilBlob;
typedef struct Dx12DxilBlobVtbl {
	HRESULT (__stdcall *QueryInterface)(Dx12DxilBlob *self, const GUID *riid, void **ppv);
	ULONG (__stdcall *AddRef)(Dx12DxilBlob *self);
	ULONG (__stdcall *Release)(Dx12DxilBlob *self);
	void *(__stdcall *GetBufferPointer)(Dx12DxilBlob *self);
	SIZE_T (__stdcall *GetBufferSize)(Dx12DxilBlob *self);
} Dx12DxilBlobVtbl;
struct Dx12DxilBlob {
	Dx12DxilBlobVtbl *vtbl;
	void *data;
	SIZE_T size;
};

static HRESULT __stdcall dx12_blob_qi(Dx12DxilBlob *self, const GUID *riid, void **ppv)
{
	if (memcmp(riid, &DX12_IID_IDxcBlob, sizeof(GUID)) == 0) {
		*ppv = self;
		return S_OK;
	}
	*ppv = NULL;
	return E_NOINTERFACE;
}
static ULONG __stdcall dx12_blob_addref(Dx12DxilBlob *self) { (void)self; return 1; }
static ULONG __stdcall dx12_blob_release(Dx12DxilBlob *self) { (void)self; return 1; }
static void *__stdcall dx12_blob_ptr(Dx12DxilBlob *self) { return self->data; }
static SIZE_T __stdcall dx12_blob_sz(Dx12DxilBlob *self) { return self->size; }
static Dx12DxilBlobVtbl g_dx12_blob_vtbl = {
	dx12_blob_qi, dx12_blob_addref, dx12_blob_release, dx12_blob_ptr, dx12_blob_sz
};

typedef struct Dx12DxcOpResult Dx12DxcOpResult;
typedef struct Dx12DxcOpResultVtbl {
	HRESULT (__stdcall *QueryInterface)(Dx12DxcOpResult *self, const GUID *riid, void **ppv);
	ULONG (__stdcall *AddRef)(Dx12DxcOpResult *self);
	ULONG (__stdcall *Release)(Dx12DxcOpResult *self);
	HRESULT (__stdcall *GetStatus)(Dx12DxcOpResult *self, HRESULT *pStatus);
	HRESULT (__stdcall *GetResult)(Dx12DxcOpResult *self, void **ppResult);
	HRESULT (__stdcall *GetErrorBuffer)(Dx12DxcOpResult *self, void **ppErrors);
} Dx12DxcOpResultVtbl;
struct Dx12DxcOpResult {
	Dx12DxcOpResultVtbl *vtbl;
};

typedef struct Dx12DxcValidator Dx12DxcValidator;
typedef struct Dx12DxcValidatorVtbl {
	HRESULT (__stdcall *QueryInterface)(Dx12DxcValidator *self, const GUID *riid, void **ppv);
	ULONG (__stdcall *AddRef)(Dx12DxcValidator *self);
	ULONG (__stdcall *Release)(Dx12DxcValidator *self);
	HRESULT (__stdcall *Validate)(Dx12DxcValidator *self, void *pShader, UINT32 Flags,
		Dx12DxcOpResult **ppResult);
} Dx12DxcValidatorVtbl;
struct Dx12DxcValidator {
	Dx12DxcValidatorVtbl *vtbl;
};

static Dx12DxcValidator *g_dxil_validator = NULL;
static int g_dxil_validator_tried = 0;

static HMODULE dx12_load_dxil_dll(void)
{
	const char *env = CTIL_N(setting)("DXIL_DLL");
	HMODULE dll;
	WIN32_FIND_DATAA fd;
	HANDLE fh;
	char best[512];
	best[0] = '\0';
	if (env && env[0]) {
		dll = LoadLibraryA(env);
		if (dll)
			return dll;
	}
	fh = FindFirstFileA("C:\\Program Files (x86)\\Windows Kits\\10\\bin\\*", &fd);
	if (fh != INVALID_HANDLE_VALUE) {
		do {
			if ((fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) && fd.cFileName[0] >= '0' &&
			    fd.cFileName[0] <= '9') {
				char cand[512];
				int n = snprintf(cand, sizeof cand,
						 "C:\\Program Files (x86)\\Windows Kits\\10\\bin\\%s\\x64\\dxil.dll",
						 fd.cFileName);
				if (n > 0 && (size_t)n < sizeof cand &&
				    GetFileAttributesA(cand) != INVALID_FILE_ATTRIBUTES) {
					if (!best[0] || strcmp(cand, best) > 0)
						snprintf(best, sizeof best, "%s", cand);
				}
			}
		} while (FindNextFileA(fh, &fd));
		FindClose(fh);
	}
	if (best[0]) {
		dll = LoadLibraryA(best);
		if (dll)
			return dll;
	}
	return LoadLibraryA("dxil.dll");
}

static Dx12DxcValidator *dx12_get_dxil_validator(void)
{
	HMODULE dll;
	FARPROC fp;
	Dx12DxcCreateInstanceProc create;
	HRESULT hr;
	if (g_dxil_validator_tried)
		return g_dxil_validator;
	g_dxil_validator_tried = 1;
	dll = dx12_load_dxil_dll();
	if (!dll)
		return NULL;
	fp = GetProcAddress(dll, "DxcCreateInstance");
	if (!fp)
		return NULL;
	memcpy(&create, &fp, sizeof create);
	hr = create(&DX12_CLSID_DxcValidator, &DX12_IID_IDxcValidator, (void **)&g_dxil_validator);
	if (FAILED(hr))
		g_dxil_validator = NULL;
	return g_dxil_validator;
}

static const void *dx12_prepare_dxil(const void *src, uint64_t size, void **owned_out)
{
	const uint8_t *b = (const uint8_t *)src;
	int zero_digest = 1;
	uint32_t i;
	void *copy;
	Dx12DxcValidator *val;
	Dx12DxilBlob blob;
	Dx12DxcOpResult *res = NULL;
	HRESULT hr, status = E_FAIL;

	*owned_out = NULL;
	if (!src || size < 32u || memcmp(b, "DXBC", 4) != 0)
		return src;
	for (i = 4u; i < 20u; i++) {
		if (b[i] != 0) {
			zero_digest = 0;
			break;
		}
	}
	if (!zero_digest)
		return src;
	val = dx12_get_dxil_validator();
	if (!val)
		return src;
	copy = malloc((size_t)size);
	if (!copy)
		return src;
	memcpy(copy, src, (size_t)size);
	blob.vtbl = &g_dx12_blob_vtbl;
	blob.data = copy;
	blob.size = (SIZE_T)size;
	hr = val->vtbl->Validate(val, &blob, 1u, &res);
	if (res) {
		res->vtbl->GetStatus(res, &status);
		if (FAILED(status)) {
			Dx12DxilBlob *err = NULL;
			if (SUCCEEDED(res->vtbl->GetErrorBuffer(res, (void **)&err)) && err) {
				fprintf(stderr, CTIL_NAME ": DXIL validation failed (0x%08lX): %.*s\n",
					(unsigned long)status, (int)err->vtbl->GetBufferSize(err),
					(const char *)err->vtbl->GetBufferPointer(err));
				err->vtbl->Release(err);
			}
		}
		res->vtbl->Release(res);
	}
	if (FAILED(hr) || FAILED(status)) {
		free(copy);
		return src;
	}
	*owned_out = copy;
	return copy;
}

const void *CTIL_N(dx12_sign_dxil)(const void *src, uint64_t size, void **owned_out)
{
	return dx12_prepare_dxil(src, size, owned_out);
}

/* ---- Debug layer & ID3D12InfoQueue ------------------------------------------------------------- */

int CTIL_N(dx12_enable_debug_layer)(void)
{
	int explicit_on = 0;
	HRESULT hr;
	g_debug_requested = dx12_debug_wanted(&explicit_on);
	if (!g_debug_requested) {
		g_debug_enabled = 0;
		return 0;
	}
	if (g_debug) {
		g_debug_enabled = 1;
		return 0;
	}
	hr = D3D12GetDebugInterface(&IID_ID3D12Debug, (void **)&g_debug);
	if (FAILED(hr) || !g_debug) {
		g_debug = NULL;
		g_debug_enabled = 0;
		if (explicit_on) {
			fprintf(stderr, CTIL_NAME ": D3D12GetDebugInterface failed (HRESULT 0x%08lX)\n",
				(unsigned long)hr);
			return -1;
		}
		fprintf(stderr, CTIL_NAME ": D3D12 debug layer unavailable (HRESULT 0x%08lX)\n", (unsigned long)hr);
		return 0;
	}
	ID3D12Debug_EnableDebugLayer(g_debug);
	g_debug_enabled = 1;
	return 0;
}

int CTIL_N(dx12_attach_info_queue)(ID3D12Device *dev)
{
	HRESULT hr;
	if (!dev || !g_debug_enabled)
		return 0;
	if (g_info_queue) {
		ID3D12InfoQueue_Release(g_info_queue);
		g_info_queue = NULL;
	}
	hr = ID3D12Device_QueryInterface(dev, &IID_ID3D12InfoQueue, (void **)&g_info_queue);
	if (FAILED(hr) || !g_info_queue) {
		g_info_queue = NULL;
		fprintf(stderr, CTIL_NAME ": ID3D12InfoQueue QueryInterface failed (HRESULT 0x%08lX)\n",
			(unsigned long)hr);
		return -1;
	}
	/* Do not trigger __debugbreak(); poll and report cleanly via dx12_poll_debug_messages */
	ID3D12InfoQueue_SetBreakOnSeverity(g_info_queue, D3D12_MESSAGE_SEVERITY_CORRUPTION, FALSE);
	ID3D12InfoQueue_SetBreakOnSeverity(g_info_queue, D3D12_MESSAGE_SEVERITY_ERROR, FALSE);
	ID3D12InfoQueue_SetBreakOnSeverity(g_info_queue, D3D12_MESSAGE_SEVERITY_WARNING, FALSE);
	{
		/* Suppress clear-value mismatch noise (id=820/821): console games clear
		 * the same render target to varying colors/depths across passes, while
		 * keeping a default pOptimizedClearValue enables hardware fast-clear.
		 * And the pipeline library's "no pipeline of this name" (id=971): each
		 * pipeline is asked for there before it is made for the first time. */
		D3D12_MESSAGE_ID deny_ids[] = {
			D3D12_MESSAGE_ID_CLEARRENDERTARGETVIEW_MISMATCHINGCLEARVALUE,
			D3D12_MESSAGE_ID_CLEARDEPTHSTENCILVIEW_MISMATCHINGCLEARVALUE,
			D3D12_MESSAGE_ID_LOADPIPELINE_NAMENOTFOUND
		};
		D3D12_INFO_QUEUE_FILTER filter;
		memset(&filter, 0, sizeof filter);
		filter.DenyList.NumIDs = (UINT)(sizeof deny_ids / sizeof deny_ids[0]);
		filter.DenyList.pIDList = deny_ids;
		ID3D12InfoQueue_PushStorageFilter(g_info_queue, &filter);
	}
	ID3D12InfoQueue_ClearStoredMessages(g_info_queue);
	g_debug_errors = 0;
	return 0;
}

static const char *severity_label(D3D12_MESSAGE_SEVERITY s)
{
	switch (s) {
	case D3D12_MESSAGE_SEVERITY_CORRUPTION:
		return "CORRUPTION";
	case D3D12_MESSAGE_SEVERITY_ERROR:
		return "ERROR";
	case D3D12_MESSAGE_SEVERITY_WARNING:
		return "WARNING";
	case D3D12_MESSAGE_SEVERITY_INFO:
		return "INFO";
	default:
		return "MESSAGE";
	}
}

int32_t CTIL_N(dx12_poll_debug_messages)(const char *context)
{
	UINT64 count, i;
	int32_t batch = 0;
	const char *show_info = CTIL_N(setting)("DX12_DEBUG_INFO");
	if (!g_info_queue)
		return 0;
	count = ID3D12InfoQueue_GetNumStoredMessages(g_info_queue);
	for (i = 0; i < count; i++) {
		SIZE_T len = 0;
		D3D12_MESSAGE *msg;
		HRESULT hr = ID3D12InfoQueue_GetMessage(g_info_queue, i, NULL, &len);
		if (FAILED(hr) || len == 0)
			continue;
		msg = (D3D12_MESSAGE *)malloc(len);
		if (!msg)
			continue;
		if (SUCCEEDED(ID3D12InfoQueue_GetMessage(g_info_queue, i, msg, &len))) {
			int is_err = (msg->Severity == D3D12_MESSAGE_SEVERITY_CORRUPTION ||
				      msg->Severity == D3D12_MESSAGE_SEVERITY_ERROR ||
				      msg->Severity == D3D12_MESSAGE_SEVERITY_WARNING);
			if (is_err) {
				batch++;
				g_debug_errors++;
				fprintf(stderr, CTIL_NAME ": D3D12 %s [%s id=%d]: %s\n",
					severity_label(msg->Severity), context ? context : "d3d12", (int)msg->ID,
					msg->pDescription ? msg->pDescription : "(no description)");
			} else if (show_info && show_info[0] && show_info[0] != '0') {
				fprintf(stderr, CTIL_NAME ": D3D12 %s [%s id=%d]: %s\n",
					severity_label(msg->Severity), context ? context : "d3d12", (int)msg->ID,
					msg->pDescription ? msg->pDescription : "");
			}
		}
		free(msg);
	}
	ID3D12InfoQueue_ClearStoredMessages(g_info_queue);
	return batch;
}

int32_t CTIL_N(dx12_total_debug_errors)(void)
{
	CTIL_N(dx12_poll_debug_messages)("check");
	return g_debug_errors;
}

void CTIL_N(dx12_detach_info_queue)(void)
{
	dx12_release_null_rtv();
	CTIL_N(dx12_poll_debug_messages)("shutdown");
	if (g_info_queue) {
		ID3D12InfoQueue_Release(g_info_queue);
		g_info_queue = NULL;
	}
	if (g_debug) {
		ID3D12Debug_Release(g_debug);
		g_debug = NULL;
	}
	g_debug_enabled = 0;
}

uint32_t CTIL_N(host_dx12_debug_active)(void)
{
	return g_debug_enabled ? 1u : 0u;
}

int32_t CTIL_N(host_dx12_debug_check)(void)
{
	return CTIL_N(dx12_poll_debug_messages)("host_dx12_debug_check");
}

/* ---- Adapter selection ------------------------------------------------------------------------- */

static void wchar_to_utf8(const WCHAR *w, char *out, size_t cap)
{
	int n;
	if (!out || cap == 0)
		return;
	if (!w) {
		out[0] = '\0';
		return;
	}
	n = WideCharToMultiByte(CP_UTF8, 0, w, -1, out, (int)cap, NULL, NULL);
	if (n <= 0)
		out[0] = '\0';
	out[cap - 1] = '\0';
}

int CTIL_N(dx12_select_adapter)(IDXGIFactory4 **out_factory, IDXGIAdapter1 **out_adapter, char *name_buf,
	size_t name_cap)
{
	IDXGIFactory4 *factory = NULL;
	IDXGIAdapter1 *chosen = NULL;
	DXGI_ADAPTER_DESC1 chosen_desc;
	const char *env = CTIL_N(setting)("DX12_ADAPTER");
	UINT flags = g_debug_enabled ? DXGI_CREATE_FACTORY_DEBUG : 0u;
	HRESULT hr;
	UINT i;

	*out_factory = NULL;
	*out_adapter = NULL;
	if (name_buf && name_cap > 0)
		name_buf[0] = '\0';

	hr = CreateDXGIFactory2(flags, &IID_IDXGIFactory4, (void **)&factory);
	if (FAILED(hr) && flags != 0)
		hr = CreateDXGIFactory2(0, &IID_IDXGIFactory4, (void **)&factory);
	if (FAILED(hr) || !factory) {
		fprintf(stderr, CTIL_NAME ": CreateDXGIFactory2 failed (HRESULT 0x%08lX)\n", (unsigned long)hr);
		return -1;
	}

	memset(&chosen_desc, 0, sizeof chosen_desc);
	if (env && env[0]) {
		char *end = NULL;
		unsigned long idx = strtoul(env, &end, 10);
		if (end == env || *end) {
			fprintf(stderr, CTIL_NAME ": %s %s is not an adapter's index (0, 1, ...)\n", CTIL_N(setting_said)("DX12_ADAPTER"), env);
			IDXGIFactory4_Release(factory);
			return -1;
		}
		if (SUCCEEDED(IDXGIFactory4_EnumAdapters1(factory, (UINT)idx, &chosen)) && chosen) {
			IDXGIAdapter1_GetDesc1(chosen, &chosen_desc);
			hr = D3D12CreateDevice((IUnknown *)chosen, D3D_FEATURE_LEVEL_11_0, &IID_ID3D12Device, NULL);
			if (FAILED(hr)) {
				IDXGIAdapter1_Release(chosen);
				chosen = NULL;
			}
		}
	} else {
		IDXGIAdapter1 *ad = NULL;
		/* First pass: discrete / hardware adapter (skip software WARP) */
		for (i = 0; IDXGIFactory4_EnumAdapters1(factory, i, &ad) != DXGI_ERROR_NOT_FOUND; i++) {
			DXGI_ADAPTER_DESC1 desc;
			IDXGIAdapter1_GetDesc1(ad, &desc);
			if (desc.Flags & DXGI_ADAPTER_FLAG_SOFTWARE) {
				IDXGIAdapter1_Release(ad);
				continue;
			}
			if (SUCCEEDED(D3D12CreateDevice((IUnknown *)ad, D3D_FEATURE_LEVEL_11_0, &IID_ID3D12Device,
							NULL))) {
				chosen = ad;
				chosen_desc = desc;
				break;
			}
			IDXGIAdapter1_Release(ad);
		}
		/* Second pass: allow WARP software adapter if no hardware adapter succeeded */
		if (!chosen) {
			for (i = 0; IDXGIFactory4_EnumAdapters1(factory, i, &ad) != DXGI_ERROR_NOT_FOUND; i++) {
				DXGI_ADAPTER_DESC1 desc;
				IDXGIAdapter1_GetDesc1(ad, &desc);
				if (SUCCEEDED(D3D12CreateDevice((IUnknown *)ad, D3D_FEATURE_LEVEL_11_0, &IID_ID3D12Device,
								NULL))) {
					chosen = ad;
					chosen_desc = desc;
					break;
				}
				IDXGIAdapter1_Release(ad);
			}
		}
	}

	if (!chosen) {
		fprintf(stderr, CTIL_NAME ": no D3D12-capable DXGI adapter found\n");
		IDXGIFactory4_Release(factory);
		return -1;
	}
	wchar_to_utf8(chosen_desc.Description, name_buf, name_cap);
	*out_factory = factory;
	*out_adapter = chosen;
	return 0;
}

/* ---- Device, queue, allocator, command list, fence --------------------------------------------- */

uint64_t CTIL_N(host_dx12_create_command_queue)(uint64_t device, uint32_t type, int32_t priority, uint32_t flags)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	D3D12_COMMAND_QUEUE_DESC qd;
	ID3D12CommandQueue *q = NULL;
	HRESULT hr;
	if (!dev)
		return 0;
	memset(&qd, 0, sizeof qd);
	qd.Type = (D3D12_COMMAND_LIST_TYPE)type;
	qd.Priority = (INT)priority;
	qd.Flags = (D3D12_COMMAND_QUEUE_FLAGS)flags;
	hr = ID3D12Device_CreateCommandQueue(dev, &qd, &IID_ID3D12CommandQueue, (void **)&q);
	CTIL_N(dx12_poll_debug_messages)("CreateCommandQueue");
	return SUCCEEDED(hr) ? (uint64_t)(uintptr_t)q : 0;
}

uint64_t CTIL_N(host_dx12_create_command_allocator)(uint64_t device, uint32_t type)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	ID3D12CommandAllocator *alloc = NULL;
	HRESULT hr;
	if (!dev)
		return 0;
	hr = ID3D12Device_CreateCommandAllocator(dev, (D3D12_COMMAND_LIST_TYPE)type, &IID_ID3D12CommandAllocator,
						 (void **)&alloc);
	CTIL_N(dx12_poll_debug_messages)("CreateCommandAllocator");
	return SUCCEEDED(hr) ? (uint64_t)(uintptr_t)alloc : 0;
}

int32_t CTIL_N(host_dx12_command_allocator_reset)(uint64_t allocator)
{
	ID3D12CommandAllocator *a = (ID3D12CommandAllocator *)(uintptr_t)allocator;
	HRESULT hr;
	if (!a)
		return -1;
	hr = ID3D12CommandAllocator_Reset(a);
	CTIL_N(dx12_poll_debug_messages)("CommandAllocator::Reset");
	return (int32_t)hr;
}

uint64_t CTIL_N(host_dx12_create_command_list)(uint64_t device, uint32_t node_mask, uint32_t type, uint64_t allocator,
	uint64_t initial_state)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	ID3D12CommandAllocator *alloc = (ID3D12CommandAllocator *)(uintptr_t)allocator;
	ID3D12PipelineState *pso = (ID3D12PipelineState *)(uintptr_t)initial_state;
	ID3D12GraphicsCommandList *cl = NULL;
	HRESULT hr;
	if (!dev || !alloc)
		return 0;
	hr = ID3D12Device_CreateCommandList(dev, node_mask, (D3D12_COMMAND_LIST_TYPE)type, alloc, pso,
					    &IID_ID3D12GraphicsCommandList, (void **)&cl);
	CTIL_N(dx12_poll_debug_messages)("CreateCommandList");
	return SUCCEEDED(hr) ? (uint64_t)(uintptr_t)cl : 0;
}

int32_t CTIL_N(host_dx12_command_list_close)(uint64_t cmd_list)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	HRESULT hr;
	if (!cl)
		return -1;
	CTIL_N(dx12_cmd_lock)();
	CTIL_N(dx12_cmd_end_render_pass_if_active)(cl);
	hr = ID3D12GraphicsCommandList_Close(cl);
	if (SUCCEEDED(hr))
		CTIL_N(dx12_cmd_state_reset)(0);
	CTIL_N(dx12_cmd_unlock)();
	CTIL_N(dx12_poll_debug_messages)("CommandList::Close");
	return (int32_t)hr;
}

/* ---- Per-command-list state-bind dedup cache -------------------------------------------------- */

#define DX12_STATE_MAX_VP 16u
#define DX12_STATE_MAX_SC 16u

/* ABI-exact C99 COM wrappers for ID3D12GraphicsCommandList7/8/9
 * (MSYS2 UCRT64 <d3d12.h> defines up to ID3D12GraphicsCommandList7Vtbl, whose 81
 * vtable slots match Windows SDK 10.0.26100.0 slot-for-slot). */
static const GUID DX12_IID_ID3D12Device10 = {
	0x517f8718u, 0xaa66u, 0x49f9u, { 0xb0u, 0x2bu, 0xa7u, 0xabu, 0x89u, 0xc0u, 0x60u, 0x31u }
};
static const GUID DX12_IID_ID3D12GraphicsCommandList7 = {
	0xdd171223u, 0x8b61u, 0x4769u, { 0x90u, 0xe3u, 0x16u, 0x0cu, 0xcdu, 0xe4u, 0xe2u, 0xc1u }
};
static const GUID DX12_IID_ID3D12GraphicsCommandList8 = {
	0xee936ef9u, 0x599du, 0x4d28u, { 0x93u, 0x8eu, 0x23u, 0xc4u, 0xadu, 0x05u, 0xceu, 0x51u }
};
static const GUID DX12_IID_ID3D12GraphicsCommandList9 = {
	0x34ed2808u, 0xffe6u, 0x4c2bu, { 0xb1u, 0x1au, 0xcau, 0xbdu, 0x2bu, 0x0cu, 0x59u, 0xe1u }
};

HRESULT CTIL_N(dx12_create_committed_texture)(ID3D12Device *dev, const D3D12_HEAP_PROPERTIES *hp,
	D3D12_HEAP_FLAGS heap_flags, const D3D12_RESOURCE_DESC *rd, D3D12_RESOURCE_STATES initial_state,
	D3D12_BARRIER_LAYOUT initial_layout, const D3D12_CLEAR_VALUE *clear_val,
	D3D12_RESOURCE_STATES *out_actual_state, ID3D12Resource **out_res)
{
	D3D12_RESOURCE_STATES legacy_init = initial_state;
	if (!dev || !hp || !rd || !out_res)
		return E_INVALIDARG;
	*out_res = NULL;
	if (CTIL_N(host_dx12_on)(dx12_cap_hash("enhanced-barriers")) &&
	    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList7::Barrier")) &&
	    (rd->Flags & D3D12_RESOURCE_FLAG_ALLOW_SIMULTANEOUS_ACCESS) == 0) {
#ifdef __ID3D12Device10_INTERFACE_DEFINED__
		ID3D12Device10 *dev10 = NULL;
		if (SUCCEEDED(ID3D12Device_QueryInterface(dev, &DX12_IID_ID3D12Device10, (void **)&dev10)) && dev10) {
			D3D12_RESOURCE_DESC1 rd1;
			HRESULT hr;
			memset(&rd1, 0, sizeof rd1);
			rd1.Dimension = rd->Dimension; rd1.Alignment = rd->Alignment;
			rd1.Width = rd->Width; rd1.Height = rd->Height;
			rd1.DepthOrArraySize = rd->DepthOrArraySize; rd1.MipLevels = rd->MipLevels;
			rd1.Format = rd->Format; rd1.SampleDesc = rd->SampleDesc;
			rd1.Layout = rd->Layout; rd1.Flags = rd->Flags;
			hr = ID3D12Device10_CreateCommittedResource3(dev10, hp, heap_flags, &rd1, initial_layout,
								     clear_val, NULL, 0u, NULL, &IID_ID3D12Resource,
								     (void **)out_res);
			((IUnknown *)dev10)->lpVtbl->Release((IUnknown *)dev10);
			if (out_actual_state)
				*out_actual_state = initial_state;
			return hr;
		}
#else
		(void)initial_layout;
#endif
		/* Legacy fallback under enhanced barriers must start in COMMON (avoids id=1351). */
		legacy_init = D3D12_RESOURCE_STATE_COMMON;
	}
	if (out_actual_state)
		*out_actual_state = legacy_init;
	return ID3D12Device_CreateCommittedResource(dev, hp, heap_flags, rd, legacy_init, clear_val,
						    &IID_ID3D12Resource, (void **)out_res);
}

HRESULT CTIL_N(dx12_create_placed_texture)(ID3D12Device *dev, ID3D12Heap *heap, UINT64 heap_offset,
	const D3D12_RESOURCE_DESC *rd, D3D12_RESOURCE_STATES initial_state,
	D3D12_BARRIER_LAYOUT initial_layout, const D3D12_CLEAR_VALUE *clear_val,
	D3D12_RESOURCE_STATES *out_actual_state, ID3D12Resource **out_res)
{
	D3D12_RESOURCE_STATES legacy_init = initial_state;
	if (!dev || !heap || !rd || !out_res)
		return E_INVALIDARG;
	*out_res = NULL;
	if (CTIL_N(host_dx12_on)(dx12_cap_hash("enhanced-barriers")) &&
	    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList7::Barrier")) &&
	    (rd->Flags & D3D12_RESOURCE_FLAG_ALLOW_SIMULTANEOUS_ACCESS) == 0) {
#ifdef __ID3D12Device10_INTERFACE_DEFINED__
		ID3D12Device10 *dev10 = NULL;
		if (SUCCEEDED(ID3D12Device_QueryInterface(dev, &DX12_IID_ID3D12Device10, (void **)&dev10)) && dev10) {
			D3D12_RESOURCE_DESC1 rd1;
			HRESULT hr;
			memset(&rd1, 0, sizeof rd1);
			rd1.Dimension = rd->Dimension; rd1.Alignment = rd->Alignment;
			rd1.Width = rd->Width; rd1.Height = rd->Height;
			rd1.DepthOrArraySize = rd->DepthOrArraySize; rd1.MipLevels = rd->MipLevels;
			rd1.Format = rd->Format; rd1.SampleDesc = rd->SampleDesc;
			rd1.Layout = rd->Layout; rd1.Flags = rd->Flags;
			hr = ID3D12Device10_CreatePlacedResource2(dev10, heap, heap_offset, &rd1, initial_layout,
								  clear_val, 0u, NULL, &IID_ID3D12Resource,
								  (void **)out_res);
			((IUnknown *)dev10)->lpVtbl->Release((IUnknown *)dev10);
			if (out_actual_state)
				*out_actual_state = initial_state;
			return hr;
		}
#else
		(void)initial_layout;
#endif
		/* Legacy fallback under enhanced barriers must start in COMMON (avoids id=1351). */
		legacy_init = D3D12_RESOURCE_STATE_COMMON;
	}
	if (out_actual_state)
		*out_actual_state = legacy_init;
	return ID3D12Device_CreatePlacedResource(dev, heap, heap_offset, rd, legacy_init, clear_val,
						 &IID_ID3D12Resource, (void **)out_res);
}

int CTIL_N(dx12_cmd_emit_enhanced_barriers)(ID3D12GraphicsCommandList *cl, UINT32 num_groups,
	const D3D12_BARRIER_GROUP *groups)
{
	ID3D12GraphicsCommandList7 *cl7 = NULL;
	if (!cl || num_groups == 0u || !groups)
		return 0;
	if (!CTIL_N(host_dx12_on)(dx12_cap_hash("enhanced-barriers")) ||
	    !CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList7::Barrier")))
		return 0;
	if (FAILED(ID3D12GraphicsCommandList_QueryInterface(cl, &DX12_IID_ID3D12GraphicsCommandList7,
							    (void **)&cl7)) ||
	    !cl7)
		return 0;
	cl7->lpVtbl->Barrier(cl7, num_groups, groups);
	((IUnknown *)cl7)->lpVtbl->Release((IUnknown *)cl7);
	return 1;
}

typedef struct Dx12GraphicsCommandList8Compat Dx12GraphicsCommandList8Compat;
typedef struct Dx12GraphicsCommandList8CompatVtbl {
	ID3D12GraphicsCommandList7Vtbl base;
	void (STDMETHODCALLTYPE *OMSetFrontAndBackStencilRef)(Dx12GraphicsCommandList8Compat *This,
		UINT FrontStencilRef, UINT BackStencilRef);
} Dx12GraphicsCommandList8CompatVtbl;
struct Dx12GraphicsCommandList8Compat {
	const Dx12GraphicsCommandList8CompatVtbl *lpVtbl;
};

typedef struct Dx12GraphicsCommandList9Compat Dx12GraphicsCommandList9Compat;
typedef struct Dx12GraphicsCommandList9CompatVtbl {
	Dx12GraphicsCommandList8CompatVtbl base;
	void (STDMETHODCALLTYPE *RSSetDepthBias)(Dx12GraphicsCommandList9Compat *This,
		FLOAT DepthBias, FLOAT DepthBiasClamp, FLOAT SlopeScaledDepthBias);
	void (STDMETHODCALLTYPE *IASetIndexBufferStripCutValue)(Dx12GraphicsCommandList9Compat *This,
		D3D12_INDEX_BUFFER_STRIP_CUT_VALUE IBStripCutValue);
} Dx12GraphicsCommandList9CompatVtbl;
struct Dx12GraphicsCommandList9Compat {
	const Dx12GraphicsCommandList9CompatVtbl *lpVtbl;
};

struct dx12_cmd_state {
	uint64_t cl;
	uint64_t pso;
	uint64_t root_sig;
	D3D12_VIEWPORT vp[DX12_STATE_MAX_VP];
	uint32_t vp_count;
	D3D12_RECT sc[DX12_STATE_MAX_SC];
	uint32_t sc_count;
	FLOAT blend[4];
	int blend_valid;
	uint32_t stencil_ref;
	uint32_t stencil_back_ref;
	int stencil_valid;
	int stencil_back_valid;
	FLOAT depth_bounds_min;
	FLOAT depth_bounds_max;
	int depth_bounds_valid;
	FLOAT depth_bias;
	FLOAT depth_bias_clamp;
	FLOAT slope_scaled_depth_bias;
	int depth_bias_valid;
	uint32_t strip_cut_value;
	int strip_cut_valid;
	uint32_t topology;
	int topology_valid;
	int render_pass_active;
};

static struct dx12_cmd_state g_dx12_state;
static int g_dx12_state_closed;
static uint64_t g_dx12_guard_drops;
static INIT_ONCE g_dx12_cmd_lock_once = INIT_ONCE_STATIC_INIT;
static CRITICAL_SECTION g_dx12_cmd_lock;
static CTIL_TLS uint32_t g_dx12_cmd_lock_depth = 0;

static BOOL CALLBACK dx12_cmd_lock_init(PINIT_ONCE once, PVOID param, PVOID *ctx)
{
	(void)once;
	(void)param;
	(void)ctx;
	InitializeCriticalSection(&g_dx12_cmd_lock);
	return TRUE;
}

void CTIL_N(dx12_cmd_lock)(void)
{
	if (g_dx12_cmd_lock_depth++ > 0)
		return;
	InitOnceExecuteOnce(&g_dx12_cmd_lock_once, dx12_cmd_lock_init, NULL, NULL);
	EnterCriticalSection(&g_dx12_cmd_lock);
}

void CTIL_N(dx12_cmd_unlock)(void)
{
	if (g_dx12_cmd_lock_depth == 0)
		return;
	if (--g_dx12_cmd_lock_depth > 0)
		return;
	LeaveCriticalSection(&g_dx12_cmd_lock);
}

void CTIL_N(host_dx12_cmd_lock)(void) { CTIL_N(dx12_cmd_lock)(); }
void CTIL_N(host_dx12_cmd_unlock)(void) { CTIL_N(dx12_cmd_unlock)(); }

void CTIL_N(dx12_guard_drops_reset)(void)
{
	CTIL_N(dx12_cmd_lock)();
	g_dx12_guard_drops = 0;
	CTIL_N(dx12_cmd_unlock)();
}

uint32_t CTIL_N(dx12_guard_drops_count)(void)
{
	uint64_t drops;
	CTIL_N(dx12_cmd_lock)();
	drops = g_dx12_guard_drops;
	CTIL_N(dx12_cmd_unlock)();
	return drops > 0xFFFFFFFFu ? 0xFFFFFFFFu : (uint32_t)drops;
}

void CTIL_N(dx12_guard_drops_report)(void)
{
	uint64_t drops;
	CTIL_N(dx12_cmd_lock)();
	drops = g_dx12_guard_drops;
	g_dx12_guard_drops = 0;
	CTIL_N(dx12_cmd_unlock)();
	if (drops > 0) {
		fprintf(stderr, CTIL_NAME ": dx12 cmd guard dropped %llu call(s) total\n",
			(unsigned long long)drops);
	}
}

static void dx12_note_guard_drop(const char *op, const char *reason)
{
	if (g_dx12_guard_drops == 0) {
		fprintf(stderr,
			CTIL_NAME ": dx12 cmd guard dropped %s (%s); further drops will be counted silently\n",
			op, reason);
	}
	g_dx12_guard_drops++;
}

void CTIL_N(dx12_cmd_state_reset)(uint64_t cmd_list)
{
	CTIL_N(dx12_cmd_lock)();
	if (!cmd_list || !g_dx12_state.cl || g_dx12_state.cl == cmd_list) {
		memset(&g_dx12_state, 0, sizeof g_dx12_state);
		g_dx12_state.cl = cmd_list;
		g_dx12_state_closed = (cmd_list == 0);
	}
	CTIL_N(dx12_cmd_unlock)();
}

static int dx12_cmd_has_graphics_rs(uint64_t cmd_list)
{
	return !g_dx12_state_closed && cmd_list != 0 && g_dx12_state.cl == cmd_list && g_dx12_state.root_sig != 0;
}

static int dx12_cmd_has_graphics_pso(uint64_t cmd_list)
{
	return dx12_cmd_has_graphics_rs(cmd_list) && g_dx12_state.pso != 0;
}

static const char *dx12_rs_drop_reason(uint64_t cmd_list)
{
	if (g_dx12_state_closed)
		return "command list closed";
	if (!cmd_list || g_dx12_state.cl != cmd_list)
		return "command list mismatch/uninitialized";
	return "no graphics root signature bound";
}

static const char *dx12_pso_drop_reason(uint64_t cmd_list)
{
	if (!dx12_cmd_has_graphics_rs(cmd_list))
		return dx12_rs_drop_reason(cmd_list);
	return "no graphics pipeline state bound";
}

static struct dx12_cmd_state *dx12_state_for(uint64_t cmd_list)
{
	if (g_dx12_state.cl != cmd_list) {
		memset(&g_dx12_state, 0, sizeof g_dx12_state);
		g_dx12_state.cl = cmd_list;
	}
	return &g_dx12_state;
}

int32_t CTIL_N(host_dx12_command_list_reset)(uint64_t cmd_list, uint64_t allocator, uint64_t initial_state)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	ID3D12CommandAllocator *alloc = (ID3D12CommandAllocator *)(uintptr_t)allocator;
	ID3D12PipelineState *pso = (ID3D12PipelineState *)(uintptr_t)initial_state;
	HRESULT hr;
	if (!cl || !alloc)
		return -1;
	CTIL_N(dx12_cmd_lock)();
	hr = ID3D12GraphicsCommandList_Reset(cl, alloc, pso);
	if (SUCCEEDED(hr)) {
		CTIL_N(dx12_cmd_state_reset)(cmd_list);
		if (initial_state)
			g_dx12_state.pso = initial_state;
	}
	CTIL_N(dx12_cmd_unlock)();
	CTIL_N(dx12_poll_debug_messages)("CommandList::Reset");
	return (int32_t)hr;
}

void CTIL_N(host_dx12_command_queue_execute_command_lists)(uint64_t queue, uint32_t count, uint64_t cmd_lists)
{
	ID3D12CommandQueue *q = (ID3D12CommandQueue *)(uintptr_t)queue;
	const uint64_t *handles = (const uint64_t *)(uintptr_t)cmd_lists;
	ID3D12CommandList *lists[32];
	uint32_t i;
	if (!q || !handles || count == 0 || count > 32)
		return;
	for (i = 0; i < count; i++)
		lists[i] = (ID3D12CommandList *)(uintptr_t)handles[i];
	ID3D12CommandQueue_ExecuteCommandLists(q, count, lists);
	CTIL_N(dx12_poll_debug_messages)("ExecuteCommandLists");
}

uint64_t CTIL_N(host_dx12_create_fence)(uint64_t device, uint64_t initial_value, uint32_t flags)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	ID3D12Fence *f = NULL;
	HRESULT hr;
	if (!dev)
		return 0;
	hr = ID3D12Device_CreateFence(dev, initial_value, (D3D12_FENCE_FLAGS)flags, &IID_ID3D12Fence, (void **)&f);
	CTIL_N(dx12_poll_debug_messages)("CreateFence");
	return SUCCEEDED(hr) ? (uint64_t)(uintptr_t)f : 0;
}

int32_t CTIL_N(host_dx12_command_queue_signal)(uint64_t queue, uint64_t fence, uint64_t value)
{
	ID3D12CommandQueue *q = (ID3D12CommandQueue *)(uintptr_t)queue;
	ID3D12Fence *f = (ID3D12Fence *)(uintptr_t)fence;
	HRESULT hr;
	if (!q || !f)
		return -1;
	hr = ID3D12CommandQueue_Signal(q, f, value);
	CTIL_N(dx12_poll_debug_messages)("CommandQueue::Signal");
	return (int32_t)hr;
}

int32_t CTIL_N(host_dx12_fence_wait)(uint64_t fence, uint64_t value)
{
	ID3D12Fence *f = (ID3D12Fence *)(uintptr_t)fence;
	HANDLE ev;
	HRESULT hr;
	if (!f)
		return -1;
	if (ID3D12Fence_GetCompletedValue(f) >= value)
		return 0;
	ev = CreateEventA(NULL, FALSE, FALSE, NULL);
	if (!ev)
		return -1;
	hr = ID3D12Fence_SetEventOnCompletion(f, value, ev);
	if (SUCCEEDED(hr))
		WaitForSingleObject(ev, INFINITE);
	CloseHandle(ev);
	CTIL_N(dx12_poll_debug_messages)("Fence::SetEventOnCompletion");
	return SUCCEEDED(hr) ? 0 : (int32_t)hr;
}

uint64_t CTIL_N(host_dx12_fence_get_completed_value)(uint64_t fence)
{
	ID3D12Fence *f = (ID3D12Fence *)(uintptr_t)fence;
	return f ? ID3D12Fence_GetCompletedValue(f) : 0;
}

/* ---- Heaps, resources, descriptor heaps, views ------------------------------------------------- */

uint64_t CTIL_N(host_dx12_create_descriptor_heap)(uint64_t device, uint32_t type, uint32_t num_descriptors,
	uint32_t flags)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	D3D12_DESCRIPTOR_HEAP_DESC hd;
	ID3D12DescriptorHeap *heap = NULL;
	HRESULT hr;
	if (!dev)
		return 0;
	memset(&hd, 0, sizeof hd);
	hd.Type = (D3D12_DESCRIPTOR_HEAP_TYPE)type;
	hd.NumDescriptors = num_descriptors;
	hd.Flags = (D3D12_DESCRIPTOR_HEAP_FLAGS)flags;
	hr = ID3D12Device_CreateDescriptorHeap(dev, &hd, &IID_ID3D12DescriptorHeap, (void **)&heap);
	CTIL_N(dx12_poll_debug_messages)("CreateDescriptorHeap");
	return SUCCEEDED(hr) ? (uint64_t)(uintptr_t)heap : 0;
}

uint32_t CTIL_N(host_dx12_get_descriptor_handle_increment_size)(uint64_t device, uint32_t type)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	if (!dev)
		return 0;
	return (uint32_t)ID3D12Device_GetDescriptorHandleIncrementSize(dev, (D3D12_DESCRIPTOR_HEAP_TYPE)type);
}

uint64_t CTIL_N(host_dx12_descriptor_heap_cpu_start)(uint64_t heap)
{
	ID3D12DescriptorHeap *h = (ID3D12DescriptorHeap *)(uintptr_t)heap;
	D3D12_CPU_DESCRIPTOR_HANDLE cpu;
	if (!h)
		return 0;
	cpu = ID3D12DescriptorHeap_GetCPUDescriptorHandleForHeapStart(h);
	return (uint64_t)cpu.ptr;
}

uint64_t CTIL_N(host_dx12_descriptor_heap_gpu_start)(uint64_t heap)
{
	ID3D12DescriptorHeap *h = (ID3D12DescriptorHeap *)(uintptr_t)heap;
	D3D12_GPU_DESCRIPTOR_HANDLE gpu;
	if (!h)
		return 0;
	gpu = ID3D12DescriptorHeap_GetGPUDescriptorHandleForHeapStart(h);
	return (uint64_t)gpu.ptr;
}

uint64_t CTIL_N(host_dx12_create_heap)(uint64_t device, uint64_t size, uint32_t heap_type, uint32_t flags)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	D3D12_HEAP_DESC hd;
	ID3D12Heap *heap = NULL;
	HRESULT hr;
	if (!dev)
		return 0;
	memset(&hd, 0, sizeof hd);
	hd.SizeInBytes = size;
	hd.Properties.Type = (D3D12_HEAP_TYPE)heap_type;
	hd.Properties.CreationNodeMask = 1;
	hd.Properties.VisibleNodeMask = 1;
	hd.Alignment = D3D12_DEFAULT_RESOURCE_PLACEMENT_ALIGNMENT;
	hd.Flags = (D3D12_HEAP_FLAGS)flags;
	hr = ID3D12Device_CreateHeap(dev, &hd, &IID_ID3D12Heap, (void **)&heap);
	CTIL_N(dx12_poll_debug_messages)("CreateHeap");
	return SUCCEEDED(hr) ? (uint64_t)(uintptr_t)heap : 0;
}

uint64_t CTIL_N(host_dx12_create_committed_buffer)(uint64_t device, uint32_t heap_type, uint64_t size, uint32_t flags,
	uint32_t initial_state)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	D3D12_HEAP_PROPERTIES hp;
	D3D12_RESOURCE_DESC rd;
	ID3D12Resource *res = NULL;
	HRESULT hr;
	if (!dev || size == 0)
		return 0;
	memset(&hp, 0, sizeof hp);
	hp.Type = (D3D12_HEAP_TYPE)heap_type;
	hp.CreationNodeMask = 1;
	hp.VisibleNodeMask = 1;
	memset(&rd, 0, sizeof rd);
	rd.Dimension = D3D12_RESOURCE_DIMENSION_BUFFER;
	rd.Width = size;
	rd.Height = 1;
	rd.DepthOrArraySize = 1;
	rd.MipLevels = 1;
	rd.Format = DXGI_FORMAT_UNKNOWN;
	rd.SampleDesc.Count = 1;
	rd.Layout = D3D12_TEXTURE_LAYOUT_ROW_MAJOR;
	rd.Flags = (D3D12_RESOURCE_FLAGS)flags;
	hr = ID3D12Device_CreateCommittedResource(dev, &hp, D3D12_HEAP_FLAG_NONE, &rd,
						  (D3D12_RESOURCE_STATES)initial_state, NULL, &IID_ID3D12Resource,
						  (void **)&res);
	CTIL_N(dx12_poll_debug_messages)("CreateCommittedResource(Buffer)");
	return SUCCEEDED(hr) ? (uint64_t)(uintptr_t)res : 0;
}

uint64_t CTIL_N(host_dx12_create_committed_texture_2d_shared)(uint64_t device, uint32_t heap_type, uint32_t heap_flags,
	uint32_t width, uint32_t height, uint32_t array_size, uint32_t mip_levels, uint32_t format, uint32_t flags,
	uint32_t initial_state, uint64_t p_clear_value)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	D3D12_HEAP_PROPERTIES hp;
	D3D12_RESOURCE_DESC rd;
	D3D12_CLEAR_VALUE cv;
	const D3D12_CLEAR_VALUE *pcv = NULL;
	ID3D12Resource *res = NULL;
	HRESULT hr;
	if (!dev || width == 0 || height == 0)
		return 0;
	memset(&hp, 0, sizeof hp);
	hp.Type = (D3D12_HEAP_TYPE)heap_type;
	hp.CreationNodeMask = 1;
	hp.VisibleNodeMask = 1;
	memset(&rd, 0, sizeof rd);
	rd.Dimension = D3D12_RESOURCE_DIMENSION_TEXTURE2D;
	rd.Width = width;
	rd.Height = height;
	rd.DepthOrArraySize = (UINT16)(array_size ? array_size : 1);
	rd.MipLevels = (UINT16)(mip_levels ? mip_levels : 1);
	rd.Format = (DXGI_FORMAT)format;
	rd.SampleDesc.Count = 1;
	rd.Layout = D3D12_TEXTURE_LAYOUT_UNKNOWN;
	rd.Flags = (D3D12_RESOURCE_FLAGS)flags;
	if (p_clear_value) {
		const Dx12ClearValue *in_cv = (const Dx12ClearValue *)(uintptr_t)p_clear_value;
		memset(&cv, 0, sizeof cv);
		cv.Format = (DXGI_FORMAT)in_cv->format;
		if (in_cv->is_depth) {
			cv.DepthStencil.Depth = in_cv->depth;
			cv.DepthStencil.Stencil = in_cv->stencil;
		} else {
			memcpy(cv.Color, in_cv->color, sizeof cv.Color);
		}
		pcv = &cv;
	}
	hr = ID3D12Device_CreateCommittedResource(dev, &hp, (D3D12_HEAP_FLAGS)heap_flags, &rd,
						  (D3D12_RESOURCE_STATES)initial_state, pcv, &IID_ID3D12Resource,
						  (void **)&res);
	CTIL_N(dx12_poll_debug_messages)("CreateCommittedResource(Texture2DShared)");
	return SUCCEEDED(hr) ? (uint64_t)(uintptr_t)res : 0;
}

uint64_t CTIL_N(host_dx12_create_committed_texture_2d)(uint64_t device, uint32_t heap_type, uint32_t width,
	uint32_t height, uint32_t array_size, uint32_t mip_levels, uint32_t format, uint32_t flags,
	uint32_t initial_state, uint64_t p_clear_value)
{
	return CTIL_N(host_dx12_create_committed_texture_2d_shared)(device, heap_type, D3D12_HEAP_FLAG_NONE, width,
								    height, array_size, mip_levels, format, flags,
								    initial_state, p_clear_value);
}

uint64_t CTIL_N(host_dx12_create_shared_handle)(uint64_t device, uint64_t object, uint32_t access)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	ID3D12DeviceChild *child = (ID3D12DeviceChild *)(uintptr_t)object;
	HANDLE h = NULL;
	HRESULT hr;
	if (!dev || !child)
		return 0;
	hr = ID3D12Device_CreateSharedHandle(dev, child, NULL, access ? (DWORD)access : (DWORD)GENERIC_ALL, NULL, &h);
	CTIL_N(dx12_poll_debug_messages)("CreateSharedHandle");
	return SUCCEEDED(hr) ? (uint64_t)(uintptr_t)h : 0;
}

uint64_t CTIL_N(host_dx12_open_shared_handle)(uint64_t device, uint64_t nt_handle, uint32_t kind)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	const IID *iid = &IID_ID3D12Resource;
	void *obj = NULL;
	HRESULT hr;
	if (!dev || !nt_handle)
		return 0;
	if (kind == DX12_SHARED_KIND_HEAP)
		iid = &IID_ID3D12Heap;
	else if (kind == DX12_SHARED_KIND_FENCE)
		iid = &IID_ID3D12Fence;
	hr = ID3D12Device_OpenSharedHandle(dev, (HANDLE)(uintptr_t)nt_handle, iid, &obj);
	CTIL_N(dx12_poll_debug_messages)("OpenSharedHandle");
	return SUCCEEDED(hr) ? (uint64_t)(uintptr_t)obj : 0;
}

int32_t CTIL_N(host_dx12_close_shared_handle)(uint64_t nt_handle)
{
	if (!nt_handle)
		return -1;
	return CloseHandle((HANDLE)(uintptr_t)nt_handle) ? 0 : -1;
}

uint64_t CTIL_N(host_dx12_resource_gpu_virtual_address)(uint64_t resource)
{
	ID3D12Resource *res = (ID3D12Resource *)(uintptr_t)resource;
	return res ? (uint64_t)ID3D12Resource_GetGPUVirtualAddress(res) : 0;
}

uint64_t CTIL_N(host_dx12_resource_map)(uint64_t resource, uint32_t subresource)
{
	ID3D12Resource *res = (ID3D12Resource *)(uintptr_t)resource;
	void *ptr = NULL;
	HRESULT hr;
	if (!res)
		return 0;
	hr = ID3D12Resource_Map(res, subresource, NULL, &ptr);
	CTIL_N(dx12_poll_debug_messages)("Resource::Map");
	return SUCCEEDED(hr) ? (uint64_t)(uintptr_t)ptr : 0;
}

void CTIL_N(host_dx12_resource_unmap)(uint64_t resource, uint32_t subresource)
{
	ID3D12Resource *res = (ID3D12Resource *)(uintptr_t)resource;
	if (res)
		ID3D12Resource_Unmap(res, subresource, NULL);
}

void CTIL_N(host_dx12_create_render_target_view)(uint64_t device, uint64_t resource, uint64_t p_desc,
	uint64_t cpu_handle)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	ID3D12Resource *res = (ID3D12Resource *)(uintptr_t)resource;
	D3D12_CPU_DESCRIPTOR_HANDLE h;
	if (!dev)
		return;
	h.ptr = (SIZE_T)cpu_handle;
	ID3D12Device_CreateRenderTargetView(dev, res, (const D3D12_RENDER_TARGET_VIEW_DESC *)(uintptr_t)p_desc, h);
	CTIL_N(dx12_poll_debug_messages)("CreateRenderTargetView");
}

void CTIL_N(host_dx12_create_depth_stencil_view)(uint64_t device, uint64_t resource, uint64_t p_desc,
	uint64_t cpu_handle)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	ID3D12Resource *res = (ID3D12Resource *)(uintptr_t)resource;
	D3D12_CPU_DESCRIPTOR_HANDLE h;
	if (!dev)
		return;
	h.ptr = (SIZE_T)cpu_handle;
	ID3D12Device_CreateDepthStencilView(dev, res, (const D3D12_DEPTH_STENCIL_VIEW_DESC *)(uintptr_t)p_desc, h);
	CTIL_N(dx12_poll_debug_messages)("CreateDepthStencilView");
}

void CTIL_N(host_dx12_create_shader_resource_view)(uint64_t device, uint64_t resource, uint64_t p_desc,
	uint64_t cpu_handle)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	ID3D12Resource *res = (ID3D12Resource *)(uintptr_t)resource;
	D3D12_CPU_DESCRIPTOR_HANDLE h;
	if (!dev)
		return;
	h.ptr = (SIZE_T)cpu_handle;
	ID3D12Device_CreateShaderResourceView(dev, res, (const D3D12_SHADER_RESOURCE_VIEW_DESC *)(uintptr_t)p_desc, h);
	CTIL_N(dx12_poll_debug_messages)("CreateShaderResourceView");
}

void CTIL_N(host_dx12_create_constant_buffer_view)(uint64_t device, uint64_t gpu_va, uint32_t size,
	uint64_t cpu_handle)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	D3D12_CONSTANT_BUFFER_VIEW_DESC cbv;
	D3D12_CPU_DESCRIPTOR_HANDLE h;
	if (!dev)
		return;
	cbv.BufferLocation = gpu_va;
	cbv.SizeInBytes = (size + 255u) & ~255u;
	h.ptr = (SIZE_T)cpu_handle;
	ID3D12Device_CreateConstantBufferView(dev, &cbv, h);
	CTIL_N(dx12_poll_debug_messages)("CreateConstantBufferView");
}

void CTIL_N(host_dx12_create_unordered_access_view)(uint64_t device, uint64_t resource, uint64_t p_desc,
	uint64_t cpu_handle)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	ID3D12Resource *res = (ID3D12Resource *)(uintptr_t)resource;
	D3D12_CPU_DESCRIPTOR_HANDLE h;
	if (!dev)
		return;
	h.ptr = (SIZE_T)cpu_handle;
	ID3D12Device_CreateUnorderedAccessView(dev, res, NULL,
					       (const D3D12_UNORDERED_ACCESS_VIEW_DESC *)(uintptr_t)p_desc, h);
	CTIL_N(dx12_poll_debug_messages)("CreateUnorderedAccessView");
}

void CTIL_N(host_dx12_create_sampler)(uint64_t device, uint64_t p_desc, uint64_t cpu_handle)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	const Dx12SamplerDesc *in_sd = (const Dx12SamplerDesc *)(uintptr_t)p_desc;
	D3D12_SAMPLER_DESC sd;
	D3D12_CPU_DESCRIPTOR_HANDLE h;
	if (!dev || !in_sd)
		return;
	memset(&sd, 0, sizeof sd);
	sd.Filter = (D3D12_FILTER)in_sd->filter;
	sd.AddressU = in_sd->address_u ? (D3D12_TEXTURE_ADDRESS_MODE)in_sd->address_u : D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
	sd.AddressV = in_sd->address_v ? (D3D12_TEXTURE_ADDRESS_MODE)in_sd->address_v : D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
	sd.AddressW = in_sd->address_w ? (D3D12_TEXTURE_ADDRESS_MODE)in_sd->address_w : D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
	sd.MipLODBias = in_sd->mip_lod_bias;
	sd.MaxAnisotropy = in_sd->max_anisotropy ? in_sd->max_anisotropy : 1u;
	sd.ComparisonFunc =
		in_sd->comparison_func ? (D3D12_COMPARISON_FUNC)in_sd->comparison_func : D3D12_COMPARISON_FUNC_NEVER;
	memcpy(sd.BorderColor, in_sd->border_color, sizeof sd.BorderColor);
	sd.MinLOD = in_sd->min_lod;
	sd.MaxLOD = in_sd->max_lod > 0.0f ? in_sd->max_lod : D3D12_FLOAT32_MAX;
	h.ptr = (SIZE_T)cpu_handle;
	ID3D12Device_CreateSampler(dev, &sd, h);
	CTIL_N(dx12_poll_debug_messages)("CreateSampler");
}

/* ---- Root signatures & pipeline states --------------------------------------------------------- */

uint64_t CTIL_N(host_dx12_create_root_signature_blob)(uint64_t device, uint64_t blob, uint64_t blob_bytes)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	ID3D12RootSignature *rs = NULL;
	HRESULT hr;
	if (!dev || !blob || blob_bytes == 0)
		return 0;
	hr = ID3D12Device_CreateRootSignature(dev, 0, (const void *)(uintptr_t)blob, (SIZE_T)blob_bytes,
					      &IID_ID3D12RootSignature, (void **)&rs);
	CTIL_N(dx12_poll_debug_messages)("CreateRootSignature");
	return SUCCEEDED(hr) ? (uint64_t)(uintptr_t)rs : 0;
}

uint64_t CTIL_N(host_dx12_create_root_signature)(uint64_t device, uint64_t p_desc)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	const Dx12RootSignatureDesc *in_rs = (const Dx12RootSignatureDesc *)(uintptr_t)p_desc;
	D3D12_STATIC_SAMPLER_DESC samplers[16];
	ID3DBlob *sig_blob = NULL;
	ID3DBlob *err_blob = NULL;
	ID3D12RootSignature *rs = NULL;
	uint32_t i, j, r_used = 0;
	int use_rs11;
	HRESULT hr;

	if (!dev || !in_rs || in_rs->num_parameters > 64 || in_rs->num_static_samplers > 16)
		return 0;
	memset(samplers, 0, sizeof samplers);

	for (i = 0; i < in_rs->num_static_samplers; i++) {
		const Dx12StaticSamplerDesc *src = &in_rs->static_samplers[i];
		D3D12_STATIC_SAMPLER_DESC *dst = &samplers[i];
		dst->Filter = (D3D12_FILTER)src->filter;
		dst->AddressU =
			src->address_u ? (D3D12_TEXTURE_ADDRESS_MODE)src->address_u : D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
		dst->AddressV =
			src->address_v ? (D3D12_TEXTURE_ADDRESS_MODE)src->address_v : D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
		dst->AddressW =
			src->address_w ? (D3D12_TEXTURE_ADDRESS_MODE)src->address_w : D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
		dst->MipLODBias = src->mip_lod_bias;
		dst->MaxAnisotropy = src->max_anisotropy ? src->max_anisotropy : 1u;
		dst->ComparisonFunc =
			src->comparison_func ? (D3D12_COMPARISON_FUNC)src->comparison_func : D3D12_COMPARISON_FUNC_NEVER;
		dst->BorderColor = (D3D12_STATIC_BORDER_COLOR)src->border_color;
		dst->MinLOD = src->min_lod;
		dst->MaxLOD = src->max_lod > 0.0f ? src->max_lod : D3D12_FLOAT32_MAX;
		dst->ShaderRegister = src->shader_register;
		dst->RegisterSpace = src->register_space;
		dst->ShaderVisibility = (D3D12_SHADER_VISIBILITY)src->shader_visibility;
	}

	use_rs11 = (CTIL_N(host_dx12_on)(dx12_cap_hash("root-signature-1-1")) != 0u);
	if (use_rs11) {
		D3D12_ROOT_PARAMETER1 params1[64];
		D3D12_DESCRIPTOR_RANGE1 ranges1[64];
		D3D12_VERSIONED_ROOT_SIGNATURE_DESC vrs_desc;
		memset(params1, 0, sizeof params1);
		memset(ranges1, 0, sizeof ranges1);
		for (i = 0; i < in_rs->num_parameters; i++) {
			const Dx12RootParamDesc *src = &in_rs->parameters[i];
			D3D12_ROOT_PARAMETER1 *dst = &params1[i];
			dst->ParameterType = (D3D12_ROOT_PARAMETER_TYPE)src->parameter_type;
			dst->ShaderVisibility = (D3D12_SHADER_VISIBILITY)src->shader_visibility;
			if (src->parameter_type == DX12_ROOT_PARAMETER_TYPE_DESCRIPTOR_TABLE) {
				if (r_used + src->num_ranges > 64)
					return 0;
				dst->DescriptorTable.NumDescriptorRanges = src->num_ranges;
				dst->DescriptorTable.pDescriptorRanges = &ranges1[r_used];
				for (j = 0; j < src->num_ranges; j++) {
					D3D12_DESCRIPTOR_RANGE_TYPE rtype =
						(D3D12_DESCRIPTOR_RANGE_TYPE)src->ranges[j].range_type;
					ranges1[r_used].RangeType = rtype;
					ranges1[r_used].NumDescriptors = src->ranges[j].num_descriptors;
					ranges1[r_used].BaseShaderRegister = src->ranges[j].base_shader_register;
					ranges1[r_used].RegisterSpace = src->ranges[j].register_space;
					if (rtype == D3D12_DESCRIPTOR_RANGE_TYPE_SAMPLER) {
						ranges1[r_used].Flags = D3D12_DESCRIPTOR_RANGE_FLAG_DESCRIPTORS_VOLATILE;
					} else {
						ranges1[r_used].Flags =
							D3D12_DESCRIPTOR_RANGE_FLAG_DATA_VOLATILE |
							D3D12_DESCRIPTOR_RANGE_FLAG_DESCRIPTORS_VOLATILE;
					}
					ranges1[r_used].OffsetInDescriptorsFromTableStart =
						src->ranges[j].offset_from_table_start;
					r_used++;
				}
			} else if (src->parameter_type == DX12_ROOT_PARAMETER_TYPE_32BIT_CONSTANTS) {
				dst->Constants.ShaderRegister = src->shader_register;
				dst->Constants.RegisterSpace = src->register_space;
				dst->Constants.Num32BitValues = src->num_32bit_values;
			} else {
				dst->Descriptor.ShaderRegister = src->shader_register;
				dst->Descriptor.RegisterSpace = src->register_space;
				dst->Descriptor.Flags = D3D12_ROOT_DESCRIPTOR_FLAG_DATA_VOLATILE;
			}
		}
		memset(&vrs_desc, 0, sizeof vrs_desc);
		vrs_desc.Version = D3D_ROOT_SIGNATURE_VERSION_1_1;
		vrs_desc.Desc_1_1.NumParameters = in_rs->num_parameters;
		vrs_desc.Desc_1_1.pParameters = in_rs->num_parameters ? params1 : NULL;
		vrs_desc.Desc_1_1.NumStaticSamplers = in_rs->num_static_samplers;
		vrs_desc.Desc_1_1.pStaticSamplers = in_rs->num_static_samplers ? samplers : NULL;
		vrs_desc.Desc_1_1.Flags = (D3D12_ROOT_SIGNATURE_FLAGS)in_rs->flags;

		hr = D3D12SerializeVersionedRootSignature(&vrs_desc, &sig_blob, &err_blob);
	} else {
		D3D12_ROOT_PARAMETER params[64];
		D3D12_DESCRIPTOR_RANGE ranges[64];
		D3D12_ROOT_SIGNATURE_DESC rs_desc;
		memset(params, 0, sizeof params);
		memset(ranges, 0, sizeof ranges);
		for (i = 0; i < in_rs->num_parameters; i++) {
			const Dx12RootParamDesc *src = &in_rs->parameters[i];
			D3D12_ROOT_PARAMETER *dst = &params[i];
			dst->ParameterType = (D3D12_ROOT_PARAMETER_TYPE)src->parameter_type;
			dst->ShaderVisibility = (D3D12_SHADER_VISIBILITY)src->shader_visibility;
			if (src->parameter_type == DX12_ROOT_PARAMETER_TYPE_DESCRIPTOR_TABLE) {
				if (r_used + src->num_ranges > 64)
					return 0;
				dst->DescriptorTable.NumDescriptorRanges = src->num_ranges;
				dst->DescriptorTable.pDescriptorRanges = &ranges[r_used];
				for (j = 0; j < src->num_ranges; j++) {
					ranges[r_used].RangeType = (D3D12_DESCRIPTOR_RANGE_TYPE)src->ranges[j].range_type;
					ranges[r_used].NumDescriptors = src->ranges[j].num_descriptors;
					ranges[r_used].BaseShaderRegister = src->ranges[j].base_shader_register;
					ranges[r_used].RegisterSpace = src->ranges[j].register_space;
					ranges[r_used].OffsetInDescriptorsFromTableStart =
						src->ranges[j].offset_from_table_start;
					r_used++;
				}
			} else if (src->parameter_type == DX12_ROOT_PARAMETER_TYPE_32BIT_CONSTANTS) {
				dst->Constants.ShaderRegister = src->shader_register;
				dst->Constants.RegisterSpace = src->register_space;
				dst->Constants.Num32BitValues = src->num_32bit_values;
			} else {
				dst->Descriptor.ShaderRegister = src->shader_register;
				dst->Descriptor.RegisterSpace = src->register_space;
			}
		}
		memset(&rs_desc, 0, sizeof rs_desc);
		rs_desc.NumParameters = in_rs->num_parameters;
		rs_desc.pParameters = in_rs->num_parameters ? params : NULL;
		rs_desc.NumStaticSamplers = in_rs->num_static_samplers;
		rs_desc.pStaticSamplers = in_rs->num_static_samplers ? samplers : NULL;
		rs_desc.Flags = (D3D12_ROOT_SIGNATURE_FLAGS)in_rs->flags;

		hr = D3D12SerializeRootSignature(&rs_desc, D3D_ROOT_SIGNATURE_VERSION_1_0, &sig_blob, &err_blob);
	}
	if (FAILED(hr) || !sig_blob) {
		fprintf(stderr, CTIL_NAME ": %s failed (0x%08lX): %s\n",
			use_rs11 ? "D3D12SerializeVersionedRootSignature" : "D3D12SerializeRootSignature",
			(unsigned long)hr,
			err_blob ? (const char *)ID3D10Blob_GetBufferPointer(err_blob) : "(no message)");
		if (err_blob)
			ID3D10Blob_Release(err_blob);
		if (sig_blob)
			ID3D10Blob_Release(sig_blob);
		return 0;
	}
	if (err_blob)
		ID3D10Blob_Release(err_blob);

	hr = ID3D12Device_CreateRootSignature(dev, 0, ID3D10Blob_GetBufferPointer(sig_blob),
					      ID3D10Blob_GetBufferSize(sig_blob), &IID_ID3D12RootSignature,
					      (void **)&rs);
	ID3D10Blob_Release(sig_blob);
	CTIL_N(dx12_poll_debug_messages)("CreateRootSignature");
	return SUCCEEDED(hr) ? (uint64_t)(uintptr_t)rs : 0;
}

static uint64_t dx12_fnv1a(uint64_t h, const void *data, size_t n)
{
	const uint8_t *p = (const uint8_t *)data;
	size_t i;
	for (i = 0; i < n; i++)
		h = (h ^ (uint64_t)p[i]) * 0x100000001B3ull;
	return h;
}

static uint64_t dx12_pso_key_from_desc(const D3D12_GRAPHICS_PIPELINE_STATE_DESC *d, uint32_t stream_flags,
	wchar_t out[24])
{
	uint64_t h = 0xCBF29CE484222325ull;
	uint32_t i;
	char buf[24];
	int len;
	h = dx12_fnv1a(h, &stream_flags, sizeof stream_flags);
	h = dx12_fnv1a(h, &d->BlendState, sizeof d->BlendState);
	h = dx12_fnv1a(h, &d->SampleMask, sizeof d->SampleMask);
	h = dx12_fnv1a(h, &d->RasterizerState, sizeof d->RasterizerState);
	h = dx12_fnv1a(h, &d->DepthStencilState, sizeof d->DepthStencilState);
	h = dx12_fnv1a(h, &d->PrimitiveTopologyType, sizeof d->PrimitiveTopologyType);
	h = dx12_fnv1a(h, &d->IBStripCutValue, sizeof d->IBStripCutValue);
	h = dx12_fnv1a(h, &d->Flags, sizeof d->Flags);
	h = dx12_fnv1a(h, &d->NumRenderTargets, sizeof d->NumRenderTargets);
	h = dx12_fnv1a(h, d->RTVFormats, sizeof d->RTVFormats);
	h = dx12_fnv1a(h, &d->DSVFormat, sizeof d->DSVFormat);
	h = dx12_fnv1a(h, &d->SampleDesc, sizeof d->SampleDesc);
	h = dx12_fnv1a(h, &d->InputLayout.NumElements, sizeof d->InputLayout.NumElements);
	for (i = 0; i < d->InputLayout.NumElements; i++) {
		const D3D12_INPUT_ELEMENT_DESC *el = &d->InputLayout.pInputElementDescs[i];
		if (el->SemanticName)
			h = dx12_fnv1a(h, el->SemanticName, strlen(el->SemanticName) + 1);
		h = dx12_fnv1a(h, &el->SemanticIndex, sizeof el->SemanticIndex);
		h = dx12_fnv1a(h, &el->Format, sizeof el->Format);
		h = dx12_fnv1a(h, &el->InputSlot, sizeof el->InputSlot);
		h = dx12_fnv1a(h, &el->AlignedByteOffset, sizeof el->AlignedByteOffset);
		h = dx12_fnv1a(h, &el->InputSlotClass, sizeof el->InputSlotClass);
		h = dx12_fnv1a(h, &el->InstanceDataStepRate, sizeof el->InstanceDataStepRate);
	}
	h = dx12_fnv1a(h, &d->VS.BytecodeLength, sizeof d->VS.BytecodeLength);
	if (d->VS.pShaderBytecode && d->VS.BytecodeLength > 0)
		h = dx12_fnv1a(h, d->VS.pShaderBytecode, (size_t)d->VS.BytecodeLength);
	h = dx12_fnv1a(h, &d->PS.BytecodeLength, sizeof d->PS.BytecodeLength);
	if (d->PS.pShaderBytecode && d->PS.BytecodeLength > 0)
		h = dx12_fnv1a(h, d->PS.pShaderBytecode, (size_t)d->PS.BytecodeLength);
	h = dx12_fnv1a(h, &d->HS.BytecodeLength, sizeof d->HS.BytecodeLength);
	if (d->HS.pShaderBytecode && d->HS.BytecodeLength > 0)
		h = dx12_fnv1a(h, d->HS.pShaderBytecode, (size_t)d->HS.BytecodeLength);
	h = dx12_fnv1a(h, &d->DS.BytecodeLength, sizeof d->DS.BytecodeLength);
	if (d->DS.pShaderBytecode && d->DS.BytecodeLength > 0)
		h = dx12_fnv1a(h, d->DS.pShaderBytecode, (size_t)d->DS.BytecodeLength);
	h = dx12_fnv1a(h, &d->GS.BytecodeLength, sizeof d->GS.BytecodeLength);
	if (d->GS.pShaderBytecode && d->GS.BytecodeLength > 0)
		h = dx12_fnv1a(h, d->GS.pShaderBytecode, (size_t)d->GS.BytecodeLength);
	if (out) {
		len = snprintf(buf, sizeof buf, "g%016llx", (unsigned long long)h);
		if (len < 0)
			len = 0;
		if (len > 23)
			len = 23;
		for (i = 0; i < (uint32_t)len; i++)
			out[i] = (wchar_t)(unsigned char)buf[i];
		out[len] = L'\0';
	}
	return h ? h : 1ull;
}

static uint32_t dx12_read_u32_le(const uint8_t *p)
{
	return (uint32_t)p[0] | ((uint32_t)p[1] << 8) | ((uint32_t)p[2] << 16) | ((uint32_t)p[3] << 24);
}

static int dx12_ascii_ieq(const char *a, const char *b)
{
	if (!a || !b)
		return 0;
	for (;;) {
		char ca = ctil_to_lower(*a++);
		char cb = ctil_to_lower(*b++);
		if (ca != cb)
			return 0;
		if (ca == 0)
			return 1;
	}
}

uint32_t CTIL_N(dx12_trim_rtv_formats)(const uint32_t *src, uint32_t count, DXGI_FORMAT dst[8])
{
	uint32_t i, n = count < 8u ? count : 8u, active = 0u;
	for (i = 0; i < 8u; i++)
		dst[i] = DXGI_FORMAT_UNKNOWN;
	if (!src)
		return 0u;
	for (i = 0; i < n; i++) {
		dst[i] = (DXGI_FORMAT)src[i];
		if (dst[i] != DXGI_FORMAT_UNKNOWN)
			active = i + 1u;
	}
	return active;
}

uint32_t CTIL_N(dx12_complete_input_layout)(const void *vs_bc, uint64_t vs_sz,
	D3D12_INPUT_ELEMENT_DESC elems[32], uint32_t num_elems, char names[32][32])
{
	const uint8_t *b = (const uint8_t *)vs_bc;
	uint32_t chunk_count, ci;
	if (!b || vs_sz < 32u || memcmp(b, "DXBC", 4) != 0)
		return num_elems;
	chunk_count = dx12_read_u32_le(b + 28u);
	if (chunk_count > 64u || 32u + (uint64_t)chunk_count * 4u > vs_sz)
		return num_elems;
	for (ci = 0; ci < chunk_count; ci++) {
		uint32_t off = dx12_read_u32_le(b + 32u + (size_t)ci * 4u);
		uint32_t csz, elem_count, rec_sz, k;
		const uint8_t *data;
		int is_isg1;
		if ((uint64_t)off + 8u > vs_sz)
			continue;
		is_isg1 = (memcmp(b + off, "ISG1", 4) == 0);
		if (!is_isg1 && memcmp(b + off, "ISGN", 4) != 0)
			continue;
		csz = dx12_read_u32_le(b + off + 4u);
		if (csz < 8u || (uint64_t)off + 8u + (uint64_t)csz > vs_sz)
			continue;
		data = b + off + 8u;
		elem_count = dx12_read_u32_le(data);
		rec_sz = is_isg1 ? 32u : 24u;
		if (elem_count > 64u || 8u + (uint64_t)elem_count * rec_sz > csz)
			continue;
		for (k = 0; k < elem_count && num_elems < 32u; k++) {
			const uint8_t *rec = data + 8u + (size_t)k * rec_sz;
			uint32_t name_off = dx12_read_u32_le(rec + (is_isg1 ? 4u : 0u));
			uint32_t sem_idx = dx12_read_u32_le(rec + (is_isg1 ? 8u : 4u));
			uint32_t sysval = dx12_read_u32_le(rec + (is_isg1 ? 12u : 8u));
			uint32_t comp_ty = dx12_read_u32_le(rec + (is_isg1 ? 16u : 12u));
			char sem_buf[32];
			uint32_t nlen = 0, ei;
			int found = 0;
			if (sysval != 0u || name_off >= csz)
				continue;
			while (name_off + nlen < csz && nlen < 31u && data[name_off + nlen] != 0) {
				sem_buf[nlen] = (char)data[name_off + nlen];
				nlen++;
			}
			sem_buf[nlen] = 0;
			if (nlen == 0u)
				continue;
			for (ei = 0; ei < num_elems; ei++) {
				if (elems[ei].SemanticIndex == sem_idx &&
				    dx12_ascii_ieq(elems[ei].SemanticName, sem_buf)) {
					found = 1;
					break;
				}
			}
			if (found)
				continue;
			memcpy(names[num_elems], sem_buf, (size_t)nlen + 1u);
			elems[num_elems].SemanticName = names[num_elems];
			elems[num_elems].SemanticIndex = sem_idx;
			elems[num_elems].Format =
				(comp_ty == 1u) ? DXGI_FORMAT_R32G32B32A32_UINT
						: ((comp_ty == 2u) ? DXGI_FORMAT_R32G32B32A32_SINT
								   : DXGI_FORMAT_R32G32B32A32_FLOAT);
			elems[num_elems].InputSlot = 0u;
			elems[num_elems].AlignedByteOffset = 0u;
			elems[num_elems].InputSlotClass = D3D12_INPUT_CLASSIFICATION_PER_VERTEX_DATA;
			elems[num_elems].InstanceDataStepRate = 0u;
			num_elems++;
		}
		break;
	}
	return num_elems;
}

/* Pure C99 D3D12_PIPELINE_STATE_STREAM_DESC builder.
 * Each subobject begins on a sizeof(void*)-aligned boundary with its 4-byte
 * D3D12_PIPELINE_STATE_SUBOBJECT_TYPE tag followed by the payload aligned to
 * its natural ABI alignment (4 bytes for plain structs/enums, sizeof(void*)
 * for pointer-containing structs such as ID3D12RootSignature*, SHADER_BYTECODE,
 * and INPUT_LAYOUT_DESC). Ready to append GS/MS/AS/RASTERIZER2/DEPTH_STENCIL2. */
struct dx12_pso_stream_buf {
	uint64_t words[256];
	size_t size;
};

static int dx12_pso_stream_push(struct dx12_pso_stream_buf *s, uint32_t subobj_type, const void *payload,
	size_t payload_size, size_t payload_align)
{
	uint8_t *base = (uint8_t *)s->words;
	size_t off = (s->size + (sizeof(void *) - 1u)) & ~(sizeof(void *) - 1u);
	size_t val_off;
	size_t end;
	if (payload_align < sizeof(uint32_t))
		payload_align = sizeof(uint32_t);
	val_off = (off + sizeof(uint32_t) + (payload_align - 1u)) & ~(payload_align - 1u);
	end = (val_off + payload_size + (sizeof(void *) - 1u)) & ~(sizeof(void *) - 1u);
	if (end > sizeof s->words)
		return -1;
	memset(base + s->size, 0, end - s->size);
	memcpy(base + off, &subobj_type, sizeof(uint32_t));
	memcpy(base + val_off, payload, payload_size);
	s->size = end;
	return 0;
}

static int dx12_build_gfx_pso_stream(struct dx12_pso_stream_buf *s, const D3D12_GRAPHICS_PIPELINE_STATE_DESC *d,
	BOOL depth_bounds_enable, D3D12_PIPELINE_STATE_STREAM_DESC *out_desc)
{
	D3D12_DEPTH_STENCIL_DESC1 ds1;
	struct D3D12_RT_FORMAT_ARRAY rt_fmts;
	uint32_t i;

	memset(s, 0, sizeof *s);
	memset(&ds1, 0, sizeof ds1);
	ds1.DepthEnable = d->DepthStencilState.DepthEnable;
	ds1.DepthWriteMask = d->DepthStencilState.DepthWriteMask;
	ds1.DepthFunc = d->DepthStencilState.DepthFunc;
	ds1.StencilEnable = d->DepthStencilState.StencilEnable;
	ds1.StencilReadMask = d->DepthStencilState.StencilReadMask;
	ds1.StencilWriteMask = d->DepthStencilState.StencilWriteMask;
	ds1.FrontFace = d->DepthStencilState.FrontFace;
	ds1.BackFace = d->DepthStencilState.BackFace;
	ds1.DepthBoundsTestEnable = depth_bounds_enable;

	memset(&rt_fmts, 0, sizeof rt_fmts);
	rt_fmts.NumRenderTargets = d->NumRenderTargets;
	for (i = 0; i < 8u; i++)
		rt_fmts.RTFormats[i] = d->RTVFormats[i];

	if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_ROOT_SIGNATURE, &d->pRootSignature,
				 sizeof d->pRootSignature, sizeof(void *)) != 0)
		return -1;
	if (d->VS.pShaderBytecode && d->VS.BytecodeLength > 0) {
		if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_VS, &d->VS, sizeof d->VS,
					 sizeof(void *)) != 0)
			return -1;
	}
	if (d->PS.pShaderBytecode && d->PS.BytecodeLength > 0) {
		if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_PS, &d->PS, sizeof d->PS,
					 sizeof(void *)) != 0)
			return -1;
	}
	if (d->HS.pShaderBytecode && d->HS.BytecodeLength > 0) {
		if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_HS, &d->HS, sizeof d->HS,
					 sizeof(void *)) != 0)
			return -1;
	}
	if (d->DS.pShaderBytecode && d->DS.BytecodeLength > 0) {
		if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_DS, &d->DS, sizeof d->DS,
					 sizeof(void *)) != 0)
			return -1;
	}
	if (d->GS.pShaderBytecode && d->GS.BytecodeLength > 0) {
		if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_GS, &d->GS, sizeof d->GS,
					 sizeof(void *)) != 0)
			return -1;
	}
	if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_BLEND, &d->BlendState, sizeof d->BlendState,
				 sizeof(uint32_t)) != 0)
		return -1;
	if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_SAMPLE_MASK, &d->SampleMask,
				 sizeof d->SampleMask, sizeof(uint32_t)) != 0)
		return -1;
	if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_RASTERIZER, &d->RasterizerState,
				 sizeof d->RasterizerState, sizeof(uint32_t)) != 0)
		return -1;
	if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_DEPTH_STENCIL1, &ds1, sizeof ds1,
				 sizeof(uint32_t)) != 0)
		return -1;
	if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_INPUT_LAYOUT, &d->InputLayout,
				 sizeof d->InputLayout, sizeof(void *)) != 0)
		return -1;
	if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_IB_STRIP_CUT_VALUE, &d->IBStripCutValue,
				 sizeof d->IBStripCutValue, sizeof(uint32_t)) != 0)
		return -1;
	if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_PRIMITIVE_TOPOLOGY, &d->PrimitiveTopologyType,
				 sizeof d->PrimitiveTopologyType, sizeof(uint32_t)) != 0)
		return -1;
	if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_RENDER_TARGET_FORMATS, &rt_fmts,
				 sizeof rt_fmts, sizeof(uint32_t)) != 0)
		return -1;
	if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_DEPTH_STENCIL_FORMAT, &d->DSVFormat,
				 sizeof d->DSVFormat, sizeof(uint32_t)) != 0)
		return -1;
	if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_SAMPLE_DESC, &d->SampleDesc,
				 sizeof d->SampleDesc, sizeof(uint32_t)) != 0)
		return -1;
	if (dx12_pso_stream_push(s, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_FLAGS, &d->Flags, sizeof d->Flags,
				 sizeof(uint32_t)) != 0)
		return -1;

	out_desc->SizeInBytes = (SIZE_T)s->size;
	out_desc->pPipelineStateSubobjectStream = s->words;
	return 0;
}

struct dx12_gfx_pso_async_job {
	ID3D12Device *dev;
	ID3D12Device2 *dev2;
	ID3D12PipelineLibrary *lib;
	D3D12_GRAPHICS_PIPELINE_STATE_DESC desc;
	D3D12_INPUT_ELEMENT_DESC elems[32];
	char sem_names[32][64];
	D3D12_SO_DECLARATION_ENTRY *so_decls;
	char **so_names;
	uint32_t so_count;
	UINT *so_strides;
	void *vs_bc;
	void *ps_bc;
	void *hs_bc;
	void *ds_bc;
	void *gs_bc;
	wchar_t pso_key[24];
	BOOL depth_bounds_en;
	int use_stream;
	int has_lib;
};

static void dx12_gfx_pso_async_cleanup(void *arg)
{
	struct dx12_gfx_pso_async_job *j = (struct dx12_gfx_pso_async_job *)arg;
	uint32_t i;
	if (!j)
		return;
	if (j->desc.pRootSignature)
		IUnknown_Release((IUnknown *)j->desc.pRootSignature);
	if (j->lib)
		IUnknown_Release((IUnknown *)j->lib);
	if (j->dev2)
		ID3D12Device2_Release(j->dev2);
	if (j->dev)
		IUnknown_Release((IUnknown *)j->dev);
	if (j->so_names) {
		for (i = 0u; i < j->so_count; i++)
			free(j->so_names[i]);
		free(j->so_names);
	}
	free(j->so_decls);
	free(j->so_strides);
	free(j->vs_bc);
	free(j->ps_bc);
	free(j->hs_bc);
	free(j->ds_bc);
	free(j->gs_bc);
	free(j);
}

static void dx12_gfx_pso_drop_handle(void *ctx, uint64_t handle)
{
	(void)ctx;
	if (handle > 1u)
		IUnknown_Release((IUnknown *)(uintptr_t)handle);
}

static void *dx12_dup_buf(const void *src, size_t n)
{
	void *p;
	if (!src || n == 0u)
		return NULL;
	p = malloc(n);
	if (p)
		memcpy(p, src, n);
	return p;
}

static struct dx12_gfx_pso_async_job *dx12_gfx_pso_clone_async(ID3D12Device *dev, ID3D12Device2 *dev2,
	ID3D12PipelineLibrary *lib, const D3D12_GRAPHICS_PIPELINE_STATE_DESC *src,
	const wchar_t pso_key[24], int use_stream, BOOL depth_bounds_en)
{
	struct dx12_gfx_pso_async_job *j = (struct dx12_gfx_pso_async_job *)calloc(1, sizeof *j);
	uint32_t i;
	if (!j)
		return NULL;
	j->dev = dev;
	IUnknown_AddRef((IUnknown *)dev);
	if (use_stream && dev2) {
		j->dev2 = dev2;
		IUnknown_AddRef((IUnknown *)dev2);
		j->use_stream = 1;
	}
	if (lib) {
		j->lib = lib;
		IUnknown_AddRef((IUnknown *)lib);
		j->has_lib = 1;
	}
	j->depth_bounds_en = depth_bounds_en;
	if (pso_key)
		memcpy(j->pso_key, pso_key, sizeof j->pso_key);
	j->desc = *src;
	if (j->desc.pRootSignature)
		IUnknown_AddRef((IUnknown *)j->desc.pRootSignature);
	j->desc.VS.pShaderBytecode = NULL;
	j->desc.PS.pShaderBytecode = NULL;
	j->desc.HS.pShaderBytecode = NULL;
	j->desc.DS.pShaderBytecode = NULL;
	j->desc.GS.pShaderBytecode = NULL;
	j->desc.InputLayout.pInputElementDescs = NULL;
	j->desc.StreamOutput.pSODeclaration = NULL;
	j->desc.StreamOutput.pBufferStrides = NULL;

	if (src->VS.pShaderBytecode && src->VS.BytecodeLength > 0u) {
		j->vs_bc = dx12_dup_buf(src->VS.pShaderBytecode, (size_t)src->VS.BytecodeLength);
		if (!j->vs_bc)
			goto fail;
		j->desc.VS.pShaderBytecode = j->vs_bc;
	}
	if (src->PS.pShaderBytecode && src->PS.BytecodeLength > 0u) {
		j->ps_bc = dx12_dup_buf(src->PS.pShaderBytecode, (size_t)src->PS.BytecodeLength);
		if (!j->ps_bc)
			goto fail;
		j->desc.PS.pShaderBytecode = j->ps_bc;
	}
	if (src->HS.pShaderBytecode && src->HS.BytecodeLength > 0u) {
		j->hs_bc = dx12_dup_buf(src->HS.pShaderBytecode, (size_t)src->HS.BytecodeLength);
		if (!j->hs_bc)
			goto fail;
		j->desc.HS.pShaderBytecode = j->hs_bc;
	}
	if (src->DS.pShaderBytecode && src->DS.BytecodeLength > 0u) {
		j->ds_bc = dx12_dup_buf(src->DS.pShaderBytecode, (size_t)src->DS.BytecodeLength);
		if (!j->ds_bc)
			goto fail;
		j->desc.DS.pShaderBytecode = j->ds_bc;
	}
	if (src->GS.pShaderBytecode && src->GS.BytecodeLength > 0u) {
		j->gs_bc = dx12_dup_buf(src->GS.pShaderBytecode, (size_t)src->GS.BytecodeLength);
		if (!j->gs_bc)
			goto fail;
		j->desc.GS.pShaderBytecode = j->gs_bc;
	}
	if (src->InputLayout.NumElements > 0u && src->InputLayout.pInputElementDescs) {
		if (src->InputLayout.NumElements > 32u)
			goto fail;
		for (i = 0u; i < src->InputLayout.NumElements; i++) {
			const char *sn = src->InputLayout.pInputElementDescs[i].SemanticName;
			size_t slen = sn ? strlen(sn) : 0u;
			j->elems[i] = src->InputLayout.pInputElementDescs[i];
			if (slen >= sizeof j->sem_names[i])
				slen = sizeof j->sem_names[i] - 1u;
			if (sn && slen > 0u)
				memcpy(j->sem_names[i], sn, slen);
			j->sem_names[i][slen] = '\0';
			j->elems[i].SemanticName = j->sem_names[i];
		}
		j->desc.InputLayout.pInputElementDescs = j->elems;
	}
	if (src->StreamOutput.NumEntries > 0u && src->StreamOutput.pSODeclaration) {
		j->so_count = src->StreamOutput.NumEntries;
		j->so_decls = (D3D12_SO_DECLARATION_ENTRY *)dx12_dup_buf(
			src->StreamOutput.pSODeclaration, (size_t)j->so_count * sizeof(D3D12_SO_DECLARATION_ENTRY));
		j->so_names = (char **)calloc(j->so_count, sizeof(char *));
		if (!j->so_decls || !j->so_names)
			goto fail;
		for (i = 0u; i < j->so_count; i++) {
			if (src->StreamOutput.pSODeclaration[i].SemanticName) {
				size_t slen = strlen(src->StreamOutput.pSODeclaration[i].SemanticName) + 1u;
				j->so_names[i] = (char *)dx12_dup_buf(
					src->StreamOutput.pSODeclaration[i].SemanticName, slen);
				if (!j->so_names[i])
					goto fail;
				j->so_decls[i].SemanticName = j->so_names[i];
			}
		}
		j->desc.StreamOutput.pSODeclaration = j->so_decls;
	}
	if (src->StreamOutput.NumStrides > 0u && src->StreamOutput.pBufferStrides) {
		j->so_strides = (UINT *)dx12_dup_buf(
			src->StreamOutput.pBufferStrides, (size_t)src->StreamOutput.NumStrides * sizeof(UINT));
		if (!j->so_strides)
			goto fail;
		j->desc.StreamOutput.pBufferStrides = j->so_strides;
	}
	return j;

fail:
	dx12_gfx_pso_async_cleanup(j);
	return NULL;
}

static int dx12_gfx_pso_async_compile_fn(void *arg, uint64_t *out_handle)
{
	struct dx12_gfx_pso_async_job *j = (struct dx12_gfx_pso_async_job *)arg;
	ID3D12PipelineState *pso = NULL;
	HRESULT hr = E_FAIL;
	if (j->use_stream && j->dev2) {
		struct dx12_pso_stream_buf sb;
		D3D12_PIPELINE_STATE_STREAM_DESC sd;
		if (dx12_build_gfx_pso_stream(&sb, &j->desc, j->depth_bounds_en, &sd) == 0)
			hr = ID3D12Device2_CreatePipelineState(
				j->dev2, &sd, &IID_ID3D12PipelineState, (void **)&pso);
		else
			hr = ID3D12Device_CreateGraphicsPipelineState(
				j->dev, &j->desc, &IID_ID3D12PipelineState, (void **)&pso);
	} else {
		hr = ID3D12Device_CreateGraphicsPipelineState(
			j->dev, &j->desc, &IID_ID3D12PipelineState, (void **)&pso);
	}
	if (j->has_lib && j->lib && SUCCEEDED(hr) && pso) {
		if (SUCCEEDED(ID3D12PipelineLibrary_StorePipeline(j->lib, j->pso_key, pso))) {
#if defined(_MSC_VER)
			InterlockedExchange((volatile LONG *)&CTIL_N(dx12_pso_lib_dirty), 1);
#else
			__atomic_store_n(&CTIL_N(dx12_pso_lib_dirty), 1, __ATOMIC_RELEASE);
#endif
		}
	}
	if (out_handle)
		*out_handle = SUCCEEDED(hr) ? (uint64_t)(uintptr_t)pso : 0u;
	return SUCCEEDED(hr) ? 0 : -1;
}

struct dx12_gfx_pso_job {
	ID3D12Device *dev;
	ID3D12Device2 *dev2;
	const D3D12_GRAPHICS_PIPELINE_STATE_DESC *desc;
	const D3D12_PIPELINE_STATE_STREAM_DESC *stream_desc;
	ID3D12PipelineState *pso;
	HRESULT hr;
};

static int dx12_gfx_pso_compile_fn(void *arg, uint64_t *out_handle)
{
	struct dx12_gfx_pso_job *j = (struct dx12_gfx_pso_job *)arg;
	j->pso = NULL;
	if (j->dev2 && j->stream_desc)
		j->hr = ID3D12Device2_CreatePipelineState(
			j->dev2, j->stream_desc, &IID_ID3D12PipelineState, (void **)&j->pso);
	else
		j->hr = ID3D12Device_CreateGraphicsPipelineState(
			j->dev, j->desc, &IID_ID3D12PipelineState, (void **)&j->pso);
	if (out_handle)
		*out_handle = SUCCEEDED(j->hr) ? (uint64_t)(uintptr_t)j->pso : 0;
	return SUCCEEDED(j->hr) ? 0 : -1;
}

uint64_t CTIL_N(host_dx12_create_graphics_pipeline_state)(uint64_t device, uint64_t p_desc)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	const Dx12GraphicsPipelineDesc *d = (const Dx12GraphicsPipelineDesc *)(uintptr_t)p_desc;
	D3D12_GRAPHICS_PIPELINE_STATE_DESC pso_desc;
	D3D12_INPUT_ELEMENT_DESC elems[32];
	char extra_sem_names[32][32];
	ID3D12PipelineState *pso = NULL;
	void *owned_vs = NULL, *owned_ps = NULL, *owned_hs = NULL, *owned_ds = NULL, *owned_gs = NULL;
	uint32_t i, num_elems = 0;
	HRESULT hr;

	if (!dev || !d || d->num_input_elements > 32)
		return 0;
	memset(&pso_desc, 0, sizeof pso_desc);
	pso_desc.pRootSignature = (ID3D12RootSignature *)(uintptr_t)d->root_signature;
	pso_desc.VS.pShaderBytecode = dx12_prepare_dxil(d->vs_bytecode, d->vs_size, &owned_vs);
	pso_desc.VS.BytecodeLength = (SIZE_T)d->vs_size;
	pso_desc.PS.pShaderBytecode = dx12_prepare_dxil(d->ps_bytecode, d->ps_size, &owned_ps);
	pso_desc.PS.BytecodeLength = (SIZE_T)d->ps_size;
	if (d->hs_bytecode && d->hs_size > 0) {
		pso_desc.HS.pShaderBytecode = dx12_prepare_dxil(d->hs_bytecode, d->hs_size, &owned_hs);
		pso_desc.HS.BytecodeLength = (SIZE_T)d->hs_size;
	}
	if (d->ds_bytecode && d->ds_size > 0) {
		pso_desc.DS.pShaderBytecode = dx12_prepare_dxil(d->ds_bytecode, d->ds_size, &owned_ds);
		pso_desc.DS.BytecodeLength = (SIZE_T)d->ds_size;
	}
	if (d->gs_bytecode && d->gs_size > 0) {
		pso_desc.GS.pShaderBytecode = dx12_prepare_dxil(d->gs_bytecode, d->gs_size, &owned_gs);
		pso_desc.GS.BytecodeLength = (SIZE_T)d->gs_size;
	}

	if (d->num_input_elements > 0 && d->input_elements) {
		for (i = 0; i < d->num_input_elements; i++) {
			elems[i].SemanticName =
				d->input_elements[i].semantic_name ? d->input_elements[i].semantic_name : "TEXCOORD";
			elems[i].SemanticIndex = d->input_elements[i].semantic_index;
			elems[i].Format = (DXGI_FORMAT)d->input_elements[i].format;
			elems[i].InputSlot = d->input_elements[i].input_slot;
			elems[i].AlignedByteOffset = d->input_elements[i].aligned_byte_offset;
			elems[i].InputSlotClass = (D3D12_INPUT_CLASSIFICATION)d->input_elements[i].input_slot_class;
			elems[i].InstanceDataStepRate = d->input_elements[i].instance_data_step_rate;
		}
		num_elems = d->num_input_elements;
	}
	num_elems = CTIL_N(dx12_complete_input_layout)(
		pso_desc.VS.pShaderBytecode, (uint64_t)pso_desc.VS.BytecodeLength,
		elems, num_elems, extra_sem_names);
	if (num_elems > 0) {
		pso_desc.InputLayout.pInputElementDescs = elems;
		pso_desc.InputLayout.NumElements = num_elems;
	}

	pso_desc.BlendState.AlphaToCoverageEnable = d->alpha_to_coverage != 0;
	pso_desc.BlendState.IndependentBlendEnable = d->independent_blend != 0;
	for (i = 0; i < 8; i++) {
		const Dx12RtBlendDesc *sb = &d->rt_blend[i];
		D3D12_RENDER_TARGET_BLEND_DESC *db = &pso_desc.BlendState.RenderTarget[i];
		db->BlendEnable = sb->blend_enable != 0;
		db->LogicOpEnable = sb->logic_op_enable != 0;
		db->SrcBlend = sb->src_blend ? (D3D12_BLEND)sb->src_blend : D3D12_BLEND_ONE;
		db->DestBlend = sb->dest_blend ? (D3D12_BLEND)sb->dest_blend : D3D12_BLEND_ZERO;
		db->BlendOp = sb->blend_op ? (D3D12_BLEND_OP)sb->blend_op : D3D12_BLEND_OP_ADD;
		db->SrcBlendAlpha = sb->src_blend_alpha ? (D3D12_BLEND)sb->src_blend_alpha : D3D12_BLEND_ONE;
		db->DestBlendAlpha = sb->dest_blend_alpha ? (D3D12_BLEND)sb->dest_blend_alpha : D3D12_BLEND_ZERO;
		db->BlendOpAlpha = sb->blend_op_alpha ? (D3D12_BLEND_OP)sb->blend_op_alpha : D3D12_BLEND_OP_ADD;
		db->LogicOp = (D3D12_LOGIC_OP)sb->logic_op;
		db->RenderTargetWriteMask = sb->write_mask_none ? 0u : (sb->write_mask ? sb->write_mask : 0x0Fu);
	}

	pso_desc.SampleMask = d->sample_mask ? d->sample_mask : 0xFFFFFFFFu;
	pso_desc.RasterizerState.FillMode = d->fill_mode ? (D3D12_FILL_MODE)d->fill_mode : D3D12_FILL_MODE_SOLID;
	pso_desc.RasterizerState.CullMode = d->cull_mode ? (D3D12_CULL_MODE)d->cull_mode : D3D12_CULL_MODE_NONE;
	pso_desc.RasterizerState.FrontCounterClockwise = d->front_ccw != 0;
	pso_desc.RasterizerState.DepthBias = d->depth_bias;
	pso_desc.RasterizerState.DepthBiasClamp = d->depth_bias_clamp;
	pso_desc.RasterizerState.SlopeScaledDepthBias = d->slope_scaled_depth_bias;
	pso_desc.RasterizerState.DepthClipEnable = d->depth_clip_disable == 0;
	pso_desc.RasterizerState.ConservativeRaster = D3D12_CONSERVATIVE_RASTERIZATION_MODE_OFF;

	pso_desc.DepthStencilState.DepthEnable = d->depth_enable != 0;
	pso_desc.DepthStencilState.DepthWriteMask =
		d->depth_write ? D3D12_DEPTH_WRITE_MASK_ALL : D3D12_DEPTH_WRITE_MASK_ZERO;
	pso_desc.DepthStencilState.DepthFunc =
		d->depth_func ? (D3D12_COMPARISON_FUNC)d->depth_func : D3D12_COMPARISON_FUNC_LESS;
	pso_desc.DepthStencilState.StencilEnable = d->stencil_enable != 0;
	pso_desc.DepthStencilState.StencilReadMask =
		d->stencil_read_mask_zero ? 0u : (d->stencil_read_mask ? d->stencil_read_mask : 0xFFu);
	pso_desc.DepthStencilState.StencilWriteMask =
		d->stencil_write_mask_zero ? 0u : (d->stencil_write_mask ? d->stencil_write_mask : 0xFFu);
	pso_desc.DepthStencilState.FrontFace.StencilFailOp =
		d->front_face.stencil_fail_op ? (D3D12_STENCIL_OP)d->front_face.stencil_fail_op
					      : D3D12_STENCIL_OP_KEEP;
	pso_desc.DepthStencilState.FrontFace.StencilDepthFailOp =
		d->front_face.stencil_depth_fail_op ? (D3D12_STENCIL_OP)d->front_face.stencil_depth_fail_op
						    : D3D12_STENCIL_OP_KEEP;
	pso_desc.DepthStencilState.FrontFace.StencilPassOp =
		d->front_face.stencil_pass_op ? (D3D12_STENCIL_OP)d->front_face.stencil_pass_op
					      : D3D12_STENCIL_OP_KEEP;
	pso_desc.DepthStencilState.FrontFace.StencilFunc =
		d->front_face.stencil_func ? (D3D12_COMPARISON_FUNC)d->front_face.stencil_func
					   : D3D12_COMPARISON_FUNC_ALWAYS;
	pso_desc.DepthStencilState.BackFace.StencilFailOp =
		d->back_face.stencil_fail_op ? (D3D12_STENCIL_OP)d->back_face.stencil_fail_op
					     : D3D12_STENCIL_OP_KEEP;
	pso_desc.DepthStencilState.BackFace.StencilDepthFailOp =
		d->back_face.stencil_depth_fail_op ? (D3D12_STENCIL_OP)d->back_face.stencil_depth_fail_op
						   : D3D12_STENCIL_OP_KEEP;
	pso_desc.DepthStencilState.BackFace.StencilPassOp =
		d->back_face.stencil_pass_op ? (D3D12_STENCIL_OP)d->back_face.stencil_pass_op
					     : D3D12_STENCIL_OP_KEEP;
	pso_desc.DepthStencilState.BackFace.StencilFunc =
		d->back_face.stencil_func ? (D3D12_COMPARISON_FUNC)d->back_face.stencil_func
					  : D3D12_COMPARISON_FUNC_ALWAYS;

	pso_desc.PrimitiveTopologyType = d->primitive_topology_type
						 ? (D3D12_PRIMITIVE_TOPOLOGY_TYPE)d->primitive_topology_type
						 : D3D12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE;
	pso_desc.IBStripCutValue = d->ib_strip_cut_value <= 2u
					   ? (D3D12_INDEX_BUFFER_STRIP_CUT_VALUE)d->ib_strip_cut_value
					   : D3D12_INDEX_BUFFER_STRIP_CUT_VALUE_DISABLED;
	pso_desc.NumRenderTargets =
		CTIL_N(dx12_trim_rtv_formats)(d->rtv_formats, d->num_render_targets, pso_desc.RTVFormats);
	pso_desc.DSVFormat = (DXGI_FORMAT)d->dsv_format;
	pso_desc.SampleDesc.Count = d->sample_count ? d->sample_count : 1u;
	pso_desc.SampleDesc.Quality = 0;
	if (CTIL_N(host_dx12_on)(dx12_cap_hash("dynamic-depth-bias")) &&
	    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList9::RSSetDepthBias")))
		pso_desc.Flags |= (D3D12_PIPELINE_STATE_FLAGS)0x4u; /* D3D12_PIPELINE_STATE_FLAG_DYNAMIC_DEPTH_BIAS */
	if (CTIL_N(host_dx12_on)(dx12_cap_hash("dynamic-index-buffer-strip-cut")) &&
	    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList9::IASetIndexBufferStripCutValue")))
		pso_desc.Flags |= (D3D12_PIPELINE_STATE_FLAGS)0x8u; /* D3D12_PIPELINE_STATE_FLAG_DYNAMIC_INDEX_BUFFER_STRIP_CUT */

	{
		ID3D12PipelineLibrary *lib = (dev == CTIL_N(dx12_device)) ? CTIL_N(dx12_pso_lib) : NULL;
		ID3D12Device2 *dev2 = NULL;
		struct dx12_pso_stream_buf stream_buf;
		D3D12_PIPELINE_STATE_STREAM_DESC stream_desc;
		int use_stream = 0;
		BOOL depth_bounds_en = FALSE;
		wchar_t pso_key[24];
		hr = E_FAIL;

		if (CTIL_N(host_dx12_on)(dx12_cap_hash("pso-stream")) &&
		    CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12Device2::CreatePipelineState"))) {
			if (SUCCEEDED(ID3D12Device_QueryInterface(dev, &DX12_IID_ID3D12Device2, (void **)&dev2)) &&
			    dev2) {
				depth_bounds_en =
					(pso_desc.DSVFormat != DXGI_FORMAT_UNKNOWN &&
					 CTIL_N(host_dx12_on)(dx12_cap_hash("depth-bounds-test")) &&
					 CTIL_N(host_dx12_on)(
						 dx12_cap_hash("ID3D12GraphicsCommandList1::OMSetDepthBounds")))
						? TRUE
						: FALSE;
				if (dx12_build_gfx_pso_stream(&stream_buf, &pso_desc, depth_bounds_en, &stream_desc) ==
				    0) {
					use_stream = 1;
				} else {
					ID3D12Device2_Release(dev2);
					dev2 = NULL;
				}
			}
		}

		uint32_t key_flags = (use_stream ? 1u : 0u) | (depth_bounds_en ? 2u : 0u);
		uint64_t pso_hash = dx12_pso_key_from_desc(&pso_desc, key_flags, pso_key);
		int pso_pending = 0;
		int pso_async_done = 0;

		if (lib) {
			if (use_stream) {
				ID3D12PipelineLibrary1 *lib1 = NULL;
				if (SUCCEEDED(ID3D12PipelineLibrary_QueryInterface(
					    lib, &DX12_IID_ID3D12PipelineLibrary1, (void **)&lib1)) &&
				    lib1) {
					hr = ID3D12PipelineLibrary1_LoadPipeline(
						lib1, pso_key, &stream_desc, &IID_ID3D12PipelineState, (void **)&pso);
					ID3D12PipelineLibrary1_Release(lib1);
				}
			} else {
				hr = ID3D12PipelineLibrary_LoadGraphicsPipeline(
					lib, pso_key, &pso_desc, &IID_ID3D12PipelineState, (void **)&pso);
			}
		}
		if (FAILED(hr) || !pso) {
			if (dev == CTIL_N(dx12_device) && async_pso_can_offload(CTIL_N(dx12_pso_q))) {
				uint64_t handle = 0u;
				int err = 0;
				int st = async_pso_poll_key(CTIL_N(dx12_pso_q), pso_hash, &handle, &err);
				if (st == ASYNC_PSO_MISS) {
					struct dx12_gfx_pso_async_job *aj = dx12_gfx_pso_clone_async(
						dev, use_stream ? dev2 : NULL, lib, &pso_desc,
						pso_key, use_stream, depth_bounds_en);
					if (aj) {
						st = async_pso_submit_keyed(CTIL_N(dx12_pso_q), pso_hash,
							dx12_gfx_pso_async_compile_fn, dx12_gfx_pso_async_cleanup,
							dx12_gfx_pso_drop_handle, NULL, aj, &handle, &err);
					}
				}
				if (st == ASYNC_PSO_PENDING) {
					pso_pending = 1;
				} else if (st == ASYNC_PSO_READY) {
					pso_async_done = 1;
					pso = (ID3D12PipelineState *)(uintptr_t)handle;
					hr = (err == 0 && pso) ? S_OK : E_FAIL;
				}
			}
			if (!pso_pending && !pso_async_done && (FAILED(hr) || !pso)) {
				struct dx12_gfx_pso_job job;
				uint64_t handle = 0;
				job.dev = dev;
				job.dev2 = use_stream ? dev2 : NULL;
				job.desc = &pso_desc;
				job.stream_desc = use_stream ? &stream_desc : NULL;
				job.pso = NULL;
				job.hr = E_FAIL;
				if (dev == CTIL_N(dx12_device) && CTIL_N(dx12_pso_q))
					(void)async_pso_compile(CTIL_N(dx12_pso_q), dx12_gfx_pso_compile_fn, &job, &handle);
				else
					(void)dx12_gfx_pso_compile_fn(&job, &handle);
				hr = job.hr;
				pso = job.pso;
				if (lib && SUCCEEDED(hr) && pso) {
					if (SUCCEEDED(ID3D12PipelineLibrary_StorePipeline(lib, pso_key, pso)))
						CTIL_N(dx12_pso_lib_dirty) = 1;
				}
			}
		}
		if (dev2)
			ID3D12Device2_Release(dev2);
		if (pso_pending) {
			free(owned_vs);
			free(owned_ps);
			free(owned_hs);
			free(owned_ds);
			free(owned_gs);
			return 1u; /* non-blocking async PSO in flight (dx12frame.lisp skips without blacklisting) */
		}
	}
	free(owned_vs);
	free(owned_ps);
	free(owned_hs);
	free(owned_ds);
	free(owned_gs);
	CTIL_N(dx12_poll_debug_messages)("CreateGraphicsPipelineState");
	if (FAILED(hr))
		fprintf(stderr, CTIL_NAME ": CreateGraphicsPipelineState failed (HRESULT 0x%08lX)\n",
			(unsigned long)hr);
	return SUCCEEDED(hr) ? (uint64_t)(uintptr_t)pso : 0;
}

struct dx12_cmp_pso_job {
	ID3D12Device *dev;
	const D3D12_COMPUTE_PIPELINE_STATE_DESC *desc;
	ID3D12PipelineState *pso;
	HRESULT hr;
};

static int dx12_cmp_pso_compile_fn(void *arg, uint64_t *out_handle)
{
	struct dx12_cmp_pso_job *j = (struct dx12_cmp_pso_job *)arg;
	j->pso = NULL;
	j->hr = ID3D12Device_CreateComputePipelineState(
		j->dev, j->desc, &IID_ID3D12PipelineState, (void **)&j->pso);
	if (out_handle)
		*out_handle = SUCCEEDED(j->hr) ? (uint64_t)(uintptr_t)j->pso : 0;
	return SUCCEEDED(j->hr) ? 0 : -1;
}

uint64_t CTIL_N(host_dx12_create_compute_pipeline_state)(uint64_t device, uint64_t p_desc)
{
	ID3D12Device *dev = (ID3D12Device *)(uintptr_t)device;
	const Dx12ComputePipelineDesc *d = (const Dx12ComputePipelineDesc *)(uintptr_t)p_desc;
	D3D12_COMPUTE_PIPELINE_STATE_DESC cso;
	struct dx12_cmp_pso_job job;
	uint64_t handle = 0;
	void *owned_cs = NULL;
	if (!dev || !d)
		return 0;
	memset(&cso, 0, sizeof cso);
	cso.pRootSignature = (ID3D12RootSignature *)(uintptr_t)d->root_signature;
	cso.CS.pShaderBytecode = dx12_prepare_dxil(d->cs_bytecode, d->cs_size, &owned_cs);
	cso.CS.BytecodeLength = (SIZE_T)d->cs_size;
	job.dev = dev;
	job.desc = &cso;
	job.pso = NULL;
	job.hr = E_FAIL;
	if (dev == CTIL_N(dx12_device) && CTIL_N(dx12_pso_q))
		(void)async_pso_compile(CTIL_N(dx12_pso_q), dx12_cmp_pso_compile_fn, &job, &handle);
	else
		(void)dx12_cmp_pso_compile_fn(&job, &handle);
	free(owned_cs);
	CTIL_N(dx12_poll_debug_messages)("CreateComputePipelineState");
	return SUCCEEDED(job.hr) ? (uint64_t)(uintptr_t)job.pso : 0;
}

void CTIL_N(host_dx12_release)(uint64_t obj)
{
	if (obj) {
		IUnknown *u = (IUnknown *)(uintptr_t)obj;
		IUnknown_Release(u);
	}
}

/* ---- Command list recording -------------------------------------------------------------------- */

void CTIL_N(dx12_cmd_set_pso_locked)(ID3D12GraphicsCommandList *cl, uint64_t pso)
{
	struct dx12_cmd_state *st;
	if (!cl || !pso)
		return;
	st = dx12_state_for((uint64_t)(uintptr_t)cl);
	if (st->pso != pso) {
		st->pso = pso;
		st->depth_bias_valid = 0;
		st->strip_cut_valid = 0;
		ID3D12GraphicsCommandList_SetPipelineState(cl, (ID3D12PipelineState *)(uintptr_t)pso);
	}
}

void CTIL_N(host_dx12_cmd_set_pipeline_state)(uint64_t cmd_list, uint64_t pso)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl || !pso)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (g_dx12_state_closed) {
		dx12_note_guard_drop("SetPipelineState", "command list closed");
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	CTIL_N(dx12_cmd_set_pso_locked)(cl, pso);
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_set_graphics_root_signature)(uint64_t cmd_list, uint64_t root_sig)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	struct dx12_cmd_state *st;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (g_dx12_state_closed) {
		dx12_note_guard_drop("SetGraphicsRootSignature", "command list closed");
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	st = dx12_state_for(cmd_list);
	if (!root_sig) {
		st->root_sig = 0;
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	if (st->root_sig != root_sig) {
		st->root_sig = root_sig;
		ID3D12GraphicsCommandList_SetGraphicsRootSignature(cl, (ID3D12RootSignature *)(uintptr_t)root_sig);
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_set_compute_root_signature)(uint64_t cmd_list, uint64_t root_sig)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed)
		ID3D12GraphicsCommandList_SetComputeRootSignature(cl, (ID3D12RootSignature *)(uintptr_t)root_sig);
	else
		dx12_note_guard_drop("SetComputeRootSignature", "command list closed");
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_set_descriptor_heaps)(uint64_t cmd_list, uint32_t count, uint64_t p_heaps)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	const uint64_t *src = (const uint64_t *)(uintptr_t)p_heaps;
	ID3D12DescriptorHeap *heaps[4];
	uint32_t i;
	if (!cl || !src || count == 0 || count > 4)
		return;
	for (i = 0; i < count; i++)
		heaps[i] = (ID3D12DescriptorHeap *)(uintptr_t)src[i];
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed)
		ID3D12GraphicsCommandList_SetDescriptorHeaps(cl, count, heaps);
	else
		dx12_note_guard_drop("SetDescriptorHeaps", "command list closed");
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_set_graphics_root_descriptor_table)(uint64_t cmd_list, uint32_t root_idx,
	uint64_t gpu_handle)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	D3D12_GPU_DESCRIPTOR_HANDLE h;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (dx12_cmd_has_graphics_rs(cmd_list)) {
		h.ptr = gpu_handle;
		ID3D12GraphicsCommandList_SetGraphicsRootDescriptorTable(cl, root_idx, h);
	} else {
		dx12_note_guard_drop("SetGraphicsRootDescriptorTable", dx12_rs_drop_reason(cmd_list));
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_set_graphics_root_32bit_constants)(uint64_t cmd_list, uint32_t root_idx, uint32_t count,
	uint64_t p_data, uint32_t dest_offset)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl || !p_data)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (dx12_cmd_has_graphics_rs(cmd_list))
		ID3D12GraphicsCommandList_SetGraphicsRoot32BitConstants(cl, root_idx, count,
									(const void *)(uintptr_t)p_data, dest_offset);
	else
		dx12_note_guard_drop("SetGraphicsRoot32BitConstants", dx12_rs_drop_reason(cmd_list));
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(uint64_t cmd_list, uint32_t root_idx,
	uint64_t gpu_va)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (dx12_cmd_has_graphics_rs(cmd_list))
		ID3D12GraphicsCommandList_SetGraphicsRootConstantBufferView(cl, root_idx, gpu_va);
	else
		dx12_note_guard_drop("SetGraphicsRootConstantBufferView", dx12_rs_drop_reason(cmd_list));
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_set_graphics_root_shader_resource_view)(uint64_t cmd_list, uint32_t root_idx,
	uint64_t gpu_va)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (dx12_cmd_has_graphics_rs(cmd_list))
		ID3D12GraphicsCommandList_SetGraphicsRootShaderResourceView(cl, root_idx, gpu_va);
	else
		dx12_note_guard_drop("SetGraphicsRootShaderResourceView", dx12_rs_drop_reason(cmd_list));
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_set_compute_root_descriptor_table)(uint64_t cmd_list, uint32_t root_idx, uint64_t gpu_handle)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	D3D12_GPU_DESCRIPTOR_HANDLE h;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed) {
		h.ptr = gpu_handle;
		ID3D12GraphicsCommandList_SetComputeRootDescriptorTable(cl, root_idx, h);
	} else {
		dx12_note_guard_drop("SetComputeRootDescriptorTable", "command list closed");
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_set_compute_root_32bit_constants)(uint64_t cmd_list, uint32_t root_idx, uint32_t count,
	uint64_t p_data, uint32_t dest_offset)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl || !p_data)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed)
		ID3D12GraphicsCommandList_SetComputeRoot32BitConstants(cl, root_idx, count,
								       (const void *)(uintptr_t)p_data, dest_offset);
	else
		dx12_note_guard_drop("SetComputeRoot32BitConstants", "command list closed");
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_set_compute_root_constant_buffer_view)(uint64_t cmd_list, uint32_t root_idx,
	uint64_t gpu_va)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed)
		ID3D12GraphicsCommandList_SetComputeRootConstantBufferView(cl, root_idx, gpu_va);
	else
		dx12_note_guard_drop("SetComputeRootConstantBufferView", "command list closed");
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_set_compute_root_shader_resource_view)(uint64_t cmd_list, uint32_t root_idx,
	uint64_t gpu_va)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed)
		ID3D12GraphicsCommandList_SetComputeRootShaderResourceView(cl, root_idx, gpu_va);
	else
		dx12_note_guard_drop("SetComputeRootShaderResourceView", "command list closed");
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_set_compute_root_unordered_access_view)(uint64_t cmd_list, uint32_t root_idx,
	uint64_t gpu_va)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed)
		ID3D12GraphicsCommandList_SetComputeRootUnorderedAccessView(cl, root_idx, gpu_va);
	else
		dx12_note_guard_drop("SetComputeRootUnorderedAccessView", "command list closed");
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_rs_set_viewports)(uint64_t cmd_list, uint32_t count, uint64_t p_viewports)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	const D3D12_VIEWPORT *vps = (const D3D12_VIEWPORT *)(uintptr_t)p_viewports;
	struct dx12_cmd_state *st;
	if (!cl || !vps || count == 0)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (g_dx12_state_closed) {
		dx12_note_guard_drop("RSSetViewports", "command list closed");
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	st = dx12_state_for(cmd_list);
	if (count <= DX12_STATE_MAX_VP) {
		size_t bytes = (size_t)count * sizeof *vps;
		if (st->vp_count == count && memcmp(st->vp, vps, bytes) == 0) {
			CTIL_N(dx12_cmd_unlock)();
			return;
		}
		memcpy(st->vp, vps, bytes);
		st->vp_count = count;
	} else {
		st->vp_count = 0;
	}
	ID3D12GraphicsCommandList_RSSetViewports(cl, count, vps);
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_rs_set_scissor_rects)(uint64_t cmd_list, uint32_t count, uint64_t p_rects)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	const D3D12_RECT *rects = (const D3D12_RECT *)(uintptr_t)p_rects;
	struct dx12_cmd_state *st;
	if (!cl || !rects || count == 0)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (g_dx12_state_closed) {
		dx12_note_guard_drop("RSSetScissorRects", "command list closed");
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	st = dx12_state_for(cmd_list);
	if (count <= DX12_STATE_MAX_SC) {
		size_t bytes = (size_t)count * sizeof *rects;
		if (st->sc_count == count && memcmp(st->sc, rects, bytes) == 0) {
			CTIL_N(dx12_cmd_unlock)();
			return;
		}
		memcpy(st->sc, rects, bytes);
		st->sc_count = count;
	} else {
		st->sc_count = 0;
	}
	ID3D12GraphicsCommandList_RSSetScissorRects(cl, count, rects);
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_om_set_render_targets)(uint64_t cmd_list, uint32_t rtv_count, uint64_t p_rtvs,
	uint32_t single_handle, uint64_t p_dsv)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	D3D12_CPU_DESCRIPTOR_HANDLE rtvs[8];
	D3D12_CPU_DESCRIPTOR_HANDLE dsv;
	const D3D12_CPU_DESCRIPTOR_HANDLE *dsv_ptr = NULL;
	const uint64_t *src = (const uint64_t *)(uintptr_t)p_rtvs;
	uint32_t i;
	if (!cl || rtv_count > 8)
		return;
	CTIL_N(dx12_cmd_lock)();
	dsv.ptr = 0;
	if (p_dsv) {
		dsv.ptr = (SIZE_T) * (const uint64_t *)(uintptr_t)p_dsv;
		if (dsv.ptr != 0 && !CTIL_N(dx12p_dsv_handle_live)((uint64_t)dsv.ptr)) {
			dsv.ptr = 0;
			dsv_ptr = NULL;
			dx12_note_guard_drop("OMSetRenderTargets", "stale DSV handle");
		} else if (dsv.ptr != 0) {
			dsv_ptr = &dsv;
		}
	}
	if (!src)
		rtv_count = 0;
	if (single_handle) {
		if (rtv_count > 0) {
			rtvs[0].ptr = (SIZE_T)src[0];
			if (rtvs[0].ptr == 0) {
				rtv_count = 0;
			} else if (!CTIL_N(dx12p_rtv_handle_live)((uint64_t)rtvs[0].ptr)) {
				rtvs[0].ptr = 0;
				rtv_count = 0;
				dx12_note_guard_drop("OMSetRenderTargets", "stale RTV handle");
			}
		}
	} else {
		for (i = 0; i < rtv_count; i++) {
			rtvs[i].ptr = (SIZE_T)src[i];
			if (rtvs[i].ptr != 0 && !CTIL_N(dx12p_rtv_handle_live)((uint64_t)rtvs[i].ptr)) {
				rtvs[i].ptr = 0;
				dx12_note_guard_drop("OMSetRenderTargets", "stale RTV handle");
			}
		}
		while (rtv_count > 0 && rtvs[rtv_count - 1].ptr == 0)
			rtv_count--;
		for (i = 0; i < rtv_count; i++) {
			if (rtvs[i].ptr == 0) {
				D3D12_CPU_DESCRIPTOR_HANDLE null_rtv = dx12_get_null_rtv(cl);
				if (null_rtv.ptr != 0) {
					rtvs[i] = null_rtv;
				} else {
					rtv_count = i;
					break;
				}
			}
		}
	}
	if (!g_dx12_state_closed) {
		CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
		ID3D12GraphicsCommandList_OMSetRenderTargets(cl, rtv_count, rtv_count ? rtvs : NULL,
							     (rtv_count && single_handle != 0), dsv_ptr);
	} else {
		dx12_note_guard_drop("OMSetRenderTargets", "command list closed");
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(dx12_cmd_end_render_pass_if_active)(ID3D12GraphicsCommandList *cl)
{
	ID3D12GraphicsCommandList4 *cl4 = NULL;
	if (!cl || g_dx12_state_closed)
		return;
	if (g_dx12_state.cl != (uint64_t)(uintptr_t)cl || !g_dx12_state.render_pass_active)
		return;
	if (SUCCEEDED(ID3D12GraphicsCommandList_QueryInterface(cl, &IID_ID3D12GraphicsCommandList4,
							       (void **)&cl4)) &&
	    cl4) {
		ID3D12GraphicsCommandList4_EndRenderPass(cl4);
		ID3D12GraphicsCommandList4_Release(cl4);
	}
	g_dx12_state.render_pass_active = 0;
}

static D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE dx12_rp_begin_type(uint32_t v)
{
	switch (v) {
	case DX12_RENDER_PASS_BEGIN_DISCARD:
		return D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_DISCARD;
	case DX12_RENDER_PASS_BEGIN_PRESERVE:
		return D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_PRESERVE;
	case DX12_RENDER_PASS_BEGIN_CLEAR:
		return D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_CLEAR;
	case DX12_RENDER_PASS_BEGIN_NO_ACCESS:
		return D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_NO_ACCESS;
	default:
		return D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_PRESERVE;
	}
}

static D3D12_RENDER_PASS_ENDING_ACCESS_TYPE dx12_rp_end_type(uint32_t v)
{
	switch (v) {
	case DX12_RENDER_PASS_END_DISCARD:
		return D3D12_RENDER_PASS_ENDING_ACCESS_TYPE_DISCARD;
	case DX12_RENDER_PASS_END_PRESERVE:
		return D3D12_RENDER_PASS_ENDING_ACCESS_TYPE_PRESERVE;
	case DX12_RENDER_PASS_END_NO_ACCESS:
		return D3D12_RENDER_PASS_ENDING_ACCESS_TYPE_NO_ACCESS;
	default:
		return D3D12_RENDER_PASS_ENDING_ACCESS_TYPE_PRESERVE;
	}
}

void CTIL_N(host_dx12_cmd_begin_render_pass)(uint64_t cmd_list, uint32_t num_render_targets,
	uint64_t p_render_targets, uint64_t p_depth_stencil, uint32_t flags)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	const Dx12RenderPassRtDesc *src_rts = (const Dx12RenderPassRtDesc *)(uintptr_t)p_render_targets;
	const Dx12RenderPassDsDesc *src_ds = (const Dx12RenderPassDsDesc *)(uintptr_t)p_depth_stencil;
	D3D12_RENDER_PASS_RENDER_TARGET_DESC rts[8];
	D3D12_CPU_DESCRIPTOR_HANDLE rtv_handles[8];
	uint32_t rt_begin[8];
	float rt_clear[8][4];
	uint32_t rt_count = 0;
	D3D12_RENDER_PASS_DEPTH_STENCIL_DESC ds_desc;
	D3D12_CPU_DESCRIPTOR_HANDLE dsv_handle;
	int has_ds = 0;
	struct dx12_cmd_state *st;
	ID3D12GraphicsCommandList4 *cl4 = NULL;
	uint32_t i;

	if (!cl || num_render_targets > 8u)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (g_dx12_state_closed) {
		dx12_note_guard_drop("BeginRenderPass", "command list closed");
		CTIL_N(dx12_cmd_unlock)();
		return;
	}

	memset(rts, 0, sizeof rts);
	memset(rtv_handles, 0, sizeof rtv_handles);
	memset(rt_begin, 0, sizeof rt_begin);
	memset(rt_clear, 0, sizeof rt_clear);
	memset(&ds_desc, 0, sizeof ds_desc);
	dsv_handle.ptr = 0;

	if (src_rts && num_render_targets > 0u) {
		for (i = 0; i < num_render_targets; i++) {
			SIZE_T ptr = (SIZE_T)src_rts[i].cpu_descriptor;
			if (ptr == 0)
				continue;
			if (!CTIL_N(dx12p_rtv_handle_live)((uint64_t)ptr)) {
				dx12_note_guard_drop("BeginRenderPass", "stale RTV handle");
				continue;
			}
			rtv_handles[rt_count].ptr = ptr;
			rt_begin[rt_count] = src_rts[i].begin_access;
			memcpy(rt_clear[rt_count], src_rts[i].clear_value.color, sizeof rt_clear[rt_count]);
			rts[rt_count].cpuDescriptor.ptr = ptr;
			rts[rt_count].BeginningAccess.Type = dx12_rp_begin_type(src_rts[i].begin_access);
			if (rts[rt_count].BeginningAccess.Type == D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_CLEAR) {
				rts[rt_count].BeginningAccess.Clear.ClearValue.Format =
					(DXGI_FORMAT)src_rts[i].clear_value.format;
				memcpy(rts[rt_count].BeginningAccess.Clear.ClearValue.Color,
				       src_rts[i].clear_value.color,
				       sizeof rts[rt_count].BeginningAccess.Clear.ClearValue.Color);
			}
			rts[rt_count].EndingAccess.Type =
				(rts[rt_count].BeginningAccess.Type == D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_NO_ACCESS)
					? D3D12_RENDER_PASS_ENDING_ACCESS_TYPE_NO_ACCESS
					: dx12_rp_end_type(src_rts[i].end_access);
			rt_count++;
		}
	}

	if (src_ds && src_ds->cpu_descriptor != 0) {
		SIZE_T ptr = (SIZE_T)src_ds->cpu_descriptor;
		D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE d_beg = dx12_rp_begin_type(src_ds->depth_begin_access);
		D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE s_beg = dx12_rp_begin_type(src_ds->stencil_begin_access);
		if (d_beg == D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_NO_ACCESS &&
		    s_beg == D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_NO_ACCESS) {
			/* Both planes NO_ACCESS: omit pDepthStencil to avoid D3D12 error #1372
			 * when the same DSV was accessed in an earlier pass on this command list. */
		} else if (!CTIL_N(dx12p_dsv_handle_live)((uint64_t)ptr)) {
			dx12_note_guard_drop("BeginRenderPass", "stale DSV handle");
		} else {
			has_ds = 1;
			dsv_handle.ptr = ptr;
			ds_desc.cpuDescriptor.ptr = ptr;
			ds_desc.DepthBeginningAccess.Type = d_beg;
			if (ds_desc.DepthBeginningAccess.Type == D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_CLEAR) {
				ds_desc.DepthBeginningAccess.Clear.ClearValue.Format =
					(DXGI_FORMAT)src_ds->depth_clear_value.format;
				ds_desc.DepthBeginningAccess.Clear.ClearValue.DepthStencil.Depth =
					src_ds->depth_clear_value.depth;
				ds_desc.DepthBeginningAccess.Clear.ClearValue.DepthStencil.Stencil =
					src_ds->depth_clear_value.stencil;
			}
			ds_desc.StencilBeginningAccess.Type = s_beg;
			if (ds_desc.StencilBeginningAccess.Type == D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_CLEAR) {
				ds_desc.StencilBeginningAccess.Clear.ClearValue.Format =
					(DXGI_FORMAT)src_ds->stencil_clear_value.format;
				ds_desc.StencilBeginningAccess.Clear.ClearValue.DepthStencil.Depth =
					src_ds->stencil_clear_value.depth;
				ds_desc.StencilBeginningAccess.Clear.ClearValue.DepthStencil.Stencil =
					src_ds->stencil_clear_value.stencil;
			}
			ds_desc.DepthEndingAccess.Type =
				(ds_desc.DepthBeginningAccess.Type == D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_NO_ACCESS)
					? D3D12_RENDER_PASS_ENDING_ACCESS_TYPE_NO_ACCESS
					: dx12_rp_end_type(src_ds->depth_end_access);
			ds_desc.StencilEndingAccess.Type =
				(ds_desc.StencilBeginningAccess.Type == D3D12_RENDER_PASS_BEGINNING_ACCESS_TYPE_NO_ACCESS)
					? D3D12_RENDER_PASS_ENDING_ACCESS_TYPE_NO_ACCESS
					: dx12_rp_end_type(src_ds->stencil_end_access);
		}
	}

	st = dx12_state_for(cmd_list);
	if (st->render_pass_active)
		CTIL_N(dx12_cmd_end_render_pass_if_active)(cl);

	/* Flush pending resource barriers strictly before BeginRenderPass (barriers are forbidden inside a pass). */
	CTIL_N(dx12p_flush_barriers_for_cmd)(cl);

	if (CTIL_N(host_dx12_on)(dx12_cap_hash("render-passes")) &&
	    SUCCEEDED(ID3D12GraphicsCommandList_QueryInterface(cl, &IID_ID3D12GraphicsCommandList4,
							       (void **)&cl4)) &&
	    cl4) {
		ID3D12GraphicsCommandList4_BeginRenderPass(cl4, rt_count, rt_count ? rts : NULL,
							   has_ds ? &ds_desc : NULL,
							   (D3D12_RENDER_PASS_FLAGS)flags);
		ID3D12GraphicsCommandList4_Release(cl4);
		st->render_pass_active = 1;
	} else {
		/* Fallback to OMSetRenderTargets + explicit ClearRenderTargetView / ClearDepthStencilView. */
		ID3D12GraphicsCommandList_OMSetRenderTargets(cl, rt_count, rt_count ? rtv_handles : NULL, FALSE,
							     has_ds ? &dsv_handle : NULL);
		for (i = 0; i < rt_count; i++) {
			if (rt_begin[i] == DX12_RENDER_PASS_BEGIN_CLEAR)
				ID3D12GraphicsCommandList_ClearRenderTargetView(cl, rtv_handles[i], rt_clear[i], 0,
										NULL);
		}
		if (has_ds && src_ds) {
			D3D12_CLEAR_FLAGS cf = (D3D12_CLEAR_FLAGS)0;
			if (src_ds->depth_begin_access == DX12_RENDER_PASS_BEGIN_CLEAR)
				cf |= D3D12_CLEAR_FLAG_DEPTH;
			if (src_ds->stencil_begin_access == DX12_RENDER_PASS_BEGIN_CLEAR)
				cf |= D3D12_CLEAR_FLAG_STENCIL;
			if (cf != (D3D12_CLEAR_FLAGS)0)
				ID3D12GraphicsCommandList_ClearDepthStencilView(cl, dsv_handle, cf,
										src_ds->depth_clear_value.depth,
										src_ds->stencil_clear_value.stencil, 0,
										NULL);
		}
		st->render_pass_active = 0;
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_end_render_pass)(uint64_t cmd_list)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (g_dx12_state_closed) {
		dx12_note_guard_drop("EndRenderPass", "command list closed");
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(cl);
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_om_set_blend_factor)(uint64_t cmd_list, uint64_t p_rgba)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	const FLOAT *rgba = (const FLOAT *)(uintptr_t)p_rgba;
	struct dx12_cmd_state *st;
	if (!cl || !rgba)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (g_dx12_state_closed) {
		dx12_note_guard_drop("OMSetBlendFactor", "command list closed");
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	st = dx12_state_for(cmd_list);
	if (st->blend_valid && memcmp(st->blend, rgba, sizeof st->blend) == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	memcpy(st->blend, rgba, sizeof st->blend);
	st->blend_valid = 1;
	ID3D12GraphicsCommandList_OMSetBlendFactor(cl, rgba);
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_om_set_stencil_ref)(uint64_t cmd_list, uint32_t stencil_ref)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	struct dx12_cmd_state *st;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (g_dx12_state_closed) {
		dx12_note_guard_drop("OMSetStencilRef", "command list closed");
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	st = dx12_state_for(cmd_list);
	if (st->stencil_valid && st->stencil_back_valid && st->stencil_ref == stencil_ref &&
	    st->stencil_back_ref == stencil_ref) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	st->stencil_ref = stencil_ref;
	st->stencil_back_ref = stencil_ref;
	st->stencil_valid = 1;
	st->stencil_back_valid = 1;
	ID3D12GraphicsCommandList_OMSetStencilRef(cl, stencil_ref);
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_om_set_front_and_back_stencil_ref)(uint64_t cmd_list, uint32_t front_ref,
	uint32_t back_ref)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	struct dx12_cmd_state *st;
	Dx12GraphicsCommandList8Compat *cl8 = NULL;
	if (!cl)
		return;
	if (!CTIL_N(host_dx12_on)(dx12_cap_hash("independent-stencil-ref-mask")) ||
	    !CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList8::OMSetFrontAndBackStencilRef"))) {
		CTIL_N(host_dx12_cmd_om_set_stencil_ref)(cmd_list, front_ref);
		return;
	}
	CTIL_N(dx12_cmd_lock)();
	if (g_dx12_state_closed) {
		dx12_note_guard_drop("OMSetFrontAndBackStencilRef", "command list closed");
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	st = dx12_state_for(cmd_list);
	if (st->stencil_valid && st->stencil_back_valid && st->stencil_ref == front_ref &&
	    st->stencil_back_ref == back_ref) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	if (SUCCEEDED(ID3D12GraphicsCommandList_QueryInterface(cl, &DX12_IID_ID3D12GraphicsCommandList8,
							       (void **)&cl8)) &&
	    cl8) {
		cl8->lpVtbl->OMSetFrontAndBackStencilRef(cl8, front_ref, back_ref);
		cl8->lpVtbl->base.Release((ID3D12GraphicsCommandList7 *)cl8);
		st->stencil_ref = front_ref;
		st->stencil_back_ref = back_ref;
		st->stencil_valid = 1;
		st->stencil_back_valid = 1;
	} else {
		st->stencil_ref = front_ref;
		st->stencil_back_ref = front_ref;
		st->stencil_valid = 1;
		st->stencil_back_valid = 1;
		ID3D12GraphicsCommandList_OMSetStencilRef(cl, front_ref);
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_om_set_depth_bounds)(uint64_t cmd_list, float depth_min, float depth_max)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	struct dx12_cmd_state *st;
	ID3D12GraphicsCommandList1 *cl1 = NULL;
	if (!cl)
		return;
	if (!CTIL_N(host_dx12_on)(dx12_cap_hash("depth-bounds-test")) ||
	    !CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList1::OMSetDepthBounds")))
		return;
	CTIL_N(dx12_cmd_lock)();
	if (g_dx12_state_closed) {
		dx12_note_guard_drop("OMSetDepthBounds", "command list closed");
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	st = dx12_state_for(cmd_list);
	if (st->depth_bounds_valid &&
	    memcmp(&st->depth_bounds_min, &depth_min, sizeof depth_min) == 0 &&
	    memcmp(&st->depth_bounds_max, &depth_max, sizeof depth_max) == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	if (SUCCEEDED(ID3D12GraphicsCommandList_QueryInterface(cl, &IID_ID3D12GraphicsCommandList1,
							       (void **)&cl1)) &&
	    cl1) {
		ID3D12GraphicsCommandList1_OMSetDepthBounds(cl1, depth_min, depth_max);
		ID3D12GraphicsCommandList1_Release(cl1);
		st->depth_bounds_min = depth_min;
		st->depth_bounds_max = depth_max;
		st->depth_bounds_valid = 1;
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_rs_set_depth_bias)(uint64_t cmd_list, float depth_bias, float depth_bias_clamp,
	float slope_scaled_depth_bias)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	struct dx12_cmd_state *st;
	Dx12GraphicsCommandList9Compat *cl9 = NULL;
	if (!cl)
		return;
	if (!CTIL_N(host_dx12_on)(dx12_cap_hash("dynamic-depth-bias")) ||
	    !CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList9::RSSetDepthBias")))
		return;
	CTIL_N(dx12_cmd_lock)();
	if (g_dx12_state_closed) {
		dx12_note_guard_drop("RSSetDepthBias", "command list closed");
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	st = dx12_state_for(cmd_list);
	if (st->depth_bias_valid &&
	    memcmp(&st->depth_bias, &depth_bias, sizeof depth_bias) == 0 &&
	    memcmp(&st->depth_bias_clamp, &depth_bias_clamp, sizeof depth_bias_clamp) == 0 &&
	    memcmp(&st->slope_scaled_depth_bias, &slope_scaled_depth_bias, sizeof slope_scaled_depth_bias) == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	if (SUCCEEDED(ID3D12GraphicsCommandList_QueryInterface(cl, &DX12_IID_ID3D12GraphicsCommandList9,
							       (void **)&cl9)) &&
	    cl9) {
		cl9->lpVtbl->RSSetDepthBias(cl9, depth_bias, depth_bias_clamp, slope_scaled_depth_bias);
		cl9->lpVtbl->base.base.Release((ID3D12GraphicsCommandList7 *)cl9);
		st->depth_bias = depth_bias;
		st->depth_bias_clamp = depth_bias_clamp;
		st->slope_scaled_depth_bias = slope_scaled_depth_bias;
		st->depth_bias_valid = 1;
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_ia_set_primitive_topology)(uint64_t cmd_list, uint32_t topology)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	struct dx12_cmd_state *st;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (g_dx12_state_closed) {
		dx12_note_guard_drop("IASetPrimitiveTopology", "command list closed");
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	st = dx12_state_for(cmd_list);
	if (st->topology_valid && st->topology == topology) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	st->topology = topology;
	st->topology_valid = 1;
	ID3D12GraphicsCommandList_IASetPrimitiveTopology(cl, (D3D12_PRIMITIVE_TOPOLOGY)topology);
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_ia_set_vertex_buffers)(uint64_t cmd_list, uint32_t start_slot, uint32_t count,
	uint64_t p_views)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed)
		ID3D12GraphicsCommandList_IASetVertexBuffers(cl, start_slot, count,
							     (const D3D12_VERTEX_BUFFER_VIEW *)(uintptr_t)p_views);
	else
		dx12_note_guard_drop("IASetVertexBuffers", "command list closed");
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_ia_set_index_buffer)(uint64_t cmd_list, uint64_t p_view)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed)
		ID3D12GraphicsCommandList_IASetIndexBuffer(cl, (const D3D12_INDEX_BUFFER_VIEW *)(uintptr_t)p_view);
	else
		dx12_note_guard_drop("IASetIndexBuffer", "command list closed");
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_ia_set_index_buffer_strip_cut_value)(uint64_t cmd_list, uint32_t strip_cut_value)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	struct dx12_cmd_state *st;
	Dx12GraphicsCommandList9Compat *cl9 = NULL;
	if (!cl)
		return;
	if (!CTIL_N(host_dx12_on)(dx12_cap_hash("dynamic-index-buffer-strip-cut")) ||
	    !CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList9::IASetIndexBufferStripCutValue")))
		return;
	if (strip_cut_value > 2u)
		strip_cut_value = (uint32_t)D3D12_INDEX_BUFFER_STRIP_CUT_VALUE_DISABLED;
	CTIL_N(dx12_cmd_lock)();
	if (g_dx12_state_closed) {
		dx12_note_guard_drop("IASetIndexBufferStripCutValue", "command list closed");
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	st = dx12_state_for(cmd_list);
	if (st->strip_cut_valid && st->strip_cut_value == strip_cut_value) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	if (SUCCEEDED(ID3D12GraphicsCommandList_QueryInterface(cl, &DX12_IID_ID3D12GraphicsCommandList9,
							       (void **)&cl9)) &&
	    cl9) {
		cl9->lpVtbl->IASetIndexBufferStripCutValue(cl9,
							   (D3D12_INDEX_BUFFER_STRIP_CUT_VALUE)strip_cut_value);
		cl9->lpVtbl->base.base.Release((ID3D12GraphicsCommandList7 *)cl9);
		st->strip_cut_value = strip_cut_value;
		st->strip_cut_valid = 1;
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_set_predication)(uint64_t cmd_list, uint64_t buffer, uint64_t aligned_buffer_offset,
	uint32_t operation)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl)
		return;
	if (!CTIL_N(host_dx12_on)(dx12_cap_hash("set-predication")) ||
	    !CTIL_N(host_dx12_on)(dx12_cap_hash("ID3D12GraphicsCommandList::SetPredication")))
		return;
	if (!buffer) {
		aligned_buffer_offset = 0;
		operation = (uint32_t)D3D12_PREDICATION_OP_EQUAL_ZERO;
	} else if (operation > (uint32_t)D3D12_PREDICATION_OP_NOT_EQUAL_ZERO) {
		operation = (uint32_t)D3D12_PREDICATION_OP_EQUAL_ZERO;
	}
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed) {
		CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
		ID3D12GraphicsCommandList_SetPredication(cl, (ID3D12Resource *)(uintptr_t)buffer,
							 aligned_buffer_offset, (D3D12_PREDICATION_OP)operation);
	} else {
		dx12_note_guard_drop("SetPredication", "command list closed");
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_clear_render_target_view)(uint64_t cmd_list, uint64_t rtv_cpu, uint64_t p_rgba,
	uint32_t rect_count, uint64_t p_rects)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	D3D12_CPU_DESCRIPTOR_HANDLE h;
	if (!cl || !p_rgba)
		return;
	h.ptr = (SIZE_T)rtv_cpu;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed) {
		CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
		ID3D12GraphicsCommandList_ClearRenderTargetView(cl, h, (const FLOAT *)(uintptr_t)p_rgba, rect_count,
								(const D3D12_RECT *)(uintptr_t)p_rects);
	} else {
		dx12_note_guard_drop("ClearRenderTargetView", "command list closed");
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_clear_depth_stencil_view)(uint64_t cmd_list, uint64_t dsv_cpu, uint32_t flags, float depth,
	uint8_t stencil, uint32_t rect_count, uint64_t p_rects)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	D3D12_CPU_DESCRIPTOR_HANDLE h;
	if (!cl)
		return;
	h.ptr = (SIZE_T)dsv_cpu;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed) {
		CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
		ID3D12GraphicsCommandList_ClearDepthStencilView(cl, h, (D3D12_CLEAR_FLAGS)flags, depth, stencil,
								rect_count, (const D3D12_RECT *)(uintptr_t)p_rects);
	} else {
		dx12_note_guard_drop("ClearDepthStencilView", "command list closed");
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_resource_barrier_transition)(uint64_t cmd_list, uint64_t resource, uint32_t state_before,
	uint32_t state_after, uint32_t subresource)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	D3D12_RESOURCE_BARRIER b;
	if (!cl || !resource || state_before == state_after)
		return;
	memset(&b, 0, sizeof b);
	b.Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
	b.Flags = D3D12_RESOURCE_BARRIER_FLAG_NONE;
	b.Transition.pResource = (ID3D12Resource *)(uintptr_t)resource;
	b.Transition.Subresource = subresource;
	b.Transition.StateBefore = (D3D12_RESOURCE_STATES)state_before;
	b.Transition.StateAfter = (D3D12_RESOURCE_STATES)state_after;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed) {
		CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
		ID3D12GraphicsCommandList_ResourceBarrier(cl, 1, &b);
	} else {
		dx12_note_guard_drop("ResourceBarrier(transition)", "command list closed");
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_resource_barrier_uav)(uint64_t cmd_list, uint64_t resource)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	D3D12_RESOURCE_BARRIER b;
	if (!cl)
		return;
	memset(&b, 0, sizeof b);
	b.Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
	b.Flags = D3D12_RESOURCE_BARRIER_FLAG_NONE;
	b.UAV.pResource = (ID3D12Resource *)(uintptr_t)resource;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed) {
		CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
		ID3D12GraphicsCommandList_ResourceBarrier(cl, 1, &b);
	} else {
		dx12_note_guard_drop("ResourceBarrier(uav)", "command list closed");
	}
	CTIL_N(dx12_cmd_unlock)();
}

static D3D12_RESOURCE_STATES dx12_layout_to_legacy_state(uint32_t layout)
{
	switch (layout) {
	case DX12_BARRIER_LAYOUT_GENERIC_READ:
		return D3D12_RESOURCE_STATE_GENERIC_READ;
	case DX12_BARRIER_LAYOUT_RENDER_TARGET:
		return D3D12_RESOURCE_STATE_RENDER_TARGET;
	case DX12_BARRIER_LAYOUT_UNORDERED_ACCESS:
		return D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	case DX12_BARRIER_LAYOUT_DEPTH_STENCIL_WRITE:
		return D3D12_RESOURCE_STATE_DEPTH_WRITE;
	case DX12_BARRIER_LAYOUT_DEPTH_STENCIL_READ:
		return D3D12_RESOURCE_STATE_DEPTH_READ;
	case DX12_BARRIER_LAYOUT_SHADER_RESOURCE:
		return D3D12_RESOURCE_STATE_PIXEL_SHADER_RESOURCE | D3D12_RESOURCE_STATE_NON_PIXEL_SHADER_RESOURCE;
	case DX12_BARRIER_LAYOUT_COPY_SOURCE:
		return D3D12_RESOURCE_STATE_COPY_SOURCE;
	case DX12_BARRIER_LAYOUT_COPY_DEST:
		return D3D12_RESOURCE_STATE_COPY_DEST;
	case DX12_BARRIER_LAYOUT_RESOLVE_SOURCE:
		return D3D12_RESOURCE_STATE_RESOLVE_SOURCE;
	case DX12_BARRIER_LAYOUT_RESOLVE_DEST:
		return D3D12_RESOURCE_STATE_RESOLVE_DEST;
	case DX12_BARRIER_LAYOUT_SHADING_RATE_SOURCE:
		return D3D12_RESOURCE_STATE_SHADING_RATE_SOURCE;
	case DX12_BARRIER_LAYOUT_DIRECT_QUEUE_GENERIC_READ:
		return D3D12_RESOURCE_STATE_DEPTH_READ | D3D12_RESOURCE_STATE_PIXEL_SHADER_RESOURCE |
		       D3D12_RESOURCE_STATE_NON_PIXEL_SHADER_RESOURCE | D3D12_RESOURCE_STATE_COPY_SOURCE;
	case DX12_BARRIER_LAYOUT_COMMON:
	case DX12_BARRIER_LAYOUT_UNDEFINED:
	default:
		return D3D12_RESOURCE_STATE_COMMON;
	}
}

void CTIL_N(host_dx12_cmd_barrier_global)(uint64_t cmd_list, uint32_t sync_before, uint32_t sync_after,
	uint32_t access_before, uint32_t access_after)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	D3D12_GLOBAL_BARRIER gb;
	D3D12_BARRIER_GROUP grp;
	if (!cl)
		return;
	memset(&gb, 0, sizeof gb);
	gb.SyncBefore = (D3D12_BARRIER_SYNC)sync_before;
	gb.SyncAfter = (D3D12_BARRIER_SYNC)sync_after;
	gb.AccessBefore = (D3D12_BARRIER_ACCESS)access_before;
	gb.AccessAfter = (D3D12_BARRIER_ACCESS)access_after;
	memset(&grp, 0, sizeof grp);
	grp.Type = D3D12_BARRIER_TYPE_GLOBAL;
	grp.NumBarriers = 1u;
	grp.pGlobalBarriers = &gb;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed) {
		CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
		if (!CTIL_N(dx12_cmd_emit_enhanced_barriers)(cl, 1u, &grp)) {
			D3D12_RESOURCE_BARRIER lb;
			memset(&lb, 0, sizeof lb);
			lb.Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
			lb.Flags = D3D12_RESOURCE_BARRIER_FLAG_NONE;
			lb.UAV.pResource = NULL;
			ID3D12GraphicsCommandList_ResourceBarrier(cl, 1u, &lb);
		}
	} else {
		dx12_note_guard_drop("Barrier(global)", "command list closed");
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_barrier_buffer)(uint64_t cmd_list, uint64_t resource, uint32_t sync_before,
	uint32_t sync_after, uint32_t access_before, uint32_t access_after, uint64_t offset, uint64_t size)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	D3D12_BUFFER_BARRIER bb;
	D3D12_BARRIER_GROUP grp;
	if (!cl || !resource)
		return;
	memset(&bb, 0, sizeof bb);
	bb.SyncBefore = (D3D12_BARRIER_SYNC)sync_before;
	bb.SyncAfter = (D3D12_BARRIER_SYNC)sync_after;
	bb.AccessBefore = (D3D12_BARRIER_ACCESS)access_before;
	bb.AccessAfter = (D3D12_BARRIER_ACCESS)access_after;
	bb.pResource = (ID3D12Resource *)(uintptr_t)resource;
	bb.Offset = offset;
	bb.Size = size;
	memset(&grp, 0, sizeof grp);
	grp.Type = D3D12_BARRIER_TYPE_BUFFER;
	grp.NumBarriers = 1u;
	grp.pBufferBarriers = &bb;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed) {
		CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
		if (!CTIL_N(dx12_cmd_emit_enhanced_barriers)(cl, 1u, &grp)) {
			D3D12_RESOURCE_BARRIER lb;
			memset(&lb, 0, sizeof lb);
			lb.Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
			lb.Flags = D3D12_RESOURCE_BARRIER_FLAG_NONE;
			lb.UAV.pResource = ((access_before & DX12_BARRIER_ACCESS_UNORDERED_ACCESS) &&
					    (access_after & DX12_BARRIER_ACCESS_UNORDERED_ACCESS))
						   ? (ID3D12Resource *)(uintptr_t)resource
						   : NULL;
			ID3D12GraphicsCommandList_ResourceBarrier(cl, 1u, &lb);
		}
	} else {
		dx12_note_guard_drop("Barrier(buffer)", "command list closed");
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_barrier_texture)(uint64_t cmd_list, uint64_t resource, uint32_t sync_before,
	uint32_t sync_after, uint32_t access_before, uint32_t access_after, uint32_t layout_before,
	uint32_t layout_after, uint32_t first_mip, uint32_t num_mips, uint32_t first_slice, uint32_t num_slices,
	uint32_t first_plane, uint32_t num_planes, uint32_t flags)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	D3D12_TEXTURE_BARRIER tb;
	D3D12_BARRIER_GROUP grp;
	if (!cl || !resource)
		return;
	memset(&tb, 0, sizeof tb);
	tb.SyncBefore = (D3D12_BARRIER_SYNC)sync_before;
	tb.SyncAfter = (D3D12_BARRIER_SYNC)sync_after;
	tb.AccessBefore = (D3D12_BARRIER_ACCESS)access_before;
	tb.AccessAfter = (D3D12_BARRIER_ACCESS)access_after;
	tb.LayoutBefore = (D3D12_BARRIER_LAYOUT)layout_before;
	tb.LayoutAfter = (D3D12_BARRIER_LAYOUT)layout_after;
	tb.pResource = (ID3D12Resource *)(uintptr_t)resource;
	tb.Subresources.IndexOrFirstMipLevel = first_mip;
	tb.Subresources.NumMipLevels = num_mips;
	tb.Subresources.FirstArraySlice = first_slice;
	tb.Subresources.NumArraySlices = num_slices;
	tb.Subresources.FirstPlane = first_plane;
	tb.Subresources.NumPlanes = num_planes;
	tb.Flags = (D3D12_TEXTURE_BARRIER_FLAGS)flags;
	memset(&grp, 0, sizeof grp);
	grp.Type = D3D12_BARRIER_TYPE_TEXTURE;
	grp.NumBarriers = 1u;
	grp.pTextureBarriers = &tb;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed) {
		int is_simul = (ID3D12Resource_GetDesc(tb.pResource).Flags &
				D3D12_RESOURCE_FLAG_ALLOW_SIMULTANEOUS_ACCESS) != 0;
		CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
		if (is_simul || !CTIL_N(dx12_cmd_emit_enhanced_barriers)(cl, 1u, &grp)) {
			D3D12_RESOURCE_STATES sb = dx12_layout_to_legacy_state(layout_before);
			D3D12_RESOURCE_STATES sa = dx12_layout_to_legacy_state(layout_after);
			D3D12_RESOURCE_BARRIER lb;
			memset(&lb, 0, sizeof lb);
			lb.Flags = D3D12_RESOURCE_BARRIER_FLAG_NONE;
			if (sb != sa) {
				lb.Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
				lb.Transition.pResource = (ID3D12Resource *)(uintptr_t)resource;
				lb.Transition.Subresource =
					(num_mips == 0u) ? first_mip : D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
				lb.Transition.StateBefore = sb;
				lb.Transition.StateAfter = sa;
				ID3D12GraphicsCommandList_ResourceBarrier(cl, 1u, &lb);
			} else if ((access_before & DX12_BARRIER_ACCESS_UNORDERED_ACCESS) ||
				   (access_after & DX12_BARRIER_ACCESS_UNORDERED_ACCESS)) {
				lb.Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
				lb.UAV.pResource = (ID3D12Resource *)(uintptr_t)resource;
				ID3D12GraphicsCommandList_ResourceBarrier(cl, 1u, &lb);
			}
		}
	} else {
		dx12_note_guard_drop("Barrier(texture)", "command list closed");
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_draw_instanced)(uint64_t cmd_list, uint32_t vertex_count, uint32_t instance_count,
	uint32_t start_vertex, uint32_t start_instance)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (cl) {
		CTIL_N(dx12_cmd_lock)();
		if (dx12_cmd_has_graphics_pso(cmd_list)) {
			CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
			ID3D12GraphicsCommandList_DrawInstanced(cl, vertex_count, instance_count, start_vertex,
								start_instance);
		} else {
			dx12_note_guard_drop("DrawInstanced", dx12_pso_drop_reason(cmd_list));
		}
		CTIL_N(dx12_cmd_unlock)();
	}
}

void CTIL_N(host_dx12_cmd_draw_indexed_instanced)(uint64_t cmd_list, uint32_t index_count, uint32_t instance_count,
	uint32_t start_index, int32_t base_vertex, uint32_t start_instance)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (cl) {
		CTIL_N(dx12_cmd_lock)();
		if (dx12_cmd_has_graphics_pso(cmd_list)) {
			CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
			ID3D12GraphicsCommandList_DrawIndexedInstanced(cl, index_count, instance_count, start_index,
								       base_vertex, start_instance);
		} else {
			dx12_note_guard_drop("DrawIndexedInstanced", dx12_pso_drop_reason(cmd_list));
		}
		CTIL_N(dx12_cmd_unlock)();
	}
}

void CTIL_N(host_dx12_cmd_dispatch)(uint64_t cmd_list, uint32_t gx, uint32_t gy, uint32_t gz)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed) {
		CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
		ID3D12GraphicsCommandList_Dispatch(cl, gx, gy, gz);
	} else {
		dx12_note_guard_drop("Dispatch", "command list closed");
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_copy_buffer_region)(uint64_t cmd_list, uint64_t dst, uint64_t dst_off, uint64_t src,
	uint64_t src_off, uint64_t bytes)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl || !dst || !src)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed) {
		CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
		ID3D12GraphicsCommandList_CopyBufferRegion(cl, (ID3D12Resource *)(uintptr_t)dst, dst_off,
							   (ID3D12Resource *)(uintptr_t)src, src_off, bytes);
	} else {
		dx12_note_guard_drop("CopyBufferRegion", "command list closed");
	}
	CTIL_N(dx12_cmd_unlock)();
}

static void fill_copy_loc(D3D12_TEXTURE_COPY_LOCATION *out, const Dx12TextureCopyLoc *in)
{
	memset(out, 0, sizeof *out);
	out->pResource = (ID3D12Resource *)(uintptr_t)in->resource;
	if (in->is_footprint) {
		out->Type = D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT;
		out->PlacedFootprint.Offset = in->offset;
		out->PlacedFootprint.Footprint.Format = (DXGI_FORMAT)in->format;
		out->PlacedFootprint.Footprint.Width = in->width;
		out->PlacedFootprint.Footprint.Height = in->height;
		out->PlacedFootprint.Footprint.Depth = in->depth ? in->depth : 1u;
		out->PlacedFootprint.Footprint.RowPitch = in->row_pitch;
	} else {
		out->Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
		out->SubresourceIndex = in->subresource_index;
	}
}

void CTIL_N(host_dx12_cmd_copy_texture_region)(uint64_t cmd_list, uint64_t p_dst, uint32_t dst_x, uint32_t dst_y,
	uint32_t dst_z, uint64_t p_src, uint64_t p_src_box)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	const Dx12TextureCopyLoc *in_dst = (const Dx12TextureCopyLoc *)(uintptr_t)p_dst;
	const Dx12TextureCopyLoc *in_src = (const Dx12TextureCopyLoc *)(uintptr_t)p_src;
	D3D12_TEXTURE_COPY_LOCATION dst, src;
	D3D12_BOX box;
	if (!cl || !in_dst || !in_src)
		return;
	fill_copy_loc(&dst, in_dst);
	fill_copy_loc(&src, in_src);
	if (p_src_box) {
		const Dx12Box *b = (const Dx12Box *)(uintptr_t)p_src_box;
		box.left = b->left;
		box.top = b->top;
		box.front = b->front;
		box.right = b->right;
		box.bottom = b->bottom;
		box.back = b->back;
	}
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed) {
		CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
		ID3D12GraphicsCommandList_CopyTextureRegion(cl, &dst, dst_x, dst_y, dst_z, &src,
							    p_src_box ? &box : NULL);
	} else {
		dx12_note_guard_drop("CopyTextureRegion", "command list closed");
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12_cmd_copy_resource)(uint64_t cmd_list, uint64_t dst, uint64_t src)
{
	ID3D12GraphicsCommandList *cl = (ID3D12GraphicsCommandList *)(uintptr_t)cmd_list;
	if (!cl || !dst || !src)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!g_dx12_state_closed) {
		CTIL_N(dx12p_flush_barriers_for_cmd)(cl);
		ID3D12GraphicsCommandList_CopyResource(cl, (ID3D12Resource *)(uintptr_t)dst,
						       (ID3D12Resource *)(uintptr_t)src);
	} else {
		dx12_note_guard_drop("CopyResource", "command list closed");
	}
	CTIL_N(dx12_cmd_unlock)();
}
