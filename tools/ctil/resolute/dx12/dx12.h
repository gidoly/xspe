/* dx12.h - the dx12 resolute: Direct3D 12 commands and presenter device layer.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Pure C99 header included by generated C (ctil --emit ... -R win32,dx12)
 * and standalone C tests. D3D12 / DXGI / Win32 COM details live strictly
 * in dx12.c and present.c (compiled with -std=c99 -Wall -Wextra -Werror).
 *
 * Handles and COM interfaces are passed as uint64_t; enums, flags and
 * booleans as uint32_t; HRESULT / error statuses as int32_t.
 */
#ifndef CTIL_DX12_H
#define CTIL_DX12_H

#include <stdint.h>

#include "ctilrt.h"

/* ---- DXGI / D3D12 ABI constants (checked against d3d12.h in dx12.c) ---------------------------- */

enum {
	DX12_FORMAT_UNKNOWN = 0,
	DX12_FORMAT_R32G32B32A32_FLOAT = 2,
	DX12_FORMAT_R32G32B32_FLOAT = 6,
	DX12_FORMAT_R32G32_FLOAT = 16,
	DX12_FORMAT_D32_FLOAT_S8X24_UINT = 20,
	DX12_FORMAT_R8G8B8A8_UNORM = 28,
	DX12_FORMAT_R8G8B8A8_UNORM_SRGB = 29,
	DX12_FORMAT_D32_FLOAT = 40,
	DX12_FORMAT_R32_UINT = 42,
	DX12_FORMAT_D24_UNORM_S8_UINT = 45,
	DX12_FORMAT_D16_UNORM = 55,
	DX12_FORMAT_R16_UINT = 57,
	DX12_FORMAT_B8G8R8A8_UNORM = 87,
	DX12_FORMAT_B8G8R8A8_UNORM_SRGB = 91
};

enum {
	DX12_HEAP_TYPE_DEFAULT = 1,
	DX12_HEAP_TYPE_UPLOAD = 2,
	DX12_HEAP_TYPE_READBACK = 3,
	DX12_HEAP_TYPE_CUSTOM = 4
};

enum {
	DX12_HEAP_FLAG_NONE = 0x0,
	DX12_HEAP_FLAG_SHARED = 0x1
};

enum {
	DX12_SHARED_KIND_RESOURCE = 0,
	DX12_SHARED_KIND_HEAP = 1,
	DX12_SHARED_KIND_FENCE = 2
};

enum {
	DX12_COMMAND_LIST_TYPE_DIRECT = 0,
	DX12_COMMAND_LIST_TYPE_BUNDLE = 1,
	DX12_COMMAND_LIST_TYPE_COMPUTE = 2,
	DX12_COMMAND_LIST_TYPE_COPY = 3
};

enum {
	DX12_DESCRIPTOR_HEAP_TYPE_CBV_SRV_UAV = 0,
	DX12_DESCRIPTOR_HEAP_TYPE_SAMPLER = 1,
	DX12_DESCRIPTOR_HEAP_TYPE_RTV = 2,
	DX12_DESCRIPTOR_HEAP_TYPE_DSV = 3
};

enum {
	DX12_DESCRIPTOR_HEAP_FLAG_NONE = 0x0,
	DX12_DESCRIPTOR_HEAP_FLAG_SHADER_VISIBLE = 0x1
};

enum {
	DX12_RESOURCE_STATE_COMMON = 0x0,
	DX12_RESOURCE_STATE_VERTEX_AND_CONSTANT_BUFFER = 0x1,
	DX12_RESOURCE_STATE_INDEX_BUFFER = 0x2,
	DX12_RESOURCE_STATE_RENDER_TARGET = 0x4,
	DX12_RESOURCE_STATE_UNORDERED_ACCESS = 0x8,
	DX12_RESOURCE_STATE_DEPTH_WRITE = 0x10,
	DX12_RESOURCE_STATE_DEPTH_READ = 0x20,
	DX12_RESOURCE_STATE_NON_PIXEL_SHADER_RESOURCE = 0x40,
	DX12_RESOURCE_STATE_PIXEL_SHADER_RESOURCE = 0x80,
	DX12_RESOURCE_STATE_PREDICATION = 0x200,
	DX12_RESOURCE_STATE_COPY_DEST = 0x400,
	DX12_RESOURCE_STATE_COPY_SOURCE = 0x800,
	DX12_RESOURCE_STATE_GENERIC_READ = 0x1 | 0x2 | 0x40 | 0x80 | 0x200 | 0x800,
	DX12_RESOURCE_STATE_ALL_SHADER_RESOURCE = 0x40 | 0x80
};

enum {
	DX12_RESOURCE_FLAG_NONE = 0x0,
	DX12_RESOURCE_FLAG_ALLOW_RENDER_TARGET = 0x1,
	DX12_RESOURCE_FLAG_ALLOW_DEPTH_STENCIL = 0x2,
	DX12_RESOURCE_FLAG_ALLOW_UNORDERED_ACCESS = 0x4,
	DX12_RESOURCE_FLAG_DENY_SHADER_RESOURCE = 0x8,
	DX12_RESOURCE_FLAG_ALLOW_SIMULTANEOUS_ACCESS = 0x20
};

enum {
	DX12_PRIMITIVE_TOPOLOGY_POINTLIST = 1,
	DX12_PRIMITIVE_TOPOLOGY_LINELIST = 2,
	DX12_PRIMITIVE_TOPOLOGY_LINESTRIP = 3,
	DX12_PRIMITIVE_TOPOLOGY_TRIANGLELIST = 4,
	DX12_PRIMITIVE_TOPOLOGY_TRIANGLESTRIP = 5
};

enum {
	DX12_PRIMITIVE_TOPOLOGY_TYPE_UNDEFINED = 0,
	DX12_PRIMITIVE_TOPOLOGY_TYPE_POINT = 1,
	DX12_PRIMITIVE_TOPOLOGY_TYPE_LINE = 2,
	DX12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE = 3,
	DX12_PRIMITIVE_TOPOLOGY_TYPE_PATCH = 4
};

enum {
	DX12_FILL_MODE_WIREFRAME = 2,
	DX12_FILL_MODE_SOLID = 3
};

enum {
	DX12_PREDICATION_OP_EQUAL_ZERO = 0,
	DX12_PREDICATION_OP_NOT_EQUAL_ZERO = 1
};

enum {
	DX12_CULL_MODE_NONE = 1,
	DX12_CULL_MODE_FRONT = 2,
	DX12_CULL_MODE_BACK = 3
};

enum {
	DX12_COMPARISON_FUNC_NEVER = 1,
	DX12_COMPARISON_FUNC_LESS = 2,
	DX12_COMPARISON_FUNC_EQUAL = 3,
	DX12_COMPARISON_FUNC_LESS_EQUAL = 4,
	DX12_COMPARISON_FUNC_GREATER = 5,
	DX12_COMPARISON_FUNC_NOT_EQUAL = 6,
	DX12_COMPARISON_FUNC_GREATER_EQUAL = 7,
	DX12_COMPARISON_FUNC_ALWAYS = 8
};

enum {
	DX12_STENCIL_OP_KEEP = 1,
	DX12_STENCIL_OP_ZERO = 2,
	DX12_STENCIL_OP_REPLACE = 3,
	DX12_STENCIL_OP_INCR_SAT = 4,
	DX12_STENCIL_OP_DECR_SAT = 5,
	DX12_STENCIL_OP_INVERT = 6,
	DX12_STENCIL_OP_INCR = 7,
	DX12_STENCIL_OP_DECR = 8
};

enum {
	DX12_BLEND_ZERO = 1,
	DX12_BLEND_ONE = 2,
	DX12_BLEND_SRC_COLOR = 3,
	DX12_BLEND_INV_SRC_COLOR = 4,
	DX12_BLEND_SRC_ALPHA = 5,
	DX12_BLEND_INV_SRC_ALPHA = 6,
	DX12_BLEND_DEST_ALPHA = 7,
	DX12_BLEND_INV_DEST_ALPHA = 8,
	DX12_BLEND_DEST_COLOR = 9,
	DX12_BLEND_INV_DEST_COLOR = 10
};

enum {
	DX12_BLEND_OP_ADD = 1,
	DX12_BLEND_OP_SUBTRACT = 2,
	DX12_BLEND_OP_REV_SUBTRACT = 3,
	DX12_BLEND_OP_MIN = 4,
	DX12_BLEND_OP_MAX = 5
};

enum {
	DX12_ROOT_PARAMETER_TYPE_DESCRIPTOR_TABLE = 0,
	DX12_ROOT_PARAMETER_TYPE_32BIT_CONSTANTS = 1,
	DX12_ROOT_PARAMETER_TYPE_CBV = 2,
	DX12_ROOT_PARAMETER_TYPE_SRV = 3,
	DX12_ROOT_PARAMETER_TYPE_UAV = 4
};

enum {
	DX12_DESCRIPTOR_RANGE_TYPE_SRV = 0,
	DX12_DESCRIPTOR_RANGE_TYPE_UAV = 1,
	DX12_DESCRIPTOR_RANGE_TYPE_CBV = 2,
	DX12_DESCRIPTOR_RANGE_TYPE_SAMPLER = 3
};

enum {
	DX12_SHADER_VISIBILITY_ALL = 0,
	DX12_SHADER_VISIBILITY_VERTEX = 1,
	DX12_SHADER_VISIBILITY_PIXEL = 5
};

enum {
	DX12_ROOT_SIGNATURE_FLAG_NONE = 0x0,
	DX12_ROOT_SIGNATURE_FLAG_ALLOW_INPUT_ASSEMBLER_INPUT_LAYOUT = 0x1
};

enum {
	DX12_FILTER_MIN_MAG_MIP_POINT = 0x0,
	DX12_FILTER_MIN_MAG_MIP_LINEAR = 0x15
};

enum {
	DX12_TEXTURE_ADDRESS_MODE_WRAP = 1,
	DX12_TEXTURE_ADDRESS_MODE_MIRROR = 2,
	DX12_TEXTURE_ADDRESS_MODE_CLAMP = 3,
	DX12_TEXTURE_ADDRESS_MODE_BORDER = 4
};

enum {
	DX12_INDEX_BUFFER_STRIP_CUT_VALUE_DISABLED = 0,
	DX12_INDEX_BUFFER_STRIP_CUT_VALUE_0xFFFF = 1,
	DX12_INDEX_BUFFER_STRIP_CUT_VALUE_0xFFFFFFFF = 2
};

enum {
	DX12_CLEAR_FLAG_DEPTH = 0x1,
	DX12_CLEAR_FLAG_STENCIL = 0x2
};

enum {
	DX12_BARRIER_SYNC_NONE = 0x0,
	DX12_BARRIER_SYNC_ALL = 0x1,
	DX12_BARRIER_SYNC_DRAW = 0x2,
	DX12_BARRIER_SYNC_INDEX_INPUT = 0x4,
	DX12_BARRIER_SYNC_VERTEX_SHADING = 0x8,
	DX12_BARRIER_SYNC_PIXEL_SHADING = 0x10,
	DX12_BARRIER_SYNC_DEPTH_STENCIL = 0x20,
	DX12_BARRIER_SYNC_RENDER_TARGET = 0x40,
	DX12_BARRIER_SYNC_COMPUTE_SHADING = 0x80,
	DX12_BARRIER_SYNC_RAYTRACING = 0x100,
	DX12_BARRIER_SYNC_COPY = 0x200,
	DX12_BARRIER_SYNC_RESOLVE = 0x400,
	DX12_BARRIER_SYNC_EXECUTE_INDIRECT = 0x800,
	DX12_BARRIER_SYNC_ALL_SHADING = 0x1000,
	DX12_BARRIER_SYNC_NON_PIXEL_SHADING = 0x2000,
	DX12_BARRIER_SYNC_CLEAR_UNORDERED_ACCESS_VIEW = 0x8000,
	DX12_BARRIER_SYNC_SPLIT = 0x80000000u
};

enum {
	DX12_BARRIER_ACCESS_COMMON = 0x0,
	DX12_BARRIER_ACCESS_VERTEX_BUFFER = 0x1,
	DX12_BARRIER_ACCESS_CONSTANT_BUFFER = 0x2,
	DX12_BARRIER_ACCESS_INDEX_BUFFER = 0x4,
	DX12_BARRIER_ACCESS_RENDER_TARGET = 0x8,
	DX12_BARRIER_ACCESS_UNORDERED_ACCESS = 0x10,
	DX12_BARRIER_ACCESS_DEPTH_STENCIL_WRITE = 0x20,
	DX12_BARRIER_ACCESS_DEPTH_STENCIL_READ = 0x40,
	DX12_BARRIER_ACCESS_SHADER_RESOURCE = 0x80,
	DX12_BARRIER_ACCESS_STREAM_OUTPUT = 0x100,
	DX12_BARRIER_ACCESS_INDIRECT_ARGUMENT = 0x200,
	DX12_BARRIER_ACCESS_COPY_DEST = 0x400,
	DX12_BARRIER_ACCESS_COPY_SOURCE = 0x800,
	DX12_BARRIER_ACCESS_RESOLVE_DEST = 0x1000,
	DX12_BARRIER_ACCESS_RESOLVE_SOURCE = 0x2000,
	DX12_BARRIER_ACCESS_SHADING_RATE_SOURCE = 0x10000,
	DX12_BARRIER_ACCESS_NO_ACCESS = 0x80000000u
};

enum {
	DX12_BARRIER_LAYOUT_UNDEFINED = 0xffffffffu,
	DX12_BARRIER_LAYOUT_COMMON = 0x0,
	DX12_BARRIER_LAYOUT_PRESENT = 0x0,
	DX12_BARRIER_LAYOUT_GENERIC_READ = 0x1,
	DX12_BARRIER_LAYOUT_RENDER_TARGET = 0x2,
	DX12_BARRIER_LAYOUT_UNORDERED_ACCESS = 0x3,
	DX12_BARRIER_LAYOUT_DEPTH_STENCIL_WRITE = 0x4,
	DX12_BARRIER_LAYOUT_DEPTH_STENCIL_READ = 0x5,
	DX12_BARRIER_LAYOUT_SHADER_RESOURCE = 0x6,
	DX12_BARRIER_LAYOUT_COPY_SOURCE = 0x7,
	DX12_BARRIER_LAYOUT_COPY_DEST = 0x8,
	DX12_BARRIER_LAYOUT_RESOLVE_SOURCE = 0x9,
	DX12_BARRIER_LAYOUT_RESOLVE_DEST = 0xa,
	DX12_BARRIER_LAYOUT_SHADING_RATE_SOURCE = 0xb,
	DX12_BARRIER_LAYOUT_DIRECT_QUEUE_GENERIC_READ = 0x13
};

enum {
	DX12_TEXTURE_BARRIER_FLAG_NONE = 0x0,
	DX12_TEXTURE_BARRIER_FLAG_DISCARD = 0x1
};

enum {
	DX12_RENDER_PASS_BEGIN_DISCARD = 0,
	DX12_RENDER_PASS_BEGIN_PRESERVE = 1,
	DX12_RENDER_PASS_BEGIN_CLEAR = 2,
	DX12_RENDER_PASS_BEGIN_NO_ACCESS = 3
};

enum {
	DX12_RENDER_PASS_END_DISCARD = 0,
	DX12_RENDER_PASS_END_PRESERVE = 1,
	DX12_RENDER_PASS_END_RESOLVE = 2,
	DX12_RENDER_PASS_END_NO_ACCESS = 3
};

enum {
	DX12_RENDER_PASS_FLAG_NONE = 0x0,
	DX12_RENDER_PASS_FLAG_ALLOW_UAV_WRITES = 0x1,
	DX12_RENDER_PASS_FLAG_SUSPENDING_PASS = 0x2,
	DX12_RENDER_PASS_FLAG_RESUMING_PASS = 0x4,
	DX12_RENDER_PASS_FLAG_BIND_READ_ONLY_DEPTH = 0x8,
	DX12_RENDER_PASS_FLAG_BIND_READ_ONLY_STENCIL = 0x10
};

/* ---- Pure C99 bridge descriptor structs ------------------------------------------------------- */

typedef struct Dx12Viewport {
	float top_left_x;
	float top_left_y;
	float width;
	float height;
	float min_depth;
	float max_depth;
} Dx12Viewport;

typedef struct Dx12Rect {
	int32_t left;
	int32_t top;
	int32_t right;
	int32_t bottom;
} Dx12Rect;

typedef struct Dx12Box {
	uint32_t left;
	uint32_t top;
	uint32_t front;
	uint32_t right;
	uint32_t bottom;
	uint32_t back;
} Dx12Box;

typedef struct Dx12VertexBufferView {
	uint64_t buffer_location;
	uint32_t size_in_bytes;
	uint32_t stride_in_bytes;
} Dx12VertexBufferView;

typedef struct Dx12IndexBufferView {
	uint64_t buffer_location;
	uint32_t size_in_bytes;
	uint32_t format;
} Dx12IndexBufferView;

typedef struct Dx12ClearValue {
	uint32_t format;
	float color[4];
	float depth;
	uint8_t stencil;
	uint8_t is_depth;
} Dx12ClearValue;

typedef struct Dx12RenderPassRtDesc {
	uint64_t cpu_descriptor;
	uint32_t begin_access;
	uint32_t end_access;
	Dx12ClearValue clear_value;
} Dx12RenderPassRtDesc;

typedef struct Dx12RenderPassDsDesc {
	uint64_t cpu_descriptor;
	uint32_t depth_begin_access;
	uint32_t stencil_begin_access;
	uint32_t depth_end_access;
	uint32_t stencil_end_access;
	Dx12ClearValue depth_clear_value;
	Dx12ClearValue stencil_clear_value;
} Dx12RenderPassDsDesc;

typedef struct Dx12InputElementDesc {
	const char *semantic_name;
	uint32_t semantic_index;
	uint32_t format;
	uint32_t input_slot;
	uint32_t aligned_byte_offset;
	uint32_t input_slot_class;
	uint32_t instance_data_step_rate;
} Dx12InputElementDesc;

typedef struct Dx12RtBlendDesc {
	uint8_t blend_enable;
	uint8_t logic_op_enable;
	uint32_t src_blend;
	uint32_t dest_blend;
	uint32_t blend_op;
	uint32_t src_blend_alpha;
	uint32_t dest_blend_alpha;
	uint32_t blend_op_alpha;
	uint32_t logic_op;
	uint8_t write_mask;
	uint8_t write_mask_none;
} Dx12RtBlendDesc;

typedef struct Dx12StencilOpDesc {
	uint32_t stencil_fail_op;
	uint32_t stencil_depth_fail_op;
	uint32_t stencil_pass_op;
	uint32_t stencil_func;
} Dx12StencilOpDesc;

typedef struct Dx12GraphicsPipelineDesc {
	uint64_t root_signature;
	const void *vs_bytecode;
	uint64_t vs_size;
	const void *ps_bytecode;
	uint64_t ps_size;
	const Dx12InputElementDesc *input_elements;
	uint32_t num_input_elements;
	uint32_t primitive_topology_type;
	uint32_t fill_mode;
	uint32_t cull_mode;
	uint8_t front_ccw;
	uint8_t depth_clip_disable;
	int32_t depth_bias;
	float depth_bias_clamp;
	float slope_scaled_depth_bias;
	uint8_t depth_enable;
	uint8_t depth_write;
	uint32_t depth_func;
	uint8_t stencil_enable;
	uint8_t stencil_read_mask;
	uint8_t stencil_read_mask_zero;
	uint8_t stencil_write_mask;
	uint8_t stencil_write_mask_zero;
	Dx12StencilOpDesc front_face;
	Dx12StencilOpDesc back_face;
	uint8_t alpha_to_coverage;
	uint8_t independent_blend;
	Dx12RtBlendDesc rt_blend[8];
	uint32_t sample_mask;
	uint32_t num_render_targets;
	uint32_t rtv_formats[8];
	uint32_t dsv_format;
	uint32_t sample_count;
	uint32_t ib_strip_cut_value;
	const void *hs_bytecode;
	uint64_t hs_size;
	const void *ds_bytecode;
	uint64_t ds_size;
	const void *gs_bytecode;
	uint64_t gs_size;
} Dx12GraphicsPipelineDesc;

typedef struct Dx12ComputePipelineDesc {
	uint64_t root_signature;
	const void *cs_bytecode;
	uint64_t cs_size;
} Dx12ComputePipelineDesc;

typedef struct Dx12DescriptorRangeDesc {
	uint32_t range_type;
	uint32_t num_descriptors;
	uint32_t base_shader_register;
	uint32_t register_space;
	uint32_t offset_from_table_start;
} Dx12DescriptorRangeDesc;

typedef struct Dx12RootParamDesc {
	uint32_t parameter_type;
	uint32_t shader_visibility;
	const Dx12DescriptorRangeDesc *ranges;
	uint32_t num_ranges;
	uint32_t shader_register;
	uint32_t register_space;
	uint32_t num_32bit_values;
} Dx12RootParamDesc;

typedef struct Dx12StaticSamplerDesc {
	uint32_t filter;
	uint32_t address_u;
	uint32_t address_v;
	uint32_t address_w;
	float mip_lod_bias;
	uint32_t max_anisotropy;
	uint32_t comparison_func;
	uint32_t border_color;
	float min_lod;
	float max_lod;
	uint32_t shader_register;
	uint32_t register_space;
	uint32_t shader_visibility;
} Dx12StaticSamplerDesc;

typedef struct Dx12RootSignatureDesc {
	const Dx12RootParamDesc *parameters;
	uint32_t num_parameters;
	const Dx12StaticSamplerDesc *static_samplers;
	uint32_t num_static_samplers;
	uint32_t flags;
} Dx12RootSignatureDesc;

typedef struct Dx12SamplerDesc {
	uint32_t filter;
	uint32_t address_u;
	uint32_t address_v;
	uint32_t address_w;
	float mip_lod_bias;
	uint32_t max_anisotropy;
	uint32_t comparison_func;
	float border_color[4];
	float min_lod;
	float max_lod;
} Dx12SamplerDesc;

typedef struct Dx12TextureCopyLoc {
	uint64_t resource;
	uint32_t is_footprint;
	uint32_t subresource_index;
	uint64_t offset;
	uint32_t format;
	uint32_t width;
	uint32_t height;
	uint32_t depth;
	uint32_t row_pitch;
} Dx12TextureCopyLoc;

/* ---- Arena & plan switch ----------------------------------------------------------------------- */

/* Probed D3D12 hardware capabilities populated by dx12_query_features() at device creation.
 * Pure C99 fixed-width layout so dx12.h stays independent of <d3d12.h>. */
typedef struct Dx12Features {
	uint32_t probed;
	/* D3D12_FEATURE_D3D12_OPTIONS (0) */
	uint32_t rovs;
	uint32_t conservative_rasterization_tier;
	uint32_t resource_binding_tier;
	uint32_t output_merger_logic_op;
	uint32_t ps_specified_stencil_ref;
	uint32_t vp_rt_array_index_no_gs;
	/* D3D12_FEATURE_D3D12_OPTIONS1 (8) */
	uint32_t wave_ops;
	uint32_t wave_lane_count_min;
	uint32_t wave_lane_count_max;
	uint32_t int64_shader_ops;
	/* D3D12_FEATURE_D3D12_OPTIONS2 (18) */
	uint32_t depth_bounds_test;
	uint32_t programmable_sample_positions_tier;
	/* D3D12_FEATURE_D3D12_OPTIONS3 (21) */
	uint32_t barycentrics;
	/* D3D12_FEATURE_D3D12_OPTIONS4 (23) */
	uint32_t native_16bit_shader_ops;
	/* D3D12_FEATURE_D3D12_OPTIONS5 (27) */
	uint32_t render_passes_tier;
	/* D3D12_FEATURE_D3D12_OPTIONS6 (30) */
	uint32_t variable_shading_rate_tier;
	/* D3D12_FEATURE_D3D12_OPTIONS7 (32) */
	uint32_t mesh_shader_tier;
	/* D3D12_FEATURE_D3D12_OPTIONS9 (37) */
	uint32_t atomic_int64_typed_resource;
	uint32_t atomic_int64_group_shared;
	/* D3D12_FEATURE_D3D12_OPTIONS12 (41) */
	uint32_t enhanced_barriers;
	/* D3D12_FEATURE_D3D12_OPTIONS13 (42) */
	uint32_t unrestricted_copy_pitch;
	uint32_t unrestricted_vertex_alignment;
	/* D3D12_FEATURE_D3D12_OPTIONS14 (43) */
	uint32_t independent_stencil_ref_mask;
	/* D3D12_FEATURE_D3D12_OPTIONS15 (44) */
	uint32_t dynamic_index_buffer_strip_cut;
	/* D3D12_FEATURE_D3D12_OPTIONS16 (45) */
	uint32_t dynamic_depth_bias;
	uint32_t gpu_upload_heap;
	/* D3D12_FEATURE_SHADER_MODEL (7): 0x51, 0x60..0x68 */
	uint32_t shader_model;
	/* D3D12_FEATURE_ROOT_SIGNATURE (12): 1 (1_0), 2 (1_1), 3 (1_2) */
	uint32_t root_signature_version;
	/* ID3D12Device2::CreatePipelineState (D3D12_PIPELINE_STATE_STREAM_DESC) */
	uint32_t pso_stream;
	/* D3D12_FEATURE_ARCHITECTURE1 / ARCHITECTURE (16 / 1) */
	uint32_t uma;
	uint32_t cc_uma;
} Dx12Features;

uint64_t CTIL_N(host_dx12_arena_base)(uint8_t *bytes);
uint32_t CTIL_N(host_dx12_on)(uint32_t key);
uint32_t CTIL_N(host_dx12_wave_lane_count_min)(void);
uint32_t CTIL_N(host_dx12_wave_lane_count_max)(void);
const Dx12Features *CTIL_N(dx12_features)(void);
void CTIL_N(dx12_features_set)(const Dx12Features *features);

/* FNV-1a 32-bit capability key hash matching isa.dx12:dx12-key-hash. */
static inline uint32_t dx12_cap_hash(const char *s)
{
	uint32_t h = 0x811C9DC5u;
	while (s && *s) {
		h ^= (uint8_t)*s++;
		h *= 0x01000193u;
	}
	return h;
}

/* ---- Debug layer ------------------------------------------------------------------------------- */

uint32_t CTIL_N(host_dx12_debug_active)(void);
int32_t CTIL_N(host_dx12_debug_check)(void);

/* ---- Device, queue, allocator, command list, fence --------------------------------------------- */

uint64_t CTIL_N(host_dx12_create_command_queue)(uint64_t device, uint32_t type, int32_t priority, uint32_t flags);
uint64_t CTIL_N(host_dx12_create_command_allocator)(uint64_t device, uint32_t type);
int32_t CTIL_N(host_dx12_command_allocator_reset)(uint64_t allocator);
uint64_t CTIL_N(host_dx12_create_command_list)(uint64_t device, uint32_t node_mask, uint32_t type, uint64_t allocator,
	uint64_t initial_state);
int32_t CTIL_N(host_dx12_command_list_close)(uint64_t cmd_list);
int32_t CTIL_N(host_dx12_command_list_reset)(uint64_t cmd_list, uint64_t allocator, uint64_t initial_state);
void CTIL_N(host_dx12_command_queue_execute_command_lists)(uint64_t queue, uint32_t count, uint64_t cmd_lists);
uint64_t CTIL_N(host_dx12_create_fence)(uint64_t device, uint64_t initial_value, uint32_t flags);
int32_t CTIL_N(host_dx12_command_queue_signal)(uint64_t queue, uint64_t fence, uint64_t value);
int32_t CTIL_N(host_dx12_fence_wait)(uint64_t fence, uint64_t value);
uint64_t CTIL_N(host_dx12_fence_get_completed_value)(uint64_t fence);

/* ---- Heaps, resources, descriptor heaps, views ------------------------------------------------- */

uint64_t CTIL_N(host_dx12_create_descriptor_heap)(uint64_t device, uint32_t type, uint32_t num_descriptors,
	uint32_t flags);
uint32_t CTIL_N(host_dx12_get_descriptor_handle_increment_size)(uint64_t device, uint32_t type);
uint64_t CTIL_N(host_dx12_descriptor_heap_cpu_start)(uint64_t heap);
uint64_t CTIL_N(host_dx12_descriptor_heap_gpu_start)(uint64_t heap);
uint64_t CTIL_N(host_dx12_create_heap)(uint64_t device, uint64_t size, uint32_t heap_type, uint32_t flags);
uint64_t CTIL_N(host_dx12_create_committed_buffer)(uint64_t device, uint32_t heap_type, uint64_t size, uint32_t flags,
	uint32_t initial_state);
uint64_t CTIL_N(host_dx12_create_committed_texture_2d_shared)(uint64_t device, uint32_t heap_type, uint32_t heap_flags,
	uint32_t width, uint32_t height, uint32_t array_size, uint32_t mip_levels, uint32_t format, uint32_t flags,
	uint32_t initial_state, uint64_t p_clear_value);
uint64_t CTIL_N(host_dx12_create_shared_handle)(uint64_t device, uint64_t object, uint32_t access);
uint64_t CTIL_N(host_dx12_open_shared_handle)(uint64_t device, uint64_t nt_handle, uint32_t kind);
int32_t CTIL_N(host_dx12_close_shared_handle)(uint64_t nt_handle);
uint64_t CTIL_N(host_dx12_create_committed_texture_2d)(uint64_t device, uint32_t heap_type, uint32_t width,
	uint32_t height, uint32_t array_size, uint32_t mip_levels, uint32_t format, uint32_t flags,
	uint32_t initial_state, uint64_t p_clear_value);
uint64_t CTIL_N(host_dx12_resource_gpu_virtual_address)(uint64_t resource);
uint64_t CTIL_N(host_dx12_resource_map)(uint64_t resource, uint32_t subresource);
void CTIL_N(host_dx12_resource_unmap)(uint64_t resource, uint32_t subresource);
void CTIL_N(host_dx12_create_render_target_view)(uint64_t device, uint64_t resource, uint64_t p_desc,
	uint64_t cpu_handle);
void CTIL_N(host_dx12_create_depth_stencil_view)(uint64_t device, uint64_t resource, uint64_t p_desc,
	uint64_t cpu_handle);
void CTIL_N(host_dx12_create_shader_resource_view)(uint64_t device, uint64_t resource, uint64_t p_desc,
	uint64_t cpu_handle);
void CTIL_N(host_dx12_create_constant_buffer_view)(uint64_t device, uint64_t gpu_va, uint32_t size,
	uint64_t cpu_handle);
void CTIL_N(host_dx12_create_unordered_access_view)(uint64_t device, uint64_t resource, uint64_t p_desc,
	uint64_t cpu_handle);
void CTIL_N(host_dx12_create_sampler)(uint64_t device, uint64_t p_desc, uint64_t cpu_handle);

/* ---- Root signatures & pipeline states --------------------------------------------------------- */

uint64_t CTIL_N(host_dx12_create_root_signature)(uint64_t device, uint64_t p_desc);
uint64_t CTIL_N(host_dx12_create_root_signature_blob)(uint64_t device, uint64_t blob, uint64_t blob_bytes);
uint64_t CTIL_N(host_dx12_create_graphics_pipeline_state)(uint64_t device, uint64_t p_desc);
uint64_t CTIL_N(host_dx12_create_compute_pipeline_state)(uint64_t device, uint64_t p_desc);
void CTIL_N(host_dx12_release)(uint64_t obj);

/* ---- Command list recording -------------------------------------------------------------------- */

void CTIL_N(host_dx12_cmd_lock)(void);
void CTIL_N(host_dx12_cmd_unlock)(void);
void CTIL_N(host_dx12_cmd_set_pipeline_state)(uint64_t cmd_list, uint64_t pso);
void CTIL_N(host_dx12_cmd_set_graphics_root_signature)(uint64_t cmd_list, uint64_t root_sig);
void CTIL_N(host_dx12_cmd_set_compute_root_signature)(uint64_t cmd_list, uint64_t root_sig);
void CTIL_N(host_dx12_cmd_set_descriptor_heaps)(uint64_t cmd_list, uint32_t count, uint64_t p_heaps);
void CTIL_N(host_dx12_cmd_set_graphics_root_descriptor_table)(uint64_t cmd_list, uint32_t root_idx,
	uint64_t gpu_handle);
void CTIL_N(host_dx12_cmd_set_graphics_root_32bit_constants)(uint64_t cmd_list, uint32_t root_idx, uint32_t count,
	uint64_t p_data, uint32_t dest_offset);
void CTIL_N(host_dx12_cmd_set_graphics_root_constant_buffer_view)(uint64_t cmd_list, uint32_t root_idx,
	uint64_t gpu_va);
void CTIL_N(host_dx12_cmd_set_graphics_root_shader_resource_view)(uint64_t cmd_list, uint32_t root_idx,
	uint64_t gpu_va);
void CTIL_N(host_dx12_cmd_set_compute_root_descriptor_table)(uint64_t cmd_list, uint32_t root_idx, uint64_t gpu_handle);
void CTIL_N(host_dx12_cmd_set_compute_root_32bit_constants)(uint64_t cmd_list, uint32_t root_idx, uint32_t count,
	uint64_t p_data, uint32_t dest_offset);
void CTIL_N(host_dx12_cmd_set_compute_root_constant_buffer_view)(uint64_t cmd_list, uint32_t root_idx,
	uint64_t gpu_va);
void CTIL_N(host_dx12_cmd_set_compute_root_shader_resource_view)(uint64_t cmd_list, uint32_t root_idx,
	uint64_t gpu_va);
void CTIL_N(host_dx12_cmd_set_compute_root_unordered_access_view)(uint64_t cmd_list, uint32_t root_idx,
	uint64_t gpu_va);
void CTIL_N(host_dx12_cmd_rs_set_viewports)(uint64_t cmd_list, uint32_t count, uint64_t p_viewports);
void CTIL_N(host_dx12_cmd_rs_set_scissor_rects)(uint64_t cmd_list, uint32_t count, uint64_t p_rects);
void CTIL_N(host_dx12_cmd_rs_set_depth_bias)(uint64_t cmd_list, float depth_bias, float depth_bias_clamp,
	float slope_scaled_depth_bias);
void CTIL_N(host_dx12_cmd_om_set_render_targets)(uint64_t cmd_list, uint32_t rtv_count, uint64_t p_rtvs,
	uint32_t single_handle, uint64_t p_dsv);
void CTIL_N(host_dx12_cmd_begin_render_pass)(uint64_t cmd_list, uint32_t num_render_targets,
	uint64_t p_render_targets, uint64_t p_depth_stencil, uint32_t flags);
void CTIL_N(host_dx12_cmd_end_render_pass)(uint64_t cmd_list);
void CTIL_N(host_dx12_cmd_om_set_blend_factor)(uint64_t cmd_list, uint64_t p_rgba);
void CTIL_N(host_dx12_cmd_om_set_stencil_ref)(uint64_t cmd_list, uint32_t stencil_ref);
void CTIL_N(host_dx12_cmd_om_set_front_and_back_stencil_ref)(uint64_t cmd_list, uint32_t front_ref,
	uint32_t back_ref);
void CTIL_N(host_dx12_cmd_om_set_depth_bounds)(uint64_t cmd_list, float depth_min, float depth_max);
void CTIL_N(host_dx12_cmd_ia_set_primitive_topology)(uint64_t cmd_list, uint32_t topology);
void CTIL_N(host_dx12_cmd_ia_set_vertex_buffers)(uint64_t cmd_list, uint32_t start_slot, uint32_t count,
	uint64_t p_views);
void CTIL_N(host_dx12_cmd_ia_set_index_buffer)(uint64_t cmd_list, uint64_t p_view);
void CTIL_N(host_dx12_cmd_ia_set_index_buffer_strip_cut_value)(uint64_t cmd_list, uint32_t strip_cut_value);
void CTIL_N(host_dx12_cmd_set_predication)(uint64_t cmd_list, uint64_t buffer, uint64_t aligned_buffer_offset,
	uint32_t operation);
void CTIL_N(host_dx12_cmd_clear_render_target_view)(uint64_t cmd_list, uint64_t rtv_cpu, uint64_t p_rgba,
	uint32_t rect_count, uint64_t p_rects);
void CTIL_N(host_dx12_cmd_clear_depth_stencil_view)(uint64_t cmd_list, uint64_t dsv_cpu, uint32_t flags, float depth,
	uint8_t stencil, uint32_t rect_count, uint64_t p_rects);
void CTIL_N(host_dx12_cmd_resource_barrier_transition)(uint64_t cmd_list, uint64_t resource, uint32_t state_before,
	uint32_t state_after, uint32_t subresource);
void CTIL_N(host_dx12_cmd_resource_barrier_uav)(uint64_t cmd_list, uint64_t resource);
void CTIL_N(host_dx12_cmd_barrier_global)(uint64_t cmd_list, uint32_t sync_before, uint32_t sync_after,
	uint32_t access_before, uint32_t access_after);
void CTIL_N(host_dx12_cmd_barrier_buffer)(uint64_t cmd_list, uint64_t resource, uint32_t sync_before,
	uint32_t sync_after, uint32_t access_before, uint32_t access_after, uint64_t offset, uint64_t size);
void CTIL_N(host_dx12_cmd_barrier_texture)(uint64_t cmd_list, uint64_t resource, uint32_t sync_before,
	uint32_t sync_after, uint32_t access_before, uint32_t access_after, uint32_t layout_before,
	uint32_t layout_after, uint32_t first_mip, uint32_t num_mips, uint32_t first_slice, uint32_t num_slices,
	uint32_t first_plane, uint32_t num_planes, uint32_t flags);
void CTIL_N(host_dx12_cmd_draw_instanced)(uint64_t cmd_list, uint32_t vertex_count, uint32_t instance_count,
	uint32_t start_vertex, uint32_t start_instance);
void CTIL_N(host_dx12_cmd_draw_indexed_instanced)(uint64_t cmd_list, uint32_t index_count, uint32_t instance_count,
	uint32_t start_index, int32_t base_vertex, uint32_t start_instance);
void CTIL_N(host_dx12_cmd_dispatch)(uint64_t cmd_list, uint32_t gx, uint32_t gy, uint32_t gz);
void CTIL_N(host_dx12_cmd_copy_buffer_region)(uint64_t cmd_list, uint64_t dst, uint64_t dst_off, uint64_t src,
	uint64_t src_off, uint64_t bytes);
void CTIL_N(host_dx12_cmd_copy_texture_region)(uint64_t cmd_list, uint64_t p_dst, uint32_t dst_x, uint32_t dst_y,
	uint32_t dst_z, uint64_t p_src, uint64_t p_src_box);
void CTIL_N(host_dx12_cmd_copy_resource)(uint64_t cmd_list, uint64_t dst, uint64_t src);

/* ---- The DX12 presenter device layer (present.c) ----------------------------------------------- */

int32_t CTIL_N(host_dx12p_open)(uint32_t width, uint32_t height, uint32_t mode);
void CTIL_N(host_dx12p_close)(void);
uint64_t CTIL_N(host_dx12p_device)(void);
uint64_t CTIL_N(host_dx12p_queue)(void);
uint64_t CTIL_N(host_dx12p_root_signature)(void);
uint64_t CTIL_N(host_dx12p_srv_heap)(void);
uint64_t CTIL_N(host_dx12p_sampler_heap)(void);
uint64_t CTIL_N(host_dx12p_rtv_heap)(void);
uint64_t CTIL_N(host_dx12p_dsv_heap)(void);
const char *CTIL_N(host_dx12p_adapter_name)(void);
int32_t CTIL_N(host_dx12p_debug_errors)(void);
uint32_t CTIL_N(host_dx12p_guard_drops)(void);
int32_t CTIL_N(host_dx12p_poll)(void);
void CTIL_N(host_dx12p_title)(uint32_t c);
void CTIL_N(host_dx12p_title_fact)(uint32_t which);
void CTIL_N(host_dx12p_video_mode)(uint32_t width, uint32_t height);
uint32_t CTIL_N(host_dx12p_surface_size)(void);
void CTIL_N(host_dx12p_show_rect)(uint32_t x, uint32_t y, uint32_t w, uint32_t h);
uint32_t CTIL_N(host_dx12p_image)(uint32_t width, uint32_t height, uint32_t format);
uint32_t CTIL_N(host_dx12p_image_shared)(uint32_t width, uint32_t height, uint32_t format);
uint64_t CTIL_N(host_dx12p_image_export_handle)(uint32_t image);
uint32_t CTIL_N(host_dx12p_image_import_handle)(uint64_t nt_handle, uint32_t width, uint32_t height, uint32_t format);
int32_t CTIL_N(host_dx12p_close_handle)(uint64_t nt_handle);
uint32_t CTIL_N(host_dx12p_image_clear)(uint32_t width, uint32_t height, uint32_t format,
	const Dx12ClearValue *clear_val);
uint32_t CTIL_N(host_dx12p_image_format)(uint32_t image);
uint32_t CTIL_N(host_dx12p_image_size)(uint32_t image);
uint64_t CTIL_N(host_dx12p_image_view)(uint32_t image);
uint64_t CTIL_N(host_dx12p_image_srv_cpu)(uint32_t image);
uint64_t CTIL_N(host_dx12p_image_srv_gpu)(uint32_t image);
uint32_t CTIL_N(host_dx12p_texture)(uint32_t width, uint32_t height, uint32_t depth, uint32_t layers, uint32_t levels,
	uint32_t format, uint32_t flags);
uint64_t CTIL_N(host_dx12p_image_handle)(uint32_t image);
void CTIL_N(host_dx12p_image_free)(uint32_t image);
void CTIL_N(host_dx12p_image_use)(uint32_t image, uint32_t use);
void CTIL_N(host_dx12p_texture_copy)(uint32_t image, uint32_t level, uint32_t layer, uint32_t width, uint32_t height,
	uint32_t depth, uint32_t offset);
void CTIL_N(host_dx12p_texture_copy_box)(uint32_t image, uint32_t level, uint32_t layer, uint32_t x, uint32_t y,
	uint32_t z, uint32_t width, uint32_t height, uint32_t depth, uint32_t offset, uint32_t aspect);
void CTIL_N(host_dx12p_copy_image_rect)(uint32_t dst_image, uint32_t src_image, uint32_t sx, uint32_t sy,
	uint32_t width, uint32_t height);
uint32_t CTIL_N(host_dx12p_blit_image_rect)(uint32_t dst_image, uint32_t src_image, uint32_t dx, uint32_t dy,
	uint32_t dw, uint32_t dh, uint32_t sx, uint32_t sy, uint32_t sw, uint32_t sh, uint32_t dst_layer,
	uint32_t src_layer, uint8_t flags);
void CTIL_N(host_dx12p_copy_image_slice)(uint32_t dst_image, uint32_t dst_layer, uint32_t src_image,
	uint32_t width, uint32_t height);
uint32_t CTIL_N(host_dx12p_copy_image_mip)(uint32_t dst_image, uint32_t dst_level, uint32_t src_image,
	uint32_t width, uint32_t height);
uint32_t CTIL_N(host_dx12p_image_geom)(uint32_t image, uint32_t *out);
uint32_t CTIL_N(host_dx12p_copy_image_all)(uint32_t dst_image, uint32_t src_image);
uint32_t CTIL_N(host_dx12p_tex_stage_used)(void);
void CTIL_N(host_dx12p_tex_cpu_begin)(uint32_t offset, uint32_t bytes);
void CTIL_N(host_dx12p_tex_cpu_end)(void);
uint64_t CTIL_N(host_dx12p_detile_pso)(uint64_t shader_handle, uint32_t shader_len);
uint32_t CTIL_N(host_dx12p_detile_dispatch_to_tex)(uint64_t pso, uint32_t upload_off, uint32_t src_total_bytes,
	uint32_t cbv_off, uint32_t dst_byte_off, uint32_t gx, uint32_t gy, uint32_t image, uint32_t level,
	uint32_t layer, uint32_t x, uint32_t y, uint32_t z, uint32_t width, uint32_t height, uint32_t depth);
uint32_t CTIL_N(host_dx12p_detile_dispatch_ssbo)(uint64_t pso, uint32_t hdr_up_off, uint32_t src_ssbo_off,
	uint32_t src_bytes, uint32_t dst_ssbo_off, uint32_t dst_bytes, uint32_t cbv_off, uint32_t dst_byte_off,
	uint32_t gx, uint32_t gy, uint32_t preserve_dst);
uint32_t CTIL_N(host_dx12p_detile_ssbo_to_tex)(uint64_t pso, uint32_t hdr_up_off, uint32_t src_ssbo_off,
	uint32_t src_bytes, uint32_t cbv_off, uint32_t dst_byte_off, uint32_t gx, uint32_t gy, uint32_t image,
	uint32_t level, uint32_t layer, uint32_t width, uint32_t height, uint32_t depth);
uint32_t CTIL_N(host_dx12p_dma_dispatch_ssbo)(uint64_t pso, uint32_t hdr_up_off, uint32_t hdr_bytes,
	uint32_t src_ssbo_off, uint32_t src_bytes, uint32_t dst_ssbo_off, uint32_t dst_bytes, uint32_t cbv_off,
	uint32_t dst_byte_off, uint32_t gx, uint32_t gy, uint32_t preserve_dst);
uint32_t CTIL_N(host_dx12p_detile_dispatch_readback)(uint64_t pso, uint32_t upload_off, uint32_t src_total_bytes,
	uint32_t cbv_off, uint32_t dst_byte_off, uint32_t dst_bytes, uint32_t gx, uint32_t gy, uint32_t preserve_dst,
	uint32_t dst_up_off);
uint32_t CTIL_N(host_dx12p_nvdec_publish)(uint64_t luma_ea, uint32_t luma_lim, uint64_t chroma_ea, uint32_t chroma_lim,
	uint32_t y_pitch, uint32_t uv_pitch, uint32_t bh, uint32_t ch, uint32_t up_y_off, uint32_t up_uv_off);
uint32_t CTIL_N(host_dx12p_nvdec_find)(uint64_t luma_ea, uint64_t chroma_ea);
uint32_t CTIL_N(host_dx12p_nvdec_info)(uint32_t slot1, uint32_t field);
uint32_t CTIL_N(host_dx12p_nvdec_invalidate_va)(uint64_t va, uint64_t bytes);
void CTIL_N(host_dx12p_nvdec_invalidate_ch)(uint32_t ch);
uint32_t CTIL_N(host_dx12p_detile_dispatch_readback_nvdec)(uint64_t pso, uint32_t hdr_up_off, uint32_t hdr_bytes,
	uint32_t cbv_off, uint32_t slot1, uint64_t luma_ea, uint64_t chroma_ea, uint32_t gen,
	uint32_t src_y_byte_off, uint32_t src_uv_byte_off, uint32_t dst_byte_off, uint32_t dst_bytes,
	uint32_t gx, uint32_t gy, uint32_t preserve_dst, uint32_t dst_up_off);
uint32_t CTIL_N(host_dx12p_rtwb_dispatch)(uint64_t pso, uint32_t image, uint32_t width, uint32_t height,
	uint32_t d_hbpp, uint32_t s_hbpp, uint32_t hdr_up_off, uint32_t cbv_off, uint32_t src_off, uint32_t src_pitch,
	uint32_t aux_off, uint32_t aux_pitch, uint32_t dst_off, uint32_t dst_bytes, uint32_t gx, uint32_t gy);
uint32_t CTIL_N(host_dx12p_idxrepack_dispatch)(uint64_t pso, uint32_t upload_off, uint32_t src_total_bytes,
	uint32_t cbv_off, uint32_t dst_byte_off, uint32_t out_bytes, uint32_t gx, uint32_t gy);
uint32_t CTIL_N(host_dx12p_idxrepack_so_dispatch)(uint64_t pso, uint32_t hdr_upload_off,
	uint64_t so_gpu_va, uint32_t so_byte_off, uint32_t src_bytes,
	uint32_t cbv_off, uint32_t dst_byte_off, uint32_t out_bytes, uint32_t gx, uint32_t gy);
uint64_t CTIL_N(host_dx12p_idxrepack_gpu_va)(uint32_t offset);
uint32_t CTIL_N(host_dx12p_texdec_init_pool)(uint32_t upload_off, uint32_t pool_bytes);
uint32_t CTIL_N(host_dx12p_texdec_dispatch_to_tex)(uint64_t detile_pso, uint64_t dec_pso, uint32_t upload_off,
	uint32_t src_total_bytes, uint32_t detile_cbv_off, uint32_t dec_cbv_off, uint32_t dec_hdr_up_off,
	uint32_t dec_hdr_uav_off, uint32_t detile_gx, uint32_t detile_gy, uint32_t dec_gx, uint32_t dec_gy,
	uint32_t dst_byte_off, uint32_t image, uint32_t level, uint32_t layer, uint32_t x, uint32_t y, uint32_t z,
	uint32_t width, uint32_t height, uint32_t depth);
uint32_t CTIL_N(host_dx12p_texdec_dispatch_mips_to_tex)(uint64_t dec_pso, uint32_t upload_off,
	uint32_t src_total_bytes, uint32_t dec_cbv_off, uint32_t dec_gx, uint32_t dec_gy,
	uint32_t image, uint32_t first_level, uint32_t level_count, uint32_t layer);
uint32_t CTIL_N(host_dx12p_srv_make)(uint32_t image, uint32_t format, uint32_t view_type, uint32_t mapping,
	uint32_t levels);
void CTIL_N(host_dx12p_srv_free)(uint32_t srv_id);
uint32_t CTIL_N(host_dx12p_srv_base_image)(uint32_t srv_id);
uint64_t CTIL_N(host_dx12p_sampler_create)(const Dx12SamplerDesc *desc);
uint32_t CTIL_N(host_dx12p_sampler_make)(uint64_t p_desc);
void CTIL_N(host_dx12p_sampler_free)(uint32_t smp_id);
void CTIL_N(host_dx12p_texture_slots)(uint32_t srv_slot, uint32_t smp_slot);
void CTIL_N(host_dx12p_bind_inline_cbvs)(uint32_t count, const uint32_t *slots, const uint32_t *offsets,
	const uint64_t *direct_gvas);
void CTIL_N(host_dx12p_bind_cbv_table)(uint32_t root_slot, uint32_t stage, uint32_t count, const uint64_t *gpu_vas,
	const uint32_t *sizes);
void CTIL_N(host_dx12p_bind_textures)(uint32_t mask, const uint32_t *srv_ids, const uint32_t *smp_ids);
void CTIL_N(host_dx12p_cs_bind_textures)(uint32_t mask, const uint32_t *srv_ids, const uint32_t *smp_ids);
int32_t CTIL_N(host_dx12p_cs_bind_uavs)(uint32_t mask, const uint32_t *img_ids, const uint32_t *dims);
int32_t CTIL_N(host_dx12p_gfx_bind_uavs)(uint32_t mask, const uint32_t *img_ids, const uint32_t *dims);
void CTIL_N(host_dx12p_bind_uav_u1)(uint32_t dst_off, uint32_t upload_off, uint32_t bytes);
int32_t CTIL_N(host_dx12p_copy_up_to_ssbo)(uint32_t dst_off, uint32_t upload_off, uint32_t bytes);
int32_t CTIL_N(host_dx12p_copy_ssbo)(uint32_t dst_off, uint32_t src_off, uint32_t bytes);
int32_t CTIL_N(host_dx12p_copy_ssbo_to_tex)(uint32_t image, uint32_t level, uint32_t layer, uint32_t width,
	uint32_t height, uint32_t depth, uint32_t src_off, uint32_t row_pitch);
uint64_t CTIL_N(host_dx12p_ssbo_gpu_va)(uint32_t offset);
int32_t CTIL_N(host_dx12p_copy_up_to_cb)(uint32_t dst_off, uint32_t up_off, uint32_t bytes);
int32_t CTIL_N(host_dx12p_copy_ssbo_to_cb)(uint32_t dst_off, uint32_t ssbo_off, uint32_t bytes);
uint64_t CTIL_N(host_dx12p_cb_gpu_va)(uint32_t offset);
void CTIL_N(host_dx12p_cs_barrier)(void);
uint32_t CTIL_N(host_dx12p_execute_indirect)(uint32_t kind, uint32_t arg_src, uint64_t arg_off,
	uint32_t count_src, uint64_t count_off, uint32_t max_count, uint32_t stride);
uint32_t CTIL_N(host_dx12p_set_predication)(uint32_t src, uint64_t offset, uint32_t invert);
int32_t CTIL_N(host_dx12p_read_ssbo)(uint32_t src_off, uint32_t bytes);
uint32_t CTIL_N(host_dx12p_write_gpu_sem)(uint32_t ssbo_off, uint32_t up_off, uint32_t four_words);
int32_t CTIL_N(host_dx12p_read_ssbo_at)(uint32_t src_off, uint32_t dst_off, uint32_t bytes, uint32_t total_bytes);
int32_t CTIL_N(host_dx12p_read_ssbo_ring)(uint32_t src_off, uint32_t dst_off, uint32_t bytes, uint32_t end_batch);
int32_t CTIL_N(host_dx12p_sign_dxil)(uint8_t *bytes, uint32_t len);
uint64_t CTIL_N(host_dx12p_shader_make)(const uint8_t *bytes, uint32_t len);
void CTIL_N(host_dx12p_shader_free)(uint64_t handle);
uint32_t CTIL_N(host_dx12p_mesh_supported)(void);
uint64_t CTIL_N(host_dx12p_mesh_pipeline)(uint64_t as_ptr, uint32_t as_len, uint64_t ms_ptr, uint32_t ms_len,
	uint64_t ps_ptr, uint32_t ps_len, uint32_t rt_fmt, uint32_t ds_fmt, uint32_t flags);
void CTIL_N(host_dx12p_mesh_pipeline_free)(uint64_t pso);
void CTIL_N(host_dx12p_dispatch_mesh)(uint64_t pso, uint32_t gx, uint32_t gy, uint32_t gz);
uint64_t CTIL_N(host_dx12p_upload_buffer)(uint32_t k);
uint64_t CTIL_N(host_dx12p_upload_gpu_va)(uint32_t offset);
uint32_t CTIL_N(host_dx12p_ssbo_size)(void);
uint32_t CTIL_N(host_dx12p_cs_cb_size)(void);
uint32_t CTIL_N(host_dx12p_writeback_size)(void);
uint32_t CTIL_N(host_dx12p_tex_stage_slot_size)(void);
uint32_t CTIL_N(host_dx12p_upload_size)(void);
uint32_t CTIL_N(host_dx12p_upload_chunk)(void);
uint32_t CTIL_N(host_dx12p_in_flight)(void);
uint32_t CTIL_N(host_dx12p_recording)(void);
uint32_t CTIL_N(host_dx12p_slot)(void);
uint64_t CTIL_N(host_dx12p_cmd)(void);
uint64_t CTIL_N(host_dx12p_cmd_gen)(void);
void CTIL_N(host_dx12p_put8)(uint32_t offset, uint32_t value);
void CTIL_N(host_dx12p_put16)(uint32_t offset, uint32_t value);
void CTIL_N(host_dx12p_put32)(uint32_t offset, uint32_t value);
uint32_t CTIL_N(host_dx12p_get)(uint32_t offset, uint32_t bytes);
void CTIL_N(host_dx12p_put_bytes)(uint32_t offset, const void *src, uint32_t bytes);
void CTIL_N(host_dx12p_put_wmem)(uint32_t offset, uint64_t ea, uint32_t bytes);
void CTIL_N(host_dx12p_get_wmem)(uint8_t *dst, uint32_t dst_off, uint64_t ea, uint32_t bytes);
void CTIL_N(host_dx12p_wb_to_wmem)(uint32_t wb_off, uint64_t ea, uint32_t bytes);
void CTIL_N(host_dx12p_wb_mapped_to_wmem)(uint32_t wb_off, uint64_t ea, uint32_t bytes);
void CTIL_N(host_dx12p_zero)(uint32_t offset, uint32_t bytes);
void CTIL_N(host_dx12p_put_constants)(uint32_t offset, const uint32_t *words, uint32_t bytes);
uint64_t CTIL_N(host_dx12p_frame_begin)(void);
void CTIL_N(host_dx12p_pass_barrier)(void);
int32_t CTIL_N(host_dx12p_frame_prepare)(uint32_t image);
int32_t CTIL_N(host_dx12p_frame_submit)(uint32_t image);
void CTIL_N(host_dx12p_set_flip_v)(uint32_t flip);
int32_t CTIL_N(host_dx12p_set_present_blit)(uint64_t vs0, uint32_t vs0_len, uint64_t vs1, uint32_t vs1_len,
					    uint64_t ps, uint32_t ps_len);
int32_t CTIL_N(host_dx12p_set_present_blit_flip_h)(uint64_t vs2, uint32_t vs2_len, uint64_t vs3, uint32_t vs3_len);
int32_t CTIL_N(host_dx12p_set_present_blit_depth)(uint64_t ps, uint32_t ps_len);
int32_t CTIL_N(host_dx12p_set_present_blit_ds)(uint64_t ps, uint32_t ps_len, uint64_t stbit, uint32_t stbit_len);
int32_t CTIL_N(host_dx12p_blit_image)(uint32_t src_img, uint32_t dst_img, uint32_t dx, uint32_t dy,
				      uint32_t dw, uint32_t dh, uint32_t flip_v);
int32_t CTIL_N(host_dx12p_frame_present)(void);
int32_t CTIL_N(host_dx12p_frame_end)(uint32_t image);
void CTIL_N(host_dx12p_wait)(void);
void CTIL_N(host_dx12p_wait_last)(void);
uint64_t CTIL_N(host_dx12p_timeline_submitted)(void);
uint64_t CTIL_N(host_dx12p_timeline_completed)(void);
void CTIL_N(host_dx12p_wait_timeline)(uint64_t ticket);
void CTIL_N(host_dx12p_flush)(void);
uint32_t CTIL_N(host_dx12p_query_begin)(void);
void CTIL_N(host_dx12p_query_end)(void);
uint32_t CTIL_N(host_dx12p_query_room)(void);
void CTIL_N(host_dx12p_query_clear)(void);
uint64_t CTIL_N(host_dx12p_query_read)(void);
uint32_t CTIL_N(host_dx12p_query_mark)(void);
uint64_t CTIL_N(host_dx12p_query_mark_read)(uint32_t id);
void CTIL_N(host_dx12p_query_marks_reset)(void);
uint32_t CTIL_N(host_dx12p_query_copy_mark)(uint32_t id, uint32_t dst_off, uint32_t max_segs);
uint32_t CTIL_N(host_dx12p_qpred_dispatch)(uint64_t pso, uint32_t cbv_off, uint32_t init_up_off,
	uint32_t init_dst_off, uint32_t init_bytes);
int32_t CTIL_N(host_dx12p_read_image)(uint32_t image, uint32_t width, uint32_t height, uint32_t offset,
	uint32_t texel_bytes);
int32_t CTIL_N(host_dx12p_read_image_rect)(uint32_t image, uint32_t x, uint32_t y, uint32_t width, uint32_t height,
	uint32_t offset, uint32_t texel_bytes, uint32_t plane);
uint32_t CTIL_N(host_dx12p_pixel)(uint32_t x, uint32_t y);
int32_t CTIL_N(host_dx12p_dump)(const char *path);
uint64_t CTIL_N(host_dx12p_so_buf_make)(uint64_t bytes);
void CTIL_N(host_dx12p_so_buf_free)(uint64_t gpu_va);
void CTIL_N(host_dx12p_so_barrier)(uint64_t gpu_va, uint32_t to_uav);
uint32_t CTIL_N(host_dx12p_so_bind)(uint64_t b0, uint64_t b1, uint64_t b2, uint64_t b3, uint32_t param_off);
uint32_t CTIL_N(host_dx12p_pbuf_supported_p)(void);
uint64_t CTIL_N(host_dx12p_pbuf_alloc)(uint32_t bytes);
void CTIL_N(host_dx12p_pbuf_free)(uint64_t handle);
uint32_t CTIL_N(host_dx12p_pbuf_patch)(uint64_t handle, uint32_t dst_off, uint32_t upload_off, uint32_t bytes);
uint64_t CTIL_N(host_dx12p_pbuf_gpu_va)(uint64_t handle);
uint32_t CTIL_N(host_dx12p_format_features)(uint32_t format);
void CTIL_N(host_dx12p_say_depth_formats)(void);
uint32_t CTIL_N(host_dx12p_shade_debug)(void);
void CTIL_N(host_dx12p_say)(const char *s);
uint32_t CTIL_N(host_dx12_is_uma)(void);
uint32_t CTIL_N(host_dx12_is_cc_uma)(void);
uint32_t CTIL_N(host_dx12p_d24_wb_is_float)(void);

/* Classify a 1.0f-cleared D24_UNORM_S8_UINT plane-0 readback word:
 * returns 1 when the driver returned IEEE-754 float 1.0f (0x3F800000), else 0. */
static inline int dx12p_d24_probe_is_float(uint32_t word)
{
	return word == 0x3F800000u ? 1 : 0;
}

#endif
