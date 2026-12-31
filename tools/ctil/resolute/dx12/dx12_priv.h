/* dx12_priv.h - internal C99 COM/D3D12 definitions shared by dx12.c and present.c.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Enables COBJMACROS and WIDL_C_INLINE_WRAPPERS for pure C99 compilation
 * against MSYS2 UCRT64 / Windows SDK <d3d12.h>, <dxgi1_4.h>, and
 * <d3d12sdklayers.h>.
 */
#ifndef CTIL_DX12_PRIV_H
#define CTIL_DX12_PRIV_H

#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef COBJMACROS
#define COBJMACROS
#endif
#ifndef WIDL_C_INLINE_WRAPPERS
#define WIDL_C_INLINE_WRAPPERS
#endif

#include <windows.h>
#include <d3d12.h>
#include <dxgi1_5.h>
#include <d3d12sdklayers.h>
#include <stddef.h>

#include "dx12.h"
#include "../common/async_pso.h"

/* Compat definitions for older MinGW <d3d12.h> lacking ID3D12GraphicsCommandList7 / Enhanced Barriers. */
#ifndef __ID3D12GraphicsCommandList7_INTERFACE_DEFINED__
typedef enum D3D12_BARRIER_LAYOUT {
	D3D12_BARRIER_LAYOUT_UNDEFINED = 0xffffffff,
	D3D12_BARRIER_LAYOUT_COMMON = 0x0,
	D3D12_BARRIER_LAYOUT_PRESENT = 0x0,
	D3D12_BARRIER_LAYOUT_GENERIC_READ = 0x1,
	D3D12_BARRIER_LAYOUT_RENDER_TARGET = 0x2,
	D3D12_BARRIER_LAYOUT_UNORDERED_ACCESS = 0x3,
	D3D12_BARRIER_LAYOUT_DEPTH_STENCIL_WRITE = 0x4,
	D3D12_BARRIER_LAYOUT_DEPTH_STENCIL_READ = 0x5,
	D3D12_BARRIER_LAYOUT_SHADER_RESOURCE = 0x6,
	D3D12_BARRIER_LAYOUT_COPY_SOURCE = 0x7,
	D3D12_BARRIER_LAYOUT_COPY_DEST = 0x8,
	D3D12_BARRIER_LAYOUT_RESOLVE_SOURCE = 0x9,
	D3D12_BARRIER_LAYOUT_RESOLVE_DEST = 0xa,
	D3D12_BARRIER_LAYOUT_SHADING_RATE_SOURCE = 0xb,
	D3D12_BARRIER_LAYOUT_DIRECT_QUEUE_GENERIC_READ = 0x13
} D3D12_BARRIER_LAYOUT;

typedef enum D3D12_BARRIER_SYNC {
	D3D12_BARRIER_SYNC_NONE = 0x0,
	D3D12_BARRIER_SYNC_ALL = 0x1,
	D3D12_BARRIER_SYNC_DRAW = 0x2,
	D3D12_BARRIER_SYNC_INDEX_INPUT = 0x4,
	D3D12_BARRIER_SYNC_VERTEX_SHADING = 0x8,
	D3D12_BARRIER_SYNC_PIXEL_SHADING = 0x10,
	D3D12_BARRIER_SYNC_DEPTH_STENCIL = 0x20,
	D3D12_BARRIER_SYNC_RENDER_TARGET = 0x40,
	D3D12_BARRIER_SYNC_COMPUTE_SHADING = 0x80,
	D3D12_BARRIER_SYNC_RAYTRACING = 0x100,
	D3D12_BARRIER_SYNC_COPY = 0x200,
	D3D12_BARRIER_SYNC_RESOLVE = 0x400,
	D3D12_BARRIER_SYNC_EXECUTE_INDIRECT = 0x800,
	D3D12_BARRIER_SYNC_ALL_SHADING = 0x1000,
	D3D12_BARRIER_SYNC_NON_PIXEL_SHADING = 0x2000,
	D3D12_BARRIER_SYNC_CLEAR_UNORDERED_ACCESS_VIEW = 0x8000,
	D3D12_BARRIER_SYNC_SPLIT = 0x80000000
} D3D12_BARRIER_SYNC;

typedef enum D3D12_BARRIER_ACCESS {
	D3D12_BARRIER_ACCESS_COMMON = 0x0,
	D3D12_BARRIER_ACCESS_VERTEX_BUFFER = 0x1,
	D3D12_BARRIER_ACCESS_CONSTANT_BUFFER = 0x2,
	D3D12_BARRIER_ACCESS_INDEX_BUFFER = 0x4,
	D3D12_BARRIER_ACCESS_RENDER_TARGET = 0x8,
	D3D12_BARRIER_ACCESS_UNORDERED_ACCESS = 0x10,
	D3D12_BARRIER_ACCESS_DEPTH_STENCIL_WRITE = 0x20,
	D3D12_BARRIER_ACCESS_DEPTH_STENCIL_READ = 0x40,
	D3D12_BARRIER_ACCESS_SHADER_RESOURCE = 0x80,
	D3D12_BARRIER_ACCESS_STREAM_OUTPUT = 0x100,
	D3D12_BARRIER_ACCESS_INDIRECT_ARGUMENT = 0x200,
	D3D12_BARRIER_ACCESS_COPY_DEST = 0x400,
	D3D12_BARRIER_ACCESS_COPY_SOURCE = 0x800,
	D3D12_BARRIER_ACCESS_RESOLVE_DEST = 0x1000,
	D3D12_BARRIER_ACCESS_RESOLVE_SOURCE = 0x2000,
	D3D12_BARRIER_ACCESS_SHADING_RATE_SOURCE = 0x10000,
	D3D12_BARRIER_ACCESS_NO_ACCESS = 0x80000000
} D3D12_BARRIER_ACCESS;

typedef enum D3D12_BARRIER_TYPE {
	D3D12_BARRIER_TYPE_GLOBAL = 0x0,
	D3D12_BARRIER_TYPE_TEXTURE = 0x1,
	D3D12_BARRIER_TYPE_BUFFER = 0x2
} D3D12_BARRIER_TYPE;

typedef enum D3D12_TEXTURE_BARRIER_FLAGS {
	D3D12_TEXTURE_BARRIER_FLAG_NONE = 0x0,
	D3D12_TEXTURE_BARRIER_FLAG_DISCARD = 0x1
} D3D12_TEXTURE_BARRIER_FLAGS;

typedef struct D3D12_BARRIER_SUBRESOURCE_RANGE {
	UINT IndexOrFirstMipLevel;
	UINT NumMipLevels;
	UINT FirstArraySlice;
	UINT NumArraySlices;
	UINT FirstPlane;
	UINT NumPlanes;
} D3D12_BARRIER_SUBRESOURCE_RANGE;

typedef struct D3D12_GLOBAL_BARRIER {
	D3D12_BARRIER_SYNC SyncBefore;
	D3D12_BARRIER_SYNC SyncAfter;
	D3D12_BARRIER_ACCESS AccessBefore;
	D3D12_BARRIER_ACCESS AccessAfter;
} D3D12_GLOBAL_BARRIER;

typedef struct D3D12_TEXTURE_BARRIER {
	D3D12_BARRIER_SYNC SyncBefore;
	D3D12_BARRIER_SYNC SyncAfter;
	D3D12_BARRIER_ACCESS AccessBefore;
	D3D12_BARRIER_ACCESS AccessAfter;
	D3D12_BARRIER_LAYOUT LayoutBefore;
	D3D12_BARRIER_LAYOUT LayoutAfter;
	ID3D12Resource *pResource;
	D3D12_BARRIER_SUBRESOURCE_RANGE Subresources;
	D3D12_TEXTURE_BARRIER_FLAGS Flags;
} D3D12_TEXTURE_BARRIER;

typedef struct D3D12_BUFFER_BARRIER {
	D3D12_BARRIER_SYNC SyncBefore;
	D3D12_BARRIER_SYNC SyncAfter;
	D3D12_BARRIER_ACCESS AccessBefore;
	D3D12_BARRIER_ACCESS AccessAfter;
	ID3D12Resource *pResource;
	UINT64 Offset;
	UINT64 Size;
} D3D12_BUFFER_BARRIER;

typedef struct D3D12_BARRIER_GROUP {
	D3D12_BARRIER_TYPE Type;
	UINT32 NumBarriers;
	union {
		const D3D12_GLOBAL_BARRIER *pGlobalBarriers;
		const D3D12_TEXTURE_BARRIER *pTextureBarriers;
		const D3D12_BUFFER_BARRIER *pBufferBarriers;
	};
} D3D12_BARRIER_GROUP;

typedef struct ID3D12GraphicsCommandList7 ID3D12GraphicsCommandList7;
typedef struct ID3D12GraphicsCommandList7Vtbl {
	ID3D12GraphicsCommandList6Vtbl base;
	void (STDMETHODCALLTYPE *Barrier)(ID3D12GraphicsCommandList7 *This,
		UINT32 NumBarrierGroups, const D3D12_BARRIER_GROUP *pBarrierGroups);
} ID3D12GraphicsCommandList7Vtbl;
struct ID3D12GraphicsCommandList7 {
	const ID3D12GraphicsCommandList7Vtbl *lpVtbl;
};
#endif

int CTIL_N(dx12_cmd_emit_enhanced_barriers)(ID3D12GraphicsCommandList *cl, UINT32 num_groups,
	const D3D12_BARRIER_GROUP *groups);
HRESULT CTIL_N(dx12_create_committed_texture)(ID3D12Device *dev, const D3D12_HEAP_PROPERTIES *hp,
	D3D12_HEAP_FLAGS heap_flags, const D3D12_RESOURCE_DESC *rd, D3D12_RESOURCE_STATES initial_state,
	D3D12_BARRIER_LAYOUT initial_layout, const D3D12_CLEAR_VALUE *clear_val,
	D3D12_RESOURCE_STATES *out_actual_state, ID3D12Resource **out_res);
HRESULT CTIL_N(dx12_create_placed_texture)(ID3D12Device *dev, ID3D12Heap *heap, UINT64 heap_offset,
	const D3D12_RESOURCE_DESC *rd, D3D12_RESOURCE_STATES initial_state,
	D3D12_BARRIER_LAYOUT initial_layout, const D3D12_CLEAR_VALUE *clear_val,
	D3D12_RESOURCE_STATES *out_actual_state, ID3D12Resource **out_res);

extern ID3D12Device *CTIL_N(dx12_device);
extern ID3D12Device2 *CTIL_N(dx12_device2);
extern ID3D12PipelineLibrary *CTIL_N(dx12_pso_lib);
extern ID3D12PipelineLibrary1 *CTIL_N(dx12_pso_lib1);
extern uint32_t CTIL_N(dx12_pso_lib_dirty);
extern struct async_pso *CTIL_N(dx12_pso_q);

extern int32_t CTIL_N(host_blobcache_get)(uint64_t key_lo, uint64_t key_hi, uint8_t *dst, uint32_t cap);
extern int32_t CTIL_N(host_blobcache_put)(uint64_t key_lo, uint64_t key_hi, const uint8_t *src, uint32_t len);

int CTIL_N(dx12_enable_debug_layer)(void);
int CTIL_N(dx12_attach_info_queue)(ID3D12Device *dev);
void CTIL_N(dx12_detach_info_queue)(void);
int32_t CTIL_N(dx12_poll_debug_messages)(const char *context);
int32_t CTIL_N(dx12_total_debug_errors)(void);
void CTIL_N(dx12_query_architecture)(ID3D12Device *dev);
void CTIL_N(dx12_reset_architecture)(void);
void CTIL_N(dx12_query_features)(ID3D12Device *dev);
void CTIL_N(dx12_reset_features)(void);
int CTIL_N(dx12_select_adapter)(IDXGIFactory4 **out_factory, IDXGIAdapter1 **out_adapter, char *name_buf,
	size_t name_cap);
uint32_t CTIL_N(dx12_trim_rtv_formats)(const uint32_t *src, uint32_t count, DXGI_FORMAT dst[8]);
uint32_t CTIL_N(dx12_complete_input_layout)(const void *vs_bc, uint64_t vs_sz,
	D3D12_INPUT_ELEMENT_DESC elems[32], uint32_t num_elems, char names[32][32]);
void CTIL_N(dx12_cmd_lock)(void);
void CTIL_N(dx12_cmd_unlock)(void);
void CTIL_N(dx12_cmd_state_reset)(uint64_t cmd_list);
int CTIL_N(dx12_cmd_has_graphics_rs_locked)(uint64_t cmd_list);
uint64_t CTIL_N(dx12_cmd_graphics_rs_gen_locked)(void);
void CTIL_N(dx12_cmd_note_rs_drop_locked)(const char *op, uint64_t cmd_list);
uint32_t CTIL_N(dx12p_cbv_desc_used_for_test)(void);
uint32_t CTIL_N(dx12p_srv_tbl_used_for_test)(void);
uint32_t CTIL_N(dx12p_smp_tbl_count_for_test)(void);
void CTIL_N(dx12_cmd_set_pso_locked)(ID3D12GraphicsCommandList *cl, uint64_t pso);
void CTIL_N(dx12_cmd_end_render_pass_if_active)(ID3D12GraphicsCommandList *cl);
void CTIL_N(dx12_guard_drops_reset)(void);
uint32_t CTIL_N(dx12_guard_drops_count)(void);
void CTIL_N(dx12_guard_drops_report)(void);
void CTIL_N(dx12p_flush_barriers_for_cmd)(ID3D12GraphicsCommandList *cl);
int CTIL_N(dx12p_rtv_handle_live)(uint64_t handle);
int CTIL_N(dx12p_dsv_handle_live)(uint64_t handle);
void CTIL_N(dx12_dxbc_md5_hash)(const void *buf, uint64_t size, uint8_t digest[16]);
const void *CTIL_N(dx12_sign_dxil)(const void *src, uint64_t size, void **owned_out);
int CTIL_N(dx12_sign_dxil_inplace)(void *buf, uint64_t size);

#endif
