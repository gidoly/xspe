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
#include "../common/async_rec.h"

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
int CTIL_N(dx12_cmd_emit_enhanced_barriers_direct)(ID3D12GraphicsCommandList *cl, UINT32 num_groups,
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
extern struct async_rec *CTIL_N(dx12_rec_q);
extern ID3D12GraphicsCommandList *CTIL_N(dx12_rec_cl);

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

/* ---- Off-thread command recording packets (all payloads strictly by-value) -------------------- */

enum {
	DX12R_OP_RESET_CL = 1u,
	DX12R_OP_CLOSE_EXEC,
	DX12R_OP_SET_PSO,
	DX12R_OP_SET_GFX_RS,
	DX12R_OP_SET_CMP_RS,
	DX12R_OP_SET_DESC_HEAPS,
	DX12R_OP_SET_GFX_ROOT_DESC_TABLE,
	DX12R_OP_SET_CMP_ROOT_DESC_TABLE,
	DX12R_OP_SET_GFX_ROOT_32BIT_CONSTS,
	DX12R_OP_SET_CMP_ROOT_32BIT_CONSTS,
	DX12R_OP_SET_GFX_ROOT_CBV,
	DX12R_OP_SET_GFX_ROOT_SRV,
	DX12R_OP_SET_CMP_ROOT_CBV,
	DX12R_OP_SET_CMP_ROOT_SRV,
	DX12R_OP_SET_CMP_ROOT_UAV,
	DX12R_OP_RS_SET_VIEWPORTS,
	DX12R_OP_RS_SET_SCISSORS,
	DX12R_OP_OM_SET_RENDER_TARGETS,
	DX12R_OP_BEGIN_RENDER_PASS,
	DX12R_OP_END_RENDER_PASS,
	DX12R_OP_OM_SET_BLEND_FACTOR,
	DX12R_OP_OM_SET_STENCIL_REF,
	DX12R_OP_IA_SET_TOPOLOGY,
	DX12R_OP_IA_SET_VB,
	DX12R_OP_IA_SET_IB,
	DX12R_OP_CLEAR_RTV,
	DX12R_OP_CLEAR_DSV,
	DX12R_OP_RESOURCE_BARRIER,
	DX12R_OP_ENHANCED_BARRIER,
	DX12R_OP_DRAW_INSTANCED,
	DX12R_OP_DRAW_INDEXED_INSTANCED,
	DX12R_OP_DISPATCH,
	DX12R_OP_COPY_BUFFER_REGION,
	DX12R_OP_COPY_TEXTURE_REGION,
	DX12R_OP_COPY_RESOURCE
};

struct dx12r_reset_cl {
	ID3D12GraphicsCommandList *cl;
	ID3D12CommandAllocator *alloc;
};

struct dx12r_close_exec {
	ID3D12GraphicsCommandList *cl;
	uint64_t fence_val;
};

struct dx12r_cl_only {
	ID3D12GraphicsCommandList *cl;
};

struct dx12r_ptr {
	ID3D12GraphicsCommandList *cl;
	void *obj;
};

struct dx12r_u32 {
	ID3D12GraphicsCommandList *cl;
	uint32_t val;
	uint32_t pad;
};

struct dx12r_root_u64 {
	ID3D12GraphicsCommandList *cl;
	uint32_t root_idx;
	uint32_t pad;
	uint64_t val;
};

struct dx12r_desc_heaps {
	ID3D12GraphicsCommandList *cl;
	uint32_t count;
	uint32_t pad;
	ID3D12DescriptorHeap *heaps[4];
};

struct dx12r_root_consts {
	ID3D12GraphicsCommandList *cl;
	uint32_t root_idx;
	uint32_t count;
	uint32_t dest_offset;
	uint32_t pad;
};

struct dx12r_count_hdr {
	ID3D12GraphicsCommandList *cl;
	uint32_t count;
	uint32_t pad;
};

struct dx12r_om_rt {
	ID3D12GraphicsCommandList *cl;
	uint32_t rtv_count;
	uint32_t single_handle;
	uint32_t has_dsv;
	uint32_t pad;
	D3D12_CPU_DESCRIPTOR_HANDLE rtvs[8];
	D3D12_CPU_DESCRIPTOR_HANDLE dsv;
};

struct dx12r_begin_rp {
	ID3D12GraphicsCommandList *cl;
	uint32_t rt_count;
	uint32_t has_ds;
	uint32_t flags;
	uint32_t pad;
	D3D12_RENDER_PASS_RENDER_TARGET_DESC rts[8];
	D3D12_RENDER_PASS_DEPTH_STENCIL_DESC ds;
};

struct dx12r_blend {
	ID3D12GraphicsCommandList *cl;
	float rgba[4];
};

struct dx12r_ia_vb {
	ID3D12GraphicsCommandList *cl;
#if !defined(_WIN64)
	uint32_t cl_pad;
#endif
	uint32_t start_slot;
	uint32_t count;
	uint32_t has_views;
	uint32_t pad;
};
typedef char dx12r_ia_vb_align_check[(sizeof(struct dx12r_ia_vb) % 8u == 0u) ? 1 : -1];

struct dx12r_ia_ib {
	ID3D12GraphicsCommandList *cl;
	uint32_t has_view;
	uint32_t pad;
	D3D12_INDEX_BUFFER_VIEW view;
};

struct dx12r_clear_rtv {
	ID3D12GraphicsCommandList *cl;
	D3D12_CPU_DESCRIPTOR_HANDLE rtv;
	float rgba[4];
	uint32_t rect_count;
	uint32_t pad;
};

struct dx12r_clear_dsv {
	ID3D12GraphicsCommandList *cl;
	D3D12_CPU_DESCRIPTOR_HANDLE dsv;
	uint32_t flags;
	float depth;
	uint8_t stencil;
	uint8_t pad0[3];
	uint32_t rect_count;
};

struct dx12r_enhanced_barrier {
	ID3D12GraphicsCommandList *cl;
#if !defined(_WIN64)
	uint32_t cl_pad;
#endif
	uint32_t ng;
	uint32_t nb;
	uint32_t nt;
	uint32_t pad;
};
typedef char dx12r_enhanced_barrier_align_check[(sizeof(struct dx12r_enhanced_barrier) % 8u == 0u) ? 1 : -1];

struct dx12r_draw {
	ID3D12GraphicsCommandList *cl;
	uint32_t vcount;
	uint32_t icount;
	uint32_t start_v;
	uint32_t start_i;
};

struct dx12r_draw_idx {
	ID3D12GraphicsCommandList *cl;
	uint32_t icount;
	uint32_t inst_count;
	uint32_t start_idx;
	int32_t base_v;
	uint32_t start_inst;
	uint32_t pad;
};

struct dx12r_dispatch {
	ID3D12GraphicsCommandList *cl;
	uint32_t gx;
	uint32_t gy;
	uint32_t gz;
	uint32_t pad;
};

struct dx12r_copy_buf {
	ID3D12GraphicsCommandList *cl;
	ID3D12Resource *dst;
	uint64_t dst_off;
	ID3D12Resource *src;
	uint64_t src_off;
	uint64_t bytes;
};

struct dx12r_copy_tex {
	ID3D12GraphicsCommandList *cl;
	D3D12_TEXTURE_COPY_LOCATION dst;
	D3D12_TEXTURE_COPY_LOCATION src;
	D3D12_BOX box;
	uint32_t dst_x;
	uint32_t dst_y;
	uint32_t dst_z;
	uint32_t has_box;
};

struct dx12r_copy_res {
	ID3D12GraphicsCommandList *cl;
	ID3D12Resource *dst;
	ID3D12Resource *src;
};

static inline int dx12r_active_for(ID3D12GraphicsCommandList *cl)
{
	struct async_rec *q = CTIL_N(dx12_rec_q);
	return q != NULL && q->running != 0 && cl != NULL && cl == CTIL_N(dx12_rec_cl);
}

static inline void dx12r_drain_if_active(ID3D12GraphicsCommandList *cl)
{
	if (dx12r_active_for(cl))
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
}

static inline void dx12r_drain_before_release(void)
{
	struct async_rec *q;
	CTIL_N(dx12_cmd_lock)();
	q = CTIL_N(dx12_rec_q);
	if (q != NULL && q->running != 0)
		(void)async_rec_drain(q);
	CTIL_N(dx12_cmd_unlock)();
}

static inline void dx12r_set_pso(ID3D12GraphicsCommandList *cl, ID3D12PipelineState *pso)
{
	if (dx12r_active_for(cl)) {
		struct dx12r_ptr *p = (struct dx12r_ptr *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_SET_PSO, (uint32_t)sizeof *p);
		if (p) {
			p->cl = cl;
			p->obj = pso;
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_SetPipelineState(cl, pso);
}

static inline void dx12r_set_gfx_rs(ID3D12GraphicsCommandList *cl, ID3D12RootSignature *rs)
{
	if (dx12r_active_for(cl)) {
		struct dx12r_ptr *p = (struct dx12r_ptr *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_SET_GFX_RS, (uint32_t)sizeof *p);
		if (p) {
			p->cl = cl;
			p->obj = rs;
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_SetGraphicsRootSignature(cl, rs);
}

static inline void dx12r_set_cmp_rs(ID3D12GraphicsCommandList *cl, ID3D12RootSignature *rs)
{
	if (dx12r_active_for(cl)) {
		struct dx12r_ptr *p = (struct dx12r_ptr *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_SET_CMP_RS, (uint32_t)sizeof *p);
		if (p) {
			p->cl = cl;
			p->obj = rs;
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_SetComputeRootSignature(cl, rs);
}

static inline void dx12r_set_desc_heaps(ID3D12GraphicsCommandList *cl, uint32_t count,
	ID3D12DescriptorHeap *const *heaps)
{
	if (dx12r_active_for(cl) && count <= 4u) {
		struct dx12r_desc_heaps *p = (struct dx12r_desc_heaps *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_SET_DESC_HEAPS, (uint32_t)sizeof *p);
		if (p) {
			uint32_t i;
			p->cl = cl;
			p->count = count;
			p->pad = 0u;
			for (i = 0u; i < count; i++)
				p->heaps[i] = heaps[i];
			for (; i < 4u; i++)
				p->heaps[i] = NULL;
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	} else {
		dx12r_drain_if_active(cl);
	}
	ID3D12GraphicsCommandList_SetDescriptorHeaps(cl, count, heaps);
}

static inline void dx12r_set_root_u64(ID3D12GraphicsCommandList *cl, uint32_t op, uint32_t root_idx, uint64_t val)
{
	struct dx12r_root_u64 *p = (struct dx12r_root_u64 *)async_rec_reserve(
		CTIL_N(dx12_rec_q), op, (uint32_t)sizeof *p);
	if (p) {
		p->cl = cl;
		p->root_idx = root_idx;
		p->pad = 0u;
		p->val = val;
		async_rec_commit(CTIL_N(dx12_rec_q));
		return;
	}
	(void)async_rec_drain(CTIL_N(dx12_rec_q));
	{
		D3D12_GPU_DESCRIPTOR_HANDLE h;
		h.ptr = val;
		switch (op) {
		case DX12R_OP_SET_GFX_ROOT_DESC_TABLE:
			ID3D12GraphicsCommandList_SetGraphicsRootDescriptorTable(cl, root_idx, h);
			break;
		case DX12R_OP_SET_CMP_ROOT_DESC_TABLE:
			ID3D12GraphicsCommandList_SetComputeRootDescriptorTable(cl, root_idx, h);
			break;
		case DX12R_OP_SET_GFX_ROOT_CBV:
			ID3D12GraphicsCommandList_SetGraphicsRootConstantBufferView(cl, root_idx, val);
			break;
		case DX12R_OP_SET_GFX_ROOT_SRV:
			ID3D12GraphicsCommandList_SetGraphicsRootShaderResourceView(cl, root_idx, val);
			break;
		case DX12R_OP_SET_CMP_ROOT_CBV:
			ID3D12GraphicsCommandList_SetComputeRootConstantBufferView(cl, root_idx, val);
			break;
		case DX12R_OP_SET_CMP_ROOT_SRV:
			ID3D12GraphicsCommandList_SetComputeRootShaderResourceView(cl, root_idx, val);
			break;
		case DX12R_OP_SET_CMP_ROOT_UAV:
			ID3D12GraphicsCommandList_SetComputeRootUnorderedAccessView(cl, root_idx, val);
			break;
		default:
			break;
		}
	}
}

static inline void dx12r_set_gfx_root_desc_table(ID3D12GraphicsCommandList *cl, uint32_t root_idx,
	D3D12_GPU_DESCRIPTOR_HANDLE h)
{
	if (dx12r_active_for(cl)) {
		dx12r_set_root_u64(cl, DX12R_OP_SET_GFX_ROOT_DESC_TABLE, root_idx, (uint64_t)h.ptr);
		return;
	}
	ID3D12GraphicsCommandList_SetGraphicsRootDescriptorTable(cl, root_idx, h);
}

static inline void dx12r_set_cmp_root_desc_table(ID3D12GraphicsCommandList *cl, uint32_t root_idx,
	D3D12_GPU_DESCRIPTOR_HANDLE h)
{
	if (dx12r_active_for(cl)) {
		dx12r_set_root_u64(cl, DX12R_OP_SET_CMP_ROOT_DESC_TABLE, root_idx, (uint64_t)h.ptr);
		return;
	}
	ID3D12GraphicsCommandList_SetComputeRootDescriptorTable(cl, root_idx, h);
}

static inline void dx12r_set_gfx_root_cbv(ID3D12GraphicsCommandList *cl, uint32_t root_idx, uint64_t gpu_va)
{
	if (dx12r_active_for(cl)) {
		dx12r_set_root_u64(cl, DX12R_OP_SET_GFX_ROOT_CBV, root_idx, gpu_va);
		return;
	}
	ID3D12GraphicsCommandList_SetGraphicsRootConstantBufferView(cl, root_idx, gpu_va);
}

static inline void dx12r_set_gfx_root_srv(ID3D12GraphicsCommandList *cl, uint32_t root_idx, uint64_t gpu_va)
{
	if (dx12r_active_for(cl)) {
		dx12r_set_root_u64(cl, DX12R_OP_SET_GFX_ROOT_SRV, root_idx, gpu_va);
		return;
	}
	ID3D12GraphicsCommandList_SetGraphicsRootShaderResourceView(cl, root_idx, gpu_va);
}

static inline void dx12r_set_cmp_root_cbv(ID3D12GraphicsCommandList *cl, uint32_t root_idx, uint64_t gpu_va)
{
	if (dx12r_active_for(cl)) {
		dx12r_set_root_u64(cl, DX12R_OP_SET_CMP_ROOT_CBV, root_idx, gpu_va);
		return;
	}
	ID3D12GraphicsCommandList_SetComputeRootConstantBufferView(cl, root_idx, gpu_va);
}

static inline void dx12r_set_cmp_root_srv(ID3D12GraphicsCommandList *cl, uint32_t root_idx, uint64_t gpu_va)
{
	if (dx12r_active_for(cl)) {
		dx12r_set_root_u64(cl, DX12R_OP_SET_CMP_ROOT_SRV, root_idx, gpu_va);
		return;
	}
	ID3D12GraphicsCommandList_SetComputeRootShaderResourceView(cl, root_idx, gpu_va);
}

static inline void dx12r_set_cmp_root_uav(ID3D12GraphicsCommandList *cl, uint32_t root_idx, uint64_t gpu_va)
{
	if (dx12r_active_for(cl)) {
		dx12r_set_root_u64(cl, DX12R_OP_SET_CMP_ROOT_UAV, root_idx, gpu_va);
		return;
	}
	ID3D12GraphicsCommandList_SetComputeRootUnorderedAccessView(cl, root_idx, gpu_va);
}

static inline void dx12r_set_gfx_root_32bit_consts(ID3D12GraphicsCommandList *cl, uint32_t root_idx, uint32_t count,
	const void *data, uint32_t dest_offset)
{
	if (dx12r_active_for(cl)) {
		if (count <= 0x40000u) {
			uint32_t total = (uint32_t)sizeof(struct dx12r_root_consts) + count * 4u;
			struct dx12r_root_consts *p = (struct dx12r_root_consts *)async_rec_reserve(
				CTIL_N(dx12_rec_q), DX12R_OP_SET_GFX_ROOT_32BIT_CONSTS, total);
			if (p) {
				p->cl = cl;
				p->root_idx = root_idx;
				p->count = count;
				p->dest_offset = dest_offset;
				p->pad = 0u;
				if (count > 0u)
					memcpy((uint8_t *)p + sizeof *p, data, (size_t)count * 4u);
				async_rec_commit(CTIL_N(dx12_rec_q));
				return;
			}
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_SetGraphicsRoot32BitConstants(cl, root_idx, count, data, dest_offset);
}

static inline void dx12r_set_cmp_root_32bit_consts(ID3D12GraphicsCommandList *cl, uint32_t root_idx, uint32_t count,
	const void *data, uint32_t dest_offset)
{
	if (dx12r_active_for(cl)) {
		if (count <= 0x40000u) {
			uint32_t total = (uint32_t)sizeof(struct dx12r_root_consts) + count * 4u;
			struct dx12r_root_consts *p = (struct dx12r_root_consts *)async_rec_reserve(
				CTIL_N(dx12_rec_q), DX12R_OP_SET_CMP_ROOT_32BIT_CONSTS, total);
			if (p) {
				p->cl = cl;
				p->root_idx = root_idx;
				p->count = count;
				p->dest_offset = dest_offset;
				p->pad = 0u;
				if (count > 0u)
					memcpy((uint8_t *)p + sizeof *p, data, (size_t)count * 4u);
				async_rec_commit(CTIL_N(dx12_rec_q));
				return;
			}
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_SetComputeRoot32BitConstants(cl, root_idx, count, data, dest_offset);
}

static inline void dx12r_rs_set_viewports(ID3D12GraphicsCommandList *cl, uint32_t count, const D3D12_VIEWPORT *vps)
{
	if (dx12r_active_for(cl)) {
		if (count <= (0x100000u / (uint32_t)sizeof(D3D12_VIEWPORT))) {
			uint32_t total = (uint32_t)sizeof(struct dx12r_count_hdr) +
					 count * (uint32_t)sizeof(D3D12_VIEWPORT);
			struct dx12r_count_hdr *p = (struct dx12r_count_hdr *)async_rec_reserve(
				CTIL_N(dx12_rec_q), DX12R_OP_RS_SET_VIEWPORTS, total);
			if (p) {
				p->cl = cl;
				p->count = count;
				p->pad = 0u;
				if (count > 0u)
					memcpy((uint8_t *)p + sizeof *p, vps, (size_t)count * sizeof *vps);
				async_rec_commit(CTIL_N(dx12_rec_q));
				return;
			}
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_RSSetViewports(cl, count, vps);
}

static inline void dx12r_rs_set_scissor_rects(ID3D12GraphicsCommandList *cl, uint32_t count, const D3D12_RECT *rects)
{
	if (dx12r_active_for(cl)) {
		if (count <= (0x100000u / (uint32_t)sizeof(D3D12_RECT))) {
			uint32_t total = (uint32_t)sizeof(struct dx12r_count_hdr) +
					 count * (uint32_t)sizeof(D3D12_RECT);
			struct dx12r_count_hdr *p = (struct dx12r_count_hdr *)async_rec_reserve(
				CTIL_N(dx12_rec_q), DX12R_OP_RS_SET_SCISSORS, total);
			if (p) {
				p->cl = cl;
				p->count = count;
				p->pad = 0u;
				if (count > 0u)
					memcpy((uint8_t *)p + sizeof *p, rects, (size_t)count * sizeof *rects);
				async_rec_commit(CTIL_N(dx12_rec_q));
				return;
			}
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_RSSetScissorRects(cl, count, rects);
}

static inline void dx12r_om_set_render_targets(ID3D12GraphicsCommandList *cl, uint32_t rtv_count,
	const D3D12_CPU_DESCRIPTOR_HANDLE *rtvs, BOOL single_handle, const D3D12_CPU_DESCRIPTOR_HANDLE *dsv)
{
	if (dx12r_active_for(cl) && rtv_count <= 8u) {
		struct dx12r_om_rt *p = (struct dx12r_om_rt *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_OM_SET_RENDER_TARGETS, (uint32_t)sizeof *p);
		if (p) {
			uint32_t ncopy = (rtv_count > 0u && rtvs) ? (single_handle ? 1u : rtv_count) : 0u;
			memset(p, 0, sizeof *p);
			p->cl = cl;
			p->rtv_count = (rtvs && rtv_count > 0u) ? rtv_count : 0u;
			p->single_handle = single_handle ? 1u : 0u;
			if (ncopy > 0u)
				memcpy(p->rtvs, rtvs, (size_t)ncopy * sizeof *rtvs);
			if (dsv) {
				p->has_dsv = 1u;
				p->dsv = *dsv;
			}
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	} else {
		dx12r_drain_if_active(cl);
	}
	ID3D12GraphicsCommandList_OMSetRenderTargets(cl, rtv_count, rtvs, single_handle, dsv);
}

static inline void dx12r_begin_render_pass(ID3D12GraphicsCommandList *cl, uint32_t rt_count,
	const D3D12_RENDER_PASS_RENDER_TARGET_DESC *rts, const D3D12_RENDER_PASS_DEPTH_STENCIL_DESC *ds,
	D3D12_RENDER_PASS_FLAGS flags)
{
	if (dx12r_active_for(cl) && rt_count <= 8u) {
		struct dx12r_begin_rp *p = (struct dx12r_begin_rp *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_BEGIN_RENDER_PASS, (uint32_t)sizeof *p);
		if (p) {
			memset(p, 0, sizeof *p);
			p->cl = cl;
			p->rt_count = (rts && rt_count > 0u) ? rt_count : 0u;
			p->has_ds = ds ? 1u : 0u;
			p->flags = (uint32_t)flags;
			if (p->rt_count > 0u)
				memcpy(p->rts, rts, (size_t)p->rt_count * sizeof *rts);
			if (ds)
				p->ds = *ds;
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	} else {
		dx12r_drain_if_active(cl);
	}
	{
		ID3D12GraphicsCommandList4 *cl4 = NULL;
		if (SUCCEEDED(ID3D12GraphicsCommandList_QueryInterface(cl, &IID_ID3D12GraphicsCommandList4,
								       (void **)&cl4)) &&
		    cl4) {
			ID3D12GraphicsCommandList4_BeginRenderPass(cl4, rt_count, rt_count ? rts : NULL, ds, flags);
			ID3D12GraphicsCommandList4_Release(cl4);
		}
	}
}

static inline void dx12r_end_render_pass(ID3D12GraphicsCommandList *cl)
{
	if (dx12r_active_for(cl)) {
		struct dx12r_cl_only *p = (struct dx12r_cl_only *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_END_RENDER_PASS, (uint32_t)sizeof *p);
		if (p) {
			p->cl = cl;
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	{
		ID3D12GraphicsCommandList4 *cl4 = NULL;
		if (SUCCEEDED(ID3D12GraphicsCommandList_QueryInterface(cl, &IID_ID3D12GraphicsCommandList4,
								       (void **)&cl4)) &&
		    cl4) {
			ID3D12GraphicsCommandList4_EndRenderPass(cl4);
			ID3D12GraphicsCommandList4_Release(cl4);
		}
	}
}

static inline void dx12r_om_set_blend_factor(ID3D12GraphicsCommandList *cl, const float rgba[4])
{
	if (dx12r_active_for(cl)) {
		struct dx12r_blend *p = (struct dx12r_blend *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_OM_SET_BLEND_FACTOR, (uint32_t)sizeof *p);
		if (p) {
			p->cl = cl;
			memcpy(p->rgba, rgba, sizeof p->rgba);
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_OMSetBlendFactor(cl, rgba);
}

static inline void dx12r_om_set_stencil_ref(ID3D12GraphicsCommandList *cl, uint32_t stencil_ref)
{
	if (dx12r_active_for(cl)) {
		struct dx12r_u32 *p = (struct dx12r_u32 *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_OM_SET_STENCIL_REF, (uint32_t)sizeof *p);
		if (p) {
			p->cl = cl;
			p->val = stencil_ref;
			p->pad = 0u;
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_OMSetStencilRef(cl, stencil_ref);
}

static inline void dx12r_ia_set_topology(ID3D12GraphicsCommandList *cl, D3D12_PRIMITIVE_TOPOLOGY topology)
{
	if (dx12r_active_for(cl)) {
		struct dx12r_u32 *p = (struct dx12r_u32 *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_IA_SET_TOPOLOGY, (uint32_t)sizeof *p);
		if (p) {
			p->cl = cl;
			p->val = (uint32_t)topology;
			p->pad = 0u;
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_IASetPrimitiveTopology(cl, topology);
}

static inline void dx12r_ia_set_vb(ID3D12GraphicsCommandList *cl, uint32_t start_slot, uint32_t count,
	const D3D12_VERTEX_BUFFER_VIEW *views)
{
	if (dx12r_active_for(cl)) {
		uint32_t vcount = views ? count : 0u;
		if (vcount <= (0x100000u / (uint32_t)sizeof(D3D12_VERTEX_BUFFER_VIEW))) {
			uint32_t total = (uint32_t)sizeof(struct dx12r_ia_vb) +
					 vcount * (uint32_t)sizeof(D3D12_VERTEX_BUFFER_VIEW);
			struct dx12r_ia_vb *p = (struct dx12r_ia_vb *)async_rec_reserve(
				CTIL_N(dx12_rec_q), DX12R_OP_IA_SET_VB, total);
			if (p) {
				p->cl = cl;
#if !defined(_WIN64)
				p->cl_pad = 0u;
#endif
				p->start_slot = start_slot;
				p->count = count;
				p->has_views = views ? 1u : 0u;
				p->pad = 0u;
				if (vcount > 0u)
					memcpy((uint8_t *)p + sizeof *p, views, (size_t)vcount * sizeof *views);
				async_rec_commit(CTIL_N(dx12_rec_q));
				return;
			}
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_IASetVertexBuffers(cl, start_slot, count, views);
}

static inline void dx12r_ia_set_ib(ID3D12GraphicsCommandList *cl, const D3D12_INDEX_BUFFER_VIEW *view)
{
	if (dx12r_active_for(cl)) {
		struct dx12r_ia_ib *p = (struct dx12r_ia_ib *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_IA_SET_IB, (uint32_t)sizeof *p);
		if (p) {
			memset(p, 0, sizeof *p);
			p->cl = cl;
			if (view) {
				p->has_view = 1u;
				p->view = *view;
			}
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_IASetIndexBuffer(cl, view);
}

static inline void dx12r_clear_rtv(ID3D12GraphicsCommandList *cl, D3D12_CPU_DESCRIPTOR_HANDLE rtv,
	const float rgba[4], uint32_t rect_count, const D3D12_RECT *rects)
{
	if (dx12r_active_for(cl)) {
		uint32_t rcnt = rects ? rect_count : 0u;
		if (rcnt <= (0x100000u / (uint32_t)sizeof(D3D12_RECT))) {
			uint32_t total = (uint32_t)sizeof(struct dx12r_clear_rtv) +
					 rcnt * (uint32_t)sizeof(D3D12_RECT);
			struct dx12r_clear_rtv *p = (struct dx12r_clear_rtv *)async_rec_reserve(
				CTIL_N(dx12_rec_q), DX12R_OP_CLEAR_RTV, total);
			if (p) {
				p->cl = cl;
				p->rtv = rtv;
				memcpy(p->rgba, rgba, sizeof p->rgba);
				p->rect_count = rcnt;
				p->pad = 0u;
				if (rcnt > 0u)
					memcpy((uint8_t *)p + sizeof *p, rects, (size_t)rcnt * sizeof *rects);
				async_rec_commit(CTIL_N(dx12_rec_q));
				return;
			}
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_ClearRenderTargetView(cl, rtv, rgba, rect_count, rects);
}

static inline void dx12r_clear_dsv(ID3D12GraphicsCommandList *cl, D3D12_CPU_DESCRIPTOR_HANDLE dsv,
	D3D12_CLEAR_FLAGS flags, float depth, uint8_t stencil, uint32_t rect_count, const D3D12_RECT *rects)
{
	if (dx12r_active_for(cl)) {
		uint32_t rcnt = rects ? rect_count : 0u;
		if (rcnt <= (0x100000u / (uint32_t)sizeof(D3D12_RECT))) {
			uint32_t total = (uint32_t)sizeof(struct dx12r_clear_dsv) +
					 rcnt * (uint32_t)sizeof(D3D12_RECT);
			struct dx12r_clear_dsv *p = (struct dx12r_clear_dsv *)async_rec_reserve(
				CTIL_N(dx12_rec_q), DX12R_OP_CLEAR_DSV, total);
			if (p) {
				memset(p, 0, sizeof *p);
				p->cl = cl;
				p->dsv = dsv;
				p->flags = (uint32_t)flags;
				p->depth = depth;
				p->stencil = stencil;
				p->rect_count = rcnt;
				if (rcnt > 0u)
					memcpy((uint8_t *)p + sizeof *p, rects, (size_t)rcnt * sizeof *rects);
				async_rec_commit(CTIL_N(dx12_rec_q));
				return;
			}
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_ClearDepthStencilView(cl, dsv, flags, depth, stencil, rect_count, rects);
}

static inline void dx12r_resource_barrier(ID3D12GraphicsCommandList *cl, uint32_t count,
	const D3D12_RESOURCE_BARRIER *barriers)
{
	if (dx12r_active_for(cl)) {
		if (count > 0u && count <= (0x100000u / (uint32_t)sizeof(D3D12_RESOURCE_BARRIER))) {
			uint32_t total = (uint32_t)sizeof(struct dx12r_count_hdr) +
					 count * (uint32_t)sizeof(D3D12_RESOURCE_BARRIER);
			struct dx12r_count_hdr *p = (struct dx12r_count_hdr *)async_rec_reserve(
				CTIL_N(dx12_rec_q), DX12R_OP_RESOURCE_BARRIER, total);
			if (p) {
				p->cl = cl;
				p->count = count;
				p->pad = 0u;
				memcpy((uint8_t *)p + sizeof *p, barriers, (size_t)count * sizeof *barriers);
				async_rec_commit(CTIL_N(dx12_rec_q));
				return;
			}
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_ResourceBarrier(cl, count, barriers);
}

static inline int dx12r_enhanced_barrier(ID3D12GraphicsCommandList *cl, UINT32 num_groups,
	const D3D12_BARRIER_GROUP *groups)
{
	if (dx12r_active_for(cl)) {
		uint64_t ng = 0u, nb = 0u, nt = 0u;
		uint32_t i;
		uint64_t gbytes = 0u, bbytes = 0u, tbytes = 0u, total = 0x100001u;
		for (i = 0u; i < num_groups; i++) {
			if (groups[i].Type == D3D12_BARRIER_TYPE_GLOBAL && groups[i].pGlobalBarriers)
				ng += (uint64_t)groups[i].NumBarriers;
			else if (groups[i].Type == D3D12_BARRIER_TYPE_BUFFER && groups[i].pBufferBarriers)
				nb += (uint64_t)groups[i].NumBarriers;
			else if (groups[i].Type == D3D12_BARRIER_TYPE_TEXTURE && groups[i].pTextureBarriers)
				nt += (uint64_t)groups[i].NumBarriers;
		}
		if (ng == 0u && nb == 0u && nt == 0u)
			return 1;
		if (ng <= (0x100000u / sizeof(D3D12_GLOBAL_BARRIER)) &&
		    nb <= (0x100000u / sizeof(D3D12_BUFFER_BARRIER)) &&
		    nt <= (0x100000u / sizeof(D3D12_TEXTURE_BARRIER))) {
			gbytes = ng * sizeof(D3D12_GLOBAL_BARRIER);
			bbytes = nb * sizeof(D3D12_BUFFER_BARRIER);
			tbytes = nt * sizeof(D3D12_TEXTURE_BARRIER);
			total = (uint64_t)sizeof(struct dx12r_enhanced_barrier) + gbytes + bbytes + tbytes;
		}
		if (total <= 0x100000u) {
			struct dx12r_enhanced_barrier *p = (struct dx12r_enhanced_barrier *)async_rec_reserve(
				CTIL_N(dx12_rec_q), DX12R_OP_ENHANCED_BARRIER, (uint32_t)total);
			if (p) {
				uint8_t *dst = (uint8_t *)p + sizeof *p;
				uint8_t *gp = dst;
				uint8_t *bp = gp + gbytes;
				uint8_t *tp = bp + bbytes;
				p->cl = cl;
#if !defined(_WIN64)
				p->cl_pad = 0u;
#endif
				p->ng = (uint32_t)ng;
				p->nb = (uint32_t)nb;
				p->nt = (uint32_t)nt;
				p->pad = 0u;
				for (i = 0u; i < num_groups; i++) {
					if (groups[i].Type == D3D12_BARRIER_TYPE_GLOBAL &&
					    groups[i].pGlobalBarriers && groups[i].NumBarriers > 0u) {
						size_t sz = (size_t)groups[i].NumBarriers * sizeof(D3D12_GLOBAL_BARRIER);
						memcpy(gp, groups[i].pGlobalBarriers, sz);
						gp += sz;
					} else if (groups[i].Type == D3D12_BARRIER_TYPE_BUFFER &&
						   groups[i].pBufferBarriers && groups[i].NumBarriers > 0u) {
						size_t sz = (size_t)groups[i].NumBarriers * sizeof(D3D12_BUFFER_BARRIER);
						memcpy(bp, groups[i].pBufferBarriers, sz);
						bp += sz;
					} else if (groups[i].Type == D3D12_BARRIER_TYPE_TEXTURE &&
						   groups[i].pTextureBarriers && groups[i].NumBarriers > 0u) {
						size_t sz = (size_t)groups[i].NumBarriers * sizeof(D3D12_TEXTURE_BARRIER);
						memcpy(tp, groups[i].pTextureBarriers, sz);
						tp += sz;
					}
				}
				async_rec_commit(CTIL_N(dx12_rec_q));
				return 1;
			}
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	return CTIL_N(dx12_cmd_emit_enhanced_barriers_direct)(cl, num_groups, groups);
}

static inline void dx12r_draw_instanced(ID3D12GraphicsCommandList *cl, uint32_t vcount, uint32_t icount,
	uint32_t start_v, uint32_t start_i)
{
	if (dx12r_active_for(cl)) {
		struct dx12r_draw *p = (struct dx12r_draw *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_DRAW_INSTANCED, (uint32_t)sizeof *p);
		if (p) {
			p->cl = cl;
			p->vcount = vcount;
			p->icount = icount;
			p->start_v = start_v;
			p->start_i = start_i;
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_DrawInstanced(cl, vcount, icount, start_v, start_i);
}

static inline void dx12r_draw_indexed_instanced(ID3D12GraphicsCommandList *cl, uint32_t icount, uint32_t inst_count,
	uint32_t start_idx, int32_t base_v, uint32_t start_inst)
{
	if (dx12r_active_for(cl)) {
		struct dx12r_draw_idx *p = (struct dx12r_draw_idx *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_DRAW_INDEXED_INSTANCED, (uint32_t)sizeof *p);
		if (p) {
			p->cl = cl;
			p->icount = icount;
			p->inst_count = inst_count;
			p->start_idx = start_idx;
			p->base_v = base_v;
			p->start_inst = start_inst;
			p->pad = 0u;
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_DrawIndexedInstanced(cl, icount, inst_count, start_idx, base_v, start_inst);
}

static inline void dx12r_dispatch(ID3D12GraphicsCommandList *cl, uint32_t gx, uint32_t gy, uint32_t gz)
{
	if (dx12r_active_for(cl)) {
		struct dx12r_dispatch *p = (struct dx12r_dispatch *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_DISPATCH, (uint32_t)sizeof *p);
		if (p) {
			p->cl = cl;
			p->gx = gx;
			p->gy = gy;
			p->gz = gz;
			p->pad = 0u;
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_Dispatch(cl, gx, gy, gz);
}

static inline void dx12r_copy_buffer_region(ID3D12GraphicsCommandList *cl, ID3D12Resource *dst, uint64_t dst_off,
	ID3D12Resource *src, uint64_t src_off, uint64_t bytes)
{
	if (dx12r_active_for(cl)) {
		struct dx12r_copy_buf *p = (struct dx12r_copy_buf *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_COPY_BUFFER_REGION, (uint32_t)sizeof *p);
		if (p) {
			p->cl = cl;
			p->dst = dst;
			p->dst_off = dst_off;
			p->src = src;
			p->src_off = src_off;
			p->bytes = bytes;
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_CopyBufferRegion(cl, dst, dst_off, src, src_off, bytes);
}

static inline void dx12r_copy_texture_region(ID3D12GraphicsCommandList *cl,
	const D3D12_TEXTURE_COPY_LOCATION *dst, uint32_t dst_x, uint32_t dst_y, uint32_t dst_z,
	const D3D12_TEXTURE_COPY_LOCATION *src, const D3D12_BOX *box)
{
	if (dx12r_active_for(cl)) {
		struct dx12r_copy_tex *p = (struct dx12r_copy_tex *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_COPY_TEXTURE_REGION, (uint32_t)sizeof *p);
		if (p) {
			memset(p, 0, sizeof *p);
			p->cl = cl;
			p->dst = *dst;
			p->src = *src;
			p->dst_x = dst_x;
			p->dst_y = dst_y;
			p->dst_z = dst_z;
			if (box) {
				p->has_box = 1u;
				p->box = *box;
			}
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_CopyTextureRegion(cl, dst, dst_x, dst_y, dst_z, src, box);
}

static inline void dx12r_copy_resource(ID3D12GraphicsCommandList *cl, ID3D12Resource *dst, ID3D12Resource *src)
{
	if (dx12r_active_for(cl)) {
		struct dx12r_copy_res *p = (struct dx12r_copy_res *)async_rec_reserve(
			CTIL_N(dx12_rec_q), DX12R_OP_COPY_RESOURCE, (uint32_t)sizeof *p);
		if (p) {
			p->cl = cl;
			p->dst = dst;
			p->src = src;
			async_rec_commit(CTIL_N(dx12_rec_q));
			return;
		}
		(void)async_rec_drain(CTIL_N(dx12_rec_q));
	}
	ID3D12GraphicsCommandList_CopyResource(cl, dst, src);
}

#endif
