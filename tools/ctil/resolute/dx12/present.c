/* present.c - D3D12 presenter device layer (pure C99).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Direct3D 12 counterpart of tools/ctil/resolute/vulkan/present.c and
 * tools/ctil/resolute/metal/present.m, compiled with -std=c99 -Wall -Wextra
 * -Werror on Windows. Manages ID3D12Device, ID3D12CommandQueue, per-slot
 * ID3D12CommandAllocator + ID3D12GraphicsCommandList, ID3D12Fence sync,
 * descriptor heaps (RTV, DSV, CBV/SRV/UAV, SAMPLER), upload ring, offscreen
 * render targets, textures, readback staging, pixel query, and PPM dump.
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "dx12_priv.h"
#include "../common/async_rec.h"
#include "../common/async_retire.h"
#include "../common/gpu_slab.h"
#include "../common/gpu_timeline.h"
#include "../common/pbuf_pool.h"
#include "../common/pso_save.h"
#include "../common/present_limits.h"
#include "../common/present_row.h"
#include "../common/setting.h" /* --dump-frames, --shade-debug: the platform's store */
#if defined(__has_include) && __has_include("unix.h")
#include "unix.h"
#endif

#ifdef CTIL_HOSTISA_TABLE
#include CTIL_HOSTISA_TABLE
#endif

#ifndef HC_DX12_PRESENT_INDEPENDENT_FLIP
#define HC_DX12_PRESENT_INDEPENDENT_FLIP 1
#define HC_DX12_PRESENT_DWM_FLIP 2
#define HC_DX12_PRESENT_BLT_COPY 3
#endif
#ifndef HOSTISA_DX12_PRESENT
#define HOSTISA_DX12_PRESENT 0
#endif
#ifndef HC_DX12_TEARING_ALLOW_TEARING
#define HC_DX12_TEARING_ALLOW_TEARING 1
#define HC_DX12_TEARING_VSYNC 2
#endif
#ifndef HOSTISA_DX12_TEARING
#define HOSTISA_DX12_TEARING 0
#endif
#ifndef HC_DX12_ANCHOR_FRAME_STATS
#define HC_DX12_ANCHOR_FRAME_STATS 1
#define HC_DX12_ANCHOR_D3DKMT_VBLANK 2
#define HC_DX12_ANCHOR_PACE 3
#endif
#ifndef HOSTISA_DX12_ANCHOR
#define HOSTISA_DX12_ANCHOR 0
#endif
#ifndef HC_DX12_WAIT_WAITABLE
#define HC_DX12_WAIT_WAITABLE 1
#define HC_DX12_WAIT_FENCE_POLL 2
#endif
#ifndef HOSTISA_DX12_WAIT
#define HOSTISA_DX12_WAIT 0
#endif

#define DX12P_CAN(choice, alt) (HOSTISA_DX12_##choice == 0 || HOSTISA_DX12_##choice == HC_DX12_##choice##_##alt)

#if defined(CTIL_WINDOW_WIN) && !defined(CTIL_WINDOW_GDI)
#define DX12P_WINDOW 1
#include "../window/window.h"
#include "hostframe.h"
#else
#define DX12P_WINDOW 0
#endif

#ifdef XSPE_HAVE_COMMIT_C
#include "xspe_commit.h"
#endif

#ifdef CTIL_HAVE_HOST_VAR_DX12_STATE
#define DX12P_STATE_SYNC() do { \
	CTIL_N(dx12_state).tex_stage_used = P.tex_stage_used; \
	CTIL_N(dx12_state).upload_size = P.upload_size; \
} while (0)
#define DX12P_IS_UMA() (CTIL_N(dx12_state).is_uma)
#define DX12P_IS_CC_UMA() (CTIL_N(dx12_state).is_cc_uma)
#define DX12P_BAR_UPLOAD_CAP() (CTIL_N(dx12_state).bar_upload_cap)
#else
#define DX12P_STATE_SYNC() ((void)0)
#define DX12P_IS_UMA() CTIL_N(host_dx12_is_uma)()
#define DX12P_IS_CC_UMA() CTIL_N(host_dx12_is_cc_uma)()
#define DX12P_BAR_UPLOAD_CAP() (0u)
#endif
#define DX12P_IN_FLIGHT (P.limits.frames)
#define DX12P_SWAPCHAIN_BUFFERS 3u
#define DX12P_TEX_UNITS 32u /* a draw's texture units: +PRESENT-TEX-UNITS+ in src/present/dx12hosts.lisp */
#define DX12P_MAX_SRV_VIEWS 2048u
#define DX12P_MAX_SAMPLER_DEFS 512u
#define DX12P_MAX_PERSIST_SAMPLERS 256u
#define DX12P_MAX_CBV_EXTRA_BANKS 18u
#define DX12P_SO_TABLES_PER_SLOT (P.limits.so_uav_tables_per_slot)
#define DX12P_MAX_SO_UAV (DX12P_IN_FLIGHT * DX12P_SO_TABLES_PER_SLOT * 16u)
#define DX12P_CS_UAV_TABLES_PER_SLOT (P.limits.cs_uav_tables_per_slot)
#define DX12P_MAX_CS_UAV (DX12P_IN_FLIGHT * DX12P_CS_UAV_TABLES_PER_SLOT * 16u)
#define DX12P_SMP_TABLE_STORAGE ((D3D12_MAX_SHADER_VISIBLE_SAMPLER_HEAP_SIZE - DX12P_MAX_PERSIST_SAMPLERS) / DX12P_TEX_UNITS)
#define DX12P_SMP_TABLES_PER_SLOT ((P.limits.samplers - DX12P_MAX_PERSIST_SAMPLERS) / DX12P_IN_FLIGHT / DX12P_TEX_UNITS)
#define DX12P_SRV_TABLES_PER_SLOT (P.limits.extra_srv / DX12P_IN_FLIGHT / DX12P_TEX_UNITS)
#define DX12P_SRV_CACHE_SLOTS 256u
#define DX12P_SMP_CACHE_SLOTS 64u
#define DX12P_CBV_CACHE_SLOTS 128u
#define DX12P_UAV_CACHE_SLOTS 64u
#define DX12P_MAX_SHADERS 2048u
#define DX12P_UPLOAD_MIN (1u * 1024u * 1024u)
#define DX12P_TEX_STAGE_SLOT_SIZE (P.limits.tex_stage / DX12P_IN_FLIGHT)
#define DX12P_FLAG_NO_POOL       16u
#define DX12P_QUERY_CAP          8192u /* occlusion queries per frame-in-flight slot */
#define DX12P_QUERY_MARK_CAP     256u  /* batched occlusion query marks */

struct dx12p_uav_key {
	uint32_t id;
	uint32_t gen;
	uint32_t dim;
};

struct dx12p_pool_entry {
	ID3D12Resource *res;
	uint64_t bytes;
	uint32_t w;
	uint32_t h;
	uint32_t d;
	uint32_t layers;
	uint32_t levels;
	uint32_t flags;
	DXGI_FORMAT fmt;
	D3D12_RESOURCE_STATES state;
	uint8_t is_depth;
	uint8_t is_uma_direct;
	uint8_t poolable;
	uint8_t needs_discard;
	struct gpu_slab_block slab_block;
};
#define DX12P_BARRIER_BATCH_MAX 32u

struct dx12p_target {
	ID3D12Resource *res;
	uint32_t w;
	uint32_t h;
	uint32_t d;
	uint32_t layers;
	uint32_t levels;
	DXGI_FORMAT fmt;
	D3D12_RESOURCE_STATES state;
	int is_depth;
	int has_rtv;
	int has_dsv;
	int has_srv;
	int has_stencil_srv;
	int has_uav;
	int is_uma_direct;
	int used; /* a command list has taken it for something else than an upload */
	uint8_t needs_discard; /* placed RT/DS requires DiscardResource before first partial clear/draw */
	uint32_t flags;
	uint32_t gen;
	struct gpu_slab_block slab_block;
};

static SRWLOCK dx12_nvdec_lock = SRWLOCK_INIT;

static struct {
	struct present_limits limits;
	int open;
	uint32_t width;
	uint32_t height;
	uint32_t frames;
	IDXGIFactory4 *factory;
	IDXGIAdapter1 *adapter;
	char adapter_name[256];
	ID3D12Device *dev;
	ID3D12Device1 *dev1;
	ID3D12PipelineLibrary *pso_lib;
	ID3D12PipelineLibrary1 *pso_lib1;
	uint8_t *pso_lib_buf;
	uint64_t pso_lib_key_lo;
	uint64_t pso_lib_key_hi;
	struct pso_save_st pso_lib_save;
	uint32_t pso_lib_save_gen;
	ID3D12CommandQueue *queue;
	ID3D12CommandAllocator *alloc[PRESENT_DX_SLOTS];
	ID3D12GraphicsCommandList *cl_slot[PRESENT_DX_SLOTS];
	ID3D12GraphicsCommandList *cl;
	ID3D12Fence *fence;
	HANDLE fence_event;
	uint64_t next_fence_val;
	struct gpu_timeline tl;
	struct gpu_defer_ring defer_ring;
	struct pbuf_pool pbuf_pool;
	uint64_t slot_fence_val[PRESENT_DX_SLOTS];
	uint64_t slot_submit_seq[PRESENT_DX_SLOTS];
	struct async_rec rec_q;
	struct async_pso pso_q;
	struct async_retire retire_q;
	uint32_t slot;
	uint32_t last_submit_slot;
	int recording;
	uint64_t cmd_gen;
	D3D12_RESOURCE_BARRIER pending_barriers[DX12P_BARRIER_BATCH_MAX];
	uint32_t pending_barrier_n;
	/* Descriptor heaps */
	ID3D12DescriptorHeap *rtv_heap;
	ID3D12DescriptorHeap *dsv_heap;
	ID3D12DescriptorHeap *srv_heap;
	ID3D12DescriptorHeap *sampler_heap;
	ID3D12DescriptorHeap *srv_cpu_heap;
	ID3D12DescriptorHeap *smp_cpu_heap;
	uint32_t rtv_inc;
	uint32_t dsv_inc;
	uint32_t srv_inc;
	uint32_t sampler_inc;
	uint32_t next_sampler;
	uint8_t srv_view_used[DX12P_MAX_SRV_VIEWS];
	uint32_t srv_view_img[DX12P_MAX_SRV_VIEWS];
	uint32_t srv_gen[DX12P_MAX_SRV_VIEWS];
	uint8_t smp_def_used[DX12P_MAX_SAMPLER_DEFS];
	uint32_t smp_gen[DX12P_MAX_SAMPLER_DEFS];
	uint32_t srv_tbl_used[PRESENT_DX_SLOTS];
	uint64_t srv_last_keys[PRESENT_DX_SLOTS][DX12P_TEX_UNITS];
	uint64_t srv_last_gpu[PRESENT_DX_SLOTS];
	uint32_t srv_last_hash[PRESENT_DX_SLOTS];
	uint8_t srv_last_hi[PRESENT_DX_SLOTS];
	int srv_last_valid[PRESENT_DX_SLOTS];
	uint64_t srv_cache_keys[PRESENT_DX_SLOTS][DX12P_SRV_CACHE_SLOTS][DX12P_TEX_UNITS];
	uint32_t srv_cache_hash[PRESENT_DX_SLOTS][DX12P_SRV_CACHE_SLOTS];
	uint64_t srv_cache_gpu[PRESENT_DX_SLOTS][DX12P_SRV_CACHE_SLOTS];
	uint8_t srv_cache_hi[PRESENT_DX_SLOTS][DX12P_SRV_CACHE_SLOTS];
	uint8_t srv_cache_valid[PRESENT_DX_SLOTS][DX12P_SRV_CACHE_SLOTS];
	uint32_t smp_tbl_count[PRESENT_DX_SLOTS];
	uint64_t smp_tbl_keys[PRESENT_DX_SLOTS][DX12P_SMP_TABLE_STORAGE][DX12P_TEX_UNITS];
	uint32_t smp_tbl_hash[PRESENT_DX_SLOTS][DX12P_SMP_TABLE_STORAGE];
	uint8_t smp_tbl_hi[PRESENT_DX_SLOTS][DX12P_SMP_TABLE_STORAGE];
	uint16_t smp_ht[PRESENT_DX_SLOTS][DX12P_SMP_CACHE_SLOTS];
	uint32_t smp_last_idx[PRESENT_DX_SLOTS];
	uint32_t smp_last_hash[PRESENT_DX_SLOTS];
	int smp_last_valid[PRESENT_DX_SLOTS];
	uint32_t cbv_desc_used[PRESENT_DX_SLOTS];
	uint32_t cbv_cache_count[PRESENT_DX_SLOTS][4][DX12P_CBV_CACHE_SLOTS];
	uint64_t cbv_cache_va[PRESENT_DX_SLOTS][4][DX12P_CBV_CACHE_SLOTS][DX12P_MAX_CBV_EXTRA_BANKS];
	uint32_t cbv_cache_sz[PRESENT_DX_SLOTS][4][DX12P_CBV_CACHE_SLOTS][DX12P_MAX_CBV_EXTRA_BANKS];
	uint32_t cbv_cache_hash[PRESENT_DX_SLOTS][4][DX12P_CBV_CACHE_SLOTS];
	uint64_t cbv_cache_gpu[PRESENT_DX_SLOTS][4][DX12P_CBV_CACHE_SLOTS];
	uint8_t cbv_cache_valid[PRESENT_DX_SLOTS][4][DX12P_CBV_CACHE_SLOTS];
	uint64_t bound_rs_gen;
	uint64_t bound_srv_gpu;
	uint64_t bound_smp_gpu;
	uint64_t bound_uav_gpu;
	uint32_t bound_srv_slot;
	uint32_t bound_smp_slot;
	uint32_t bound_uav_slot;
	uint64_t bound_cbv_tbl_gpu[4];
	uint32_t bound_cbv_tbl_slot[4];
	int heaps_bound;
	uint32_t srv_root_slot;
	uint32_t smp_root_slot;
	/* Stream-out buffers (u8..u11) + 32B params buffer (u12) */
	struct { ID3D12Resource *res; uint64_t gpu_va; uint64_t sz; D3D12_RESOURCE_STATES state; } so_bufs[PRESENT_SO_BUFS];
	ID3D12Resource *so_param_buf;
	uint32_t so_uav_used[PRESENT_DX_SLOTS];
	uint32_t cs_uav_used[PRESENT_DX_SLOTS];
	struct dx12p_uav_key cs_uav_last_keys[PRESENT_DX_SLOTS][8];
	uint64_t cs_uav_last_gpu[PRESENT_DX_SLOTS];
	uint32_t cs_uav_last_hash[PRESENT_DX_SLOTS];
	int cs_uav_last_valid[PRESENT_DX_SLOTS];
	struct dx12p_uav_key cs_uav_cache_keys[PRESENT_DX_SLOTS][DX12P_UAV_CACHE_SLOTS][8];
	uint32_t cs_uav_cache_hash[PRESENT_DX_SLOTS][DX12P_UAV_CACHE_SLOTS];
	uint64_t cs_uav_cache_gpu[PRESENT_DX_SLOTS][DX12P_UAV_CACHE_SLOTS];
	uint8_t cs_uav_cache_valid[PRESENT_DX_SLOTS][DX12P_UAV_CACHE_SLOTS];
	ID3D12Resource *cs_uav_res[8];
	uint32_t cs_uav_img[8];
	uint64_t so_last_buf[PRESENT_DX_SLOTS][4];
	uint32_t so_last_tbl[PRESENT_DX_SLOTS];
	int so_last_valid[PRESENT_DX_SLOTS];
	void *shaders[DX12P_MAX_SHADERS];
	uint32_t nshaders;
	ID3D12RootSignature *root_sig;
	ID3D12Device2 *dev2;
	ID3D12GraphicsCommandList6 *cl6[PRESENT_DX_SLOTS];
	int mesh_shader;
	/* Upload ring */
	ID3D12Resource *upload_buf;
	uint8_t *upload_ptr;
	uint64_t upload_gpu_va;
	uint32_t upload_size;
	uint32_t upload_chunk;
	int up_want_local;
	int up_local;
	/* Aligned texture upload staging buffer */
	ID3D12Resource *tex_stage_buf;
	uint8_t *tex_stage_ptr;
	uint32_t tex_stage_used;
	/* CPU-cached scratch for texture staging (avoids scattered writes and WC reads from upload_ptr) */
	uint8_t *tex_cpu_buf;
	uint32_t tex_cpu_cap;
	uint32_t tex_cpu_base;
	uint32_t tex_cpu_len;
	uint32_t uma_uploads;
	uint32_t uma_readbacks;
	/* Writeback staging + host mirror */
	ID3D12Resource *wb_staging;
	uint64_t wb_staging_cap;
	uint8_t *wb_mapped;
	int wb_direct_ssbo;
	uint8_t *wb_ptr;
	uint64_t wb_ptr_cap;
	/* Compute/shader storage window UAV buffer (u1, 64 MiB raw RWByteAddressBuffer) */
	ID3D12Resource *ssbo_buf;
	D3D12_RESOURCE_STATES ssbo_state;
	uint32_t ssbo_dirty_lo;
	uint32_t ssbo_dirty_hi;
	/* Persistent GPU detile UAV scratch buffer (P.limits.detile_bytes DEFAULT heap) + 3-param RootSig (b0 CBV + u1 UAV + u2 LUT/scratch) */
	ID3D12Resource *detile_buf;
	uint64_t detile_gpu_va;
	D3D12_RESOURCE_STATES detile_state;
	/* GPU-staged NVDEC NV12 surface cache (4 slots x 4 MiB = 16 MiB DEFAULT heap) for NVDEC -> VIC handoff */
	ID3D12Resource *nvdec_buf;
	D3D12_RESOURCE_STATES nvdec_state;
	struct {
		uint32_t valid, y_bytes, uv_bytes, y_pitch, uv_pitch, bh, gen, ch, uv_off;
		uint64_t luma_ea, luma_lim, chroma_ea, chroma_lim;
	} nvdec_slots[4];
	uint32_t nvdec_next;
	uint32_t nvdec_gen_ctr;
	ID3D12Resource *texdec_buf;
	uint64_t texdec_gpu_va;
	D3D12_RESOURCE_STATES texdec_state;
	uint32_t texdec_pool_ready;
	uint32_t texdec_scratch_off;
	ID3D12RootSignature *detile_rs;
	ID3D12PipelineState *detile_psos[64];
	uint32_t ndetile_psos;
	/* Scaled / flip-h / flip-v swapchain & RT-to-RT blit (compiled from core:grv via DXIL), cached per RTV/DSV format */
	uint8_t *blit_vs[4];
	uint32_t blit_vs_len[4];
	uint8_t *blit_ps;
	uint32_t blit_ps_len;
	uint8_t *blit_depth_ps;
	uint32_t blit_depth_ps_len;
	uint8_t *blit_ds_ps;
	uint32_t blit_ds_ps_len;
	uint8_t *blit_stbit_ps;
	uint32_t blit_stbit_ps_len;
	ID3D12RootSignature *blit_rs;
	ID3D12RootSignature *blit_rs_point;
	ID3D12RootSignature *blit_rs_ds;
	ID3D12RootSignature *blit_rs_stbit;
	struct {
		DXGI_FORMAT fmt;
		ID3D12PipelineState *pso[2][4]; /* [point][flip_mask: bit0=flip_v, bit1=flip_h] */
	} blit_psos[16];
	uint32_t blit_pso_n;
	struct {
		DXGI_FORMAT fmt;
		ID3D12PipelineState *pso[4]; /* [flip_mask: bit0=flip_v, bit1=flip_h] */
	} blit_depth_psos[8];
	uint32_t blit_depth_pso_n;
	struct {
		DXGI_FORMAT fmt;
		ID3D12PipelineState *pso;
	} blit_ds_psos[8];
	uint32_t blit_ds_pso_n;
	struct {
		DXGI_FORMAT fmt;
		ID3D12PipelineState *pso_dzero;
		ID3D12PipelineState *pso_bit[8];
	} blit_ds_fb_psos[8];
	uint32_t blit_ds_fb_pso_n;
	uint32_t blit_srv_base;
	uint32_t stencil_srv_base;
	uint8_t ps_stencil_ref;

	uint32_t pred_active;
	ID3D12Resource *qpred_buf;
	uint64_t qpred_gpu_va;
	D3D12_RESOURCE_STATES qpred_state;
	ID3D12Resource *ssbo_scratch;
	uint64_t ssbo_scratch_cap;
	D3D12_RESOURCE_STATES ssbo_scratch_state;
	ID3D12Resource *comp_copy_buf;
	uint64_t comp_copy_cap;
	D3D12_RESOURCE_STATES comp_copy_state;
	/* Cached ExecuteIndirect command signatures keyed by (kind, ByteStride) */
	struct {
		uint32_t kind;
		uint32_t stride;
		ID3D12CommandSignature *sig;
	} ind_sigs[16];
	uint32_t ind_sig_n;
	/* Per-frame GPU-resident constant-buffer staging ring for compute/graphics CBs overlapping u1 writebacks */
	ID3D12Resource *cs_cb_buf[PRESENT_DX_SLOTS];
	D3D12_RESOURCE_STATES cs_cb_state[PRESENT_DX_SLOTS];
	/* Per-frame GPU-resident output ring for shared grv idxrepack compute dispatches */
	ID3D12Resource *idxrepack_buf[PRESENT_DX_SLOTS];
	uint64_t idxrepack_gpu_va[PRESENT_DX_SLOTS];
	D3D12_RESOURCE_STATES idxrepack_state[PRESENT_DX_SLOTS];
	uint32_t idxrepack_used[PRESENT_DX_SLOTS];
	/* Per-slot occlusion query heap + readback buffer + mark tracking */
	ID3D12QueryHeap *qheap[PRESENT_DX_SLOTS];
	ID3D12Resource *qrb[PRESENT_DX_SLOTS];
	uint32_t q_used[PRESENT_DX_SLOTS];
	uint32_t q_base[PRESENT_DX_SLOTS];
	uint32_t q_resolved[PRESENT_DX_SLOTS];
	uint64_t q_slot_gen[PRESENT_DX_SLOTS];
	uint64_t q_gen;
	uint64_t q_accum;
	int q_active;
	struct {
		uint64_t accum;
		uint32_t begin[PRESENT_DX_SLOTS];
		uint32_t end[PRESENT_DX_SLOTS];
	} q_marks[DX12P_QUERY_MARK_CAP];
	uint32_t q_mark_n;
	int wb_pending;
	uint64_t wb_fence_val;
	struct {
		uint64_t fp_off;
		uint64_t total_bytes;
		uint32_t off;
		uint32_t w;
		uint32_t h;
		uint32_t texel_bytes;
		uint32_t pitch;
	} wb_entries[32];
	uint32_t wb_count;
	uint64_t wb_stage_used;
	int d24_wb_is_float;
	uint8_t flip_v;
	uint8_t last_shown_flip_v;
	/* Offscreen frame readback buffer + host copy */
	ID3D12Resource *read_buf;
	uint64_t read_cap;
	uint8_t *read_host;
	size_t read_host_cap;
	uint32_t read_w;
	uint32_t read_h;
	int read_is_bgra;
	uint32_t last_shown_img;
	int read_stale;
	/* Tracked images & deferred retirement */
	struct dx12p_target img[PRESENT_IMAGE_SLOTS];
	uint32_t nimg;
	struct dx12p_pool_entry *retire[PRESENT_DX_SLOTS];
	uint32_t nretire[PRESENT_DX_SLOTS];
	uint32_t capretire[PRESENT_DX_SLOTS];
	struct dx12p_pool_entry res_pool[PRESENT_POOL_SLOTS];
	uint32_t res_pool_n;
	uint64_t res_pool_bytes;
	struct gpu_slab_pool tex_slabs;
	uint32_t heap_tier;
	/* Title / show rect state */
	char title_buf[256];
	size_t title_len;
	uint32_t rect_x;
	uint32_t rect_y;
	uint32_t rect_w;
	uint32_t rect_h;
	/* Windowed DXGI swapchain state (DX12P_WINDOW) */
	int window;
	int fullscreen;
	IDXGISwapChain3 *swapchain;
	ID3D12DescriptorHeap *sc_rtv_heap;
	ID3D12Resource *sc_buf[DX12P_SWAPCHAIN_BUFFERS];
	uint64_t sc_buf_fence[DX12P_SWAPCHAIN_BUFFERS];
	uint32_t sc_w;
	uint32_t sc_h;
	DXGI_FORMAT sc_fmt;
	UINT sc_flags;
	int allow_tearing;
	HANDLE sc_waitable;
	int sc_attached;
	uint32_t sc_bb;
	int sc_bb_valid;
	/* Split frame_end (prepare / submit / present) state */
	int pending_present_mode;
	D3D12_PLACED_SUBRESOURCE_FOOTPRINT dump_fp;
	UINT64 dump_total_bytes;
	uint32_t dump_image;
	uint32_t dump_slot;
	uint64_t dump_fence_val;
} P;

static int is_depth_format(DXGI_FORMAT fmt)
{
	switch (fmt) {
	case DXGI_FORMAT_D16_UNORM:
	case DXGI_FORMAT_D24_UNORM_S8_UINT:
	case DXGI_FORMAT_D32_FLOAT:
	case DXGI_FORMAT_D32_FLOAT_S8X24_UINT:
		return 1;
	default:
		return 0;
	}
}

static int is_bgra_format(DXGI_FORMAT fmt)
{
	return fmt == DXGI_FORMAT_B8G8R8A8_UNORM || fmt == DXGI_FORMAT_B8G8R8A8_UNORM_SRGB ||
	       fmt == DXGI_FORMAT_B8G8R8X8_UNORM || fmt == DXGI_FORMAT_B8G8R8X8_UNORM_SRGB;
}

static int is_typeless_format(DXGI_FORMAT fmt)
{
	switch (fmt) {
	case DXGI_FORMAT_R32G32B32A32_TYPELESS:
	case DXGI_FORMAT_R32G32B32_TYPELESS:
	case DXGI_FORMAT_R16G16B16A16_TYPELESS:
	case DXGI_FORMAT_R32G32_TYPELESS:
	case DXGI_FORMAT_R32G8X24_TYPELESS:
	case DXGI_FORMAT_R10G10B10A2_TYPELESS:
	case DXGI_FORMAT_R8G8B8A8_TYPELESS:
	case DXGI_FORMAT_R16G16_TYPELESS:
	case DXGI_FORMAT_R32_TYPELESS:
	case DXGI_FORMAT_R24G8_TYPELESS:
	case DXGI_FORMAT_R8G8_TYPELESS:
	case DXGI_FORMAT_R16_TYPELESS:
	case DXGI_FORMAT_R8_TYPELESS:
	case DXGI_FORMAT_BC1_TYPELESS:
	case DXGI_FORMAT_BC2_TYPELESS:
	case DXGI_FORMAT_BC3_TYPELESS:
	case DXGI_FORMAT_BC4_TYPELESS:
	case DXGI_FORMAT_BC5_TYPELESS:
	case DXGI_FORMAT_B8G8R8A8_TYPELESS:
	case DXGI_FORMAT_B8G8R8X8_TYPELESS:
	case DXGI_FORMAT_BC6H_TYPELESS:
	case DXGI_FORMAT_BC7_TYPELESS:
		return 1;
	default:
		return 0;
	}
}

static DXGI_FORMAT dxgi_typeless_family(DXGI_FORMAT fmt)
{
	switch (fmt) {
	case DXGI_FORMAT_R32G32B32A32_TYPELESS:
	case DXGI_FORMAT_R32G32B32A32_FLOAT:
	case DXGI_FORMAT_R32G32B32A32_UINT:
	case DXGI_FORMAT_R32G32B32A32_SINT:
		return DXGI_FORMAT_R32G32B32A32_TYPELESS;
	case DXGI_FORMAT_R32G32B32_TYPELESS:
	case DXGI_FORMAT_R32G32B32_FLOAT:
	case DXGI_FORMAT_R32G32B32_UINT:
	case DXGI_FORMAT_R32G32B32_SINT:
		return DXGI_FORMAT_R32G32B32_TYPELESS;
	case DXGI_FORMAT_R16G16B16A16_TYPELESS:
	case DXGI_FORMAT_R16G16B16A16_FLOAT:
	case DXGI_FORMAT_R16G16B16A16_UNORM:
	case DXGI_FORMAT_R16G16B16A16_UINT:
	case DXGI_FORMAT_R16G16B16A16_SNORM:
	case DXGI_FORMAT_R16G16B16A16_SINT:
		return DXGI_FORMAT_R16G16B16A16_TYPELESS;
	case DXGI_FORMAT_R32G32_TYPELESS:
	case DXGI_FORMAT_R32G32_FLOAT:
	case DXGI_FORMAT_R32G32_UINT:
	case DXGI_FORMAT_R32G32_SINT:
		return DXGI_FORMAT_R32G32_TYPELESS;
	case DXGI_FORMAT_R10G10B10A2_TYPELESS:
	case DXGI_FORMAT_R10G10B10A2_UNORM:
	case DXGI_FORMAT_R10G10B10A2_UINT:
		return DXGI_FORMAT_R10G10B10A2_TYPELESS;
	case DXGI_FORMAT_R8G8B8A8_TYPELESS:
	case DXGI_FORMAT_R8G8B8A8_UNORM:
	case DXGI_FORMAT_R8G8B8A8_UNORM_SRGB:
	case DXGI_FORMAT_R8G8B8A8_UINT:
	case DXGI_FORMAT_R8G8B8A8_SNORM:
	case DXGI_FORMAT_R8G8B8A8_SINT:
		return DXGI_FORMAT_R8G8B8A8_TYPELESS;
	case DXGI_FORMAT_B8G8R8A8_TYPELESS:
	case DXGI_FORMAT_B8G8R8A8_UNORM:
	case DXGI_FORMAT_B8G8R8A8_UNORM_SRGB:
		return DXGI_FORMAT_B8G8R8A8_TYPELESS;
	case DXGI_FORMAT_B8G8R8X8_TYPELESS:
	case DXGI_FORMAT_B8G8R8X8_UNORM:
	case DXGI_FORMAT_B8G8R8X8_UNORM_SRGB:
		return DXGI_FORMAT_B8G8R8X8_TYPELESS;
	case DXGI_FORMAT_R16G16_TYPELESS:
	case DXGI_FORMAT_R16G16_FLOAT:
	case DXGI_FORMAT_R16G16_UNORM:
	case DXGI_FORMAT_R16G16_UINT:
	case DXGI_FORMAT_R16G16_SNORM:
	case DXGI_FORMAT_R16G16_SINT:
		return DXGI_FORMAT_R16G16_TYPELESS;
	case DXGI_FORMAT_R32_TYPELESS:
	case DXGI_FORMAT_R32_FLOAT:
	case DXGI_FORMAT_R32_UINT:
	case DXGI_FORMAT_R32_SINT:
		return DXGI_FORMAT_R32_TYPELESS;
	case DXGI_FORMAT_R8G8_TYPELESS:
	case DXGI_FORMAT_R8G8_UNORM:
	case DXGI_FORMAT_R8G8_UINT:
	case DXGI_FORMAT_R8G8_SNORM:
	case DXGI_FORMAT_R8G8_SINT:
		return DXGI_FORMAT_R8G8_TYPELESS;
	case DXGI_FORMAT_R16_TYPELESS:
	case DXGI_FORMAT_R16_FLOAT:
	case DXGI_FORMAT_R16_UNORM:
	case DXGI_FORMAT_R16_UINT:
	case DXGI_FORMAT_R16_SNORM:
	case DXGI_FORMAT_R16_SINT:
		return DXGI_FORMAT_R16_TYPELESS;
	case DXGI_FORMAT_R8_TYPELESS:
	case DXGI_FORMAT_R8_UNORM:
	case DXGI_FORMAT_R8_UINT:
	case DXGI_FORMAT_R8_SNORM:
	case DXGI_FORMAT_R8_SINT:
		return DXGI_FORMAT_R8_TYPELESS;
	default:
		return DXGI_FORMAT_UNKNOWN;
	}
}

static DXGI_FORMAT depth_typeless_format(DXGI_FORMAT fmt)
{
	switch (fmt) {
	case DXGI_FORMAT_D16_UNORM:
		return DXGI_FORMAT_R16_TYPELESS;
	case DXGI_FORMAT_D32_FLOAT:
		return DXGI_FORMAT_R32_TYPELESS;
	case DXGI_FORMAT_D24_UNORM_S8_UINT:
		return DXGI_FORMAT_R24G8_TYPELESS;
	case DXGI_FORMAT_D32_FLOAT_S8X24_UINT:
		return DXGI_FORMAT_R32G8X24_TYPELESS;
	default:
		return fmt;
	}
}

static void format_block_info(DXGI_FORMAT fmt, uint32_t *bw, uint32_t *bh, uint32_t *bbytes)
{
	switch ((uint32_t)fmt) {
	case DXGI_FORMAT_BC1_UNORM:
	case DXGI_FORMAT_BC1_UNORM_SRGB:
	case DXGI_FORMAT_BC4_UNORM:
	case DXGI_FORMAT_BC4_SNORM:
		*bw = 4u;
		*bh = 4u;
		*bbytes = 8u;
		return;
	case DXGI_FORMAT_BC2_UNORM:
	case DXGI_FORMAT_BC2_UNORM_SRGB:
	case DXGI_FORMAT_BC3_UNORM:
	case DXGI_FORMAT_BC3_UNORM_SRGB:
	case DXGI_FORMAT_BC5_UNORM:
	case DXGI_FORMAT_BC5_SNORM:
	case DXGI_FORMAT_BC6H_UF16:
	case DXGI_FORMAT_BC6H_SF16:
	case DXGI_FORMAT_BC7_UNORM:
	case DXGI_FORMAT_BC7_UNORM_SRGB:
		*bw = 4u;
		*bh = 4u;
		*bbytes = 16u;
		return;
	case DXGI_FORMAT_A8_UNORM:
	case DXGI_FORMAT_R8_UNORM:
	case DXGI_FORMAT_R8_SNORM:
	case DXGI_FORMAT_R8_UINT:
	case DXGI_FORMAT_R8_SINT:
		*bw = 1u;
		*bh = 1u;
		*bbytes = 1u;
		return;
	case DXGI_FORMAT_R16_UNORM:
	case DXGI_FORMAT_R16_SNORM:
	case DXGI_FORMAT_R16_UINT:
	case DXGI_FORMAT_R16_SINT:
	case DXGI_FORMAT_R16_FLOAT:
	case DXGI_FORMAT_D16_UNORM:
	case DXGI_FORMAT_R8G8_UNORM:
	case DXGI_FORMAT_R8G8_SNORM:
	case DXGI_FORMAT_R8G8_UINT:
	case DXGI_FORMAT_R8G8_SINT:
	case DXGI_FORMAT_B5G6R5_UNORM:
	case DXGI_FORMAT_B5G5R5A1_UNORM:
	case DXGI_FORMAT_B4G4R4A4_UNORM:
	case 191u: /* DXGI_FORMAT_A4B4G4R4_UNORM */
	case DXGI_FORMAT_R16_TYPELESS:
		*bw = 1u;
		*bh = 1u;
		*bbytes = 2u;
		return;
	case DXGI_FORMAT_R32G32_UINT:
	case DXGI_FORMAT_R32G32_SINT:
	case DXGI_FORMAT_R32G32_FLOAT:
	case DXGI_FORMAT_R16G16B16A16_UNORM:
	case DXGI_FORMAT_R16G16B16A16_SNORM:
	case DXGI_FORMAT_R16G16B16A16_UINT:
	case DXGI_FORMAT_R16G16B16A16_SINT:
	case DXGI_FORMAT_R16G16B16A16_FLOAT:
	case DXGI_FORMAT_D32_FLOAT_S8X24_UINT:
		*bw = 1u;
		*bh = 1u;
		*bbytes = 8u;
		return;
	case DXGI_FORMAT_R32G32B32_FLOAT:
	case DXGI_FORMAT_R32G32B32_UINT:
	case DXGI_FORMAT_R32G32B32_SINT:
		*bw = 1u;
		*bh = 1u;
		*bbytes = 12u;
		return;
	case DXGI_FORMAT_R32G32B32A32_FLOAT:
	case DXGI_FORMAT_R32G32B32A32_UINT:
	case DXGI_FORMAT_R32G32B32A32_SINT:
		*bw = 1u;
		*bh = 1u;
		*bbytes = 16u;
		return;
	default:
		*bw = 1u;
		*bh = 1u;
		*bbytes = 4u;
		return;
	}
}

static D3D12_CPU_DESCRIPTOR_HANDLE heap_cpu_at(ID3D12DescriptorHeap *heap, uint32_t inc, uint32_t idx)
{
	D3D12_CPU_DESCRIPTOR_HANDLE h = ID3D12DescriptorHeap_GetCPUDescriptorHandleForHeapStart(heap);
	h.ptr += (SIZE_T)idx * (SIZE_T)inc;
	return h;
}

static D3D12_GPU_DESCRIPTOR_HANDLE heap_gpu_at(ID3D12DescriptorHeap *heap, uint32_t inc, uint32_t idx)
{
	D3D12_GPU_DESCRIPTOR_HANDLE h = ID3D12DescriptorHeap_GetGPUDescriptorHandleForHeapStart(heap);
	h.ptr += (UINT64)idx * (UINT64)inc;
	return h;
}

static uint64_t dx12p_tex_est_bytes(uint32_t w, uint32_t h, uint32_t d, uint32_t layers, uint32_t levels,
	DXGI_FORMAT fmt)
{
	uint32_t bw = 1u, bh = 1u, bbytes = 4u;
	uint64_t bx, by, mip0, total;
	format_block_info(fmt, &bw, &bh, &bbytes);
	bx = ((uint64_t)w + bw - 1u) / bw;
	by = ((uint64_t)h + bh - 1u) / bh;
	mip0 = bx * by * (uint64_t)bbytes * (uint64_t)(d ? d : 1u) * (uint64_t)(layers ? layers : 1u);
	total = (levels > 1u) ? (mip0 + mip0 / 3u) : mip0;
	return total < 4096ULL ? 4096ULL : total;
}

static void dx12p_slab_free_heap_cb(uint64_t backing, void *ctx)
{
	(void)ctx;
	if (backing)
		ID3D12Heap_Release((ID3D12Heap *)(uintptr_t)backing);
}

static struct dx12p_pool_entry *dx12p_retire_alloc_locked(uint32_t s)
{
	if (P.nretire[s] >= P.capretire[s]) {
		uint32_t ncap = P.capretire[s] ? P.capretire[s] * 2u : 256u;
		struct dx12p_pool_entry *nr =
			(struct dx12p_pool_entry *)realloc(P.retire[s], (size_t)ncap * sizeof *nr);
		if (!nr)
			return NULL;
		P.retire[s] = nr;
		P.capretire[s] = ncap;
	}
	return &P.retire[s][P.nretire[s]++];
}

static uint32_t drain_res_pool(void)
{
	uint32_t i, freed;
	CTIL_N(dx12_cmd_lock)();
	freed = P.res_pool_n;
	for (i = 0; i < P.res_pool_n; i++) {
		if (P.res_pool[i].res)
			ID3D12Resource_Release(P.res_pool[i].res);
		gpu_slab_free(&P.tex_slabs, &P.res_pool[i].slab_block);
	}
	P.res_pool_n = 0;
	P.res_pool_bytes = 0;
	freed += gpu_slab_reclaim_empty(&P.tex_slabs, 0, dx12p_slab_free_heap_cb, NULL);
	CTIL_N(dx12_cmd_unlock)();
	return freed;
}

enum {
	DX12P_DEFER_RES = 1u,
	DX12P_DEFER_PBUF = 2u
};

static int dx12p_retire_enqueue_locked(uint64_t ticket, uint32_t kind, void *obj);

static void res_pool_put_locked(struct dx12p_pool_entry *e)
{
	if (!e->res)
		return;
	if (e->poolable && P.open && e->bytes <= P.limits.pool_bytes) {
		while (P.res_pool_n >= P.limits.pool_count ||
		       (P.res_pool_n > 0u && P.res_pool_bytes + e->bytes > P.limits.pool_bytes)) {
			uint64_t ev_bytes = P.res_pool[0].bytes;
			if (P.res_pool[0].res) {
				if (P.res_pool[0].slab_block.active ||
				    !dx12p_retire_enqueue_locked(0u, DX12P_DEFER_RES, P.res_pool[0].res))
					ID3D12Resource_Release(P.res_pool[0].res);
			}
			gpu_slab_free(&P.tex_slabs, &P.res_pool[0].slab_block);
			P.res_pool_bytes = (P.res_pool_bytes >= ev_bytes) ? (P.res_pool_bytes - ev_bytes) : 0u;
			P.res_pool_n--;
			if (P.res_pool_n > 0u)
				memmove(&P.res_pool[0], &P.res_pool[1],
					P.res_pool_n * sizeof P.res_pool[0]);
			memset(&P.res_pool[P.res_pool_n], 0, sizeof P.res_pool[0]);
		}
		P.res_pool[P.res_pool_n++] = *e;
		P.res_pool_bytes += e->bytes;
	} else {
		if (e->slab_block.active || !dx12p_retire_enqueue_locked(0u, DX12P_DEFER_RES, e->res))
			ID3D12Resource_Release(e->res);
		gpu_slab_free(&P.tex_slabs, &e->slab_block);
	}
	e->res = NULL;
	e->slab_block.active = 0u;
}

static HRESULT dx12p_create_placed_or_committed_tex(const D3D12_RESOURCE_DESC *rd,
	D3D12_RESOURCE_STATES initial_state, D3D12_BARRIER_LAYOUT initial_layout,
	const D3D12_CLEAR_VALUE *clear_val, int is_rt_ds,
	D3D12_RESOURCE_STATES *out_actual_state, ID3D12Resource **out_res,
	struct gpu_slab_block *out_block)
{
	D3D12_RESOURCE_ALLOCATION_INFO info;
	D3D12_HEAP_PROPERTIES hp;
	HRESULT hr;
	memset(out_block, 0, sizeof *out_block);
	*out_res = NULL;
	info = ID3D12Device_GetResourceAllocationInfo(P.dev, 0u, 1u, rd);
	if (info.SizeInBytes > 0u && info.SizeInBytes != UINT64_MAX &&
	    info.SizeInBytes <= P.tex_slabs.max_alloc) {
		uint64_t align = info.Alignment > UINT64_C(65536) ? info.Alignment : UINT64_C(65536);
		uint32_t tag = (P.heap_tier >= D3D12_RESOURCE_HEAP_TIER_2) ? 0u : (is_rt_ds ? 1u : 2u);
		D3D12_HEAP_FLAGS hflags = (P.heap_tier >= D3D12_RESOURCE_HEAP_TIER_2)
			? D3D12_HEAP_FLAG_NONE
			: (is_rt_ds ? D3D12_HEAP_FLAG_ALLOW_ONLY_RT_DS_TEXTURES
				    : D3D12_HEAP_FLAG_ALLOW_ONLY_NON_RT_DS_TEXTURES);
		uint64_t bk = 0u;
		if (rd->SampleDesc.Count > 1u && align < (UINT64_C(4) << 20))
			align = UINT64_C(4) << 20;
		CTIL_N(dx12_cmd_lock)();
		if (!gpu_slab_try_alloc(&P.tex_slabs, tag, info.SizeInBytes, align, out_block, &bk)) {
			D3D12_HEAP_DESC hd;
			ID3D12Heap *heap = NULL;
			int si;
			memset(&hd, 0, sizeof hd);
			hd.SizeInBytes = P.tex_slabs.slab_size;
			hd.Properties.Type = D3D12_HEAP_TYPE_DEFAULT;
			hd.Properties.CreationNodeMask = 1;
			hd.Properties.VisibleNodeMask = 1;
			hd.Alignment = (hflags == D3D12_HEAP_FLAG_ALLOW_ONLY_NON_RT_DS_TEXTURES)
				? D3D12_DEFAULT_RESOURCE_PLACEMENT_ALIGNMENT
				: (UINT64_C(4) << 20);
			hd.Flags = hflags;
			CTIL_N(dx12_cmd_unlock)();
			hr = ID3D12Device_CreateHeap(P.dev, &hd, &IID_ID3D12Heap, (void **)&heap);
			if ((FAILED(hr) || !heap) && drain_res_pool() > 0u) {
				CTIL_N(dx12_cmd_lock)();
				if (gpu_slab_try_alloc(&P.tex_slabs, tag, info.SizeInBytes, align, out_block, &bk)) {
					CTIL_N(dx12_cmd_unlock)();
					goto do_placed;
				}
				CTIL_N(dx12_cmd_unlock)();
				heap = NULL;
				hr = ID3D12Device_CreateHeap(P.dev, &hd, &IID_ID3D12Heap, (void **)&heap);
			}
			CTIL_N(dx12_cmd_lock)();
			if (SUCCEEDED(hr) && heap) {
				si = gpu_slab_add_slab(&P.tex_slabs, tag, (uint64_t)(uintptr_t)heap, hd.SizeInBytes);
				if (si < 0 || !gpu_slab_alloc_from_slab(&P.tex_slabs.slabs[si], (uint32_t)si,
									info.SizeInBytes, align, out_block)) {
					if (si < 0)
						ID3D12Heap_Release(heap);
					bk = 0u;
				} else {
					bk = (uint64_t)(uintptr_t)heap;
				}
			}
		}
		CTIL_N(dx12_cmd_unlock)();
do_placed:
		if (bk && out_block->active) {
			hr = CTIL_N(dx12_create_placed_texture)(P.dev, (ID3D12Heap *)(uintptr_t)bk, out_block->off, rd,
								initial_state, initial_layout, clear_val,
								out_actual_state, out_res);
			if (SUCCEEDED(hr) && *out_res)
				return hr;
			CTIL_N(dx12_cmd_lock)();
			gpu_slab_free(&P.tex_slabs, out_block);
			CTIL_N(dx12_cmd_unlock)();
			*out_res = NULL;
		}
	}
	memset(&hp, 0, sizeof hp);
	hp.Type = D3D12_HEAP_TYPE_DEFAULT;
	hp.CreationNodeMask = 1;
	hp.VisibleNodeMask = 1;
	hr = CTIL_N(dx12_create_committed_texture)(P.dev, &hp, D3D12_HEAP_FLAG_NONE, rd,
						   initial_state, initial_layout, clear_val,
						   out_actual_state, out_res);
	if ((FAILED(hr) || !*out_res) && drain_res_pool() > 0u) {
		*out_res = NULL;
		if (out_actual_state)
			*out_actual_state = initial_state;
		hr = CTIL_N(dx12_create_committed_texture)(P.dev, &hp, D3D12_HEAP_FLAG_NONE, rd,
							   initial_state, initial_layout, clear_val,
							   out_actual_state, out_res);
	}
	return hr;
}

static void dx12p_defer_free_cb(void *ctx, const struct gpu_defer_entry *e)
{
	(void)ctx;
	if (!e || !e->p0)
		return;
	if (e->kind == DX12P_DEFER_RES || e->kind == DX12P_DEFER_PBUF)
		ID3D12Resource_Release((ID3D12Resource *)e->p0);
}

static uint64_t dx12p_retire_poll_cb(void *ctx)
{
	ID3D12Fence *fence = (ID3D12Fence *)ctx;
	if (!fence)
		return 0u;
	return ID3D12Fence_GetCompletedValue(fence);
}

static int dx12p_retire_enqueue_locked(uint64_t ticket, uint32_t kind, void *obj)
{
	if (!obj)
		return 1;
	if (P.retire_q.free_fn) {
		if (async_retire_push(&P.retire_q, ticket, kind, 0u, 0u, 0u, obj) != 0u)
			return 1;
		/* Non-blocking 0u refusal: refresh fence, drain completed entries, retry once. */
		if (P.fence)
			gpu_timeline_note_completed(&P.tl, ID3D12Fence_GetCompletedValue(P.fence));
		async_retire_drain(&P.retire_q, 0);
		if (async_retire_push(&P.retire_q, ticket, kind, 0u, 0u, 0u, obj) != 0u)
			return 1;
	}
	if (ticket == 0u || ticket <= gpu_timeline_completed(&P.tl)) {
		struct gpu_defer_entry e;
		memset(&e, 0, sizeof e);
		e.ticket = ticket;
		e.kind = kind;
		e.p0 = obj;
		dx12p_defer_free_cb(NULL, &e);
		return 1;
	}
	return gpu_defer_push(&P.defer_ring, ticket, kind, 0u, 0u, 0u, obj) == 0 ? 1 : 0;
}

static void dx12p_query_drain_slot_locked(uint32_t s)
{
	uint32_t j;
	if (P.q_used[s] == 0u)
		return;
	if (P.q_resolved[s] > 0u && P.qrb[s]) {
		uint32_t n = P.q_resolved[s];
		uint32_t min_off = n;
		int need_accum = (P.q_slot_gen[s] == P.q_gen && P.q_base[s] < n);
		if (need_accum && P.q_base[s] < min_off)
			min_off = P.q_base[s];
		for (j = 0; j < P.q_mark_n; j++) {
			if (P.q_marks[j].begin[s] < P.q_marks[j].end[s] && P.q_marks[j].begin[s] < min_off)
				min_off = P.q_marks[j].begin[s];
		}
		if (min_off < n) {
			D3D12_RANGE rr, wr;
			void *mapped = NULL;
			rr.Begin = (SIZE_T)min_off * sizeof(uint64_t);
			rr.End = (SIZE_T)n * sizeof(uint64_t);
			wr.Begin = 0;
			wr.End = 0;
			if (SUCCEEDED(ID3D12Resource_Map(P.qrb[s], 0, &rr, &mapped)) && mapped) {
				const uint64_t *vals = (const uint64_t *)mapped;
				uint32_t k;
				if (need_accum) {
					for (k = P.q_base[s]; k < n; k++)
						P.q_accum += vals[k];
				}
				for (j = 0; j < P.q_mark_n; j++) {
					uint32_t mb = P.q_marks[j].begin[s];
					uint32_t me = P.q_marks[j].end[s];
					if (me > n)
						me = n;
					for (k = mb; k < me; k++)
						P.q_marks[j].accum += vals[k];
				}
				ID3D12Resource_Unmap(P.qrb[s], 0, &wr);
			}
		}
	}
	for (j = 0; j < P.q_mark_n; j++) {
		P.q_marks[j].begin[s] = 0u;
		P.q_marks[j].end[s] = 0u;
	}
	P.q_used[s] = 0u;
	P.q_base[s] = 0u;
	P.q_resolved[s] = 0u;
}

static void dx12p_query_finish_cl_locked(uint32_t s)
{
	if (!P.cl || !P.qheap[s])
		return;
	if (P.q_active) {
		(void)async_rec_drain(&P.rec_q);
		ID3D12GraphicsCommandList_EndQuery(P.cl, P.qheap[s], D3D12_QUERY_TYPE_OCCLUSION, P.q_used[s]);
		P.q_used[s]++;
		P.q_active = 0;
	}
	if (P.q_used[s] > 0u && P.qrb[s]) {
		CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
		(void)async_rec_drain(&P.rec_q);
		ID3D12GraphicsCommandList_ResolveQueryData(
			P.cl, P.qheap[s], D3D12_QUERY_TYPE_OCCLUSION,
			0u, P.q_used[s], P.qrb[s], 0ull);
		P.q_resolved[s] = P.q_used[s];
	}
}

static void dx12p_pbuf_destroy_cb(uint64_t handle, uint32_t slab_idx, uint64_t slab_off, uint64_t size, void *ctx)
{
	(void)slab_idx;
	(void)slab_off;
	(void)size;
	(void)ctx;
	if (handle && !dx12p_retire_enqueue_locked(0u, DX12P_DEFER_PBUF, (void *)(uintptr_t)handle))
		ID3D12Resource_Release((ID3D12Resource *)(uintptr_t)handle);
}

static void drain_retire(uint32_t s)
{
	uint32_t i;
	CTIL_N(dx12_cmd_lock)();
	dx12p_query_drain_slot_locked(s);
	for (i = 0; i < P.nretire[s]; i++)
		res_pool_put_locked(&P.retire[s][i]);
	P.nretire[s] = 0;
	gpu_defer_reclaim(&P.defer_ring, gpu_timeline_completed(&P.tl), dx12p_defer_free_cb, NULL);
	pbuf_pool_drain(&P.pbuf_pool, gpu_timeline_completed(&P.tl), dx12p_pbuf_destroy_cb, NULL);
	async_retire_poke(&P.retire_q);
	CTIL_N(dx12_cmd_unlock)();
}

struct async_rec *CTIL_N(dx12_rec_q) = NULL;
ID3D12GraphicsCommandList *CTIL_N(dx12_rec_cl) = NULL;

static int dx12p_rec_drain_sync(void)
{
	int err;
	CTIL_N(dx12_cmd_lock)();
	err = async_rec_drain(&P.rec_q);
	CTIL_N(dx12_cmd_unlock)();
	return err;
}

static int dx12p_rec_wait_milestone_sync(uint64_t seq)
{
	int err;
	CTIL_N(dx12_cmd_lock)();
	err = async_rec_wait_milestone(&P.rec_q, seq);
	CTIL_N(dx12_cmd_unlock)();
	return err;
}

static int dx12p_rec_exec(void *ctx, uint32_t op, const void *payload, uint32_t bytes, uint64_t milestone_seq)
{
	(void)ctx;
	(void)bytes;
	(void)milestone_seq;
	switch (op) {
	case DX12R_OP_RESET_CL: {
		const struct dx12r_reset_cl *p = (const struct dx12r_reset_cl *)payload;
		HRESULT hr = ID3D12CommandAllocator_Reset(p->alloc);
		if (FAILED(hr))
			return -1;
		hr = ID3D12GraphicsCommandList_Reset(p->cl, p->alloc, NULL);
		if (FAILED(hr))
			return -1;
		return 0;
	}
	case DX12R_OP_CLOSE_EXEC: {
		const struct dx12r_close_exec *p = (const struct dx12r_close_exec *)payload;
		ID3D12CommandList *lists[1];
		HRESULT hr = ID3D12GraphicsCommandList_Close(p->cl);
		if (FAILED(hr))
			return -1;
		lists[0] = (ID3D12CommandList *)p->cl;
		ID3D12CommandQueue_ExecuteCommandLists(P.queue, 1, lists);
		hr = ID3D12CommandQueue_Signal(P.queue, P.fence, p->fence_val);
		if (FAILED(hr))
			return -1;
		return 0;
	}
	case DX12R_OP_SET_PSO: {
		const struct dx12r_ptr *p = (const struct dx12r_ptr *)payload;
		ID3D12GraphicsCommandList_SetPipelineState(p->cl, (ID3D12PipelineState *)p->obj);
		return 0;
	}
	case DX12R_OP_SET_GFX_RS: {
		const struct dx12r_ptr *p = (const struct dx12r_ptr *)payload;
		ID3D12GraphicsCommandList_SetGraphicsRootSignature(p->cl, (ID3D12RootSignature *)p->obj);
		return 0;
	}
	case DX12R_OP_SET_CMP_RS: {
		const struct dx12r_ptr *p = (const struct dx12r_ptr *)payload;
		ID3D12GraphicsCommandList_SetComputeRootSignature(p->cl, (ID3D12RootSignature *)p->obj);
		return 0;
	}
	case DX12R_OP_SET_DESC_HEAPS: {
		const struct dx12r_desc_heaps *p = (const struct dx12r_desc_heaps *)payload;
		ID3D12GraphicsCommandList_SetDescriptorHeaps(p->cl, p->count, p->heaps);
		return 0;
	}
	case DX12R_OP_SET_GFX_ROOT_DESC_TABLE: {
		const struct dx12r_root_u64 *p = (const struct dx12r_root_u64 *)payload;
		D3D12_GPU_DESCRIPTOR_HANDLE h;
		h.ptr = p->val;
		ID3D12GraphicsCommandList_SetGraphicsRootDescriptorTable(p->cl, p->root_idx, h);
		return 0;
	}
	case DX12R_OP_SET_CMP_ROOT_DESC_TABLE: {
		const struct dx12r_root_u64 *p = (const struct dx12r_root_u64 *)payload;
		D3D12_GPU_DESCRIPTOR_HANDLE h;
		h.ptr = p->val;
		ID3D12GraphicsCommandList_SetComputeRootDescriptorTable(p->cl, p->root_idx, h);
		return 0;
	}
	case DX12R_OP_SET_GFX_ROOT_32BIT_CONSTS: {
		const struct dx12r_root_consts *p = (const struct dx12r_root_consts *)payload;
		ID3D12GraphicsCommandList_SetGraphicsRoot32BitConstants(
			p->cl, p->root_idx, p->count, (const uint8_t *)payload + sizeof *p, p->dest_offset);
		return 0;
	}
	case DX12R_OP_SET_CMP_ROOT_32BIT_CONSTS: {
		const struct dx12r_root_consts *p = (const struct dx12r_root_consts *)payload;
		ID3D12GraphicsCommandList_SetComputeRoot32BitConstants(
			p->cl, p->root_idx, p->count, (const uint8_t *)payload + sizeof *p, p->dest_offset);
		return 0;
	}
	case DX12R_OP_SET_GFX_ROOT_CBV: {
		const struct dx12r_root_u64 *p = (const struct dx12r_root_u64 *)payload;
		ID3D12GraphicsCommandList_SetGraphicsRootConstantBufferView(p->cl, p->root_idx, p->val);
		return 0;
	}
	case DX12R_OP_SET_GFX_ROOT_SRV: {
		const struct dx12r_root_u64 *p = (const struct dx12r_root_u64 *)payload;
		ID3D12GraphicsCommandList_SetGraphicsRootShaderResourceView(p->cl, p->root_idx, p->val);
		return 0;
	}
	case DX12R_OP_SET_CMP_ROOT_CBV: {
		const struct dx12r_root_u64 *p = (const struct dx12r_root_u64 *)payload;
		ID3D12GraphicsCommandList_SetComputeRootConstantBufferView(p->cl, p->root_idx, p->val);
		return 0;
	}
	case DX12R_OP_SET_CMP_ROOT_SRV: {
		const struct dx12r_root_u64 *p = (const struct dx12r_root_u64 *)payload;
		ID3D12GraphicsCommandList_SetComputeRootShaderResourceView(p->cl, p->root_idx, p->val);
		return 0;
	}
	case DX12R_OP_SET_CMP_ROOT_UAV: {
		const struct dx12r_root_u64 *p = (const struct dx12r_root_u64 *)payload;
		ID3D12GraphicsCommandList_SetComputeRootUnorderedAccessView(p->cl, p->root_idx, p->val);
		return 0;
	}
	case DX12R_OP_RS_SET_VIEWPORTS: {
		const struct dx12r_count_hdr *p = (const struct dx12r_count_hdr *)payload;
		ID3D12GraphicsCommandList_RSSetViewports(
			p->cl, p->count, (const D3D12_VIEWPORT *)((const uint8_t *)payload + sizeof *p));
		return 0;
	}
	case DX12R_OP_RS_SET_SCISSORS: {
		const struct dx12r_count_hdr *p = (const struct dx12r_count_hdr *)payload;
		ID3D12GraphicsCommandList_RSSetScissorRects(
			p->cl, p->count, (const D3D12_RECT *)((const uint8_t *)payload + sizeof *p));
		return 0;
	}
	case DX12R_OP_OM_SET_RENDER_TARGETS: {
		const struct dx12r_om_rt *p = (const struct dx12r_om_rt *)payload;
		ID3D12GraphicsCommandList_OMSetRenderTargets(
			p->cl, p->rtv_count, p->rtv_count ? p->rtvs : NULL, p->single_handle != 0u,
			p->has_dsv ? &p->dsv : NULL);
		return 0;
	}
	case DX12R_OP_BEGIN_RENDER_PASS: {
		const struct dx12r_begin_rp *p = (const struct dx12r_begin_rp *)payload;
		ID3D12GraphicsCommandList4 *cl4 = NULL;
		if (SUCCEEDED(ID3D12GraphicsCommandList_QueryInterface(p->cl, &IID_ID3D12GraphicsCommandList4,
								       (void **)&cl4)) &&
		    cl4) {
			ID3D12GraphicsCommandList4_BeginRenderPass(
				cl4, p->rt_count, p->rt_count ? p->rts : NULL, p->has_ds ? &p->ds : NULL,
				(D3D12_RENDER_PASS_FLAGS)p->flags);
			ID3D12GraphicsCommandList4_Release(cl4);
		}
		return 0;
	}
	case DX12R_OP_END_RENDER_PASS: {
		const struct dx12r_cl_only *p = (const struct dx12r_cl_only *)payload;
		ID3D12GraphicsCommandList4 *cl4 = NULL;
		if (SUCCEEDED(ID3D12GraphicsCommandList_QueryInterface(p->cl, &IID_ID3D12GraphicsCommandList4,
								       (void **)&cl4)) &&
		    cl4) {
			ID3D12GraphicsCommandList4_EndRenderPass(cl4);
			ID3D12GraphicsCommandList4_Release(cl4);
		}
		return 0;
	}
	case DX12R_OP_OM_SET_BLEND_FACTOR: {
		const struct dx12r_blend *p = (const struct dx12r_blend *)payload;
		ID3D12GraphicsCommandList_OMSetBlendFactor(p->cl, p->rgba);
		return 0;
	}
	case DX12R_OP_OM_SET_STENCIL_REF: {
		const struct dx12r_u32 *p = (const struct dx12r_u32 *)payload;
		ID3D12GraphicsCommandList_OMSetStencilRef(p->cl, p->val);
		return 0;
	}
	case DX12R_OP_IA_SET_TOPOLOGY: {
		const struct dx12r_u32 *p = (const struct dx12r_u32 *)payload;
		ID3D12GraphicsCommandList_IASetPrimitiveTopology(p->cl, (D3D12_PRIMITIVE_TOPOLOGY)p->val);
		return 0;
	}
	case DX12R_OP_IA_SET_VB: {
		const struct dx12r_ia_vb *p = (const struct dx12r_ia_vb *)payload;
		ID3D12GraphicsCommandList_IASetVertexBuffers(
			p->cl, p->start_slot, p->count,
			p->has_views ? (const D3D12_VERTEX_BUFFER_VIEW *)((const uint8_t *)payload + sizeof *p) : NULL);
		return 0;
	}
	case DX12R_OP_IA_SET_IB: {
		const struct dx12r_ia_ib *p = (const struct dx12r_ia_ib *)payload;
		ID3D12GraphicsCommandList_IASetIndexBuffer(p->cl, p->has_view ? &p->view : NULL);
		return 0;
	}
	case DX12R_OP_CLEAR_RTV: {
		const struct dx12r_clear_rtv *p = (const struct dx12r_clear_rtv *)payload;
		ID3D12GraphicsCommandList_ClearRenderTargetView(
			p->cl, p->rtv, p->rgba, p->rect_count,
			p->rect_count ? (const D3D12_RECT *)((const uint8_t *)payload + sizeof *p) : NULL);
		return 0;
	}
	case DX12R_OP_CLEAR_DSV: {
		const struct dx12r_clear_dsv *p = (const struct dx12r_clear_dsv *)payload;
		ID3D12GraphicsCommandList_ClearDepthStencilView(
			p->cl, p->dsv, (D3D12_CLEAR_FLAGS)p->flags, p->depth, p->stencil, p->rect_count,
			p->rect_count ? (const D3D12_RECT *)((const uint8_t *)payload + sizeof *p) : NULL);
		return 0;
	}
	case DX12R_OP_RESOURCE_BARRIER: {
		const struct dx12r_count_hdr *p = (const struct dx12r_count_hdr *)payload;
		ID3D12GraphicsCommandList_ResourceBarrier(
			p->cl, p->count, (const D3D12_RESOURCE_BARRIER *)((const uint8_t *)payload + sizeof *p));
		return 0;
	}
	case DX12R_OP_ENHANCED_BARRIER: {
		const struct dx12r_enhanced_barrier *p = (const struct dx12r_enhanced_barrier *)payload;
		const uint8_t *base = (const uint8_t *)payload + sizeof *p;
		const D3D12_GLOBAL_BARRIER *gb = (const D3D12_GLOBAL_BARRIER *)base;
		const D3D12_BUFFER_BARRIER *bb =
			(const D3D12_BUFFER_BARRIER *)(base + (size_t)p->ng * sizeof(D3D12_GLOBAL_BARRIER));
		const D3D12_TEXTURE_BARRIER *tb =
			(const D3D12_TEXTURE_BARRIER *)((const uint8_t *)bb +
							(size_t)p->nb * sizeof(D3D12_BUFFER_BARRIER));
		D3D12_BARRIER_GROUP groups[3];
		UINT32 ngrp = 0u;
		if (p->ng > 0u) {
			groups[ngrp].Type = D3D12_BARRIER_TYPE_GLOBAL;
			groups[ngrp].NumBarriers = p->ng;
			groups[ngrp].pGlobalBarriers = gb;
			ngrp++;
		}
		if (p->nb > 0u) {
			groups[ngrp].Type = D3D12_BARRIER_TYPE_BUFFER;
			groups[ngrp].NumBarriers = p->nb;
			groups[ngrp].pBufferBarriers = bb;
			ngrp++;
		}
		if (p->nt > 0u) {
			groups[ngrp].Type = D3D12_BARRIER_TYPE_TEXTURE;
			groups[ngrp].NumBarriers = p->nt;
			groups[ngrp].pTextureBarriers = tb;
			ngrp++;
		}
		if (ngrp > 0u)
			(void)CTIL_N(dx12_cmd_emit_enhanced_barriers_direct)(p->cl, ngrp, groups);
		return 0;
	}
	case DX12R_OP_DRAW_INSTANCED: {
		const struct dx12r_draw *p = (const struct dx12r_draw *)payload;
		ID3D12GraphicsCommandList_DrawInstanced(p->cl, p->vcount, p->icount, p->start_v, p->start_i);
		return 0;
	}
	case DX12R_OP_DRAW_INDEXED_INSTANCED: {
		const struct dx12r_draw_idx *p = (const struct dx12r_draw_idx *)payload;
		ID3D12GraphicsCommandList_DrawIndexedInstanced(p->cl, p->icount, p->inst_count, p->start_idx,
							       p->base_v, p->start_inst);
		return 0;
	}
	case DX12R_OP_DISPATCH: {
		const struct dx12r_dispatch *p = (const struct dx12r_dispatch *)payload;
		ID3D12GraphicsCommandList_Dispatch(p->cl, p->gx, p->gy, p->gz);
		return 0;
	}
	case DX12R_OP_COPY_BUFFER_REGION: {
		const struct dx12r_copy_buf *p = (const struct dx12r_copy_buf *)payload;
		ID3D12GraphicsCommandList_CopyBufferRegion(p->cl, p->dst, p->dst_off, p->src, p->src_off, p->bytes);
		return 0;
	}
	case DX12R_OP_COPY_TEXTURE_REGION: {
		const struct dx12r_copy_tex *p = (const struct dx12r_copy_tex *)payload;
		ID3D12GraphicsCommandList_CopyTextureRegion(p->cl, &p->dst, p->dst_x, p->dst_y, p->dst_z, &p->src,
							    p->has_box ? &p->box : NULL);
		return 0;
	}
	case DX12R_OP_COPY_RESOURCE: {
		const struct dx12r_copy_res *p = (const struct dx12r_copy_res *)payload;
		ID3D12GraphicsCommandList_CopyResource(p->cl, p->dst, p->src);
		return 0;
	}
	default:
		return 0;
	}
}

static int dx12_enqueue_reset_cl(ID3D12GraphicsCommandList *cl, ID3D12CommandAllocator *alloc)
{
	struct dx12r_reset_cl *p =
		(struct dx12r_reset_cl *)async_rec_reserve(&P.rec_q, DX12R_OP_RESET_CL, (uint32_t)sizeof *p);
	if (p) {
		p->cl = cl;
		p->alloc = alloc;
		async_rec_commit(&P.rec_q);
		if (!P.rec_q.running && async_rec_err(&P.rec_q) != 0)
			return -1;
		return 0;
	}
	(void)async_rec_drain(&P.rec_q);
	if (FAILED(ID3D12CommandAllocator_Reset(alloc)))
		return -1;
	if (FAILED(ID3D12GraphicsCommandList_Reset(cl, alloc, NULL)))
		return -1;
	return 0;
}

static int dx12_enqueue_close_exec(ID3D12GraphicsCommandList *cl, uint64_t fence_val, uint64_t *out_seq)
{
	struct dx12r_close_exec *p =
		(struct dx12r_close_exec *)async_rec_reserve(&P.rec_q, DX12R_OP_CLOSE_EXEC, (uint32_t)sizeof *p);
	if (out_seq)
		*out_seq = 0;
	if (p) {
		uint64_t seq;
		p->cl = cl;
		p->fence_val = fence_val;
		seq = async_rec_commit_milestone(&P.rec_q);
		if (!P.rec_q.running && async_rec_err(&P.rec_q) != 0)
			return 0;
		if (out_seq)
			*out_seq = seq;
		return 1;
	}
	if (async_rec_drain(&P.rec_q) != 0)
		return 0;
	{
		ID3D12CommandList *lists[1];
		if (FAILED(ID3D12GraphicsCommandList_Close(cl)))
			return 0;
		lists[0] = (ID3D12CommandList *)cl;
		ID3D12CommandQueue_ExecuteCommandLists(P.queue, 1, lists);
		if (FAILED(ID3D12CommandQueue_Signal(P.queue, P.fence, fence_val)))
			return 0;
		return 1;
	}
}

static uint64_t dx12_close_and_submit_cl(uint32_t s, int sync_direct)
{
	uint64_t val = gpu_timeline_next(&P.tl);
	ID3D12GraphicsCommandList *cl = P.cl;
	P.next_fence_val = val;
	P.slot_fence_val[s] = val;
	P.last_submit_slot = s;
	if (P.wb_pending && P.wb_fence_val == 0)
		P.wb_fence_val = val;
	P.recording = 0;
	CTIL_N(dx12_rec_cl) = NULL;
	CTIL_N(dx12_cmd_state_reset)(0);
	P.slot = (s + 1u) % DX12P_IN_FLIGHT;
	P.cmd_gen++;
	if (sync_direct) {
		ID3D12CommandList *lists[1];
		P.slot_submit_seq[s] = 0;
		if (async_rec_drain(&P.rec_q) == 0 && SUCCEEDED(ID3D12GraphicsCommandList_Close(cl))) {
			lists[0] = (ID3D12CommandList *)cl;
			ID3D12CommandQueue_ExecuteCommandLists(P.queue, 1, lists);
			if (SUCCEEDED(ID3D12CommandQueue_Signal(P.queue, P.fence, val)))
				return val;
		}
		P.slot_fence_val[s] = 0;
		if (P.wb_fence_val == val)
			P.wb_fence_val = 0;
		CTIL_N(dx12_poll_debug_messages)("CommandQueue::Signal");
		return 0;
	}
	{
		uint64_t seq = 0;
		if (!dx12_enqueue_close_exec(cl, val, &seq)) {
			P.slot_submit_seq[s] = 0;
			P.slot_fence_val[s] = 0;
			if (P.wb_fence_val == val)
				P.wb_fence_val = 0;
			CTIL_N(dx12_poll_debug_messages)("CommandList::Close");
			return 0;
		}
		P.slot_submit_seq[s] = seq;
	}
	async_retire_poke(&P.retire_q);
	return val;
}

static void wait_fence_value(uint64_t val)
{
	uint64_t completed;
	if (!P.fence || val == 0)
		return;
	if (gpu_timeline_is_done(&P.tl, val))
		return;
	completed = ID3D12Fence_GetCompletedValue(P.fence);
	gpu_timeline_note_completed(&P.tl, completed);
	if (completed < val) {
		if (dx12p_rec_drain_sync() != 0) {
			CTIL_N(dx12_poll_debug_messages)("CommandQueue::Signal");
			return;
		}
		completed = ID3D12Fence_GetCompletedValue(P.fence);
		gpu_timeline_note_completed(&P.tl, completed);
		if (completed < val) {
			if (SUCCEEDED(ID3D12Fence_SetEventOnCompletion(P.fence, val, P.fence_event))) {
				WaitForSingleObject(P.fence_event, INFINITE);
				gpu_timeline_note_wait(&P.tl, val);
			}
		}
	}
}

static void finish_pending_wb(void)
{
	uint32_t i, y;
	if (!P.wb_pending || !P.wb_staging || !P.wb_ptr || P.wb_count == 0 || P.wb_stage_used == 0) {
		P.wb_pending = 0;
		P.wb_count = 0;
		P.wb_stage_used = 0;
		P.wb_fence_val = 0;
		return;
	}
	if (P.wb_fence_val > 0 && P.fence && ID3D12Fence_GetCompletedValue(P.fence) < P.wb_fence_val)
		return;
	if (P.wb_mapped && P.wb_count == 1u && P.wb_entries[0].h == 1u &&
	    P.wb_entries[0].fp_off == 0u && P.wb_entries[0].off == 0u) {
		P.wb_direct_ssbo = 1;
	} else {
		const uint8_t *src_base = P.wb_mapped;
		void *tmp_map = NULL;
		D3D12_RANGE rr = { 0, (SIZE_T)P.wb_stage_used };
		D3D12_RANGE empty_wr = { 0, 0 };
		P.wb_direct_ssbo = 0;
		if (!src_base && SUCCEEDED(ID3D12Resource_Map(P.wb_staging, 0, &rr, &tmp_map)) && tmp_map)
			src_base = (const uint8_t *)tmp_map;
		if (src_base) {
			for (i = 0; i < P.wb_count; i++) {
				uint32_t row_bytes = P.wb_entries[i].w * P.wb_entries[i].texel_bytes;
				const uint8_t *src = src_base + P.wb_entries[i].fp_off;
				uint8_t *dst = P.wb_ptr + P.wb_entries[i].off;
				uint32_t pitch = P.wb_entries[i].pitch;
				uint32_t copy_bytes = row_bytes <= pitch ? row_bytes : pitch;
				for (y = 0; y < P.wb_entries[i].h; y++)
					memcpy(dst + (size_t)y * row_bytes, src + (size_t)y * pitch, copy_bytes);
			}
			if (tmp_map)
				ID3D12Resource_Unmap(P.wb_staging, 0, &empty_wr);
		}
	}
	P.wb_pending = 0;
	P.wb_count = 0;
	P.wb_stage_used = 0;
	P.wb_fence_val = 0;
}

static void dx12p_state_to_enhanced_buffer(D3D12_RESOURCE_STATES s, D3D12_BARRIER_SYNC *out_sync,
	D3D12_BARRIER_ACCESS *out_access)
{
	uint32_t sync = 0u;
	uint32_t acc = 0u;
	if (s == D3D12_RESOURCE_STATE_COMMON) {
		*out_sync = D3D12_BARRIER_SYNC_ALL;
		*out_access = D3D12_BARRIER_ACCESS_COMMON;
		return;
	}
	if ((s & D3D12_RESOURCE_STATE_VERTEX_AND_CONSTANT_BUFFER) != 0) {
		sync |= D3D12_BARRIER_SYNC_VERTEX_SHADING | D3D12_BARRIER_SYNC_ALL_SHADING;
		acc |= D3D12_BARRIER_ACCESS_VERTEX_BUFFER | D3D12_BARRIER_ACCESS_CONSTANT_BUFFER;
	}
	if ((s & D3D12_RESOURCE_STATE_INDEX_BUFFER) != 0) {
		sync |= D3D12_BARRIER_SYNC_INDEX_INPUT;
		acc |= D3D12_BARRIER_ACCESS_INDEX_BUFFER;
	}
	if ((s & D3D12_RESOURCE_STATE_UNORDERED_ACCESS) != 0) {
		sync |= D3D12_BARRIER_SYNC_ALL_SHADING;
		acc |= D3D12_BARRIER_ACCESS_UNORDERED_ACCESS;
	}
	if ((s & D3D12_RESOURCE_STATE_NON_PIXEL_SHADER_RESOURCE) != 0) {
		sync |= D3D12_BARRIER_SYNC_NON_PIXEL_SHADING;
		acc |= D3D12_BARRIER_ACCESS_SHADER_RESOURCE;
	}
	if ((s & D3D12_RESOURCE_STATE_PIXEL_SHADER_RESOURCE) != 0) {
		sync |= D3D12_BARRIER_SYNC_PIXEL_SHADING;
		acc |= D3D12_BARRIER_ACCESS_SHADER_RESOURCE;
	}
	if ((s & D3D12_RESOURCE_STATE_STREAM_OUT) != 0) {
		sync |= D3D12_BARRIER_SYNC_VERTEX_SHADING;
		acc |= D3D12_BARRIER_ACCESS_STREAM_OUTPUT;
	}
	if ((s & D3D12_RESOURCE_STATE_INDIRECT_ARGUMENT) != 0) {
		sync |= D3D12_BARRIER_SYNC_EXECUTE_INDIRECT;
		acc |= D3D12_BARRIER_ACCESS_INDIRECT_ARGUMENT;
	}
	if ((s & D3D12_RESOURCE_STATE_COPY_DEST) != 0) {
		sync |= D3D12_BARRIER_SYNC_COPY;
		acc |= D3D12_BARRIER_ACCESS_COPY_DEST;
	}
	if ((s & D3D12_RESOURCE_STATE_COPY_SOURCE) != 0) {
		sync |= D3D12_BARRIER_SYNC_COPY;
		acc |= D3D12_BARRIER_ACCESS_COPY_SOURCE;
	}
	if (sync == 0u) {
		*out_sync = D3D12_BARRIER_SYNC_ALL;
		*out_access = D3D12_BARRIER_ACCESS_COMMON;
		return;
	}
	*out_sync = (D3D12_BARRIER_SYNC)sync;
	*out_access = (D3D12_BARRIER_ACCESS)acc;
}

static void dx12p_state_to_enhanced_texture(D3D12_RESOURCE_STATES s, D3D12_BARRIER_SYNC *out_sync,
	D3D12_BARRIER_ACCESS *out_access, D3D12_BARRIER_LAYOUT *out_layout)
{
	uint32_t sync = 0u, acc = 0u;
	D3D12_BARRIER_LAYOUT lay = D3D12_BARRIER_LAYOUT_COMMON;
	if (s == D3D12_RESOURCE_STATE_COMMON) {
		*out_sync = D3D12_BARRIER_SYNC_ALL; *out_access = D3D12_BARRIER_ACCESS_COMMON; *out_layout = lay;
		return;
	}
	if (s == D3D12_RESOURCE_STATE_GENERIC_READ) {
		*out_sync = (D3D12_BARRIER_SYNC)(D3D12_BARRIER_SYNC_ALL_SHADING | D3D12_BARRIER_SYNC_COPY);
		*out_access = (D3D12_BARRIER_ACCESS)(D3D12_BARRIER_ACCESS_SHADER_RESOURCE |
						     D3D12_BARRIER_ACCESS_COPY_SOURCE);
		*out_layout = D3D12_BARRIER_LAYOUT_GENERIC_READ;
		return;
	}
	/* Exclusive write states: return immediately with their exact single-access layout (avoids id=1331). */
	if (s & D3D12_RESOURCE_STATE_RENDER_TARGET) {
		*out_sync = D3D12_BARRIER_SYNC_RENDER_TARGET; *out_access = D3D12_BARRIER_ACCESS_RENDER_TARGET;
		*out_layout = D3D12_BARRIER_LAYOUT_RENDER_TARGET; return;
	}
	if (s & D3D12_RESOURCE_STATE_UNORDERED_ACCESS) {
		*out_sync = D3D12_BARRIER_SYNC_ALL_SHADING; *out_access = D3D12_BARRIER_ACCESS_UNORDERED_ACCESS;
		*out_layout = D3D12_BARRIER_LAYOUT_UNORDERED_ACCESS; return;
	}
	if (s & D3D12_RESOURCE_STATE_DEPTH_WRITE) {
		*out_sync = D3D12_BARRIER_SYNC_DEPTH_STENCIL;
		*out_access = (D3D12_BARRIER_ACCESS)(D3D12_BARRIER_ACCESS_DEPTH_STENCIL_WRITE |
			((s & D3D12_RESOURCE_STATE_DEPTH_READ) ? D3D12_BARRIER_ACCESS_DEPTH_STENCIL_READ : 0u));
		*out_layout = D3D12_BARRIER_LAYOUT_DEPTH_STENCIL_WRITE; return;
	}
	if (s & D3D12_RESOURCE_STATE_COPY_DEST) {
		*out_sync = D3D12_BARRIER_SYNC_COPY; *out_access = D3D12_BARRIER_ACCESS_COPY_DEST;
		*out_layout = D3D12_BARRIER_LAYOUT_COPY_DEST; return;
	}
	if (s & D3D12_RESOURCE_STATE_RESOLVE_DEST) {
		*out_sync = D3D12_BARRIER_SYNC_RESOLVE; *out_access = D3D12_BARRIER_ACCESS_RESOLVE_DEST;
		*out_layout = D3D12_BARRIER_LAYOUT_RESOLVE_DEST; return;
	}
	/* Combinable read-only states: DEPTH_READ + SRV/COPY_SOURCE requires DIRECT_QUEUE_GENERIC_READ. */
	if (s & D3D12_RESOURCE_STATE_DEPTH_READ) { sync |= D3D12_BARRIER_SYNC_DEPTH_STENCIL; acc |= D3D12_BARRIER_ACCESS_DEPTH_STENCIL_READ; }
	if (s & D3D12_RESOURCE_STATE_NON_PIXEL_SHADER_RESOURCE) { sync |= D3D12_BARRIER_SYNC_NON_PIXEL_SHADING; acc |= D3D12_BARRIER_ACCESS_SHADER_RESOURCE; }
	if (s & D3D12_RESOURCE_STATE_PIXEL_SHADER_RESOURCE) { sync |= D3D12_BARRIER_SYNC_PIXEL_SHADING; acc |= D3D12_BARRIER_ACCESS_SHADER_RESOURCE; }
	if (s & D3D12_RESOURCE_STATE_COPY_SOURCE) { sync |= D3D12_BARRIER_SYNC_COPY; acc |= D3D12_BARRIER_ACCESS_COPY_SOURCE; }
	if (acc & D3D12_BARRIER_ACCESS_DEPTH_STENCIL_READ)
		lay = (acc & ~D3D12_BARRIER_ACCESS_DEPTH_STENCIL_READ)
			? D3D12_BARRIER_LAYOUT_DIRECT_QUEUE_GENERIC_READ : D3D12_BARRIER_LAYOUT_DEPTH_STENCIL_READ;
	else if ((acc & D3D12_BARRIER_ACCESS_SHADER_RESOURCE) && (acc & D3D12_BARRIER_ACCESS_COPY_SOURCE))
		lay = D3D12_BARRIER_LAYOUT_GENERIC_READ;
	else if (acc & D3D12_BARRIER_ACCESS_SHADER_RESOURCE)
		lay = D3D12_BARRIER_LAYOUT_SHADER_RESOURCE;
	else if (acc & D3D12_BARRIER_ACCESS_COPY_SOURCE)
		lay = D3D12_BARRIER_LAYOUT_COPY_SOURCE;
	else if (s & D3D12_RESOURCE_STATE_RESOLVE_SOURCE) {
		sync = D3D12_BARRIER_SYNC_RESOLVE; acc = D3D12_BARRIER_ACCESS_RESOLVE_SOURCE;
		lay = D3D12_BARRIER_LAYOUT_RESOLVE_SOURCE;
	}
	*out_sync = sync ? (D3D12_BARRIER_SYNC)sync : D3D12_BARRIER_SYNC_ALL;
	*out_access = sync ? (D3D12_BARRIER_ACCESS)acc : D3D12_BARRIER_ACCESS_COMMON;
	*out_layout = lay;
}

static void flush_pending_barriers(void)
{
	static uint32_t k_eb = 0u, k_bar = 0u;
	if (!P.recording || !P.cl || P.pending_barrier_n == 0u)
		return;
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	if (!k_eb) {
		k_eb = dx12_cap_hash("enhanced-barriers");
		k_bar = dx12_cap_hash("ID3D12GraphicsCommandList7::Barrier");
	}
	if (CTIL_N(host_dx12_on)(k_eb) && CTIL_N(host_dx12_on)(k_bar)) {
		D3D12_GLOBAL_BARRIER globals[DX12P_BARRIER_BATCH_MAX];
		D3D12_BUFFER_BARRIER buffers[DX12P_BARRIER_BATCH_MAX];
		D3D12_TEXTURE_BARRIER textures[DX12P_BARRIER_BATCH_MAX];
		D3D12_RESOURCE_BARRIER legacy[DX12P_BARRIER_BATCH_MAX];
		D3D12_BARRIER_GROUP groups[3];
		uint32_t ng = 0u, nb = 0u, nt = 0u, nl = 0u, ngrp = 0u, i;
		for (i = 0u; i < P.pending_barrier_n; i++) {
			const D3D12_RESOURCE_BARRIER *b = &P.pending_barriers[i];
			if (b->Type == D3D12_RESOURCE_BARRIER_TYPE_UAV) {
				if (b->UAV.pResource == NULL) {
					D3D12_GLOBAL_BARRIER *g = &globals[ng++];
					g->SyncBefore = D3D12_BARRIER_SYNC_ALL_SHADING;
					g->SyncAfter = D3D12_BARRIER_SYNC_ALL_SHADING;
					g->AccessBefore = D3D12_BARRIER_ACCESS_UNORDERED_ACCESS;
					g->AccessAfter = D3D12_BARRIER_ACCESS_UNORDERED_ACCESS;
				} else {
					D3D12_RESOURCE_DESC rd = ID3D12Resource_GetDesc(b->UAV.pResource);
					if (rd.Dimension == D3D12_RESOURCE_DIMENSION_BUFFER) {
						D3D12_BUFFER_BARRIER *bb = &buffers[nb++];
						bb->SyncBefore = D3D12_BARRIER_SYNC_ALL_SHADING;
						bb->SyncAfter = D3D12_BARRIER_SYNC_ALL_SHADING;
						bb->AccessBefore = D3D12_BARRIER_ACCESS_UNORDERED_ACCESS;
						bb->AccessAfter = D3D12_BARRIER_ACCESS_UNORDERED_ACCESS;
						bb->pResource = b->UAV.pResource;
						bb->Offset = 0u;
						bb->Size = ~(UINT64)0u;
					} else if ((rd.Flags & D3D12_RESOURCE_FLAG_ALLOW_SIMULTANEOUS_ACCESS) != 0) {
						legacy[nl++] = *b;
					} else {
						D3D12_TEXTURE_BARRIER *tb = &textures[nt++];
						memset(tb, 0, sizeof *tb);
						tb->SyncBefore = D3D12_BARRIER_SYNC_ALL_SHADING;
						tb->SyncAfter = D3D12_BARRIER_SYNC_ALL_SHADING;
						tb->AccessBefore = D3D12_BARRIER_ACCESS_UNORDERED_ACCESS;
						tb->AccessAfter = D3D12_BARRIER_ACCESS_UNORDERED_ACCESS;
						tb->LayoutBefore = D3D12_BARRIER_LAYOUT_UNORDERED_ACCESS;
						tb->LayoutAfter = D3D12_BARRIER_LAYOUT_UNORDERED_ACCESS;
						tb->pResource = b->UAV.pResource;
						tb->Subresources.IndexOrFirstMipLevel =
							D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
						tb->Flags = D3D12_TEXTURE_BARRIER_FLAG_NONE;
					}
				}
			} else if (b->Type == D3D12_RESOURCE_BARRIER_TYPE_TRANSITION && b->Transition.pResource) {
				D3D12_RESOURCE_DESC rd = ID3D12Resource_GetDesc(b->Transition.pResource);
				if (rd.Dimension == D3D12_RESOURCE_DIMENSION_BUFFER) {
					D3D12_BUFFER_BARRIER *bb = &buffers[nb++];
					dx12p_state_to_enhanced_buffer(b->Transition.StateBefore, &bb->SyncBefore,
								       &bb->AccessBefore);
					dx12p_state_to_enhanced_buffer(b->Transition.StateAfter, &bb->SyncAfter,
								       &bb->AccessAfter);
					bb->pResource = b->Transition.pResource;
					bb->Offset = 0u;
					bb->Size = ~(UINT64)0u;
				} else if ((rd.Flags & D3D12_RESOURCE_FLAG_ALLOW_SIMULTANEOUS_ACCESS) != 0) {
					legacy[nl++] = *b;
				} else {
					D3D12_TEXTURE_BARRIER *tb = &textures[nt++];
					memset(tb, 0, sizeof *tb);
					dx12p_state_to_enhanced_texture(b->Transition.StateBefore, &tb->SyncBefore,
									&tb->AccessBefore, &tb->LayoutBefore);
					dx12p_state_to_enhanced_texture(b->Transition.StateAfter, &tb->SyncAfter,
									&tb->AccessAfter, &tb->LayoutAfter);
					tb->pResource = b->Transition.pResource;
					tb->Subresources.IndexOrFirstMipLevel = b->Transition.Subresource;
					tb->Flags = D3D12_TEXTURE_BARRIER_FLAG_NONE;
				}
			}
		}
		if (ng > 0u) {
			groups[ngrp].Type = D3D12_BARRIER_TYPE_GLOBAL;
			groups[ngrp].NumBarriers = ng;
			groups[ngrp].pGlobalBarriers = globals;
			ngrp++;
		}
		if (nb > 0u) {
			groups[ngrp].Type = D3D12_BARRIER_TYPE_BUFFER;
			groups[ngrp].NumBarriers = nb;
			groups[ngrp].pBufferBarriers = buffers;
			ngrp++;
		}
		if (nt > 0u) {
			groups[ngrp].Type = D3D12_BARRIER_TYPE_TEXTURE;
			groups[ngrp].NumBarriers = nt;
			groups[ngrp].pTextureBarriers = textures;
			ngrp++;
		}
		if (ngrp == 0u || CTIL_N(dx12_cmd_emit_enhanced_barriers)(P.cl, ngrp, groups)) {
			if (nl > 0u)
				dx12r_resource_barrier(P.cl, nl, legacy);
			P.pending_barrier_n = 0u;
			return;
		}
	}
	dx12r_resource_barrier(P.cl, P.pending_barrier_n, P.pending_barriers);
	P.pending_barrier_n = 0u;
}

static void queue_transition_barrier(ID3D12Resource *res, D3D12_RESOURCE_STATES before,
	D3D12_RESOURCE_STATES after);

void CTIL_N(dx12p_flush_barriers_for_cmd)(ID3D12GraphicsCommandList *cl)
{
	if (P.recording && P.cl && P.cl == cl) {
		if (P.ssbo_buf && P.ssbo_state == D3D12_RESOURCE_STATE_COPY_DEST) {
			queue_transition_barrier(P.ssbo_buf, P.ssbo_state,
						 D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
			P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
		}
		if (P.pending_barrier_n > 0u)
			flush_pending_barriers();
	}
}

static void queue_transition_barrier(ID3D12Resource *res, D3D12_RESOURCE_STATES before,
	D3D12_RESOURCE_STATES after)
{
	D3D12_RESOURCE_BARRIER *b;
	uint32_t i;
	if (!P.recording || !P.cl || !res || before == after)
		return;
	if (res == P.ssbo_buf && before == D3D12_RESOURCE_STATE_COPY_DEST) {
		P.ssbo_dirty_lo = 0u;
		P.ssbo_dirty_hi = 0u;
	}
	if (P.pending_barrier_n >= DX12P_BARRIER_BATCH_MAX) {
		flush_pending_barriers();
	} else {
		for (i = 0; i < P.pending_barrier_n; i++) {
			if (P.pending_barriers[i].Type == D3D12_RESOURCE_BARRIER_TYPE_TRANSITION &&
			    P.pending_barriers[i].Transition.pResource == res) {
				flush_pending_barriers();
				break;
			}
			if (P.pending_barriers[i].Type == D3D12_RESOURCE_BARRIER_TYPE_UAV &&
			    (P.pending_barriers[i].UAV.pResource == NULL ||
			     P.pending_barriers[i].UAV.pResource == res)) {
				flush_pending_barriers();
				break;
			}
		}
	}
	b = &P.pending_barriers[P.pending_barrier_n++];
	memset(b, 0, sizeof *b);
	b->Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
	b->Flags = D3D12_RESOURCE_BARRIER_FLAG_NONE;
	b->Transition.pResource = res;
	b->Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
	b->Transition.StateBefore = before;
	b->Transition.StateAfter = after;
}

static void queue_uav_barrier(ID3D12Resource *res)
{
	D3D12_RESOURCE_BARRIER *b;
	uint32_t i;
	if (!P.recording || !P.cl)
		return;
	for (i = 0; i < P.pending_barrier_n; i++) {
		if (P.pending_barriers[i].Type == D3D12_RESOURCE_BARRIER_TYPE_UAV &&
		    (P.pending_barriers[i].UAV.pResource == NULL ||
		     P.pending_barriers[i].UAV.pResource == res))
			return;
	}
	if (P.pending_barrier_n >= DX12P_BARRIER_BATCH_MAX) {
		flush_pending_barriers();
	} else if (res != NULL) {
		for (i = 0; i < P.pending_barrier_n; i++) {
			if (P.pending_barriers[i].Type == D3D12_RESOURCE_BARRIER_TYPE_TRANSITION &&
			    P.pending_barriers[i].Transition.pResource == res) {
				flush_pending_barriers();
				break;
			}
		}
	}
	b = &P.pending_barriers[P.pending_barrier_n++];
	memset(b, 0, sizeof *b);
	b->Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
	b->Flags = D3D12_RESOURCE_BARRIER_FLAG_NONE;
	b->UAV.pResource = res;
}

static void transition_target(struct dx12p_target *t, D3D12_RESOURCE_STATES want)
{
	if (!P.recording || !P.cl || !t || !t->res)
		return;
	if (t->needs_discard &&
	    (want == D3D12_RESOURCE_STATE_RENDER_TARGET || want == D3D12_RESOURCE_STATE_DEPTH_WRITE ||
	     want == D3D12_RESOURCE_STATE_COPY_DEST)) {
		D3D12_RESOURCE_STATES disc_state =
			t->is_depth ? D3D12_RESOURCE_STATE_DEPTH_WRITE : D3D12_RESOURCE_STATE_RENDER_TARGET;
		CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
		if (t->state != disc_state) {
			queue_transition_barrier(t->res, t->state, disc_state);
			t->state = disc_state;
		}
		flush_pending_barriers();
		(void)async_rec_drain(&P.rec_q);
		ID3D12GraphicsCommandList_DiscardResource(P.cl, t->res, NULL);
		t->needs_discard = 0u;
	}
	if (t->state == want)
		return;
	queue_transition_barrier(t->res, t->state, want);
	t->state = want;
	if (want != D3D12_RESOURCE_STATE_COPY_DEST)
		t->used = 1;
}

static int create_committed_buf_props(UINT64 size, const D3D12_HEAP_PROPERTIES *hp,
	D3D12_RESOURCE_STATES initial_state, ID3D12Resource **out_res)
{
	D3D12_RESOURCE_DESC rd;
	HRESULT hr;
	memset(&rd, 0, sizeof rd);
	rd.Dimension = D3D12_RESOURCE_DIMENSION_BUFFER;
	rd.Width = size;
	rd.Height = 1;
	rd.DepthOrArraySize = 1;
	rd.MipLevels = 1;
	rd.Format = DXGI_FORMAT_UNKNOWN;
	rd.SampleDesc.Count = 1;
	rd.Layout = D3D12_TEXTURE_LAYOUT_ROW_MAJOR;
	hr = ID3D12Device_CreateCommittedResource(P.dev, hp, D3D12_HEAP_FLAG_NONE, &rd, initial_state, NULL,
						  &IID_ID3D12Resource, (void **)out_res);
	CTIL_N(dx12_poll_debug_messages)("create_committed_buf");
	return SUCCEEDED(hr) ? 0 : -1;
}

static int create_committed_buf(UINT64 size, D3D12_HEAP_TYPE heap_type, D3D12_RESOURCE_STATES initial_state,
	ID3D12Resource **out_res)
{
	D3D12_HEAP_PROPERTIES hp;
	memset(&hp, 0, sizeof hp);
	hp.Type = heap_type;
	hp.CreationNodeMask = 1;
	hp.VisibleNodeMask = 1;
	return create_committed_buf_props(size, &hp, initial_state, out_res);
}

static int ensure_read_buffer(uint64_t bytes, uint32_t w, uint32_t h)
{
	size_t host_bytes = (size_t)w * (size_t)h * 4u;
	if (host_bytes > P.read_host_cap) {
		uint8_t *nh = (uint8_t *)realloc(P.read_host, host_bytes);
		if (!nh)
			return -1;
		P.read_host = nh;
		P.read_host_cap = host_bytes;
	}
	if (P.read_buf && P.read_cap >= bytes)
		return 0;
	if (P.read_buf) {
		dx12r_drain_before_release();
		ID3D12Resource_Release(P.read_buf);
		P.read_buf = NULL;
		P.read_cap = 0;
	}
	if (create_committed_buf(bytes, D3D12_HEAP_TYPE_READBACK, D3D12_RESOURCE_STATE_COPY_DEST, &P.read_buf) != 0)
		return -1;
	P.read_cap = bytes;
	return 0;
}

static int ensure_wb_staging(uint64_t bytes)
{
	if (bytes > P.wb_ptr_cap) {
		uint8_t *np = (uint8_t *)realloc(P.wb_ptr, (size_t)bytes);
		if (!np)
			return -1;
		P.wb_ptr = np;
		P.wb_ptr_cap = bytes;
	}
	if (P.wb_staging && P.wb_staging_cap >= bytes)
		return 0;
	if (P.wb_staging) {
		if (P.recording)
			CTIL_N(host_dx12p_flush)();
		CTIL_N(host_dx12p_wait)();
		if (P.wb_mapped) {
			D3D12_RANGE empty_wr = { 0, 0 };
			ID3D12Resource_Unmap(P.wb_staging, 0, &empty_wr);
			P.wb_mapped = NULL;
		}
		P.wb_direct_ssbo = 0;
		ID3D12Resource_Release(P.wb_staging);
		P.wb_staging = NULL;
		P.wb_staging_cap = 0;
	}
	if (create_committed_buf(bytes, D3D12_HEAP_TYPE_READBACK, D3D12_RESOURCE_STATE_COPY_DEST, &P.wb_staging) != 0)
		return -1;
	P.wb_staging_cap = bytes;
	{
		void *mp = NULL;
		if (SUCCEEDED(ID3D12Resource_Map(P.wb_staging, 0, NULL, &mp)) && mp)
			P.wb_mapped = (uint8_t *)mp;
	}
	return 0;
}

/* Use the process budget rather than assuming the whole adapter is available.
 * On UMA the local segment already describes the shared memory budget. */
static void dx12p_query_limits(void)
{
	DXGI_ADAPTER_DESC1 desc;
	IDXGIAdapter3 *adapter3 = NULL;
	DXGI_QUERY_VIDEO_MEMORY_INFO info;
	uint64_t budget = 0, dedicated = 0;
	uint32_t tier = CTIL_N(dx12_features)()->resource_binding_tier;
	if (SUCCEEDED(IDXGIAdapter1_GetDesc1(P.adapter, &desc)))
		dedicated = desc.DedicatedVideoMemory;
	if (SUCCEEDED(IDXGIAdapter1_QueryInterface(P.adapter, &IID_IDXGIAdapter3, (void **)&adapter3))) {
		if (SUCCEEDED(IDXGIAdapter3_QueryVideoMemoryInfo(adapter3, 0, DXGI_MEMORY_SEGMENT_GROUP_LOCAL, &info)))
			budget = info.Budget;
		IDXGIAdapter3_Release(adapter3);
	}
	if (!budget) {
		budget = dedicated ? dedicated : (8ull << 30);
		fprintf(stderr, CTIL_NAME ": DXGI local budget unavailable, using %llu bytes (%s)\n",
			(unsigned long long)budget, dedicated ? "dedicated memory" : "fallback");
	} else if (!DX12P_IS_UMA() && dedicated && dedicated < budget) {
		budget = dedicated;
	}
	if (!tier) {
		tier = 1;
		fprintf(stderr, CTIL_NAME ": resource binding tier unavailable, using tier 1\n");
	}
	P.limits = present_dx_limits(budget, tier, D3D12_TEXTURE_DATA_PLACEMENT_ALIGNMENT,
				     D3D12_CONSTANT_BUFFER_DATA_PLACEMENT_ALIGNMENT,
				     D3D12_MAX_SHADER_VISIBLE_SAMPLER_HEAP_SIZE,
				     DX12P_MAX_PERSIST_SAMPLERS, DX12P_TEX_UNITS);
}

static int try_make_upload_ring(const D3D12_HEAP_PROPERTIES *hp, int is_local)
{
	uint32_t sz = P.limits.upload;
	D3D12_RESOURCE_STATES init_state = (hp->Type == (D3D12_HEAP_TYPE)5)
						   ? D3D12_RESOURCE_STATE_COMMON
						   : D3D12_RESOURCE_STATE_GENERIC_READ;
	while (sz >= DX12P_UPLOAD_MIN) {
		ID3D12Resource *buf = NULL;
		if (create_committed_buf_props(sz, hp, init_state, &buf) == 0) {
			void *ptr = NULL;
			if (SUCCEEDED(ID3D12Resource_Map(buf, 0, NULL, &ptr)) && ptr) {
				P.upload_buf = buf;
				P.upload_ptr = (uint8_t *)ptr;
				P.upload_gpu_va = (uint64_t)ID3D12Resource_GetGPUVirtualAddress(buf);
				P.upload_size = sz;
				P.upload_chunk = sz;
				P.up_local = is_local;
				DX12P_STATE_SYNC();
				return 0;
			}
			ID3D12Resource_Release(buf);
		}
		sz >>= 1;
	}
	return -1;
}

static int make_upload_ring(void)
{
	D3D12_HEAP_PROPERTIES hp;
	const char *up_host = CTIL_N(setting)("DX12_UPLOAD_HOST");
	int up_host_off = (up_host && up_host[0] && strcmp(up_host, "0") != 0);
	uint32_t bar_cap = DX12P_BAR_UPLOAD_CAP();

	if (P.up_want_local && !up_host_off) {
		/* Local compat struct: D3D12_FEATURE_D3D12_OPTIONS16 (45) & D3D12_HEAP_TYPE_GPU_UPLOAD (5) */
		struct {
			BOOL DynamicDepthBiasSupported;
			BOOL GPUUploadHeapSupported;
		} opt16;
		D3D12_FEATURE_DATA_ARCHITECTURE1 arch1;

		/* Match Vulkan's declarative BAR upload cap policy: only select GPU_UPLOAD when bar_cap
		 * fits the full single upload ring (P.limits.upload); never shrink P.upload_size into BAR. */
		memset(&opt16, 0, sizeof opt16);
		if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(P.dev, (D3D12_FEATURE)45, &opt16, sizeof opt16)) &&
		    opt16.GPUUploadHeapSupported && (bar_cap == 0u || bar_cap >= P.limits.upload)) {
			memset(&hp, 0, sizeof hp);
			hp.Type = (D3D12_HEAP_TYPE)5;
			hp.CreationNodeMask = 1;
			hp.VisibleNodeMask = 1;
			if (try_make_upload_ring(&hp, 1) == 0)
				return 0;
		} else {
			memset(&arch1, 0, sizeof arch1);
			arch1.NodeIndex = 0;
			if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(P.dev, D3D12_FEATURE_ARCHITECTURE1, &arch1,
								       sizeof arch1)) &&
			    arch1.UMA) {
				memset(&hp, 0, sizeof hp);
				hp.Type = D3D12_HEAP_TYPE_CUSTOM;
				hp.CPUPageProperty = arch1.CacheCoherentUMA
					? D3D12_CPU_PAGE_PROPERTY_WRITE_BACK
					: D3D12_CPU_PAGE_PROPERTY_WRITE_COMBINE;
				hp.MemoryPoolPreference = D3D12_MEMORY_POOL_L0;
				hp.CreationNodeMask = 1;
				hp.VisibleNodeMask = 1;
				if (try_make_upload_ring(&hp, 1) == 0)
					return 0;
			}
		}
	}

	memset(&hp, 0, sizeof hp);
	hp.Type = D3D12_HEAP_TYPE_UPLOAD;
	hp.CreationNodeMask = 1;
	hp.VisibleNodeMask = 1;
	return try_make_upload_ring(&hp, 0);
}

static int make_default_root_signature(void)
{
	Dx12DescriptorRangeDesc srv_range;
	Dx12DescriptorRangeDesc smp_range;
	Dx12RootParamDesc params[4];
	Dx12RootSignatureDesc rs_desc;
	memset(&srv_range, 0, sizeof srv_range);
	srv_range.range_type = DX12_DESCRIPTOR_RANGE_TYPE_SRV;
	srv_range.num_descriptors = DX12P_TEX_UNITS;
	srv_range.base_shader_register = 0;
	srv_range.register_space = 0;
	srv_range.offset_from_table_start = 0;

	memset(&smp_range, 0, sizeof smp_range);
	smp_range.range_type = DX12_DESCRIPTOR_RANGE_TYPE_SAMPLER;
	smp_range.num_descriptors = DX12P_TEX_UNITS;
	smp_range.base_shader_register = 0;
	smp_range.register_space = 0;
	smp_range.offset_from_table_start = 0;

	memset(params, 0, sizeof params);
	params[0].parameter_type = DX12_ROOT_PARAMETER_TYPE_CBV;
	params[0].shader_visibility = DX12_SHADER_VISIBILITY_ALL;
	params[0].shader_register = 0;
	params[1].parameter_type = DX12_ROOT_PARAMETER_TYPE_CBV;
	params[1].shader_visibility = DX12_SHADER_VISIBILITY_ALL;
	params[1].shader_register = 1;
	params[2].parameter_type = DX12_ROOT_PARAMETER_TYPE_DESCRIPTOR_TABLE;
	params[2].shader_visibility = DX12_SHADER_VISIBILITY_ALL;
	params[2].ranges = &srv_range;
	params[2].num_ranges = 1;
	params[3].parameter_type = DX12_ROOT_PARAMETER_TYPE_DESCRIPTOR_TABLE;
	params[3].shader_visibility = DX12_SHADER_VISIBILITY_ALL;
	params[3].ranges = &smp_range;
	params[3].num_ranges = 1;

	memset(&rs_desc, 0, sizeof rs_desc);
	rs_desc.parameters = params;
	rs_desc.num_parameters = 4;
	rs_desc.flags = DX12_ROOT_SIGNATURE_FLAG_ALLOW_INPUT_ASSEMBLER_INPUT_LAYOUT;

	P.root_sig = (ID3D12RootSignature *)(uintptr_t)CTIL_N(host_dx12_create_root_signature)(
		(uint64_t)(uintptr_t)P.dev, (uint64_t)(uintptr_t)&rs_desc);
	return P.root_sig ? 0 : -1;
}

static void dx12p_drain_queue(void)
{
	(void)dx12p_rec_drain_sync();
	CTIL_N(host_dx12p_wait)();
	if (P.queue && P.fence) {
		uint64_t sig = gpu_timeline_next(&P.tl);
		P.next_fence_val = sig;
		if (SUCCEEDED(ID3D12CommandQueue_Signal(P.queue, P.fence, sig)))
			wait_fence_value(sig);
	}
	if (!P.recording) {
		CTIL_N(dx12_cmd_lock)();
		gpu_defer_drain_all(&P.defer_ring, dx12p_defer_free_cb, NULL);
		async_retire_drain(&P.retire_q, 1);
		CTIL_N(dx12_cmd_unlock)();
	}
}

static uint64_t dx12p_now_ns(void)
{
	static LARGE_INTEGER freq;
	LARGE_INTEGER c;
	if (!freq.QuadPart)
		QueryPerformanceFrequency(&freq);
	if (!freq.QuadPart)
		return 0;
	QueryPerformanceCounter(&c);
	return (uint64_t)(c.QuadPart / freq.QuadPart) * 1000000000ull +
	       (uint64_t)(c.QuadPart % freq.QuadPart) * 1000000000ull / (uint64_t)freq.QuadPart;
}

#if DX12P_WINDOW
static const GUID dx12p_IID_IDXGIFactory5 = {
	0x7632e1f5u, 0xee65u, 0x4dcau, { 0x87u, 0xfdu, 0x84u, 0xcdu, 0x75u, 0xf8u, 0x83u, 0x8du }
};
static const GUID dx12p_IID_IDXGISwapChain3 = {
	0x94d99bdbu, 0xf1f8u, 0x4ab0u, { 0xb2u, 0x36u, 0x7du, 0xa0u, 0x17u, 0x0eu, 0xdau, 0xb1u }
};

static void dx12p_wake(void)
{
	if (P.open && P.window)
		CTIL_N(win_pump)();
}

static void release_swapchain_buffers(void)
{
	uint32_t i;
	for (i = 0; i < DX12P_SWAPCHAIN_BUFFERS; i++) {
		if (P.sc_buf[i]) {
			ID3D12Resource_Release(P.sc_buf[i]);
			P.sc_buf[i] = NULL;
		}
		P.sc_buf_fence[i] = 0;
	}
}

static int acquire_swapchain_buffers(void)
{
	uint32_t i;
	if (!P.swapchain || !P.sc_rtv_heap)
		return -1;
	for (i = 0; i < DX12P_SWAPCHAIN_BUFFERS; i++) {
		HRESULT hr = IDXGISwapChain3_GetBuffer(P.swapchain, i, &IID_ID3D12Resource, (void **)&P.sc_buf[i]);
		if (FAILED(hr) || !P.sc_buf[i]) {
			release_swapchain_buffers();
			return -1;
		}
		ID3D12Device_CreateRenderTargetView(P.dev, P.sc_buf[i], NULL,
						    heap_cpu_at(P.sc_rtv_heap, P.rtv_inc, i));
		P.sc_buf_fence[i] = 0;
	}
	return 0;
}

static void destroy_swapchain(void)
{
	if (P.sc_attached) {
		CTIL_N(win_dxgi_swapchain)(0, NULL);
		P.sc_attached = 0;
	}
	release_swapchain_buffers();
	if (P.sc_rtv_heap) {
		ID3D12DescriptorHeap_Release(P.sc_rtv_heap);
		P.sc_rtv_heap = NULL;
	}
	if (P.sc_waitable) {
		CloseHandle(P.sc_waitable);
		P.sc_waitable = NULL;
	}
	if (P.swapchain) {
		IDXGISwapChain3_Release(P.swapchain);
		P.swapchain = NULL;
	}
	P.sc_w = 0;
	P.sc_h = 0;
	P.sc_flags = 0;
	P.allow_tearing = 0;
}

static int create_swapchain(HWND hwnd, uint32_t w, uint32_t h)
{
	D3D12_DESCRIPTOR_HEAP_DESC hd;
	DXGI_SWAP_CHAIN_DESC1 scd;
	IDXGISwapChain1 *sc1 = NULL;
	IDXGIFactory5 *fac5 = NULL;
	BOOL tear_ok = FALSE;
	HRESULT hr;

	if (!hwnd || !P.factory || !P.queue || !P.dev)
		return -1;
	if (w == 0)
		w = 1;
	if (h == 0)
		h = 1;

	memset(&hd, 0, sizeof hd);
	hd.Type = D3D12_DESCRIPTOR_HEAP_TYPE_RTV;
	hd.NumDescriptors = DX12P_SWAPCHAIN_BUFFERS;
	hd.Flags = D3D12_DESCRIPTOR_HEAP_FLAG_NONE;
	if (FAILED(ID3D12Device_CreateDescriptorHeap(P.dev, &hd, &IID_ID3D12DescriptorHeap, (void **)&P.sc_rtv_heap)))
		return -1;

	P.allow_tearing = 0;
	if (DX12P_CAN(TEARING, ALLOW_TEARING) &&
	    SUCCEEDED(IDXGIFactory4_QueryInterface(P.factory, &dx12p_IID_IDXGIFactory5, (void **)&fac5)) && fac5) {
		if (SUCCEEDED(IDXGIFactory5_CheckFeatureSupport(fac5, DXGI_FEATURE_PRESENT_ALLOW_TEARING, &tear_ok,
								sizeof tear_ok)) &&
		    tear_ok)
			P.allow_tearing = 1;
		IDXGIFactory5_Release(fac5);
	}

	memset(&scd, 0, sizeof scd);
	scd.Width = w;
	scd.Height = h;
	scd.Format = DXGI_FORMAT_R8G8B8A8_UNORM;
	scd.SampleDesc.Count = 1;
	scd.BufferUsage = DXGI_USAGE_RENDER_TARGET_OUTPUT;
	scd.BufferCount = DX12P_SWAPCHAIN_BUFFERS;
	scd.Scaling = DXGI_SCALING_STRETCH;
	scd.SwapEffect = DXGI_SWAP_EFFECT_FLIP_DISCARD;
	scd.AlphaMode = DXGI_ALPHA_MODE_UNSPECIFIED;
	if (P.allow_tearing)
		scd.Flags |= DXGI_SWAP_CHAIN_FLAG_ALLOW_TEARING;
	if (DX12P_CAN(WAIT, WAITABLE))
		scd.Flags |= DXGI_SWAP_CHAIN_FLAG_FRAME_LATENCY_WAITABLE_OBJECT;

	hr = IDXGIFactory4_CreateSwapChainForHwnd(P.factory, (IUnknown *)P.queue, hwnd, &scd, NULL, NULL, &sc1);
	if (FAILED(hr) && (scd.Flags & DXGI_SWAP_CHAIN_FLAG_ALLOW_TEARING)) {
		P.allow_tearing = 0;
		scd.Flags &= ~(UINT)DXGI_SWAP_CHAIN_FLAG_ALLOW_TEARING;
		hr = IDXGIFactory4_CreateSwapChainForHwnd(P.factory, (IUnknown *)P.queue, hwnd, &scd, NULL, NULL, &sc1);
	}
	if (FAILED(hr) && (scd.Flags & DXGI_SWAP_CHAIN_FLAG_FRAME_LATENCY_WAITABLE_OBJECT)) {
		scd.Flags &= ~(UINT)DXGI_SWAP_CHAIN_FLAG_FRAME_LATENCY_WAITABLE_OBJECT;
		hr = IDXGIFactory4_CreateSwapChainForHwnd(P.factory, (IUnknown *)P.queue, hwnd, &scd, NULL, NULL, &sc1);
	}
	if (FAILED(hr) || !sc1) {
		fprintf(stderr, CTIL_NAME ": CreateSwapChainForHwnd failed (HRESULT 0x%08lX)\n", (unsigned long)hr);
		destroy_swapchain();
		return -1;
	}

	IDXGIFactory4_MakeWindowAssociation(P.factory, hwnd, DXGI_MWA_NO_ALT_ENTER);
	hr = IDXGISwapChain1_QueryInterface(sc1, &dx12p_IID_IDXGISwapChain3, (void **)&P.swapchain);
	IDXGISwapChain1_Release(sc1);
	if (FAILED(hr) || !P.swapchain) {
		fprintf(stderr, CTIL_NAME ": IDXGISwapChain3 QueryInterface failed (HRESULT 0x%08lX)\n",
			(unsigned long)hr);
		destroy_swapchain();
		return -1;
	}

	P.sc_w = w;
	P.sc_h = h;
	P.sc_fmt = scd.Format;
	P.sc_flags = scd.Flags;
	if (P.sc_flags & DXGI_SWAP_CHAIN_FLAG_FRAME_LATENCY_WAITABLE_OBJECT) {
		IDXGISwapChain3_SetMaximumFrameLatency(P.swapchain, 1u);
		P.sc_waitable = IDXGISwapChain3_GetFrameLatencyWaitableObject(P.swapchain);
	}
	if (acquire_swapchain_buffers() != 0) {
		destroy_swapchain();
		return -1;
	}
	if (DX12P_CAN(ANCHOR, FRAME_STATS) && CTIL_N(win_dxgi_swapchain)(0, P.swapchain) == 0)
		P.sc_attached = 1;
	return 0;
}

static int resize_swapchain(uint32_t w, uint32_t h, DXGI_FORMAT fmt)
{
	HRESULT hr;
	if (!P.swapchain || w == 0 || h == 0)
		return -1;
	if (P.recording)
		CTIL_N(host_dx12p_flush)();
	dx12p_drain_queue();
	release_swapchain_buffers();
	hr = IDXGISwapChain3_ResizeBuffers(P.swapchain, DX12P_SWAPCHAIN_BUFFERS, w, h, fmt, P.sc_flags);
	if (FAILED(hr)) {
		fprintf(stderr, CTIL_NAME ": IDXGISwapChain3::ResizeBuffers(%ux%u) failed (HRESULT 0x%08lX)\n", w, h,
			(unsigned long)hr);
		return -1;
	}
	P.sc_w = w;
	P.sc_h = h;
	P.sc_fmt = fmt;
	return acquire_swapchain_buffers();
}

static DXGI_FORMAT compatible_swapchain_format(DXGI_FORMAT fmt)
{
	if (fmt == DXGI_FORMAT_B8G8R8A8_UNORM || fmt == DXGI_FORMAT_B8G8R8A8_UNORM_SRGB)
		return DXGI_FORMAT_B8G8R8A8_UNORM;
	if (fmt == DXGI_FORMAT_R8G8B8A8_UNORM || fmt == DXGI_FORMAT_R8G8B8A8_UNORM_SRGB)
		return DXGI_FORMAT_R8G8B8A8_UNORM;
	return DXGI_FORMAT_UNKNOWN;
}
#endif


static uint64_t pso_lib_fnv1a(uint64_t h, const uint8_t *data, size_t n)
{
	size_t i;
	for (i = 0; i < n; i++)
		h = (h ^ (uint64_t)data[i]) * 0x100000001B3ull;
	return h;
}

static void pso_lib_put_u32(uint8_t *p, uint32_t v)
{
	p[0] = (uint8_t)(v & 0xFFu);
	p[1] = (uint8_t)((v >> 8) & 0xFFu);
	p[2] = (uint8_t)((v >> 16) & 0xFFu);
	p[3] = (uint8_t)((v >> 24) & 0xFFu);
}

static const GUID dx12p_IID_IDXGIDevice = {
	0x54ec77fau, 0x1377u, 0x44e6u, { 0x8cu, 0x32u, 0x88u, 0xfdu, 0x5fu, 0x44u, 0xc8u, 0x4cu }
};

/* deterministic 128-bit blobcache key for this adapter's ID3D12PipelineLibrary:
 * FNV-1a over domain tag "dx12-pso-v2", VendorId/DeviceId/SubSysId/Revision,
 * and the adapter's UMD driver version (from IDXGIAdapter::CheckInterfaceSupport). */
static void pso_lib_key(const DXGI_ADAPTER_DESC1 *desc, uint64_t umd_ver, uint64_t *lo, uint64_t *hi)
{
	static const uint8_t tag[11] = { 'd', 'x', '1', '2', '-', 'p', 's', 'o', '-', 'v', '2' };
	static const uint8_t tag_lo[2] = { 'l', 'o' };
	static const uint8_t tag_hi[2] = { 'h', 'i' };
	uint8_t buf[24];
	pso_lib_put_u32(buf + 0, (uint32_t)desc->VendorId);
	pso_lib_put_u32(buf + 4, (uint32_t)desc->DeviceId);
	pso_lib_put_u32(buf + 8, (uint32_t)desc->SubSysId);
	pso_lib_put_u32(buf + 12, (uint32_t)desc->Revision);
	pso_lib_put_u32(buf + 16, (uint32_t)(umd_ver & 0xFFFFFFFFull));
	pso_lib_put_u32(buf + 20, (uint32_t)(umd_ver >> 32));
	*lo = pso_lib_fnv1a(pso_lib_fnv1a(pso_lib_fnv1a(0xCBF29CE484222325ull, tag, sizeof tag),
					  tag_lo, sizeof tag_lo),
			    buf, sizeof buf);
	*hi = pso_lib_fnv1a(pso_lib_fnv1a(pso_lib_fnv1a(0x84222325CBF29CE4ull, tag, sizeof tag),
					  tag_hi, sizeof tag_hi),
			    buf, sizeof buf);
}

static void pso_lib_open(void)
{
	DXGI_ADAPTER_DESC1 desc;
	LARGE_INTEGER umd_ver;
	uint8_t *buf = NULL;
	uint32_t cap = P.limits.pso_bytes;
	int32_t got = 0;
	HRESULT hr;

	P.dev1 = NULL;
	P.pso_lib = NULL;
	P.pso_lib1 = NULL;
	P.pso_lib_buf = NULL;
	pso_save_init(&P.pso_lib_save, PSO_SAVE_DEFAULT_QUIET_NS);
	if (pso_save_str_is_disabled(CTIL_N(setting)("SHADER_CACHE")))
		pso_save_disable(&P.pso_lib_save);
	P.pso_lib_save_gen = 0;
	CTIL_N(dx12_pso_lib) = NULL;
	CTIL_N(dx12_pso_lib1) = NULL;
	pso_save_store_u32(&CTIL_N(dx12_pso_lib_dirty), 0u);

	if (!P.dev || !P.adapter)
		return;
	if (FAILED(IDXGIAdapter1_GetDesc1(P.adapter, &desc)))
		return;
	hr = ID3D12Device_QueryInterface(P.dev, &IID_ID3D12Device1, (void **)&P.dev1);
	if (FAILED(hr) || !P.dev1) {
		P.dev1 = NULL;
		return;
	}

	umd_ver.QuadPart = 0;
	if (FAILED(IDXGIAdapter1_CheckInterfaceSupport(P.adapter, &dx12p_IID_IDXGIDevice, &umd_ver)))
		umd_ver.QuadPart = 0;
	pso_lib_key(&desc, (uint64_t)umd_ver.QuadPart, &P.pso_lib_key_lo, &P.pso_lib_key_hi);
	while (cap >= (2u << 20)) {
		buf = (uint8_t *)malloc(cap);
		if (buf)
			break;
		cap >>= 1;
	}
	if (buf) {
		got = CTIL_N(host_blobcache_get)(P.pso_lib_key_lo, P.pso_lib_key_hi, buf, cap);
		if (got <= 0)
			got = 0;
	}

	hr = E_FAIL;
	if (got > 0) {
		hr = ID3D12Device1_CreatePipelineLibrary(
			P.dev1, buf, (SIZE_T)got, &IID_ID3D12PipelineLibrary, (void **)&P.pso_lib);
		if (SUCCEEDED(hr) && P.pso_lib) {
			P.pso_lib_buf = buf;
			buf = NULL;
		}
	}
	if (FAILED(hr) || !P.pso_lib) {
		P.pso_lib = NULL;
		hr = ID3D12Device1_CreatePipelineLibrary(
			P.dev1, NULL, 0, &IID_ID3D12PipelineLibrary, (void **)&P.pso_lib);
	}
	if (buf)
		free(buf);

	if (SUCCEEDED(hr) && P.pso_lib) {
		CTIL_N(dx12_pso_lib) = P.pso_lib;
		if (SUCCEEDED(ID3D12PipelineLibrary_QueryInterface(P.pso_lib, &IID_ID3D12PipelineLibrary1,
								   (void **)&P.pso_lib1)))
			CTIL_N(dx12_pso_lib1) = P.pso_lib1;
	} else {
		P.pso_lib = NULL;
		ID3D12Device1_Release(P.dev1);
		P.dev1 = NULL;
	}
}

/* serialize P.pso_lib back to host_blobcache_put.
 * Returns: 1 on success/empty, 0 on transient error, -1 on permanent
 * non-retryable outcome (cache disabled or blob exceeds cap). */
static int pso_lib_serialize_now(void)
{
	SIZE_T sz;
	uint8_t *buf;
	int status = 0;
	if (!P.pso_lib)
		return 1;
	if (pso_save_str_is_disabled(CTIL_N(setting)("SHADER_CACHE")))
		return -1;
	sz = ID3D12PipelineLibrary_GetSerializedSize(P.pso_lib);
	if (sz == 0)
		return 1;
	if (sz > P.limits.pso_bytes)
		return -1;
	buf = (uint8_t *)malloc(sz);
	if (!buf)
		return 0;
	if (SUCCEEDED(ID3D12PipelineLibrary_Serialize(P.pso_lib, buf, sz))) {
		if (CTIL_N(host_blobcache_put)(P.pso_lib_key_lo, P.pso_lib_key_hi,
					       buf, (uint32_t)sz) > 0)
			status = 1;
	}
	free(buf);
	return status;
}

static int pso_lib_save_job_fn(void *arg, uint64_t *out_handle)
{
	int status = pso_lib_serialize_now();
	(void)arg;
	pso_save_finish(&P.pso_lib_save, P.pso_lib_save_gen, status);
	if (out_handle)
		*out_handle = (uint64_t)(status > 0 ? 1 : 0);
	return 0;
}

static void pso_lib_maybe_persist(void)
{
	uint64_t now_ns;
	uint32_t started_gen = 0;
	uint32_t newly_dirty;
	if (!P.pso_lib || pso_save_is_disabled(&P.pso_lib_save))
		return;
	if (!async_pso_can_offload(&P.pso_q))
		return;
	if (!pso_save_load_u32(&CTIL_N(dx12_pso_lib_dirty)) && !pso_save_is_dirty(&P.pso_lib_save))
		return;
	now_ns = dx12p_now_ns();
	newly_dirty = pso_save_xchg_u32(&CTIL_N(dx12_pso_lib_dirty), 0u);
	if (newly_dirty)
		pso_save_note_n(&P.pso_lib_save, now_ns, newly_dirty);
	if (pso_save_ready(&P.pso_lib_save, now_ns) &&
	    pso_save_try_begin(&P.pso_lib_save, now_ns, async_pso_idle(&P.pso_q), &started_gen)) {
		struct async_pso_job job;
		memset(&job, 0, sizeof job);
		job.fn = pso_lib_save_job_fn;
		P.pso_lib_save_gen = started_gen;
		if (async_pso_enqueue(&P.pso_q, &job) == 0)
			pso_save_finish(&P.pso_lib_save, started_gen, 0);
	}
}

static void pso_lib_close(void)
{
	CTIL_N(dx12_pso_lib1) = NULL;
	CTIL_N(dx12_pso_lib) = NULL;
	if (P.pso_lib) {
		if (pso_save_load_u32(&CTIL_N(dx12_pso_lib_dirty)) || pso_save_needs_exit_flush(&P.pso_lib_save))
			(void)pso_lib_serialize_now();
		if (P.pso_lib1) { ID3D12PipelineLibrary1_Release(P.pso_lib1); P.pso_lib1 = NULL; }
		ID3D12PipelineLibrary_Release(P.pso_lib);
		P.pso_lib = NULL;
	}
	if (P.pso_lib_buf) { free(P.pso_lib_buf); P.pso_lib_buf = NULL; }
	pso_save_store_u32(&CTIL_N(dx12_pso_lib_dirty), 0u);
	if (P.dev1) { ID3D12Device1_Release(P.dev1); P.dev1 = NULL; }
}

static void probe_d24_wb_format(void)
{
	D3D12_HEAP_PROPERTIES hp;
	D3D12_RESOURCE_DESC rd;
	D3D12_CLEAR_VALUE cv;
	D3D12_DESCRIPTOR_HEAP_DESC hd;
	D3D12_DEPTH_STENCIL_VIEW_DESC dsv;
	D3D12_PLACED_SUBRESOURCE_FOOTPRINT fp;
	D3D12_RESOURCE_BARRIER b;
	D3D12_TEXTURE_COPY_LOCATION dst_loc, src_loc;
	D3D12_BOX box;
	D3D12_RANGE rr, empty_wr;
	ID3D12Resource *depth_res = NULL;
	ID3D12Resource *rb_buf = NULL;
	ID3D12DescriptorHeap *dsv_heap = NULL;
	ID3D12CommandList *lists[1];
	UINT num_rows = 0;
	UINT64 row_bytes = 0, total_bytes = 0;
	void *mapped = NULL;
	uint32_t word = 0;

	P.d24_wb_is_float = 0;
	if (!P.dev || !P.queue || !P.alloc[0] || !P.cl || !P.fence)
		return;

	memset(&hp, 0, sizeof hp);
	hp.Type = D3D12_HEAP_TYPE_DEFAULT;
	hp.CreationNodeMask = 1;
	hp.VisibleNodeMask = 1;
	memset(&rd, 0, sizeof rd);
	rd.Dimension = D3D12_RESOURCE_DIMENSION_TEXTURE2D;
	rd.Width = 1;
	rd.Height = 1;
	rd.DepthOrArraySize = 1;
	rd.MipLevels = 1;
	rd.Format = DXGI_FORMAT_R24G8_TYPELESS;
	rd.SampleDesc.Count = 1;
	rd.Layout = D3D12_TEXTURE_LAYOUT_UNKNOWN;
	rd.Flags = D3D12_RESOURCE_FLAG_ALLOW_DEPTH_STENCIL;
	memset(&cv, 0, sizeof cv);
	cv.Format = DXGI_FORMAT_D24_UNORM_S8_UINT;
	cv.DepthStencil.Depth = 1.0f;
	cv.DepthStencil.Stencil = 0;

	if (FAILED(ID3D12Device_CreateCommittedResource(P.dev, &hp, D3D12_HEAP_FLAG_NONE, &rd,
							D3D12_RESOURCE_STATE_DEPTH_WRITE, &cv,
							&IID_ID3D12Resource, (void **)&depth_res)) ||
	    !depth_res)
		goto cleanup;

	ID3D12Device_GetCopyableFootprints(P.dev, &rd, 0, 1, 0, &fp, &num_rows, &row_bytes, &total_bytes);
	if (total_bytes < sizeof(uint32_t))
		goto cleanup;

	if (create_committed_buf(total_bytes, D3D12_HEAP_TYPE_READBACK, D3D12_RESOURCE_STATE_COPY_DEST, &rb_buf) != 0 ||
	    !rb_buf)
		goto cleanup;

	memset(&hd, 0, sizeof hd);
	hd.Type = D3D12_DESCRIPTOR_HEAP_TYPE_DSV;
	hd.NumDescriptors = 1;
	hd.Flags = D3D12_DESCRIPTOR_HEAP_FLAG_NONE;
	if (FAILED(ID3D12Device_CreateDescriptorHeap(P.dev, &hd, &IID_ID3D12DescriptorHeap, (void **)&dsv_heap)) ||
	    !dsv_heap)
		goto cleanup;

	memset(&dsv, 0, sizeof dsv);
	dsv.Format = DXGI_FORMAT_D24_UNORM_S8_UINT;
	dsv.ViewDimension = D3D12_DSV_DIMENSION_TEXTURE2D;
	ID3D12Device_CreateDepthStencilView(P.dev, depth_res, &dsv,
					    ID3D12DescriptorHeap_GetCPUDescriptorHandleForHeapStart(dsv_heap));

	if (FAILED(ID3D12CommandAllocator_Reset(P.alloc[0])))
		goto cleanup;
	if (FAILED(ID3D12GraphicsCommandList_Reset(P.cl, P.alloc[0], NULL)))
		goto cleanup;

	ID3D12GraphicsCommandList_ClearDepthStencilView(
		P.cl, ID3D12DescriptorHeap_GetCPUDescriptorHandleForHeapStart(dsv_heap),
		D3D12_CLEAR_FLAG_DEPTH | D3D12_CLEAR_FLAG_STENCIL, 1.0f, 0, 0, NULL);

	memset(&b, 0, sizeof b);
	b.Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
	b.Flags = D3D12_RESOURCE_BARRIER_FLAG_NONE;
	b.Transition.pResource = depth_res;
	b.Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
	b.Transition.StateBefore = D3D12_RESOURCE_STATE_DEPTH_WRITE;
	b.Transition.StateAfter = D3D12_RESOURCE_STATE_COPY_SOURCE;
	ID3D12GraphicsCommandList_ResourceBarrier(P.cl, 1, &b);

	memset(&dst_loc, 0, sizeof dst_loc);
	dst_loc.pResource = rb_buf;
	dst_loc.Type = D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT;
	dst_loc.PlacedFootprint = fp;
	dst_loc.PlacedFootprint.Offset = 0;
	memset(&src_loc, 0, sizeof src_loc);
	src_loc.pResource = depth_res;
	src_loc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	src_loc.SubresourceIndex = 0;
	box.left = 0;
	box.top = 0;
	box.front = 0;
	box.right = 1;
	box.bottom = 1;
	box.back = 1;
	ID3D12GraphicsCommandList_CopyTextureRegion(P.cl, &dst_loc, 0, 0, 0, &src_loc, &box);
	if (FAILED(ID3D12GraphicsCommandList_Close(P.cl)))
		goto cleanup;

	lists[0] = (ID3D12CommandList *)P.cl;
	ID3D12CommandQueue_ExecuteCommandLists(P.queue, 1, lists);
	P.next_fence_val = gpu_timeline_next(&P.tl);
	if (SUCCEEDED(ID3D12CommandQueue_Signal(P.queue, P.fence, P.next_fence_val)))
		wait_fence_value(P.next_fence_val);

	rr.Begin = 0;
	rr.End = sizeof(uint32_t);
	empty_wr.Begin = 0;
	empty_wr.End = 0;
	if (SUCCEEDED(ID3D12Resource_Map(rb_buf, 0, &rr, &mapped)) && mapped) {
		memcpy(&word, mapped, sizeof word);
		P.d24_wb_is_float = dx12p_d24_probe_is_float(word);
		ID3D12Resource_Unmap(rb_buf, 0, &empty_wr);
	}

cleanup:
	if (rb_buf)
		ID3D12Resource_Release(rb_buf);
	if (dsv_heap)
		ID3D12DescriptorHeap_Release(dsv_heap);
	if (depth_res)
		ID3D12Resource_Release(depth_res);
}

int32_t CTIL_N(host_dx12p_open)(uint32_t width, uint32_t height, uint32_t mode)
{
	D3D12_COMMAND_QUEUE_DESC qd;
	D3D12_DESCRIPTOR_HEAP_DESC hd;
	HRESULT hr;
	uint32_t i;
	uint32_t kind = mode & 3u;
	int want_win = 0;
#if DX12P_WINDOW
	static int wake_hooked;
	void *hwnd = NULL;
#endif
	if (P.open)
		return 0;
	if (kind == 1) {
#if DX12P_WINDOW
		want_win = 1;
#else
		fprintf(stderr, "present: dx12 window mode requires win_raw (not available in this build)\n");
		return -2;
#endif
	} else if (kind == 0) {
#if DX12P_WINDOW
		if (CTIL_N(win_available)())
			want_win = 1;
#endif
	}
	memset(&P, 0, sizeof P);
	DX12P_STATE_SYNC();
	CTIL_N(dx12_guard_drops_reset)();
	P.width = width;
	P.height = height;
	P.fullscreen = (mode & 4u) != 0;
	P.up_want_local = (mode & 16u) != 0u;
	P.srv_root_slot = 2u;
	P.smp_root_slot = 3u;
	P.last_submit_slot = UINT32_MAX;

#if DX12P_WINDOW
	if (want_win) {
		if (CTIL_N(win_open)(0, width, height, P.fullscreen ? CTIL_WIN_OPEN_FULLSCREEN : 0) != 0)
			return -2;
		P.window = 1;
	}
#else
	(void)want_win;
#endif

	if (CTIL_N(dx12_enable_debug_layer)() != 0) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}

	if (CTIL_N(dx12_select_adapter)(&P.factory, &P.adapter, P.adapter_name, sizeof P.adapter_name) != 0) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}

	hr = D3D12CreateDevice((IUnknown *)P.adapter, D3D_FEATURE_LEVEL_12_0, &IID_ID3D12Device, (void **)&P.dev);
	if (FAILED(hr))
		hr = D3D12CreateDevice((IUnknown *)P.adapter, D3D_FEATURE_LEVEL_11_0, &IID_ID3D12Device,
				       (void **)&P.dev);
	if (FAILED(hr) || !P.dev) {
		fprintf(stderr, CTIL_NAME ": D3D12CreateDevice failed (HRESULT 0x%08lX)\n", (unsigned long)hr);
		CTIL_N(host_dx12p_close)();
		return -1;
	}
	CTIL_N(dx12_device) = P.dev;
	P.dev2 = NULL; CTIL_N(dx12_device2) = NULL;
	if (SUCCEEDED(ID3D12Device_QueryInterface(P.dev, &IID_ID3D12Device2, (void **)&P.dev2)))
		CTIL_N(dx12_device2) = P.dev2;
	CTIL_N(dx12_query_features)(P.dev);
	dx12p_query_limits();
	if (CTIL_N(dx12_attach_info_queue)(P.dev) != 0) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}
	pso_lib_open();
	fprintf(stderr, CTIL_NAME ": D3D12 adapter \"%s\" (debug layer: %s, UMA: %u, CC-UMA: %u)\n", P.adapter_name,
		CTIL_N(host_dx12_debug_active)() ? "active" : "off",
		(unsigned)DX12P_IS_UMA(),
		(unsigned)DX12P_IS_CC_UMA());

	memset(&qd, 0, sizeof qd);
	qd.Type = D3D12_COMMAND_LIST_TYPE_DIRECT;
	qd.Priority = D3D12_COMMAND_QUEUE_PRIORITY_NORMAL;
	hr = ID3D12Device_CreateCommandQueue(P.dev, &qd, &IID_ID3D12CommandQueue, (void **)&P.queue);
	if (FAILED(hr) || !P.queue) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}

	{
		int q_warned = 0;
		for (i = 0; i < DX12P_IN_FLIGHT; i++) {
			hr = ID3D12Device_CreateCommandAllocator(P.dev, D3D12_COMMAND_LIST_TYPE_DIRECT,
								 &IID_ID3D12CommandAllocator, (void **)&P.alloc[i]);
			if (FAILED(hr) || !P.alloc[i]) {
				CTIL_N(host_dx12p_close)();
				return -1;
			}
			hr = ID3D12Device_CreateCommandList(P.dev, 0, D3D12_COMMAND_LIST_TYPE_DIRECT, P.alloc[i], NULL,
							    &IID_ID3D12GraphicsCommandList, (void **)&P.cl_slot[i]);
			if (FAILED(hr) || !P.cl_slot[i]) {
				CTIL_N(host_dx12p_close)();
				return -1;
			}
			ID3D12GraphicsCommandList_Close(P.cl_slot[i]);
			{
				D3D12_QUERY_HEAP_DESC qhd;
				memset(&qhd, 0, sizeof qhd);
				qhd.Type = D3D12_QUERY_HEAP_TYPE_OCCLUSION;
				qhd.Count = DX12P_QUERY_CAP;
				qhd.NodeMask = 0;
				hr = ID3D12Device_CreateQueryHeap(P.dev, &qhd, &IID_ID3D12QueryHeap, (void **)&P.qheap[i]);
				if (SUCCEEDED(hr) && P.qheap[i]) {
					if (create_committed_buf((uint64_t)DX12P_QUERY_CAP * sizeof(uint64_t),
								 D3D12_HEAP_TYPE_READBACK, D3D12_RESOURCE_STATE_COPY_DEST,
								 &P.qrb[i]) != 0) {
						ID3D12QueryHeap_Release(P.qheap[i]);
						P.qheap[i] = NULL;
						if (!q_warned) {
							fprintf(stderr, "dx12: occlusion query readback allocation failed (slot %u); queries disabled\n", i);
							q_warned = 1;
						}
					}
				} else if (!q_warned) {
					fprintf(stderr, "dx12: CreateQueryHeap(OCCLUSION) failed (slot %u, hr=0x%08lx); queries disabled\n",
						i, (unsigned long)hr);
					q_warned = 1;
				}
			}
		}
	}
	P.cl = P.cl_slot[0];
	P.mesh_shader = 0;
	if (CTIL_N(dx12_features)()->mesh_shader_tier >= 10u && CTIL_N(dx12_features)()->pso_stream && P.dev2) {
		int all_cl6 = 1;
		for (i = 0; i < DX12P_IN_FLIGHT; i++) {
			if (FAILED(ID3D12GraphicsCommandList_QueryInterface(
				    P.cl_slot[i], &IID_ID3D12GraphicsCommandList6, (void **)&P.cl6[i])) ||
			    !P.cl6[i]) {
				all_cl6 = 0;
				break;
			}
		}
		if (all_cl6) {
			P.mesh_shader = 1;
		} else {
			for (i = 0; i < DX12P_IN_FLIGHT; i++)
				if (P.cl6[i]) {
					ID3D12GraphicsCommandList6_Release(P.cl6[i]);
					P.cl6[i] = NULL;
				}
		}
	}

	hr = ID3D12Device_CreateFence(P.dev, 0, D3D12_FENCE_FLAG_NONE, &IID_ID3D12Fence, (void **)&P.fence);
	if (FAILED(hr) || !P.fence) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}
	gpu_timeline_init(&P.tl);
	gpu_defer_init(&P.defer_ring);
	pbuf_pool_init(&P.pbuf_pool, PBUF_POOL_DEFAULT_BUDGET);
	P.fence_event = CreateEventA(NULL, FALSE, FALSE, NULL);
	if (!P.fence_event) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}
	/* Start off-thread command recorder when core:concplan and ASYNC_REC allow it (inline fallback otherwise). */
	(void)async_rec_start_ex(&P.rec_q, dx12p_rec_exec, NULL, 0u,
				 async_rec_mode_allows(mode, CTIL_N(setting)("ASYNC_REC")));
	CTIL_N(dx12_rec_q) = &P.rec_q;
	CTIL_N(dx12_rec_cl) = NULL;
	/* Start off-thread cold PSO compiler (stays synchronous/ordered in deterministic or concplan-inline mode). */
	{
		int pso_det = async_pso_mode_deterministic(mode, CTIL_N(setting)("ASYNC_PSO"));
		(void)async_pso_start(&P.pso_q, pso_det);
		CTIL_N(dx12_pso_q) = &P.pso_q;
	}
	/* Start off-thread timeline-gated COM retirement worker (inline fallback when disabled/deterministic/CTIL_ONE_THREAD). */
	{
		uint32_t retire_mode = mode;
		const char *retire_env = CTIL_N(setting)("ASYNC_RETIRE");
		if (retire_env && retire_env[0] == '0' && retire_env[1] == '\0')
			retire_mode |= ASYNC_SUBMIT_MODE_DISABLE;
		(void)async_retire_start(&P.retire_q, &P.tl, dx12p_defer_free_cb,
					 dx12p_retire_poll_cb, P.fence, retire_mode);
	}
	{
		D3D12_FEATURE_DATA_D3D12_OPTIONS opt;
		memset(&opt, 0, sizeof opt);
		P.heap_tier = D3D12_RESOURCE_HEAP_TIER_1;
		P.ps_stencil_ref = 0u;
		if (SUCCEEDED(ID3D12Device_CheckFeatureSupport(P.dev, D3D12_FEATURE_D3D12_OPTIONS, &opt, sizeof opt))) {
			P.heap_tier = (uint32_t)opt.ResourceHeapTier;
			P.ps_stencil_ref = opt.PSSpecifiedStencilRefSupported ? 1u : 0u;
		}
		gpu_slab_pool_init(&P.tex_slabs, GPU_SLAB_DEFAULT_SIZE, GPU_SLAB_MAX_ALLOC);
	}

	memset(&hd, 0, sizeof hd);
	hd.Type = D3D12_DESCRIPTOR_HEAP_TYPE_RTV;
	hd.NumDescriptors = P.limits.images;
	hd.Flags = D3D12_DESCRIPTOR_HEAP_FLAG_NONE;
	if (FAILED(ID3D12Device_CreateDescriptorHeap(P.dev, &hd, &IID_ID3D12DescriptorHeap, (void **)&P.rtv_heap))) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}
	hd.Type = D3D12_DESCRIPTOR_HEAP_TYPE_DSV;
	hd.NumDescriptors = P.limits.images;
	if (FAILED(ID3D12Device_CreateDescriptorHeap(P.dev, &hd, &IID_ID3D12DescriptorHeap, (void **)&P.dsv_heap))) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}
	hd.Type = D3D12_DESCRIPTOR_HEAP_TYPE_CBV_SRV_UAV;
	P.blit_srv_base = P.limits.images + P.limits.extra_srv + 16u + P.limits.extra_cbv +
			  DX12P_MAX_SO_UAV + DX12P_MAX_CS_UAV;
	P.stencil_srv_base = P.blit_srv_base + DX12P_IN_FLIGHT;
	hd.NumDescriptors = P.stencil_srv_base + P.limits.images;
	hd.Flags = D3D12_DESCRIPTOR_HEAP_FLAG_SHADER_VISIBLE;
	if (FAILED(ID3D12Device_CreateDescriptorHeap(P.dev, &hd, &IID_ID3D12DescriptorHeap, (void **)&P.srv_heap))) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}
	hd.Type = D3D12_DESCRIPTOR_HEAP_TYPE_SAMPLER;
	hd.NumDescriptors = P.limits.samplers;
	hd.Flags = D3D12_DESCRIPTOR_HEAP_FLAG_SHADER_VISIBLE;
	if (FAILED(ID3D12Device_CreateDescriptorHeap(P.dev, &hd, &IID_ID3D12DescriptorHeap, (void **)&P.sampler_heap))) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}
	hd.Type = D3D12_DESCRIPTOR_HEAP_TYPE_CBV_SRV_UAV;
	/* +0: null SRV, +1..+8: static u0..u7 buffer UAVs, +9: null Texture2D UAV */
	hd.NumDescriptors = P.limits.images + DX12P_MAX_SRV_VIEWS + 10u;
	hd.Flags = D3D12_DESCRIPTOR_HEAP_FLAG_NONE;
	if (FAILED(ID3D12Device_CreateDescriptorHeap(P.dev, &hd, &IID_ID3D12DescriptorHeap, (void **)&P.srv_cpu_heap))) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}
	hd.Type = D3D12_DESCRIPTOR_HEAP_TYPE_SAMPLER;
	hd.NumDescriptors = DX12P_MAX_SAMPLER_DEFS + 1u;
	hd.Flags = D3D12_DESCRIPTOR_HEAP_FLAG_NONE;
	if (FAILED(ID3D12Device_CreateDescriptorHeap(P.dev, &hd, &IID_ID3D12DescriptorHeap, (void **)&P.smp_cpu_heap))) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}

	P.rtv_inc = ID3D12Device_GetDescriptorHandleIncrementSize(P.dev, D3D12_DESCRIPTOR_HEAP_TYPE_RTV);
	P.dsv_inc = ID3D12Device_GetDescriptorHandleIncrementSize(P.dev, D3D12_DESCRIPTOR_HEAP_TYPE_DSV);
	P.srv_inc = ID3D12Device_GetDescriptorHandleIncrementSize(P.dev, D3D12_DESCRIPTOR_HEAP_TYPE_CBV_SRV_UAV);
	P.sampler_inc = ID3D12Device_GetDescriptorHandleIncrementSize(P.dev, D3D12_DESCRIPTOR_HEAP_TYPE_SAMPLER);

	{
		D3D12_SHADER_RESOURCE_VIEW_DESC ns;
		D3D12_SAMPLER_DESC nsmp;
		memset(&ns, 0, sizeof ns);
		ns.Format = DXGI_FORMAT_R8G8B8A8_UNORM;
		ns.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE2D;
		ns.Shader4ComponentMapping = D3D12_DEFAULT_SHADER_4_COMPONENT_MAPPING;
		ns.Texture2D.MipLevels = 1;
		ID3D12Device_CreateShaderResourceView(
			P.dev, NULL, &ns, heap_cpu_at(P.srv_cpu_heap, P.srv_inc, P.limits.images + DX12P_MAX_SRV_VIEWS));
		memset(&nsmp, 0, sizeof nsmp);
		nsmp.Filter = D3D12_FILTER_MIN_MAG_MIP_POINT;
		nsmp.AddressU = D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
		nsmp.AddressV = D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
		nsmp.AddressW = D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
		nsmp.MaxAnisotropy = 1;
		nsmp.ComparisonFunc = D3D12_COMPARISON_FUNC_NEVER;
		nsmp.MaxLOD = D3D12_FLOAT32_MAX;
		ID3D12Device_CreateSampler(
			P.dev, &nsmp, heap_cpu_at(P.smp_cpu_heap, P.sampler_inc, DX12P_MAX_SAMPLER_DEFS));
		{
			D3D12_UNORDERED_ACCESS_VIEW_DESC nuav;
			uint32_t u;
			memset(&nuav, 0, sizeof nuav);
			nuav.Format = DXGI_FORMAT_UNKNOWN;
			nuav.ViewDimension = D3D12_UAV_DIMENSION_BUFFER;
			nuav.Buffer.NumElements = 1;
			nuav.Buffer.StructureByteStride = 4u;
			nuav.Buffer.Flags = D3D12_BUFFER_UAV_FLAG_NONE;
			for (u = 0; u < 16u; u++) {
				ID3D12Device_CreateUnorderedAccessView(
					P.dev, NULL, NULL, &nuav,
					heap_cpu_at(P.srv_heap, P.srv_inc, P.limits.images + P.limits.extra_srv + u));
			}
			for (u = 0; u < 8u; u++) {
				ID3D12Device_CreateUnorderedAccessView(
					P.dev, NULL, NULL, &nuav,
					heap_cpu_at(P.srv_cpu_heap, P.srv_inc,
						    P.limits.images + DX12P_MAX_SRV_VIEWS + 1u + u));
			}
			memset(&nuav, 0, sizeof nuav);
			nuav.Format = DXGI_FORMAT_R32G32B32A32_FLOAT;
			nuav.ViewDimension = D3D12_UAV_DIMENSION_TEXTURE2D;
			ID3D12Device_CreateUnorderedAccessView(
				P.dev, NULL, NULL, &nuav,
				heap_cpu_at(P.srv_cpu_heap, P.srv_inc,
					    P.limits.images + DX12P_MAX_SRV_VIEWS + 9u));
		}
	}

	if (make_upload_ring() != 0) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}
	if (create_committed_buf(P.limits.tex_stage, D3D12_HEAP_TYPE_UPLOAD, D3D12_RESOURCE_STATE_GENERIC_READ,
				 &P.tex_stage_buf) != 0 ||
	    FAILED(ID3D12Resource_Map(P.tex_stage_buf, 0, NULL, (void **)&P.tex_stage_ptr))) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}
	P.wb_ptr = (uint8_t *)calloc(1, P.limits.writeback);
	if (!P.wb_ptr) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}
	P.wb_ptr_cap = P.limits.writeback;
	{
		D3D12_HEAP_PROPERTIES hp;
		D3D12_RESOURCE_DESC rd;
		D3D12_UNORDERED_ACCESS_VIEW_DESC uav;
		memset(&hp, 0, sizeof hp);
		hp.Type = D3D12_HEAP_TYPE_DEFAULT;
		memset(&rd, 0, sizeof rd);
		rd.Dimension = D3D12_RESOURCE_DIMENSION_BUFFER;
		rd.Width = P.limits.ssbo;
		rd.Height = 1;
		rd.DepthOrArraySize = 1;
		rd.MipLevels = 1;
		rd.Format = DXGI_FORMAT_UNKNOWN;
		rd.SampleDesc.Count = 1;
		rd.Layout = D3D12_TEXTURE_LAYOUT_ROW_MAJOR;
		rd.Flags = D3D12_RESOURCE_FLAG_ALLOW_UNORDERED_ACCESS;
		P.ssbo_state = D3D12_RESOURCE_STATE_COMMON;
		if (SUCCEEDED(ID3D12Device_CreateCommittedResource(
			    P.dev, &hp, D3D12_HEAP_FLAG_NONE, &rd, D3D12_RESOURCE_STATE_COMMON, NULL,
			    &IID_ID3D12Resource, (void **)&P.ssbo_buf)) && P.ssbo_buf) {
			memset(&uav, 0, sizeof uav);
			uav.Format = DXGI_FORMAT_UNKNOWN;
			uav.ViewDimension = D3D12_UAV_DIMENSION_BUFFER;
			uav.Buffer.FirstElement = 0;
			uav.Buffer.NumElements = P.limits.ssbo / 4u;
			uav.Buffer.StructureByteStride = 4u;
			uav.Buffer.Flags = D3D12_BUFFER_UAV_FLAG_NONE;
			ID3D12Device_CreateUnorderedAccessView(
				P.dev, P.ssbo_buf, NULL, &uav,
				heap_cpu_at(P.srv_heap, P.srv_inc, P.limits.images + P.limits.extra_srv + 1u));
			ID3D12Device_CreateUnorderedAccessView(
				P.dev, P.ssbo_buf, NULL, &uav,
				heap_cpu_at(P.srv_cpu_heap, P.srv_inc,
					    P.limits.images + DX12P_MAX_SRV_VIEWS + 2u));
		}
	}
	if (make_default_root_signature() != 0) {
		CTIL_N(host_dx12p_close)();
		return -1;
	}

#if DX12P_WINDOW
	if (P.window) {
		if (CTIL_N(win_dxgi_hwnd)(0, &hwnd) != 0 || !hwnd ||
		    create_swapchain((HWND)hwnd, width, height) != 0) {
			CTIL_N(host_dx12p_close)();
			return -2;
		}
		if (!wake_hooked && CTIL_N(host_frame_on)()) {
			wake_hooked = 1;
			CTIL_N(frame_on_wake)(dx12p_wake);
		}
	}
#endif

	probe_d24_wb_format();
	CTIL_N(dx12_poll_debug_messages)("open");
	P.open = 1;
	return 0;
}

void CTIL_N(host_dx12p_close)(void)
{
	uint32_t i;
	CTIL_N(dx12_pso_q) = NULL;
	async_pso_stop(&P.pso_q);
	CTIL_N(dx12_rec_cl) = NULL;
	CTIL_N(dx12_rec_q) = NULL;
	async_rec_stop(&P.rec_q);
	for (i = 0; i < DX12P_IN_FLIGHT; i++)
		P.slot_submit_seq[i] = 0;
	P.recording = 0;
	if (P.open || P.fence)
		dx12p_drain_queue();
#if DX12P_WINDOW
	destroy_swapchain();
	if (P.window) {
		CTIL_N(win_close)(0);
		P.window = 0;
	}
#endif
	for (i = 0; i < DX12P_IN_FLIGHT; i++) {
		drain_retire(i);
		free(P.retire[i]);
		P.retire[i] = NULL;
		P.capretire[i] = 0;
	}
	pbuf_pool_reset(&P.pbuf_pool, dx12p_pbuf_destroy_cb, NULL);
	async_retire_drain(&P.retire_q, 1);
	async_retire_stop(&P.retire_q);
	if (CTIL_N(setting)("DX12P_TIMELINE_STATS"))
		fprintf(stderr, "dx12p: timeline tickets=%llu waits=%llu wait_skips=%llu defer_reclaimed=%llu\n",
			(unsigned long long)P.tl.next_ticket, (unsigned long long)P.tl.waits,
			(unsigned long long)P.tl.wait_skips,
			(unsigned long long)(P.defer_ring.reclaimed_total + P.retire_q.retired));
	P.retire_q.ctx = NULL;
	P.retire_q.free_fn = NULL;
	P.retire_q.poll_fn = NULL;
	gpu_defer_destroy(&P.defer_ring, dx12p_defer_free_cb, NULL);
	drain_res_pool();
	for (i = 0; i < P.nimg; i++) {
		if (P.img[i].res) {
			ID3D12Resource_Release(P.img[i].res);
			P.img[i].res = NULL;
		}
		gpu_slab_free(&P.tex_slabs, &P.img[i].slab_block);
	}
	P.nimg = 0;
	gpu_slab_pool_destroy(&P.tex_slabs, dx12p_slab_free_heap_cb, NULL);
	if (P.root_sig) {
		ID3D12RootSignature_Release(P.root_sig);
		P.root_sig = NULL;
	}
	if (P.read_buf) {
		ID3D12Resource_Release(P.read_buf);
		P.read_buf = NULL;
	}
	free(P.read_host);
	P.read_host = NULL;
	P.read_host_cap = 0;
	if (P.wb_staging) {
		if (P.wb_mapped) {
			D3D12_RANGE empty_wr = { 0, 0 };
			ID3D12Resource_Unmap(P.wb_staging, 0, &empty_wr);
			P.wb_mapped = NULL;
		}
		P.wb_direct_ssbo = 0;
		ID3D12Resource_Release(P.wb_staging);
		P.wb_staging = NULL;
		P.wb_staging_cap = 0;
	}
	if (P.ssbo_buf) {
		ID3D12Resource_Release(P.ssbo_buf);
		P.ssbo_buf = NULL;
	}
	if (P.ssbo_scratch) {
		ID3D12Resource_Release(P.ssbo_scratch);
		P.ssbo_scratch = NULL;
		P.ssbo_scratch_cap = 0;
	}
	if (P.comp_copy_buf) {
		ID3D12Resource_Release(P.comp_copy_buf);
		P.comp_copy_buf = NULL;
		P.comp_copy_cap = 0;
	}
	P.comp_copy_state = D3D12_RESOURCE_STATE_COMMON;
	P.ssbo_scratch_state = D3D12_RESOURCE_STATE_COMMON;
	P.ssbo_state = D3D12_RESOURCE_STATE_COMMON;
	for (i = 0; i < P.ind_sig_n && i < 16u; i++) {
		if (P.ind_sigs[i].sig) {
			ID3D12CommandSignature_Release(P.ind_sigs[i].sig);
			P.ind_sigs[i].sig = NULL;
		}
	}
	P.ind_sig_n = 0;
	P.pred_active = 0u;
	if (P.qpred_buf) {
		ID3D12Resource_Release(P.qpred_buf);
		P.qpred_buf = NULL;
	}
	P.qpred_gpu_va = 0;
	P.qpred_state = D3D12_RESOURCE_STATE_COMMON;
	for (i = 0; i < DX12P_IN_FLIGHT; i++) {
		if (P.cs_cb_buf[i]) {
			ID3D12Resource_Release(P.cs_cb_buf[i]);
			P.cs_cb_buf[i] = NULL;
		}
		P.cs_cb_state[i] = D3D12_RESOURCE_STATE_COMMON;
		if (P.idxrepack_buf[i]) {
			ID3D12Resource_Release(P.idxrepack_buf[i]);
			P.idxrepack_buf[i] = NULL;
		}
		P.idxrepack_gpu_va[i] = 0ull;
		P.idxrepack_state[i] = D3D12_RESOURCE_STATE_COMMON;
		P.idxrepack_used[i] = 0u;
		if (P.qrb[i]) {
			ID3D12Resource_Release(P.qrb[i]);
			P.qrb[i] = NULL;
		}
		if (P.qheap[i]) {
			ID3D12QueryHeap_Release(P.qheap[i]);
			P.qheap[i] = NULL;
		}
		P.q_used[i] = 0u;
		P.q_base[i] = 0u;
		P.q_resolved[i] = 0u;
		P.q_slot_gen[i] = 0ull;
	}
	P.q_gen = 0ull;
	P.q_accum = 0ull;
	P.q_active = 0;
	P.q_mark_n = 0u;
	free(P.wb_ptr);
	P.wb_ptr = NULL;
	P.wb_ptr_cap = 0;
	for (i = 0; i < P.ndetile_psos; i++) {
		if (P.detile_psos[i]) {
			ID3D12PipelineState_Release(P.detile_psos[i]);
			P.detile_psos[i] = NULL;
		}
	}
	P.ndetile_psos = 0;
	if (P.detile_rs) {
		ID3D12RootSignature_Release(P.detile_rs);
		P.detile_rs = NULL;
	}
	for (i = 0; i < P.blit_pso_n; i++) {
		uint32_t f, v;
		for (f = 0; f < 2u; f++) {
			for (v = 0; v < 4u; v++) {
				if (P.blit_psos[i].pso[f][v]) {
					ID3D12PipelineState_Release(P.blit_psos[i].pso[f][v]);
					P.blit_psos[i].pso[f][v] = NULL;
				}
			}
		}
		P.blit_psos[i].fmt = DXGI_FORMAT_UNKNOWN;
	}
	P.blit_pso_n = 0;
	for (i = 0; i < P.blit_depth_pso_n; i++) {
		uint32_t v;
		for (v = 0; v < 4u; v++) {
			if (P.blit_depth_psos[i].pso[v]) {
				ID3D12PipelineState_Release(P.blit_depth_psos[i].pso[v]);
				P.blit_depth_psos[i].pso[v] = NULL;
			}
		}
		P.blit_depth_psos[i].fmt = DXGI_FORMAT_UNKNOWN;
	}
	P.blit_depth_pso_n = 0;
	for (i = 0; i < P.blit_ds_pso_n; i++) {
		if (P.blit_ds_psos[i].pso) {
			ID3D12PipelineState_Release(P.blit_ds_psos[i].pso);
			P.blit_ds_psos[i].pso = NULL;
		}
		P.blit_ds_psos[i].fmt = DXGI_FORMAT_UNKNOWN;
	}
	P.blit_ds_pso_n = 0;
	for (i = 0; i < P.blit_ds_fb_pso_n; i++) {
		uint32_t b;
		if (P.blit_ds_fb_psos[i].pso_dzero) {
			ID3D12PipelineState_Release(P.blit_ds_fb_psos[i].pso_dzero);
			P.blit_ds_fb_psos[i].pso_dzero = NULL;
		}
		for (b = 0; b < 8u; b++) {
			if (P.blit_ds_fb_psos[i].pso_bit[b]) {
				ID3D12PipelineState_Release(P.blit_ds_fb_psos[i].pso_bit[b]);
				P.blit_ds_fb_psos[i].pso_bit[b] = NULL;
			}
		}
		P.blit_ds_fb_psos[i].fmt = DXGI_FORMAT_UNKNOWN;
	}
	P.blit_ds_fb_pso_n = 0;
	for (i = 0; i < 4u; i++) {
		free(P.blit_vs[i]);
		P.blit_vs[i] = NULL;
		P.blit_vs_len[i] = 0;
	}
	free(P.blit_ps);
	P.blit_ps = NULL;
	P.blit_ps_len = 0;
	free(P.blit_depth_ps);
	P.blit_depth_ps = NULL;
	P.blit_depth_ps_len = 0;
	free(P.blit_ds_ps);
	P.blit_ds_ps = NULL;
	P.blit_ds_ps_len = 0;
	free(P.blit_stbit_ps);
	P.blit_stbit_ps = NULL;
	P.blit_stbit_ps_len = 0;
	if (P.blit_rs) {
		ID3D12RootSignature_Release(P.blit_rs);
		P.blit_rs = NULL;
	}
	if (P.blit_rs_point) {
		ID3D12RootSignature_Release(P.blit_rs_point);
		P.blit_rs_point = NULL;
	}
	if (P.blit_rs_ds) {
		ID3D12RootSignature_Release(P.blit_rs_ds);
		P.blit_rs_ds = NULL;
	}
	if (P.blit_rs_stbit) {
		ID3D12RootSignature_Release(P.blit_rs_stbit);
		P.blit_rs_stbit = NULL;
	}
	P.blit_srv_base = 0;
	P.stencil_srv_base = 0;
	P.ps_stencil_ref = 0u;
	if (P.texdec_buf) {
		ID3D12Resource_Release(P.texdec_buf);
		P.texdec_buf = NULL;
		P.texdec_gpu_va = 0;
		P.texdec_state = D3D12_RESOURCE_STATE_COMMON;
		P.texdec_pool_ready = 0;
		P.texdec_scratch_off = 0;
	}
	if (P.detile_buf) {
		ID3D12Resource_Release(P.detile_buf);
		P.detile_buf = NULL;
		P.detile_gpu_va = 0;
		P.detile_state = D3D12_RESOURCE_STATE_COMMON;
	}
	AcquireSRWLockExclusive(&dx12_nvdec_lock);
	if (P.nvdec_buf) {
		ID3D12Resource_Release(P.nvdec_buf);
		P.nvdec_buf = NULL;
		P.nvdec_state = D3D12_RESOURCE_STATE_COMMON;
	}
	memset(P.nvdec_slots, 0, sizeof P.nvdec_slots);
	P.nvdec_next = 0;
	ReleaseSRWLockExclusive(&dx12_nvdec_lock);
	if (P.tex_stage_buf) {
		ID3D12Resource_Unmap(P.tex_stage_buf, 0, NULL);
		ID3D12Resource_Release(P.tex_stage_buf);
		P.tex_stage_buf = NULL;
		P.tex_stage_ptr = NULL;
	}
	free(P.tex_cpu_buf);
	P.tex_cpu_buf = NULL;
	P.tex_cpu_cap = 0;
	P.tex_cpu_base = 0;
	P.tex_cpu_len = 0;
	if (P.upload_buf) {
		ID3D12Resource_Unmap(P.upload_buf, 0, NULL);
		ID3D12Resource_Release(P.upload_buf);
		P.upload_buf = NULL;
		P.upload_ptr = NULL;
	}
	for (i = 0; i < P.nshaders; i++) {
		free(P.shaders[i]);
		P.shaders[i] = NULL;
	}
	P.nshaders = 0;
	{
		uint32_t si;
		for (si = 0; si < PRESENT_SO_BUFS; si++)
			if (P.so_bufs[si].res) {
				ID3D12Resource_Release(P.so_bufs[si].res);
				P.so_bufs[si].res = NULL;
				P.so_bufs[si].gpu_va = 0;
				P.so_bufs[si].sz = 0;
				P.so_bufs[si].state = D3D12_RESOURCE_STATE_COMMON;
			}
		if (P.so_param_buf) {
			ID3D12Resource_Release(P.so_param_buf);
			P.so_param_buf = NULL;
		}
	}
	if (P.smp_cpu_heap) {
		ID3D12DescriptorHeap_Release(P.smp_cpu_heap);
		P.smp_cpu_heap = NULL;
	}
	if (P.srv_cpu_heap) {
		ID3D12DescriptorHeap_Release(P.srv_cpu_heap);
		P.srv_cpu_heap = NULL;
	}
	if (P.sampler_heap) {
		ID3D12DescriptorHeap_Release(P.sampler_heap);
		P.sampler_heap = NULL;
	}
	if (P.srv_heap) {
		ID3D12DescriptorHeap_Release(P.srv_heap);
		P.srv_heap = NULL;
	}
	if (P.dsv_heap) {
		ID3D12DescriptorHeap_Release(P.dsv_heap);
		P.dsv_heap = NULL;
	}
	if (P.rtv_heap) {
		ID3D12DescriptorHeap_Release(P.rtv_heap);
		P.rtv_heap = NULL;
	}
	if (P.fence_event) {
		CloseHandle(P.fence_event);
		P.fence_event = NULL;
	}
	if (P.fence) {
		ID3D12Fence_Release(P.fence);
		P.fence = NULL;
	}
	CTIL_N(dx12_guard_drops_report)();
	CTIL_N(dx12_reset_features)();
	P.cl = NULL;
	P.mesh_shader = 0;
	for (i = 0; i < DX12P_IN_FLIGHT; i++) {
		if (P.cl6[i]) {
			ID3D12GraphicsCommandList6_Release(P.cl6[i]);
			P.cl6[i] = NULL;
		}
		if (P.cl_slot[i]) {
			ID3D12GraphicsCommandList_Release(P.cl_slot[i]);
			P.cl_slot[i] = NULL;
		}
		if (P.alloc[i]) {
			ID3D12CommandAllocator_Release(P.alloc[i]);
			P.alloc[i] = NULL;
		}
	}
	if (P.queue) {
		ID3D12CommandQueue_Release(P.queue);
		P.queue = NULL;
	}
	pso_lib_close();
	CTIL_N(dx12_detach_info_queue)();
	CTIL_N(dx12_device2) = NULL;
	if (P.dev2) {
		ID3D12Device2_Release(P.dev2);
		P.dev2 = NULL;
	}
	if (P.dev) {
		ID3D12Device_Release(P.dev);
		P.dev = NULL;
	}
	CTIL_N(dx12_device) = NULL;
	if (P.adapter) {
		IDXGIAdapter1_Release(P.adapter);
		P.adapter = NULL;
	}
	if (P.factory) {
		IDXGIFactory4_Release(P.factory);
		P.factory = NULL;
	}
	P.last_shown_img = 0;
	P.read_stale = 0;
	P.up_local = 0;
	P.up_want_local = 0;
	P.open = 0;
}

uint64_t CTIL_N(host_dx12p_device)(void) { return (uint64_t)(uintptr_t)P.dev; }
uint64_t CTIL_N(host_dx12p_queue)(void) { return (uint64_t)(uintptr_t)P.queue; }
uint64_t CTIL_N(host_dx12p_root_signature)(void) { return (uint64_t)(uintptr_t)P.root_sig; }
uint64_t CTIL_N(host_dx12p_srv_heap)(void) { return (uint64_t)(uintptr_t)P.srv_heap; }
uint64_t CTIL_N(host_dx12p_sampler_heap)(void) { return (uint64_t)(uintptr_t)P.sampler_heap; }
uint64_t CTIL_N(host_dx12p_rtv_heap)(void) { return (uint64_t)(uintptr_t)P.rtv_heap; }
uint64_t CTIL_N(host_dx12p_dsv_heap)(void) { return (uint64_t)(uintptr_t)P.dsv_heap; }
const char *CTIL_N(host_dx12p_adapter_name)(void) { return P.adapter_name[0] ? P.adapter_name : "none"; }

int32_t CTIL_N(host_dx12p_debug_errors)(void)
{
	return CTIL_N(dx12_total_debug_errors)();
}

uint32_t CTIL_N(host_dx12p_guard_drops)(void)
{
	return CTIL_N(dx12_guard_drops_count)();
}

int32_t CTIL_N(host_dx12p_poll)(void)
{
#if DX12P_WINDOW
	if (P.window) {
		CTIL_N(win_pump)();
		return (CTIL_N(host_win_get)(0, CTIL_WIN_GET_FLAGS) & CTIL_WIN_CLOSE) != 0 ? 1 : 0;
	}
#endif
	return 0;
}

void CTIL_N(host_dx12p_title)(uint32_t c)
{
	if (c == 0) {
		P.title_buf[P.title_len] = '\0';
		P.title_len = 0;
	} else if (P.title_len + 1 < sizeof P.title_buf) {
		P.title_buf[P.title_len++] = (char)c;
	}
#if DX12P_WINDOW
	if (P.window)
		CTIL_N(host_win_title)(0, c);
#endif
}

void CTIL_N(host_dx12p_title_fact)(uint32_t which)
{
	const char *s = "?";
	if (which == 1)
		s = P.adapter_name[0] ? P.adapter_name : "no device";
	else if (which == 2)
#ifdef XSPE_HAVE_COMMIT_C
		s = xspe_commit_string();
#else
		s = "no commit";
#endif
	for (; *s; s++)
		CTIL_N(host_dx12p_title)((uint32_t)(unsigned char)*s);
}

void CTIL_N(host_dx12p_video_mode)(uint32_t width, uint32_t height)
{
	(void)width;
	(void)height;
}

uint32_t CTIL_N(host_dx12p_surface_size)(void)
{
#if DX12P_WINDOW
	if (P.window && P.sc_w > 0 && P.sc_h > 0)
		return (P.sc_w & 0xFFFFu) | ((P.sc_h & 0xFFFFu) << 16);
#endif
	return (P.width & 0xFFFFu) | ((P.height & 0xFFFFu) << 16);
}

void CTIL_N(host_dx12p_show_rect)(uint32_t x, uint32_t y, uint32_t w, uint32_t h)
{
	P.rect_x = x;
	P.rect_y = y;
	P.rect_w = w;
	P.rect_h = h;
#if DX12P_WINDOW
	CTIL_N(win_picture)(x, y, w, h);
#endif
}

/* ---- Images & textures ------------------------------------------------------------------------- */

static uint32_t alloc_image_slot(void)
{
	uint32_t i;
	for (i = 0; i < P.nimg; i++)
		if (!P.img[i].res)
			return i;
	if (P.nimg >= P.limits.images)
		return P.limits.images;
	return P.nimg++;
}

static DXGI_FORMAT srv_format_for_depth(DXGI_FORMAT fmt)
{
	switch (fmt) {
	case DXGI_FORMAT_D16_UNORM:
		return DXGI_FORMAT_R16_UNORM;
	case DXGI_FORMAT_D32_FLOAT:
		return DXGI_FORMAT_R32_FLOAT;
	case DXGI_FORMAT_D24_UNORM_S8_UINT:
		return DXGI_FORMAT_R24_UNORM_X8_TYPELESS;
	case DXGI_FORMAT_D32_FLOAT_S8X24_UINT:
		return DXGI_FORMAT_R32_FLOAT_X8X24_TYPELESS;
	default:
		return fmt;
	}
}

static DXGI_FORMAT srv_format_for_stencil(DXGI_FORMAT fmt)
{
	switch (fmt) {
	case DXGI_FORMAT_D24_UNORM_S8_UINT:
		return DXGI_FORMAT_X24_TYPELESS_G8_UINT;
	case DXGI_FORMAT_D32_FLOAT_S8X24_UINT:
		return DXGI_FORMAT_X32_TYPELESS_G8X24_UINT;
	default:
		return DXGI_FORMAT_UNKNOWN;
	}
}

static void dx12p_target_reset(struct dx12p_target *t)
{
	uint32_t next_gen = t->gen + 1u;
	memset(t, 0, sizeof *t);
	t->gen = next_gen ? next_gen : 1u;
}

static uint64_t dx12p_srv_key(uint32_t sv)
{
	if (sv == 0u)
		return 0ull;
	if (sv <= P.limits.images) {
		if (!P.img[sv - 1u].res)
			return 0ull;
		return ((uint64_t)P.img[sv - 1u].gen << 32) | (uint64_t)sv;
	}
	if (sv <= P.limits.images + DX12P_MAX_SRV_VIEWS) {
		uint32_t idx = sv - 1u - P.limits.images;
		uint32_t img, g;
		if (!P.srv_view_used[idx])
			return 0ull;
		img = P.srv_view_img[idx];
		g = P.srv_gen[idx];
		if (img >= 1u && img <= P.limits.images) {
			if (!P.img[img - 1u].res)
				return 0ull;
			g ^= P.img[img - 1u].gen * 2654435761u;
		}
		return ((uint64_t)g << 32) | (uint64_t)sv;
	}
	return 0ull;
}

static uint64_t dx12p_smp_key(uint32_t sp)
{
	if (sp == 0u || sp > DX12P_MAX_SAMPLER_DEFS || !P.smp_def_used[sp - 1u])
		return 0ull;
	return ((uint64_t)P.smp_gen[sp - 1u] << 32) | (uint64_t)sp;
}

static uint32_t dx12p_hi_unit(uint32_t mask)
{
	if (!mask)
		return 0u;
#if defined(__GNUC__) || defined(__clang__)
	return 32u - (uint32_t)__builtin_clz(mask);
#elif defined(_MSC_VER)
	{
		unsigned long idx = 0;
		_BitScanReverse(&idx, mask);
		return (uint32_t)idx + 1u;
	}
#else
	{
		uint32_t n = 0u;
		while (mask) {
			mask >>= 1;
			n++;
		}
		return n;
	}
#endif
}

static int dx12p_uav_ok(DXGI_FORMAT fmt)
{
	switch (fmt) {
	case DXGI_FORMAT_R32G32B32A32_FLOAT:
	case DXGI_FORMAT_R16G16B16A16_FLOAT:
	case DXGI_FORMAT_R32_FLOAT:
	case DXGI_FORMAT_R8G8B8A8_UNORM:
	case DXGI_FORMAT_R8G8B8A8_UNORM_SRGB:
	case DXGI_FORMAT_R8G8B8A8_SNORM:
	case DXGI_FORMAT_R32_UINT:
	case DXGI_FORMAT_R32_SINT:
	case DXGI_FORMAT_R32G32B32A32_UINT:
	case DXGI_FORMAT_R32G32B32A32_SINT:
	case DXGI_FORMAT_R16G16B16A16_UINT:
	case DXGI_FORMAT_R8G8B8A8_UINT:
	case DXGI_FORMAT_R11G11B10_FLOAT:
	case DXGI_FORMAT_R10G10B10A2_UNORM:
	case DXGI_FORMAT_R10G10B10A2_UINT:
	case DXGI_FORMAT_R16G16B16A16_UNORM:
	case DXGI_FORMAT_R16G16B16A16_SNORM:
	case DXGI_FORMAT_R16G16B16A16_SINT:
	case DXGI_FORMAT_R32G32_FLOAT:
	case DXGI_FORMAT_R32G32_UINT:
	case DXGI_FORMAT_R32G32_SINT:
	case DXGI_FORMAT_R16G16_FLOAT:
	case DXGI_FORMAT_R16G16_UNORM:
	case DXGI_FORMAT_R16G16_SNORM:
	case DXGI_FORMAT_R16G16_UINT:
	case DXGI_FORMAT_R16G16_SINT:
	case DXGI_FORMAT_R16_FLOAT:
	case DXGI_FORMAT_R16_UNORM:
	case DXGI_FORMAT_R16_SNORM:
	case DXGI_FORMAT_R16_UINT:
	case DXGI_FORMAT_R16_SINT:
	case DXGI_FORMAT_R8G8_UNORM:
	case DXGI_FORMAT_R8G8_SNORM:
	case DXGI_FORMAT_R8G8_UINT:
	case DXGI_FORMAT_R8G8_SINT:
	case DXGI_FORMAT_R8_UNORM:
	case DXGI_FORMAT_R8_SNORM:
	case DXGI_FORMAT_R8_UINT:
	case DXGI_FORMAT_R8_SINT:
	case DXGI_FORMAT_R8G8B8A8_SINT:
	case DXGI_FORMAT_B8G8R8A8_UNORM:
	case DXGI_FORMAT_B8G8R8A8_UNORM_SRGB:
		return 1;
	default:
		return 0;
	}
}

static DXGI_FORMAT dx12p_uav_format(DXGI_FORMAT fmt)
{
	if (fmt == DXGI_FORMAT_R8G8B8A8_UNORM_SRGB)
		return DXGI_FORMAT_R8G8B8A8_UNORM;
	if (fmt == DXGI_FORMAT_B8G8R8A8_UNORM_SRGB)
		return DXGI_FORMAT_B8G8R8A8_UNORM;
	return fmt;
}

static DXGI_FORMAT dx12p_uav_res_format(DXGI_FORMAT fmt)
{
	if (fmt == DXGI_FORMAT_R8G8B8A8_UNORM_SRGB)
		return DXGI_FORMAT_R8G8B8A8_TYPELESS;
	if (fmt == DXGI_FORMAT_B8G8R8A8_UNORM_SRGB)
		return DXGI_FORMAT_B8G8R8A8_TYPELESS;
	return fmt;
}

static uint32_t dx12p_register_image_slot(uint32_t idx, ID3D12Resource *res, uint32_t width, uint32_t height,
	DXGI_FORMAT fmt, D3D12_RESOURCE_STATES init_state, int depth)
{
	struct dx12p_target *t = &P.img[idx];
	dx12p_target_reset(t);
	t->res = res;
	t->w = width;
	t->h = height;
	t->d = 1;
	t->layers = 1;
	t->levels = 1;
	t->fmt = fmt;
	t->state = init_state;
	t->is_depth = depth;

	if (depth) {
		D3D12_DEPTH_STENCIL_VIEW_DESC dsv = { .Format = fmt, .ViewDimension = D3D12_DSV_DIMENSION_TEXTURE2D };
		D3D12_SHADER_RESOURCE_VIEW_DESC srv = { .Format = srv_format_for_depth(fmt), .ViewDimension = D3D12_SRV_DIMENSION_TEXTURE2D,
			.Shader4ComponentMapping = D3D12_DEFAULT_SHADER_4_COMPONENT_MAPPING, .Texture2D = { .MipLevels = 1 } };
		ID3D12Device_CreateDepthStencilView(P.dev, res, &dsv, heap_cpu_at(P.dsv_heap, P.dsv_inc, idx));
		ID3D12Device_CreateShaderResourceView(P.dev, res, &srv, heap_cpu_at(P.srv_heap, P.srv_inc, idx));
		ID3D12Device_CreateShaderResourceView(P.dev, res, &srv, heap_cpu_at(P.srv_cpu_heap, P.srv_inc, idx));
		t->has_dsv = 1; t->has_srv = 1;
		{
			DXGI_FORMAT st_fmt = srv_format_for_stencil(fmt);
			if (st_fmt != DXGI_FORMAT_UNKNOWN) {
				D3D12_SHADER_RESOURCE_VIEW_DESC st_srv;
				memset(&st_srv, 0, sizeof st_srv);
				st_srv.Format = st_fmt;
				st_srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE2D;
				st_srv.Shader4ComponentMapping = D3D12_DEFAULT_SHADER_4_COMPONENT_MAPPING;
				st_srv.Texture2D.MipLevels = 1;
				st_srv.Texture2D.PlaneSlice = 1u;
				ID3D12Device_CreateShaderResourceView(
					P.dev, res, &st_srv,
					heap_cpu_at(P.srv_heap, P.srv_inc, P.stencil_srv_base + idx));
				t->has_stencil_srv = 1;
			}
		}
	} else {
		D3D12_RESOURCE_DESC rd = ID3D12Resource_GetDesc(res);
		D3D12_RENDER_TARGET_VIEW_DESC rtv = { .Format = fmt };
		D3D12_SHADER_RESOURCE_VIEW_DESC srv = { .Format = fmt, .Shader4ComponentMapping = D3D12_DEFAULT_SHADER_4_COMPONENT_MAPPING };
		UINT mips = rd.MipLevels ? rd.MipLevels : 1u, arr = rd.DepthOrArraySize;
		if (rd.Dimension == D3D12_RESOURCE_DIMENSION_TEXTURE3D) {
			rtv.ViewDimension = D3D12_RTV_DIMENSION_TEXTURE3D; rtv.Texture3D.WSize = (UINT)-1;
			srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE3D; srv.Texture3D.MipLevels = mips;
		} else if (rd.SampleDesc.Count > 1u) {
			rtv.ViewDimension = arr > 1u ? D3D12_RTV_DIMENSION_TEXTURE2DMSARRAY : D3D12_RTV_DIMENSION_TEXTURE2DMS;
			srv.ViewDimension = arr > 1u ? D3D12_SRV_DIMENSION_TEXTURE2DMSARRAY : D3D12_SRV_DIMENSION_TEXTURE2DMS;
			if (arr > 1u) { rtv.Texture2DMSArray.ArraySize = arr; srv.Texture2DMSArray.ArraySize = arr; }
		} else if (arr > 1u) {
			rtv.ViewDimension = D3D12_RTV_DIMENSION_TEXTURE2DARRAY; rtv.Texture2DArray.ArraySize = arr;
			srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE2DARRAY; srv.Texture2DArray.MipLevels = mips; srv.Texture2DArray.ArraySize = arr;
		} else {
			rtv.ViewDimension = D3D12_RTV_DIMENSION_TEXTURE2D;
			srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE2D; srv.Texture2D.MipLevels = mips;
		}
		ID3D12Device_CreateRenderTargetView(P.dev, res, &rtv, heap_cpu_at(P.rtv_heap, P.rtv_inc, idx));
		ID3D12Device_CreateShaderResourceView(P.dev, res, &srv, heap_cpu_at(P.srv_heap, P.srv_inc, idx));
		ID3D12Device_CreateShaderResourceView(P.dev, res, &srv, heap_cpu_at(P.srv_cpu_heap, P.srv_inc, idx));
		t->has_rtv = 1; t->has_srv = 1;
	}
	CTIL_N(dx12_poll_debug_messages)("host_dx12p_image_views");
	return idx + 1u;
}

static uint32_t dx12p_image_create_ex(uint32_t width, uint32_t height, uint32_t format,
	const Dx12ClearValue *clear_val, int shared)
{
	D3D12_HEAP_PROPERTIES hp;
	D3D12_RESOURCE_DESC rd;
	D3D12_CLEAR_VALUE cv;
	D3D12_RESOURCE_STATES init_state;
	D3D12_HEAP_FLAGS heap_flags;
	DXGI_FORMAT fmt = (DXGI_FORMAT)format;
	ID3D12Resource *res = NULL;
	uint32_t idx;
	int depth;
	HRESULT hr;

	if (!P.open || !P.dev || width == 0 || height == 0 || fmt == DXGI_FORMAT_UNKNOWN)
		return 0;
	idx = alloc_image_slot();
	if (idx >= P.limits.images)
		return 0;
	depth = is_depth_format(fmt);
	heap_flags = shared ? D3D12_HEAP_FLAG_SHARED : D3D12_HEAP_FLAG_NONE;
	init_state = shared ? D3D12_RESOURCE_STATE_COMMON
			    : (depth ? D3D12_RESOURCE_STATE_DEPTH_WRITE : D3D12_RESOURCE_STATE_RENDER_TARGET);

	/* Recycle a completed render target of matching shape/format from P.res_pool before hitting WDDM. */
	struct gpu_slab_block slab_block;
	uint8_t recycled_discard = 0u;
	memset(&slab_block, 0, sizeof slab_block);
	if (!shared) {
		uint32_t pi;
		CTIL_N(dx12_cmd_lock)();
		for (pi = 0; pi < P.res_pool_n; pi++) {
			struct dx12p_pool_entry *pe = &P.res_pool[pi];
			if (pe->res && pe->flags == 0u && pe->w == width && pe->h == height &&
			    pe->d == 1u && pe->layers == 1u && pe->levels == 1u &&
			    pe->fmt == fmt && pe->is_depth == (uint8_t)depth) {
				res = pe->res;
				init_state = pe->state;
				slab_block = pe->slab_block;
				recycled_discard = pe->needs_discard;
				P.res_pool_bytes = (P.res_pool_bytes >= pe->bytes) ? (P.res_pool_bytes - pe->bytes) : 0u;
				P.res_pool_n--;
				if (pi < P.res_pool_n)
					P.res_pool[pi] = P.res_pool[P.res_pool_n];
				memset(&P.res_pool[P.res_pool_n], 0, sizeof P.res_pool[0]);
				break;
			}
		}
		CTIL_N(dx12_cmd_unlock)();
		if (res) {
			uint32_t h = dx12p_register_image_slot(idx, res, width, height, fmt, init_state, depth);
			if (h) {
				P.img[idx].slab_block = slab_block;
				P.img[idx].needs_discard = recycled_discard;
				if (!depth && dx12p_uav_ok(fmt))
					P.img[idx].has_uav = 1;
			}
			return h;
		}
	}

	memset(&hp, 0, sizeof hp);
	hp.Type = D3D12_HEAP_TYPE_DEFAULT;
	hp.CreationNodeMask = 1;
	hp.VisibleNodeMask = 1;
	memset(&rd, 0, sizeof rd);
	rd.Dimension = D3D12_RESOURCE_DIMENSION_TEXTURE2D;
	rd.Width = width;
	rd.Height = height;
	rd.DepthOrArraySize = 1;
	rd.MipLevels = 1;
	rd.Format = depth ? depth_typeless_format(fmt)
			  : (!shared && fmt == DXGI_FORMAT_B8G8R8A8_UNORM_SRGB ? DXGI_FORMAT_B8G8R8A8_TYPELESS
			  : (!shared && dx12p_uav_ok(fmt) ? dx12p_uav_res_format(fmt) : fmt));
	rd.SampleDesc.Count = 1;
	rd.Layout = D3D12_TEXTURE_LAYOUT_UNKNOWN;
	rd.Flags = depth ? D3D12_RESOURCE_FLAG_ALLOW_DEPTH_STENCIL
			 : (D3D12_RESOURCE_FLAG_ALLOW_RENDER_TARGET |
			    ((!shared && dx12p_uav_ok(fmt)) ? D3D12_RESOURCE_FLAG_ALLOW_UNORDERED_ACCESS : D3D12_RESOURCE_FLAG_NONE) |
			    (shared ? D3D12_RESOURCE_FLAG_ALLOW_SIMULTANEOUS_ACCESS : D3D12_RESOURCE_FLAG_NONE));

	/* Always provide pOptimizedClearValue to preserve hardware fast-clear (DCC/Z-compression). */
	memset(&cv, 0, sizeof cv);
	cv.Format = fmt;
	if (depth) {
		cv.DepthStencil.Depth = clear_val ? clear_val->depth : 1.0f;
		cv.DepthStencil.Stencil = clear_val ? clear_val->stencil : 0;
	} else if (clear_val) {
		memcpy(cv.Color, clear_val->color, sizeof cv.Color);
	} else {
		cv.Color[0] = 0.0f;
		cv.Color[1] = 0.0f;
		cv.Color[2] = 0.0f;
		cv.Color[3] = 1.0f;
	}

	if (shared) {
		hr = ID3D12Device_CreateCommittedResource(P.dev, &hp, heap_flags, &rd, init_state, &cv,
							  &IID_ID3D12Resource, (void **)&res);
		if ((FAILED(hr) || !res) && drain_res_pool() > 0u) {
			res = NULL;
			hr = ID3D12Device_CreateCommittedResource(P.dev, &hp, heap_flags, &rd, init_state, &cv,
								  &IID_ID3D12Resource, (void **)&res);
		}
	} else {
		hr = dx12p_create_placed_or_committed_tex(
			&rd, init_state,
			depth ? D3D12_BARRIER_LAYOUT_DEPTH_STENCIL_WRITE : D3D12_BARRIER_LAYOUT_RENDER_TARGET,
			&cv, 1, &init_state, &res, &slab_block);
	}
	CTIL_N(dx12_poll_debug_messages)(shared ? "host_dx12p_image_shared" : "host_dx12p_image");
	if (FAILED(hr) || !res)
		return 0;
	{
		uint32_t h = dx12p_register_image_slot(idx, res, width, height, fmt, init_state, depth);
		if (h) {
			P.img[idx].slab_block = slab_block;
			if (slab_block.active)
				P.img[idx].needs_discard = 1u;
			if (shared)
				P.img[idx].flags |= DX12P_FLAG_NO_POOL;
			else if (!depth && dx12p_uav_ok(fmt))
				P.img[idx].has_uav = 1;
		}
		return h;
	}
}

uint32_t CTIL_N(host_dx12p_image_clear)(uint32_t width, uint32_t height, uint32_t format,
	const Dx12ClearValue *clear_val)
{
	return dx12p_image_create_ex(width, height, format, clear_val, 0);
}

uint32_t CTIL_N(host_dx12p_image)(uint32_t width, uint32_t height, uint32_t format)
{
	return CTIL_N(host_dx12p_image_clear)(width, height, format, NULL);
}

uint32_t CTIL_N(host_dx12p_image_shared)(uint32_t width, uint32_t height, uint32_t format)
{
	return dx12p_image_create_ex(width, height, format, NULL, 1);
}

uint64_t CTIL_N(host_dx12p_image_export_handle)(uint32_t image)
{
	if (!P.open || !P.dev || image == 0 || image > P.nimg || !P.img[image - 1u].res)
		return 0;
	return CTIL_N(host_dx12_create_shared_handle)(
		(uint64_t)(uintptr_t)P.dev, (uint64_t)(uintptr_t)P.img[image - 1u].res, 0u);
}

uint32_t CTIL_N(host_dx12p_image_import_handle)(uint64_t nt_handle, uint32_t width, uint32_t height, uint32_t format)
{
	DXGI_FORMAT fmt = (DXGI_FORMAT)format;
	ID3D12Resource *res;
	uint32_t idx;
	int depth;
	if (!P.open || !P.dev || !nt_handle || width == 0 || height == 0 || fmt == DXGI_FORMAT_UNKNOWN)
		return 0;
	idx = alloc_image_slot();
	if (idx >= P.limits.images)
		return 0;
	res = (ID3D12Resource *)(uintptr_t)CTIL_N(host_dx12_open_shared_handle)(
		(uint64_t)(uintptr_t)P.dev, nt_handle, DX12_SHARED_KIND_RESOURCE);
	if (!res)
		return 0;
	depth = is_depth_format(fmt);
	{
		uint32_t h = dx12p_register_image_slot(idx, res, width, height, fmt, D3D12_RESOURCE_STATE_COMMON, depth);
		if (h)
			P.img[idx].flags |= DX12P_FLAG_NO_POOL;
		return h;
	}
}

int32_t CTIL_N(host_dx12p_close_handle)(uint64_t nt_handle)
{
	return CTIL_N(host_dx12_close_shared_handle)(nt_handle);
}

static int is_stencil_srv_format(DXGI_FORMAT fmt)
{
	return fmt == DXGI_FORMAT_X24_TYPELESS_G8_UINT || fmt == DXGI_FORMAT_X32_TYPELESS_G8X24_UINT;
}

static uint32_t depth_copy_bytes(DXGI_FORMAT fmt, uint32_t aspect)
{
	if (aspect)
		return 1u;
	if (fmt == DXGI_FORMAT_D16_UNORM)
		return 2u;
	return 4u;
}

static int dx12p_texture_desc_valid(uint32_t width, uint32_t height, uint32_t depth, uint32_t layers,
	uint32_t levels, int is_3d, int is_cube, int is_depth, DXGI_FORMAT res_fmt)
{
	uint32_t eff_depth = is_3d ? (depth ? depth : 1u) : 1u;
	uint32_t eff_layers = is_3d ? 1u : (layers ? layers : 1u);
	uint32_t eff_levels = levels ? levels : 1u;
	uint32_t max_dim = width > height ? width : height;
	uint32_t max_levels = 1u;
	uint32_t m;

	if (width == 0 || height == 0 || res_fmt == DXGI_FORMAT_UNKNOWN)
		return 0;
	if (is_depth && is_3d)
		return 0;
	if (is_3d) {
		if (width > 2048u || height > 2048u || eff_depth > 2048u)
			return 0;
		if (eff_depth > max_dim)
			max_dim = eff_depth;
	} else {
		if (width > 16384u || height > 16384u || eff_layers > 2048u)
			return 0;
		if (is_cube && (width != height || eff_layers != 6u))
			return 0;
	}
	for (m = max_dim; m > 1u; m >>= 1)
		max_levels++;
	if (eff_levels > max_levels || eff_levels > 15u)
		return 0;
	return 1;
}

uint32_t CTIL_N(host_dx12p_texture)(uint32_t width, uint32_t height, uint32_t depth, uint32_t layers, uint32_t levels,
	uint32_t format, uint32_t flags)
{
	D3D12_HEAP_PROPERTIES hp;
	D3D12_RESOURCE_DESC rd;
	D3D12_SHADER_RESOURCE_VIEW_DESC srv;
	DXGI_FORMAT fmt = (DXGI_FORMAT)format;
	int is_depth = is_depth_format(fmt);
	DXGI_FORMAT res_fmt = is_depth ? depth_typeless_format(fmt) : fmt;
	DXGI_FORMAT srv_fmt = srv_format_for_depth(fmt);
	ID3D12Resource *res = NULL;
	struct dx12p_target *t;
	uint32_t idx;
	int is_3d = (flags & 2u) != 0 || depth > 1u;
	int is_cube = !is_3d && (flags & 4u) != 0 && (layers == 6u);
	int is_uma_direct = 0;
	HRESULT hr = E_FAIL;

	if (!P.open || !P.dev)
		return 0;
	if (!dx12p_texture_desc_valid(width, height, depth, layers, levels, is_3d, is_cube, is_depth, res_fmt))
		return 0;
	idx = alloc_image_slot();
	if (idx >= P.limits.images)
		return 0;

	memset(&rd, 0, sizeof rd);
	rd.Dimension = is_3d ? D3D12_RESOURCE_DIMENSION_TEXTURE3D : D3D12_RESOURCE_DIMENSION_TEXTURE2D;
	rd.Width = width;
	rd.Height = height;
	rd.DepthOrArraySize = (UINT16)(is_3d ? (depth ? depth : 1u) : (layers ? layers : 1u));
	rd.MipLevels = (UINT16)(levels ? levels : 1u);
	rd.Format = (!is_depth && !is_cube && dx12p_uav_ok(fmt)) ? dx12p_uav_res_format(fmt) : res_fmt;
	rd.SampleDesc.Count = 1;
	rd.Layout = D3D12_TEXTURE_LAYOUT_UNKNOWN;
	rd.Flags = D3D12_RESOURCE_FLAG_NONE;
	if (is_depth)
		rd.Flags |= D3D12_RESOURCE_FLAG_ALLOW_DEPTH_STENCIL;
	else {
		if (flags & 1u)
			rd.Flags |= D3D12_RESOURCE_FLAG_ALLOW_RENDER_TARGET;
		if (!is_cube && dx12p_uav_ok(fmt))
			rd.Flags |= D3D12_RESOURCE_FLAG_ALLOW_UNORDERED_ACCESS;
	}

	D3D12_RESOURCE_STATES tex_init_state = D3D12_RESOURCE_STATE_COPY_DEST;

	/* Recycle a completed texture resource of matching shape/format from P.res_pool before hitting WDDM. */
	{
		uint32_t want_d = is_3d ? (depth ? depth : 1u) : 1u;
		uint32_t want_lay = is_3d ? 1u : (layers ? layers : 1u);
		uint32_t want_lv = levels ? levels : 1u;
		uint32_t want_flags = flags | 8u;
		uint32_t pi;
		D3D12_RESOURCE_STATES recycled_state = D3D12_RESOURCE_STATE_COPY_DEST;
		struct gpu_slab_block recycled_slab;
		uint8_t recycled_discard = 0u;
		memset(&recycled_slab, 0, sizeof recycled_slab);
		CTIL_N(dx12_cmd_lock)();
		for (pi = 0; pi < P.res_pool_n; pi++) {
			struct dx12p_pool_entry *pe = &P.res_pool[pi];
			if (pe->res && pe->w == width && pe->h == height && pe->d == want_d &&
			    pe->layers == want_lay && pe->levels == want_lv && pe->fmt == fmt &&
			    pe->flags == want_flags && pe->is_depth == is_depth) {
				res = pe->res;
				is_uma_direct = pe->is_uma_direct;
				recycled_state = pe->state;
				recycled_slab = pe->slab_block;
				recycled_discard = pe->needs_discard;
				P.res_pool_bytes = (P.res_pool_bytes >= pe->bytes) ? (P.res_pool_bytes - pe->bytes) : 0u;
				P.res_pool_n--;
				if (pi < P.res_pool_n)
					P.res_pool[pi] = P.res_pool[P.res_pool_n];
				memset(&P.res_pool[P.res_pool_n], 0, sizeof P.res_pool[0]);
				hr = S_OK;
				break;
			}
		}
		CTIL_N(dx12_cmd_unlock)();
		if (res) {
			t = &P.img[idx];
			dx12p_target_reset(t);
			t->res = res;
			t->slab_block = recycled_slab;
			t->needs_discard = recycled_discard;
			t->w = width;
			t->h = height;
			t->d = want_d;
			t->layers = want_lay;
			t->levels = want_lv;
			t->fmt = fmt;
			t->state = recycled_state;
			t->is_depth = is_depth;
			t->is_uma_direct = is_uma_direct;
			t->used = 0;
			t->flags = want_flags;
			goto make_tex_srv;
		}
	}
	/* On UMA adapters, try a direct CPU-accessible CUSTOM L0 heap so eligible
	   2D sampled textures can use WriteToSubresource without a staging copy. */
	if (DX12P_IS_UMA() && !is_depth && !(flags & 1u) && !is_3d && !is_cube) {
		memset(&hp, 0, sizeof hp);
		hp.Type = D3D12_HEAP_TYPE_CUSTOM;
		hp.CPUPageProperty = DX12P_IS_CC_UMA()
			? D3D12_CPU_PAGE_PROPERTY_WRITE_BACK
			: D3D12_CPU_PAGE_PROPERTY_WRITE_COMBINE;
		hp.MemoryPoolPreference = D3D12_MEMORY_POOL_L0;
		hp.CreationNodeMask = 1;
		hp.VisibleNodeMask = 1;
		hr = CTIL_N(dx12_create_committed_texture)(P.dev, &hp, D3D12_HEAP_FLAG_NONE, &rd,
							   D3D12_RESOURCE_STATE_COPY_DEST,
							   D3D12_BARRIER_LAYOUT_COPY_DEST, NULL, &tex_init_state, &res);
		if (SUCCEEDED(hr) && res) {
			is_uma_direct = 1;
		} else {
			res = NULL;
		}
	}

	struct gpu_slab_block tex_slab;
	int is_rt_ds = (is_depth || (flags & 1u)) ? 1 : 0;
	memset(&tex_slab, 0, sizeof tex_slab);
	if (!res) {
		hr = dx12p_create_placed_or_committed_tex(&rd, D3D12_RESOURCE_STATE_COPY_DEST,
							  D3D12_BARRIER_LAYOUT_COPY_DEST, NULL, is_rt_ds,
							  &tex_init_state, &res, &tex_slab);
	}
	CTIL_N(dx12_poll_debug_messages)("host_dx12p_texture");
	if (FAILED(hr) || !res)
		return 0;

	t = &P.img[idx];
	dx12p_target_reset(t);
	t->res = res;
	t->slab_block = tex_slab;
	if (tex_slab.active && is_rt_ds)
		t->needs_discard = 1u;
	t->w = width;
	t->h = height;
	t->d = is_3d ? (depth ? depth : 1u) : 1u;
	t->layers = is_3d ? 1u : (layers ? layers : 1u);
	t->levels = levels ? levels : 1u;
	t->fmt = fmt;
	t->state = tex_init_state;
	t->is_depth = is_depth;
	t->is_uma_direct = is_uma_direct;
	t->used = 0;
	t->flags = flags | 8u;

make_tex_srv:

	memset(&srv, 0, sizeof srv);
	srv.Format = srv_fmt;
	srv.Shader4ComponentMapping = D3D12_DEFAULT_SHADER_4_COMPONENT_MAPPING;
	if (is_3d) {
		srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE3D;
		srv.Texture3D.MipLevels = t->levels;
	} else if (is_cube) {
		srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURECUBE;
		srv.TextureCube.MipLevels = t->levels;
	} else if (t->layers > 1u) {
		srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE2DARRAY;
		srv.Texture2DArray.MipLevels = t->levels;
		srv.Texture2DArray.ArraySize = t->layers;
	} else {
		srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE2D;
		srv.Texture2D.MipLevels = t->levels;
	}
	ID3D12Device_CreateShaderResourceView(P.dev, res, &srv, heap_cpu_at(P.srv_heap, P.srv_inc, idx));
	ID3D12Device_CreateShaderResourceView(P.dev, res, &srv, heap_cpu_at(P.srv_cpu_heap, P.srv_inc, idx));
	t->has_srv = 1;
	if (is_depth && !is_3d && !is_cube && t->layers == 1u) {
		DXGI_FORMAT st_fmt = srv_format_for_stencil(fmt);
		if (st_fmt != DXGI_FORMAT_UNKNOWN) {
			D3D12_SHADER_RESOURCE_VIEW_DESC st_srv;
			memset(&st_srv, 0, sizeof st_srv);
			st_srv.Format = st_fmt;
			st_srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE2D;
			st_srv.Shader4ComponentMapping = D3D12_DEFAULT_SHADER_4_COMPONENT_MAPPING;
			st_srv.Texture2D.MipLevels = t->levels;
			st_srv.Texture2D.PlaneSlice = 1u;
			ID3D12Device_CreateShaderResourceView(
				P.dev, res, &st_srv,
				heap_cpu_at(P.srv_heap, P.srv_inc, P.stencil_srv_base + idx));
			t->has_stencil_srv = 1;
		}
	}
	if (!is_depth && !is_cube && dx12p_uav_ok(fmt))
		t->has_uav = 1;
	if (flags & 1u) {
		if (is_depth) {
			D3D12_DEPTH_STENCIL_VIEW_DESC dsv;
			memset(&dsv, 0, sizeof dsv);
			dsv.Format = fmt;
			dsv.ViewDimension = D3D12_DSV_DIMENSION_TEXTURE2D;
			ID3D12Device_CreateDepthStencilView(P.dev, res, &dsv, heap_cpu_at(P.dsv_heap, P.dsv_inc, idx));
			t->has_dsv = 1;
		} else {
			D3D12_RENDER_TARGET_VIEW_DESC rtv;
			memset(&rtv, 0, sizeof rtv);
			rtv.Format = fmt;
			if (is_3d) {
				rtv.ViewDimension = D3D12_RTV_DIMENSION_TEXTURE3D;
				rtv.Texture3D.WSize = t->d ? t->d : 1u;
			} else if (t->layers > 1u) {
				rtv.ViewDimension = D3D12_RTV_DIMENSION_TEXTURE2DARRAY;
				rtv.Texture2DArray.ArraySize = t->layers;
			} else {
				rtv.ViewDimension = D3D12_RTV_DIMENSION_TEXTURE2D;
			}
			ID3D12Device_CreateRenderTargetView(P.dev, res, &rtv, heap_cpu_at(P.rtv_heap, P.rtv_inc, idx));
			t->has_rtv = 1;
		}
	}
	CTIL_N(dx12_poll_debug_messages)("host_dx12p_texture_srv");
	return idx + 1u;
}

uint64_t CTIL_N(host_dx12p_image_handle)(uint32_t image)
{
	if (image == 0 || image > P.nimg)
		return 0;
	return (uint64_t)(uintptr_t)P.img[image - 1u].res;
}

uint32_t CTIL_N(host_dx12p_image_format)(uint32_t image)
{
	if (!P.open || image == 0 || image > P.nimg || !P.img[image - 1u].res)
		return 0;
	return (uint32_t)P.img[image - 1u].fmt;
}

uint32_t CTIL_N(host_dx12p_image_size)(uint32_t image)
{
	struct dx12p_target *t;
	if (!P.open || image == 0 || image > P.nimg || !P.img[image - 1u].res)
		return 0;
	t = &P.img[image - 1u];
	return (t->w & 0xFFFFu) | ((t->h & 0xFFFFu) << 16);
}

uint64_t CTIL_N(host_dx12p_image_view)(uint32_t image)
{
	struct dx12p_target *t;
	if (!P.open || image == 0 || image > P.nimg || !P.img[image - 1u].res)
		return 0;
	t = &P.img[image - 1u];
	if (t->has_dsv)
		return (uint64_t)heap_cpu_at(P.dsv_heap, P.dsv_inc, image - 1u).ptr;
	if (t->has_rtv)
		return (uint64_t)heap_cpu_at(P.rtv_heap, P.rtv_inc, image - 1u).ptr;
	return 0;
}

uint64_t CTIL_N(host_dx12p_image_srv_cpu)(uint32_t image)
{
	if (!P.open || image == 0 || image > P.nimg || !P.img[image - 1u].has_srv)
		return 0;
	return (uint64_t)heap_cpu_at(P.srv_heap, P.srv_inc, image - 1u).ptr;
}

uint64_t CTIL_N(host_dx12p_image_srv_gpu)(uint32_t image)
{
	if (!P.open || image == 0 || image > P.nimg || !P.img[image - 1u].has_srv)
		return 0;
	return (uint64_t)heap_gpu_at(P.srv_heap, P.srv_inc, image - 1u).ptr;
}

static void copy_read_buf_to_host(const struct dx12p_target *src, const D3D12_PLACED_SUBRESOURCE_FOOTPRINT *fp,
	UINT64 total_bytes)
{
	D3D12_RANGE rr, empty_wr;
	void *mapped = NULL;
	if (!src || !P.read_buf || !P.read_host || total_bytes == 0)
		return;
	rr.Begin = 0;
	rr.End = (SIZE_T)total_bytes;
	empty_wr.Begin = 0;
	empty_wr.End = 0;
	if (SUCCEEDED(ID3D12Resource_Map(P.read_buf, 0, &rr, &mapped)) && mapped) {
		uint32_t y;
		uint32_t copy_row = src->w * 4u;
		const uint8_t *m = (const uint8_t *)mapped + fp->Offset;
		for (y = 0; y < src->h; y++) {
			uint32_t sy = P.last_shown_flip_v ? present_flipped_row(src->h, y) : y;
			memcpy(P.read_host + (size_t)y * copy_row, m + (size_t)sy * fp->Footprint.RowPitch, copy_row);
		}
		ID3D12Resource_Unmap(P.read_buf, 0, &empty_wr);
		P.read_w = src->w;
		P.read_h = src->h;
		P.read_is_bgra = is_bgra_format(src->fmt);
	}
}

static void materialize_headless_readback(void)
{
	struct dx12p_target *src;
	D3D12_RESOURCE_DESC rd;
	D3D12_PLACED_SUBRESOURCE_FOOTPRINT fp;
	D3D12_TEXTURE_COPY_LOCATION dst_loc, src_loc;
	D3D12_RESOURCE_STATES prev_state;
	UINT num_rows = 0;
	UINT64 row_bytes = 0, total_bytes = 0;
	ID3D12CommandList *lists[1];
	uint64_t val;
	uint32_t s;
	HRESULT hr;

	if (!P.open || (P.window && P.swapchain) || !P.read_stale)
		return;
	P.read_stale = 0;
	CTIL_N(host_dx12p_wait)();
	src = (P.last_shown_img >= 1u && P.last_shown_img <= P.nimg &&
	       P.img[P.last_shown_img - 1u].res && !P.img[P.last_shown_img - 1u].is_depth)
		      ? &P.img[P.last_shown_img - 1u]
		      : NULL;
	if (!src)
		return;

	memset(&fp, 0, sizeof fp);
	rd = ID3D12Resource_GetDesc(src->res);
	ID3D12Device_GetCopyableFootprints(P.dev, &rd, 0, 1, 0, &fp, &num_rows, &row_bytes, &total_bytes);
	if (total_bytes == 0 || ensure_read_buffer(total_bytes, src->w, src->h) != 0)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	s = P.slot;
	prev_state = src->state;
	transition_target(src, D3D12_RESOURCE_STATE_COPY_SOURCE);
	memset(&dst_loc, 0, sizeof dst_loc);
	dst_loc.pResource = P.read_buf;
	dst_loc.Type = D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT;
	dst_loc.PlacedFootprint = fp;
	memset(&src_loc, 0, sizeof src_loc);
	src_loc.pResource = src->res;
	src_loc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	src_loc.SubresourceIndex = 0;
	flush_pending_barriers();
	dx12r_copy_texture_region(P.cl, &dst_loc, 0, 0, 0, &src_loc, NULL);
	transition_target(src, prev_state);
	flush_pending_barriers();
	dx12p_query_finish_cl_locked(s);

	(void)hr;
	(void)lists;
	val = dx12_close_and_submit_cl(s, 1);
	CTIL_N(dx12_cmd_unlock)();
	if (val == 0)
		return;
	wait_fence_value(val);
	CTIL_N(dx12_cmd_lock)();
	P.slot_submit_seq[s] = 0;
	P.slot_fence_val[s] = 0;
	drain_retire(s);
	finish_pending_wb();
	CTIL_N(dx12_cmd_unlock)();
	copy_read_buf_to_host(src, &fp, total_bytes);
}

void CTIL_N(host_dx12p_image_free)(uint32_t image)
{
	uint32_t s, i;
	struct dx12p_target *t;
	ID3D12Resource *res;
	if (image == 0 || image > P.nimg)
		return;
	if (image == P.last_shown_img && P.read_stale)
		materialize_headless_readback();
	CTIL_N(dx12_cmd_lock)();
	if (image == 0 || image > P.nimg || !P.img[image - 1u].res) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	if (image == P.last_shown_img)
		P.last_shown_img = 0;
	s = (P.recording || DX12P_IN_FLIGHT == 1u)
		? P.slot
		: (P.slot_fence_val[1u - P.slot] > P.slot_fence_val[P.slot] ? (1u - P.slot) : P.slot);
	t = &P.img[image - 1u];
	if (P.recording || P.slot_fence_val[0] > 0 || P.slot_fence_val[1] > 0) {
		if ((t->flags & DX12P_FLAG_NO_POOL) != 0u && !t->slab_block.active) {
			uint64_t epoch = gpu_timeline_defer_ticket(&P.tl, P.recording);
			if (dx12p_retire_enqueue_locked(epoch, DX12P_DEFER_RES, t->res)) {
				dx12p_target_reset(t);
				CTIL_N(dx12_cmd_unlock)();
				return;
			}
		}
		struct dx12p_pool_entry *re = dx12p_retire_alloc_locked(s);
		if (re) {
			memset(re, 0, sizeof *re);
			re->res = t->res;
			re->w = t->w;
			re->h = t->h;
			re->d = t->d;
			re->layers = t->layers;
			re->levels = t->levels;
			re->flags = t->flags;
			re->fmt = t->fmt;
			re->state = t->state;
			re->is_depth = (uint8_t)t->is_depth;
			re->is_uma_direct = (uint8_t)t->is_uma_direct;
			re->poolable = (uint8_t)(((t->flags & DX12P_FLAG_NO_POOL) == 0u) ? 1u : 0u);
			re->needs_discard = t->needs_discard;
			re->bytes = re->poolable ? dx12p_tex_est_bytes(t->w, t->h, t->d, t->layers, t->levels, t->fmt) : 0u;
			re->slab_block = t->slab_block;
			dx12p_target_reset(t);
			CTIL_N(dx12_cmd_unlock)();
			return;
		}
		if (P.recording) {
			CTIL_N(dx12_cmd_unlock)();
			return;
		}
		CTIL_N(dx12_cmd_unlock)();
		CTIL_N(host_dx12p_wait)();
		CTIL_N(dx12_cmd_lock)();
		for (i = 0; i < DX12P_IN_FLIGHT; i++)
			drain_retire(i);
		if (image == 0 || image > P.nimg || !P.img[image - 1u].res) {
			CTIL_N(dx12_cmd_unlock)();
			return;
		}
		t = &P.img[image - 1u];
	}
	res = t->res;
	if ((t->flags & DX12P_FLAG_NO_POOL) == 0u && P.open) {
		struct dx12p_pool_entry pe;
		memset(&pe, 0, sizeof pe);
		pe.res = res;
		pe.w = t->w;
		pe.h = t->h;
		pe.d = t->d;
		pe.layers = t->layers;
		pe.levels = t->levels;
		pe.flags = t->flags;
		pe.fmt = t->fmt;
		pe.state = t->state;
		pe.is_depth = (uint8_t)t->is_depth;
		pe.is_uma_direct = (uint8_t)t->is_uma_direct;
		pe.poolable = 1u;
		pe.needs_discard = t->needs_discard;
		pe.bytes = dx12p_tex_est_bytes(t->w, t->h, t->d, t->layers, t->levels, t->fmt);
		pe.slab_block = t->slab_block;
		dx12p_target_reset(t);
		res_pool_put_locked(&pe);
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	{
		struct gpu_slab_block sb = t->slab_block;
		int queued = 0;
		dx12p_target_reset(t);
		if (!sb.active)
			queued = dx12p_retire_enqueue_locked(0u, DX12P_DEFER_RES, res);
		CTIL_N(dx12_cmd_unlock)();
		if (!queued)
			ID3D12Resource_Release(res);
		if (sb.active) {
			CTIL_N(dx12_cmd_lock)();
			gpu_slab_free(&P.tex_slabs, &sb);
			CTIL_N(dx12_cmd_unlock)();
		}
	}
}

int CTIL_N(dx12p_rtv_handle_live)(uint64_t handle)
{
	uint64_t base, span;
	uint32_t idx;
	if (handle == 0)
		return 0;
	if (!P.open || !P.rtv_heap || P.rtv_inc == 0)
		return 1;
	base = (uint64_t)ID3D12DescriptorHeap_GetCPUDescriptorHandleForHeapStart(P.rtv_heap).ptr;
	span = (uint64_t)P.limits.images * (uint64_t)P.rtv_inc;
	if (handle < base || handle >= base + span)
		return 1;
	idx = (uint32_t)((handle - base) / P.rtv_inc);
	return (idx < P.nimg && P.img[idx].res != NULL && P.img[idx].has_rtv) ? 1 : 0;
}

int CTIL_N(dx12p_dsv_handle_live)(uint64_t handle)
{
	uint64_t base, span;
	uint32_t idx;
	if (handle == 0)
		return 0;
	if (!P.open || !P.dsv_heap || P.dsv_inc == 0)
		return 1;
	base = (uint64_t)ID3D12DescriptorHeap_GetCPUDescriptorHandleForHeapStart(P.dsv_heap).ptr;
	span = (uint64_t)P.limits.images * (uint64_t)P.dsv_inc;
	if (handle < base || handle >= base + span)
		return 1;
	idx = (uint32_t)((handle - base) / P.dsv_inc);
	return (idx < P.nimg && P.img[idx].res != NULL && P.img[idx].has_dsv) ? 1 : 0;
}

void CTIL_N(host_dx12p_image_use)(uint32_t image, uint32_t use)
{
	struct dx12p_target *t;
	D3D12_RESOURCE_STATES want;
	if (!P.open || image == 0 || image > P.nimg || !P.img[image - 1u].res)
		return;
	t = &P.img[image - 1u];
	switch (use) {
	case 0:
		want = t->is_depth ? D3D12_RESOURCE_STATE_DEPTH_WRITE : D3D12_RESOURCE_STATE_RENDER_TARGET;
		break;
	case 1:
		want = t->is_depth ? (D3D12_RESOURCE_STATE_DEPTH_READ | D3D12_RESOURCE_STATE_PIXEL_SHADER_RESOURCE |
				      D3D12_RESOURCE_STATE_NON_PIXEL_SHADER_RESOURCE)
				   : (D3D12_RESOURCE_STATE_PIXEL_SHADER_RESOURCE |
				      D3D12_RESOURCE_STATE_NON_PIXEL_SHADER_RESOURCE);
		break;
	case 2:
		want = D3D12_RESOURCE_STATE_COPY_SOURCE;
		break;
	case 4:
		want = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
		break;
	case 5:
		want = t->is_depth ? D3D12_RESOURCE_STATE_DEPTH_WRITE : D3D12_RESOURCE_STATE_RENDER_TARGET;
		break;
	case 6:
		want = D3D12_RESOURCE_STATE_COMMON;
		break;
	default:
		want = D3D12_RESOURCE_STATE_COPY_DEST;
		break;
	}
	CTIL_N(dx12_cmd_lock)();
	if (t->state == want && !t->needs_discard) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	if (t->needs_discard &&
	    (want == D3D12_RESOURCE_STATE_RENDER_TARGET || want == D3D12_RESOURCE_STATE_DEPTH_WRITE ||
	     want == D3D12_RESOURCE_STATE_COPY_DEST)) {
		D3D12_RESOURCE_STATES disc_state =
			t->is_depth ? D3D12_RESOURCE_STATE_DEPTH_WRITE : D3D12_RESOURCE_STATE_RENDER_TARGET;
		CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
		if (t->state != disc_state)
			transition_target(t, disc_state);
		flush_pending_barriers();
		(void)async_rec_drain(&P.rec_q);
		ID3D12GraphicsCommandList_DiscardResource(P.cl, t->res, NULL);
		t->needs_discard = 0u;
	}
	if (t->state != want)
		transition_target(t, want);
	CTIL_N(dx12_cmd_unlock)();
}

#ifndef CTIL_HOST_BODY_HOST_DX12P_TEX_STAGE_USED
uint32_t CTIL_N(host_dx12p_tex_stage_used)(void)
{
	return P.tex_stage_used;
}
#endif

void CTIL_N(host_dx12p_tex_cpu_begin)(uint32_t offset, uint32_t bytes)
{
	P.tex_cpu_len = 0;
	if (!P.open || bytes == 0 || bytes > P.limits.tex_stage)
		return;
	if (bytes > P.tex_cpu_cap) {
		uint32_t ncap = P.tex_cpu_cap ? P.tex_cpu_cap : (1u * 1024u * 1024u);
		uint8_t *nbuf;
		while (ncap < bytes)
			ncap = (ncap <= P.limits.tex_stage / 2u) ? (ncap * 2u) : P.limits.tex_stage;
		nbuf = (uint8_t *)realloc(P.tex_cpu_buf, ncap);
		if (!nbuf)
			return;
		P.tex_cpu_buf = nbuf;
		P.tex_cpu_cap = ncap;
	}
	P.tex_cpu_base = offset;
	P.tex_cpu_len = bytes;
}

void CTIL_N(host_dx12p_tex_cpu_end)(void)
{
	P.tex_cpu_len = 0;
}

void CTIL_N(host_dx12p_texture_copy_box)(uint32_t image, uint32_t level, uint32_t layer, uint32_t x, uint32_t y,
	uint32_t z, uint32_t width, uint32_t height, uint32_t depth, uint32_t offset, uint32_t aspect)
{
	struct dx12p_target *t;
	D3D12_TEXTURE_COPY_LOCATION dst, src;
	D3D12_PLACED_SUBRESOURCE_FOOTPRINT fp;
	DXGI_FORMAT copy_fmt;
	uint32_t bw, bh, bbytes, row_blocks, row_count, d, src_row_bytes, dst_row_pitch, total_bytes, staged_off;
	uint32_t zi, yi, plane_stride, fp_w, fp_h;
	uint64_t copy_bytes;
	int from_cpu = 0;
	const uint8_t *src_cpu = NULL;
	const uint8_t *src_base;

	if (!P.open || !P.upload_ptr || image == 0 || image > P.nimg ||
	    !P.img[image - 1u].res || width == 0 || height == 0) {
		P.tex_cpu_len = 0;
		return;
	}
	t = &P.img[image - 1u];
	d = depth ? depth : 1u;
	if (t->is_depth) {
		D3D12_RESOURCE_DESC box_rd = ID3D12Resource_GetDesc(t->res);
		UINT num_rows = 0;
		UINT64 rb64 = 0, tb64 = 0;
		box_rd.Width = width;
		box_rd.Height = height;
		box_rd.DepthOrArraySize = 1;
		box_rd.MipLevels = 1;
		ID3D12Device_GetCopyableFootprints(P.dev, &box_rd, aspect ? 1u : 0u, 1, 0, &fp, &num_rows, &rb64,
						   &tb64);
		copy_fmt = fp.Footprint.Format;
		fp_w = fp.Footprint.Width;
		fp_h = fp.Footprint.Height;
		row_count = (uint32_t)num_rows;
		src_row_bytes = width * depth_copy_bytes(t->fmt, aspect);
		dst_row_pitch = fp.Footprint.RowPitch;
		total_bytes = dst_row_pitch * row_count * d;
	} else {
		if (aspect) {
			P.tex_cpu_len = 0;
			return;
		}
		copy_fmt = t->fmt;
		format_block_info(t->fmt, &bw, &bh, &bbytes);
		row_blocks = (width + bw - 1u) / bw;
		row_count = (height + bh - 1u) / bh;
		src_row_bytes = row_blocks * bbytes;
		dst_row_pitch = (src_row_bytes + 255u) & ~255u;
		total_bytes = dst_row_pitch * row_count * d;
		fp_w = (bw > 1u) ? (row_blocks * bw) : width;
		fp_h = (bh > 1u) ? (row_count * bh) : height;
	}
	copy_bytes = (uint64_t)src_row_bytes * row_count * d;
	if ((uint64_t)offset + copy_bytes > P.upload_size) {
		P.tex_cpu_len = 0;
		return;
	}
	if (P.tex_cpu_len) {
		if (offset >= P.tex_cpu_base &&
		    (uint64_t)(offset - P.tex_cpu_base) + copy_bytes <= P.tex_cpu_len) {
			from_cpu = 1;
			src_cpu = P.tex_cpu_buf + (offset - P.tex_cpu_base);
		} else {
			fprintf(stderr,
				CTIL_NAME ": dx12p texture copy [%u, +%llu) outside staged CPU scratch [%u, +%u); refused\n",
				(unsigned)offset, (unsigned long long)copy_bytes,
				(unsigned)P.tex_cpu_base, (unsigned)P.tex_cpu_len);
			P.tex_cpu_len = 0;
			return;
		}
	}

	/* UMA direct zero-copy path: write straight into L0 CPU-accessible texture memory,
	   skipping the staging buffer copy and GPU CopyTextureRegion. Only before its first use: draws that
	   were recorded with the old content have not run yet, and a copy in the list keeps its place behind them. */
	if (t->is_uma_direct && !t->used && !t->is_depth && !aspect && d == 1u) {
		D3D12_BOX dst_box;
		UINT subres = level + layer * t->levels;
		dst_box.left = x;
		dst_box.top = y;
		dst_box.front = z;
		dst_box.right = x + width;
		dst_box.bottom = y + height;
		dst_box.back = z + d;
		if (SUCCEEDED(ID3D12Resource_WriteToSubresource(t->res, subres, &dst_box,
								from_cpu ? src_cpu : (P.upload_ptr + offset),
								src_row_bytes,
								src_row_bytes * row_count))) {
			P.uma_uploads++;
			if (from_cpu)
				P.tex_cpu_len = 0;
			return;
		}
	}

	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		if (from_cpu)
			P.tex_cpu_len = 0;
		CTIL_N(dx12_cmd_unlock)();
		return;
	}

	memset(&src, 0, sizeof src);
	if (!t->is_depth && (offset & (D3D12_TEXTURE_DATA_PLACEMENT_ALIGNMENT - 1u)) == 0u && src_row_bytes == dst_row_pitch && P.upload_buf) {
		if (from_cpu)
			memcpy(P.upload_ptr + offset, src_cpu, (size_t)copy_bytes);
		src.pResource = P.upload_buf;
		src.PlacedFootprint.Offset = offset;
	} else {
		uint32_t slot_base = P.slot * DX12P_TEX_STAGE_SLOT_SIZE;
		if (!P.tex_stage_ptr) {
			if (from_cpu)
				P.tex_cpu_len = 0;
			CTIL_N(dx12_cmd_unlock)();
			return;
		}
		staged_off = (P.tex_stage_used + D3D12_TEXTURE_DATA_PLACEMENT_ALIGNMENT - 1u) &
			     ~(D3D12_TEXTURE_DATA_PLACEMENT_ALIGNMENT - 1u);
		if ((uint64_t)staged_off + total_bytes > DX12P_TEX_STAGE_SLOT_SIZE) {
			fprintf(stderr, CTIL_NAME ": dx12p texture staging buffer exhausted\n");
			if (from_cpu)
				P.tex_cpu_len = 0;
			CTIL_N(dx12_cmd_unlock)();
			return;
		}
		src_base = from_cpu ? src_cpu : (P.upload_ptr + offset);
		for (zi = 0; zi < d; zi++) {
			for (yi = 0; yi < row_count; yi++) {
				const uint8_t *srow = src_base + ((size_t)zi * row_count + yi) * src_row_bytes;
				uint8_t *drow =
					P.tex_stage_ptr + slot_base + staged_off + ((size_t)zi * row_count + yi) * dst_row_pitch;
				memcpy(drow, srow, src_row_bytes);
			}
		}
		P.tex_stage_used = staged_off + total_bytes;
		DX12P_STATE_SYNC();
		src.pResource = P.tex_stage_buf;
		src.PlacedFootprint.Offset = (uint64_t)slot_base + staged_off;
	}
	if (from_cpu)
		P.tex_cpu_len = 0;

	CTIL_N(host_dx12p_image_use)(image, 3);
	plane_stride = t->levels * ((t->flags & 2u) || t->d > 1u ? 1u : t->layers);
	memset(&dst, 0, sizeof dst);
	dst.pResource = t->res;
	dst.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	dst.SubresourceIndex = (aspect ? 1u : 0u) * plane_stride + level + layer * t->levels;

	src.Type = D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT;
	src.PlacedFootprint.Footprint.Format = copy_fmt;
	src.PlacedFootprint.Footprint.Width = fp_w;
	src.PlacedFootprint.Footprint.Height = fp_h;
	src.PlacedFootprint.Footprint.Depth = d;
	src.PlacedFootprint.Footprint.RowPitch = dst_row_pitch;

	flush_pending_barriers();
	dx12r_copy_texture_region(P.cl, &dst, x, y, z, &src, NULL);
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12p_texture_copy)(uint32_t image, uint32_t level, uint32_t layer, uint32_t width, uint32_t height,
	uint32_t depth, uint32_t offset)
{
	CTIL_N(host_dx12p_texture_copy_box)(image, level, layer, 0, 0, 0, width, height, depth, offset, 0);
}

/* Copy a pitch-linear uncompressed color texture directly from P.ssbo_buf into IMAGE on GPU,
   avoiding synchronous CPU writeback + re-upload. Caller must already have an open command list
   (P.recording && P.cl). Enforces D3D12 512B placement and 256B row-pitch alignment. Returns 1 on success, 0 on refusal. */
int32_t CTIL_N(host_dx12p_copy_ssbo_to_tex)(uint32_t image, uint32_t level, uint32_t layer, uint32_t width,
	uint32_t height, uint32_t depth, uint32_t src_off, uint32_t row_pitch)
{
	struct dx12p_target *t;
	D3D12_TEXTURE_COPY_LOCATION src, dst;
	DXGI_FORMAT copy_fmt;
	uint32_t mw, mh, md, eff_d, bw, bh, bbytes;
	uint64_t row_bytes, copy_bytes;
	if (!P.open || !P.recording || !P.cl || !P.ssbo_buf ||
	    image == 0u || image > P.nimg || !P.img[image - 1u].res ||
	    width == 0u || height == 0u || depth == 0u)
		return 0;
	t = &P.img[image - 1u];
	if (t->is_depth) {
		D3D12_RESOURCE_DESC box_rd;
		D3D12_PLACED_SUBRESOURCE_FOOTPRINT fp;
		UINT num_rows = 0;
		UINT64 rb64 = 0, tb64 = 0;
		if (t->fmt != DXGI_FORMAT_R16_TYPELESS && t->fmt != DXGI_FORMAT_D16_UNORM &&
		    t->fmt != DXGI_FORMAT_R32_TYPELESS && t->fmt != DXGI_FORMAT_D32_FLOAT)
			return 0;
		box_rd = ID3D12Resource_GetDesc(t->res);
		box_rd.Width = width;
		box_rd.Height = height;
		box_rd.DepthOrArraySize = 1;
		box_rd.MipLevels = 1;
		ID3D12Device_GetCopyableFootprints(P.dev, &box_rd, 0u, 1, 0, &fp, &num_rows, &rb64, &tb64);
		copy_fmt = fp.Footprint.Format;
		bw = 1u;
		bh = 1u;
		bbytes = depth_copy_bytes(t->fmt, 0u);
	} else {
		if (is_typeless_format(t->fmt))
			return 0;
		copy_fmt = t->fmt;
		format_block_info(t->fmt, &bw, &bh, &bbytes);
	}
	if (level >= t->levels || level >= 32u || layer >= t->layers)
		return 0;
	mw = t->w >> level;
	mh = t->h >> level;
	md = t->d >> level;
	if (!mw)
		mw = 1u;
	if (!mh)
		mh = 1u;
	if (!md)
		md = 1u;
	eff_d = ((t->flags & 2u) || t->d > 1u) ? depth : 1u;
	if (width > mw || height > mh || eff_d > md)
		return 0;
	if (bw != 1u || bh != 1u || bbytes == 0u)
		return 0;
	row_bytes = (uint64_t)width * bbytes;
	if ((src_off & (D3D12_TEXTURE_DATA_PLACEMENT_ALIGNMENT - 1u)) != 0u ||
	    (row_pitch & (D3D12_TEXTURE_DATA_PITCH_ALIGNMENT - 1u)) != 0u ||
	    (uint64_t)row_pitch < row_bytes)
		return 0;
	copy_bytes = (eff_d > 1u)
		? ((uint64_t)row_pitch * (uint64_t)height * (uint64_t)eff_d)
		: ((uint64_t)row_pitch * (uint64_t)(height - 1u) + row_bytes);
	if (copy_bytes == 0u || copy_bytes > P.limits.ssbo || (uint64_t)src_off > P.limits.ssbo - copy_bytes)
		return 0;
	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.recording || !P.cl || !P.ssbo_buf || !t->res) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	if (P.ssbo_state != D3D12_RESOURCE_STATE_COPY_SOURCE) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_COPY_SOURCE);
		P.ssbo_state = D3D12_RESOURCE_STATE_COPY_SOURCE;
	}
	if (t->state != D3D12_RESOURCE_STATE_COPY_DEST)
		transition_target(t, D3D12_RESOURCE_STATE_COPY_DEST);
	flush_pending_barriers();
	memset(&dst, 0, sizeof dst);
	dst.pResource = t->res;
	dst.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	dst.SubresourceIndex = level + layer * t->levels;
	memset(&src, 0, sizeof src);
	src.pResource = P.ssbo_buf;
	src.Type = D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT;
	src.PlacedFootprint.Offset = src_off;
	src.PlacedFootprint.Footprint.Format = copy_fmt;
	src.PlacedFootprint.Footprint.Width = width;
	src.PlacedFootprint.Footprint.Height = height;
	src.PlacedFootprint.Footprint.Depth = eff_d;
	src.PlacedFootprint.Footprint.RowPitch = row_pitch;
	dx12r_copy_texture_region(P.cl, &dst, 0, 0, 0, &src, NULL);
	queue_transition_barrier(P.ssbo_buf, D3D12_RESOURCE_STATE_COPY_SOURCE, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	transition_target(t, D3D12_RESOURCE_STATE_PIXEL_SHADER_RESOURCE |
			     D3D12_RESOURCE_STATE_NON_PIXEL_SHADER_RESOURCE);
	flush_pending_barriers();
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

#define DX12P_DETILE_BYTES (P.limits.detile_bytes)
#define DX12P_TEXDEC_BYTES (P.limits.texdec_bytes)
#define DX12P_QPRED_BYTES  65536u

static int ensure_detile_resources(void)
{
	if (!P.dev)
		return 0;
	if (!P.detile_rs) {
		D3D12_ROOT_PARAMETER params[3];
		D3D12_ROOT_SIGNATURE_DESC rsd;
		ID3DBlob *blob = NULL, *err = NULL;
		memset(params, 0, sizeof params);
		params[0].ParameterType = D3D12_ROOT_PARAMETER_TYPE_CBV;
		params[0].Descriptor.ShaderRegister = 0;
		params[0].Descriptor.RegisterSpace = 0;
		params[0].ShaderVisibility = D3D12_SHADER_VISIBILITY_ALL;
		params[1].ParameterType = D3D12_ROOT_PARAMETER_TYPE_UAV;
		params[1].Descriptor.ShaderRegister = 1;
		params[1].Descriptor.RegisterSpace = 0;
		params[1].ShaderVisibility = D3D12_SHADER_VISIBILITY_ALL;
		params[2].ParameterType = D3D12_ROOT_PARAMETER_TYPE_UAV;
		params[2].Descriptor.ShaderRegister = 2;
		params[2].Descriptor.RegisterSpace = 0;
		params[2].ShaderVisibility = D3D12_SHADER_VISIBILITY_ALL;
		memset(&rsd, 0, sizeof rsd);
		rsd.NumParameters = 3;
		rsd.pParameters = params;
		if (FAILED(D3D12SerializeRootSignature(&rsd, D3D_ROOT_SIGNATURE_VERSION_1, &blob, &err))) {
			if (err)
				ID3D10Blob_Release(err);
			return 0;
		}
		if (err)
			ID3D10Blob_Release(err);
		if (FAILED(ID3D12Device_CreateRootSignature(P.dev, 0, ID3D10Blob_GetBufferPointer(blob),
							    ID3D10Blob_GetBufferSize(blob), &IID_ID3D12RootSignature,
							    (void **)&P.detile_rs))) {
			ID3D10Blob_Release(blob);
			P.detile_rs = NULL;
			return 0;
		}
		ID3D10Blob_Release(blob);
	}
	if (!P.detile_buf) {
		D3D12_HEAP_PROPERTIES hp;
		D3D12_RESOURCE_DESC rd;
		memset(&hp, 0, sizeof hp);
		hp.Type = D3D12_HEAP_TYPE_DEFAULT;
		memset(&rd, 0, sizeof rd);
		rd.Dimension = D3D12_RESOURCE_DIMENSION_BUFFER;
		rd.Width = DX12P_DETILE_BYTES;
		rd.Height = 1;
		rd.DepthOrArraySize = 1;
		rd.MipLevels = 1;
		rd.Format = DXGI_FORMAT_UNKNOWN;
		rd.SampleDesc.Count = 1;
		rd.Layout = D3D12_TEXTURE_LAYOUT_ROW_MAJOR;
		rd.Flags = D3D12_RESOURCE_FLAG_ALLOW_UNORDERED_ACCESS;
		if (FAILED(ID3D12Device_CreateCommittedResource(P.dev, &hp, D3D12_HEAP_FLAG_NONE, &rd,
								D3D12_RESOURCE_STATE_COMMON, NULL, &IID_ID3D12Resource,
								(void **)&P.detile_buf))) {
			P.detile_buf = NULL;
			return 0;
		}
		P.detile_gpu_va = ID3D12Resource_GetGPUVirtualAddress(P.detile_buf);
		P.detile_state = D3D12_RESOURCE_STATE_COMMON;
	}
	return 1;
}

static void transition_detile_buf(D3D12_RESOURCE_STATES dst_state)
{
	if (P.detile_state == dst_state)
		return;
	D3D12_RESOURCE_BARRIER b;
	memset(&b, 0, sizeof b);
	b.Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
	b.Transition.pResource = P.detile_buf;
	b.Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
	b.Transition.StateBefore = P.detile_state;
	b.Transition.StateAfter = dst_state;
	dx12r_resource_barrier(P.cl, 1, &b);
	P.detile_state = dst_state;
}

static int ensure_qpred_buf(void)
{
	if (!ensure_detile_resources())
		return 0;
	if (!P.qpred_buf) {
		D3D12_HEAP_PROPERTIES hp;
		D3D12_RESOURCE_DESC rd;
		memset(&hp, 0, sizeof hp);
		hp.Type = D3D12_HEAP_TYPE_DEFAULT;
		memset(&rd, 0, sizeof rd);
		rd.Dimension = D3D12_RESOURCE_DIMENSION_BUFFER;
		rd.Width = DX12P_QPRED_BYTES;
		rd.Height = 1;
		rd.DepthOrArraySize = 1;
		rd.MipLevels = 1;
		rd.Format = DXGI_FORMAT_UNKNOWN;
		rd.SampleDesc.Count = 1;
		rd.Layout = D3D12_TEXTURE_LAYOUT_ROW_MAJOR;
		rd.Flags = D3D12_RESOURCE_FLAG_ALLOW_UNORDERED_ACCESS;
		if (FAILED(ID3D12Device_CreateCommittedResource(P.dev, &hp, D3D12_HEAP_FLAG_NONE, &rd,
								D3D12_RESOURCE_STATE_COMMON, NULL, &IID_ID3D12Resource,
								(void **)&P.qpred_buf))) {
			P.qpred_buf = NULL;
			return 0;
		}
		P.qpred_gpu_va = ID3D12Resource_GetGPUVirtualAddress(P.qpred_buf);
		P.qpred_state = D3D12_RESOURCE_STATE_COMMON;
	}
	return 1;
}

static void transition_qpred_buf(D3D12_RESOURCE_STATES dst_state)
{
	D3D12_RESOURCE_BARRIER b;
	if (P.qpred_state == dst_state)
		return;
	memset(&b, 0, sizeof b);
	b.Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
	b.Transition.pResource = P.qpred_buf;
	b.Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
	b.Transition.StateBefore = P.qpred_state;
	b.Transition.StateAfter = dst_state;
	dx12r_resource_barrier(P.cl, 1, &b);
	P.qpred_state = dst_state;
}

uint64_t CTIL_N(host_dx12p_detile_pso)(uint64_t shader_handle, uint32_t shader_len)
{
	Dx12ComputePipelineDesc desc;
	uint64_t pso = 0;
	if (!P.open || !shader_handle || shader_len == 0 || P.ndetile_psos >= 64u)
		return 0;
	if (!ensure_detile_resources())
		return 0;
	memset(&desc, 0, sizeof desc);
	desc.root_signature = (uint64_t)(uintptr_t)P.detile_rs;
	desc.cs_bytecode = (const void *)(uintptr_t)shader_handle;
	desc.cs_size = shader_len;
	pso = CTIL_N(host_dx12_create_compute_pipeline_state)((uint64_t)(uintptr_t)P.dev, (uint64_t)(uintptr_t)&desc);
	if (!pso)
		return 0;
	P.detile_psos[P.ndetile_psos++] = (ID3D12PipelineState *)(uintptr_t)pso;
	return pso;
}

uint32_t CTIL_N(host_dx12p_detile_dispatch_to_tex)(uint64_t pso, uint32_t upload_off, uint32_t src_total_bytes,
	uint32_t cbv_off, uint32_t dst_byte_off, uint32_t gx, uint32_t gy, uint32_t image, uint32_t level,
	uint32_t layer, uint32_t x, uint32_t y, uint32_t z, uint32_t width, uint32_t height, uint32_t depth)
{
	struct dx12p_target *t;
	uint32_t d, bw = 1, bh = 1, bbytes = 4, row_blocks, row_count, src_row_bytes, dst_row_pitch, total_bytes;
	uint32_t fp_w, fp_h;
	D3D12_RESOURCE_BARRIER uav_b;
	D3D12_TEXTURE_COPY_LOCATION dst, src;
	if (!P.open || !pso || !P.detile_buf || !P.detile_rs || !P.upload_buf ||
	    image == 0 || image > P.nimg || !P.img[image - 1u].res ||
	    width == 0 || height == 0 || gx == 0 || gy == 0 || (dst_byte_off & 511u) != 0u ||
	    (cbv_off & 255u) != 0u || (uint64_t)upload_off + src_total_bytes > P.upload_size ||
	    (uint64_t)cbv_off + 256u > P.upload_size || src_total_bytes > dst_byte_off)
		return 0;
	t = &P.img[image - 1u];
	if (t->is_depth)
		return 0;
	d = depth ? depth : 1u;
	format_block_info(t->fmt, &bw, &bh, &bbytes);
	row_blocks = (width + bw - 1u) / bw;
	row_count = (height + bh - 1u) / bh;
	src_row_bytes = row_blocks * bbytes;
	dst_row_pitch = (src_row_bytes + 255u) & ~255u;
	total_bytes = dst_row_pitch * row_count * d;
	if ((uint64_t)dst_byte_off + total_bytes > DX12P_DETILE_BYTES)
		return 0;
	fp_w = (bw > 1u) ? (row_blocks * bw) : width;
	fp_h = (bh > 1u) ? (row_count * bh) : height;

	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	/* Copy 64-byte header + raw tiled source bytes from upload ring into persistent UAV scratch */
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_DEST);
	dx12r_copy_buffer_region(P.cl, P.detile_buf, 0, P.upload_buf, upload_off, src_total_bytes);
	/* Transition scratch COPY_DEST -> UNORDERED_ACCESS, dispatch grvdxil detile CS, then UAV barrier */
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	dx12r_set_cmp_rs(P.cl, P.detile_rs);
	CTIL_N(dx12_cmd_set_pso_locked)(P.cl, pso);
	dx12r_set_cmp_root_cbv(P.cl, 0, P.upload_gpu_va + cbv_off);
	dx12r_set_cmp_root_uav(P.cl, 1, P.detile_gpu_va);
	dx12r_dispatch(P.cl, gx, gy, 1);
	memset(&uav_b, 0, sizeof uav_b);
	uav_b.Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
	uav_b.UAV.pResource = P.detile_buf;
	dx12r_resource_barrier(P.cl, 1, &uav_b);
	/* Transition scratch UAV -> COPY_SOURCE, destination texture -> COPY_DEST, CopyTextureRegion */
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_SOURCE);
	CTIL_N(host_dx12p_image_use)(image, 3);
	flush_pending_barriers();
	memset(&dst, 0, sizeof dst);
	dst.pResource = t->res;
	dst.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	dst.SubresourceIndex = level + layer * t->levels;
	memset(&src, 0, sizeof src);
	src.pResource = P.detile_buf;
	src.Type = D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT;
	src.PlacedFootprint.Offset = dst_byte_off;
	src.PlacedFootprint.Footprint.Format = t->fmt;
	src.PlacedFootprint.Footprint.Width = fp_w;
	src.PlacedFootprint.Footprint.Height = fp_h;
	src.PlacedFootprint.Footprint.Depth = d;
	src.PlacedFootprint.Footprint.RowPitch = dst_row_pitch;
	dx12r_copy_texture_region(P.cl, &dst, x, y, z, &src, NULL);
	/* Return scratch COPY_SOURCE -> UNORDERED_ACCESS for next detile */
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

/* Detile block-linear source bytes directly from persistent SSBO into a 2D/3D color or single-plane depth
   texture via P.detile_buf + shared grvdxil detile PSO, avoiding GPU -> CPU -> GPU round-trips. */
uint32_t CTIL_N(host_dx12p_detile_ssbo_to_tex)(uint64_t pso, uint32_t hdr_up_off, uint32_t src_ssbo_off,
	uint32_t src_bytes, uint32_t cbv_off, uint32_t dst_byte_off, uint32_t gx, uint32_t gy, uint32_t image,
	uint32_t level, uint32_t layer, uint32_t width, uint32_t height, uint32_t depth)
{
	struct dx12p_target *t;
	DXGI_FORMAT copy_fmt;
	uint32_t d, bw = 1, bh = 1, bbytes = 4, row_blocks, row_count, src_row_bytes, dst_row_pitch;
	uint32_t fp_w, fp_h;
	uint64_t src_total, total_bytes;
	D3D12_RESOURCE_BARRIER uav_b;
	D3D12_TEXTURE_COPY_LOCATION dst, src;
	if (!P.open || !pso || !P.detile_buf || !P.detile_rs || !P.upload_buf || !P.ssbo_buf ||
	    image == 0u || image > P.nimg || !P.img[image - 1u].res ||
	    width == 0u || height == 0u || src_bytes == 0u || gx == 0u || gy == 0u ||
	    (dst_byte_off & 511u) != 0u || (cbv_off & 255u) != 0u ||
	    (uint64_t)hdr_up_off + 64ull > P.upload_size || (uint64_t)cbv_off + 256ull > P.upload_size ||
	    (uint64_t)src_ssbo_off + (uint64_t)src_bytes > P.limits.ssbo)
		return 0;
	src_total = 64ull + (uint64_t)src_bytes;
	if (src_total > (uint64_t)dst_byte_off)
		return 0;
	t = &P.img[image - 1u];
	if (level >= t->levels || level >= 32u || layer >= t->layers)
		return 0;
	d = ((t->flags & 2u) || t->d > 1u) ? (depth ? depth : 1u) : 1u;
	{
		uint32_t mw = (t->w >> level) ? (t->w >> level) : 1u;
		uint32_t mh = (t->h >> level) ? (t->h >> level) : 1u;
		uint32_t md = (t->d >> level) ? (t->d >> level) : 1u;
		if (width > mw || height > mh || d > md)
			return 0;
	}
	if (t->is_depth) {
		D3D12_RESOURCE_DESC box_rd;
		D3D12_PLACED_SUBRESOURCE_FOOTPRINT fp;
		UINT num_rows = 0;
		UINT64 rb64 = 0, tb64 = 0;
		if (t->fmt != DXGI_FORMAT_R16_TYPELESS && t->fmt != DXGI_FORMAT_D16_UNORM &&
		    t->fmt != DXGI_FORMAT_R32_TYPELESS && t->fmt != DXGI_FORMAT_D32_FLOAT)
			return 0;
		box_rd = ID3D12Resource_GetDesc(t->res);
		box_rd.Width = width;
		box_rd.Height = height;
		box_rd.DepthOrArraySize = 1;
		box_rd.MipLevels = 1;
		ID3D12Device_GetCopyableFootprints(P.dev, &box_rd, 0u, 1, 0, &fp, &num_rows, &rb64, &tb64);
		copy_fmt = fp.Footprint.Format;
		bw = 1u;
		bh = 1u;
		bbytes = depth_copy_bytes(t->fmt, 0u);
	} else {
		if (is_typeless_format(t->fmt))
			return 0;
		copy_fmt = t->fmt;
		format_block_info(t->fmt, &bw, &bh, &bbytes);
	}
	if (bw == 0u || bh == 0u || bbytes == 0u)
		return 0;
	row_blocks = (width + bw - 1u) / bw;
	row_count = (height + bh - 1u) / bh;
	src_row_bytes = row_blocks * bbytes;
	dst_row_pitch = (src_row_bytes + 255u) & ~255u;
	total_bytes = (uint64_t)dst_row_pitch * (uint64_t)row_count * (uint64_t)d;
	if ((uint64_t)dst_byte_off + total_bytes > DX12P_DETILE_BYTES)
		return 0;
	fp_w = (bw > 1u) ? (row_blocks * bw) : width;
	fp_h = (bh > 1u) ? (row_count * bh) : height;

	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.detile_buf || !P.ssbo_buf || !t->res) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	if (P.ssbo_state != D3D12_RESOURCE_STATE_COPY_SOURCE) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_COPY_SOURCE);
		P.ssbo_state = D3D12_RESOURCE_STATE_COPY_SOURCE;
	}
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_DEST);
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.detile_buf, 0, P.upload_buf, hdr_up_off, 64u);
	dx12r_copy_buffer_region(P.cl, P.detile_buf, 64u, P.ssbo_buf, src_ssbo_off, src_bytes);
	queue_transition_barrier(P.ssbo_buf, D3D12_RESOURCE_STATE_COPY_SOURCE, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	flush_pending_barriers();
	dx12r_set_cmp_rs(P.cl, P.detile_rs);
	CTIL_N(dx12_cmd_set_pso_locked)(P.cl, pso);
	dx12r_set_cmp_root_cbv(P.cl, 0, P.upload_gpu_va + cbv_off);
	dx12r_set_cmp_root_uav(P.cl, 1, P.detile_gpu_va);
	dx12r_dispatch(P.cl, gx, gy, 1);
	memset(&uav_b, 0, sizeof uav_b);
	uav_b.Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
	uav_b.UAV.pResource = P.detile_buf;
	dx12r_resource_barrier(P.cl, 1, &uav_b);
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_SOURCE);
	if (t->state != D3D12_RESOURCE_STATE_COPY_DEST)
		transition_target(t, D3D12_RESOURCE_STATE_COPY_DEST);
	flush_pending_barriers();
	memset(&dst, 0, sizeof dst);
	dst.pResource = t->res;
	dst.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	dst.SubresourceIndex = level + layer * t->levels;
	memset(&src, 0, sizeof src);
	src.pResource = P.detile_buf;
	src.Type = D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT;
	src.PlacedFootprint.Offset = dst_byte_off;
	src.PlacedFootprint.Footprint.Format = copy_fmt;
	src.PlacedFootprint.Footprint.Width = fp_w;
	src.PlacedFootprint.Footprint.Height = fp_h;
	src.PlacedFootprint.Footprint.Depth = d;
	src.PlacedFootprint.Footprint.RowPitch = dst_row_pitch;
	dx12r_copy_texture_region(P.cl, &dst, 0, 0, 0, &src, NULL);
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	transition_target(t, D3D12_RESOURCE_STATE_PIXEL_SHADER_RESOURCE |
			     D3D12_RESOURCE_STATE_NON_PIXEL_SHADER_RESOURCE);
	flush_pending_barriers();
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

uint32_t CTIL_N(host_dx12p_detile_dispatch_ssbo)(uint64_t pso, uint32_t hdr_up_off, uint32_t src_ssbo_off,
	uint32_t src_bytes, uint32_t dst_ssbo_off, uint32_t dst_bytes, uint32_t cbv_off, uint32_t dst_byte_off,
	uint32_t gx, uint32_t gy, uint32_t preserve_dst)
{
	D3D12_RESOURCE_BARRIER uav_b;
	uint64_t src_total;
	if (!P.open || !pso || !P.detile_buf || !P.detile_rs || !P.upload_buf || !P.ssbo_buf ||
	    src_bytes == 0u || dst_bytes == 0u || gx == 0u || gy == 0u || (dst_byte_off & 15u) != 0u ||
	    (cbv_off & 255u) != 0u || (uint64_t)hdr_up_off + 64u > P.upload_size ||
	    (uint64_t)cbv_off + 256u > P.upload_size ||
	    (uint64_t)src_ssbo_off + src_bytes > P.limits.ssbo ||
	    (uint64_t)dst_ssbo_off + dst_bytes > P.limits.ssbo)
		return 0;
	src_total = (64ull + (uint64_t)src_bytes + 3ull) & ~3ull;
	if (src_total > (uint64_t)dst_byte_off || (uint64_t)dst_byte_off + (uint64_t)dst_bytes > DX12P_DETILE_BYTES)
		return 0;

	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.detile_buf || !P.ssbo_buf) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	/* Stage 64B header from upload ring and source (plus optional preserved dst) from persistent SSBO into detile scratch */
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_DEST);
	if (P.ssbo_state != D3D12_RESOURCE_STATE_COPY_SOURCE) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_COPY_SOURCE);
		P.ssbo_state = D3D12_RESOURCE_STATE_COPY_SOURCE;
	}
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.detile_buf, 0, P.upload_buf, hdr_up_off, 64u);
	dx12r_copy_buffer_region(P.cl, P.detile_buf, 64u, P.ssbo_buf, src_ssbo_off, src_bytes);
	if (preserve_dst)
		dx12r_copy_buffer_region(P.cl, P.detile_buf, dst_byte_off, P.ssbo_buf, dst_ssbo_off,
			dst_bytes);
	/* Dispatch grvdxil detile/retile compute shader on detile scratch */
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	dx12r_set_cmp_rs(P.cl, P.detile_rs);
	CTIL_N(dx12_cmd_set_pso_locked)(P.cl, pso);
	dx12r_set_cmp_root_cbv(P.cl, 0, P.upload_gpu_va + cbv_off);
	dx12r_set_cmp_root_uav(P.cl, 1, P.detile_gpu_va);
	dx12r_dispatch(P.cl, gx, gy, 1);
	memset(&uav_b, 0, sizeof uav_b);
	uav_b.Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
	uav_b.UAV.pResource = P.detile_buf;
	dx12r_resource_barrier(P.cl, 1, &uav_b);
	/* Copy transformed output back into persistent SSBO destination */
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_SOURCE);
	if (P.ssbo_state != D3D12_RESOURCE_STATE_COPY_DEST) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_COPY_DEST);
		P.ssbo_state = D3D12_RESOURCE_STATE_COPY_DEST;
	}
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.ssbo_buf, dst_ssbo_off, P.detile_buf, dst_byte_off,
		dst_bytes);
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	flush_pending_barriers();
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

uint32_t CTIL_N(host_dx12p_dma_dispatch_ssbo)(uint64_t pso, uint32_t hdr_up_off, uint32_t hdr_bytes,
	uint32_t src_ssbo_off, uint32_t src_bytes, uint32_t dst_ssbo_off, uint32_t dst_bytes, uint32_t cbv_off,
	uint32_t dst_byte_off, uint32_t gx, uint32_t gy, uint32_t preserve_dst)
{
	D3D12_RESOURCE_BARRIER uav_b;
	uint64_t src_total;
	if (!P.open || !pso || !P.detile_buf || !P.detile_rs || !P.upload_buf || !P.ssbo_buf ||
	    hdr_bytes == 0u || (hdr_bytes & 15u) != 0u || dst_bytes == 0u || gx == 0u || gy == 0u ||
	    (dst_byte_off & 15u) != 0u || (cbv_off & 255u) != 0u ||
	    (uint64_t)hdr_up_off + (uint64_t)hdr_bytes > P.upload_size ||
	    (uint64_t)cbv_off + 256ull > P.upload_size ||
	    (src_bytes > 0u && (uint64_t)src_ssbo_off + (uint64_t)src_bytes > P.limits.ssbo) ||
	    (uint64_t)dst_ssbo_off + (uint64_t)dst_bytes > P.limits.ssbo)
		return 0;
	src_total = ((uint64_t)hdr_bytes + (uint64_t)src_bytes + 3ull) & ~3ull;
	if (src_total > (uint64_t)dst_byte_off || (uint64_t)dst_byte_off + (uint64_t)dst_bytes > DX12P_DETILE_BYTES)
		return 0;

	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.detile_buf || !P.ssbo_buf) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	/* Stage header from upload ring and optional source / preserved dst from persistent SSBO into detile scratch */
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_DEST);
	if ((src_bytes > 0u || preserve_dst) && P.ssbo_state != D3D12_RESOURCE_STATE_COPY_SOURCE) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_COPY_SOURCE);
		P.ssbo_state = D3D12_RESOURCE_STATE_COPY_SOURCE;
	}
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.detile_buf, 0, P.upload_buf, hdr_up_off, hdr_bytes);
	if (src_bytes > 0u)
		dx12r_copy_buffer_region(P.cl, P.detile_buf, hdr_bytes, P.ssbo_buf, src_ssbo_off,
			src_bytes);
	if (preserve_dst)
		dx12r_copy_buffer_region(P.cl, P.detile_buf, dst_byte_off, P.ssbo_buf, dst_ssbo_off,
			dst_bytes);
	/* Dispatch shared grvdxil DMA compute shader on detile scratch */
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	dx12r_set_cmp_rs(P.cl, P.detile_rs);
	CTIL_N(dx12_cmd_set_pso_locked)(P.cl, pso);
	dx12r_set_cmp_root_cbv(P.cl, 0, P.upload_gpu_va + cbv_off);
	dx12r_set_cmp_root_uav(P.cl, 1, P.detile_gpu_va);
	dx12r_dispatch(P.cl, gx, gy, 1);
	memset(&uav_b, 0, sizeof uav_b);
	uav_b.Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
	uav_b.UAV.pResource = P.detile_buf;
	dx12r_resource_barrier(P.cl, 1, &uav_b);
	/* Copy result back into persistent SSBO destination */
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_SOURCE);
	if (P.ssbo_state != D3D12_RESOURCE_STATE_COPY_DEST) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_COPY_DEST);
		P.ssbo_state = D3D12_RESOURCE_STATE_COPY_DEST;
	}
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.ssbo_buf, dst_ssbo_off, P.detile_buf, dst_byte_off,
		dst_bytes);
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	flush_pending_barriers();
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

static int dx12p_readback_lock_begin(void)
{
	CTIL_N(dx12_cmd_lock)();
	if (!P.open || (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) || !P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	return 1;
}

uint32_t CTIL_N(host_dx12p_detile_dispatch_readback)(uint64_t pso, uint32_t upload_off, uint32_t src_total_bytes,
	uint32_t cbv_off, uint32_t dst_byte_off, uint32_t dst_bytes, uint32_t gx, uint32_t gy, uint32_t preserve_dst,
	uint32_t dst_up_off)
{
	D3D12_RESOURCE_BARRIER uav_b;
	uint64_t need_cap;
	if (!P.open || !pso || !P.detile_buf || !P.detile_rs || !P.upload_buf ||
	    src_total_bytes == 0u || dst_bytes == 0u || gx == 0u || gy == 0u ||
	    (dst_byte_off & 15u) != 0u || (cbv_off & 255u) != 0u ||
	    (uint64_t)upload_off + src_total_bytes > P.upload_size ||
	    (uint64_t)cbv_off + 256u > P.upload_size ||
	    (preserve_dst && (uint64_t)dst_up_off + dst_bytes > P.upload_size) ||
	    src_total_bytes > dst_byte_off ||
	    (uint64_t)dst_byte_off + (uint64_t)dst_bytes > DX12P_DETILE_BYTES)
		return 0;
	if (P.wb_pending && P.wb_fence_val > 0) {
		wait_fence_value(P.wb_fence_val);
		finish_pending_wb();
	}
	if (P.wb_pending && P.wb_fence_val == 0)
		return 0;
	need_cap = dst_bytes > P.limits.writeback ? dst_bytes : P.limits.writeback;
	if (ensure_wb_staging(need_cap) != 0)
		return 0;

	if (!dx12p_readback_lock_begin())
		return 0;
	if (!P.detile_buf || !P.wb_staging) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_DEST);
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.detile_buf, 0, P.upload_buf, upload_off, src_total_bytes);
	if (preserve_dst)
		dx12r_copy_buffer_region(P.cl, P.detile_buf, dst_byte_off, P.upload_buf, dst_up_off,
			dst_bytes);
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	dx12r_set_cmp_rs(P.cl, P.detile_rs);
	CTIL_N(dx12_cmd_set_pso_locked)(P.cl, pso);
	dx12r_set_cmp_root_cbv(P.cl, 0, P.upload_gpu_va + cbv_off);
	dx12r_set_cmp_root_uav(P.cl, 1, P.detile_gpu_va);
	dx12r_dispatch(P.cl, gx, gy, 1);
	memset(&uav_b, 0, sizeof uav_b);
	uav_b.Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
	uav_b.UAV.pResource = P.detile_buf;
	dx12r_resource_barrier(P.cl, 1, &uav_b);
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_SOURCE);
	flush_pending_barriers();
	P.wb_direct_ssbo = 0;
	dx12r_copy_buffer_region(P.cl, P.wb_staging, 0, P.detile_buf, dst_byte_off, dst_bytes);
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	flush_pending_barriers();
	P.wb_entries[0].fp_off = 0;
	P.wb_entries[0].total_bytes = dst_bytes;
	P.wb_entries[0].off = 0;
	P.wb_entries[0].w = dst_bytes;
	P.wb_entries[0].h = 1;
	P.wb_entries[0].texel_bytes = 1;
	P.wb_entries[0].pitch = dst_bytes;
	P.wb_count = 1;
	P.wb_stage_used = dst_bytes;
	P.wb_pending = 1;
	P.wb_fence_val = 0;
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

#define DX12P_NVDEC_SLOTS 4u
#define DX12P_NVDEC_SLOT_BYTES (4u * 1024u * 1024u)
#define DX12P_NVDEC_VA_MASK 0x7FFFFFFFFFULL

static int dx12p_ensure_nvdec_buf_unlocked(void)
{
	ID3D12Resource *nb = NULL;
	AcquireSRWLockExclusive(&dx12_nvdec_lock);
	if (P.nvdec_buf) {
		ReleaseSRWLockExclusive(&dx12_nvdec_lock);
		return 1;
	}
	ReleaseSRWLockExclusive(&dx12_nvdec_lock);
	if (!P.open || !P.dev)
		return 0;
	if (create_committed_buf((UINT64)DX12P_NVDEC_SLOTS * DX12P_NVDEC_SLOT_BYTES,
				 D3D12_HEAP_TYPE_DEFAULT, D3D12_RESOURCE_STATE_COMMON, &nb) != 0)
		return 0;
	AcquireSRWLockExclusive(&dx12_nvdec_lock);
	if (!P.nvdec_buf) {
		P.nvdec_buf = nb;
		P.nvdec_state = D3D12_RESOURCE_STATE_COMMON;
		nb = NULL;
	}
	ReleaseSRWLockExclusive(&dx12_nvdec_lock);
	if (nb)
		ID3D12Resource_Release(nb);
	return 1;
}

static void transition_nvdec_buf(D3D12_RESOURCE_STATES dst_state)
{
	D3D12_RESOURCE_BARRIER b;
	if (!P.nvdec_buf || P.nvdec_state == dst_state)
		return;
	memset(&b, 0, sizeof b);
	b.Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
	b.Transition.pResource = P.nvdec_buf;
	b.Transition.StateBefore = P.nvdec_state;
	b.Transition.StateAfter = dst_state;
	b.Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
	dx12r_resource_barrier(P.cl, 1, &b);
	P.nvdec_state = dst_state;
}

uint32_t CTIL_N(host_dx12p_nvdec_publish)(uint64_t luma_ea, uint32_t luma_lim, uint64_t chroma_ea, uint32_t chroma_lim,
	uint32_t y_pitch, uint32_t uv_pitch, uint32_t bh, uint32_t ch, uint32_t up_y_off, uint32_t up_uv_off)
{
	uint64_t yva = luma_ea & DX12P_NVDEC_VA_MASK;
	uint64_t uva = chroma_ea & DX12P_NVDEC_VA_MASK;
	uint32_t uv_rel = (luma_lim + 15u) & ~15u;
	uint32_t idx, i, gen;
	if (!P.open || !P.upload_buf || !luma_ea || !chroma_ea || !luma_lim || !chroma_lim ||
	    (uint64_t)uv_rel + (uint64_t)chroma_lim > DX12P_NVDEC_SLOT_BYTES ||
	    (uint64_t)up_y_off + luma_lim > P.upload_size ||
	    (uint64_t)up_uv_off + chroma_lim > P.upload_size)
		return 0u;
	if (!dx12p_ensure_nvdec_buf_unlocked())
		return 0u;
	CTIL_N(dx12_cmd_lock)();
	if (!P.open) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	if (!P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	AcquireSRWLockExclusive(&dx12_nvdec_lock);
	if (!P.nvdec_buf) {
		ReleaseSRWLockExclusive(&dx12_nvdec_lock);
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	idx = DX12P_NVDEC_SLOTS;
	for (i = 0; i < DX12P_NVDEC_SLOTS; i++) {
		if (P.nvdec_slots[i].valid && P.nvdec_slots[i].luma_ea == yva && P.nvdec_slots[i].chroma_ea == uva) {
			idx = i;
			break;
		}
	}
	if (idx >= DX12P_NVDEC_SLOTS) {
		idx = P.nvdec_next % DX12P_NVDEC_SLOTS;
		P.nvdec_next++;
	}
	gen = ++P.nvdec_gen_ctr;
	if (!gen)
		gen = ++P.nvdec_gen_ctr;
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	transition_nvdec_buf(D3D12_RESOURCE_STATE_COPY_DEST);
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.nvdec_buf, (UINT64)idx * DX12P_NVDEC_SLOT_BYTES,
		P.upload_buf, up_y_off, luma_lim);
	dx12r_copy_buffer_region(P.cl, P.nvdec_buf, (UINT64)idx * DX12P_NVDEC_SLOT_BYTES + uv_rel,
		P.upload_buf, up_uv_off, chroma_lim);
	transition_nvdec_buf(D3D12_RESOURCE_STATE_COPY_SOURCE);
	flush_pending_barriers();
	P.nvdec_slots[idx].valid = 1u;
	P.nvdec_slots[idx].luma_ea = yva;
	P.nvdec_slots[idx].luma_lim = luma_lim;
	P.nvdec_slots[idx].chroma_ea = uva;
	P.nvdec_slots[idx].chroma_lim = chroma_lim;
	P.nvdec_slots[idx].y_bytes = luma_lim;
	P.nvdec_slots[idx].uv_bytes = chroma_lim;
	P.nvdec_slots[idx].y_pitch = y_pitch;
	P.nvdec_slots[idx].uv_pitch = uv_pitch;
	P.nvdec_slots[idx].bh = bh;
	P.nvdec_slots[idx].gen = gen;
	P.nvdec_slots[idx].ch = ch;
	P.nvdec_slots[idx].uv_off = uv_rel;
	ReleaseSRWLockExclusive(&dx12_nvdec_lock);
	CTIL_N(dx12_cmd_unlock)();
	return idx + 1u;
}

uint32_t CTIL_N(host_dx12p_nvdec_find)(uint64_t luma_ea, uint64_t chroma_ea)
{
	uint64_t yva = luma_ea & DX12P_NVDEC_VA_MASK;
	uint64_t uva = chroma_ea & DX12P_NVDEC_VA_MASK;
	uint32_t i, res = 0u;
	if (!P.open || !luma_ea || !chroma_ea)
		return 0u;
	AcquireSRWLockExclusive(&dx12_nvdec_lock);
	if (P.nvdec_buf) {
		for (i = 0; i < DX12P_NVDEC_SLOTS; i++) {
			if (P.nvdec_slots[i].valid && P.nvdec_slots[i].luma_ea == yva &&
			    P.nvdec_slots[i].chroma_ea == uva) {
				res = i + 1u;
				break;
			}
		}
	}
	ReleaseSRWLockExclusive(&dx12_nvdec_lock);
	return res;
}

uint32_t CTIL_N(host_dx12p_nvdec_info)(uint32_t slot1, uint32_t field)
{
	uint32_t idx, res = 0u;
	if (!slot1 || slot1 > DX12P_NVDEC_SLOTS)
		return 0u;
	idx = slot1 - 1u;
	AcquireSRWLockExclusive(&dx12_nvdec_lock);
	if (P.nvdec_slots[idx].valid) {
		switch (field) {
		case 0u: res = P.nvdec_slots[idx].y_bytes; break;
		case 1u: res = P.nvdec_slots[idx].uv_bytes; break;
		case 2u: res = P.nvdec_slots[idx].y_pitch; break;
		case 3u: res = P.nvdec_slots[idx].uv_pitch; break;
		case 4u: res = P.nvdec_slots[idx].bh; break;
		case 5u: res = P.nvdec_slots[idx].gen; break;
		default: res = 0u; break;
		}
	}
	ReleaseSRWLockExclusive(&dx12_nvdec_lock);
	return res;
}

uint32_t CTIL_N(host_dx12p_nvdec_invalidate_va)(uint64_t va, uint64_t bytes)
{
	uint64_t w0 = va & DX12P_NVDEC_VA_MASK;
	uint64_t w1 = bytes > (0xFFFFFFFFFFFFFFFFULL - w0) ? 0xFFFFFFFFFFFFFFFFULL : (w0 + bytes);
	uint32_t i, n = 0u;
	if (!va || !bytes)
		return 0u;
	AcquireSRWLockExclusive(&dx12_nvdec_lock);
	for (i = 0; i < DX12P_NVDEC_SLOTS; i++) {
		if (!P.nvdec_slots[i].valid)
			continue;
		uint64_t y0 = P.nvdec_slots[i].luma_ea;
		uint64_t y1 = y0 + P.nvdec_slots[i].luma_lim;
		uint64_t u0 = P.nvdec_slots[i].chroma_ea;
		uint64_t u1 = u0 + P.nvdec_slots[i].chroma_lim;
		if ((w0 < y1 && y0 < w1) || (w0 < u1 && u0 < w1)) {
			P.nvdec_slots[i].valid = 0u;
			n++;
		}
	}
	ReleaseSRWLockExclusive(&dx12_nvdec_lock);
	return n;
}

void CTIL_N(host_dx12p_nvdec_invalidate_ch)(uint32_t ch)
{
	uint32_t i;
	AcquireSRWLockExclusive(&dx12_nvdec_lock);
	for (i = 0; i < DX12P_NVDEC_SLOTS; i++) {
		if (ch == 0xFFFFFFFFu || P.nvdec_slots[i].ch == ch)
			P.nvdec_slots[i].valid = 0u;
	}
	ReleaseSRWLockExclusive(&dx12_nvdec_lock);
}

uint32_t CTIL_N(host_dx12p_detile_dispatch_readback_nvdec)(uint64_t pso, uint32_t hdr_up_off, uint32_t hdr_bytes,
	uint32_t cbv_off, uint32_t slot1, uint64_t luma_ea, uint64_t chroma_ea, uint32_t gen,
	uint32_t src_y_byte_off, uint32_t src_uv_byte_off, uint32_t dst_byte_off, uint32_t dst_bytes,
	uint32_t gx, uint32_t gy, uint32_t preserve_dst, uint32_t dst_up_off)
{
	D3D12_RESOURCE_BARRIER uav_b;
	uint64_t yva = luma_ea & DX12P_NVDEC_VA_MASK;
	uint64_t uva = chroma_ea & DX12P_NVDEC_VA_MASK;
	uint64_t need_cap;
	uint32_t idx, y_bytes, uv_bytes, uv_off;
	if (!P.open || !pso || !P.detile_buf || !P.detile_rs || !P.upload_buf ||
	    !slot1 || slot1 > DX12P_NVDEC_SLOTS || !gen ||
	    hdr_bytes == 0u || dst_bytes == 0u || gx == 0u || gy == 0u ||
	    (dst_byte_off & 15u) != 0u || (cbv_off & 255u) != 0u ||
	    (uint64_t)hdr_up_off + hdr_bytes > P.upload_size ||
	    (uint64_t)cbv_off + 256u > P.upload_size ||
	    (preserve_dst && (uint64_t)dst_up_off + dst_bytes > P.upload_size) ||
	    hdr_bytes > src_y_byte_off ||
	    (uint64_t)dst_byte_off + (uint64_t)dst_bytes > DX12P_DETILE_BYTES)
		return 0u;
	idx = slot1 - 1u;
	if (P.wb_pending && P.wb_fence_val > 0) {
		wait_fence_value(P.wb_fence_val);
		finish_pending_wb();
	}
	if (P.wb_pending && P.wb_fence_val == 0)
		return 0u;
	need_cap = dst_bytes > P.limits.writeback ? dst_bytes : P.limits.writeback;
	if (ensure_wb_staging(need_cap) != 0)
		return 0u;

	if (!dx12p_readback_lock_begin())
		return 0u;
	if (!P.detile_buf || !P.wb_staging) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	AcquireSRWLockExclusive(&dx12_nvdec_lock);
	if (!P.nvdec_buf || !P.nvdec_slots[idx].valid ||
	    P.nvdec_slots[idx].luma_ea != yva || P.nvdec_slots[idx].chroma_ea != uva ||
	    P.nvdec_slots[idx].gen != gen ||
	    (uint64_t)src_y_byte_off + P.nvdec_slots[idx].y_bytes > dst_byte_off ||
	    (uint64_t)src_uv_byte_off + P.nvdec_slots[idx].uv_bytes > dst_byte_off) {
		ReleaseSRWLockExclusive(&dx12_nvdec_lock);
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	y_bytes = P.nvdec_slots[idx].y_bytes;
	uv_bytes = P.nvdec_slots[idx].uv_bytes;
	uv_off = P.nvdec_slots[idx].uv_off;
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_DEST);
	transition_nvdec_buf(D3D12_RESOURCE_STATE_COPY_SOURCE);
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.detile_buf, 0, P.upload_buf, hdr_up_off, hdr_bytes);
	dx12r_copy_buffer_region(P.cl, P.detile_buf, src_y_byte_off, P.nvdec_buf,
		(UINT64)idx * DX12P_NVDEC_SLOT_BYTES, y_bytes);
	dx12r_copy_buffer_region(P.cl, P.detile_buf, src_uv_byte_off, P.nvdec_buf,
		(UINT64)idx * DX12P_NVDEC_SLOT_BYTES + uv_off, uv_bytes);
	ReleaseSRWLockExclusive(&dx12_nvdec_lock);
	if (preserve_dst)
		dx12r_copy_buffer_region(P.cl, P.detile_buf, dst_byte_off, P.upload_buf, dst_up_off,
			dst_bytes);
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	dx12r_set_cmp_rs(P.cl, P.detile_rs);
	CTIL_N(dx12_cmd_set_pso_locked)(P.cl, pso);
	dx12r_set_cmp_root_cbv(P.cl, 0, P.upload_gpu_va + cbv_off);
	dx12r_set_cmp_root_uav(P.cl, 1, P.detile_gpu_va);
	dx12r_dispatch(P.cl, gx, gy, 1);
	memset(&uav_b, 0, sizeof uav_b);
	uav_b.Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
	uav_b.UAV.pResource = P.detile_buf;
	dx12r_resource_barrier(P.cl, 1, &uav_b);
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_SOURCE);
	flush_pending_barriers();
	P.wb_direct_ssbo = 0;
	dx12r_copy_buffer_region(P.cl, P.wb_staging, 0, P.detile_buf, dst_byte_off, dst_bytes);
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	flush_pending_barriers();
	P.wb_entries[0].fp_off = 0;
	P.wb_entries[0].total_bytes = dst_bytes;
	P.wb_entries[0].off = 0;
	P.wb_entries[0].w = dst_bytes;
	P.wb_entries[0].h = 1;
	P.wb_entries[0].texel_bytes = 1;
	P.wb_entries[0].pitch = dst_bytes;
	P.wb_count = 1;
	P.wb_stage_used = dst_bytes;
	P.wb_pending = 1;
	P.wb_fence_val = 0;
	CTIL_N(dx12_cmd_unlock)();
	return 1u;
}

uint32_t CTIL_N(host_dx12p_rtwb_dispatch)(uint64_t pso, uint32_t image, uint32_t width, uint32_t height,
	uint32_t d_hbpp, uint32_t s_hbpp, uint32_t hdr_up_off, uint32_t cbv_off, uint32_t src_off, uint32_t src_pitch,
	uint32_t aux_off, uint32_t aux_pitch, uint32_t dst_off, uint32_t dst_bytes, uint32_t gx, uint32_t gy)
{
	struct dx12p_target *t;
	D3D12_RESOURCE_DESC rd, tile_rd;
	D3D12_PLACED_SUBRESOURCE_FOOTPRINT fp0, fp1;
	D3D12_TEXTURE_COPY_LOCATION dst_loc, src_loc;
	D3D12_RESOURCE_BARRIER uav_b;
	D3D12_BOX box;
	D3D12_RESOURCE_STATES prev;
	UINT num_rows = 0;
	UINT64 row_bytes = 0, total0 = 0, total1 = 0, need_cap;
	if (!P.open || !pso || !P.detile_buf || !P.detile_rs || !P.upload_buf ||
	    image == 0u || image > P.nimg || !P.img[image - 1u].res ||
	    width == 0u || height == 0u || d_hbpp == 0u || dst_bytes == 0u || gx == 0u || gy == 0u)
		return 0;
	if ((cbv_off & 255u) != 0u || (uint64_t)cbv_off + 256ull > P.upload_size ||
	    (uint64_t)hdr_up_off + 64ull > P.upload_size ||
	    (src_off & (D3D12_TEXTURE_DATA_PLACEMENT_ALIGNMENT - 1u)) != 0u ||
	    (dst_off & 3u) != 0u ||
	    (uint64_t)dst_off + (uint64_t)dst_bytes > DX12P_DETILE_BYTES)
		return 0;
	t = &P.img[image - 1u];
	if (width > t->w || height > t->h)
		return 0;
	rd = ID3D12Resource_GetDesc(t->res);
	tile_rd = rd;
	tile_rd.Width = width;
	tile_rd.Height = height;
	tile_rd.DepthOrArraySize = 1;
	tile_rd.MipLevels = 1;
	ID3D12Device_GetCopyableFootprints(P.dev, &tile_rd, 0u, 1, 0, &fp0, &num_rows, &row_bytes, &total0);
	if (total0 == 0 || fp0.Footprint.RowPitch != src_pitch ||
	    (uint64_t)src_off + total0 > (s_hbpp ? (uint64_t)aux_off : (uint64_t)dst_off))
		return 0;
	if (s_hbpp > 0u) {
		if ((aux_off & (D3D12_TEXTURE_DATA_PLACEMENT_ALIGNMENT - 1u)) != 0u)
			return 0;
		ID3D12Device_GetCopyableFootprints(P.dev, &tile_rd, 1u, 1, 0, &fp1, &num_rows, &row_bytes, &total1);
		if (total1 == 0 || fp1.Footprint.RowPitch != aux_pitch ||
		    (uint64_t)aux_off + total1 > (uint64_t)dst_off)
			return 0;
	}
	if (P.wb_pending && P.wb_fence_val > 0) {
		wait_fence_value(P.wb_fence_val);
		finish_pending_wb();
	}
	if (P.wb_pending && P.wb_fence_val == 0)
		return 0;
	need_cap = dst_bytes > P.limits.writeback ? dst_bytes : P.limits.writeback;
	if (ensure_wb_staging(need_cap) != 0)
		return 0;

	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.detile_buf || !P.wb_staging || !t->res) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	prev = t->state;
	transition_target(t, D3D12_RESOURCE_STATE_COPY_SOURCE);
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_DEST);
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.detile_buf, 0, P.upload_buf, hdr_up_off, 64u);
	box.left = 0;
	box.top = 0;
	box.front = 0;
	box.right = width;
	box.bottom = height;
	box.back = 1;
	memset(&dst_loc, 0, sizeof dst_loc);
	dst_loc.pResource = P.detile_buf;
	dst_loc.Type = D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT;
	dst_loc.PlacedFootprint = fp0;
	dst_loc.PlacedFootprint.Offset = src_off;
	memset(&src_loc, 0, sizeof src_loc);
	src_loc.pResource = t->res;
	src_loc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	src_loc.SubresourceIndex = 0u;
	dx12r_copy_texture_region(P.cl, &dst_loc, 0, 0, 0, &src_loc, &box);
	if (s_hbpp > 0u) {
		dst_loc.PlacedFootprint = fp1;
		dst_loc.PlacedFootprint.Offset = aux_off;
		src_loc.SubresourceIndex = t->levels * t->layers;
		dx12r_copy_texture_region(P.cl, &dst_loc, 0, 0, 0, &src_loc, &box);
	}
	transition_target(t, prev);
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	flush_pending_barriers();
	dx12r_set_cmp_rs(P.cl, P.detile_rs);
	CTIL_N(dx12_cmd_set_pso_locked)(P.cl, pso);
	dx12r_set_cmp_root_cbv(P.cl, 0, P.upload_gpu_va + cbv_off);
	dx12r_set_cmp_root_uav(P.cl, 1, P.detile_gpu_va);
	dx12r_dispatch(P.cl, gx, gy, 1);
	memset(&uav_b, 0, sizeof uav_b);
	uav_b.Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
	uav_b.UAV.pResource = P.detile_buf;
	dx12r_resource_barrier(P.cl, 1, &uav_b);
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_SOURCE);
	flush_pending_barriers();
	P.wb_direct_ssbo = 0;
	dx12r_copy_buffer_region(P.cl, P.wb_staging, 0, P.detile_buf, dst_off, dst_bytes);
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	flush_pending_barriers();
	P.wb_entries[0].fp_off = 0;
	P.wb_entries[0].total_bytes = dst_bytes;
	P.wb_entries[0].off = 0;
	P.wb_entries[0].w = dst_bytes;
	P.wb_entries[0].h = 1;
	P.wb_entries[0].texel_bytes = 1;
	P.wb_entries[0].pitch = dst_bytes;
	P.wb_count = 1;
	P.wb_stage_used = dst_bytes;
	P.wb_pending = 1;
	P.wb_fence_val = 0;
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

static int dx12p_ensure_idxrepack_locked(uint32_t slot)
{
	if (slot >= DX12P_IN_FLIGHT)
		return 0;
	if (!P.idxrepack_buf[slot]) {
		if (create_committed_buf(DX12P_DETILE_BYTES, D3D12_HEAP_TYPE_DEFAULT, D3D12_RESOURCE_STATE_COMMON,
					 &P.idxrepack_buf[slot]) != 0)
			return 0;
		P.idxrepack_gpu_va[slot] = ID3D12Resource_GetGPUVirtualAddress(P.idxrepack_buf[slot]);
		P.idxrepack_state[slot] = D3D12_RESOURCE_STATE_COMMON;
		P.idxrepack_used[slot] = 0u;
	}
	return 1;
}

static void so_transition_locked(uint32_t idx, D3D12_RESOURCE_STATES want)
{
	if (idx >= PRESENT_SO_BUFS || !P.so_bufs[idx].res)
		return;
	if (P.so_bufs[idx].state == want) {
		if (want == D3D12_RESOURCE_STATE_UNORDERED_ACCESS)
			queue_uav_barrier(P.so_bufs[idx].res);
		return;
	}
	queue_transition_barrier(P.so_bufs[idx].res, P.so_bufs[idx].state, want);
	P.so_bufs[idx].state = want;
}

uint32_t CTIL_N(host_dx12p_idxrepack_so_dispatch)(uint64_t pso, uint32_t hdr_upload_off,
	uint64_t so_gpu_va, uint32_t so_byte_off, uint32_t src_bytes,
	uint32_t cbv_off, uint32_t dst_byte_off, uint32_t out_bytes, uint32_t gx, uint32_t gy)
{
	D3D12_RESOURCE_BARRIER uav_b;
	uint32_t i, s, ring_off, so_idx = PRESENT_SO_BUFS;
	if (!P.open || !pso || !P.detile_buf || !P.detile_rs || !P.upload_buf || !so_gpu_va ||
	    src_bytes == 0u || out_bytes == 0u || gx == 0u || gy == 0u ||
	    (cbv_off & 255u) != 0u || (dst_byte_off & 15u) != 0u ||
	    (uint64_t)hdr_upload_off + 64ull > P.upload_size ||
	    (uint64_t)cbv_off + 256ull > P.upload_size ||
	    64ull + (uint64_t)src_bytes > (uint64_t)dst_byte_off ||
	    (uint64_t)dst_byte_off + (uint64_t)out_bytes > DX12P_DETILE_BYTES)
		return 0xFFFFFFFFu;

	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.detile_buf || !P.upload_buf) {
		CTIL_N(dx12_cmd_unlock)();
		return 0xFFFFFFFFu;
	}
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0xFFFFFFFFu;
	}
	if (!P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0xFFFFFFFFu;
	}
	for (i = 0; i < PRESENT_SO_BUFS; i++) {
		if (P.so_bufs[i].res && P.so_bufs[i].gpu_va == so_gpu_va) {
			so_idx = i;
			break;
		}
	}
	if (so_idx >= PRESENT_SO_BUFS ||
	    (uint64_t)so_byte_off + (uint64_t)src_bytes > P.so_bufs[so_idx].sz) {
		CTIL_N(dx12_cmd_unlock)();
		return 0xFFFFFFFFu;
	}
	s = P.slot;
	if (!dx12p_ensure_idxrepack_locked(s)) {
		CTIL_N(dx12_cmd_unlock)();
		return 0xFFFFFFFFu;
	}
	ring_off = (P.idxrepack_used[s] + 15u) & ~15u;
	if ((uint64_t)ring_off + (uint64_t)out_bytes > DX12P_DETILE_BYTES || ring_off >= 0x80000000u) {
		uint32_t rc = P.idxrepack_used[s] > 0u ? 0xFFFFFFFEu : 0xFFFFFFFFu;
		CTIL_N(dx12_cmd_unlock)();
		return rc;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	/* Copy 64B header from upload ring and GPU-resident SO source bytes into detile UAV scratch */
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_DEST);
	so_transition_locked(so_idx, D3D12_RESOURCE_STATE_COPY_SOURCE);
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.detile_buf, 0, P.upload_buf, hdr_upload_off, 64u);
	dx12r_copy_buffer_region(P.cl, P.detile_buf, 64u, P.so_bufs[so_idx].res,
		so_byte_off, src_bytes);
	/* Restore SO buffer to VB read state so direct VB bindings in the same draw stay valid */
	so_transition_locked(so_idx, D3D12_RESOURCE_STATE_VERTEX_AND_CONSTANT_BUFFER);
	flush_pending_barriers();
	/* Dispatch shared grvdxil idxrepack compute shader on detile scratch */
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	dx12r_set_cmp_rs(P.cl, P.detile_rs);
	CTIL_N(dx12_cmd_set_pso_locked)(P.cl, pso);
	dx12r_set_cmp_root_cbv(P.cl, 0, P.upload_gpu_va + cbv_off);
	dx12r_set_cmp_root_uav(P.cl, 1, P.detile_gpu_va);
	dx12r_dispatch(P.cl, gx, gy, 1);
	memset(&uav_b, 0, sizeof uav_b);
	uav_b.Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
	uav_b.UAV.pResource = P.detile_buf;
	dx12r_resource_barrier(P.cl, 1, &uav_b);
	/* Copy repacked vertices into per-slot GPU-resident ring and transition to GENERIC_READ */
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_SOURCE);
	if (P.idxrepack_state[s] != D3D12_RESOURCE_STATE_COPY_DEST) {
		queue_transition_barrier(P.idxrepack_buf[s], P.idxrepack_state[s], D3D12_RESOURCE_STATE_COPY_DEST);
		P.idxrepack_state[s] = D3D12_RESOURCE_STATE_COPY_DEST;
	}
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.idxrepack_buf[s], ring_off, P.detile_buf, dst_byte_off,
		out_bytes);
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	queue_transition_barrier(P.idxrepack_buf[s], P.idxrepack_state[s], D3D12_RESOURCE_STATE_GENERIC_READ);
	P.idxrepack_state[s] = D3D12_RESOURCE_STATE_GENERIC_READ;
	flush_pending_barriers();
	P.idxrepack_used[s] = ring_off + out_bytes;
	CTIL_N(dx12_cmd_unlock)();
	return ring_off;
}

uint32_t CTIL_N(host_dx12p_idxrepack_dispatch)(uint64_t pso, uint32_t upload_off, uint32_t src_total_bytes,
	uint32_t cbv_off, uint32_t dst_byte_off, uint32_t out_bytes, uint32_t gx, uint32_t gy)
{
	D3D12_RESOURCE_BARRIER uav_b;
	uint32_t s, ring_off;
	if (!P.open || !pso || !P.detile_buf || !P.detile_rs || !P.upload_buf ||
	    out_bytes == 0u || gx == 0u || gy == 0u || src_total_bytes < 64u ||
	    (cbv_off & 255u) != 0u || (dst_byte_off & 15u) != 0u ||
	    (uint64_t)upload_off + (uint64_t)src_total_bytes > P.upload_size ||
	    (uint64_t)cbv_off + 256u > P.upload_size ||
	    (uint64_t)src_total_bytes > (uint64_t)dst_byte_off ||
	    (uint64_t)dst_byte_off + (uint64_t)out_bytes > DX12P_DETILE_BYTES)
		return 0xFFFFFFFFu;

	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.detile_buf || !P.upload_buf) {
		CTIL_N(dx12_cmd_unlock)();
		return 0xFFFFFFFFu;
	}
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0xFFFFFFFFu;
	}
	if (!P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0xFFFFFFFFu;
	}
	s = P.slot;
	if (!dx12p_ensure_idxrepack_locked(s)) {
		CTIL_N(dx12_cmd_unlock)();
		return 0xFFFFFFFFu;
	}
	ring_off = (P.idxrepack_used[s] + 15u) & ~15u;
	if ((uint64_t)ring_off + (uint64_t)out_bytes > DX12P_DETILE_BYTES || ring_off >= 0x80000000u) {
		uint32_t rc = P.idxrepack_used[s] > 0u ? 0xFFFFFFFEu : 0xFFFFFFFFu;
		CTIL_N(dx12_cmd_unlock)();
		return rc;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	/* Copy 64B header + optional guest source bytes from upload ring into detile UAV scratch */
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_DEST);
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.detile_buf, 0, P.upload_buf, upload_off, src_total_bytes);
	/* Dispatch shared grvdxil idxrepack compute shader on detile scratch */
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	dx12r_set_cmp_rs(P.cl, P.detile_rs);
	CTIL_N(dx12_cmd_set_pso_locked)(P.cl, pso);
	dx12r_set_cmp_root_cbv(P.cl, 0, P.upload_gpu_va + cbv_off);
	dx12r_set_cmp_root_uav(P.cl, 1, P.detile_gpu_va);
	dx12r_dispatch(P.cl, gx, gy, 1);
	memset(&uav_b, 0, sizeof uav_b);
	uav_b.Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
	uav_b.UAV.pResource = P.detile_buf;
	dx12r_resource_barrier(P.cl, 1, &uav_b);
	/* Copy repacked indices into per-slot GPU-resident index ring and transition to GENERIC_READ */
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_SOURCE);
	if (P.idxrepack_state[s] != D3D12_RESOURCE_STATE_COPY_DEST) {
		queue_transition_barrier(P.idxrepack_buf[s], P.idxrepack_state[s], D3D12_RESOURCE_STATE_COPY_DEST);
		P.idxrepack_state[s] = D3D12_RESOURCE_STATE_COPY_DEST;
	}
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.idxrepack_buf[s], ring_off, P.detile_buf, dst_byte_off,
		out_bytes);
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	queue_transition_barrier(P.idxrepack_buf[s], P.idxrepack_state[s], D3D12_RESOURCE_STATE_GENERIC_READ);
	P.idxrepack_state[s] = D3D12_RESOURCE_STATE_GENERIC_READ;
	flush_pending_barriers();
	P.idxrepack_used[s] = ring_off + out_bytes;
	CTIL_N(dx12_cmd_unlock)();
	return ring_off;
}

uint64_t CTIL_N(host_dx12p_idxrepack_gpu_va)(uint32_t offset)
{
	uint32_t s = P.slot;
	if (!P.open || s >= DX12P_IN_FLIGHT || !P.idxrepack_buf[s] || offset >= DX12P_DETILE_BYTES)
		return 0ull;
	return P.idxrepack_gpu_va[s] + (uint64_t)offset;
}

static int ensure_texdec_buf(void)
{
	if (!ensure_detile_resources())
		return 0;
	if (!P.texdec_buf) {
		D3D12_HEAP_PROPERTIES hp;
		D3D12_RESOURCE_DESC rd;
		memset(&hp, 0, sizeof hp);
		hp.Type = D3D12_HEAP_TYPE_DEFAULT;
		memset(&rd, 0, sizeof rd);
		rd.Dimension = D3D12_RESOURCE_DIMENSION_BUFFER;
		rd.Width = DX12P_TEXDEC_BYTES;
		rd.Height = 1;
		rd.DepthOrArraySize = 1;
		rd.MipLevels = 1;
		rd.Format = DXGI_FORMAT_UNKNOWN;
		rd.SampleDesc.Count = 1;
		rd.Layout = D3D12_TEXTURE_LAYOUT_ROW_MAJOR;
		rd.Flags = D3D12_RESOURCE_FLAG_ALLOW_UNORDERED_ACCESS;
		if (FAILED(ID3D12Device_CreateCommittedResource(P.dev, &hp, D3D12_HEAP_FLAG_NONE, &rd,
								D3D12_RESOURCE_STATE_COMMON, NULL, &IID_ID3D12Resource,
								(void **)&P.texdec_buf))) {
			P.texdec_buf = NULL;
			return 0;
		}
		P.texdec_gpu_va = ID3D12Resource_GetGPUVirtualAddress(P.texdec_buf);
		P.texdec_state = D3D12_RESOURCE_STATE_COMMON;
		P.texdec_pool_ready = 0;
		P.texdec_scratch_off = 0;
	}
	return 1;
}

uint32_t CTIL_N(host_dx12p_texdec_init_pool)(uint32_t upload_off, uint32_t pool_bytes)
{
	D3D12_RESOURCE_BARRIER b;
	if (!P.open || !P.upload_buf || pool_bytes == 0 || pool_bytes > DX12P_TEXDEC_BYTES ||
	    (uint64_t)upload_off + pool_bytes > P.upload_size)
		return 0;
	if (!ensure_texdec_buf())
		return 0;
	if (P.texdec_pool_ready)
		return P.texdec_scratch_off;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	/* Transition P.texdec_buf COMMON -> COPY_DEST, copy LUT pool, then COPY_DEST -> UNORDERED_ACCESS */
	if (P.texdec_state != D3D12_RESOURCE_STATE_COPY_DEST) {
		memset(&b, 0, sizeof b);
		b.Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
		b.Transition.pResource = P.texdec_buf;
		b.Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
		b.Transition.StateBefore = P.texdec_state;
		b.Transition.StateAfter = D3D12_RESOURCE_STATE_COPY_DEST;
		dx12r_resource_barrier(P.cl, 1, &b);
		P.texdec_state = D3D12_RESOURCE_STATE_COPY_DEST;
	}
	dx12r_copy_buffer_region(P.cl, P.texdec_buf, 0, P.upload_buf, upload_off, pool_bytes);
	memset(&b, 0, sizeof b);
	b.Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
	b.Transition.pResource = P.texdec_buf;
	b.Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
	b.Transition.StateBefore = D3D12_RESOURCE_STATE_COPY_DEST;
	b.Transition.StateAfter = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	dx12r_resource_barrier(P.cl, 1, &b);
	P.texdec_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	P.texdec_scratch_off = (pool_bytes + 255u) & ~255u;
	P.texdec_pool_ready = 1;
	CTIL_N(dx12_cmd_unlock)();
	return P.texdec_scratch_off;
}

uint32_t CTIL_N(host_dx12p_texdec_dispatch_to_tex)(uint64_t detile_pso, uint64_t dec_pso, uint32_t upload_off,
	uint32_t src_total_bytes, uint32_t detile_cbv_off, uint32_t dec_cbv_off, uint32_t dec_hdr_up_off,
	uint32_t dec_hdr_uav_off, uint32_t detile_gx, uint32_t detile_gy, uint32_t dec_gx, uint32_t dec_gy,
	uint32_t dst_byte_off, uint32_t image, uint32_t level, uint32_t layer, uint32_t x, uint32_t y, uint32_t z,
	uint32_t width, uint32_t height, uint32_t depth)
{
	struct dx12p_target *t;
	uint32_t d, bw = 1, bh = 1, bbytes = 4, row_blocks, row_count, src_row_bytes, dst_row_pitch, total_bytes;
	uint32_t fp_w, fp_h;
	D3D12_RESOURCE_BARRIER uav_b[2];
	D3D12_TEXTURE_COPY_LOCATION dst, src;
	if (!P.open || !dec_pso || !P.detile_buf || !P.detile_rs || !P.texdec_buf || !P.texdec_pool_ready ||
	    !P.upload_buf || image == 0 || image > P.nimg || !P.img[image - 1u].res ||
	    width == 0 || height == 0 || dec_gx == 0 || dec_gy == 0 || (dst_byte_off & 511u) != 0u ||
	    (dec_cbv_off & 255u) != 0u || (uint64_t)upload_off + src_total_bytes > P.upload_size ||
	    (uint64_t)dec_cbv_off + 256u > P.upload_size || src_total_bytes > dst_byte_off)
		return 0;
	if (detile_pso != 0 && (detile_gx == 0 || detile_gy == 0 || (detile_cbv_off & 255u) != 0u ||
	    (uint64_t)detile_cbv_off + 256u > P.upload_size || (uint64_t)dec_hdr_up_off + 64u > P.upload_size ||
	    (uint64_t)dec_hdr_uav_off + 64u > dst_byte_off))
		return 0;
	t = &P.img[image - 1u];
	if (t->is_depth)
		return 0;
	{
		int is_3d = (t->flags & 2u) != 0 || t->d > 1u;
		uint32_t t_levels = t->levels ? t->levels : 1u;
		uint32_t t_layers = t->layers ? t->layers : 1u;
		uint32_t mip_w = (t->w >> level) ? (t->w >> level) : 1u;
		uint32_t mip_h = (t->h >> level) ? (t->h >> level) : 1u;
		uint32_t mip_d = is_3d ? ((t->d >> level) ? (t->d >> level) : 1u) : 1u;
		uint32_t dst_layer = is_3d ? 0u : (layer + z);
		uint32_t dst_z = is_3d ? z : 0u;
		d = depth ? depth : 1u;
		if (level >= t_levels || x + width > mip_w || y + height > mip_h)
			return 0;
		if (is_3d) {
			if (layer != 0u || dst_z + d > mip_d)
				return 0;
		} else {
			if (dst_layer >= t_layers || d != 1u)
				return 0;
		}
		format_block_info(t->fmt, &bw, &bh, &bbytes);
		row_blocks = (width + bw - 1u) / bw;
		row_count = (height + bh - 1u) / bh;
		src_row_bytes = row_blocks * bbytes;
		dst_row_pitch = (src_row_bytes + 255u) & ~255u;
		total_bytes = dst_row_pitch * row_count * d;
		if ((uint64_t)dst_byte_off + total_bytes > DX12P_DETILE_BYTES)
			return 0;
		fp_w = (bw > 1u) ? (row_blocks * bw) : width;
		fp_h = (bh > 1u) ? (row_count * bh) : height;

		CTIL_N(dx12_cmd_lock)();
		if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
			CTIL_N(dx12_cmd_unlock)();
			return 0;
		}
		transition_detile_buf(D3D12_RESOURCE_STATE_COPY_DEST);
		dx12r_copy_buffer_region(P.cl, P.detile_buf, 0, P.upload_buf, upload_off, src_total_bytes);
		if (detile_pso != 0)
			dx12r_copy_buffer_region(P.cl, P.detile_buf, dec_hdr_uav_off, P.upload_buf,
								   dec_hdr_up_off, 64u);
		transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
		dx12r_set_cmp_rs(P.cl, P.detile_rs);
		dx12r_set_cmp_root_uav(P.cl, 1, P.detile_gpu_va);
		dx12r_set_cmp_root_uav(P.cl, 2, P.texdec_gpu_va);
		if (detile_pso != 0) {
			CTIL_N(dx12_cmd_set_pso_locked)(P.cl, detile_pso);
			dx12r_set_cmp_root_cbv(P.cl, 0, P.upload_gpu_va + detile_cbv_off);
			dx12r_dispatch(P.cl, detile_gx, detile_gy, 1);
			memset(&uav_b[0], 0, sizeof uav_b[0]);
			uav_b[0].Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
			uav_b[0].UAV.pResource = P.detile_buf;
			dx12r_resource_barrier(P.cl, 1, &uav_b[0]);
		}
		CTIL_N(dx12_cmd_set_pso_locked)(P.cl, dec_pso);
		dx12r_set_cmp_root_cbv(P.cl, 0, P.upload_gpu_va + dec_cbv_off);
		dx12r_dispatch(P.cl, dec_gx, dec_gy, 1);
		memset(uav_b, 0, sizeof uav_b);
		uav_b[0].Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
		uav_b[0].UAV.pResource = P.detile_buf;
		uav_b[1].Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
		uav_b[1].UAV.pResource = P.texdec_buf;
		dx12r_resource_barrier(P.cl, 2, uav_b);
		transition_detile_buf(D3D12_RESOURCE_STATE_COPY_SOURCE);
		CTIL_N(host_dx12p_image_use)(image, 3);
		flush_pending_barriers();
		memset(&dst, 0, sizeof dst);
		dst.pResource = t->res;
		dst.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
		dst.SubresourceIndex = is_3d ? level : (level + dst_layer * t_levels);
		memset(&src, 0, sizeof src);
		src.pResource = P.detile_buf;
		src.Type = D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT;
		src.PlacedFootprint.Offset = dst_byte_off;
		src.PlacedFootprint.Footprint.Format = t->fmt;
		src.PlacedFootprint.Footprint.Width = fp_w;
		src.PlacedFootprint.Footprint.Height = fp_h;
		src.PlacedFootprint.Footprint.Depth = d;
		src.PlacedFootprint.Footprint.RowPitch = dst_row_pitch;
		dx12r_copy_texture_region(P.cl, &dst, x, y, dst_z, &src, NULL);
		transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
		CTIL_N(dx12_cmd_unlock)();
	}
	return 1;
}

uint32_t CTIL_N(host_dx12p_texdec_dispatch_mips_to_tex)(uint64_t dec_pso, uint32_t upload_off,
	uint32_t src_total_bytes, uint32_t dec_cbv_off, uint32_t dec_gx, uint32_t dec_gy,
	uint32_t image, uint32_t first_level, uint32_t level_count, uint32_t layer)
{
	struct dx12p_target *t;
	uint32_t bw = 1, bh = 1, bbytes = 4, m;
	uint32_t t_levels, t_layers;
	const uint32_t *hdr;
	uint32_t dst_offs[16], pitches[16], fp_ws[16], fp_hs[16];
	D3D12_RESOURCE_BARRIER uav_b[2];
	D3D12_TEXTURE_COPY_LOCATION dst, src;
	if (!P.open || !dec_pso || !P.detile_buf || !P.detile_rs || !P.texdec_buf || !P.texdec_pool_ready ||
	    !P.upload_buf || !P.upload_ptr || image == 0 || image > P.nimg || !P.img[image - 1u].res ||
	    level_count == 0 || level_count > 16u || dec_gx == 0 || dec_gy == 0 ||
	    (dec_cbv_off & 255u) != 0u || (upload_off & 3u) != 0u ||
	    src_total_bytes < 64u + level_count * 32u ||
	    (uint64_t)upload_off + src_total_bytes > P.upload_size ||
	    (uint64_t)dec_cbv_off + 256u > P.upload_size)
		return 0;
	t = &P.img[image - 1u];
	if (t->is_depth || (t->flags & 2u) != 0 || t->d > 1u)
		return 0;
	t_levels = t->levels ? t->levels : 1u;
	t_layers = t->layers ? t->layers : 1u;
	if (layer >= t_layers || first_level >= t_levels || level_count > t_levels - first_level)
		return 0;
	format_block_info(t->fmt, &bw, &bh, &bbytes);
	hdr = (const uint32_t *)(P.upload_ptr + upload_off);
	for (m = 0; m < level_count; m++) {
		uint32_t lv = first_level + m;
		uint32_t mip_w = (t->w >> lv) ? (t->w >> lv) : 1u;
		uint32_t mip_h = (t->h >> lv) ? (t->h >> lv) : 1u;
		uint64_t dst_byte_off = (uint64_t)hdr[16u + m * 8u + 2u] * 4u;
		uint32_t row_blocks = (mip_w + bw - 1u) / bw;
		uint32_t row_count = (mip_h + bh - 1u) / bh;
		uint32_t dst_row_pitch = (row_blocks * bbytes + 255u) & ~255u;
		uint64_t total_bytes = (uint64_t)dst_row_pitch * row_count;
		if ((dst_byte_off & 511u) != 0u || dst_byte_off < src_total_bytes ||
		    dst_byte_off + total_bytes > DX12P_DETILE_BYTES)
			return 0;
		dst_offs[m] = (uint32_t)dst_byte_off;
		pitches[m] = dst_row_pitch;
		fp_ws[m] = (bw > 1u) ? (row_blocks * bw) : mip_w;
		fp_hs[m] = (bh > 1u) ? (row_count * bh) : mip_h;
	}
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_DEST);
	dx12r_copy_buffer_region(P.cl, P.detile_buf, 0, P.upload_buf, upload_off, src_total_bytes);
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	dx12r_set_cmp_rs(P.cl, P.detile_rs);
	dx12r_set_cmp_root_uav(P.cl, 1, P.detile_gpu_va);
	dx12r_set_cmp_root_uav(P.cl, 2, P.texdec_gpu_va);
	CTIL_N(dx12_cmd_set_pso_locked)(P.cl, dec_pso);
	dx12r_set_cmp_root_cbv(P.cl, 0, P.upload_gpu_va + dec_cbv_off);
	dx12r_dispatch(P.cl, dec_gx, dec_gy, 1);
	memset(uav_b, 0, sizeof uav_b);
	uav_b[0].Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
	uav_b[0].UAV.pResource = P.detile_buf;
	uav_b[1].Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
	uav_b[1].UAV.pResource = P.texdec_buf;
	dx12r_resource_barrier(P.cl, 2, uav_b);
	transition_detile_buf(D3D12_RESOURCE_STATE_COPY_SOURCE);
	CTIL_N(host_dx12p_image_use)(image, 3);
	flush_pending_barriers();
	for (m = 0; m < level_count; m++) {
		memset(&dst, 0, sizeof dst);
		dst.pResource = t->res;
		dst.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
		dst.SubresourceIndex = (first_level + m) + layer * t_levels;
		memset(&src, 0, sizeof src);
		src.pResource = P.detile_buf;
		src.Type = D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT;
		src.PlacedFootprint.Offset = dst_offs[m];
		src.PlacedFootprint.Footprint.Format = t->fmt;
		src.PlacedFootprint.Footprint.Width = fp_ws[m];
		src.PlacedFootprint.Footprint.Height = fp_hs[m];
		src.PlacedFootprint.Footprint.Depth = 1u;
		src.PlacedFootprint.Footprint.RowPitch = pitches[m];
		dx12r_copy_texture_region(P.cl, &dst, 0, 0, 0, &src, NULL);
	}
	transition_detile_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

void CTIL_N(host_dx12p_copy_image_rect)(uint32_t dst_image, uint32_t src_image, uint32_t sx, uint32_t sy,
	uint32_t width, uint32_t height)
{
	struct dx12p_target *dst, *src;
	D3D12_TEXTURE_COPY_LOCATION dloc, sloc;
	D3D12_BOX box;
	D3D12_RESOURCE_STATES prev_dst, prev_src;
	if (!P.open || dst_image == 0 || dst_image > P.nimg || src_image == 0 || src_image > P.nimg || width == 0 ||
	    height == 0)
		return;
	dst = &P.img[dst_image - 1u];
	src = &P.img[src_image - 1u];
	if (!dst->res || !src->res)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	prev_dst = dst->state;
	prev_src = src->state;
	transition_target(dst, D3D12_RESOURCE_STATE_COPY_DEST);
	transition_target(src, D3D12_RESOURCE_STATE_COPY_SOURCE);
	memset(&dloc, 0, sizeof dloc);
	dloc.pResource = dst->res;
	dloc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	memset(&sloc, 0, sizeof sloc);
	sloc.pResource = src->res;
	sloc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	box.left = sx;
	box.top = sy;
	box.front = 0;
	box.right = sx + width;
	box.bottom = sy + height;
	box.back = 1;
	flush_pending_barriers();
	dx12r_copy_texture_region(P.cl, &dloc, 0, 0, 0, &sloc, &box);
	if (dst->is_depth && src->is_depth &&
	    (dst->fmt == DXGI_FORMAT_D24_UNORM_S8_UINT || dst->fmt == DXGI_FORMAT_D32_FLOAT_S8X24_UINT) &&
	    dst->fmt == src->fmt) {
		dloc.SubresourceIndex = 1;
		sloc.SubresourceIndex = 1;
		dx12r_copy_texture_region(P.cl, &dloc, 0, 0, 0, &sloc, &box);
	}
	transition_target(dst, prev_dst);
	transition_target(src, prev_src);
	CTIL_N(dx12_cmd_unlock)();
}

static int dx12p_fmt_is_int(DXGI_FORMAT fmt)
{
	switch (fmt) {
	case DXGI_FORMAT_R32G32B32A32_UINT:
	case DXGI_FORMAT_R32G32B32A32_SINT:
	case DXGI_FORMAT_R32G32B32_UINT:
	case DXGI_FORMAT_R32G32B32_SINT:
	case DXGI_FORMAT_R16G16B16A16_UINT:
	case DXGI_FORMAT_R16G16B16A16_SINT:
	case DXGI_FORMAT_R32G32_UINT:
	case DXGI_FORMAT_R32G32_SINT:
	case DXGI_FORMAT_R10G10B10A2_UINT:
	case DXGI_FORMAT_R8G8B8A8_UINT:
	case DXGI_FORMAT_R8G8B8A8_SINT:
	case DXGI_FORMAT_R16G16_UINT:
	case DXGI_FORMAT_R16G16_SINT:
	case DXGI_FORMAT_R32_UINT:
	case DXGI_FORMAT_R32_SINT:
	case DXGI_FORMAT_R8G8_UINT:
	case DXGI_FORMAT_R8G8_SINT:
	case DXGI_FORMAT_R16_UINT:
	case DXGI_FORMAT_R16_SINT:
	case DXGI_FORMAT_R8_UINT:
	case DXGI_FORMAT_R8_SINT:
		return 1;
	default:
		return 0;
	}
}

static DXGI_FORMAT dx12p_blit_srv_format(const struct dx12p_target *src);
static int32_t dx12p_blit_image_ex(uint32_t src_img, uint32_t dst_img, uint32_t dx, uint32_t dy,
				   uint32_t dw, uint32_t dh, uint32_t flip_mask, uint8_t point, uint8_t preserve_srgb);
static int32_t dx12p_blit_depth_image(uint32_t src_img, uint32_t dst_img, uint32_t dx, uint32_t dy,
				      uint32_t dw, uint32_t dh, uint32_t flip_mask);
int32_t CTIL_N(host_dx12p_blit_image)(uint32_t src_img, uint32_t dst_img, uint32_t dx, uint32_t dy,
				      uint32_t dw, uint32_t dh, uint32_t flip_v);

uint32_t CTIL_N(host_dx12p_blit_image_rect)(uint32_t dst_image, uint32_t src_image, uint32_t dx, uint32_t dy,
	uint32_t dw, uint32_t dh, uint32_t sx, uint32_t sy, uint32_t sw, uint32_t sh, uint32_t dst_layer,
	uint32_t src_layer, uint8_t flags)
{
	struct dx12p_target *dst, *src;
	D3D12_TEXTURE_COPY_LOCATION dloc, sloc;
	D3D12_BOX box;
	D3D12_RESOURCE_STATES prev_dst, prev_src;
	uint32_t slayers, dlayers;
	uint8_t linear = (flags & 1u) != 0u;
	uint8_t flip_h = (flags & 2u) != 0u;
	uint8_t flip_v = (flags & 4u) != 0u;
	uint32_t flip_mask = (flip_v ? 1u : 0u) | (flip_h ? 2u : 0u);
	if (!P.open || dst_image == 0 || dst_image > P.nimg || src_image == 0 || src_image > P.nimg ||
	    dw == 0 || dh == 0 || sw == 0 || sh == 0)
		return 0;
	dst = &P.img[dst_image - 1u];
	src = &P.img[src_image - 1u];
	slayers = src->layers ? src->layers : 1u;
	dlayers = dst->layers ? dst->layers : 1u;
	if (!dst->res || !src->res || dst->is_depth != src->is_depth ||
	    src_layer >= slayers || dst_layer >= dlayers ||
	    sx > src->w || sw > src->w - sx || sy > src->h || sh > src->h - sy ||
	    dx > dst->w || dw > dst->w - dx || dy > dst->h || dh > dst->h - dy)
		return 0;
	if (dst_image == src_image) {
		if (src->is_depth) {
			if (linear == 0 && !flip_h && !flip_v && sx == 0 && sy == 0 && dx == 0 && dy == 0 &&
			    sw == src->w && sh == src->h && dw == dst->w && dh == dst->h &&
			    src_layer == dst_layer)
				return 1;
			return 0;
		}
		{
			uint32_t sfmt = src->fmt;
			uint32_t tmp = CTIL_N(host_dx12p_image)(sw, sh, sfmt);
			uint32_t ok;
			if (!tmp)
				return 0;
			ok = CTIL_N(host_dx12p_blit_image_rect)(tmp, src_image, 0, 0, sw, sh, sx, sy, sw, sh, 0,
				src_layer, 0);
			if (ok)
				ok = CTIL_N(host_dx12p_blit_image_rect)(dst_image, tmp, dx, dy, dw, dh, 0, 0, sw, sh,
					dst_layer, 0, flags);
			CTIL_N(host_dx12p_image_free)(tmp);
			return ok;
		}
	}
	if (src->is_depth) {
		uint32_t slevels = src->levels ? src->levels : 1u;
		uint32_t dlevels = dst->levels ? dst->levels : 1u;
		int has_st = (src->fmt == DXGI_FORMAT_D24_UNORM_S8_UINT || src->fmt == DXGI_FORMAT_D32_FLOAT_S8X24_UINT);
		if (dst->fmt != src->fmt || linear != 0)
			return 0;
		/* D3D12 CopyTextureRegion on depth-stencil formats requires full-subresource 1:1 unflipped copy with pSrcBox == NULL. */
		if (!flip_h && !flip_v &&
		    sx == 0 && sy == 0 && dx == 0 && dy == 0 &&
		    sw == src->w && sh == src->h && dw == dst->w && dh == dst->h &&
		    dw == sw && dh == sh) {
			CTIL_N(dx12_cmd_lock)();
			if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
				CTIL_N(dx12_cmd_unlock)();
				return 0;
			}
			CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
			prev_dst = dst->state;
			prev_src = src->state;
			transition_target(dst, D3D12_RESOURCE_STATE_COPY_DEST);
			transition_target(src, D3D12_RESOURCE_STATE_COPY_SOURCE);
			flush_pending_barriers();
			memset(&dloc, 0, sizeof dloc);
			dloc.pResource = dst->res;
			dloc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
			dloc.SubresourceIndex = dst_layer * dlevels;
			memset(&sloc, 0, sizeof sloc);
			sloc.pResource = src->res;
			sloc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
			sloc.SubresourceIndex = src_layer * slevels;
			dx12r_copy_texture_region(P.cl, &dloc, 0, 0, 0, &sloc, NULL);
			if (has_st) {
				dloc.SubresourceIndex = dlayers * dlevels + dst_layer * dlevels;
				sloc.SubresourceIndex = slayers * slevels + src_layer * slevels;
				dx12r_copy_texture_region(P.cl, &dloc, 0, 0, 0, &sloc, NULL);
			}
			transition_target(dst, prev_dst);
			transition_target(src, prev_src);
			CTIL_N(dx12_cmd_unlock)();
			return 1;
		}
		/* Full-source scaled/flipped nearest depth or unflipped depth-stencil blit via shared grvdxil SV_Depth (+ SV_StencilRef or 8-bitplane fallback) blit PSO. */
		if ((!has_st || (src->has_stencil_srv && flip_mask == 0)) &&
		    slayers == 1u && dlayers == 1u && src->d <= 1u && dst->d <= 1u &&
		    src->has_srv && dst->has_dsv &&
		    sx == 0 && sy == 0 && sw == src->w && sh == src->h && src_layer == 0 && dst_layer == 0)
			return dx12p_blit_depth_image(src_image, dst_image, dx, dy, dw, dh, flip_mask) == 0 ? 1u : 0u;
		return 0;
	}
	if (dst->fmt != src->fmt || dw != sw || dh != sh || linear || flip_h || flip_v) {
		/* Scaled/flipped/bilinear/nearest/format-converting 2D non-array color RT-to-RT blit via shared grvdxil blit PSO.
		   Uses src's persistent SRV (preserving sRGB on typeless-backed sRGB targets) and point or linear static sampler.
		   Sub-rect sources stage via a deferred-retire scratch texture so full-source shader UV mapping stays exact. */
		if (slayers == 1u && dlayers == 1u && src->d <= 1u && dst->d <= 1u &&
		    dst->has_rtv && src_layer == 0 && dst_layer == 0 &&
		    !dx12p_fmt_is_int(src->fmt) && !dx12p_fmt_is_int(dst->fmt)) {
			if (src->has_srv && sx == 0 && sy == 0 && sw == src->w && sh == src->h)
				return dx12p_blit_image_ex(src_image, dst_image, dx, dy, dw, dh, flip_mask,
					linear ? 0u : 1u, 1u) == 0 ? 1u : 0u;
			{
				uint32_t sfmt = src->fmt;
				uint32_t tmp = CTIL_N(host_dx12p_image)(sw, sh, sfmt);
				uint32_t ok;
				if (!tmp)
					return 0;
				ok = CTIL_N(host_dx12p_blit_image_rect)(tmp, src_image, 0, 0, sw, sh, sx, sy, sw, sh,
					0, 0, 0);
				if (ok)
					ok = (dx12p_blit_image_ex(tmp, dst_image, dx, dy, dw, dh, flip_mask,
						linear ? 0u : 1u, 1u) == 0) ? 1u : 0u;
				CTIL_N(host_dx12p_image_free)(tmp);
				return ok;
			}
		}
		return 0;
	}
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	prev_dst = dst->state;
	prev_src = src->state;
	transition_target(dst, D3D12_RESOURCE_STATE_COPY_DEST);
	transition_target(src, D3D12_RESOURCE_STATE_COPY_SOURCE);
	memset(&dloc, 0, sizeof dloc);
	dloc.pResource = dst->res;
	dloc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	dloc.SubresourceIndex = dst_layer * (dst->levels ? dst->levels : 1u);
	memset(&sloc, 0, sizeof sloc);
	sloc.pResource = src->res;
	sloc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	sloc.SubresourceIndex = src_layer * (src->levels ? src->levels : 1u);
	box.left = sx;
	box.top = sy;
	box.front = 0;
	box.right = sx + sw;
	box.bottom = sy + sh;
	box.back = 1;
	flush_pending_barriers();
	dx12r_copy_texture_region(P.cl, &dloc, dx, dy, 0, &sloc, &box);
	transition_target(dst, prev_dst);
	transition_target(src, prev_src);
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

void CTIL_N(host_dx12p_copy_image_slice)(uint32_t dst_image, uint32_t dst_layer, uint32_t src_image,
	uint32_t width, uint32_t height)
{
	struct dx12p_target *dst, *src;
	D3D12_TEXTURE_COPY_LOCATION dloc, sloc;
	D3D12_BOX box;
	D3D12_RESOURCE_STATES prev_dst, prev_src;
	if (!P.open || dst_image == 0 || dst_image > P.nimg || src_image == 0 || src_image > P.nimg || width == 0 ||
	    height == 0)
		return;
	dst = &P.img[dst_image - 1u];
	src = &P.img[src_image - 1u];
	if (!dst->res || !src->res || dst == src || dst_layer >= (dst->layers ? dst->layers : 1u) ||
	    width > dst->w || height > dst->h || width > src->w || height > src->h)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	prev_dst = dst->state;
	prev_src = src->state;
	transition_target(dst, D3D12_RESOURCE_STATE_COPY_DEST);
	transition_target(src, D3D12_RESOURCE_STATE_COPY_SOURCE);
	memset(&dloc, 0, sizeof dloc);
	dloc.pResource = dst->res;
	dloc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	dloc.SubresourceIndex = dst_layer;
	memset(&sloc, 0, sizeof sloc);
	sloc.pResource = src->res;
	sloc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	sloc.SubresourceIndex = 0;
	box.left = 0;
	box.top = 0;
	box.front = 0;
	box.right = width;
	box.bottom = height;
	box.back = 1;
	flush_pending_barriers();
	dx12r_copy_texture_region(P.cl, &dloc, 0, 0, 0, &sloc, &box);
	if (dst->is_depth && src->is_depth &&
	    (dst->fmt == DXGI_FORMAT_D24_UNORM_S8_UINT || dst->fmt == DXGI_FORMAT_D32_FLOAT_S8X24_UINT) &&
	    dst->fmt == src->fmt) {
		dloc.SubresourceIndex = (dst->layers ? dst->layers : 1u) + dst_layer;
		sloc.SubresourceIndex = (src->levels ? src->levels : 1u) * (src->layers ? src->layers : 1u);
		dx12r_copy_texture_region(P.cl, &dloc, 0, 0, 0, &sloc, &box);
	}
	transition_target(dst, prev_dst);
	transition_target(src, prev_src);
	CTIL_N(dx12_cmd_unlock)();
}

static int dx12p_block_fmt_info(DXGI_FORMAT fmt, uint32_t *bw, uint32_t *bh, uint32_t *bpb)
{
	switch (fmt) {
	case DXGI_FORMAT_BC1_TYPELESS: case DXGI_FORMAT_BC1_UNORM: case DXGI_FORMAT_BC1_UNORM_SRGB:
	case DXGI_FORMAT_BC4_TYPELESS: case DXGI_FORMAT_BC4_UNORM: case DXGI_FORMAT_BC4_SNORM:
		*bw = 4u; *bh = 4u; *bpb = 8u; return 1;
	case DXGI_FORMAT_BC2_TYPELESS: case DXGI_FORMAT_BC2_UNORM: case DXGI_FORMAT_BC2_UNORM_SRGB:
	case DXGI_FORMAT_BC3_TYPELESS: case DXGI_FORMAT_BC3_UNORM: case DXGI_FORMAT_BC3_UNORM_SRGB:
	case DXGI_FORMAT_BC5_TYPELESS: case DXGI_FORMAT_BC5_UNORM: case DXGI_FORMAT_BC5_SNORM:
	case DXGI_FORMAT_BC6H_TYPELESS: case DXGI_FORMAT_BC6H_UF16: case DXGI_FORMAT_BC6H_SF16:
	case DXGI_FORMAT_BC7_TYPELESS: case DXGI_FORMAT_BC7_UNORM: case DXGI_FORMAT_BC7_UNORM_SRGB:
		*bw = 4u; *bh = 4u; *bpb = 16u; return 1;
	default:
		return 0;
	}
}

static uint32_t dx12p_uncomp_bpp(DXGI_FORMAT fmt)
{
	switch (fmt) {
	case DXGI_FORMAT_R32G32_UINT: case DXGI_FORMAT_R32G32_SINT: case DXGI_FORMAT_R32G32_FLOAT:
	case DXGI_FORMAT_R16G16B16A16_UINT: case DXGI_FORMAT_R16G16B16A16_SINT:
	case DXGI_FORMAT_R16G16B16A16_UNORM: case DXGI_FORMAT_R16G16B16A16_SNORM:
	case DXGI_FORMAT_R16G16B16A16_FLOAT:
		return 8u;
	case DXGI_FORMAT_R32G32B32A32_UINT: case DXGI_FORMAT_R32G32B32A32_SINT:
	case DXGI_FORMAT_R32G32B32A32_FLOAT:
		return 16u;
	default:
		return 0u;
	}
}

uint32_t CTIL_N(host_dx12p_image_geom)(uint32_t image, uint32_t *out)
{
	struct dx12p_target *t;
	if (!P.open || !out || image == 0u || image > P.nimg || !P.img[image - 1u].res)
		return 0u;
	t = &P.img[image - 1u];
	out[0] = t->w;
	out[1] = t->h;
	out[2] = t->d ? t->d : 1u;
	out[3] = t->layers ? t->layers : 1u;
	out[4] = t->levels ? t->levels : 1u;
	out[5] = (uint32_t)t->fmt;
	out[6] = t->flags & 6u;
	return 1u;
}

uint32_t CTIL_N(host_dx12p_copy_image_all)(uint32_t dst_image, uint32_t src_image)
{
	struct dx12p_target *dst, *src;
	uint32_t sd, dd, slayers, dlayers, slevels, dlevels;
	D3D12_RESOURCE_STATES dst_srv_state;
	if (!P.open || dst_image == 0u || dst_image > P.nimg || src_image == 0u || src_image > P.nimg ||
	    dst_image == src_image)
		return 0u;
	dst = &P.img[dst_image - 1u];
	src = &P.img[src_image - 1u];
	if (!dst->res || !src->res || !src->has_uav)
		return 0u;
	sd = src->d ? src->d : 1u;
	dd = dst->d ? dst->d : 1u;
	slayers = src->layers ? src->layers : 1u;
	dlayers = dst->layers ? dst->layers : 1u;
	slevels = src->levels ? src->levels : 1u;
	dlevels = dst->levels ? dst->levels : 1u;
	if (dst->w != src->w || dst->h != src->h || dd != sd || dlayers != slayers || dlevels != slevels ||
	    dst->fmt != src->fmt || dst->is_depth != src->is_depth || (dst->flags & 6u) != (src->flags & 6u))
		return 0u;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	if (!P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	transition_target(src, D3D12_RESOURCE_STATE_COPY_SOURCE);
	transition_target(dst, D3D12_RESOURCE_STATE_COPY_DEST);
	flush_pending_barriers();
	dx12r_copy_resource(P.cl, dst->res, src->res);
	dst->used = 1;
	src->used = 1;
	dst->needs_discard = 0u;
	dst_srv_state = dst->is_depth
		? (D3D12_RESOURCE_STATE_DEPTH_READ | D3D12_RESOURCE_STATE_PIXEL_SHADER_RESOURCE |
		   D3D12_RESOURCE_STATE_NON_PIXEL_SHADER_RESOURCE)
		: (D3D12_RESOURCE_STATE_PIXEL_SHADER_RESOURCE | D3D12_RESOURCE_STATE_NON_PIXEL_SHADER_RESOURCE);
	transition_target(dst, dst_srv_state);
	transition_target(src, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	flush_pending_barriers();
	CTIL_N(dx12_cmd_unlock)();
	return 1u;
}

uint32_t CTIL_N(host_dx12p_copy_image_mip)(uint32_t dst_image, uint32_t dst_level, uint32_t src_image,
	uint32_t width, uint32_t height)
{
	struct dx12p_target *dst, *src;
	D3D12_TEXTURE_COPY_LOCATION dloc, sloc;
	D3D12_BOX box;
	D3D12_RESOURCE_STATES prev_dst, prev_src;
	uint32_t lv, ly, dst_levels, dst_layers, src_levels, src_layers, sub, dw, dh;
	uint32_t dbw = 0u, dbh = 0u, dbpb = 0u;
	if (!P.open || dst_image == 0 || dst_image > P.nimg || src_image == 0 || src_image > P.nimg ||
	    dst_image == src_image || width == 0 || height == 0)
		return 0u;
	dst = &P.img[dst_image - 1u];
	src = &P.img[src_image - 1u];
	lv = dst_level & 0xFFu;
	ly = dst_level >> 8u;
	dst_levels = dst->levels ? dst->levels : 1u;
	dst_layers = dst->layers ? dst->layers : 1u;
	if (!dst->res || !src->res || lv >= dst_levels || width > src->w || height > src->h)
		return 0u;
	dw = dst->w >> lv;
	if (!dw)
		dw = 1u;
	dh = dst->h >> lv;
	if (!dh)
		dh = 1u;
	if (dst->d > 1u && !src->is_depth && !dst->is_depth &&
	    dx12p_block_fmt_info(dst->fmt, &dbw, &dbh, &dbpb) &&
	    dx12p_uncomp_bpp(src->fmt) == dbpb) {
		uint32_t dd = dst->d >> lv ? (dst->d >> lv) : 1u;
		uint32_t blk_w = (dw + dbw - 1u) / dbw;
		uint32_t blk_h = (dh + dbh - 1u) / dbh;
		uint32_t row_pitch = ((width * dbpb) + 255u) & ~255u;
		uint64_t need = (uint64_t)row_pitch * (uint64_t)height;
		uint64_t cap = DX12P_IN_FLIGHT ? (uint64_t)DX12P_TEX_STAGE_SLOT_SIZE : 0u;
		D3D12_TEXTURE_COPY_LOCATION bloc;
		if (ly >= dd || width > blk_w || height > blk_h || need == 0 || cap == 0 || need > cap)
			return 0u;
		CTIL_N(dx12_cmd_lock)();
		if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
			CTIL_N(dx12_cmd_unlock)();
			return 0u;
		}
		if (!P.comp_copy_buf) {
			D3D12_HEAP_PROPERTIES hp;
			D3D12_RESOURCE_DESC bd;
			ID3D12Resource *nbuf = NULL;
			memset(&hp, 0, sizeof hp);
			hp.Type = D3D12_HEAP_TYPE_DEFAULT;
			memset(&bd, 0, sizeof bd);
			bd.Dimension = D3D12_RESOURCE_DIMENSION_BUFFER;
			bd.Width = cap;
			bd.Height = 1u;
			bd.DepthOrArraySize = 1u;
			bd.MipLevels = 1u;
			bd.Format = DXGI_FORMAT_UNKNOWN;
			bd.SampleDesc.Count = 1u;
			bd.Layout = D3D12_TEXTURE_LAYOUT_ROW_MAJOR;
			if (FAILED(ID3D12Device_CreateCommittedResource(P.dev, &hp, D3D12_HEAP_FLAG_NONE, &bd,
				    D3D12_RESOURCE_STATE_COMMON, NULL, &IID_ID3D12Resource, (void **)&nbuf))) {
				CTIL_N(dx12_cmd_unlock)();
				return 0u;
			}
			P.comp_copy_buf = nbuf;
			P.comp_copy_cap = cap;
			P.comp_copy_state = D3D12_RESOURCE_STATE_COMMON;
		}
		if (need > P.comp_copy_cap) {
			CTIL_N(dx12_cmd_unlock)();
			return 0u;
		}
		prev_dst = dst->state;
		prev_src = src->state;
		CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
		transition_target(dst, D3D12_RESOURCE_STATE_COPY_DEST);
		transition_target(src, D3D12_RESOURCE_STATE_COPY_SOURCE);
		if (P.comp_copy_state != D3D12_RESOURCE_STATE_COPY_DEST) {
			queue_transition_barrier(P.comp_copy_buf, P.comp_copy_state, D3D12_RESOURCE_STATE_COPY_DEST);
			P.comp_copy_state = D3D12_RESOURCE_STATE_COPY_DEST;
		}
		memset(&sloc, 0, sizeof sloc);
		sloc.pResource = src->res;
		sloc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
		sloc.SubresourceIndex = 0u;
		memset(&bloc, 0, sizeof bloc);
		bloc.pResource = P.comp_copy_buf;
		bloc.Type = D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT;
		bloc.PlacedFootprint.Offset = 0u;
		bloc.PlacedFootprint.Footprint.Format = src->fmt;
		bloc.PlacedFootprint.Footprint.Width = width;
		bloc.PlacedFootprint.Footprint.Height = height;
		bloc.PlacedFootprint.Footprint.Depth = 1u;
		bloc.PlacedFootprint.Footprint.RowPitch = row_pitch;
		box.left = 0u; box.top = 0u; box.front = 0u;
		box.right = width; box.bottom = height; box.back = 1u;
		flush_pending_barriers();
		dx12r_copy_texture_region(P.cl, &bloc, 0u, 0u, 0u, &sloc, &box);
		queue_transition_barrier(P.comp_copy_buf, D3D12_RESOURCE_STATE_COPY_DEST, D3D12_RESOURCE_STATE_COPY_SOURCE);
		P.comp_copy_state = D3D12_RESOURCE_STATE_COPY_SOURCE;
		flush_pending_barriers();
		memset(&dloc, 0, sizeof dloc);
		dloc.pResource = dst->res;
		dloc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
		dloc.SubresourceIndex = lv;
		bloc.PlacedFootprint.Footprint.Format = dst->fmt;
		bloc.PlacedFootprint.Footprint.Width = width * dbw;
		bloc.PlacedFootprint.Footprint.Height = height * dbh;
		dx12r_copy_texture_region(P.cl, &dloc, 0u, 0u, ly, &bloc, NULL);
		queue_transition_barrier(P.comp_copy_buf, D3D12_RESOURCE_STATE_COPY_SOURCE, D3D12_RESOURCE_STATE_COPY_DEST);
		P.comp_copy_state = D3D12_RESOURCE_STATE_COPY_DEST;
		transition_target(dst, prev_dst);
		transition_target(src, prev_src);
		CTIL_N(dx12_cmd_unlock)();
		return 1u;
	}
	if (dst->d > 1u && !src->is_depth && !dst->is_depth && !dx12p_block_fmt_info(dst->fmt, &dbw, &dbh, &dbpb)) {
		uint32_t dd = (dst->d >> lv) ? (dst->d >> lv) : 1u;
		DXGI_FORMAT sf = dxgi_typeless_family(src->fmt);
		int color_alias = sf != DXGI_FORMAT_UNKNOWN && sf == dxgi_typeless_family(dst->fmt);
		if (ly >= dd || width > dw || height > dh || (!color_alias && src->fmt != dst->fmt))
			return 0u;
		CTIL_N(dx12_cmd_lock)();
		if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
			CTIL_N(dx12_cmd_unlock)();
			return 0u;
		}
		prev_dst = dst->state;
		prev_src = src->state;
		CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
		transition_target(dst, D3D12_RESOURCE_STATE_COPY_DEST);
		transition_target(src, D3D12_RESOURCE_STATE_COPY_SOURCE);
		memset(&dloc, 0, sizeof dloc);
		dloc.pResource = dst->res;
		dloc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
		dloc.SubresourceIndex = lv;
		memset(&sloc, 0, sizeof sloc);
		sloc.pResource = src->res;
		sloc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
		sloc.SubresourceIndex = 0u;
		box.left = 0u; box.top = 0u; box.front = 0u;
		box.right = width; box.bottom = height; box.back = 1u;
		flush_pending_barriers();
		dx12r_copy_texture_region(P.cl, &dloc, 0u, 0u, ly, &sloc, &box);
		transition_target(dst, prev_dst);
		transition_target(src, prev_src);
		CTIL_N(dx12_cmd_unlock)();
		return 1u;
	}
	if (ly >= dst_layers || width > dw || height > dh)
		return 0u;
	{
		int depth_alias = src->is_depth && !dst->is_depth &&
			((src->fmt == DXGI_FORMAT_D16_UNORM && dst->fmt == DXGI_FORMAT_R16_UNORM) ||
			 (src->fmt == DXGI_FORMAT_D32_FLOAT && dst->fmt == DXGI_FORMAT_R32_FLOAT));
		DXGI_FORMAT sf = dxgi_typeless_family(src->fmt);
		int color_alias = !src->is_depth && !dst->is_depth &&
			sf != DXGI_FORMAT_UNKNOWN && sf == dxgi_typeless_family(dst->fmt);
		if (!depth_alias && !color_alias && (src->is_depth != dst->is_depth || src->fmt != dst->fmt))
			return 0u;
	}
	sub = lv + ly * dst_levels;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	prev_dst = dst->state;
	prev_src = src->state;
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	transition_target(dst, D3D12_RESOURCE_STATE_COPY_DEST);
	transition_target(src, D3D12_RESOURCE_STATE_COPY_SOURCE);
	memset(&dloc, 0, sizeof dloc);
	dloc.pResource = dst->res;
	dloc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	dloc.SubresourceIndex = sub;
	memset(&sloc, 0, sizeof sloc);
	sloc.pResource = src->res;
	sloc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	sloc.SubresourceIndex = 0;
	box.left = 0;
	box.top = 0;
	box.front = 0;
	box.right = width;
	box.bottom = height;
	box.back = 1;
	flush_pending_barriers();
	dx12r_copy_texture_region(P.cl, &dloc, 0, 0, 0, &sloc, &box);
	if (dst->is_depth && src->is_depth &&
	    (dst->fmt == DXGI_FORMAT_D24_UNORM_S8_UINT || dst->fmt == DXGI_FORMAT_D32_FLOAT_S8X24_UINT) &&
	    dst->fmt == src->fmt) {
		src_levels = src->levels ? src->levels : 1u;
		src_layers = src->layers ? src->layers : 1u;
		dloc.SubresourceIndex = dst_levels * dst_layers + sub;
		sloc.SubresourceIndex = src_levels * src_layers;
		dx12r_copy_texture_region(P.cl, &dloc, 0, 0, 0, &sloc, &box);
	}
	transition_target(dst, prev_dst);
	transition_target(src, prev_src);
	CTIL_N(dx12_cmd_unlock)();
	return 1u;
}

uint32_t CTIL_N(host_dx12p_srv_make)(uint32_t image, uint32_t format, uint32_t view_type, uint32_t mapping,
	uint32_t levels)
{
	struct dx12p_target *t;
	D3D12_SHADER_RESOURCE_VIEW_DESC srv;
	uint32_t s, max_lv, base_lv, req_lv, rem_lv, lv;
	DXGI_FORMAT fmt;
	int is_stencil;
	if (!P.open || !P.dev || !P.srv_cpu_heap || image == 0 || image > P.nimg || !P.img[image - 1u].res)
		return 0;
	for (s = 0; s < DX12P_MAX_SRV_VIEWS; s++) {
		if (!P.srv_view_used[s])
			break;
	}
	if (s >= DX12P_MAX_SRV_VIEWS)
		return 0;
	t = &P.img[image - 1u];
	max_lv = t->levels ? t->levels : 1u;
	base_lv = (levels >> 8) & 0xFFu;
	req_lv = levels & 0xFFu;
	if (base_lv >= max_lv)
		base_lv = max_lv - 1u;
	rem_lv = max_lv - base_lv;
	lv = (req_lv && req_lv <= rem_lv) ? req_lv : rem_lv;
	fmt = format ? (is_stencil_srv_format((DXGI_FORMAT)format) ? (DXGI_FORMAT)format
								   : srv_format_for_depth((DXGI_FORMAT)format))
		     : srv_format_for_depth(t->fmt);
	if (!t->is_depth && format != 0 && fmt != t->fmt && !is_typeless_format(t->fmt))
		fmt = t->fmt;
	is_stencil = is_stencil_srv_format(fmt);
	memset(&srv, 0, sizeof srv);
	srv.Format = fmt;
	srv.Shader4ComponentMapping = mapping ? mapping : D3D12_DEFAULT_SHADER_4_COMPONENT_MAPPING;
	if (view_type == 1u) {
		srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE3D;
		srv.Texture3D.MostDetailedMip = base_lv;
		srv.Texture3D.MipLevels = lv;
	} else if (view_type == 2u) {
		srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURECUBE;
		srv.TextureCube.MostDetailedMip = base_lv;
		srv.TextureCube.MipLevels = lv;
	} else if (view_type == 3u) {
		srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE1D;
		srv.Texture1D.MostDetailedMip = base_lv;
		srv.Texture1D.MipLevels = lv;
	} else if (view_type == 4u) {
		srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE2DARRAY;
		srv.Texture2DArray.MostDetailedMip = base_lv;
		srv.Texture2DArray.MipLevels = lv;
		srv.Texture2DArray.ArraySize = t->layers ? t->layers : 1u;
		srv.Texture2DArray.PlaneSlice = is_stencil ? 1u : 0u;
	} else if (view_type == 5u && t->layers >= 6u) {
		srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURECUBEARRAY;
		srv.TextureCubeArray.MostDetailedMip = base_lv;
		srv.TextureCubeArray.MipLevels = lv;
		srv.TextureCubeArray.NumCubes = t->layers / 6u;
	} else {
		srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE2D;
		srv.Texture2D.MostDetailedMip = base_lv;
		srv.Texture2D.MipLevels = lv;
		srv.Texture2D.PlaneSlice = is_stencil ? 1u : 0u;
	}
	ID3D12Device_CreateShaderResourceView(
		P.dev, t->res, &srv, heap_cpu_at(P.srv_cpu_heap, P.srv_inc, P.limits.images + s));
	CTIL_N(dx12_poll_debug_messages)("host_dx12p_srv_make");
	P.srv_view_used[s] = 1;
	P.srv_view_img[s] = image;
	P.srv_gen[s] = (P.srv_gen[s] + 1u) ? (P.srv_gen[s] + 1u) : 1u;
	return P.limits.images + 1u + s;
}

void CTIL_N(host_dx12p_srv_free)(uint32_t srv_id)
{
	if (srv_id > P.limits.images && srv_id <= P.limits.images + DX12P_MAX_SRV_VIEWS) {
		uint32_t s = srv_id - 1u - P.limits.images;
		P.srv_view_used[s] = 0;
		P.srv_view_img[s] = 0;
		P.srv_gen[s] = (P.srv_gen[s] + 1u) ? (P.srv_gen[s] + 1u) : 1u;
	}
}

uint32_t CTIL_N(host_dx12p_srv_base_image)(uint32_t srv_id)
{
	if (srv_id >= 1u && srv_id <= P.limits.images)
		return srv_id;
	if (srv_id > P.limits.images && srv_id <= P.limits.images + DX12P_MAX_SRV_VIEWS) {
		uint32_t s = srv_id - 1u - P.limits.images;
		return P.srv_view_used[s] ? P.srv_view_img[s] : 0u;
	}
	return 0u;
}

uint64_t CTIL_N(host_dx12p_sampler_create)(const Dx12SamplerDesc *desc)
{
	uint32_t idx;
	D3D12_CPU_DESCRIPTOR_HANDLE cpu;
	if (!P.open || !P.dev || !P.sampler_heap || !desc || P.next_sampler >= DX12P_MAX_PERSIST_SAMPLERS)
		return 0;
	idx = P.next_sampler++;
	cpu = heap_cpu_at(P.sampler_heap, P.sampler_inc, idx);
	CTIL_N(host_dx12_create_sampler)((uint64_t)(uintptr_t)P.dev, (uint64_t)(uintptr_t)desc, (uint64_t)cpu.ptr);
	return (uint64_t)heap_gpu_at(P.sampler_heap, P.sampler_inc, idx).ptr;
}

uint32_t CTIL_N(host_dx12p_sampler_make)(uint64_t p_desc)
{
	uint32_t s;
	D3D12_CPU_DESCRIPTOR_HANDLE cpu;
	if (!P.open || !P.dev || !P.smp_cpu_heap || !p_desc)
		return 0;
	for (s = 0; s < DX12P_MAX_SAMPLER_DEFS; s++) {
		if (!P.smp_def_used[s])
			break;
	}
	if (s >= DX12P_MAX_SAMPLER_DEFS)
		return 0;
	cpu = heap_cpu_at(P.smp_cpu_heap, P.sampler_inc, s);
	CTIL_N(host_dx12_create_sampler)((uint64_t)(uintptr_t)P.dev, p_desc, (uint64_t)cpu.ptr);
	CTIL_N(dx12_poll_debug_messages)("host_dx12p_sampler_make");
	P.smp_def_used[s] = 1;
	P.smp_gen[s] = (P.smp_gen[s] + 1u) ? (P.smp_gen[s] + 1u) : 1u;
	return s + 1u;
}

void CTIL_N(host_dx12p_sampler_free)(uint32_t smp_id)
{
	if (smp_id >= 1u && smp_id <= DX12P_MAX_SAMPLER_DEFS) {
		uint32_t s = smp_id - 1u;
		P.smp_def_used[s] = 0;
		P.smp_gen[s] = (P.smp_gen[s] + 1u) ? (P.smp_gen[s] + 1u) : 1u;
	}
}

static void dx12p_reset_bound_root_tables(void)
{
	P.bound_srv_gpu = 0u;
	P.bound_smp_gpu = 0u;
	P.bound_uav_gpu = 0u;
	P.bound_srv_slot = UINT32_MAX;
	P.bound_smp_slot = UINT32_MAX;
	P.bound_uav_slot = UINT32_MAX;
	memset(P.bound_cbv_tbl_gpu, 0, sizeof P.bound_cbv_tbl_gpu);
	P.bound_cbv_tbl_slot[0] = UINT32_MAX;
	P.bound_cbv_tbl_slot[1] = UINT32_MAX;
	P.bound_cbv_tbl_slot[2] = UINT32_MAX;
	P.bound_cbv_tbl_slot[3] = UINT32_MAX;
}

static void dx12p_sync_bound_root_tables_locked(void)
{
	uint64_t gen = CTIL_N(dx12_cmd_graphics_rs_gen_locked)();
	if (P.bound_rs_gen != gen) {
		dx12p_reset_bound_root_tables();
		P.bound_rs_gen = gen;
	}
}

uint32_t CTIL_N(dx12p_cbv_desc_used_for_test)(void)
{
	uint32_t used;
	if (!P.open)
		return 0u;
	CTIL_N(dx12_cmd_lock)();
	used = P.cbv_desc_used[P.slot];
	CTIL_N(dx12_cmd_unlock)();
	return used;
}

uint32_t CTIL_N(dx12p_srv_tbl_used_for_test)(void)
{
	uint32_t used;
	if (!P.open)
		return 0u;
	CTIL_N(dx12_cmd_lock)();
	used = P.srv_tbl_used[P.slot];
	CTIL_N(dx12_cmd_unlock)();
	return used;
}

uint32_t CTIL_N(dx12p_smp_tbl_count_for_test)(void)
{
	uint32_t used;
	if (!P.open)
		return 0u;
	CTIL_N(dx12_cmd_lock)();
	used = P.smp_tbl_count[P.slot];
	CTIL_N(dx12_cmd_unlock)();
	return used;
}

void CTIL_N(host_dx12p_texture_slots)(uint32_t srv_slot, uint32_t smp_slot)
{
	if (P.srv_root_slot != srv_slot || P.smp_root_slot != smp_slot) {
		P.srv_root_slot = srv_slot;
		P.smp_root_slot = smp_slot;
		dx12p_reset_bound_root_tables();
	}
}

void CTIL_N(host_dx12p_bind_inline_cbvs)(uint32_t count, const uint32_t *slots, const uint32_t *offsets,
	const uint64_t *direct_gvas)
{
	uint32_t i;

	if (!P.open || !P.cl || count == 0u || count > 32u || !slots || !offsets || !direct_gvas)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	if (!CTIL_N(dx12_cmd_has_graphics_rs_locked)((uint64_t)(uintptr_t)P.cl)) {
		CTIL_N(dx12_cmd_note_rs_drop_locked)("host_dx12p_bind_inline_cbvs", (uint64_t)(uintptr_t)P.cl);
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	for (i = 0u; i < count; i++) {
		uint64_t va = direct_gvas[i] ? direct_gvas[i] : (P.upload_gpu_va + (uint64_t)offsets[i]);
		dx12r_set_gfx_root_cbv(P.cl, slots[i], va);
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12p_bind_cbv_table)(uint32_t root_slot, uint32_t stage, uint32_t count, const uint64_t *gpu_vas,
	const uint32_t *sizes)
{
	uint32_t s, i, slot_cap, region_base, desc_base;
	uint32_t h, base_slot, put_slot, k;
	int cache_hit = 0;
	D3D12_GPU_DESCRIPTOR_HANDLE gpu;

	if (!P.open || !P.dev || !P.cl || !P.srv_heap || !gpu_vas || !sizes || count == 0 ||
	    count > DX12P_MAX_CBV_EXTRA_BANKS || stage >= 4u)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	if (stage != 2u && !CTIL_N(dx12_cmd_has_graphics_rs_locked)((uint64_t)(uintptr_t)P.cl)) {
		CTIL_N(dx12_cmd_note_rs_drop_locked)("host_dx12p_bind_cbv_table", (uint64_t)(uintptr_t)P.cl);
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	if (!P.heaps_bound) {
		ID3D12DescriptorHeap *heaps[2];
		heaps[0] = P.srv_heap;
		heaps[1] = P.sampler_heap;
		dx12r_set_desc_heaps(P.cl, 2, heaps);
		P.heaps_bound = 1;
		dx12p_reset_bound_root_tables();
	}

	s = P.slot;
	h = 2166136261u ^ count;
	h *= 16777619u;
	for (i = 0; i < count; i++) {
		uint64_t va = gpu_vas[i];
		h ^= (uint32_t)va;
		h *= 16777619u;
		h ^= (uint32_t)(va >> 32);
		h *= 16777619u;
		h ^= sizes[i];
		h *= 16777619u;
	}
	base_slot = h & (DX12P_CBV_CACHE_SLOTS - 1u);
	put_slot = UINT32_MAX;
	gpu.ptr = 0u;
	for (k = 0; k < 4u; k++) {
		uint32_t cs = (base_slot + k) & (DX12P_CBV_CACHE_SLOTS - 1u);
		if (P.cbv_cache_valid[s][stage][cs]) {
			if (P.cbv_cache_hash[s][stage][cs] == h &&
			    P.cbv_cache_count[s][stage][cs] == count &&
			    memcmp(P.cbv_cache_va[s][stage][cs], gpu_vas, count * sizeof(uint64_t)) == 0 &&
			    memcmp(P.cbv_cache_sz[s][stage][cs], sizes, count * sizeof(uint32_t)) == 0) {
				gpu.ptr = P.cbv_cache_gpu[s][stage][cs];
				cache_hit = 1;
				break;
			}
		} else if (put_slot == UINT32_MAX) {
			put_slot = cs;
		}
	}
	if (!cache_hit) {
		slot_cap = P.limits.extra_cbv / DX12P_IN_FLIGHT;
		region_base = P.limits.images + P.limits.extra_srv + 16u + s * slot_cap;
		if (P.cbv_desc_used[s] + count > slot_cap) {
			P.cbv_desc_used[s] = 0;
			memset(P.cbv_cache_valid[s], 0, sizeof P.cbv_cache_valid[s]);
			memset(P.bound_cbv_tbl_gpu, 0, sizeof P.bound_cbv_tbl_gpu);
			put_slot = base_slot;
		}
		desc_base = region_base + P.cbv_desc_used[s];
		for (i = 0; i < count; i++) {
			D3D12_CONSTANT_BUFFER_VIEW_DESC cbv;
			uint32_t raw = sizes[i];
			uint32_t sz;
			if (raw > 65536u)
				raw = 65536u;
			sz = (raw + D3D12_CONSTANT_BUFFER_DATA_PLACEMENT_ALIGNMENT - 1u) &
			     ~(D3D12_CONSTANT_BUFFER_DATA_PLACEMENT_ALIGNMENT - 1u);
			if (!sz)
				sz = D3D12_CONSTANT_BUFFER_DATA_PLACEMENT_ALIGNMENT;
			cbv.BufferLocation = gpu_vas[i];
			cbv.SizeInBytes = sz;
			ID3D12Device_CreateConstantBufferView(
				P.dev, &cbv, heap_cpu_at(P.srv_heap, P.srv_inc, desc_base + i));
		}
		P.cbv_desc_used[s] += count;
		gpu = heap_gpu_at(P.srv_heap, P.srv_inc, desc_base);
		if (put_slot == UINT32_MAX)
			put_slot = base_slot;
		P.cbv_cache_count[s][stage][put_slot] = count;
		memcpy(P.cbv_cache_va[s][stage][put_slot], gpu_vas, count * sizeof(uint64_t));
		memcpy(P.cbv_cache_sz[s][stage][put_slot], sizes, count * sizeof(uint32_t));
		P.cbv_cache_hash[s][stage][put_slot] = h;
		P.cbv_cache_gpu[s][stage][put_slot] = gpu.ptr;
		P.cbv_cache_valid[s][stage][put_slot] = 1;
	}

	if (stage == 2u) {
		dx12r_set_cmp_root_desc_table(P.cl, root_slot, gpu);
	} else {
		dx12p_sync_bound_root_tables_locked();
		if (P.bound_cbv_tbl_gpu[stage] != gpu.ptr || P.bound_cbv_tbl_slot[stage] != root_slot) {
			dx12r_set_gfx_root_desc_table(P.cl, root_slot, gpu);
			P.bound_cbv_tbl_gpu[stage] = gpu.ptr;
			P.bound_cbv_tbl_slot[stage] = root_slot;
		}
	}
	CTIL_N(dx12_cmd_unlock)();
}

static void dx12p_bind_textures(uint32_t mask, const uint32_t *srv_ids, const uint32_t *smp_ids, int compute)
{
	uint32_t eff_srv[DX12P_TEX_UNITS], eff_smp[DX12P_TEX_UNITS], u, s, tbl_idx, hi_unit;
	uint64_t eff_srv_key[DX12P_TEX_UNITS], eff_smp_key[DX12P_TEX_UNITS];
	uint32_t srv_base, smp_base;
	D3D12_GPU_DESCRIPTOR_HANDLE srv_gpu, smp_gpu;
	D3D12_CPU_DESCRIPTOR_HANDLE null_srv, null_smp;

	if (!P.open || !P.cl || !P.srv_heap || !P.sampler_heap || !P.srv_cpu_heap || !P.smp_cpu_heap)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	if (!compute && !CTIL_N(dx12_cmd_has_graphics_rs_locked)((uint64_t)(uintptr_t)P.cl)) {
		CTIL_N(dx12_cmd_note_rs_drop_locked)("host_dx12p_bind_textures", (uint64_t)(uintptr_t)P.cl);
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	if (!P.heaps_bound) {
		ID3D12DescriptorHeap *heaps[2];
		heaps[0] = P.srv_heap;
		heaps[1] = P.sampler_heap;
		dx12r_set_desc_heaps(P.cl, 2, heaps);
		P.heaps_bound = 1;
		dx12p_reset_bound_root_tables();
	}

	s = P.slot;
	hi_unit = dx12p_hi_unit(mask);
	if (hi_unit == 0u) {
		srv_gpu = heap_gpu_at(P.srv_heap, P.srv_inc, P.limits.images + s * (P.limits.extra_srv / DX12P_IN_FLIGHT));
		smp_gpu = heap_gpu_at(P.sampler_heap, P.sampler_inc,
				      DX12P_MAX_PERSIST_SAMPLERS + s * DX12P_SMP_TABLES_PER_SLOT * DX12P_TEX_UNITS);
	} else {
		null_srv = heap_cpu_at(P.srv_cpu_heap, P.srv_inc, P.limits.images + DX12P_MAX_SRV_VIEWS);
		null_smp = heap_cpu_at(P.smp_cpu_heap, P.sampler_inc, DX12P_MAX_SAMPLER_DEFS);

		for (u = 0; u < hi_unit; u++) {
			uint32_t sv = ((mask & (1u << u)) && srv_ids) ? srv_ids[u] : 0u;
			uint32_t sp = ((mask & (1u << u)) && smp_ids) ? smp_ids[u] : 0u;
			eff_srv[u] = (sv >= 1u && sv <= P.limits.images + DX12P_MAX_SRV_VIEWS) ? sv : 0u;
			eff_srv_key[u] = dx12p_srv_key(eff_srv[u]);
			if (eff_srv_key[u] == 0ull)
				eff_srv[u] = 0u;
			eff_smp[u] = (sp >= 1u && sp <= DX12P_MAX_SAMPLER_DEFS) ? sp : 0u;
			eff_smp_key[u] = dx12p_smp_key(eff_smp[u]);
			if (eff_smp_key[u] == 0ull)
				eff_smp[u] = 0u;
		}

		{
			uint32_t h = (2166136261u ^ hi_unit) * 16777619u;
			size_t key_bytes = (size_t)hi_unit * sizeof(uint64_t);
			for (u = 0; u < hi_unit; u++) {
				h ^= (uint32_t)eff_srv_key[u];
				h *= 16777619u;
				h ^= (uint32_t)(eff_srv_key[u] >> 32);
				h *= 16777619u;
			}
			if (P.srv_last_valid[s] && P.srv_last_hi[s] == hi_unit && P.srv_last_hash[s] == h &&
			    memcmp(P.srv_last_keys[s], eff_srv_key, key_bytes) == 0) {
				srv_gpu.ptr = P.srv_last_gpu[s];
			} else {
				uint32_t base_slot = h & (DX12P_SRV_CACHE_SLOTS - 1u);
				uint32_t put_slot = UINT32_MAX, k;
				int cache_hit = 0;
				for (k = 0; k < 4u; k++) {
					uint32_t cs = (base_slot + k) & (DX12P_SRV_CACHE_SLOTS - 1u);
					if (P.srv_cache_valid[s][cs]) {
						if (P.srv_cache_hi[s][cs] == hi_unit && P.srv_cache_hash[s][cs] == h &&
						    memcmp(P.srv_cache_keys[s][cs], eff_srv_key, key_bytes) == 0) {
							srv_gpu.ptr = P.srv_cache_gpu[s][cs];
							memcpy(P.srv_last_keys[s], eff_srv_key, key_bytes);
							P.srv_last_gpu[s] = srv_gpu.ptr;
							P.srv_last_hash[s] = h;
							P.srv_last_hi[s] = (uint8_t)hi_unit;
							P.srv_last_valid[s] = 1;
							cache_hit = 1;
							break;
						}
					} else if (put_slot == UINT32_MAX) {
						put_slot = cs;
					}
				}
				if (!cache_hit) {
					if (P.srv_tbl_used[s] >= DX12P_SRV_TABLES_PER_SLOT) {
						/* Overflow safety: wrap inside half-heap */
						srv_gpu = heap_gpu_at(
							P.srv_heap, P.srv_inc,
							P.limits.images + s * (P.limits.extra_srv / DX12P_IN_FLIGHT));
					} else {
						D3D12_CPU_DESCRIPTOR_HANDLE src_hs[DX12P_TEX_UNITS];
						D3D12_CPU_DESCRIPTOR_HANDLE dst_h;
						UINT dst_n = hi_unit;
						srv_base = P.limits.images + s * (P.limits.extra_srv / DX12P_IN_FLIGHT) +
							   P.srv_tbl_used[s] * DX12P_TEX_UNITS;
						for (u = 0; u < hi_unit; u++) {
							src_hs[u] = eff_srv[u]
									    ? heap_cpu_at(P.srv_cpu_heap, P.srv_inc,
											  eff_srv[u] - 1u)
									    : null_srv;
						}
						dst_h = heap_cpu_at(P.srv_heap, P.srv_inc, srv_base);
						ID3D12Device_CopyDescriptors(P.dev, 1, &dst_h, &dst_n, hi_unit, src_hs,
									     NULL,
									     D3D12_DESCRIPTOR_HEAP_TYPE_CBV_SRV_UAV);
						P.srv_tbl_used[s]++;
						srv_gpu = heap_gpu_at(P.srv_heap, P.srv_inc, srv_base);
						if (put_slot == UINT32_MAX)
							put_slot = base_slot;
						memcpy(P.srv_cache_keys[s][put_slot], eff_srv_key, key_bytes);
						P.srv_cache_hash[s][put_slot] = h;
						P.srv_cache_gpu[s][put_slot] = srv_gpu.ptr;
						P.srv_cache_hi[s][put_slot] = (uint8_t)hi_unit;
						P.srv_cache_valid[s][put_slot] = 1;
						memcpy(P.srv_last_keys[s], eff_srv_key, key_bytes);
						P.srv_last_gpu[s] = srv_gpu.ptr;
						P.srv_last_hash[s] = h;
						P.srv_last_hi[s] = (uint8_t)hi_unit;
						P.srv_last_valid[s] = 1;
					}
				}
			}
		}

		{
			uint32_t sh = (2166136261u ^ hi_unit) * 16777619u;
			uint32_t base_slot, put_slot = UINT32_MAX, k;
			size_t key_bytes = (size_t)hi_unit * sizeof(uint64_t);
			for (u = 0; u < hi_unit; u++) {
				sh ^= (uint32_t)eff_smp_key[u];
				sh *= 16777619u;
				sh ^= (uint32_t)(eff_smp_key[u] >> 32);
				sh *= 16777619u;
			}
			tbl_idx = UINT32_MAX;
			if (P.smp_last_valid[s] && P.smp_last_hash[s] == sh && P.smp_last_idx[s] < P.smp_tbl_count[s] &&
			    P.smp_tbl_hi[s][P.smp_last_idx[s]] == hi_unit &&
			    memcmp(P.smp_tbl_keys[s][P.smp_last_idx[s]], eff_smp_key, key_bytes) == 0) {
				tbl_idx = P.smp_last_idx[s];
			} else {
				base_slot = sh & (DX12P_SMP_CACHE_SLOTS - 1u);
				for (k = 0; k < DX12P_SMP_CACHE_SLOTS; k++) {
					uint32_t cs = (base_slot + k) & (DX12P_SMP_CACHE_SLOTS - 1u);
					uint16_t ent = P.smp_ht[s][cs];
					if (ent == 0u) {
						put_slot = cs;
						break;
					}
					u = (uint32_t)(ent - 1u);
					if (u < P.smp_tbl_count[s] && P.smp_tbl_hi[s][u] == hi_unit &&
					    P.smp_tbl_hash[s][u] == sh &&
					    memcmp(P.smp_tbl_keys[s][u], eff_smp_key, key_bytes) == 0) {
						tbl_idx = u;
						break;
					}
				}
			}
			if (tbl_idx == UINT32_MAX) {
				if (P.smp_tbl_count[s] < DX12P_SMP_TABLES_PER_SLOT) {
					D3D12_CPU_DESCRIPTOR_HANDLE src_hs[DX12P_TEX_UNITS];
					D3D12_CPU_DESCRIPTOR_HANDLE dst_h;
					UINT dst_n = hi_unit;
					tbl_idx = P.smp_tbl_count[s]++;
					smp_base = DX12P_MAX_PERSIST_SAMPLERS +
						   (s * DX12P_SMP_TABLES_PER_SLOT + tbl_idx) * DX12P_TEX_UNITS;
					memcpy(P.smp_tbl_keys[s][tbl_idx], eff_smp_key, key_bytes);
					P.smp_tbl_hash[s][tbl_idx] = sh;
					P.smp_tbl_hi[s][tbl_idx] = (uint8_t)hi_unit;
					if (put_slot != UINT32_MAX)
						P.smp_ht[s][put_slot] = (uint16_t)(tbl_idx + 1u);
					for (u = 0; u < hi_unit; u++) {
						src_hs[u] = eff_smp[u]
								    ? heap_cpu_at(P.smp_cpu_heap, P.sampler_inc,
										  eff_smp[u] - 1u)
								    : null_smp;
					}
					dst_h = heap_cpu_at(P.sampler_heap, P.sampler_inc, smp_base);
					ID3D12Device_CopyDescriptors(P.dev, 1, &dst_h, &dst_n, hi_unit, src_hs, NULL,
								     D3D12_DESCRIPTOR_HEAP_TYPE_SAMPLER);
				} else {
					tbl_idx = 0;
				}
			}
			P.smp_last_idx[s] = tbl_idx;
			P.smp_last_hash[s] = sh;
			P.smp_last_valid[s] = 1;
		}
		smp_base = DX12P_MAX_PERSIST_SAMPLERS + (s * DX12P_SMP_TABLES_PER_SLOT + tbl_idx) * DX12P_TEX_UNITS;
		smp_gpu = heap_gpu_at(P.sampler_heap, P.sampler_inc, smp_base);
	}

	if (compute) {
		dx12r_set_cmp_root_desc_table(P.cl, 8, srv_gpu);
		dx12r_set_cmp_root_desc_table(P.cl, 9, smp_gpu);
		dx12r_set_cmp_root_desc_table(
			P.cl, 10, heap_gpu_at(P.srv_heap, P.srv_inc, P.limits.images + P.limits.extra_srv));
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	dx12p_sync_bound_root_tables_locked();
	if (P.bound_srv_gpu != srv_gpu.ptr || P.bound_srv_slot != P.srv_root_slot) {
		dx12r_set_gfx_root_desc_table(P.cl, P.srv_root_slot, srv_gpu);
		P.bound_srv_gpu = srv_gpu.ptr;
		P.bound_srv_slot = P.srv_root_slot;
	}
	if (P.bound_smp_gpu != smp_gpu.ptr || P.bound_smp_slot != P.smp_root_slot) {
		dx12r_set_gfx_root_desc_table(P.cl, P.smp_root_slot, smp_gpu);
		P.bound_smp_gpu = smp_gpu.ptr;
		P.bound_smp_slot = P.smp_root_slot;
	}
	if (P.smp_root_slot > 1u) {
		D3D12_GPU_DESCRIPTOR_HANDLE uav_gpu =
			heap_gpu_at(P.srv_heap, P.srv_inc, P.limits.images + P.limits.extra_srv);
		uint32_t uav_slot = P.smp_root_slot + 1u;
		if (P.bound_uav_gpu != uav_gpu.ptr || P.bound_uav_slot != uav_slot) {
			dx12r_set_gfx_root_desc_table(P.cl, uav_slot, uav_gpu);
			P.bound_uav_gpu = uav_gpu.ptr;
			P.bound_uav_slot = uav_slot;
		}
	}
	CTIL_N(dx12_cmd_unlock)();
}

void CTIL_N(host_dx12p_bind_textures)(uint32_t mask, const uint32_t *srv_ids, const uint32_t *smp_ids)
{
	dx12p_bind_textures(mask, srv_ids, smp_ids, 0);
}

void CTIL_N(host_dx12p_cs_bind_textures)(uint32_t mask, const uint32_t *srv_ids, const uint32_t *smp_ids)
{
	dx12p_bind_textures(mask, srv_ids, smp_ids, 1);
}

static int32_t dx12p_bind_uavs(uint32_t mask, const uint32_t *img_ids, const uint32_t *dims, int compute)
{
	uint32_t s, slot, tbl, base, h;
	struct dx12p_uav_key eff_keys[8];
	D3D12_GPU_DESCRIPTOR_HANDLE uav_gpu;
	D3D12_UNORDERED_ACCESS_VIEW_DESC uav;
	if (!mask)
		return 1;
	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.dev || !P.cl || !P.recording || !P.heaps_bound || !P.srv_cpu_heap) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!compute && !CTIL_N(dx12_cmd_has_graphics_rs_locked)((uint64_t)(uintptr_t)P.cl)) {
		CTIL_N(dx12_cmd_note_rs_drop_locked)("host_dx12p_gfx_bind_uavs", (uint64_t)(uintptr_t)P.cl);
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (compute)
		CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	slot = P.slot;
	/* Validate every active slot and build the table cache key before allocating or transitioning. */
	memset(eff_keys, 0, sizeof eff_keys);
	for (s = 0; s < 8u; s++) {
		if (mask & (1u << s)) {
			uint32_t id = img_ids[s];
			struct dx12p_target *t;
			int res_3d;
			if (id == 0u || id > P.limits.images) {
				CTIL_N(dx12_cmd_unlock)();
				return 0;
			}
			t = &P.img[id - 1u];
			res_3d = (t->flags & 2u) != 0 || t->d > 1u;
			if (!t->res || !t->has_uav || t->is_depth || !dx12p_uav_ok(t->fmt) ||
			    (t->flags & 4u) != 0 ||
			    (dims[s] != 3u && dims[s] != 4u && dims[s] != 5u) ||
			    ((dims[s] == 5u) != res_3d) ||
			    (dims[s] == 3u && t->layers > 1u)) {
				CTIL_N(dx12_cmd_unlock)();
				return 0;
			}
			eff_keys[s].id = id;
			eff_keys[s].gen = t->gen;
			eff_keys[s].dim = dims[s];
		}
	}

	/* Hash-lookup cached 16-descriptor UAV table for this frame slot. */
	h = 2166136261u;
	for (s = 0; s < 8u; s++) {
		h ^= eff_keys[s].id;
		h *= 16777619u;
		h ^= eff_keys[s].gen;
		h *= 16777619u;
		h ^= eff_keys[s].dim;
		h *= 16777619u;
	}
	uav_gpu.ptr = 0;
	if (P.cs_uav_last_valid[slot] && P.cs_uav_last_hash[slot] == h &&
	    memcmp(P.cs_uav_last_keys[slot], eff_keys, sizeof eff_keys) == 0) {
		uav_gpu.ptr = P.cs_uav_last_gpu[slot];
	} else {
		uint32_t base_slot = h & (DX12P_UAV_CACHE_SLOTS - 1u);
		uint32_t put_slot = UINT32_MAX, k;
		int cache_hit = 0;
		for (k = 0; k < 4u; k++) {
			uint32_t cs = (base_slot + k) & (DX12P_UAV_CACHE_SLOTS - 1u);
			if (P.cs_uav_cache_valid[slot][cs]) {
				if (P.cs_uav_cache_hash[slot][cs] == h &&
				    memcmp(P.cs_uav_cache_keys[slot][cs], eff_keys, sizeof eff_keys) == 0) {
					uav_gpu.ptr = P.cs_uav_cache_gpu[slot][cs];
					memcpy(P.cs_uav_last_keys[slot], eff_keys, sizeof eff_keys);
					P.cs_uav_last_gpu[slot] = uav_gpu.ptr;
					P.cs_uav_last_hash[slot] = h;
					P.cs_uav_last_valid[slot] = 1;
					cache_hit = 1;
					break;
				}
			} else if (put_slot == UINT32_MAX) {
				put_slot = cs;
			}
		}
		if (!cache_hit) {
			D3D12_CPU_DESCRIPTOR_HANDLE null_tex_uav;
			if (P.cs_uav_used[slot] >= DX12P_CS_UAV_TABLES_PER_SLOT) {
				CTIL_N(dx12_cmd_unlock)();
				return 0;
			}
			tbl = P.cs_uav_used[slot]++;
			base = P.limits.images + P.limits.extra_srv + 16u + P.limits.extra_cbv + DX12P_MAX_SO_UAV +
			       (slot * DX12P_CS_UAV_TABLES_PER_SLOT + tbl) * 16u;
			/* Copy static u0..u7 buffer UAVs (u1 = P.ssbo_buf, others null) in one call. */
			ID3D12Device_CopyDescriptorsSimple(
				P.dev, 8u,
				heap_cpu_at(P.srv_heap, P.srv_inc, base),
				heap_cpu_at(P.srv_cpu_heap, P.srv_inc,
					    P.limits.images + DX12P_MAX_SRV_VIEWS + 1u),
				D3D12_DESCRIPTOR_HEAP_TYPE_CBV_SRV_UAV);
			null_tex_uav = heap_cpu_at(P.srv_cpu_heap, P.srv_inc,
						   P.limits.images + DX12P_MAX_SRV_VIEWS + 9u);
			/* Populate u8..u15: bound storage-image UAVs or copied static null Texture2D UAV. */
			for (s = 0; s < 8u; s++) {
				if (mask & (1u << s)) {
					uint32_t id = img_ids[s];
					struct dx12p_target *t = &P.img[id - 1u];
					memset(&uav, 0, sizeof uav);
					uav.Format = dx12p_uav_format(t->fmt);
					if (dims[s] == 5u) {
						uav.ViewDimension = D3D12_UAV_DIMENSION_TEXTURE3D;
						uav.Texture3D.WSize = t->d ? t->d : 1u;
					} else if (dims[s] == 4u) {
						uav.ViewDimension = D3D12_UAV_DIMENSION_TEXTURE2DARRAY;
						uav.Texture2DArray.ArraySize = t->layers ? t->layers : 1u;
					} else {
						uav.ViewDimension = D3D12_UAV_DIMENSION_TEXTURE2D;
					}
					ID3D12Device_CreateUnorderedAccessView(
						P.dev, t->res, NULL, &uav,
						heap_cpu_at(P.srv_heap, P.srv_inc, base + 8u + s));
				} else {
					ID3D12Device_CopyDescriptorsSimple(
						P.dev, 1u,
						heap_cpu_at(P.srv_heap, P.srv_inc, base + 8u + s),
						null_tex_uav,
						D3D12_DESCRIPTOR_HEAP_TYPE_CBV_SRV_UAV);
				}
			}
			uav_gpu = heap_gpu_at(P.srv_heap, P.srv_inc, base);
			if (put_slot == UINT32_MAX)
				put_slot = base_slot;
			memcpy(P.cs_uav_cache_keys[slot][put_slot], eff_keys, sizeof eff_keys);
			P.cs_uav_cache_hash[slot][put_slot] = h;
			P.cs_uav_cache_gpu[slot][put_slot] = uav_gpu.ptr;
			P.cs_uav_cache_valid[slot][put_slot] = 1;
			memcpy(P.cs_uav_last_keys[slot], eff_keys, sizeof eff_keys);
			P.cs_uav_last_gpu[slot] = uav_gpu.ptr;
			P.cs_uav_last_hash[slot] = h;
			P.cs_uav_last_valid[slot] = 1;
		}
	}

	/* Always update active UAV tracking and transition bound storage images to UNORDERED_ACCESS. */
	for (s = 0; s < 8u; s++) {
		P.cs_uav_res[s] = NULL;
		P.cs_uav_img[s] = 0u;
		if (mask & (1u << s)) {
			uint32_t id = img_ids[s];
			struct dx12p_target *t = &P.img[id - 1u];
			t->used = 1;
			P.cs_uav_res[s] = t->res;
			P.cs_uav_img[s] = id;
			if (t->state != D3D12_RESOURCE_STATE_UNORDERED_ACCESS) {
				queue_transition_barrier(t->res, t->state, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
				t->state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
			}
		}
	}
	flush_pending_barriers();
	if (compute) {
		dx12r_set_cmp_root_desc_table(P.cl, 10, uav_gpu);
	} else {
		dx12p_sync_bound_root_tables_locked();
		dx12r_set_gfx_root_desc_table(P.cl, P.smp_root_slot + 1u, uav_gpu);
		P.bound_uav_gpu = uav_gpu.ptr;
		P.bound_uav_slot = P.smp_root_slot + 1u;
	}
	CTIL_N(dx12_poll_debug_messages)(compute ? "host_dx12p_cs_bind_uavs" : "host_dx12p_gfx_bind_uavs");
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

int32_t CTIL_N(host_dx12p_cs_bind_uavs)(uint32_t mask, const uint32_t *img_ids, const uint32_t *dims)
{
	return dx12p_bind_uavs(mask, img_ids, dims, 1);
}

int32_t CTIL_N(host_dx12p_gfx_bind_uavs)(uint32_t mask, const uint32_t *img_ids, const uint32_t *dims)
{
	return dx12p_bind_uavs(mask, img_ids, dims, 0);
}

void CTIL_N(host_dx12p_bind_uav_u1)(uint32_t dst_off, uint32_t upload_off, uint32_t bytes)
{
	uint32_t aligned;
	if (!P.open || !P.cl || !P.ssbo_buf || !P.upload_buf)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	if (bytes > 0u) {
		aligned = (bytes + 3u) & ~3u;
		if ((uint64_t)dst_off + aligned <= P.limits.ssbo &&
		    (uint64_t)upload_off + aligned <= P.upload_size) {
			uint32_t end_off = dst_off + aligned;
			/* Stay in COPY_DEST across consecutive disjoint uploads; COPY_DEST -> UAV is
			   deferred until dispatch / draw / readback (dx12p_flush_barriers_for_cmd /
			   consumers). Emit a WAW sync barrier only if a subsequent upload overlaps
			   the dirty COPY_DEST span [ssbo_dirty_lo, ssbo_dirty_hi). */
			if (P.ssbo_state != D3D12_RESOURCE_STATE_COPY_DEST) {
				queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_COPY_DEST);
				P.ssbo_state = D3D12_RESOURCE_STATE_COPY_DEST;
				P.ssbo_dirty_lo = 0u;
				P.ssbo_dirty_hi = 0u;
				flush_pending_barriers();
			} else if (P.ssbo_dirty_lo < P.ssbo_dirty_hi &&
				   dst_off < P.ssbo_dirty_hi && end_off > P.ssbo_dirty_lo) {
				queue_transition_barrier(P.ssbo_buf, D3D12_RESOURCE_STATE_COPY_DEST,
							 D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
				flush_pending_barriers();
				queue_transition_barrier(P.ssbo_buf, D3D12_RESOURCE_STATE_UNORDERED_ACCESS,
							 D3D12_RESOURCE_STATE_COPY_DEST);
				flush_pending_barriers();
				P.ssbo_dirty_lo = 0u;
				P.ssbo_dirty_hi = 0u;
			}
			dx12r_copy_buffer_region(P.cl, P.ssbo_buf, dst_off, P.upload_buf, upload_off, aligned);
			if (P.ssbo_dirty_lo >= P.ssbo_dirty_hi) {
				P.ssbo_dirty_lo = dst_off;
				P.ssbo_dirty_hi = end_off;
			} else {
				if (dst_off < P.ssbo_dirty_lo) P.ssbo_dirty_lo = dst_off;
				if (end_off > P.ssbo_dirty_hi) P.ssbo_dirty_hi = end_off;
			}
		}
	} else if (P.ssbo_state != D3D12_RESOURCE_STATE_UNORDERED_ACCESS) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
		P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	}
	CTIL_N(dx12_cmd_unlock)();
}

int32_t CTIL_N(host_dx12p_copy_up_to_ssbo)(uint32_t dst_off, uint32_t upload_off, uint32_t bytes)
{
	uint32_t end_off;
	if (!P.open || !P.cl || !P.ssbo_buf || !P.upload_buf || bytes == 0u)
		return 0;
	if ((uint64_t)dst_off + (uint64_t)bytes > P.limits.ssbo ||
	    (uint64_t)upload_off + (uint64_t)bytes > P.upload_size)
		return 0;
	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.cl || !P.ssbo_buf || !P.upload_buf) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	end_off = dst_off + bytes;
	if (P.ssbo_state != D3D12_RESOURCE_STATE_COPY_DEST) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_COPY_DEST);
		P.ssbo_state = D3D12_RESOURCE_STATE_COPY_DEST;
		P.ssbo_dirty_lo = 0u;
		P.ssbo_dirty_hi = 0u;
		flush_pending_barriers();
	} else if (P.ssbo_dirty_lo < P.ssbo_dirty_hi &&
		   dst_off < P.ssbo_dirty_hi && end_off > P.ssbo_dirty_lo) {
		queue_transition_barrier(P.ssbo_buf, D3D12_RESOURCE_STATE_COPY_DEST,
					 D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
		flush_pending_barriers();
		queue_transition_barrier(P.ssbo_buf, D3D12_RESOURCE_STATE_UNORDERED_ACCESS,
					 D3D12_RESOURCE_STATE_COPY_DEST);
		flush_pending_barriers();
		P.ssbo_dirty_lo = 0u;
		P.ssbo_dirty_hi = 0u;
	}
	dx12r_copy_buffer_region(P.cl, P.ssbo_buf, dst_off, P.upload_buf, upload_off, bytes);
	queue_transition_barrier(P.ssbo_buf, D3D12_RESOURCE_STATE_COPY_DEST,
				 D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	flush_pending_barriers();
	P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	P.ssbo_dirty_lo = 0u;
	P.ssbo_dirty_hi = 0u;
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

int32_t CTIL_N(host_dx12p_copy_ssbo)(uint32_t dst_off, uint32_t src_off, uint32_t bytes)
{
	uint32_t rem;
	int backward;
	if (!P.open || !P.ssbo_buf || bytes == 0u)
		return 0;
	if ((uint64_t)dst_off + bytes > P.limits.ssbo || (uint64_t)src_off + bytes > P.limits.ssbo)
		return 0;
	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.ssbo_buf) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	if (!P.ssbo_scratch) {
		uint64_t cap = 4u * 1024u * 1024u;
		if (create_committed_buf(cap, D3D12_HEAP_TYPE_DEFAULT, D3D12_RESOURCE_STATE_COMMON,
					 &P.ssbo_scratch) != 0) {
			CTIL_N(dx12_cmd_unlock)();
			return 0;
		}
		P.ssbo_scratch_cap = cap;
		P.ssbo_scratch_state = D3D12_RESOURCE_STATE_COMMON;
	}
	backward = (dst_off > src_off && (uint64_t)dst_off < (uint64_t)src_off + bytes);
	rem = bytes;
	while (rem > 0u) {
		uint32_t chunk = rem;
		uint32_t off;
		if ((uint64_t)chunk > P.ssbo_scratch_cap)
			chunk = (uint32_t)P.ssbo_scratch_cap;
		off = backward ? (rem - chunk) : (bytes - rem);
		if (P.ssbo_state != D3D12_RESOURCE_STATE_COPY_SOURCE) {
			queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_COPY_SOURCE);
			P.ssbo_state = D3D12_RESOURCE_STATE_COPY_SOURCE;
		}
		if (P.ssbo_scratch_state != D3D12_RESOURCE_STATE_COPY_DEST) {
			queue_transition_barrier(P.ssbo_scratch, P.ssbo_scratch_state, D3D12_RESOURCE_STATE_COPY_DEST);
			P.ssbo_scratch_state = D3D12_RESOURCE_STATE_COPY_DEST;
		}
		flush_pending_barriers();
		dx12r_copy_buffer_region(P.cl, P.ssbo_scratch, 0, P.ssbo_buf, src_off + off, chunk);
		queue_transition_barrier(P.ssbo_scratch, D3D12_RESOURCE_STATE_COPY_DEST, D3D12_RESOURCE_STATE_COPY_SOURCE);
		P.ssbo_scratch_state = D3D12_RESOURCE_STATE_COPY_SOURCE;
		queue_transition_barrier(P.ssbo_buf, D3D12_RESOURCE_STATE_COPY_SOURCE, D3D12_RESOURCE_STATE_COPY_DEST);
		P.ssbo_state = D3D12_RESOURCE_STATE_COPY_DEST;
		flush_pending_barriers();
		dx12r_copy_buffer_region(P.cl, P.ssbo_buf, dst_off + off, P.ssbo_scratch, 0, chunk);
		rem -= chunk;
	}
	if (P.ssbo_scratch_state != D3D12_RESOURCE_STATE_COMMON) {
		queue_transition_barrier(P.ssbo_scratch, P.ssbo_scratch_state, D3D12_RESOURCE_STATE_COMMON);
		P.ssbo_scratch_state = D3D12_RESOURCE_STATE_COMMON;
	}
	if (P.ssbo_state != D3D12_RESOURCE_STATE_UNORDERED_ACCESS) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
		P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
		flush_pending_barriers();
	}
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

void CTIL_N(host_dx12p_cs_barrier)(void)
{
	uint32_t s;
	CTIL_N(dx12_cmd_lock)();
	if (P.open && P.cl && P.recording) {
		if (P.ssbo_buf) {
			if (P.ssbo_state == D3D12_RESOURCE_STATE_COPY_DEST) {
				queue_transition_barrier(P.ssbo_buf, P.ssbo_state,
							 D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
				P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
			} else if (P.ssbo_state == D3D12_RESOURCE_STATE_UNORDERED_ACCESS) {
				queue_uav_barrier(P.ssbo_buf);
			}
		}
		for (s = 0; s < 8u; s++) {
			if (P.cs_uav_res[s])
				queue_uav_barrier(P.cs_uav_res[s]);
		}
		for (s = 0; s < 8u; s++) {
			if (P.cs_uav_res[s]) {
				if (P.cs_uav_img[s] > 0u && P.cs_uav_img[s] <= P.limits.images) {
					struct dx12p_target *t = &P.img[P.cs_uav_img[s] - 1u];
					if (t->res == P.cs_uav_res[s] && !t->has_rtv &&
					    t->state == D3D12_RESOURCE_STATE_UNORDERED_ACCESS) {
						D3D12_RESOURCE_STATES dst = D3D12_RESOURCE_STATE_NON_PIXEL_SHADER_RESOURCE |
									    D3D12_RESOURCE_STATE_PIXEL_SHADER_RESOURCE;
						queue_transition_barrier(t->res, t->state, dst);
						t->state = dst;
					}
				}
				P.cs_uav_res[s] = NULL;
				P.cs_uav_img[s] = 0u;
			}
		}
		flush_pending_barriers();
	}
	CTIL_N(dx12_cmd_unlock)();
}

static ID3D12CommandSignature *dx12p_get_ind_sig_locked(uint32_t kind, uint32_t stride)
{
	uint32_t min_stride, i;
	D3D12_INDIRECT_ARGUMENT_DESC arg;
	D3D12_COMMAND_SIGNATURE_DESC desc;
	ID3D12CommandSignature *sig = NULL;
	if (!P.dev || kind > 2u)
		return NULL;
	min_stride = (kind == 0u) ? 16u : (kind == 1u ? 20u : 12u);
	if (stride == 0u)
		stride = min_stride;
	if (stride < min_stride || (stride & 3u) != 0u)
		return NULL;
	for (i = 0; i < P.ind_sig_n && i < 16u; i++) {
		if (P.ind_sigs[i].kind == kind && P.ind_sigs[i].stride == stride)
			return P.ind_sigs[i].sig;
	}
	if (P.ind_sig_n >= 16u)
		return NULL;
	memset(&arg, 0, sizeof arg);
	if (kind == 0u)
		arg.Type = D3D12_INDIRECT_ARGUMENT_TYPE_DRAW;
	else if (kind == 1u)
		arg.Type = D3D12_INDIRECT_ARGUMENT_TYPE_DRAW_INDEXED;
	else
		arg.Type = D3D12_INDIRECT_ARGUMENT_TYPE_DISPATCH;
	memset(&desc, 0, sizeof desc);
	desc.ByteStride = stride;
	desc.NumArgumentDescs = 1u;
	desc.pArgumentDescs = &arg;
	desc.NodeMask = 0u;
	if (FAILED(ID3D12Device_CreateCommandSignature(P.dev, &desc, NULL,
	                                               &IID_ID3D12CommandSignature, (void **)&sig)) || !sig)
		return NULL;
	P.ind_sigs[P.ind_sig_n].kind = kind;
	P.ind_sigs[P.ind_sig_n].stride = stride;
	P.ind_sigs[P.ind_sig_n].sig = sig;
	P.ind_sig_n++;
	return sig;
}

uint32_t CTIL_N(host_dx12p_execute_indirect)(uint32_t kind, uint32_t arg_src, uint64_t arg_off,
	uint32_t count_src, uint64_t count_off, uint32_t max_count, uint32_t stride)
{
	ID3D12CommandSignature *sig;
	ID3D12Resource *arg_res = NULL, *cnt_res = NULL;
	uint64_t arg_limit = 0, cnt_limit = 0, need_bytes;
	uint32_t min_stride;
	if (!P.open || kind > 2u)
		return 0u;
	/* max_count == 0 is a clean no-op without issuing an invalid draw/dispatch */
	if (max_count == 0u)
		return 1u;
	min_stride = (kind == 0u) ? 16u : (kind == 1u ? 20u : 12u);
	if (stride == 0u)
		stride = min_stride;
	if (stride < min_stride || (stride & 3u) != 0u || (arg_off & 3u) != 0u)
		return 0u;
	if (count_src != 0u && (count_off & 3u) != 0u)
		return 0u;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording || !P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	if (kind == 2u)
		CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	if (arg_src == 1u) {
		arg_res = P.upload_buf;
		arg_limit = P.upload_size;
	} else if (arg_src == 2u) {
		arg_res = P.ssbo_buf;
		arg_limit = P.limits.ssbo;
	}
	if (count_src == 1u) {
		cnt_res = P.upload_buf;
		cnt_limit = P.upload_size;
	} else if (count_src == 2u) {
		cnt_res = P.ssbo_buf;
		cnt_limit = P.limits.ssbo;
	}
	need_bytes = (uint64_t)(max_count - 1u) * (uint64_t)stride + (uint64_t)min_stride;
	if (!arg_res || arg_off > arg_limit || arg_limit - arg_off < need_bytes ||
	    (count_src != 0u && (!cnt_res || count_off > cnt_limit || cnt_limit - count_off < 4u))) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	sig = dx12p_get_ind_sig_locked(kind, stride);
	if (!sig) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	/* For compute DispatchIndirect from P.ssbo_buf, copy the 12-byte grid args into P.ssbo_scratch
	   so P.ssbo_buf stays in UNORDERED_ACCESS for u1 UAV reads/writes during the dispatched shader. */
	if (kind == 2u && arg_src == 2u) {
		if (!P.ssbo_scratch) {
			uint64_t cap = 4u * 1024u * 1024u;
			if (create_committed_buf(cap, D3D12_HEAP_TYPE_DEFAULT, D3D12_RESOURCE_STATE_COMMON,
						 &P.ssbo_scratch) != 0) {
				CTIL_N(dx12_cmd_unlock)();
				return 0u;
			}
			P.ssbo_scratch_cap = cap;
			P.ssbo_scratch_state = D3D12_RESOURCE_STATE_COMMON;
		}
		if (P.ssbo_state != D3D12_RESOURCE_STATE_COPY_SOURCE) {
			queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_COPY_SOURCE);
			P.ssbo_state = D3D12_RESOURCE_STATE_COPY_SOURCE;
		}
		if (P.ssbo_scratch_state != D3D12_RESOURCE_STATE_COPY_DEST) {
			queue_transition_barrier(P.ssbo_scratch, P.ssbo_scratch_state, D3D12_RESOURCE_STATE_COPY_DEST);
			P.ssbo_scratch_state = D3D12_RESOURCE_STATE_COPY_DEST;
		}
		flush_pending_barriers();
		dx12r_copy_buffer_region(P.cl, P.ssbo_scratch, 0u, P.ssbo_buf, arg_off, 12u);
		queue_transition_barrier(P.ssbo_scratch, D3D12_RESOURCE_STATE_COPY_DEST,
		                         D3D12_RESOURCE_STATE_INDIRECT_ARGUMENT);
		P.ssbo_scratch_state = D3D12_RESOURCE_STATE_INDIRECT_ARGUMENT;
		queue_transition_barrier(P.ssbo_buf, D3D12_RESOURCE_STATE_COPY_SOURCE,
		                         D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
		P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
		arg_res = P.ssbo_scratch;
		arg_off = 0u;
	} else if ((arg_src == 2u || count_src == 2u) && P.ssbo_state != D3D12_RESOURCE_STATE_GENERIC_READ) {
		/* GENERIC_READ includes INDIRECT_ARGUMENT + VB/IB/SRV/COPY_SOURCE, avoiding state conflicts
		   when P.ssbo_buf simultaneously backs vertices/indices and indirect draw arguments. */
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_GENERIC_READ);
		P.ssbo_state = D3D12_RESOURCE_STATE_GENERIC_READ;
	} else if (arg_src != 2u && count_src != 2u &&
		   P.ssbo_buf && P.ssbo_state == D3D12_RESOURCE_STATE_COPY_DEST) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
		P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	}
	flush_pending_barriers();
	(void)async_rec_drain(&P.rec_q);
	ID3D12GraphicsCommandList_ExecuteIndirect(P.cl, sig, max_count, arg_res, arg_off,
	                                          cnt_res, cnt_res ? count_off : 0u);
	CTIL_N(dx12_cmd_unlock)();
	return 1u;
}

/* Async GPU-side semaphore release + guest 614.4 MHz timestamp write into persistent P.ssbo_buf at SSBO_OFF.
   Payload bytes (4 or 16: {lo, hi, ts_lo, ts_hi} in the guest 614.4 MHz clock domain) are staged in P.upload_buf at UP_OFF. */
uint32_t CTIL_N(host_dx12p_write_gpu_sem)(uint32_t ssbo_off, uint32_t up_off, uint32_t four_words)
{
	uint32_t bytes = four_words ? 16u : 4u;
	uint32_t align_mask = four_words ? 7u : 3u;
	if (!P.open || !P.ssbo_buf || !P.upload_buf ||
	    (ssbo_off & align_mask) != 0u || (up_off & align_mask) != 0u ||
	    (uint64_t)ssbo_off > (uint64_t)P.limits.ssbo || (uint64_t)P.limits.ssbo - (uint64_t)ssbo_off < (uint64_t)bytes ||
	    (uint64_t)up_off > P.upload_size || P.upload_size - (uint64_t)up_off < (uint64_t)bytes)
		return 0u;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording || !P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	if (P.ssbo_state != D3D12_RESOURCE_STATE_COPY_DEST) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_COPY_DEST);
		P.ssbo_state = D3D12_RESOURCE_STATE_COPY_DEST;
	}
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.ssbo_buf, (UINT64)ssbo_off,
		P.upload_buf, (UINT64)up_off, (UINT64)bytes);
	queue_transition_barrier(P.ssbo_buf, D3D12_RESOURCE_STATE_COPY_DEST, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	flush_pending_barriers();
	CTIL_N(dx12_cmd_unlock)();
	return 1u;
}

uint32_t CTIL_N(host_dx12p_set_predication)(uint32_t src, uint64_t offset, uint32_t invert)
{
	ID3D12Resource *res = NULL;
	uint64_t limit = 0;
	D3D12_PREDICATION_OP op;
	if (!P.open)
		return 0u;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording || !P.cl) {
		P.pred_active = 0u;
		CTIL_N(dx12_cmd_unlock)();
		return (src == 0u) ? 1u : 0u;
	}
	if (src == 0u) {
		if (P.pred_active) {
			(void)async_rec_drain(&P.rec_q);
			ID3D12GraphicsCommandList_SetPredication(P.cl, NULL, 0u, D3D12_PREDICATION_OP_EQUAL_ZERO);
			P.pred_active = 0u;
		}
		CTIL_N(dx12_cmd_unlock)();
		return 1u;
	}
	/* D3D12 SetPredication requires 8-byte alignment and reads a 64-bit UINT64 predicate. */
	if ((offset & 7u) != 0u) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	if (src == 1u) {
		res = P.upload_buf;
		limit = P.upload_size;
	} else if (src == 2u) {
		res = P.ssbo_buf;
		limit = P.limits.ssbo;
	} else if (src == 3u) {
		res = P.qpred_buf;
		limit = DX12P_QPRED_BYTES;
	}
	if (!res || offset + 8u > limit) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	/* GENERIC_READ includes D3D12_RESOURCE_STATE_PREDICATION + VB/IB/INDIRECT_ARGUMENT. */
	if (src == 2u && P.ssbo_state != D3D12_RESOURCE_STATE_GENERIC_READ) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_GENERIC_READ);
		P.ssbo_state = D3D12_RESOURCE_STATE_GENERIC_READ;
	} else if (src == 3u && P.qpred_state != D3D12_RESOURCE_STATE_PREDICATION) {
		transition_qpred_buf(D3D12_RESOURCE_STATE_PREDICATION);
	}
	flush_pending_barriers();
	op = invert ? D3D12_PREDICATION_OP_NOT_EQUAL_ZERO : D3D12_PREDICATION_OP_EQUAL_ZERO;
	(void)async_rec_drain(&P.rec_q);
	ID3D12GraphicsCommandList_SetPredication(P.cl, res, offset, op);
	P.pred_active = 1u;
	CTIL_N(dx12_cmd_unlock)();
	return 1u;
}

uint64_t CTIL_N(host_dx12p_ssbo_gpu_va)(uint32_t offset)
{
	if (!P.open || !P.ssbo_buf || offset >= P.limits.ssbo)
		return 0;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (P.ssbo_state != D3D12_RESOURCE_STATE_GENERIC_READ) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_GENERIC_READ);
		P.ssbo_state = D3D12_RESOURCE_STATE_GENERIC_READ;
		flush_pending_barriers();
	}
	CTIL_N(dx12_cmd_unlock)();
	return ID3D12Resource_GetGPUVirtualAddress(P.ssbo_buf) + (uint64_t)offset;
}


static int dx12p_ensure_cs_cb_locked(uint32_t slot)
{
	if (slot >= DX12P_IN_FLIGHT)
		return 0;
	if (!P.cs_cb_buf[slot]) {
		if (create_committed_buf(P.limits.cs_cb, D3D12_HEAP_TYPE_DEFAULT, D3D12_RESOURCE_STATE_COMMON,
					 &P.cs_cb_buf[slot]) != 0)
			return 0;
		P.cs_cb_state[slot] = D3D12_RESOURCE_STATE_COMMON;
	}
	return 1;
}

int32_t CTIL_N(host_dx12p_copy_up_to_cb)(uint32_t dst_off, uint32_t up_off, uint32_t bytes)
{
	uint32_t s;
	if (!P.open || bytes == 0u || (uint64_t)dst_off + bytes > P.limits.cs_cb)
		return 0;
	CTIL_N(dx12_cmd_lock)();
	if (!P.open || (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) || !P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	s = P.slot;
	if (!P.upload_buf || (uint64_t)up_off + bytes > P.upload_size || !dx12p_ensure_cs_cb_locked(s)) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (P.cs_cb_state[s] != D3D12_RESOURCE_STATE_COPY_DEST) {
		queue_transition_barrier(P.cs_cb_buf[s], P.cs_cb_state[s], D3D12_RESOURCE_STATE_COPY_DEST);
		P.cs_cb_state[s] = D3D12_RESOURCE_STATE_COPY_DEST;
	}
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, P.cs_cb_buf[s], dst_off, P.upload_buf, up_off, bytes);
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

int32_t CTIL_N(host_dx12p_copy_ssbo_to_cb)(uint32_t dst_off, uint32_t src_off, uint32_t bytes)
{
	static uint32_t k_eb = 0u, k_bar = 0u;
	uint32_t s;
	D3D12_RESOURCE_STATES prev_ssbo;
	int cb_was_copy_dest;
	if (!P.open || !P.ssbo_buf || bytes == 0u ||
	    (uint64_t)dst_off + bytes > P.limits.cs_cb ||
	    (uint64_t)src_off + bytes > P.limits.ssbo)
		return 0;
	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.ssbo_buf || (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) || !P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	s = P.slot;
	if (!dx12p_ensure_cs_cb_locked(s)) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	prev_ssbo = P.ssbo_state;
	if (prev_ssbo != D3D12_RESOURCE_STATE_GENERIC_READ &&
	    prev_ssbo != D3D12_RESOURCE_STATE_COPY_SOURCE) {
		queue_transition_barrier(P.ssbo_buf, prev_ssbo, D3D12_RESOURCE_STATE_COPY_SOURCE);
		P.ssbo_state = D3D12_RESOURCE_STATE_COPY_SOURCE;
	}
	cb_was_copy_dest = (P.cs_cb_state[s] == D3D12_RESOURCE_STATE_COPY_DEST);
	if (!cb_was_copy_dest) {
		queue_transition_barrier(P.cs_cb_buf[s], P.cs_cb_state[s], D3D12_RESOURCE_STATE_COPY_DEST);
		P.cs_cb_state[s] = D3D12_RESOURCE_STATE_COPY_DEST;
	}
	flush_pending_barriers();
	if (cb_was_copy_dest) {
		int eb_done = 0;
		if (!k_eb) {
			k_eb = dx12_cap_hash("enhanced-barriers");
			k_bar = dx12_cap_hash("ID3D12GraphicsCommandList7::Barrier");
		}
		if (CTIL_N(host_dx12_on)(k_eb) && CTIL_N(host_dx12_on)(k_bar)) {
			D3D12_BUFFER_BARRIER bb;
			D3D12_BARRIER_GROUP grp;
			bb.SyncBefore = D3D12_BARRIER_SYNC_COPY;
			bb.SyncAfter = D3D12_BARRIER_SYNC_COPY;
			bb.AccessBefore = D3D12_BARRIER_ACCESS_COPY_DEST;
			bb.AccessAfter = D3D12_BARRIER_ACCESS_COPY_DEST;
			bb.pResource = P.cs_cb_buf[s];
			bb.Offset = 0u;
			bb.Size = ~(UINT64)0u;
			grp.Type = D3D12_BARRIER_TYPE_BUFFER;
			grp.NumBarriers = 1u;
			grp.pBufferBarriers = &bb;
			eb_done = CTIL_N(dx12_cmd_emit_enhanced_barriers)(P.cl, 1u, &grp);
		}
		if (!eb_done) {
			queue_transition_barrier(P.cs_cb_buf[s], D3D12_RESOURCE_STATE_COPY_DEST,
						 D3D12_RESOURCE_STATE_COMMON);
			flush_pending_barriers();
			queue_transition_barrier(P.cs_cb_buf[s], D3D12_RESOURCE_STATE_COMMON,
						 D3D12_RESOURCE_STATE_COPY_DEST);
			flush_pending_barriers();
		}
	}
	dx12r_copy_buffer_region(P.cl, P.cs_cb_buf[s], dst_off, P.ssbo_buf, src_off, bytes);
	if (prev_ssbo != D3D12_RESOURCE_STATE_GENERIC_READ) {
		queue_transition_barrier(P.ssbo_buf, D3D12_RESOURCE_STATE_COPY_SOURCE,
					 D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
		P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
		flush_pending_barriers();
	}
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

uint64_t CTIL_N(host_dx12p_cb_gpu_va)(uint32_t offset)
{
	uint32_t s;
	uint64_t va;
	if (!P.open || offset >= P.limits.cs_cb)
		return 0;
	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.recording || !P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	s = P.slot;
	if (s >= DX12P_IN_FLIGHT || !P.cs_cb_buf[s]) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (P.cs_cb_state[s] != D3D12_RESOURCE_STATE_VERTEX_AND_CONSTANT_BUFFER) {
		queue_transition_barrier(P.cs_cb_buf[s], P.cs_cb_state[s],
					 D3D12_RESOURCE_STATE_VERTEX_AND_CONSTANT_BUFFER);
		P.cs_cb_state[s] = D3D12_RESOURCE_STATE_VERTEX_AND_CONSTANT_BUFFER;
		flush_pending_barriers();
	}
	va = ID3D12Resource_GetGPUVirtualAddress(P.cs_cb_buf[s]) + (uint64_t)offset;
	CTIL_N(dx12_cmd_unlock)();
	return va;
}

static void dx12p_restore_ssbo_from_copy_source(void)
{
	CTIL_N(dx12_cmd_lock)();
	if (P.open && P.ssbo_buf && P.recording && P.cl &&
	    P.ssbo_state == D3D12_RESOURCE_STATE_COPY_SOURCE) {
		queue_transition_barrier(P.ssbo_buf, D3D12_RESOURCE_STATE_COPY_SOURCE,
		                         D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
		P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	}
	CTIL_N(dx12_cmd_unlock)();
}

int32_t CTIL_N(host_dx12p_read_ssbo_at)(uint32_t src_off, uint32_t dst_off, uint32_t bytes, uint32_t total_bytes)
{
	uint64_t need_cap;
	int is_idx = ((src_off & 0x80000000u) != 0u);
	uint32_t local_off = is_idx ? (src_off & 0x7FFFFFFFu) : src_off;
	uint32_t s = P.slot;
	ID3D12Resource *src_res = is_idx ? (s < DX12P_IN_FLIGHT ? P.idxrepack_buf[s] : NULL) : P.ssbo_buf;
	uint64_t src_cap = is_idx ? (uint64_t)DX12P_DETILE_BYTES : P.limits.ssbo;
	if (!P.open || !src_res || bytes == 0u || total_bytes == 0u ||
	    (uint64_t)local_off + bytes > src_cap ||
	    (uint64_t)dst_off + bytes > total_bytes || total_bytes > src_cap) {
		if (!is_idx && dst_off > 0u)
			dx12p_restore_ssbo_from_copy_source();
		return -1;
	}
	if (dst_off == 0u) {
		if (P.wb_pending && P.wb_fence_val > 0) {
			wait_fence_value(P.wb_fence_val);
			finish_pending_wb();
		}
		if (P.wb_pending && P.wb_fence_val == 0) {
			CTIL_N(host_dx12p_flush)();
			if (P.wb_fence_val > 0)
				wait_fence_value(P.wb_fence_val);
			finish_pending_wb();
		}
		need_cap = total_bytes > P.limits.writeback ? total_bytes : P.limits.writeback;
		if (ensure_wb_staging(need_cap) != 0)
			return -1;
	} else if (!P.wb_staging || (uint64_t)dst_off + bytes > P.wb_ptr_cap) {
		if (!is_idx)
			dx12p_restore_ssbo_from_copy_source();
		return -1;
	}
	if (!dx12p_readback_lock_begin())
		return -1;
	s = P.slot;
	src_res = is_idx ? (s < DX12P_IN_FLIGHT ? P.idxrepack_buf[s] : NULL) : P.ssbo_buf;
	if (!src_res) {
		CTIL_N(dx12_cmd_unlock)();
		return -1;
	}
	if (is_idx) {
		if (P.idxrepack_state[s] != D3D12_RESOURCE_STATE_GENERIC_READ &&
		    P.idxrepack_state[s] != D3D12_RESOURCE_STATE_COPY_SOURCE) {
			queue_transition_barrier(src_res, P.idxrepack_state[s], D3D12_RESOURCE_STATE_GENERIC_READ);
			P.idxrepack_state[s] = D3D12_RESOURCE_STATE_GENERIC_READ;
		}
	} else if (P.ssbo_state != D3D12_RESOURCE_STATE_COPY_SOURCE) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_COPY_SOURCE);
		P.ssbo_state = D3D12_RESOURCE_STATE_COPY_SOURCE;
	}
	flush_pending_barriers();
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	P.wb_direct_ssbo = 0;
	dx12r_copy_buffer_region(P.cl, P.wb_staging, dst_off, src_res, local_off, bytes);
	if (dst_off + bytes == total_bytes) {
		if (!is_idx) {
			queue_transition_barrier(P.ssbo_buf, D3D12_RESOURCE_STATE_COPY_SOURCE, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
			P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
		}

		P.wb_entries[0].fp_off = 0;
		P.wb_entries[0].total_bytes = total_bytes;
		P.wb_entries[0].off = 0;
		P.wb_entries[0].w = total_bytes;
		P.wb_entries[0].h = 1;
		P.wb_entries[0].texel_bytes = 1;
		P.wb_entries[0].pitch = total_bytes;
		P.wb_count = 1;
		P.wb_stage_used = total_bytes;
		P.wb_pending = 1;
		P.wb_fence_val = 0;
	}
	CTIL_N(dx12_cmd_unlock)();
	return 0;
}

int32_t CTIL_N(host_dx12p_read_ssbo)(uint32_t src_off, uint32_t bytes)
{
	return CTIL_N(host_dx12p_read_ssbo_at)(src_off, 0u, bytes, bytes);
}

int32_t CTIL_N(host_dx12p_read_ssbo_ring)(uint32_t src_off, uint32_t dst_off, uint32_t bytes, uint32_t end_batch)
{
	int is_idx = ((src_off & 0x80000000u) != 0u);
	uint32_t local_off = is_idx ? (src_off & 0x7FFFFFFFu) : src_off;
	uint32_t s = P.slot;
	ID3D12Resource *src_res = is_idx ? (s < DX12P_IN_FLIGHT ? P.idxrepack_buf[s] : NULL) : P.ssbo_buf;
	uint64_t src_cap = is_idx ? (uint64_t)DX12P_DETILE_BYTES : P.limits.ssbo;
	uint64_t need_cap = P.limits.writeback;
	if (!P.open || !src_res || bytes == 0u ||
	    (uint64_t)local_off + bytes > src_cap ||
	    (uint64_t)dst_off + bytes > need_cap) {
		if (!is_idx)
			dx12p_restore_ssbo_from_copy_source();
		return -1;
	}
	if (!P.wb_staging || P.wb_staging_cap < need_cap) {
		if (ensure_wb_staging(need_cap) != 0) {
			if (!is_idx)
				dx12p_restore_ssbo_from_copy_source();
			return -1;
		}
	}
	if (!P.wb_mapped) {
		if (!is_idx)
			dx12p_restore_ssbo_from_copy_source();
		return -1;
	}
	if (!dx12p_readback_lock_begin()) {
		if (!is_idx)
			dx12p_restore_ssbo_from_copy_source();
		return -1;
	}
	s = P.slot;
	src_res = is_idx ? (s < DX12P_IN_FLIGHT ? P.idxrepack_buf[s] : NULL) : P.ssbo_buf;
	if (!src_res) {
		CTIL_N(dx12_cmd_unlock)();
		if (!is_idx)
			dx12p_restore_ssbo_from_copy_source();
		return -1;
	}
	if (is_idx) {
		if (P.idxrepack_state[s] != D3D12_RESOURCE_STATE_GENERIC_READ &&
		    P.idxrepack_state[s] != D3D12_RESOURCE_STATE_COPY_SOURCE) {
			queue_transition_barrier(src_res, P.idxrepack_state[s], D3D12_RESOURCE_STATE_GENERIC_READ);
			P.idxrepack_state[s] = D3D12_RESOURCE_STATE_GENERIC_READ;
		}
	} else if (P.ssbo_state != D3D12_RESOURCE_STATE_COPY_SOURCE) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_COPY_SOURCE);
		P.ssbo_state = D3D12_RESOURCE_STATE_COPY_SOURCE;
	}
	flush_pending_barriers();
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	dx12r_copy_buffer_region(P.cl, P.wb_staging, dst_off, src_res, local_off, bytes);
	if (end_batch && !is_idx) {
		queue_transition_barrier(P.ssbo_buf, D3D12_RESOURCE_STATE_COPY_SOURCE, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
		P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	}
	CTIL_N(dx12_cmd_unlock)();
	return 0;
}

int32_t CTIL_N(host_dx12p_sign_dxil)(uint8_t *bytes, uint32_t len)
{
	if (!bytes || len < 32u)
		return 0;
	return (int32_t)CTIL_N(dx12_sign_dxil_inplace)(bytes, (uint64_t)len);
}

uint64_t CTIL_N(host_dx12p_shader_make)(const uint8_t *bytes, uint32_t len)
{
	void *buf;
	uint32_t i;
	if (!bytes || len == 0)
		return 0;
	buf = malloc(len);
	if (!buf)
		return 0;
	memcpy(buf, bytes, len);
	(void)CTIL_N(dx12_sign_dxil_inplace)(buf, (uint64_t)len);
	for (i = 0; i < P.nshaders; i++) {
		if (!P.shaders[i]) {
			P.shaders[i] = buf;
			return (uint64_t)(uintptr_t)buf;
		}
	}
	if (P.nshaders < DX12P_MAX_SHADERS)
		P.shaders[P.nshaders++] = buf;
	return (uint64_t)(uintptr_t)buf;
}

void CTIL_N(host_dx12p_shader_free)(uint64_t handle)
{
	uint32_t i;
	void *p = (void *)(uintptr_t)handle;
	if (!p)
		return;
	for (i = 0; i < P.nshaders; i++) {
		if (P.shaders[i] == p) {
			P.shaders[i] = NULL;
			break;
		}
	}
	free(p);
}

/* ---- Upload ring & writeback helpers ----------------------------------------------------------- */

uint64_t CTIL_N(host_dx12p_upload_buffer)(uint32_t k)
{
	(void)k;
	return (uint64_t)(uintptr_t)P.upload_buf;
}

uint64_t CTIL_N(host_dx12p_upload_gpu_va)(uint32_t offset)
{
	if (!P.upload_buf || offset >= P.upload_size)
		return 0;
	return P.upload_gpu_va + offset;
}

#ifndef CTIL_HOST_BODY_HOST_DX12P_UPLOAD_SIZE
uint32_t CTIL_N(host_dx12p_upload_size)(void) { return P.upload_size; }
#endif
uint32_t CTIL_N(host_dx12p_ssbo_size)(void) { return P.limits.ssbo; }
uint32_t CTIL_N(host_dx12p_cs_cb_size)(void) { return P.limits.cs_cb; }
uint32_t CTIL_N(host_dx12p_writeback_size)(void) { return P.limits.writeback; }
uint32_t CTIL_N(host_dx12p_tex_stage_slot_size)(void)
{
	return DX12P_IN_FLIGHT ? DX12P_TEX_STAGE_SLOT_SIZE : 0;
}
uint32_t CTIL_N(host_dx12p_upload_chunk)(void) { return P.upload_chunk; }
#ifndef CTIL_HOST_BODY_HOST_DX12P_IN_FLIGHT
uint32_t CTIL_N(host_dx12p_in_flight)(void) { return DX12P_IN_FLIGHT; }
#endif
uint32_t CTIL_N(host_dx12p_recording)(void) { return (uint32_t)P.recording; }
uint32_t CTIL_N(host_dx12p_slot)(void) { return P.open ? P.slot : 0u; }
uint64_t CTIL_N(host_dx12p_cmd)(void) { return (P.open && P.recording) ? (uint64_t)(uintptr_t)P.cl : 0u; }
uint64_t CTIL_N(host_dx12p_cmd_gen)(void) { return P.open ? P.cmd_gen : 0u; }

static inline uint8_t *upload_write_ptr(uint32_t offset, uint32_t bytes)
{
	if (P.tex_cpu_len && offset >= P.tex_cpu_base &&
	    (uint64_t)(offset - P.tex_cpu_base) + bytes <= P.tex_cpu_len)
		return P.tex_cpu_buf + (offset - P.tex_cpu_base);
	if (P.upload_ptr && (uint64_t)offset + bytes <= P.upload_size)
		return P.upload_ptr + offset;
	return NULL;
}

void CTIL_N(host_dx12p_put8)(uint32_t offset, uint32_t value)
{
	uint8_t *dst = upload_write_ptr(offset, 1u);
	if (dst)
		*dst = (uint8_t)value;
}

void CTIL_N(host_dx12p_put16)(uint32_t offset, uint32_t value)
{
	uint8_t *dst = upload_write_ptr(offset, 2u);
	if (dst) {
		uint16_t v = (uint16_t)value;
		memcpy(dst, &v, 2);
	}
}

void CTIL_N(host_dx12p_put32)(uint32_t offset, uint32_t value)
{
	uint8_t *dst = upload_write_ptr(offset, 4u);
	if (dst)
		memcpy(dst, &value, 4);
}

uint32_t CTIL_N(host_dx12p_get)(uint32_t offset, uint32_t bytes)
{
	uint32_t v = 0;
	const uint8_t *base;
	uint64_t cap;
	if (P.wb_pending && P.wb_fence_val > 0) {
		wait_fence_value(P.wb_fence_val);
		finish_pending_wb();
	}
	base = (P.wb_direct_ssbo && P.wb_mapped) ? P.wb_mapped : P.wb_ptr;
	cap = (P.wb_direct_ssbo && P.wb_mapped) ? P.wb_staging_cap : P.wb_ptr_cap;
	if (base && (bytes == 1u || bytes == 2u || bytes == 4u) &&
	    (uint64_t)offset + bytes <= cap)
		memcpy(&v, base + offset, bytes);
	return v;
}

void CTIL_N(host_dx12p_put_bytes)(uint32_t offset, const void *src, uint32_t bytes)
{
	uint8_t *dst = src ? upload_write_ptr(offset, bytes) : NULL;
	if (dst)
		memcpy(dst, src, bytes);
}

void CTIL_N(host_dx12p_put_wmem)(uint32_t offset, uint64_t ea, uint32_t bytes)
{
#ifdef CTIL_WMEM_SPAN_OK
	uint8_t *dst;
	uint8_t *src;
	uint32_t done = 0;
	if (bytes == 0)
		return;
	dst = upload_write_ptr(offset, bytes);
	if (!dst)
		return;
	src = CTIL_N(wmem_span)(ea, bytes);
	if (CTIL_WMEM_SPAN_OK(src)) {
		memcpy(dst, src, bytes);
		return;
	}
	while (done < bytes) {
		uint32_t n = 4096u - (uint32_t)((ea + done) & 4095u);
		if (n > bytes - done)
			n = bytes - done;
		src = CTIL_N(wmem_span)(ea + done, n);
		if (CTIL_WMEM_SPAN_OK(src)) {
			memcpy(dst + done, src, n);
		} else {
			uint32_t i;
			for (i = 0; i < n; i++)
				dst[done + i] = CTIL_N(host_wmem_read8)(ea + done + i);
		}
		done += n;
	}
#else
	(void)offset;
	(void)ea;
	(void)bytes;
#endif
}

void CTIL_N(host_dx12p_get_wmem)(uint8_t *dst, uint32_t dst_off, uint64_t ea, uint32_t bytes)
{
#ifdef CTIL_WMEM_SPAN_OK
	uint8_t *src;
	uint32_t done = 0;
	if (!dst || bytes == 0)
		return;
	dst += dst_off;
	src = CTIL_N(wmem_span)(ea, bytes);
	if (CTIL_WMEM_SPAN_OK(src)) {
		memcpy(dst, src, bytes);
		return;
	}
	while (done < bytes) {
		uint32_t n = 4096u - (uint32_t)((ea + done) & 4095u);
		if (n > bytes - done)
			n = bytes - done;
		src = CTIL_N(wmem_span)(ea + done, n);
		if (CTIL_WMEM_SPAN_OK(src)) {
			memcpy(dst + done, src, n);
		} else {
			uint32_t i;
			for (i = 0; i < n; i++)
				dst[done + i] = CTIL_N(host_wmem_read8)(ea + done + i);
		}
		done += n;
	}
#else
	(void)dst;
	(void)dst_off;
	(void)ea;
	(void)bytes;
#endif
}

void CTIL_N(host_dx12p_wb_to_wmem)(uint32_t wb_off, uint64_t ea, uint32_t bytes)
{
#ifdef CTIL_WMEM_SPAN_OK
	const uint8_t *base = (P.wb_direct_ssbo && P.wb_mapped) ? P.wb_mapped : P.wb_ptr;
	uint64_t cap = (P.wb_direct_ssbo && P.wb_mapped) ? P.wb_staging_cap : P.wb_ptr_cap;
	const uint8_t *src;
	uint8_t *dst;
	uint32_t done = 0;
	if (!base || bytes == 0 || (uint64_t)wb_off + bytes > cap)
		return;
	src = base + wb_off;
	dst = CTIL_N(wmem_span)(ea, bytes);
	if (CTIL_WMEM_SPAN_OK(dst)) {
		memcpy(dst, src, bytes);
		return;
	}
	while (done < bytes) {
		uint32_t n = 4096u - (uint32_t)((ea + done) & 4095u);
		if (n > bytes - done)
			n = bytes - done;
		dst = CTIL_N(wmem_span)(ea + done, n);
		if (CTIL_WMEM_SPAN_OK(dst)) {
			memcpy(dst, src + done, n);
		} else {
			uint32_t i;
			for (i = 0; i < n; i++)
				CTIL_N(host_wmem_write8)(ea + done + i, src[done + i]);
		}
		done += n;
	}
#else
	(void)wb_off;
	(void)ea;
	(void)bytes;
#endif
}

void CTIL_N(host_dx12p_wb_mapped_to_wmem)(uint32_t wb_off, uint64_t ea, uint32_t bytes)
{
#ifdef CTIL_WMEM_SPAN_OK
	const uint8_t *base = P.wb_mapped ? P.wb_mapped : P.wb_ptr;
	uint64_t cap = P.wb_mapped ? P.wb_staging_cap : P.wb_ptr_cap;
	const uint8_t *src;
	uint8_t *dst;
	uint32_t done = 0;
	if (!base || bytes == 0 || (uint64_t)wb_off + bytes > cap)
		return;
	src = base + wb_off;
	dst = CTIL_N(wmem_span)(ea, bytes);
	if (CTIL_WMEM_SPAN_OK(dst)) {
		memcpy(dst, src, bytes);
		return;
	}
	while (done < bytes) {
		uint32_t n = 4096u - (uint32_t)((ea + done) & 4095u);
		if (n > bytes - done)
			n = bytes - done;
		dst = CTIL_N(wmem_span)(ea + done, n);
		if (CTIL_WMEM_SPAN_OK(dst)) {
			memcpy(dst, src + done, n);
		} else {
			uint32_t i;
			for (i = 0; i < n; i++)
				CTIL_N(host_wmem_write8)(ea + done + i, src[done + i]);
		}
		done += n;
	}
#else
	(void)wb_off;
	(void)ea;
	(void)bytes;
#endif
}

void CTIL_N(host_dx12p_zero)(uint32_t offset, uint32_t bytes)
{
	uint8_t *dst = bytes ? upload_write_ptr(offset, bytes) : NULL;
	if (dst)
		memset(dst, 0, bytes);
}

void CTIL_N(host_dx12p_put_constants)(uint32_t offset, const uint32_t *words, uint32_t bytes)
{
	if (P.upload_ptr && words && (uint64_t)offset + bytes <= P.upload_size)
		memcpy(P.upload_ptr + offset, words, bytes);
}

/* ---- Frame lifecycle --------------------------------------------------------------------------- */

uint64_t CTIL_N(host_dx12p_frame_begin)(void)
{
	uint64_t cl_val;
	HRESULT hr;
	if (!P.open)
		return 0;
	CTIL_N(dx12_cmd_lock)();
	if (P.recording) {
		cl_val = (uint64_t)(uintptr_t)P.cl;
		CTIL_N(dx12_cmd_unlock)();
		return cl_val;
	}
	if (P.slot_submit_seq[P.slot] > 0) {
		async_rec_wait_milestone(&P.rec_q, P.slot_submit_seq[P.slot]);
		P.slot_submit_seq[P.slot] = 0;
	}
	if (P.slot_fence_val[P.slot] > 0) {
		wait_fence_value(P.slot_fence_val[P.slot]);
		P.slot_fence_val[P.slot] = 0;
		drain_retire(P.slot);
	}
	finish_pending_wb();
	async_retire_poke(&P.retire_q);
	P.tex_stage_used = 0;
	DX12P_STATE_SYNC();
	P.heaps_bound = 0;
	dx12p_reset_bound_root_tables();
	{
		uint32_t s = P.slot;
		uint32_t srv_cap = DX12P_SRV_TABLES_PER_SLOT;
		uint32_t smp_cap = DX12P_SMP_TABLES_PER_SLOT;
		uint32_t cbv_cap = P.limits.extra_cbv / DX12P_IN_FLIGHT;
		if (srv_cap == 0u || P.srv_tbl_used[s] >= (srv_cap * 3u) / 4u) {
			P.srv_tbl_used[s] = 0;
			P.srv_last_valid[s] = 0;
			memset(P.srv_cache_valid[s], 0, sizeof P.srv_cache_valid[s]);
		}
		if (smp_cap == 0u || P.smp_tbl_count[s] >= (smp_cap * 3u) / 4u) {
			P.smp_tbl_count[s] = 0;
			memset(P.smp_ht[s], 0, sizeof P.smp_ht[s]);
			P.smp_last_valid[s] = 0;
		}
		if (cbv_cap == 0u || P.cbv_desc_used[s] >= (cbv_cap * 3u) / 4u) {
			P.cbv_desc_used[s] = 0;
			memset(P.cbv_cache_valid[s], 0, sizeof P.cbv_cache_valid[s]);
		}
	}
	P.so_uav_used[P.slot] = 0;
	P.so_last_valid[P.slot] = 0;
	P.cs_uav_used[P.slot] = 0;
	P.ssbo_dirty_lo = 0u;
	P.ssbo_dirty_hi = 0u;
	P.cs_uav_last_valid[P.slot] = 0;
	memset(P.cs_uav_cache_valid[P.slot], 0, sizeof P.cs_uav_cache_valid[P.slot]);
	P.idxrepack_used[P.slot] = 0u;
	memset(P.cs_uav_res, 0, sizeof P.cs_uav_res);
	memset(P.cs_uav_img, 0, sizeof P.cs_uav_img);

	P.pred_active = 0u;

	P.cl = P.cl_slot[P.slot];
	(void)hr;
	if (dx12_enqueue_reset_cl(P.cl, P.alloc[P.slot]) != 0) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	CTIL_N(dx12_rec_cl) = P.cl;
	CTIL_N(dx12_cmd_state_reset)((uint64_t)(uintptr_t)P.cl);
	P.pending_barrier_n = 0u;
	P.recording = 1;
	P.cmd_gen++;
	cl_val = (uint64_t)(uintptr_t)P.cl;
	CTIL_N(dx12_cmd_unlock)();
	CTIL_N(dx12_poll_debug_messages)("frame_begin");
	return cl_val;
}

void CTIL_N(host_dx12p_pass_barrier)(void)
{
	if (!P.open)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	queue_uav_barrier(NULL);
	CTIL_N(dx12_cmd_unlock)();
}

static int32_t dx12p_dump_host(const char *path);

static void dump_frame(void)
{
	const char *dir = CTIL_N(setting)("PRESENT_DUMP");
	char path[1024];
	if (!dir || !dir[0])
		return;
	snprintf(path, sizeof path, "%s/frame-%05u.ppm", dir, P.frames);
	dx12p_dump_host(path);
}

static void dx12p_release_blit_psos(void)
{
	uint32_t i, f, v;
	dx12r_drain_before_release();
	for (i = 0; i < P.blit_pso_n; i++) {
		for (f = 0; f < 2u; f++) {
			for (v = 0; v < 4u; v++) {
				if (P.blit_psos[i].pso[f][v]) {
					ID3D12PipelineState_Release(P.blit_psos[i].pso[f][v]);
					P.blit_psos[i].pso[f][v] = NULL;
				}
			}
		}
		P.blit_psos[i].fmt = DXGI_FORMAT_UNKNOWN;
	}
	P.blit_pso_n = 0;
	for (i = 0; i < P.blit_depth_pso_n; i++) {
		for (v = 0; v < 4u; v++) {
			if (P.blit_depth_psos[i].pso[v]) {
				ID3D12PipelineState_Release(P.blit_depth_psos[i].pso[v]);
				P.blit_depth_psos[i].pso[v] = NULL;
			}
		}
		P.blit_depth_psos[i].fmt = DXGI_FORMAT_UNKNOWN;
	}
	P.blit_depth_pso_n = 0;
	for (i = 0; i < P.blit_ds_pso_n; i++) {
		if (P.blit_ds_psos[i].pso) {
			ID3D12PipelineState_Release(P.blit_ds_psos[i].pso);
			P.blit_ds_psos[i].pso = NULL;
		}
		P.blit_ds_psos[i].fmt = DXGI_FORMAT_UNKNOWN;
	}
	P.blit_ds_pso_n = 0;
	for (i = 0; i < P.blit_ds_fb_pso_n; i++) {
		uint32_t b;
		if (P.blit_ds_fb_psos[i].pso_dzero) {
			ID3D12PipelineState_Release(P.blit_ds_fb_psos[i].pso_dzero);
			P.blit_ds_fb_psos[i].pso_dzero = NULL;
		}
		for (b = 0; b < 8u; b++) {
			if (P.blit_ds_fb_psos[i].pso_bit[b]) {
				ID3D12PipelineState_Release(P.blit_ds_fb_psos[i].pso_bit[b]);
				P.blit_ds_fb_psos[i].pso_bit[b] = NULL;
			}
		}
		P.blit_ds_fb_psos[i].fmt = DXGI_FORMAT_UNKNOWN;
	}
	P.blit_ds_fb_pso_n = 0;
}

int32_t CTIL_N(host_dx12p_set_present_blit)(uint64_t vs0, uint32_t vs0_len, uint64_t vs1, uint32_t vs1_len,
					    uint64_t ps, uint32_t ps_len)
{
	uint8_t *b0 = NULL, *b1 = NULL, *bp = NULL;
	if (!P.open || !vs0 || !vs0_len || !vs1 || !vs1_len || !ps || !ps_len)
		return -1;
	b0 = (uint8_t *)malloc(vs0_len);
	b1 = (uint8_t *)malloc(vs1_len);
	bp = (uint8_t *)malloc(ps_len);
	if (!b0 || !b1 || !bp) {
		free(b0);
		free(b1);
		free(bp);
		return -1;
	}
	memcpy(b0, (const void *)(uintptr_t)vs0, vs0_len);
	memcpy(b1, (const void *)(uintptr_t)vs1, vs1_len);
	memcpy(bp, (const void *)(uintptr_t)ps, ps_len);
	(void)CTIL_N(dx12_sign_dxil_inplace)(b0, (uint64_t)vs0_len);
	(void)CTIL_N(dx12_sign_dxil_inplace)(b1, (uint64_t)vs1_len);
	(void)CTIL_N(dx12_sign_dxil_inplace)(bp, (uint64_t)ps_len);
	CTIL_N(dx12_cmd_lock)();
	dx12p_release_blit_psos();
	free(P.blit_vs[0]);
	free(P.blit_vs[1]);
	free(P.blit_ps);
	P.blit_vs[0] = b0;
	P.blit_vs_len[0] = vs0_len;
	P.blit_vs[1] = b1;
	P.blit_vs_len[1] = vs1_len;
	P.blit_ps = bp;
	P.blit_ps_len = ps_len;
	CTIL_N(dx12_cmd_unlock)();
	return 0;
}

int32_t CTIL_N(host_dx12p_set_present_blit_flip_h)(uint64_t vs2, uint32_t vs2_len, uint64_t vs3, uint32_t vs3_len)
{
	uint8_t *b2 = NULL, *b3 = NULL;
	if (!P.open || !vs2 || !vs2_len || !vs3 || !vs3_len)
		return -1;
	b2 = (uint8_t *)malloc(vs2_len);
	b3 = (uint8_t *)malloc(vs3_len);
	if (!b2 || !b3) {
		free(b2);
		free(b3);
		return -1;
	}
	memcpy(b2, (const void *)(uintptr_t)vs2, vs2_len);
	memcpy(b3, (const void *)(uintptr_t)vs3, vs3_len);
	(void)CTIL_N(dx12_sign_dxil_inplace)(b2, (uint64_t)vs2_len);
	(void)CTIL_N(dx12_sign_dxil_inplace)(b3, (uint64_t)vs3_len);
	CTIL_N(dx12_cmd_lock)();
	dx12p_release_blit_psos();
	free(P.blit_vs[2]);
	free(P.blit_vs[3]);
	P.blit_vs[2] = b2;
	P.blit_vs_len[2] = vs2_len;
	P.blit_vs[3] = b3;
	P.blit_vs_len[3] = vs3_len;
	CTIL_N(dx12_cmd_unlock)();
	return 0;
}

int32_t CTIL_N(host_dx12p_set_present_blit_depth)(uint64_t ps, uint32_t ps_len)
{
	uint8_t *bp = NULL;
	uint32_t i, v;
	if (!P.open || !ps || !ps_len)
		return -1;
	bp = (uint8_t *)malloc(ps_len);
	if (!bp)
		return -1;
	memcpy(bp, (const void *)(uintptr_t)ps, ps_len);
	CTIL_N(dx12_cmd_lock)();
	dx12r_drain_before_release();
	for (i = 0; i < P.blit_depth_pso_n; i++) {
		for (v = 0; v < 4u; v++) {
			if (P.blit_depth_psos[i].pso[v]) {
				ID3D12PipelineState_Release(P.blit_depth_psos[i].pso[v]);
				P.blit_depth_psos[i].pso[v] = NULL;
			}
		}
		P.blit_depth_psos[i].fmt = DXGI_FORMAT_UNKNOWN;
	}
	P.blit_depth_pso_n = 0;
	free(P.blit_depth_ps);
	P.blit_depth_ps = bp;
	P.blit_depth_ps_len = ps_len;
	CTIL_N(dx12_cmd_unlock)();
	return 0;
}

int32_t CTIL_N(host_dx12p_set_present_blit_ds)(uint64_t ps, uint32_t ps_len, uint64_t stbit, uint32_t stbit_len)
{
	uint8_t *bp = NULL, *sbp = NULL;
	uint32_t i, b;
	if (!P.open || ((!ps || !ps_len) && (!stbit || !stbit_len)))
		return -1;
	if (ps && ps_len) {
		bp = (uint8_t *)malloc(ps_len);
		if (!bp)
			return -1;
		memcpy(bp, (const void *)(uintptr_t)ps, ps_len);
	}
	if (stbit && stbit_len) {
		sbp = (uint8_t *)malloc(stbit_len);
		if (!sbp) {
			free(bp);
			return -1;
		}
		memcpy(sbp, (const void *)(uintptr_t)stbit, stbit_len);
	}
	CTIL_N(dx12_cmd_lock)();
	dx12r_drain_before_release();
	for (i = 0; i < P.blit_ds_pso_n; i++) {
		if (P.blit_ds_psos[i].pso) {
			ID3D12PipelineState_Release(P.blit_ds_psos[i].pso);
			P.blit_ds_psos[i].pso = NULL;
		}
		P.blit_ds_psos[i].fmt = DXGI_FORMAT_UNKNOWN;
	}
	P.blit_ds_pso_n = 0;
	for (i = 0; i < P.blit_ds_fb_pso_n; i++) {
		if (P.blit_ds_fb_psos[i].pso_dzero) {
			ID3D12PipelineState_Release(P.blit_ds_fb_psos[i].pso_dzero);
			P.blit_ds_fb_psos[i].pso_dzero = NULL;
		}
		for (b = 0; b < 8u; b++) {
			if (P.blit_ds_fb_psos[i].pso_bit[b]) {
				ID3D12PipelineState_Release(P.blit_ds_fb_psos[i].pso_bit[b]);
				P.blit_ds_fb_psos[i].pso_bit[b] = NULL;
			}
		}
		P.blit_ds_fb_psos[i].fmt = DXGI_FORMAT_UNKNOWN;
	}
	P.blit_ds_fb_pso_n = 0;
	if (bp) {
		free(P.blit_ds_ps);
		P.blit_ds_ps = bp;
		P.blit_ds_ps_len = ps_len;
	}
	if (sbp) {
		free(P.blit_stbit_ps);
		P.blit_stbit_ps = sbp;
		P.blit_stbit_ps_len = stbit_len;
	}
	CTIL_N(dx12_cmd_unlock)();
	return 0;
}

static ID3D12RootSignature *dx12p_ensure_blit_rs_stbit(void)
{
	D3D12_DESCRIPTOR_RANGE range;
	D3D12_ROOT_PARAMETER params[2];
	D3D12_ROOT_SIGNATURE_DESC rsd;
	ID3DBlob *blob = NULL, *err = NULL;
	if (P.blit_rs_stbit)
		return P.blit_rs_stbit;
	memset(&range, 0, sizeof range);
	range.RangeType = D3D12_DESCRIPTOR_RANGE_TYPE_SRV;
	range.NumDescriptors = 1;
	range.BaseShaderRegister = 0;
	memset(params, 0, sizeof params);
	params[0].ParameterType = D3D12_ROOT_PARAMETER_TYPE_DESCRIPTOR_TABLE;
	params[0].DescriptorTable.NumDescriptorRanges = 1;
	params[0].DescriptorTable.pDescriptorRanges = &range;
	params[0].ShaderVisibility = D3D12_SHADER_VISIBILITY_PIXEL;
	params[1].ParameterType = D3D12_ROOT_PARAMETER_TYPE_32BIT_CONSTANTS;
	params[1].Constants.ShaderRegister = 0;
	params[1].Constants.RegisterSpace = 0;
	params[1].Constants.Num32BitValues = 4;
	params[1].ShaderVisibility = D3D12_SHADER_VISIBILITY_PIXEL;
	memset(&rsd, 0, sizeof rsd);
	rsd.NumParameters = 2;
	rsd.pParameters = params;
	rsd.Flags = D3D12_ROOT_SIGNATURE_FLAG_NONE;
	if (FAILED(D3D12SerializeRootSignature(&rsd, D3D_ROOT_SIGNATURE_VERSION_1, &blob, &err))) {
		if (err)
			ID3D10Blob_Release(err);
		return NULL;
	}
	if (err)
		ID3D10Blob_Release(err);
	if (FAILED(ID3D12Device_CreateRootSignature(P.dev, 0, ID3D10Blob_GetBufferPointer(blob),
						    ID3D10Blob_GetBufferSize(blob), &IID_ID3D12RootSignature,
						    (void **)&P.blit_rs_stbit))) {
		ID3D10Blob_Release(blob);
		P.blit_rs_stbit = NULL;
		return NULL;
	}
	ID3D10Blob_Release(blob);
	return P.blit_rs_stbit;
}

static ID3D12RootSignature *dx12p_ensure_blit_rs_ds(void)
{
	D3D12_DESCRIPTOR_RANGE ranges[2];
	D3D12_ROOT_PARAMETER params[2];
	D3D12_STATIC_SAMPLER_DESC smp;
	D3D12_ROOT_SIGNATURE_DESC rsd;
	ID3DBlob *blob = NULL, *err = NULL;
	if (P.blit_rs_ds)
		return P.blit_rs_ds;
	memset(ranges, 0, sizeof ranges);
	ranges[0].RangeType = D3D12_DESCRIPTOR_RANGE_TYPE_SRV;
	ranges[0].NumDescriptors = 1;
	ranges[0].BaseShaderRegister = 0;
	ranges[1].RangeType = D3D12_DESCRIPTOR_RANGE_TYPE_SRV;
	ranges[1].NumDescriptors = 1;
	ranges[1].BaseShaderRegister = 1;
	memset(params, 0, sizeof params);
	params[0].ParameterType = D3D12_ROOT_PARAMETER_TYPE_DESCRIPTOR_TABLE;
	params[0].DescriptorTable.NumDescriptorRanges = 1;
	params[0].DescriptorTable.pDescriptorRanges = &ranges[0];
	params[0].ShaderVisibility = D3D12_SHADER_VISIBILITY_PIXEL;
	params[1].ParameterType = D3D12_ROOT_PARAMETER_TYPE_DESCRIPTOR_TABLE;
	params[1].DescriptorTable.NumDescriptorRanges = 1;
	params[1].DescriptorTable.pDescriptorRanges = &ranges[1];
	params[1].ShaderVisibility = D3D12_SHADER_VISIBILITY_PIXEL;
	memset(&smp, 0, sizeof smp);
	smp.Filter = D3D12_FILTER_MIN_MAG_MIP_POINT;
	smp.AddressU = D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
	smp.AddressV = D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
	smp.AddressW = D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
	smp.MaxAnisotropy = 1;
	smp.ComparisonFunc = D3D12_COMPARISON_FUNC_NEVER;
	smp.BorderColor = D3D12_STATIC_BORDER_COLOR_OPAQUE_BLACK;
	smp.MaxLOD = D3D12_FLOAT32_MAX;
	smp.ShaderRegister = 0;
	smp.RegisterSpace = 0;
	smp.ShaderVisibility = D3D12_SHADER_VISIBILITY_PIXEL;
	memset(&rsd, 0, sizeof rsd);
	rsd.NumParameters = 2;
	rsd.pParameters = params;
	rsd.NumStaticSamplers = 1;
	rsd.pStaticSamplers = &smp;
	rsd.Flags = D3D12_ROOT_SIGNATURE_FLAG_NONE;
	if (FAILED(D3D12SerializeRootSignature(&rsd, D3D_ROOT_SIGNATURE_VERSION_1, &blob, &err))) {
		if (err)
			ID3D10Blob_Release(err);
		return NULL;
	}
	if (err)
		ID3D10Blob_Release(err);
	if (FAILED(ID3D12Device_CreateRootSignature(P.dev, 0, ID3D10Blob_GetBufferPointer(blob),
						    ID3D10Blob_GetBufferSize(blob), &IID_ID3D12RootSignature,
						    (void **)&P.blit_rs_ds))) {
		ID3D10Blob_Release(blob);
		P.blit_rs_ds = NULL;
		return NULL;
	}
	ID3D10Blob_Release(blob);
	return P.blit_rs_ds;
}

static ID3D12RootSignature *dx12p_ensure_blit_rs(uint8_t point)
{
	ID3D12RootSignature **dst_rs = point ? &P.blit_rs_point : &P.blit_rs;
	D3D12_DESCRIPTOR_RANGE range;
	D3D12_ROOT_PARAMETER param;
	D3D12_STATIC_SAMPLER_DESC smp;
	D3D12_ROOT_SIGNATURE_DESC rsd;
	ID3DBlob *blob = NULL, *err = NULL;
	if (*dst_rs)
		return *dst_rs;
	memset(&range, 0, sizeof range);
	range.RangeType = D3D12_DESCRIPTOR_RANGE_TYPE_SRV;
	range.NumDescriptors = 1;
	range.BaseShaderRegister = 0;
	range.RegisterSpace = 0;
	range.OffsetInDescriptorsFromTableStart = 0;
	memset(&param, 0, sizeof param);
	param.ParameterType = D3D12_ROOT_PARAMETER_TYPE_DESCRIPTOR_TABLE;
	param.DescriptorTable.NumDescriptorRanges = 1;
	param.DescriptorTable.pDescriptorRanges = &range;
	param.ShaderVisibility = D3D12_SHADER_VISIBILITY_PIXEL;
	memset(&smp, 0, sizeof smp);
	smp.Filter = point ? D3D12_FILTER_MIN_MAG_MIP_POINT : D3D12_FILTER_MIN_MAG_MIP_LINEAR;
	smp.AddressU = D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
	smp.AddressV = D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
	smp.AddressW = D3D12_TEXTURE_ADDRESS_MODE_CLAMP;
	smp.MaxAnisotropy = 1;
	smp.ComparisonFunc = D3D12_COMPARISON_FUNC_NEVER;
	smp.BorderColor = D3D12_STATIC_BORDER_COLOR_OPAQUE_BLACK;
	smp.MaxLOD = D3D12_FLOAT32_MAX;
	smp.ShaderRegister = 0;
	smp.RegisterSpace = 0;
	smp.ShaderVisibility = D3D12_SHADER_VISIBILITY_PIXEL;
	memset(&rsd, 0, sizeof rsd);
	rsd.NumParameters = 1;
	rsd.pParameters = &param;
	rsd.NumStaticSamplers = 1;
	rsd.pStaticSamplers = &smp;
	rsd.Flags = D3D12_ROOT_SIGNATURE_FLAG_NONE;
	if (FAILED(D3D12SerializeRootSignature(&rsd, D3D_ROOT_SIGNATURE_VERSION_1, &blob, &err))) {
		if (err)
			ID3D10Blob_Release(err);
		return NULL;
	}
	if (err)
		ID3D10Blob_Release(err);
	if (FAILED(ID3D12Device_CreateRootSignature(P.dev, 0, ID3D10Blob_GetBufferPointer(blob),
						    ID3D10Blob_GetBufferSize(blob), &IID_ID3D12RootSignature,
						    (void **)dst_rs))) {
		ID3D10Blob_Release(blob);
		*dst_rs = NULL;
		return NULL;
	}
	ID3D10Blob_Release(blob);
	return *dst_rs;
}

static ID3D12PipelineState *dx12p_ensure_blit_pso(DXGI_FORMAT rtv_fmt, uint8_t flip_mask, uint8_t point)
{
	uint32_t i, slot, fi = point ? 1u : 0u, vi = flip_mask & 3u;
	ID3D12RootSignature *rs;
	if (!P.open || !P.dev || !P.blit_vs[vi] || !P.blit_ps || rtv_fmt == DXGI_FORMAT_UNKNOWN)
		return NULL;
	rs = dx12p_ensure_blit_rs(point);
	if (!rs)
		return NULL;
	slot = P.blit_pso_n;
	for (i = 0; i < P.blit_pso_n; i++) {
		if (P.blit_psos[i].fmt == rtv_fmt) {
			if (P.blit_psos[i].pso[fi][vi])
				return P.blit_psos[i].pso[fi][vi];
			slot = i;
			break;
		}
	}
	if (slot >= 16u)
		return NULL;
	if (slot == P.blit_pso_n) {
		memset(&P.blit_psos[slot], 0, sizeof P.blit_psos[slot]);
		P.blit_psos[slot].fmt = rtv_fmt;
		P.blit_pso_n = slot + 1u;
	}
	{
		D3D12_GRAPHICS_PIPELINE_STATE_DESC pd;
		void *vs_owned = NULL, *ps_owned = NULL;
		HRESULT hr;
		memset(&pd, 0, sizeof pd);
		pd.pRootSignature = rs;
		pd.VS.pShaderBytecode = CTIL_N(dx12_sign_dxil)(P.blit_vs[vi], P.blit_vs_len[vi], &vs_owned);
		pd.VS.BytecodeLength = P.blit_vs_len[vi];
		pd.PS.pShaderBytecode = CTIL_N(dx12_sign_dxil)(P.blit_ps, P.blit_ps_len, &ps_owned);
		pd.PS.BytecodeLength = P.blit_ps_len;
		pd.BlendState.RenderTarget[0].RenderTargetWriteMask = D3D12_COLOR_WRITE_ENABLE_ALL;
		pd.SampleMask = 0xFFFFFFFFu;
		pd.RasterizerState.FillMode = D3D12_FILL_MODE_SOLID;
		pd.RasterizerState.CullMode = D3D12_CULL_MODE_NONE;
		pd.RasterizerState.DepthClipEnable = FALSE;
		pd.DepthStencilState.DepthEnable = FALSE;
		pd.DepthStencilState.StencilEnable = FALSE;
		pd.PrimitiveTopologyType = D3D12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE;
		pd.NumRenderTargets = 1;
		pd.RTVFormats[0] = rtv_fmt;
		pd.SampleDesc.Count = 1;
		hr = ID3D12Device_CreateGraphicsPipelineState(P.dev, &pd, &IID_ID3D12PipelineState,
							      (void **)&P.blit_psos[slot].pso[fi][vi]);
		free(vs_owned);
		free(ps_owned);
		if (FAILED(hr)) {
			P.blit_psos[slot].pso[fi][vi] = NULL;
			return NULL;
		}
	}
	return P.blit_psos[slot].pso[fi][vi];
}

static ID3D12PipelineState *dx12p_ensure_blit_depth_pso(DXGI_FORMAT dsv_fmt, uint8_t flip_mask)
{
	uint32_t i, slot, vi = flip_mask & 3u;
	ID3D12RootSignature *rs;
	if (!P.open || !P.dev || !P.blit_vs[vi] || !P.blit_depth_ps || dsv_fmt == DXGI_FORMAT_UNKNOWN)
		return NULL;
	rs = dx12p_ensure_blit_rs(1u);
	if (!rs)
		return NULL;
	slot = P.blit_depth_pso_n;
	for (i = 0; i < P.blit_depth_pso_n; i++) {
		if (P.blit_depth_psos[i].fmt == dsv_fmt) {
			if (P.blit_depth_psos[i].pso[vi])
				return P.blit_depth_psos[i].pso[vi];
			slot = i;
			break;
		}
	}
	if (slot >= 8u)
		return NULL;
	if (slot == P.blit_depth_pso_n) {
		memset(&P.blit_depth_psos[slot], 0, sizeof P.blit_depth_psos[slot]);
		P.blit_depth_psos[slot].fmt = dsv_fmt;
		P.blit_depth_pso_n = slot + 1u;
	}
	{
		D3D12_GRAPHICS_PIPELINE_STATE_DESC pd;
		void *vs_owned = NULL, *ps_owned = NULL;
		HRESULT hr;
		memset(&pd, 0, sizeof pd);
		pd.pRootSignature = rs;
		pd.VS.pShaderBytecode = CTIL_N(dx12_sign_dxil)(P.blit_vs[vi], P.blit_vs_len[vi], &vs_owned);
		pd.VS.BytecodeLength = P.blit_vs_len[vi];
		pd.PS.pShaderBytecode = CTIL_N(dx12_sign_dxil)(P.blit_depth_ps, P.blit_depth_ps_len, &ps_owned);
		pd.PS.BytecodeLength = P.blit_depth_ps_len;
		pd.SampleMask = 0xFFFFFFFFu;
		pd.RasterizerState.FillMode = D3D12_FILL_MODE_SOLID;
		pd.RasterizerState.CullMode = D3D12_CULL_MODE_NONE;
		pd.RasterizerState.DepthClipEnable = FALSE;
		pd.DepthStencilState.DepthEnable = TRUE;
		pd.DepthStencilState.DepthWriteMask = D3D12_DEPTH_WRITE_MASK_ALL;
		pd.DepthStencilState.DepthFunc = D3D12_COMPARISON_FUNC_ALWAYS;
		pd.DepthStencilState.StencilEnable = FALSE;
		pd.PrimitiveTopologyType = D3D12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE;
		pd.NumRenderTargets = 0;
		pd.DSVFormat = dsv_fmt;
		pd.SampleDesc.Count = 1;
		hr = ID3D12Device_CreateGraphicsPipelineState(P.dev, &pd, &IID_ID3D12PipelineState,
							      (void **)&P.blit_depth_psos[slot].pso[vi]);
		free(vs_owned);
		free(ps_owned);
		if (FAILED(hr)) {
			P.blit_depth_psos[slot].pso[vi] = NULL;
			return NULL;
		}
	}
	return P.blit_depth_psos[slot].pso[vi];
}

static ID3D12PipelineState *dx12p_ensure_blit_ds_pso(DXGI_FORMAT dsv_fmt)
{
	uint32_t i, slot;
	ID3D12RootSignature *rs;
	if (!P.open || !P.dev || !P.ps_stencil_ref || !P.blit_vs[0] || !P.blit_ds_ps || dsv_fmt == DXGI_FORMAT_UNKNOWN)
		return NULL;
	rs = dx12p_ensure_blit_rs_ds();
	if (!rs)
		return NULL;
	for (i = 0; i < P.blit_ds_pso_n; i++) {
		if (P.blit_ds_psos[i].fmt == dsv_fmt && P.blit_ds_psos[i].pso)
			return P.blit_ds_psos[i].pso;
	}
	if (P.blit_ds_pso_n >= 8u)
		return NULL;
	slot = P.blit_ds_pso_n;
	{
		D3D12_GRAPHICS_PIPELINE_STATE_DESC pd;
		void *vs_owned = NULL, *ps_owned = NULL;
		HRESULT hr;
		memset(&pd, 0, sizeof pd);
		pd.pRootSignature = rs;
		pd.VS.pShaderBytecode = CTIL_N(dx12_sign_dxil)(P.blit_vs[0], P.blit_vs_len[0], &vs_owned);
		pd.VS.BytecodeLength = P.blit_vs_len[0];
		pd.PS.pShaderBytecode = CTIL_N(dx12_sign_dxil)(P.blit_ds_ps, P.blit_ds_ps_len, &ps_owned);
		pd.PS.BytecodeLength = P.blit_ds_ps_len;
		pd.SampleMask = 0xFFFFFFFFu;
		pd.RasterizerState.FillMode = D3D12_FILL_MODE_SOLID;
		pd.RasterizerState.CullMode = D3D12_CULL_MODE_NONE;
		pd.RasterizerState.DepthClipEnable = FALSE;
		pd.DepthStencilState.DepthEnable = TRUE;
		pd.DepthStencilState.DepthWriteMask = D3D12_DEPTH_WRITE_MASK_ALL;
		pd.DepthStencilState.DepthFunc = D3D12_COMPARISON_FUNC_ALWAYS;
		pd.DepthStencilState.StencilEnable = TRUE;
		pd.DepthStencilState.StencilReadMask = 0xFFu;
		pd.DepthStencilState.StencilWriteMask = 0xFFu;
		pd.DepthStencilState.FrontFace.StencilFailOp = D3D12_STENCIL_OP_KEEP;
		pd.DepthStencilState.FrontFace.StencilDepthFailOp = D3D12_STENCIL_OP_KEEP;
		pd.DepthStencilState.FrontFace.StencilPassOp = D3D12_STENCIL_OP_REPLACE;
		pd.DepthStencilState.FrontFace.StencilFunc = D3D12_COMPARISON_FUNC_ALWAYS;
		pd.DepthStencilState.BackFace = pd.DepthStencilState.FrontFace;
		pd.PrimitiveTopologyType = D3D12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE;
		pd.NumRenderTargets = 0;
		pd.DSVFormat = dsv_fmt;
		pd.SampleDesc.Count = 1;
		hr = ID3D12Device_CreateGraphicsPipelineState(P.dev, &pd, &IID_ID3D12PipelineState,
							      (void **)&P.blit_ds_psos[slot].pso);
		free(vs_owned);
		free(ps_owned);
		if (FAILED(hr)) {
			P.blit_ds_psos[slot].pso = NULL;
			return NULL;
		}
	}
	P.blit_ds_psos[slot].fmt = dsv_fmt;
	P.blit_ds_pso_n = slot + 1u;
	return P.blit_ds_psos[slot].pso;
}

static int dx12p_ensure_blit_ds_fb_psos(DXGI_FORMAT dsv_fmt, uint32_t *out_slot)
{
	uint32_t i, slot, b;
	ID3D12RootSignature *rs_d, *rs_sb;
	if (!P.open || !P.dev || !P.blit_vs[0] || !P.blit_depth_ps || !P.blit_stbit_ps || dsv_fmt == DXGI_FORMAT_UNKNOWN)
		return -1;
	rs_d = dx12p_ensure_blit_rs(1u);
	rs_sb = dx12p_ensure_blit_rs_stbit();
	if (!rs_d || !rs_sb)
		return -1;
	for (i = 0; i < P.blit_ds_fb_pso_n; i++) {
		if (P.blit_ds_fb_psos[i].fmt == dsv_fmt && P.blit_ds_fb_psos[i].pso_dzero) {
			*out_slot = i;
			return 0;
		}
	}
	if (P.blit_ds_fb_pso_n >= 8u)
		return -1;
	slot = P.blit_ds_fb_pso_n;
	{
		D3D12_GRAPHICS_PIPELINE_STATE_DESC pd;
		void *vs_owned = NULL, *dps_owned = NULL, *sb_owned = NULL;
		const void *vs_bc = CTIL_N(dx12_sign_dxil)(P.blit_vs[0], P.blit_vs_len[0], &vs_owned);
		const void *dps_bc = CTIL_N(dx12_sign_dxil)(P.blit_depth_ps, P.blit_depth_ps_len, &dps_owned);
		const void *sb_bc = CTIL_N(dx12_sign_dxil)(P.blit_stbit_ps, P.blit_stbit_ps_len, &sb_owned);
		HRESULT hr;
		memset(&pd, 0, sizeof pd);
		pd.pRootSignature = rs_d;
		pd.VS.pShaderBytecode = vs_bc;
		pd.VS.BytecodeLength = P.blit_vs_len[0];
		pd.PS.pShaderBytecode = dps_bc;
		pd.PS.BytecodeLength = P.blit_depth_ps_len;
		pd.SampleMask = 0xFFFFFFFFu;
		pd.RasterizerState.FillMode = D3D12_FILL_MODE_SOLID;
		pd.RasterizerState.CullMode = D3D12_CULL_MODE_NONE;
		pd.RasterizerState.DepthClipEnable = FALSE;
		pd.DepthStencilState.DepthEnable = TRUE;
		pd.DepthStencilState.DepthWriteMask = D3D12_DEPTH_WRITE_MASK_ALL;
		pd.DepthStencilState.DepthFunc = D3D12_COMPARISON_FUNC_ALWAYS;
		pd.DepthStencilState.StencilEnable = TRUE;
		pd.DepthStencilState.StencilReadMask = 0xFFu;
		pd.DepthStencilState.StencilWriteMask = 0xFFu;
		pd.DepthStencilState.FrontFace.StencilFailOp = D3D12_STENCIL_OP_KEEP;
		pd.DepthStencilState.FrontFace.StencilDepthFailOp = D3D12_STENCIL_OP_KEEP;
		pd.DepthStencilState.FrontFace.StencilPassOp = D3D12_STENCIL_OP_ZERO;
		pd.DepthStencilState.FrontFace.StencilFunc = D3D12_COMPARISON_FUNC_ALWAYS;
		pd.DepthStencilState.BackFace = pd.DepthStencilState.FrontFace;
		pd.PrimitiveTopologyType = D3D12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE;
		pd.NumRenderTargets = 0;
		pd.DSVFormat = dsv_fmt;
		pd.SampleDesc.Count = 1;
		hr = ID3D12Device_CreateGraphicsPipelineState(P.dev, &pd, &IID_ID3D12PipelineState,
							      (void **)&P.blit_ds_fb_psos[slot].pso_dzero);
		if (SUCCEEDED(hr)) {
			pd.pRootSignature = rs_sb;
			pd.PS.pShaderBytecode = sb_bc;
			pd.PS.BytecodeLength = P.blit_stbit_ps_len;
			pd.DepthStencilState.DepthEnable = FALSE;
			pd.DepthStencilState.DepthWriteMask = D3D12_DEPTH_WRITE_MASK_ZERO;
			pd.DepthStencilState.FrontFace.StencilPassOp = D3D12_STENCIL_OP_REPLACE;
			pd.DepthStencilState.BackFace = pd.DepthStencilState.FrontFace;
			for (b = 0; b < 8u; b++) {
				pd.DepthStencilState.StencilWriteMask = (UINT8)(1u << b);
				hr = ID3D12Device_CreateGraphicsPipelineState(
					P.dev, &pd, &IID_ID3D12PipelineState,
					(void **)&P.blit_ds_fb_psos[slot].pso_bit[b]);
				if (FAILED(hr))
					break;
			}
		}
		free(vs_owned);
		free(dps_owned);
		free(sb_owned);
		if (FAILED(hr)) {
			if (P.blit_ds_fb_psos[slot].pso_dzero) {
				ID3D12PipelineState_Release(P.blit_ds_fb_psos[slot].pso_dzero);
				P.blit_ds_fb_psos[slot].pso_dzero = NULL;
			}
			for (b = 0; b < 8u; b++) {
				if (P.blit_ds_fb_psos[slot].pso_bit[b]) {
					ID3D12PipelineState_Release(P.blit_ds_fb_psos[slot].pso_bit[b]);
					P.blit_ds_fb_psos[slot].pso_bit[b] = NULL;
				}
			}
			return -1;
		}
	}
	P.blit_ds_fb_psos[slot].fmt = dsv_fmt;
	P.blit_ds_fb_pso_n = slot + 1u;
	*out_slot = slot;
	return 0;
}

static DXGI_FORMAT dx12p_blit_srv_format(const struct dx12p_target *src)
{
	D3D12_RESOURCE_DESC rd;
	if (!src || !src->res)
		return DXGI_FORMAT_UNKNOWN;
	rd = ID3D12Resource_GetDesc(src->res);
	if (src->fmt == DXGI_FORMAT_R8G8B8A8_UNORM_SRGB && rd.Format == DXGI_FORMAT_R8G8B8A8_TYPELESS)
		return DXGI_FORMAT_R8G8B8A8_UNORM;
	if (src->fmt == DXGI_FORMAT_B8G8R8A8_UNORM_SRGB && rd.Format == DXGI_FORMAT_B8G8R8A8_TYPELESS)
		return DXGI_FORMAT_B8G8R8A8_UNORM;
	return src->fmt;
}

static int dx12p_blit_to_rtv(struct dx12p_target *src, D3D12_CPU_DESCRIPTOR_HANDLE rtv, DXGI_FORMAT rtv_fmt,
			     uint32_t dx, uint32_t dy, uint32_t dw, uint32_t dh, uint8_t flip_v, uint32_t slot,
			     uint8_t point, uint8_t preserve_srgb)
{
	D3D12_SHADER_RESOURCE_VIEW_DESC srv;
	D3D12_RESOURCE_STATES prev_state;
	D3D12_VIEWPORT vp;
	D3D12_RECT sc;
	DXGI_FORMAT srv_fmt;
	ID3D12PipelineState *pso;
	ID3D12RootSignature *rs;
	uint32_t desc_idx;
	if (!src || !src->res || src->is_depth || dw == 0 || dh == 0)
		return -1;
	pso = dx12p_ensure_blit_pso(rtv_fmt, flip_v, point);
	rs = point ? P.blit_rs_point : P.blit_rs;
	if (!pso || !rs)
		return -1;
	srv_fmt = preserve_srgb ? src->fmt : dx12p_blit_srv_format(src);
	if (srv_fmt == DXGI_FORMAT_UNKNOWN)
		return -1;
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	prev_state = src->state;
	transition_target(src, D3D12_RESOURCE_STATE_PIXEL_SHADER_RESOURCE);
	flush_pending_barriers();
	/* Allocate an immutable per-slot SRV descriptor so freeing/reusing a transient scratch or CWB
	   image slot in the same frame never overwrites the SRV referenced by this recorded blit draw. */
	{
		uint32_t s = slot % DX12P_IN_FLIGHT;
		if (P.srv_tbl_used[s] < DX12P_SRV_TABLES_PER_SLOT) {
			desc_idx = P.limits.images + s * (P.limits.extra_srv / DX12P_IN_FLIGHT) +
				   P.srv_tbl_used[s] * DX12P_TEX_UNITS;
			P.srv_tbl_used[s]++;
			memset(&srv, 0, sizeof srv);
			srv.Format = srv_fmt;
			srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE2D;
			srv.Shader4ComponentMapping = D3D12_DEFAULT_SHADER_4_COMPONENT_MAPPING;
			srv.Texture2D.MipLevels = 1;
			ID3D12Device_CreateShaderResourceView(P.dev, src->res, &srv,
							      heap_cpu_at(P.srv_heap, P.srv_inc, desc_idx));
		} else if (src->has_srv && srv_fmt == src->fmt && src >= P.img && src < P.img + P.nimg &&
			   src->d <= 1u && (src->layers ? src->layers : 1u) == 1u) {
			desc_idx = (uint32_t)(src - P.img);
		} else {
			desc_idx = P.blit_srv_base + s;
			memset(&srv, 0, sizeof srv);
			srv.Format = srv_fmt;
			srv.ViewDimension = D3D12_SRV_DIMENSION_TEXTURE2D;
			srv.Shader4ComponentMapping = D3D12_DEFAULT_SHADER_4_COMPONENT_MAPPING;
			srv.Texture2D.MipLevels = 1;
			ID3D12Device_CreateShaderResourceView(P.dev, src->res, &srv,
							      heap_cpu_at(P.srv_heap, P.srv_inc, desc_idx));
		}
	}
	vp.TopLeftX = (float)dx;
	vp.TopLeftY = (float)dy;
	vp.Width = (float)dw;
	vp.Height = (float)dh;
	vp.MinDepth = 0.0f;
	vp.MaxDepth = 1.0f;
	sc.left = (LONG)dx;
	sc.top = (LONG)dy;
	sc.right = (LONG)(dx + dw);
	sc.bottom = (LONG)(dy + dh);
	dx12r_om_set_render_targets(P.cl, 1, &rtv, FALSE, NULL);
	dx12r_rs_set_viewports(P.cl, 1, &vp);
	dx12r_rs_set_scissor_rects(P.cl, 1, &sc);
	{
		ID3D12DescriptorHeap *heaps[2] = { P.srv_heap, P.sampler_heap };
		dx12r_set_desc_heaps(P.cl, P.sampler_heap ? 2u : 1u, heaps);
		P.heaps_bound = 0;
	}
	dx12r_set_gfx_rs(P.cl, rs);
	dx12r_set_pso(P.cl, pso);
	dx12r_set_gfx_root_desc_table(P.cl, 0, heap_gpu_at(P.srv_heap, P.srv_inc, desc_idx));
	dx12r_ia_set_topology(P.cl, D3D_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
	dx12r_draw_instanced(P.cl, 3, 1, 0, 0);
	CTIL_N(dx12_cmd_state_reset)((uint64_t)(uintptr_t)P.cl);
	dx12p_reset_bound_root_tables();
	transition_target(src, prev_state);
	return 0;
}

static int32_t dx12p_blit_image_ex(uint32_t src_img, uint32_t dst_img, uint32_t dx, uint32_t dy,
				   uint32_t dw, uint32_t dh, uint32_t flip_mask, uint8_t point, uint8_t preserve_srgb)
{
	struct dx12p_target *src, *dst;
	D3D12_CPU_DESCRIPTOR_HANDLE rtv;
	D3D12_RESOURCE_STATES dst_prev;
	int rc;
	if (!P.open || src_img < 1u || src_img > P.nimg || dst_img < 1u || dst_img > P.nimg)
		return -1;
	src = &P.img[src_img - 1u];
	dst = &P.img[dst_img - 1u];
	if (!src->res || !dst->res || src->is_depth || dst->is_depth || !dst->has_rtv || src == dst)
		return -1;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return -1;
	}
	dst_prev = dst->state;
	transition_target(dst, D3D12_RESOURCE_STATE_RENDER_TARGET);
	flush_pending_barriers();
	rtv = heap_cpu_at(P.rtv_heap, P.rtv_inc, dst_img - 1u);
	rc = dx12p_blit_to_rtv(src, rtv, dst->fmt, dx, dy, dw, dh, (uint8_t)(flip_mask & 3u), P.slot, point, preserve_srgb);
	transition_target(dst, dst_prev);
	flush_pending_barriers();
	CTIL_N(dx12_cmd_unlock)();
	return rc;
}

static int32_t dx12p_blit_depth_image(uint32_t src_img, uint32_t dst_img, uint32_t dx, uint32_t dy,
				      uint32_t dw, uint32_t dh, uint32_t flip_mask)
{
	struct dx12p_target *src, *dst;
	D3D12_CPU_DESCRIPTOR_HANDLE dsv;
	D3D12_RESOURCE_STATES src_prev, dst_prev;
	D3D12_VIEWPORT vp;
	D3D12_RECT sc;
	ID3D12PipelineState *pso = NULL;
	ID3D12RootSignature *rs = NULL;
	int has_st, use_ds_fb = 0;
	uint32_t fb_slot = 0;
	if (!P.open || src_img < 1u || src_img > P.nimg || dst_img < 1u || dst_img > P.nimg || dw == 0 || dh == 0)
		return -1;
	src = &P.img[src_img - 1u];
	dst = &P.img[dst_img - 1u];
	if (!src->res || !dst->res || !src->is_depth || !dst->is_depth || !src->has_srv || !dst->has_dsv || src == dst)
		return -1;
	has_st = (src->fmt == DXGI_FORMAT_D24_UNORM_S8_UINT || src->fmt == DXGI_FORMAT_D32_FLOAT_S8X24_UINT);
	if (has_st) {
		if (!src->has_stencil_srv || (flip_mask & 3u) != 0)
			return -1;
		if (P.ps_stencil_ref) {
			pso = dx12p_ensure_blit_ds_pso(dst->fmt);
			rs = P.blit_rs_ds;
			if (!pso || !rs)
				return -1;
		} else {
			if (dx12p_ensure_blit_ds_fb_psos(dst->fmt, &fb_slot) != 0 || !P.blit_rs_point || !P.blit_rs_stbit)
				return -1;
			use_ds_fb = 1;
		}
	} else {
		pso = dx12p_ensure_blit_depth_pso(dst->fmt, (uint8_t)(flip_mask & 3u));
		rs = P.blit_rs_point;
		if (!pso || !rs)
			return -1;
	}
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return -1;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	src_prev = src->state;
	dst_prev = dst->state;
	transition_target(src, D3D12_RESOURCE_STATE_PIXEL_SHADER_RESOURCE);
	transition_target(dst, D3D12_RESOURCE_STATE_DEPTH_WRITE);
	flush_pending_barriers();
	dsv = heap_cpu_at(P.dsv_heap, P.dsv_inc, dst_img - 1u);
	vp.TopLeftX = (float)dx;
	vp.TopLeftY = (float)dy;
	vp.Width = (float)dw;
	vp.Height = (float)dh;
	vp.MinDepth = 0.0f;
	vp.MaxDepth = 1.0f;
	sc.left = (LONG)dx;
	sc.top = (LONG)dy;
	sc.right = (LONG)(dx + dw);
	sc.bottom = (LONG)(dy + dh);
	dx12r_om_set_render_targets(P.cl, 0, NULL, FALSE, &dsv);
	dx12r_rs_set_viewports(P.cl, 1, &vp);
	dx12r_rs_set_scissor_rects(P.cl, 1, &sc);
	{
		ID3D12DescriptorHeap *heaps[2] = { P.srv_heap, P.sampler_heap };
		dx12r_set_desc_heaps(P.cl, P.sampler_heap ? 2u : 1u, heaps);
		P.heaps_bound = 0;
	}
	dx12r_ia_set_topology(P.cl, D3D_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
	if (use_ds_fb) {
		uint32_t b;
		/* Pass 0: write SV_Depth and zero all 8 stencil bits. */
		dx12r_set_gfx_rs(P.cl, P.blit_rs_point);
		dx12r_set_pso(P.cl, P.blit_ds_fb_psos[fb_slot].pso_dzero);
		dx12r_set_gfx_root_desc_table(
			P.cl, 0, heap_gpu_at(P.srv_heap, P.srv_inc, (uint32_t)(src - P.img)));
		dx12r_draw_instanced(P.cl, 3, 1, 0, 0);
		/* Passes 1..8: write each stencil bit plane via discard + StencilWriteMask = (1 << b). */
		dx12r_set_gfx_rs(P.cl, P.blit_rs_stbit);
		dx12r_set_gfx_root_desc_table(
			P.cl, 0, heap_gpu_at(P.srv_heap, P.srv_inc, P.stencil_srv_base + (uint32_t)(src - P.img)));
		dx12r_om_set_stencil_ref(P.cl, 0xFFu);
		for (b = 0; b < 8u; b++) {
			dx12r_set_pso(P.cl, P.blit_ds_fb_psos[fb_slot].pso_bit[b]);
			{ uint32_t mask = 1u << b; dx12r_set_gfx_root_32bit_consts(P.cl, 1, 1u, &mask, 0); }
			dx12r_draw_instanced(P.cl, 3, 1, 0, 0);
		}
	} else {
		dx12r_set_gfx_rs(P.cl, rs);
		dx12r_set_pso(P.cl, pso);
		dx12r_set_gfx_root_desc_table(
			P.cl, 0, heap_gpu_at(P.srv_heap, P.srv_inc, (uint32_t)(src - P.img)));
		if (has_st) {
			dx12r_set_gfx_root_desc_table(
				P.cl, 1, heap_gpu_at(P.srv_heap, P.srv_inc, P.stencil_srv_base + (uint32_t)(src - P.img)));
		}
		dx12r_draw_instanced(P.cl, 3, 1, 0, 0);
	}
	CTIL_N(dx12_cmd_state_reset)((uint64_t)(uintptr_t)P.cl);
	dx12p_reset_bound_root_tables();
	transition_target(src, src_prev);
	transition_target(dst, dst_prev);
	flush_pending_barriers();
	CTIL_N(dx12_cmd_unlock)();
	return 0;
}

int32_t CTIL_N(host_dx12p_blit_image)(uint32_t src_img, uint32_t dst_img, uint32_t dx, uint32_t dy,
				      uint32_t dw, uint32_t dh, uint32_t flip_v)
{
	return dx12p_blit_image_ex(src_img, dst_img, dx, dy, dw, dh, flip_v ? 1u : 0u, 0u, 0u);
}

int32_t CTIL_N(host_dx12p_frame_prepare)(uint32_t image)
{
	if (!P.open)
		return -1;
#if DX12P_WINDOW
	if (P.window && P.swapchain) {
		struct dx12p_target *src =
			(image >= 1u && image <= P.nimg && P.img[image - 1u].res && !P.img[image - 1u].is_depth)
				? &P.img[image - 1u]
				: NULL;
		uint32_t pix = CTIL_N(win).pixels[0];
		uint32_t pw = pix & 0xFFFFu, ph = pix >> 16;
		DXGI_FORMAT want_fmt = src ? compatible_swapchain_format(src->fmt) : P.sc_fmt;
		uint32_t bb;

		if (want_fmt == DXGI_FORMAT_UNKNOWN)
			want_fmt = P.sc_fmt;
		if (src && !P.blit_ps && P.rect_w == 0 && src->w > 0 && src->h > 0) {
			pw = src->w;
			ph = src->h;
		}
		if (pw == 0 || ph == 0) {
			pw = P.sc_w;
			ph = P.sc_h;
		}
		if (pw != P.sc_w || ph != P.sc_h || want_fmt != P.sc_fmt) {
			if (resize_swapchain(pw, ph, want_fmt) != 0)
				return -1;
		}
		/* Wait on the swapchain waitable object and backbuffer fence unlocked so draws are not stalled. */
		if (P.sc_waitable) {
			uint64_t t0 = dx12p_now_ns();
			WaitForSingleObjectEx(P.sc_waitable, 1000u, TRUE);
			CTIL_N(frame_blocked)(dx12p_now_ns() - t0);
		}
		bb = IDXGISwapChain3_GetCurrentBackBufferIndex(P.swapchain);
		if (bb >= DX12P_SWAPCHAIN_BUFFERS || !P.sc_buf[bb])
			return -1;
		if (P.sc_buf_fence[bb] > 0) {
			wait_fence_value(P.sc_buf_fence[bb]);
			P.sc_buf_fence[bb] = 0;
		}
		P.sc_bb = bb;
		P.sc_bb_valid = 1;
	}
#else
	(void)image;
#endif
	return 0;
}

void CTIL_N(host_dx12p_set_flip_v)(uint32_t flip)
{
	P.flip_v = flip ? 1u : 0u;
}

int32_t CTIL_N(host_dx12p_frame_submit)(uint32_t image)
{
	struct dx12p_target *src =
		(image >= 1u && image <= P.nimg && P.img[image - 1u].res && !P.img[image - 1u].is_depth)
			? &P.img[image - 1u]
			: NULL;
	D3D12_PLACED_SUBRESOURCE_FOOTPRINT fp;
	UINT num_rows = 0;
	UINT64 row_bytes = 0, total_bytes = 0;
	D3D12_RESOURCE_STATES prev_state = D3D12_RESOURCE_STATE_COMMON;
	ID3D12CommandList *lists[1];
	uint64_t val;
	uint32_t s;
	uint8_t flip_v;
	HRESULT hr;

	if (!P.open)
		return -1;
	flip_v = P.flip_v;
	P.flip_v = 0u;
	P.last_shown_flip_v = flip_v;

#if DX12P_WINDOW
	if (P.window && P.swapchain) {
		uint32_t bb;

		CTIL_N(dx12_cmd_lock)();
		P.pending_present_mode = 0;
		if (P.sc_bb_valid) {
			bb = P.sc_bb;
			P.sc_bb_valid = 0;
		} else {
			bb = IDXGISwapChain3_GetCurrentBackBufferIndex(P.swapchain);
		}
		if (bb >= DX12P_SWAPCHAIN_BUFFERS || !P.sc_buf[bb]) {
			CTIL_N(dx12_cmd_unlock)();
			return -1;
		}
		if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
			CTIL_N(dx12_cmd_unlock)();
			return -1;
		}
		s = P.slot;
		if (src && !flip_v && compatible_swapchain_format(src->fmt) == P.sc_fmt &&
		    src->w == P.sc_w && src->h == P.sc_h && P.rect_w == 0) {
			queue_transition_barrier(P.sc_buf[bb], D3D12_RESOURCE_STATE_PRESENT,
						 D3D12_RESOURCE_STATE_COPY_DEST);
			prev_state = src->state;
			transition_target(src, D3D12_RESOURCE_STATE_COPY_SOURCE);
			flush_pending_barriers();
			dx12r_copy_resource(P.cl, P.sc_buf[bb], src->res);
			transition_target(src, prev_state);
			queue_transition_barrier(P.sc_buf[bb], D3D12_RESOURCE_STATE_COPY_DEST,
						 D3D12_RESOURCE_STATE_PRESENT);
		} else {
			static const float black[4] = { 0.0f, 0.0f, 0.0f, 1.0f };
			D3D12_CPU_DESCRIPTOR_HANDLE rtv = heap_cpu_at(P.sc_rtv_heap, P.rtv_inc, bb);
			uint32_t dx = 0, dy = 0, dw = P.sc_w, dh = P.sc_h;
			int blitted = 0;
			if (P.rect_w != 0 && P.rect_x + P.rect_w <= P.sc_w && P.rect_y + P.rect_h <= P.sc_h) {
				dx = P.rect_x;
				dy = P.rect_y;
				dw = P.rect_w;
				dh = P.rect_h;
			}
			queue_transition_barrier(P.sc_buf[bb], D3D12_RESOURCE_STATE_PRESENT,
						 D3D12_RESOURCE_STATE_RENDER_TARGET);
			flush_pending_barriers();
			if (!src || dw != P.sc_w || dh != P.sc_h || !P.blit_ps)
				dx12r_clear_rtv(P.cl, rtv, black, 0, NULL);

			if (src && P.blit_ps && dx12p_blit_to_rtv(src, rtv, P.sc_fmt, dx, dy, dw, dh, flip_v, s, 0u, 0u) == 0) {
				blitted = 1;
				queue_transition_barrier(P.sc_buf[bb], D3D12_RESOURCE_STATE_RENDER_TARGET,
							 D3D12_RESOURCE_STATE_PRESENT);
			}
			if (!blitted && src && compatible_swapchain_format(src->fmt) == P.sc_fmt) {
				uint32_t cw = src->w < P.sc_w ? src->w : P.sc_w;
				uint32_t ch = src->h < P.sc_h ? src->h : P.sc_h;
				uint32_t cdx = P.rect_w ? P.rect_x : (P.sc_w - cw) / 2u;
				uint32_t cdy = P.rect_h ? P.rect_y : (P.sc_h - ch) / 2u;
				if (cdx < P.sc_w && cdy < P.sc_h && cw > 0 && ch > 0) {
					D3D12_TEXTURE_COPY_LOCATION dst_loc, src_loc;
					D3D12_BOX box;
					if (cdx + cw > P.sc_w)
						cw = P.sc_w - cdx;
					if (cdy + ch > P.sc_h)
						ch = P.sc_h - cdy;
					queue_transition_barrier(P.sc_buf[bb], D3D12_RESOURCE_STATE_RENDER_TARGET,
								 D3D12_RESOURCE_STATE_COPY_DEST);
					prev_state = src->state;
					transition_target(src, D3D12_RESOURCE_STATE_COPY_SOURCE);
					flush_pending_barriers();
					memset(&dst_loc, 0, sizeof dst_loc);
					dst_loc.pResource = P.sc_buf[bb];
					dst_loc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
					dst_loc.SubresourceIndex = 0;
					memset(&src_loc, 0, sizeof src_loc);
					src_loc.pResource = src->res;
					src_loc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
					src_loc.SubresourceIndex = 0;
					box.left = 0;
					box.front = 0;
					box.right = cw;
					box.back = 1;
					if (flip_v) {
						uint32_t y;
						for (y = 0; y < ch; y++) {
							box.top = present_flipped_row(src->h, y);
							box.bottom = box.top + 1u;
							dx12r_copy_texture_region(
								P.cl, &dst_loc, cdx, cdy + y, 0, &src_loc, &box);
						}
					} else {
						box.top = 0;
						box.bottom = ch;
						dx12r_copy_texture_region(P.cl, &dst_loc, cdx, cdy, 0,
											    &src_loc, &box);
					}
					transition_target(src, prev_state);
					queue_transition_barrier(P.sc_buf[bb], D3D12_RESOURCE_STATE_COPY_DEST,
								 D3D12_RESOURCE_STATE_PRESENT);
				} else {
					queue_transition_barrier(P.sc_buf[bb], D3D12_RESOURCE_STATE_RENDER_TARGET,
								 D3D12_RESOURCE_STATE_PRESENT);
				}
			} else if (!blitted) {
				queue_transition_barrier(P.sc_buf[bb], D3D12_RESOURCE_STATE_RENDER_TARGET,
							 D3D12_RESOURCE_STATE_PRESENT);
			}
		}

		flush_pending_barriers();
		dx12p_query_finish_cl_locked(s);
		CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
		(void)hr;
		(void)lists;
		val = dx12_close_and_submit_cl(s, 0);
		if (val == 0) {
			P.q_resolved[s] = 0u;
			P.q_used[s] = 0u;
			P.q_base[s] = 0u;
			CTIL_N(dx12_cmd_unlock)();
			return -1;
		}
		P.sc_buf_fence[bb] = val;
		P.pending_present_mode = 1;
		CTIL_N(dx12_cmd_unlock)();
		return async_rec_err(&P.rec_q) ? -1 : 0;
	}
#endif

	{
		const char *dump_dir = CTIL_N(setting)("PRESENT_DUMP");
		int need_dump = (dump_dir && dump_dir[0]);
		if (!need_dump) {
			CTIL_N(dx12_cmd_lock)();
			P.pending_present_mode = 0;
			if (!P.recording && !P.wb_pending) {
				s = P.slot;
				if (P.slot_submit_seq[s] == 0 && P.slot_fence_val[s] > 0 && P.fence) {
					uint64_t completed = ID3D12Fence_GetCompletedValue(P.fence);
					if (gpu_timeline_note_completed(&P.tl, completed) &&
					    completed >= P.slot_fence_val[s]) {
						P.slot_fence_val[s] = 0;
						drain_retire(s);
					}
				}
				P.slot = (s + 1u) % DX12P_IN_FLIGHT;
				P.cmd_gen++;
				P.last_shown_img = image;
				P.read_stale = (src != NULL);
				P.frames++;
				P.pending_present_mode = src ? 3 : 0;
				CTIL_N(dx12_cmd_unlock)();
				return async_rec_err(&P.rec_q) ? -1 : 0;
			}
			if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
				CTIL_N(dx12_cmd_unlock)();
				return -1;
			}
			s = P.slot;
			flush_pending_barriers();
			dx12p_query_finish_cl_locked(s);
			(void)hr;
			(void)lists;
			val = dx12_close_and_submit_cl(s, 0);
			if (val == 0) {
				P.q_resolved[s] = 0u;
				P.q_used[s] = 0u;
				P.q_base[s] = 0u;
				CTIL_N(dx12_cmd_unlock)();
				return -1;
			}
			P.last_shown_img = image;
			P.read_stale = (src != NULL);
			P.frames++;
			P.pending_present_mode = 3;
			CTIL_N(dx12_cmd_unlock)();
			return async_rec_err(&P.rec_q) ? -1 : 0;
		}
	}

	CTIL_N(dx12_cmd_lock)();
	P.pending_present_mode = 0;
	if (!P.recording && CTIL_N(host_dx12p_frame_begin)() == 0) {
		CTIL_N(dx12_cmd_unlock)();
		return -1;
	}
	s = P.slot;
	memset(&fp, 0, sizeof fp);
	if (src) {
		D3D12_RESOURCE_DESC rd = ID3D12Resource_GetDesc(src->res);
		D3D12_TEXTURE_COPY_LOCATION dst_loc, src_loc;
		ID3D12Device_GetCopyableFootprints(P.dev, &rd, 0, 1, 0, &fp, &num_rows, &row_bytes, &total_bytes);
		if (ensure_read_buffer(total_bytes, src->w, src->h) == 0) {
			prev_state = src->state;
			transition_target(src, D3D12_RESOURCE_STATE_COPY_SOURCE);
			memset(&dst_loc, 0, sizeof dst_loc);
			dst_loc.pResource = P.read_buf;
			dst_loc.Type = D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT;
			dst_loc.PlacedFootprint = fp;
			memset(&src_loc, 0, sizeof src_loc);
			src_loc.pResource = src->res;
			src_loc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
			src_loc.SubresourceIndex = 0;
			flush_pending_barriers();
			dx12r_copy_texture_region(P.cl, &dst_loc, 0, 0, 0, &src_loc, NULL);
			transition_target(src, prev_state);
		}
	}

	flush_pending_barriers();
	dx12p_query_finish_cl_locked(s);
	(void)hr;
	(void)lists;
	val = dx12_close_and_submit_cl(s, 0);
	if (val == 0) {
		P.q_resolved[s] = 0u;
		P.q_used[s] = 0u;
		P.q_base[s] = 0u;
		CTIL_N(dx12_cmd_unlock)();
		return -1;
	}
	P.dump_fp = fp;
	P.dump_total_bytes = total_bytes;
	P.dump_image = image;
	P.dump_slot = s;
	P.dump_fence_val = val;
	P.pending_present_mode = 2;
	CTIL_N(dx12_cmd_unlock)();
	return async_rec_err(&P.rec_q) ? -1 : 0;
}

int32_t CTIL_N(host_dx12p_frame_present)(void)
{
	int mode;
	D3D12_PLACED_SUBRESOURCE_FOOTPRINT fp;
	UINT64 total_bytes;
	uint32_t image, s;
	uint64_t val;

	if (!P.open)
		return -1;
	CTIL_N(dx12_cmd_lock)();
	mode = P.pending_present_mode;
	P.pending_present_mode = 0;
	fp = P.dump_fp;
	total_bytes = P.dump_total_bytes;
	image = P.dump_image;
	s = P.dump_slot;
	val = P.dump_fence_val;
	CTIL_N(dx12_cmd_unlock)();

	if (mode == 0)
		return 0;
#if DX12P_WINDOW
	if (mode == 1) {
		if (P.window && P.swapchain) {
			UINT sync_int = 1u, pflags = 0u;
			uint32_t want_p = CTIL_N(win_load32)(&CTIL_N(win).want[CTIL_WIN_WANT_PRESENT][0]);
			BOOL fs_now = FALSE;

			if (HOSTISA_DX12_TEARING != HC_DX12_TEARING_VSYNC) {
				if (want_p == CTIL_WIN_IMMEDIATE) {
					sync_int = 0u;
					if (P.allow_tearing) {
						if (FAILED(IDXGISwapChain3_GetFullscreenState(P.swapchain, &fs_now,
											      NULL)) ||
						    !fs_now)
							pflags = DXGI_PRESENT_ALLOW_TEARING;
					}
				} else if (want_p == CTIL_WIN_MAILBOX) {
					sync_int = 0u;
				}
			}
			if (dx12p_rec_drain_sync() != 0) {
				CTIL_N(dx12_poll_debug_messages)("CommandQueue::Signal");
				return -1;
			}
			{
				HRESULT hr = IDXGISwapChain3_Present(P.swapchain, sync_int, pflags);
				if (FAILED(hr) && pflags != 0u)
					hr = IDXGISwapChain3_Present(P.swapchain, sync_int, 0u);
				if (FAILED(hr)) {
					fprintf(stderr,
						CTIL_NAME ": IDXGISwapChain3::Present failed (HRESULT 0x%08lX)\n",
						(unsigned long)hr);
					return -1;
				}
				if (P.sc_attached) {
					UINT pc = 0;
					if (SUCCEEDED(IDXGISwapChain3_GetLastPresentCount(P.swapchain, &pc)))
						CTIL_N(win_dxgi_presented)(0, pc);
				}
			}
			CTIL_N(frame_shown)();
			P.frames++;
			pso_lib_maybe_persist();
			if (CTIL_N(dx12_poll_debug_messages)("frame_end") > 0)
				return -1;
		}
		return 0;
	}
#endif
	if (mode == 2) {
		struct dx12p_target *src =
			(image >= 1u && image <= P.nimg && P.img[image - 1u].res && !P.img[image - 1u].is_depth)
				? &P.img[image - 1u]
				: NULL;
		wait_fence_value(val);
		CTIL_N(dx12_cmd_lock)();
		P.slot_fence_val[s] = 0;
		drain_retire(s);
		finish_pending_wb();
		CTIL_N(dx12_cmd_unlock)();

		copy_read_buf_to_host(src, &fp, total_bytes);
		P.last_shown_img = image;
		P.read_stale = 0;

		P.frames++;
		dump_frame();
		pso_lib_maybe_persist();
		if (CTIL_N(dx12_poll_debug_messages)("frame_end") > 0)
			return -1;
		return 0;
	}
	if (mode == 3) {
		pso_lib_maybe_persist();
		if (CTIL_N(dx12_poll_debug_messages)("frame_end") > 0)
			return -1;
		return 0;
	}
	return 0;
}

int32_t CTIL_N(host_dx12p_frame_end)(uint32_t image)
{
	int32_t rc;
	if (P.pred_active)
		CTIL_N(host_dx12p_set_predication)(0u, 0u, 0u);
	rc = CTIL_N(host_dx12p_frame_prepare)(image);
	if (rc != 0)
		return rc;
	rc = CTIL_N(host_dx12p_frame_submit)(image);
	if (rc != 0)
		return rc;
	return CTIL_N(host_dx12p_frame_present)();
}

void CTIL_N(host_dx12p_wait)(void)
{
	uint32_t s;
	uint64_t wait_val = (P.wb_pending && P.wb_fence_val > 0) ? P.wb_fence_val : 0;
	if (!P.open || !P.fence)
		return;
	(void)dx12p_rec_drain_sync();
	for (s = 0; s < DX12P_IN_FLIGHT; s++) {
		P.slot_submit_seq[s] = 0;
		if (P.slot_fence_val[s] > wait_val) wait_val = P.slot_fence_val[s];
	}
	for (s = 0; s < DX12P_SWAPCHAIN_BUFFERS; s++)
		if (P.sc_buf_fence[s] > wait_val) wait_val = P.sc_buf_fence[s];
	if (wait_val > 0)
		wait_fence_value(wait_val);
	CTIL_N(dx12_cmd_lock)();
	for (s = 0; s < DX12P_IN_FLIGHT; s++) {
		P.slot_fence_val[s] = 0;
		if (!P.recording || s != P.slot)
			drain_retire(s);
	}
	for (s = 0; s < DX12P_SWAPCHAIN_BUFFERS; s++)
		P.sc_buf_fence[s] = 0;
	finish_pending_wb();
	CTIL_N(dx12_cmd_unlock)();
	CTIL_N(dx12_poll_debug_messages)("wait");
}

void CTIL_N(host_dx12p_wait_last)(void)
{
	uint32_t s = P.last_submit_slot;
	uint32_t k;
	uint64_t wait_val = 0;
	uint64_t submit_seq = 0;
	if (!P.open || !P.fence)
		return;
	if (s < DX12P_IN_FLIGHT) {
		wait_val = P.slot_fence_val[s];
		submit_seq = P.slot_submit_seq[s];
	}
	if (P.wb_pending && P.wb_fence_val > wait_val)
		wait_val = P.wb_fence_val;
	if (submit_seq > 0)
		(void)dx12p_rec_wait_milestone_sync(submit_seq);
	else if (wait_val > 0)
		(void)dx12p_rec_drain_sync();
	if (wait_val > 0)
		wait_fence_value(wait_val);
	CTIL_N(dx12_cmd_lock)();
	if (s < DX12P_IN_FLIGHT && P.slot_submit_seq[s] == submit_seq)
		P.slot_submit_seq[s] = 0;
	for (k = 0; k < DX12P_IN_FLIGHT; k++) {
		if (P.slot_fence_val[k] > 0 && P.slot_fence_val[k] <= wait_val) {
			P.slot_submit_seq[k] = 0;
			P.slot_fence_val[k] = 0;
			if (!P.recording || k != P.slot)
				drain_retire(k);
		}
	}
	finish_pending_wb();
	CTIL_N(dx12_cmd_unlock)();
	CTIL_N(dx12_poll_debug_messages)("wait_last");
}

uint64_t CTIL_N(host_dx12p_timeline_submitted)(void)
{
	return P.open ? gpu_tl_atomic_load_u64(&P.tl.next_ticket) : 0u;
}

uint64_t CTIL_N(host_dx12p_timeline_completed)(void)
{
	uint64_t done;
	if (!P.open || !P.fence)
		return 0u;
	done = ID3D12Fence_GetCompletedValue(P.fence);
	gpu_timeline_note_completed(&P.tl, done);
	return gpu_timeline_completed(&P.tl);
}

void CTIL_N(host_dx12p_wait_timeline)(uint64_t ticket)
{
	uint32_t k;
	if (!P.open || !P.fence || ticket == 0)
		return;
	if (gpu_timeline_is_done(&P.tl, ticket))
		return;
	for (k = 0; k < DX12P_IN_FLIGHT; k++) {
		if (P.slot_submit_seq[k] > 0 && P.slot_fence_val[k] > 0 && P.slot_fence_val[k] <= ticket) {
			(void)dx12p_rec_wait_milestone_sync(P.slot_submit_seq[k]);
			P.slot_submit_seq[k] = 0;
		}
	}
	wait_fence_value(ticket);
}

void CTIL_N(host_dx12p_flush)(void)
{
	ID3D12CommandList *lists[1];
	uint64_t val;
	uint32_t s;
	HRESULT hr;
	if (!P.open)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording) {
		int wb = P.wb_pending;
		CTIL_N(dx12_cmd_unlock)();
		if (wb)
			CTIL_N(host_dx12p_wait)();
		return;
	}
	s = P.slot;
	if (P.pred_active && P.cl) {
		(void)async_rec_drain(&P.rec_q);
		ID3D12GraphicsCommandList_SetPredication(P.cl, NULL, 0u, D3D12_PREDICATION_OP_EQUAL_ZERO);
		P.pred_active = 0u;
	}
	flush_pending_barriers();
	dx12p_query_finish_cl_locked(s);
	(void)hr;
	(void)lists;
	(void)val;
	dx12p_reset_bound_root_tables();
	if (dx12_close_and_submit_cl(s, 0) == 0) {
		P.q_resolved[s] = 0u;
		P.q_used[s] = 0u;
		P.q_base[s] = 0u;
	}
	CTIL_N(dx12_cmd_unlock)();
}

uint32_t CTIL_N(host_dx12p_query_begin)(void)
{
	uint32_t s;
	if (!P.open)
		return 0u;
	CTIL_N(dx12_cmd_lock)();
	s = P.slot;
	if (!P.recording || !P.cl || !P.qheap[s] || !P.qrb[s] || P.q_active || P.q_used[s] >= DX12P_QUERY_CAP) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	if (P.q_used[s] == 0u || P.q_slot_gen[s] != P.q_gen) {
		P.q_slot_gen[s] = P.q_gen;
		P.q_base[s] = P.q_used[s];
	}
	(void)async_rec_drain(&P.rec_q);
	ID3D12GraphicsCommandList_BeginQuery(P.cl, P.qheap[s], D3D12_QUERY_TYPE_OCCLUSION, P.q_used[s]);
	P.q_active = 1;
	CTIL_N(dx12_cmd_unlock)();
	return 1u;
}

void CTIL_N(host_dx12p_query_end)(void)
{
	uint32_t s;
	if (!P.open)
		return;
	CTIL_N(dx12_cmd_lock)();
	s = P.slot;
	if (P.q_active && P.cl && P.qheap[s]) {
		(void)async_rec_drain(&P.rec_q);
		ID3D12GraphicsCommandList_EndQuery(P.cl, P.qheap[s], D3D12_QUERY_TYPE_OCCLUSION, P.q_used[s]);
		P.q_used[s]++;
		P.q_active = 0;
	}
	CTIL_N(dx12_cmd_unlock)();
}

uint32_t CTIL_N(host_dx12p_query_room)(void)
{
	uint32_t s, room;
	if (!P.open)
		return 0u;
	CTIL_N(dx12_cmd_lock)();
	s = P.slot;
	room = (P.qheap[s] && P.qrb[s] && P.q_used[s] < DX12P_QUERY_CAP) ? (DX12P_QUERY_CAP - P.q_used[s]) : 0u;
	CTIL_N(dx12_cmd_unlock)();
	return room;
}

void CTIL_N(host_dx12p_query_clear)(void)
{
	if (!P.open)
		return;
	CTIL_N(dx12_cmd_lock)();
	P.q_accum = 0ull;
	P.q_gen++;
	if (P.recording) {
		P.q_slot_gen[P.slot] = P.q_gen;
		P.q_base[P.slot] = P.q_used[P.slot];
	}
	CTIL_N(dx12_cmd_unlock)();
}

uint64_t CTIL_N(host_dx12p_query_read)(void)
{
	uint64_t v;
	if (!P.open)
		return 0ull;
	CTIL_N(dx12_cmd_lock)();
	v = P.q_accum;
	CTIL_N(dx12_cmd_unlock)();
	return v;
}

uint32_t CTIL_N(host_dx12p_query_mark)(void)
{
	uint32_t id, k;
	if (!P.open)
		return 0u;
	CTIL_N(dx12_cmd_lock)();
	if (!P.qheap[P.slot] || !P.qrb[P.slot] || P.q_mark_n >= DX12P_QUERY_MARK_CAP) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	id = P.q_mark_n++;
	P.q_marks[id].accum = P.q_accum;
	for (k = 0; k < DX12P_IN_FLIGHT; k++) {
		if (P.q_slot_gen[k] == P.q_gen && P.q_base[k] < P.q_used[k]) {
			P.q_marks[id].begin[k] = P.q_base[k];
			P.q_marks[id].end[k] = P.q_used[k];
		} else {
			P.q_marks[id].begin[k] = 0u;
			P.q_marks[id].end[k] = 0u;
		}
	}
	CTIL_N(dx12_cmd_unlock)();
	return id + 1u;
}

uint64_t CTIL_N(host_dx12p_query_mark_read)(uint32_t id)
{
	uint64_t v;
	if (!P.open)
		return 0ull;
	CTIL_N(dx12_cmd_lock)();
	if (id == 0u)
		v = P.q_accum;
	else if (id > P.q_mark_n)
		v = 0ull;
	else
		v = P.q_marks[id - 1u].accum;
	CTIL_N(dx12_cmd_unlock)();
	return v;
}

void CTIL_N(host_dx12p_query_marks_reset)(void)
{
	if (!P.open)
		return;
	CTIL_N(dx12_cmd_lock)();
	P.q_mark_n = 0u;
	CTIL_N(dx12_cmd_unlock)();
}

/* Copy current-slot occlusion query segments of 1-based mark ID directly into P.qpred_buf at byte
   offset DST_OFF (8-byte aligned, up to MAX_SEGS 64-bit counts) without stalling the CPU.
   Transitions P.qpred_buf COPY_DEST -> UNORDERED_ACCESS for the compute predicate shader that follows.
   Returns segment count (0..MAX_SEGS) on success, or 0xFFFFFFFFu when CPU fallback is needed. */
uint32_t CTIL_N(host_dx12p_query_copy_mark)(uint32_t id, uint32_t dst_off, uint32_t max_segs)
{
	uint32_t s, k, begin, end, count;
	if (!P.open || id == 0u || (dst_off & 7u) != 0u)
		return 0xFFFFFFFFu;
	CTIL_N(dx12_cmd_lock)();
	s = P.slot;
	if (!P.recording || !P.cl || !P.qheap[s] || P.q_active || id > P.q_mark_n || !ensure_qpred_buf()) {
		CTIL_N(dx12_cmd_unlock)();
		return 0xFFFFFFFFu;
	}
	/* If another in-flight slot still holds uncollected segments for this mark, fall back. */
	for (k = 0; k < DX12P_IN_FLIGHT; k++) {
		if (k != s && P.q_marks[id - 1u].begin[k] < P.q_marks[id - 1u].end[k]) {
			CTIL_N(dx12_cmd_unlock)();
			return 0xFFFFFFFFu;
		}
	}
	begin = P.q_marks[id - 1u].begin[s];
	end = P.q_marks[id - 1u].end[s];
	if (begin >= end) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	count = end - begin;
	if (count > max_segs || (uint64_t)dst_off + (uint64_t)count * 8u > DX12P_QPRED_BYTES) {
		CTIL_N(dx12_cmd_unlock)();
		return 0xFFFFFFFFu;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	transition_qpred_buf(D3D12_RESOURCE_STATE_COPY_DEST);
	(void)async_rec_drain(&P.rec_q);
	ID3D12GraphicsCommandList_ResolveQueryData(
		P.cl, P.qheap[s], D3D12_QUERY_TYPE_OCCLUSION,
		begin, count, P.qpred_buf, (uint64_t)dst_off);
	transition_qpred_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	CTIL_N(dx12_cmd_unlock)();
	return count;
}

/* Dispatch a compiled grvdxil query-pred/query-cmp compute PSO against P.qpred_buf (u1) and CBV (b0),
   optionally staging INIT_BYTES from P.upload_buf into P.qpred_buf first, then transition P.qpred_buf
   to D3D12_RESOURCE_STATE_PREDICATION for host_dx12p_set_predication(3, dst_off, invert). */
uint32_t CTIL_N(host_dx12p_qpred_dispatch)(uint64_t pso, uint32_t cbv_off, uint32_t init_up_off,
	uint32_t init_dst_off, uint32_t init_bytes)
{
	D3D12_RESOURCE_BARRIER uav_b;
	if (!P.open || !pso || !P.upload_buf || (cbv_off & 255u) != 0u ||
	    (uint64_t)cbv_off + 256u > P.upload_size)
		return 0u;
	if (init_bytes > 0u && ((uint64_t)init_up_off + init_bytes > P.upload_size ||
				(uint64_t)init_dst_off + init_bytes > DX12P_QPRED_BYTES))
		return 0u;
	CTIL_N(dx12_cmd_lock)();
	if (!P.recording || !P.cl || !ensure_qpred_buf() || !P.detile_rs || !P.qpred_buf) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
	if (init_bytes > 0u) {
		transition_qpred_buf(D3D12_RESOURCE_STATE_COPY_DEST);
		dx12r_copy_buffer_region(
			P.cl, P.qpred_buf, init_dst_off, P.upload_buf, init_up_off, init_bytes);
	}
	transition_qpred_buf(D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
	dx12r_set_cmp_rs(P.cl, P.detile_rs);
	CTIL_N(dx12_cmd_set_pso_locked)(P.cl, pso);
	dx12r_set_cmp_root_cbv(P.cl, 0, P.upload_gpu_va + cbv_off);
	dx12r_set_cmp_root_uav(P.cl, 1, P.qpred_gpu_va);
	dx12r_dispatch(P.cl, 1u, 1u, 1u);
	memset(&uav_b, 0, sizeof uav_b);
	uav_b.Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
	uav_b.UAV.pResource = P.qpred_buf;
	dx12r_resource_barrier(P.cl, 1, &uav_b);
	transition_qpred_buf(D3D12_RESOURCE_STATE_PREDICATION);
	CTIL_N(dx12_cmd_unlock)();
	return 1u;
}

int32_t CTIL_N(host_dx12p_read_image_rect)(uint32_t image, uint32_t x, uint32_t y, uint32_t width, uint32_t height,
	uint32_t offset, uint32_t texel_bytes, uint32_t plane)
{
	struct dx12p_target *t;
	D3D12_RESOURCE_DESC rd, tile_rd;
	D3D12_PLACED_SUBRESOURCE_FOOTPRINT fp;
	D3D12_TEXTURE_COPY_LOCATION dst_loc, src_loc;
	D3D12_BOX box;
	D3D12_RESOURCE_STATES prev;
	UINT num_rows = 0;
	UINT64 row_bytes = 0, total_bytes = 0, stage_off = 0, need_cap;

	if (!P.open || image == 0 || image > P.nimg || !P.img[image - 1u].res || width == 0 || height == 0)
		return -1;
	if ((uint64_t)offset + (uint64_t)width * height * texel_bytes > P.limits.writeback)
		return -1;
	t = &P.img[image - 1u];
	{
		int is_3d = !t->is_depth && ((t->flags & 2u) != 0 || t->d > 1u);
		uint32_t t_levels = t->levels ? t->levels : 1u;
		uint32_t t_layers = t->layers ? t->layers : 1u;
		uint32_t t_depth = t->d ? t->d : 1u;
		uint32_t src_sub = t->is_depth ? (plane ? 1u : 0u) : (is_3d ? 0u : plane * t_levels);
		uint32_t src_z = is_3d ? plane : 0u;
		if (!t->is_depth && ((is_3d && plane >= t_depth) || (!is_3d && plane >= t_layers)))
			return -1;
		rd = ID3D12Resource_GetDesc(t->res);
		tile_rd = rd;
		tile_rd.Width = width;
		tile_rd.Height = height;
		tile_rd.DepthOrArraySize = 1;
		tile_rd.MipLevels = 1;
		ID3D12Device_GetCopyableFootprints(P.dev, &tile_rd, t->is_depth ? (plane ? 1u : 0u) : 0u, 1, 0, &fp,
						   &num_rows, &row_bytes, &total_bytes);
		if (total_bytes == 0)
			return -1;

		if (P.wb_pending && P.wb_fence_val > 0) {
			wait_fence_value(P.wb_fence_val);
			finish_pending_wb();
		}
		stage_off = (P.wb_pending && P.wb_fence_val == 0)
			? ((P.wb_stage_used + D3D12_TEXTURE_DATA_PLACEMENT_ALIGNMENT - 1ull) &
			   ~(D3D12_TEXTURE_DATA_PLACEMENT_ALIGNMENT - 1ull)) : 0ull;
		if (P.wb_pending && P.wb_fence_val == 0 &&
		    (P.wb_count >= 32u || stage_off + total_bytes > P.wb_staging_cap)) {
			CTIL_N(host_dx12p_flush)();
			if (P.wb_fence_val > 0)
				wait_fence_value(P.wb_fence_val);
			finish_pending_wb();
			if (P.wb_direct_ssbo && P.wb_mapped && P.wb_ptr &&
			    P.wb_entries[0].off + P.wb_entries[0].total_bytes <= P.wb_ptr_cap) {
				memcpy(P.wb_ptr + P.wb_entries[0].off, P.wb_mapped,
				       (size_t)P.wb_entries[0].total_bytes);
				P.wb_direct_ssbo = 0;
			}
			stage_off = 0;
		}
		if (stage_off == 0) {
			need_cap = total_bytes > P.limits.writeback ? total_bytes : P.limits.writeback;
			if (ensure_wb_staging(need_cap) != 0)
				return -1;
		}
		if (!dx12p_readback_lock_begin())
			return -1;
		CTIL_N(dx12_cmd_end_render_pass_if_active)(P.cl);
		prev = t->state;
		transition_target(t, D3D12_RESOURCE_STATE_COPY_SOURCE);
		memset(&dst_loc, 0, sizeof dst_loc);
		dst_loc.pResource = P.wb_staging;
		dst_loc.Type = D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT;
		dst_loc.PlacedFootprint = fp;
		dst_loc.PlacedFootprint.Offset = stage_off;
		memset(&src_loc, 0, sizeof src_loc);
		src_loc.pResource = t->res;
		src_loc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
		src_loc.SubresourceIndex = src_sub;
		box.left = x;
		box.top = y;
		box.front = src_z;
		box.right = x + width;
		box.bottom = y + height;
		box.back = src_z + 1u;
		flush_pending_barriers();
		P.wb_direct_ssbo = 0;
		dx12r_copy_texture_region(P.cl, &dst_loc, 0, 0, 0, &src_loc, &box);
		transition_target(t, prev);

		P.wb_entries[P.wb_count].fp_off = stage_off;
		P.wb_entries[P.wb_count].total_bytes = total_bytes;
		P.wb_entries[P.wb_count].off = offset;
		P.wb_entries[P.wb_count].w = width;
		P.wb_entries[P.wb_count].h = height;
		P.wb_entries[P.wb_count].texel_bytes = texel_bytes;
		P.wb_entries[P.wb_count].pitch = fp.Footprint.RowPitch;
		P.wb_count++;
		P.wb_stage_used = stage_off + total_bytes;
		P.wb_pending = 1;
		CTIL_N(dx12_cmd_unlock)();
	}
	return 0;
}

uint32_t CTIL_N(host_dx12p_d24_wb_is_float)(void)
{
	return (uint32_t)P.d24_wb_is_float;
}

int32_t CTIL_N(host_dx12p_read_image)(uint32_t image, uint32_t width, uint32_t height, uint32_t offset,
	uint32_t texel_bytes)
{
	return CTIL_N(host_dx12p_read_image_rect)(image, 0, 0, width, height, offset, texel_bytes, 0);
}

uint32_t CTIL_N(host_dx12p_pixel)(uint32_t x, uint32_t y)
{
	const uint8_t *p;
	materialize_headless_readback();
	if (!P.read_host || x >= P.read_w || y >= P.read_h)
		return 0;
	p = P.read_host + ((size_t)y * P.read_w + x) * 4u;
	if (P.read_is_bgra)
		return ((uint32_t)p[2] << 24) | ((uint32_t)p[1] << 16) | ((uint32_t)p[0] << 8) | p[3];
	return ((uint32_t)p[0] << 24) | ((uint32_t)p[1] << 16) | ((uint32_t)p[2] << 8) | p[3];
}

static int32_t dx12p_dump_host(const char *path)
{
	FILE *f;
	uint8_t *row;
	uint32_t x, y;
	materialize_headless_readback();
	if (!P.read_host || P.read_w == 0 || P.read_h == 0 || !path)
		return -1;
	f = fopen(path, "wb");
	if (!f)
		return -1;
	row = (uint8_t *)malloc((size_t)P.read_w * 3u);
	if (!row) {
		fclose(f);
		return -1;
	}
	fprintf(f, "P6\n%u %u\n255\n", P.read_w, P.read_h);
	for (y = 0; y < P.read_h; y++) {
		const uint8_t *p = P.read_host + (size_t)y * P.read_w * 4u;
		for (x = 0; x < P.read_w; x++) {
			const uint8_t *px = p + 4u * x;
			if (P.read_is_bgra) {
				row[3u * x + 0] = px[2];
				row[3u * x + 1] = px[1];
				row[3u * x + 2] = px[0];
			} else {
				row[3u * x + 0] = px[0];
				row[3u * x + 1] = px[1];
				row[3u * x + 2] = px[2];
			}
		}
		fwrite(row, 3, P.read_w, f);
	}
	free(row);
	fclose(f);
	return 0;
}

int32_t CTIL_N(host_dx12p_dump)(const char *path)
{
	char pbuf[1024];
	return dx12p_dump_host(ctil_kit_name(path, pbuf, sizeof pbuf));
}

uint32_t CTIL_N(host_dx12p_format_features)(uint32_t format)
{
	D3D12_FEATURE_DATA_FORMAT_SUPPORT fs;
	uint32_t bits = 0;
	if (!P.open || !P.dev)
		return 0;
	memset(&fs, 0, sizeof fs);
	fs.Format = (DXGI_FORMAT)format;
	if (FAILED(ID3D12Device_CheckFeatureSupport(P.dev, D3D12_FEATURE_FORMAT_SUPPORT, &fs, sizeof fs)))
		return 0;
	if (fs.Support1 & D3D12_FORMAT_SUPPORT1_DEPTH_STENCIL)
		bits |= 1u;
	if (fs.Support1 & D3D12_FORMAT_SUPPORT1_RENDER_TARGET)
		bits |= 2u;
	if (fs.Support1 & D3D12_FORMAT_SUPPORT1_SHADER_SAMPLE)
		bits |= 4u;
	if (fs.Support1 & (D3D12_FORMAT_SUPPORT1_TEXTURE2D | D3D12_FORMAT_SUPPORT1_TEXTURE3D))
		bits |= 8u | 16u;
	if (fs.Support1 & D3D12_FORMAT_SUPPORT1_TYPED_UNORDERED_ACCESS_VIEW)
		bits |= 32u;
	return bits;
}

void CTIL_N(host_dx12p_say_depth_formats)(void)
{
	static const struct {
		DXGI_FORMAT fmt;
		const char *name;
	} d[] = {
		{ DXGI_FORMAT_D24_UNORM_S8_UINT, "D24_UNORM_S8_UINT" },
		{ DXGI_FORMAT_D32_FLOAT_S8X24_UINT, "D32_FLOAT_S8X24_UINT" },
		{ DXGI_FORMAT_D32_FLOAT, "D32_FLOAT" },
		{ DXGI_FORMAT_D16_UNORM, "D16_UNORM" },
	};
	size_t i;
	fprintf(stderr, "present: depth/stencil formats the D3D12 device has:");
	for (i = 0; i < sizeof d / sizeof d[0]; i++)
		fprintf(stderr, " %s %s", d[i].name,
			(CTIL_N(host_dx12p_format_features)((uint32_t)d[i].fmt) & 1u) ? "yes" : "no");
	fprintf(stderr, "\n");
}

uint32_t CTIL_N(host_dx12p_shade_debug)(void)
{
	const char *v = CTIL_N(setting)("SHADE_DEBUG");
	char *end;
	unsigned long n;
	if (!v || !*v)
		return 0;
	n = strtoul(v, &end, 10);
	return (*end || n > 0xFFFFFFFFul) ? 0u : (uint32_t)n;
}

void CTIL_N(host_dx12p_say)(const char *s)
{
	if (s)
		fprintf(stderr, "%s\n", s);
}

static ID3D12Resource *so_make_uav_buffer(uint64_t bytes)
{
	D3D12_HEAP_PROPERTIES hp;
	D3D12_RESOURCE_DESC rd;
	ID3D12Resource *res = NULL;
	memset(&hp, 0, sizeof hp);
	hp.Type = D3D12_HEAP_TYPE_DEFAULT;
	memset(&rd, 0, sizeof rd);
	rd.Dimension = D3D12_RESOURCE_DIMENSION_BUFFER;
	rd.Width = (bytes + 255ull) & ~255ull;
	rd.Height = 1;
	rd.DepthOrArraySize = 1;
	rd.MipLevels = 1;
	rd.SampleDesc.Count = 1;
	rd.Layout = D3D12_TEXTURE_LAYOUT_ROW_MAJOR;
	rd.Flags = D3D12_RESOURCE_FLAG_ALLOW_UNORDERED_ACCESS;
	if (FAILED(ID3D12Device_CreateCommittedResource(
		    P.dev, &hp, D3D12_HEAP_FLAG_NONE, &rd,
		    D3D12_RESOURCE_STATE_COMMON, NULL,
		    &IID_ID3D12Resource, (void **)&res)))
		return NULL;
	return res;
}

uint64_t CTIL_N(host_dx12p_so_buf_make)(uint64_t bytes)
{
	uint32_t i;
	uint64_t sz = (bytes + 255ull) & ~255ull;
	if (!P.open || sz == 0)
		return 0;
	for (i = 0; i < PRESENT_SO_BUFS; i++) {
		if (!P.so_bufs[i].res) {
			ID3D12Resource *r = so_make_uav_buffer(sz);
			if (!r)
				return 0;
			P.so_bufs[i].res = r;
			P.so_bufs[i].gpu_va = ID3D12Resource_GetGPUVirtualAddress(r);
			P.so_bufs[i].sz = sz;
			P.so_bufs[i].state = D3D12_RESOURCE_STATE_COMMON;
			return P.so_bufs[i].gpu_va;
		}
	}
	return 0;
}

void CTIL_N(host_dx12p_so_buf_free)(uint64_t gpu_va)
{
	uint32_t i, s;
	ID3D12Resource *res = NULL;
	if (!gpu_va)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!P.open) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	for (i = 0; i < PRESENT_SO_BUFS; i++) {
		if (P.so_bufs[i].res && P.so_bufs[i].gpu_va == gpu_va) {
			res = P.so_bufs[i].res;
			P.so_bufs[i].res = NULL;
			P.so_bufs[i].gpu_va = 0;
			P.so_bufs[i].sz = 0;
			P.so_bufs[i].state = D3D12_RESOURCE_STATE_COMMON;
			for (s = 0; s < DX12P_IN_FLIGHT; s++)
				P.so_last_valid[s] = 0;
			break;
		}
	}
	if (!res) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	s = (P.recording || DX12P_IN_FLIGHT == 1u)
		? P.slot
		: (P.slot_fence_val[1u - P.slot] > P.slot_fence_val[P.slot] ? (1u - P.slot) : P.slot);
	if (P.recording || P.slot_fence_val[0] > 0 || P.slot_fence_val[1] > 0) {
		uint64_t epoch = gpu_timeline_defer_ticket(&P.tl, P.recording);
		if (dx12p_retire_enqueue_locked(epoch, DX12P_DEFER_RES, res)) {
			CTIL_N(dx12_cmd_unlock)();
			return;
		}
		struct dx12p_pool_entry *re = dx12p_retire_alloc_locked(s);
		if (re) {
			memset(re, 0, sizeof *re);
			re->res = res;
			CTIL_N(dx12_cmd_unlock)();
			return;
		}
		if (P.recording) {
			CTIL_N(dx12_cmd_unlock)();
			return;
		}
		CTIL_N(dx12_cmd_unlock)();
		CTIL_N(host_dx12p_wait)();
		CTIL_N(dx12_cmd_lock)();
		for (i = 0; i < DX12P_IN_FLIGHT; i++)
			drain_retire(i);
	}
	if (dx12p_retire_enqueue_locked(0u, DX12P_DEFER_RES, res)) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	CTIL_N(dx12_cmd_unlock)();
	ID3D12Resource_Release(res);
}

void CTIL_N(host_dx12p_so_barrier)(uint64_t gpu_va, uint32_t to_uav)
{
	uint32_t i;
	D3D12_RESOURCE_STATES want;
	if (!gpu_va)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.recording || !P.cl) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	want = (to_uav == 1u) ? D3D12_RESOURCE_STATE_UNORDERED_ACCESS
	     : (to_uav == 2u) ? D3D12_RESOURCE_STATE_NON_PIXEL_SHADER_RESOURCE
	     : (to_uav == 3u) ? D3D12_RESOURCE_STATE_COPY_SOURCE
	     : D3D12_RESOURCE_STATE_VERTEX_AND_CONSTANT_BUFFER;
	for (i = 0; i < PRESENT_SO_BUFS; i++) {
		if (P.so_bufs[i].res && P.so_bufs[i].gpu_va == gpu_va) {
			so_transition_locked(i, want);
			flush_pending_barriers();
			break;
		}
	}
	CTIL_N(dx12_cmd_unlock)();
}

uint32_t CTIL_N(host_dx12p_so_bind)(uint64_t b0, uint64_t b1, uint64_t b2, uint64_t b3, uint32_t param_off)
{
	uint64_t vas[4];
	uint32_t s, tbl, base, i, j;
	D3D12_RESOURCE_BARRIER bar;
	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.recording || !P.upload_buf || !P.srv_heap || !P.sampler_heap ||
	    P.smp_root_slot <= 1u || (uint64_t)param_off + 48u > P.upload_size) {
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!CTIL_N(dx12_cmd_has_graphics_rs_locked)((uint64_t)(uintptr_t)P.cl)) {
		CTIL_N(dx12_cmd_note_rs_drop_locked)("host_dx12p_so_bind", (uint64_t)(uintptr_t)P.cl);
		CTIL_N(dx12_cmd_unlock)();
		return 0;
	}
	if (!P.heaps_bound) {
		ID3D12DescriptorHeap *heaps[2];
		heaps[0] = P.srv_heap;
		heaps[1] = P.sampler_heap;
		dx12r_set_desc_heaps(P.cl, 2, heaps);
		P.heaps_bound = 1;
		dx12p_reset_bound_root_tables();
	}
	s = P.slot;
	if (!P.so_param_buf) {
		P.so_param_buf = so_make_uav_buffer(256u);
		if (!P.so_param_buf) {
			CTIL_N(dx12_cmd_unlock)();
			return 0;
		}
	}
	flush_pending_barriers();
	memset(&bar, 0, sizeof bar);
	bar.Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
	bar.Transition.pResource = P.so_param_buf;
	bar.Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
	bar.Transition.StateBefore = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	bar.Transition.StateAfter = D3D12_RESOURCE_STATE_COPY_DEST;
	dx12r_resource_barrier(P.cl, 1, &bar);
	dx12r_copy_buffer_region(P.cl, P.so_param_buf, 0, P.upload_buf, param_off, 48u);
	bar.Transition.StateBefore = D3D12_RESOURCE_STATE_COPY_DEST;
	bar.Transition.StateAfter = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
	dx12r_resource_barrier(P.cl, 1, &bar);
	if (P.ssbo_buf && P.ssbo_state != D3D12_RESOURCE_STATE_UNORDERED_ACCESS) {
		queue_transition_barrier(P.ssbo_buf, P.ssbo_state, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
		P.ssbo_state = D3D12_RESOURCE_STATE_UNORDERED_ACCESS;
		flush_pending_barriers();
	}

	vas[0] = b0; vas[1] = b1; vas[2] = b2; vas[3] = b3;
	for (i = 0; i < 4u; i++) {
		if (!vas[i])
			continue;
		for (j = 0; j < PRESENT_SO_BUFS; j++) {
			if (P.so_bufs[j].res && P.so_bufs[j].gpu_va == vas[i]) {
				if (P.so_bufs[j].state != D3D12_RESOURCE_STATE_UNORDERED_ACCESS)
					so_transition_locked(j, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
				break;
			}
		}
	}
	flush_pending_barriers();
	if (P.so_last_valid[s] && memcmp(P.so_last_buf[s], vas, sizeof vas) == 0) {
		tbl = P.so_last_tbl[s];
	} else {
		D3D12_UNORDERED_ACCESS_VIEW_DESC uav;
		if (P.so_uav_used[s] >= DX12P_SO_TABLES_PER_SLOT) {
			CTIL_N(dx12_cmd_unlock)();
			return 0;
		}
		tbl = P.so_uav_used[s]++;
		base = P.limits.images + P.limits.extra_srv + 16u + P.limits.extra_cbv +
		       (s * DX12P_SO_TABLES_PER_SLOT + tbl) * 16u;
		memset(&uav, 0, sizeof uav);
		uav.Format = DXGI_FORMAT_UNKNOWN;
		uav.ViewDimension = D3D12_UAV_DIMENSION_BUFFER;
		uav.Buffer.Flags = D3D12_BUFFER_UAV_FLAG_NONE;
		uav.Buffer.StructureByteStride = 4u;
		uav.Buffer.NumElements = 1u;
		for (i = 0; i < 16u; i++) {
			ID3D12Resource *res = NULL;
			uint32_t ne = 1u;
			if (i == 1u && P.ssbo_buf) {
				res = P.ssbo_buf;
				ne = P.limits.ssbo / 4u;
			} else if (i >= 8u && i < 12u && vas[i - 8u]) {
				for (j = 0; j < PRESENT_SO_BUFS; j++)
					if (P.so_bufs[j].res && P.so_bufs[j].gpu_va == vas[i - 8u]) {
						res = P.so_bufs[j].res;
						ne = (uint32_t)(P.so_bufs[j].sz / 4ull);
						break;
					}
			} else if (i == 12u) {
				res = P.so_param_buf;
				ne = 12u;
			}
			uav.Buffer.NumElements = ne;
			ID3D12Device_CreateUnorderedAccessView(
				P.dev, res, NULL, &uav, heap_cpu_at(P.srv_heap, P.srv_inc, base + i));
		}
		memcpy(P.so_last_buf[s], vas, sizeof vas);
		P.so_last_tbl[s] = tbl;
		P.so_last_valid[s] = 1;
	}
	base = P.limits.images + P.limits.extra_srv + 16u + P.limits.extra_cbv +
	       (s * DX12P_SO_TABLES_PER_SLOT + tbl) * 16u;
	{
		D3D12_GPU_DESCRIPTOR_HANDLE so_gpu = heap_gpu_at(P.srv_heap, P.srv_inc, base);
		dx12p_sync_bound_root_tables_locked();
		dx12r_set_gfx_root_desc_table(
			P.cl, P.smp_root_slot + 1u, so_gpu);
		P.bound_uav_gpu = so_gpu.ptr;
		P.bound_uav_slot = P.smp_root_slot + 1u;
	}
	CTIL_N(dx12_cmd_unlock)();
	return 1;
}

/* ---- Mesh Shader Pipeline & DispatchMesh (Tier 1, ID3D12Device2 + ID3D12GraphicsCommandList6) ---- */

struct dx12p_mesh_stream {
	uint64_t words[256];
	size_t size;
};

static int dx12p_mesh_stream_push(struct dx12p_mesh_stream *s, uint32_t subobj_type, const void *payload,
	size_t payload_size, size_t payload_align)
{
	uint8_t *base = (uint8_t *)s->words;
	size_t off = (s->size + (sizeof(void *) - 1u)) & ~(sizeof(void *) - 1u);
	size_t val_off, end;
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

uint32_t CTIL_N(host_dx12p_mesh_supported)(void)
{
	return (P.open && P.mesh_shader && P.dev2 && P.cl6[0]) ? 1u : 0u;
}

uint64_t CTIL_N(host_dx12p_mesh_pipeline)(uint64_t as_ptr, uint32_t as_len, uint64_t ms_ptr, uint32_t ms_len,
	uint64_t ps_ptr, uint32_t ps_len, uint32_t rt_fmt, uint32_t ds_fmt, uint32_t flags)
{
	struct dx12p_mesh_stream st;
	D3D12_PIPELINE_STATE_STREAM_DESC sd;
	D3D12_SHADER_BYTECODE as_bc, ms_bc, ps_bc;
	D3D12_BLEND_DESC blend;
	D3D12_RASTERIZER_DESC rast;
	D3D12_DEPTH_STENCIL_DESC ds;
	struct D3D12_RT_FORMAT_ARRAY rt_fmts;
	DXGI_FORMAT dsv_fmt = (DXGI_FORMAT)ds_fmt;
	DXGI_SAMPLE_DESC samp;
	uint32_t sample_mask = 0xFFFFFFFFu;
	ID3D12PipelineState *pso = NULL;
	void *as_owned = NULL, *ms_owned = NULL, *ps_owned = NULL;
	HRESULT hr;

	if (!P.open || !P.mesh_shader || !P.dev2 || !P.root_sig || !ms_ptr || ms_len == 0u || !ps_ptr || ps_len == 0u)
		return 0;
	memset(&st, 0, sizeof st);
	memset(&blend, 0, sizeof blend);
	blend.RenderTarget[0].RenderTargetWriteMask = D3D12_COLOR_WRITE_ENABLE_ALL;
	memset(&rast, 0, sizeof rast);
	rast.FillMode = D3D12_FILL_MODE_SOLID;
	rast.CullMode = D3D12_CULL_MODE_NONE;
	rast.FrontCounterClockwise = TRUE;
	rast.DepthClipEnable = TRUE;
	memset(&ds, 0, sizeof ds);
	ds.DepthEnable = (ds_fmt && (flags & 1u)) ? TRUE : FALSE;
	ds.DepthWriteMask = (ds_fmt && (flags & 2u)) ? D3D12_DEPTH_WRITE_MASK_ALL : D3D12_DEPTH_WRITE_MASK_ZERO;
	ds.DepthFunc = D3D12_COMPARISON_FUNC_LESS_EQUAL;
	memset(&rt_fmts, 0, sizeof rt_fmts);
	rt_fmts.NumRenderTargets = rt_fmt ? 1u : 0u;
	rt_fmts.RTFormats[0] = (DXGI_FORMAT)rt_fmt;
	samp.Count = 1u;
	samp.Quality = 0u;

	if (dx12p_mesh_stream_push(&st, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_ROOT_SIGNATURE,
				   &P.root_sig, sizeof P.root_sig, sizeof(void *)) != 0)
		return 0;
	if (as_ptr && as_len > 0u) {
		as_bc.pShaderBytecode = CTIL_N(dx12_sign_dxil)((const void *)(uintptr_t)as_ptr, as_len, &as_owned);
		as_bc.BytecodeLength = (SIZE_T)as_len;
		if (dx12p_mesh_stream_push(&st, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_AS,
					   &as_bc, sizeof as_bc, sizeof(void *)) != 0)
			goto mesh_fail;
	}
	ms_bc.pShaderBytecode = CTIL_N(dx12_sign_dxil)((const void *)(uintptr_t)ms_ptr, ms_len, &ms_owned);
	ms_bc.BytecodeLength = (SIZE_T)ms_len;
	if (dx12p_mesh_stream_push(&st, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_MS,
				   &ms_bc, sizeof ms_bc, sizeof(void *)) != 0)
		goto mesh_fail;
	ps_bc.pShaderBytecode = CTIL_N(dx12_sign_dxil)((const void *)(uintptr_t)ps_ptr, ps_len, &ps_owned);
	ps_bc.BytecodeLength = (SIZE_T)ps_len;
	if (dx12p_mesh_stream_push(&st, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_PS,
				   &ps_bc, sizeof ps_bc, sizeof(void *)) != 0)
		goto mesh_fail;
	if (dx12p_mesh_stream_push(&st, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_BLEND,
				   &blend, sizeof blend, sizeof(uint32_t)) != 0 ||
	    dx12p_mesh_stream_push(&st, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_SAMPLE_MASK,
				   &sample_mask, sizeof sample_mask, sizeof(uint32_t)) != 0 ||
	    dx12p_mesh_stream_push(&st, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_RASTERIZER,
				   &rast, sizeof rast, sizeof(uint32_t)) != 0 ||
	    dx12p_mesh_stream_push(&st, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_DEPTH_STENCIL,
				   &ds, sizeof ds, sizeof(uint32_t)) != 0 ||
	    dx12p_mesh_stream_push(&st, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_RENDER_TARGET_FORMATS,
				   &rt_fmts, sizeof rt_fmts, sizeof(uint32_t)) != 0 ||
	    dx12p_mesh_stream_push(&st, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_DEPTH_STENCIL_FORMAT,
				   &dsv_fmt, sizeof dsv_fmt, sizeof(uint32_t)) != 0 ||
	    dx12p_mesh_stream_push(&st, D3D12_PIPELINE_STATE_SUBOBJECT_TYPE_SAMPLE_DESC,
				   &samp, sizeof samp, sizeof(uint32_t)) != 0)
		goto mesh_fail;

	sd.SizeInBytes = (SIZE_T)st.size;
	sd.pPipelineStateSubobjectStream = st.words;
	hr = ID3D12Device2_CreatePipelineState(P.dev2, &sd, &IID_ID3D12PipelineState, (void **)&pso);
	free(as_owned);
	free(ms_owned);
	free(ps_owned);
	if (FAILED(hr) || !pso) {
		fprintf(stderr, CTIL_NAME ": CreatePipelineState(mesh) failed (HRESULT 0x%08lX)\n", (unsigned long)hr);
		return 0;
	}
	return (uint64_t)(uintptr_t)pso;
mesh_fail:
	free(as_owned);
	free(ms_owned);
	free(ps_owned);
	return 0;
}

void CTIL_N(host_dx12p_mesh_pipeline_free)(uint64_t pso)
{
	if (!pso)
		return;
	dx12r_drain_before_release();
	ID3D12PipelineState_Release((ID3D12PipelineState *)(uintptr_t)pso);
}

void CTIL_N(host_dx12p_dispatch_mesh)(uint64_t pso, uint32_t gx, uint32_t gy, uint32_t gz)
{
	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.mesh_shader || !P.recording || !P.cl || !P.cl6[P.slot] || !pso || !gx || !gy || !gz) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	CTIL_N(dx12_cmd_set_pso_locked)(P.cl, pso);
	CTIL_N(dx12p_flush_barriers_for_cmd)(P.cl);
	(void)async_rec_drain(&P.rec_q);
	ID3D12GraphicsCommandList6_DispatchMesh(P.cl6[P.slot], gx, gy, gz);
	CTIL_N(dx12_cmd_unlock)();
}

static uint32_t dx12p_pbuf_find_id(uint64_t handle)
{
	uint32_t i;
	if (!handle)
		return 0u;
	for (i = 0u; i < PBUF_POOL_MAX_ENTRIES; i++) {
		if (P.pbuf_pool.entries[i].active && P.pbuf_pool.entries[i].handle == handle)
			return i + 1u;
	}
	return 0u;
}

uint32_t CTIL_N(host_dx12p_pbuf_supported_p)(void)
{
	return (P.open && P.dev != NULL && P.upload_buf != NULL) ? 1u : 0u;
}

uint64_t CTIL_N(host_dx12p_pbuf_alloc)(uint32_t bytes)
{
	ID3D12Resource *res = NULL;
	uint64_t va;
	uint32_t id;
	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.dev || bytes == 0u || (uint64_t)bytes > P.pbuf_pool.budget_bytes) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	if (P.fence)
		gpu_timeline_note_completed(&P.tl, ID3D12Fence_GetCompletedValue(P.fence));
	pbuf_pool_drain(&P.pbuf_pool, gpu_timeline_completed(&P.tl), dx12p_pbuf_destroy_cb, NULL);
	if (P.pbuf_pool.live_count >= PBUF_POOL_MAX_ENTRIES ||
	    (uint64_t)bytes > P.pbuf_pool.budget_bytes - P.pbuf_pool.live_bytes) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	if (create_committed_buf((UINT64)bytes, D3D12_HEAP_TYPE_DEFAULT, D3D12_RESOURCE_STATE_COMMON, &res) != 0 || !res) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	va = (uint64_t)ID3D12Resource_GetGPUVirtualAddress(res);
	if (va == 0u) {
		ID3D12Resource_Release(res);
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	id = pbuf_pool_alloc(&P.pbuf_pool, (uint64_t)(uintptr_t)res, (uint64_t)bytes, 0u, va, 0u, NULL, NULL, 0u);
	if (id == 0u) {
		ID3D12Resource_Release(res);
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	CTIL_N(dx12_cmd_unlock)();
	return (uint64_t)(uintptr_t)res;
}

void CTIL_N(host_dx12p_pbuf_free)(uint64_t handle)
{
	uint32_t id;
	uint64_t epoch;
	if (!handle)
		return;
	CTIL_N(dx12_cmd_lock)();
	if (!P.open) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	id = dx12p_pbuf_find_id(handle);
	if (id == 0u) {
		CTIL_N(dx12_cmd_unlock)();
		return;
	}
	epoch = gpu_timeline_defer_ticket(&P.tl, P.recording);
	if (!pbuf_pool_free(&P.pbuf_pool, id, epoch)) {
		if (P.fence)
			gpu_timeline_note_completed(&P.tl, ID3D12Fence_GetCompletedValue(P.fence));
		pbuf_pool_drain(&P.pbuf_pool, gpu_timeline_completed(&P.tl), dx12p_pbuf_destroy_cb, NULL);
		if (!pbuf_pool_free(&P.pbuf_pool, id, epoch)) {
			struct pbuf_entry *e = &P.pbuf_pool.entries[id - 1u];
			uint64_t bh = e->handle, bsz = e->size;
			if (dx12p_retire_enqueue_locked(epoch, DX12P_DEFER_PBUF, (void *)(uintptr_t)bh)) {
				pbuf_pool_lru_unlink(&P.pbuf_pool, id);
				if (P.pbuf_pool.live_bytes >= bsz)
					P.pbuf_pool.live_bytes -= bsz;
				else
					P.pbuf_pool.live_bytes = 0u;
				if (P.pbuf_pool.live_count > 0u)
					P.pbuf_pool.live_count--;
				memset(e, 0, sizeof *e);
			}
		}
	}
	CTIL_N(dx12_cmd_unlock)();
}

uint32_t CTIL_N(host_dx12p_pbuf_patch)(uint64_t handle, uint32_t dst_off, uint32_t upload_off, uint32_t bytes)
{
	uint32_t id;
	struct pbuf_entry *e;
	ID3D12Resource *res;
	D3D12_RESOURCE_STATES before;
	CTIL_N(dx12_cmd_lock)();
	if (!P.open || !P.recording || !P.cl || !P.upload_buf || !handle || bytes == 0u) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	id = dx12p_pbuf_find_id(handle);
	if (id == 0u) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	e = &P.pbuf_pool.entries[id - 1u];
	if ((uint64_t)dst_off + bytes > e->size || (uint64_t)upload_off + bytes > P.upload_size) {
		CTIL_N(dx12_cmd_unlock)();
		return 0u;
	}
	res = (ID3D12Resource *)(uintptr_t)handle;
	before = e->slab_idx ? D3D12_RESOURCE_STATE_GENERIC_READ : D3D12_RESOURCE_STATE_COMMON;
	queue_transition_barrier(res, before, D3D12_RESOURCE_STATE_COPY_DEST);
	flush_pending_barriers();
	dx12r_copy_buffer_region(P.cl, res, dst_off, P.upload_buf, upload_off, bytes);
	queue_transition_barrier(res, D3D12_RESOURCE_STATE_COPY_DEST, D3D12_RESOURCE_STATE_GENERIC_READ);
	flush_pending_barriers();
	e->slab_idx = 1u;
	pbuf_pool_touch(&P.pbuf_pool, id);
	CTIL_N(dx12_cmd_unlock)();
	return 1u;
}

uint64_t CTIL_N(host_dx12p_pbuf_gpu_va)(uint64_t handle)
{
	uint32_t id;
	uint64_t va = 0u;
	CTIL_N(dx12_cmd_lock)();
	id = dx12p_pbuf_find_id(handle);
	if (id != 0u)
		va = P.pbuf_pool.entries[id - 1u].slab_off;
	CTIL_N(dx12_cmd_unlock)();
	return va;
}
