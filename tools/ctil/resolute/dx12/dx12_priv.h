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

extern ID3D12Device *CTIL_N(dx12_device);
extern ID3D12PipelineLibrary *CTIL_N(dx12_pso_lib);
extern int CTIL_N(dx12_pso_lib_dirty);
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
void CTIL_N(dx12_guard_drops_reset)(void);
uint32_t CTIL_N(dx12_guard_drops_count)(void);
void CTIL_N(dx12_guard_drops_report)(void);
void CTIL_N(dx12p_flush_barriers_for_cmd)(ID3D12GraphicsCommandList *cl);
int CTIL_N(dx12p_rtv_handle_live)(uint64_t handle);
int CTIL_N(dx12p_dsv_handle_live)(uint64_t handle);

#endif
