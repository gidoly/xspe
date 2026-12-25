/* d3dkmt.h - the d3dkmt resolute: shared Windows WDDM D3DKMT user-mode interface (d3dkmt.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Generic across WDDM vendors (NVIDIA d3dkmt_nv, future AMD, Intel, Matrox): talks to gdi32.dll's
 * D3DKMT thunks through LoadLibraryA/GetProcAddress using a single 64 KiB static packet buffer with
 * zero per-call heap allocations. Vendor-specific additions (e.g. d3dkmt_nv) share this packet block
 * via CTIL_N(d3dkmt_arg_at) and CTIL_N(d3dkmt_set_last). Off Windows, open returns 0 and status calls
 * answer STATUS_NOT_SUPPORTED (0xC00000BB).
 */
#ifndef CTIL_D3DKMT_H
#define CTIL_D3DKMT_H

#include <stdint.h>

#include "ctilrt.h"

/* Shared helpers for sibling vendor WDDM resolutes (d3dkmt_nv, etc.) */
unsigned char *CTIL_N(d3dkmt_arg_at)(uint32_t off, uint32_t bytes);
void CTIL_N(d3dkmt_set_last)(int32_t nt_status, uint32_t win32_err, uint32_t ioctl_bytes);

/* 64 KiB aligned argument/escape block */
void CTIL_N(host_d3dkmt_arg_clear)(void);
void CTIL_N(host_d3dkmt_arg_set8)(uint32_t off, uint8_t v);
void CTIL_N(host_d3dkmt_arg_set16)(uint32_t off, uint16_t v);
void CTIL_N(host_d3dkmt_arg_set32)(uint32_t off, uint32_t v);
void CTIL_N(host_d3dkmt_arg_set64)(uint32_t off, uint64_t v);
uint8_t CTIL_N(host_d3dkmt_arg_get8)(uint32_t off);
uint16_t CTIL_N(host_d3dkmt_arg_get16)(uint32_t off);
uint32_t CTIL_N(host_d3dkmt_arg_get32)(uint32_t off);
uint64_t CTIL_N(host_d3dkmt_arg_get64)(uint32_t off);
uint64_t CTIL_N(host_d3dkmt_arg_addr)(uint32_t off);
uint32_t CTIL_N(host_d3dkmt_arg_is)(uint32_t off, const char *text);
void CTIL_N(host_d3dkmt_say_arg)(uint32_t off, uint32_t max_bytes);

/* Enumerate WDDM adapters matching PCI VENDOR_ID (0 = any, 0x10DE NVIDIA, 0x1002 AMD, 0x8086 Intel,
 * 0x102B Matrox) at CTIL_ENV("D3DKMT_ADAPTER") index -> hAdapter or 0 */
uint32_t CTIL_N(host_d3dkmt_open)(uint32_t vendor_id);
void CTIL_N(host_d3dkmt_close)(uint32_t h_adapter);

/* Cached adapter identity after open */
uint32_t CTIL_N(host_d3dkmt_adapter_luid_lo)(void);
int32_t CTIL_N(host_d3dkmt_adapter_luid_hi)(void);
uint32_t CTIL_N(host_d3dkmt_adapter_vendor)(void);
uint32_t CTIL_N(host_d3dkmt_adapter_device)(void);
uint32_t CTIL_N(host_d3dkmt_adapter_subsys)(void);
uint32_t CTIL_N(host_d3dkmt_adapter_rev)(void);
uint32_t CTIL_N(host_d3dkmt_adapter_bustype)(void);

/* D3DKMT thunks returning NTSTATUS (0 = STATUS_SUCCESS, < 0 on failure) or handle (0 = none) */
int32_t CTIL_N(host_d3dkmt_query_adapter_info)(uint32_t h_adapter, uint32_t qai_type, uint32_t off, uint32_t size);
uint32_t CTIL_N(host_d3dkmt_create_device)(uint32_t h_adapter);
int32_t CTIL_N(host_d3dkmt_destroy_device)(uint32_t h_device);
int32_t CTIL_N(host_d3dkmt_escape)(uint32_t h_adapter, uint32_t h_device, uint32_t h_context, uint32_t esc_type,
				     uint32_t flags, uint32_t off, uint32_t size);

/* WDDM 2.x/3.x execution, paging, GPU VA, sysmem allocation, monitored fence, and command submission */
uint32_t CTIL_N(host_d3dkmt_create_context_virtual)(uint32_t h_device, uint32_t node_ordinal, uint32_t engine_affinity,
						    uint32_t flags, uint32_t pdd_off, uint32_t pdd_size);
uint32_t CTIL_N(host_d3dkmt_create_context_virtual_hint)(uint32_t h_device, uint32_t node_ordinal,
							 uint32_t engine_affinity, uint32_t flags,
							 uint32_t client_hint, uint32_t pdd_off, uint32_t pdd_size);
int32_t CTIL_N(host_d3dkmt_destroy_context)(uint32_t h_context);
int32_t CTIL_N(host_d3dkmt_create_hw_queue)(uint32_t h_hw_context, uint32_t flags, uint32_t pdd_off, uint32_t pdd_size,
					      uint32_t out_off);
int32_t CTIL_N(host_d3dkmt_destroy_hw_queue)(uint32_t h_hw_queue);
int32_t CTIL_N(host_d3dkmt_create_paging_queue)(uint32_t h_device, uint32_t priority, uint32_t phys_idx,
						uint32_t out_off);
int32_t CTIL_N(host_d3dkmt_destroy_paging_queue)(uint32_t h_paging_queue);
int32_t CTIL_N(host_d3dkmt_create_monitored_fence)(uint32_t h_device, uint64_t initial_val, uint32_t engine_affinity,
						   uint32_t flags, uint32_t out_off);
int32_t CTIL_N(host_d3dkmt_destroy_sync_object)(uint32_t h_sync);
int32_t CTIL_N(host_d3dkmt_signal_from_cpu)(uint32_t h_device, uint32_t h_sync, uint64_t fence_val, uint32_t flags);
int32_t CTIL_N(host_d3dkmt_wait_from_cpu)(uint32_t h_device, uint32_t h_sync, uint64_t fence_val, uint32_t flags);
int32_t CTIL_N(host_d3dkmt_wait_from_cpu_timeout)(uint32_t h_device, uint32_t h_sync, uint64_t fence_val,
						    uint32_t flags, uint32_t timeout_ms);
int32_t CTIL_N(host_d3dkmt_signal_from_gpu)(uint32_t h_context, uint32_t h_sync, uint64_t fence_val);
int32_t CTIL_N(host_d3dkmt_wait_from_gpu)(uint32_t h_context, uint32_t h_sync, uint64_t fence_val);
int32_t CTIL_N(host_d3dkmt_reserve_gpu_va)(uint32_t h_paging_or_adapter, uint64_t base_va, uint64_t min_va,
					     uint64_t max_va, uint64_t size, uint32_t out_off);
int32_t CTIL_N(host_d3dkmt_map_gpu_va)(uint32_t h_paging_queue, uint32_t h_alloc, uint64_t offset_pages,
					 uint64_t size_pages, uint64_t protection, uint32_t out_off);
int32_t CTIL_N(host_d3dkmt_free_gpu_va)(uint32_t h_adapter, uint64_t base_va, uint64_t size);
uint32_t CTIL_N(host_d3dkmt_create_alloc_sysmem)(uint32_t h_device, uint64_t size_bytes, uint32_t out_cpu_va_off);
uint32_t CTIL_N(host_d3dkmt_create_alloc2_pdd)(uint32_t h_device, uint32_t flags, uint32_t pdd_off, uint32_t pdd_size);
int32_t CTIL_N(host_d3dkmt_destroy_alloc_sysmem)(uint32_t h_device, uint32_t h_alloc, uint64_t cpu_va);
int32_t CTIL_N(host_d3dkmt_lock2)(uint32_t h_device, uint32_t h_alloc, uint32_t flags, uint32_t out_cpu_va_off);
int32_t CTIL_N(host_d3dkmt_unlock2)(uint32_t h_device, uint32_t h_alloc);
int32_t CTIL_N(host_d3dkmt_make_resident)(uint32_t h_paging_queue, uint32_t allocs_off, uint32_t count,
					    uint32_t flags, uint32_t out_off);
int32_t CTIL_N(host_d3dkmt_evict)(uint32_t h_device, uint32_t allocs_off, uint32_t count, uint32_t flags);
uint64_t CTIL_N(host_d3dkmt_read_u64)(uint64_t cpu_va);
uint32_t CTIL_N(host_d3dkmt_read_u32)(uint64_t cpu_va);
void CTIL_N(host_d3dkmt_write_u32)(uint64_t cpu_va, uint32_t val);
void CTIL_N(host_d3dkmt_read_mem)(uint32_t arg_off, uint64_t src_cpu_va, uint32_t bytes);
void CTIL_N(host_d3dkmt_write_mem)(uint64_t dst_cpu_va, uint32_t arg_off, uint32_t bytes);
void CTIL_N(host_d3dkmt_copy_from_guest)(uint64_t dst_cpu_va, uint32_t ea, uint32_t bytes);
void CTIL_N(host_d3dkmt_copy_to_guest)(uint32_t ea, uint64_t src_cpu_va, uint32_t bytes);
uint32_t CTIL_N(host_d3dkmt_current_pid)(void);
int32_t CTIL_N(host_d3dkmt_submit_command)(uint64_t commands_va, uint32_t command_len, uint32_t flags,
					     uint32_t h_context, uint32_t pdd_off, uint32_t pdd_size);
int32_t CTIL_N(host_d3dkmt_submit_command_to_hw_queue)(uint32_t h_hw_queue, uint64_t fence_id, uint64_t cmd_va,
						       uint32_t cmd_len, uint32_t pdd_off, uint32_t pdd_size);
/* Direct kernel vsync and raster scanline (D3DKMTWaitForVerticalBlankEvent, D3DKMTGetScanLine) */
int32_t CTIL_N(host_d3dkmt_wait_vblank)(uint32_t h_adapter, uint32_t h_device, uint32_t vidpn_source_id);
int32_t CTIL_N(host_d3dkmt_get_scanline)(uint32_t h_adapter, uint32_t vidpn_source_id, uint32_t out_off);

/* Diagnostics and monotonic clock */
int32_t CTIL_N(host_d3dkmt_last_status)(void);
uint32_t CTIL_N(host_d3dkmt_last_error)(void);
uint32_t CTIL_N(host_d3dkmt_last_bytes)(void);
uint64_t CTIL_N(host_d3dkmt_now_ns)(void);

#endif
