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

/* Diagnostics and monotonic clock */
int32_t CTIL_N(host_d3dkmt_last_status)(void);
uint32_t CTIL_N(host_d3dkmt_last_error)(void);
uint32_t CTIL_N(host_d3dkmt_last_bytes)(void);
uint64_t CTIL_N(host_d3dkmt_now_ns)(void);

#endif
