/* d3dkmt_nv.h - the d3dkmt_nv resolute: direct NVIDIA WDDM D3DKMT interface on Windows (d3dkmt_nv.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Talks directly to gdi32.dll's D3DKMT user-mode kernel thunks and (optionally) \\.\NvAdminDevice
 * using a 64 KiB static argument/escape buffer with no per-call heap allocation. Clean-room
 * wire envelopes and opcodes follow [NVDRIVER-WIN] (src/common/abi/src/wddm.rs). Off Windows, open
 * returns 0 and status calls answer STATUS_NOT_SUPPORTED (0xC00000BB).
 */
#ifndef CTIL_D3DKMT_NV_H
#define CTIL_D3DKMT_NV_H

#include <stdint.h>

#include "ctilrt.h"

/* 64 KiB aligned argument/escape block (fits UMDRIVERPRIVATE 0xCDF8 and all WDDM escapes) */
void CTIL_N(host_d3dkmt_nv_arg_clear)(void);
void CTIL_N(host_d3dkmt_nv_arg_set8)(uint32_t off, uint8_t v);
void CTIL_N(host_d3dkmt_nv_arg_set16)(uint32_t off, uint16_t v);
void CTIL_N(host_d3dkmt_nv_arg_set32)(uint32_t off, uint32_t v);
void CTIL_N(host_d3dkmt_nv_arg_set64)(uint32_t off, uint64_t v);
uint8_t CTIL_N(host_d3dkmt_nv_arg_get8)(uint32_t off);
uint16_t CTIL_N(host_d3dkmt_nv_arg_get16)(uint32_t off);
uint32_t CTIL_N(host_d3dkmt_nv_arg_get32)(uint32_t off);
uint64_t CTIL_N(host_d3dkmt_nv_arg_get64)(uint32_t off);
uint64_t CTIL_N(host_d3dkmt_nv_arg_addr)(uint32_t off);
uint32_t CTIL_N(host_d3dkmt_nv_arg_is)(uint32_t off, const char *text);
void CTIL_N(host_d3dkmt_nv_say_arg)(uint32_t off, uint32_t max_bytes);

/* Enumerate WDDM adapters, pick the NVIDIA (0x10DE) adapter (or D3DKMT_NV_ADAPTER index): hAdapter or 0 */
uint32_t CTIL_N(host_d3dkmt_nv_open)(void);
void CTIL_N(host_d3dkmt_nv_close)(uint32_t h_adapter);

/* Cached adapter identity after open */
uint32_t CTIL_N(host_d3dkmt_nv_adapter_luid_lo)(void);
int32_t CTIL_N(host_d3dkmt_nv_adapter_luid_hi)(void);
uint32_t CTIL_N(host_d3dkmt_nv_adapter_vendor)(void);
uint32_t CTIL_N(host_d3dkmt_nv_adapter_device)(void);
uint32_t CTIL_N(host_d3dkmt_nv_adapter_subsys)(void);
uint32_t CTIL_N(host_d3dkmt_nv_adapter_rev)(void);
uint32_t CTIL_N(host_d3dkmt_nv_adapter_bustype)(void);

/* D3DKMT thunks returning NTSTATUS (0 = STATUS_SUCCESS, < 0 on failure) or handle (0 = none) */
int32_t CTIL_N(host_d3dkmt_nv_query_adapter_info)(uint32_t h_adapter, uint32_t qai_type, uint32_t off, uint32_t size);
uint32_t CTIL_N(host_d3dkmt_nv_create_device)(uint32_t h_adapter);
int32_t CTIL_N(host_d3dkmt_nv_destroy_device)(uint32_t h_device);
int32_t CTIL_N(host_d3dkmt_nv_escape)(uint32_t h_adapter, uint32_t h_device, uint32_t h_context, uint32_t flags,
					uint32_t off, uint32_t size);

/* Optional \\.\NvAdminDevice IOCTL channel (0x08DE0004 / 0x08DE0008): 1/0 open, 0/-1 ioctl */
uint32_t CTIL_N(host_d3dkmt_nv_admin_open)(void);
void CTIL_N(host_d3dkmt_nv_admin_close)(void);
int32_t CTIL_N(host_d3dkmt_nv_admin_ioctl)(uint32_t ioctl_code, uint32_t in_off, uint32_t in_size,
					     uint32_t out_off, uint32_t out_size);

/* Diagnostics and monotonic clock */
int32_t CTIL_N(host_d3dkmt_nv_last_status)(void);
uint32_t CTIL_N(host_d3dkmt_nv_last_error)(void);
uint32_t CTIL_N(host_d3dkmt_nv_last_bytes)(void);
uint64_t CTIL_N(host_d3dkmt_nv_now_ns)(void);

#endif
