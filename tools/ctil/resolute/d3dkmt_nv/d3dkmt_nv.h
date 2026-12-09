/* d3dkmt_nv.h - the d3dkmt_nv resolute: NVIDIA Windows D3DKMT extensions (d3dkmt_nv.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Layered on top of tools/ctil/resolute/d3dkmt (d3dkmt.h): provides NVIDIA-specific Windows driver
 * channels such as \\.\NvAdminDevice IOCTLs ([NVDRIVER-WIN] src/common/abi/src/wddm.rs).
 */
#ifndef CTIL_D3DKMT_NV_H
#define CTIL_D3DKMT_NV_H

#include <stdint.h>

#include "ctilrt.h"
#include "d3dkmt.h"

/* Optional \\.\NvAdminDevice IOCTL channel (0x08DE0004 / 0x08DE0008): 1/0 open, 0/-1 ioctl */
uint32_t CTIL_N(host_d3dkmt_nv_admin_open)(void);
void CTIL_N(host_d3dkmt_nv_admin_close)(void);
int32_t CTIL_N(host_d3dkmt_nv_admin_ioctl)(uint32_t ioctl_code, uint32_t in_off, uint32_t in_size,
					     uint32_t out_off, uint32_t out_size);

#endif
