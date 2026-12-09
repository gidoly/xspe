/* d3dkmt_nv.c - the d3dkmt_nv resolute: NVIDIA Windows D3DKMT \\.\NvAdminDevice backend.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Shares the static packet block and status tracking of tools/ctil/resolute/d3dkmt/d3dkmt.c.
 * NVIDIA-specific WDDM escape layouts and opcodes live in src/hostisa/d3dkmt/nv.lisp.
 */
#include <stdint.h>

#include "d3dkmt_nv.h"

#define D3DKMT_NV_STATUS_NOT_SUPPORTED ((int32_t)0xC00000BBu)

#if defined(_WIN32)
#define WIN32_LEAN_AND_MEAN
#include <windows.h>

static HANDLE admin_handle = INVALID_HANDLE_VALUE;

uint32_t CTIL_N(host_d3dkmt_nv_admin_open)(void)
{
	if (admin_handle != INVALID_HANDLE_VALUE)
		return 1u;
	admin_handle = CreateFileA("\\\\.\\NvAdminDevice", GENERIC_READ | GENERIC_WRITE,
				   FILE_SHARE_READ | FILE_SHARE_WRITE, NULL, OPEN_EXISTING, 0, NULL);
	if (admin_handle == INVALID_HANDLE_VALUE) {
		CTIL_N(d3dkmt_set_last)(CTIL_N(host_d3dkmt_last_status)(), (uint32_t)GetLastError(),
					CTIL_N(host_d3dkmt_last_bytes)());
		return 0u;
	}
	CTIL_N(d3dkmt_set_last)(CTIL_N(host_d3dkmt_last_status)(), 0u, CTIL_N(host_d3dkmt_last_bytes)());
	return 1u;
}

void CTIL_N(host_d3dkmt_nv_admin_close)(void)
{
	if (admin_handle != INVALID_HANDLE_VALUE) {
		CloseHandle(admin_handle);
		admin_handle = INVALID_HANDLE_VALUE;
	}
}

int32_t CTIL_N(host_d3dkmt_nv_admin_ioctl)(uint32_t ioctl_code, uint32_t in_off, uint32_t in_size,
					     uint32_t out_off, uint32_t out_size)
{
	unsigned char *in_p = CTIL_N(d3dkmt_arg_at)(in_off, in_size);
	unsigned char *out_p = CTIL_N(d3dkmt_arg_at)(out_off, out_size);
	DWORD ret = 0;
	if (admin_handle == INVALID_HANDLE_VALUE) {
		CTIL_N(d3dkmt_set_last)(CTIL_N(host_d3dkmt_last_status)(), (uint32_t)ERROR_INVALID_HANDLE, 0u);
		return -1;
	}
	if (!DeviceIoControl(admin_handle, (DWORD)ioctl_code, in_p, (DWORD)in_size, out_p, (DWORD)out_size, &ret,
			     NULL)) {
		CTIL_N(d3dkmt_set_last)(CTIL_N(host_d3dkmt_last_status)(), (uint32_t)GetLastError(), (uint32_t)ret);
		return -1;
	}
	CTIL_N(d3dkmt_set_last)(CTIL_N(host_d3dkmt_last_status)(), 0u, (uint32_t)ret);
	return 0;
}
#else
uint32_t CTIL_N(host_d3dkmt_nv_admin_open)(void)
{
	CTIL_N(d3dkmt_set_last)(D3DKMT_NV_STATUS_NOT_SUPPORTED, 0u, 0u);
	return 0u;
}

void CTIL_N(host_d3dkmt_nv_admin_close)(void) {}

int32_t CTIL_N(host_d3dkmt_nv_admin_ioctl)(uint32_t ioctl_code, uint32_t in_off, uint32_t in_size,
					     uint32_t out_off, uint32_t out_size)
{
	(void)ioctl_code;
	(void)CTIL_N(d3dkmt_arg_at)(in_off, in_size);
	(void)CTIL_N(d3dkmt_arg_at)(out_off, out_size);
	CTIL_N(d3dkmt_set_last)(D3DKMT_NV_STATUS_NOT_SUPPORTED, 0u, 0u);
	return -1;
}
#endif
