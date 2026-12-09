/* d3dkmt_nv.c - the d3dkmt_nv resolute: Win32 D3DKMT (gdi32.dll) + NvAdminDevice backend.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Implements the WDDM D3DKMT user-mode thunks dynamically via LoadLibraryA("gdi32.dll") and
 * GetProcAddress so no WDK headers or import libraries are required. Clean-room NVIDIA WDDM
 * escape layouts and opcodes are specified in src/isa/sm89/kmd.lisp ([NVDRIVER-WIN]).
 */
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "d3dkmt_nv.h"
#include "unix.h"

#define D3DKMT_NV_ARG_BYTES 65536u
#define D3DKMT_NV_MAX_ADAPTERS 32u
#define D3DKMT_NV_STATUS_NOT_SUPPORTED ((int32_t)0xC00000BBu)
#define D3DKMT_NV_STATUS_NO_SUCH_DEVICE ((int32_t)0xC000000Eu)
#define D3DKMT_NV_STATUS_INVALID_PARAM ((int32_t)0xC000000Du)

/* 8-byte aligned static argument and escape packet buffer (zero per-call heap allocations) */
static union {
	unsigned char b[D3DKMT_NV_ARG_BYTES];
	uint64_t align;
} nv_block;
#define nv_arg nv_block.b

static int32_t last_nt_status;
static uint32_t last_win32_err;
static uint32_t last_ioctl_bytes;
static uint32_t cached_luid_lo;
static int32_t cached_luid_hi;
static uint32_t cached_vendor;
static uint32_t cached_device;
static uint32_t cached_subsys;
static uint32_t cached_rev;
static uint32_t cached_bustype;

static unsigned char *nv_arg_at(uint32_t off, uint32_t bytes)
{
	if (off > D3DKMT_NV_ARG_BYTES || bytes > D3DKMT_NV_ARG_BYTES - off) {
		CTIL_N(trap)("an argument block access past its 65536 bytes", "d3dkmt_nv");
		return nv_arg;
	}
	return nv_arg + off;
}

void CTIL_N(host_d3dkmt_nv_arg_clear)(void) { memset(nv_arg, 0, D3DKMT_NV_ARG_BYTES); }

void CTIL_N(host_d3dkmt_nv_arg_set8)(uint32_t off, uint8_t v) { *nv_arg_at(off, 1) = v; }

void CTIL_N(host_d3dkmt_nv_arg_set16)(uint32_t off, uint16_t v) { memcpy(nv_arg_at(off, 2), &v, 2); }

void CTIL_N(host_d3dkmt_nv_arg_set32)(uint32_t off, uint32_t v) { memcpy(nv_arg_at(off, 4), &v, 4); }

void CTIL_N(host_d3dkmt_nv_arg_set64)(uint32_t off, uint64_t v) { memcpy(nv_arg_at(off, 8), &v, 8); }

uint8_t CTIL_N(host_d3dkmt_nv_arg_get8)(uint32_t off) { return *nv_arg_at(off, 1); }

uint16_t CTIL_N(host_d3dkmt_nv_arg_get16)(uint32_t off)
{
	uint16_t v;
	memcpy(&v, nv_arg_at(off, 2), 2);
	return v;
}

uint32_t CTIL_N(host_d3dkmt_nv_arg_get32)(uint32_t off)
{
	uint32_t v;
	memcpy(&v, nv_arg_at(off, 4), 4);
	return v;
}

uint64_t CTIL_N(host_d3dkmt_nv_arg_get64)(uint32_t off)
{
	uint64_t v;
	memcpy(&v, nv_arg_at(off, 8), 8);
	return v;
}

uint64_t CTIL_N(host_d3dkmt_nv_arg_addr)(uint32_t off) { return (uint64_t)(uintptr_t)nv_arg_at(off, 0); }

uint32_t CTIL_N(host_d3dkmt_nv_arg_is)(uint32_t off, const char *text)
{
	size_t n = strlen(text);
	unsigned char *p = nv_arg_at(off, (uint32_t)n + 1u);
	return memcmp(p, text, n) == 0 && p[n] == 0;
}

void CTIL_N(host_d3dkmt_nv_say_arg)(uint32_t off, uint32_t max_bytes)
{
	unsigned char *p = nv_arg_at(off, max_bytes);
	char text[512];
	uint32_t cap = max_bytes < (uint32_t)(sizeof text - 1) ? max_bytes : (uint32_t)(sizeof text - 1);
	uint32_t i = 0;
	while (i < cap && p[i] != 0)
		i++;
	memcpy(text, p, i);
	text[i] = 0;
	CTIL_N(host_write_string)(text);
}

uint32_t CTIL_N(host_d3dkmt_nv_adapter_luid_lo)(void) { return cached_luid_lo; }
int32_t CTIL_N(host_d3dkmt_nv_adapter_luid_hi)(void) { return cached_luid_hi; }
uint32_t CTIL_N(host_d3dkmt_nv_adapter_vendor)(void) { return cached_vendor; }
uint32_t CTIL_N(host_d3dkmt_nv_adapter_device)(void) { return cached_device; }
uint32_t CTIL_N(host_d3dkmt_nv_adapter_subsys)(void) { return cached_subsys; }
uint32_t CTIL_N(host_d3dkmt_nv_adapter_rev)(void) { return cached_rev; }
uint32_t CTIL_N(host_d3dkmt_nv_adapter_bustype)(void) { return cached_bustype; }
int32_t CTIL_N(host_d3dkmt_nv_last_status)(void) { return last_nt_status; }
uint32_t CTIL_N(host_d3dkmt_nv_last_error)(void) { return last_win32_err; }
uint32_t CTIL_N(host_d3dkmt_nv_last_bytes)(void) { return last_ioctl_bytes; }

#if defined(_WIN32)
#define WIN32_LEAN_AND_MEAN
#include <windows.h>

/* D3DKMT user-mode ABI structs matching Windows WDK d3dkmthk.h on x86_64/Win32 */
struct nv_d3dkmt_adapterinfo {
	uint32_t h_adapter;
	uint32_t luid_low;
	int32_t luid_high;
	uint32_t num_of_sources;
	uint32_t b_precise_present_preferred;
};

struct nv_d3dkmt_enumadapters2 {
	uint32_t num_adapters;
	uint32_t pad0;
	struct nv_d3dkmt_adapterinfo *p_adapters;
};

struct nv_d3dkmt_closeadapter {
	uint32_t h_adapter;
};

struct nv_d3dkmt_queryadapterinfo {
	uint32_t h_adapter;
	uint32_t type;
	uint64_t p_private_driver_data; /* D3DKMT_PTR 64-bit ABI */
	uint32_t private_driver_data_size;
	uint32_t pad0;
};

struct nv_d3dkmt_createdevice {
	uint64_t h_adapter; /* union { D3DKMT_HANDLE hAdapter; VOID *pAdapter; } */
	uint32_t flags;
	uint32_t h_device;
	uint64_t p_command_buffer;
	uint32_t command_buffer_size;
	uint32_t pad1;
	uint64_t p_allocation_list;
	uint32_t allocation_list_size;
	uint32_t pad2;
	uint64_t p_patch_location_list;
	uint32_t patch_location_list_size;
	uint32_t pad3;
};

struct nv_d3dkmt_destroydevice {
	uint32_t h_device;
};

struct nv_d3dkmt_escape {
	uint32_t h_adapter;
	uint32_t h_device;
	uint32_t type;
	uint32_t flags;
	uint64_t p_private_driver_data; /* D3DKMT_PTR 64-bit ABI */
	uint32_t private_driver_data_size;
	uint32_t h_context;
};

struct nv_d3dkmt_phys_device_ids {
	uint32_t physical_adapter_index;
	uint32_t vendor_id;
	uint32_t device_id;
	uint32_t sub_vendor_id;
	uint32_t sub_system_id;
	uint32_t revision_id;
	uint32_t bus_type;
};

typedef int32_t(WINAPI *pfn_enum_adapters2_t)(struct nv_d3dkmt_enumadapters2 *);
typedef int32_t(WINAPI *pfn_close_adapter_t)(const struct nv_d3dkmt_closeadapter *);
typedef int32_t(WINAPI *pfn_query_adapter_info_t)(struct nv_d3dkmt_queryadapterinfo *);
typedef int32_t(WINAPI *pfn_create_device_t)(struct nv_d3dkmt_createdevice *);
typedef int32_t(WINAPI *pfn_destroy_device_t)(const struct nv_d3dkmt_destroydevice *);
typedef int32_t(WINAPI *pfn_escape_t)(const struct nv_d3dkmt_escape *);

static HMODULE gdi_mod;
static pfn_enum_adapters2_t p_enum_adapters2;
static pfn_close_adapter_t p_close_adapter;
static pfn_query_adapter_info_t p_query_adapter_info;
static pfn_create_device_t p_create_device;
static pfn_destroy_device_t p_destroy_device;
static pfn_escape_t p_escape;
static HANDLE admin_handle = INVALID_HANDLE_VALUE;

static int load_d3dkmt(void)
{
	if (p_enum_adapters2)
		return 1;
	gdi_mod = LoadLibraryA("gdi32.dll");
	if (!gdi_mod) {
		last_win32_err = GetLastError();
		last_nt_status = D3DKMT_NV_STATUS_NOT_SUPPORTED;
		return 0;
	}
	p_enum_adapters2 = (pfn_enum_adapters2_t)(uintptr_t)GetProcAddress(gdi_mod, "D3DKMTEnumAdapters2");
	p_close_adapter = (pfn_close_adapter_t)(uintptr_t)GetProcAddress(gdi_mod, "D3DKMTCloseAdapter");
	p_query_adapter_info = (pfn_query_adapter_info_t)(uintptr_t)GetProcAddress(gdi_mod, "D3DKMTQueryAdapterInfo");
	p_create_device = (pfn_create_device_t)(uintptr_t)GetProcAddress(gdi_mod, "D3DKMTCreateDevice");
	p_destroy_device = (pfn_destroy_device_t)(uintptr_t)GetProcAddress(gdi_mod, "D3DKMTDestroyDevice");
	p_escape = (pfn_escape_t)(uintptr_t)GetProcAddress(gdi_mod, "D3DKMTEscape");
	if (!p_enum_adapters2 || !p_close_adapter || !p_query_adapter_info || !p_create_device ||
	    !p_destroy_device || !p_escape) {
		last_win32_err = GetLastError();
		last_nt_status = D3DKMT_NV_STATUS_NOT_SUPPORTED;
		p_enum_adapters2 = NULL;
		return 0;
	}
	return 1;
}

static void close_one_adapter(uint32_t h)
{
	struct nv_d3dkmt_closeadapter c;
	if (h && p_close_adapter) {
		c.h_adapter = h;
		(void)p_close_adapter(&c);
	}
}

uint32_t CTIL_N(host_d3dkmt_nv_open)(void)
{
	struct nv_d3dkmt_adapterinfo adapters[D3DKMT_NV_MAX_ADAPTERS];
	struct nv_d3dkmt_enumadapters2 req;
	const char *env = getenv(CTIL_ENV("D3DKMT_NV_ADAPTER"));
	long want_idx = -1;
	long seen_nv = 0;
	uint32_t chosen = 0;
	uint32_t i;

	cached_luid_lo = 0;
	cached_luid_hi = 0;
	cached_vendor = 0;
	cached_device = 0;
	cached_subsys = 0;
	cached_rev = 0;
	cached_bustype = 0;

	if (!load_d3dkmt())
		return 0;
	if (env && *env) {
		char *end = NULL;
		want_idx = strtol(env, &end, 10);
		if (!end || *end != 0 || want_idx < 0) {
			last_nt_status = D3DKMT_NV_STATUS_INVALID_PARAM;
			return 0;
		}
	}

	memset(adapters, 0, sizeof adapters);
	memset(&req, 0, sizeof req);
	req.num_adapters = D3DKMT_NV_MAX_ADAPTERS;
	req.p_adapters = adapters;
	last_nt_status = p_enum_adapters2(&req);
	if (last_nt_status != 0)
		return 0;
	if (req.num_adapters > D3DKMT_NV_MAX_ADAPTERS)
		req.num_adapters = D3DKMT_NV_MAX_ADAPTERS;

	for (i = 0; i < req.num_adapters; i++) {
		uint32_t h = adapters[i].h_adapter;
		struct nv_d3dkmt_phys_device_ids ids;
		struct nv_d3dkmt_queryadapterinfo q;
		int take = 0;
		if (!h)
			continue;
		memset(&ids, 0, sizeof ids);
		memset(&q, 0, sizeof q);
		q.h_adapter = h;
		q.type = 31u; /* KMTQAITYPE_PHYSICALADAPTERDEVICEIDS */
		q.p_private_driver_data = (uint64_t)(uintptr_t)&ids;
		q.private_driver_data_size = (uint32_t)sizeof ids;
		if (p_query_adapter_info(&q) == 0 && ids.vendor_id == 0x10DEu) {
			if (!chosen && (want_idx < 0 || seen_nv == want_idx)) {
				chosen = h;
				cached_luid_lo = adapters[i].luid_low;
				cached_luid_hi = adapters[i].luid_high;
				cached_vendor = ids.vendor_id;
				cached_device = ids.device_id;
				cached_subsys = ids.sub_system_id;
				cached_rev = ids.revision_id;
				cached_bustype = ids.bus_type;
				take = 1;
			}
			seen_nv++;
		}
		if (!take)
			close_one_adapter(h);
	}
	if (!chosen)
		last_nt_status = D3DKMT_NV_STATUS_NO_SUCH_DEVICE;
	else
		last_nt_status = 0;
	return chosen;
}

void CTIL_N(host_d3dkmt_nv_close)(uint32_t h_adapter)
{
	close_one_adapter(h_adapter);
}

int32_t CTIL_N(host_d3dkmt_nv_query_adapter_info)(uint32_t h_adapter, uint32_t qai_type, uint32_t off, uint32_t size)
{
	struct nv_d3dkmt_queryadapterinfo q;
	unsigned char *p = nv_arg_at(off, size);
	if (!load_d3dkmt())
		return last_nt_status;
	if (!h_adapter || !size) {
		last_nt_status = D3DKMT_NV_STATUS_INVALID_PARAM;
		return last_nt_status;
	}
	memset(&q, 0, sizeof q);
	q.h_adapter = h_adapter;
	q.type = qai_type;
	q.p_private_driver_data = (uint64_t)(uintptr_t)p;
	q.private_driver_data_size = size;
	last_nt_status = p_query_adapter_info(&q);
	return last_nt_status;
}

uint32_t CTIL_N(host_d3dkmt_nv_create_device)(uint32_t h_adapter)
{
	struct nv_d3dkmt_createdevice cd;
	if (!load_d3dkmt())
		return 0;
	if (!h_adapter) {
		last_nt_status = D3DKMT_NV_STATUS_INVALID_PARAM;
		return 0;
	}
	memset(&cd, 0, sizeof cd);
	cd.h_adapter = (uint64_t)h_adapter;
	last_nt_status = p_create_device(&cd);
	if (last_nt_status != 0)
		return 0;
	return cd.h_device;
}

int32_t CTIL_N(host_d3dkmt_nv_destroy_device)(uint32_t h_device)
{
	struct nv_d3dkmt_destroydevice dd;
	if (!load_d3dkmt())
		return last_nt_status;
	if (!h_device)
		return 0;
	dd.h_device = h_device;
	last_nt_status = p_destroy_device(&dd);
	return last_nt_status;
}

int32_t CTIL_N(host_d3dkmt_nv_escape)(uint32_t h_adapter, uint32_t h_device, uint32_t h_context, uint32_t flags,
					uint32_t off, uint32_t size)
{
	struct nv_d3dkmt_escape esc;
	unsigned char *p = nv_arg_at(off, size);
	if (!load_d3dkmt())
		return last_nt_status;
	if (!h_adapter || !size) {
		last_nt_status = D3DKMT_NV_STATUS_INVALID_PARAM;
		return last_nt_status;
	}
	memset(&esc, 0, sizeof esc);
	esc.h_adapter = h_adapter;
	esc.h_device = h_device;
	esc.type = 0u; /* D3DKMT_ESCAPE_DRIVERPRIVATE */
	esc.flags = flags;
	esc.p_private_driver_data = (uint64_t)(uintptr_t)p;
	esc.private_driver_data_size = size;
	esc.h_context = h_context;
	last_nt_status = p_escape(&esc);
	return last_nt_status;
}

uint32_t CTIL_N(host_d3dkmt_nv_admin_open)(void)
{
	if (admin_handle != INVALID_HANDLE_VALUE)
		return 1u;
	admin_handle = CreateFileA("\\\\.\\NvAdminDevice", GENERIC_READ | GENERIC_WRITE,
				   FILE_SHARE_READ | FILE_SHARE_WRITE, NULL, OPEN_EXISTING, 0, NULL);
	if (admin_handle == INVALID_HANDLE_VALUE) {
		last_win32_err = GetLastError();
		return 0u;
	}
	last_win32_err = 0;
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
	unsigned char *in_p = nv_arg_at(in_off, in_size);
	unsigned char *out_p = nv_arg_at(out_off, out_size);
	DWORD ret = 0;
	if (admin_handle == INVALID_HANDLE_VALUE) {
		last_win32_err = ERROR_INVALID_HANDLE;
		return -1;
	}
	if (!DeviceIoControl(admin_handle, (DWORD)ioctl_code, in_p, (DWORD)in_size, out_p, (DWORD)out_size, &ret, NULL)) {
		last_win32_err = GetLastError();
		last_ioctl_bytes = (uint32_t)ret;
		return -1;
	}
	last_win32_err = 0;
	last_ioctl_bytes = (uint32_t)ret;
	return 0;
}

uint64_t CTIL_N(host_d3dkmt_nv_now_ns)(void)
{
	static LARGE_INTEGER freq;
	LARGE_INTEGER ctr;
	uint64_t q, f;
	if (!freq.QuadPart)
		QueryPerformanceFrequency(&freq);
	if (!freq.QuadPart || !QueryPerformanceCounter(&ctr))
		return 0;
	q = (uint64_t)ctr.QuadPart;
	f = (uint64_t)freq.QuadPart;
	return (q / f) * 1000000000ULL + ((q % f) * 1000000000ULL) / f;
}
#else
/* non-Windows hosts: no WDDM / D3DKMT driver */
uint32_t CTIL_N(host_d3dkmt_nv_open)(void)
{
	last_nt_status = D3DKMT_NV_STATUS_NOT_SUPPORTED;
	return 0;
}
void CTIL_N(host_d3dkmt_nv_close)(uint32_t h_adapter) { (void)h_adapter; }
int32_t CTIL_N(host_d3dkmt_nv_query_adapter_info)(uint32_t h_adapter, uint32_t qai_type, uint32_t off, uint32_t size)
{
	(void)h_adapter;
	(void)qai_type;
	(void)nv_arg_at(off, size);
	last_nt_status = D3DKMT_NV_STATUS_NOT_SUPPORTED;
	return last_nt_status;
}
uint32_t CTIL_N(host_d3dkmt_nv_create_device)(uint32_t h_adapter)
{
	(void)h_adapter;
	last_nt_status = D3DKMT_NV_STATUS_NOT_SUPPORTED;
	return 0;
}
int32_t CTIL_N(host_d3dkmt_nv_destroy_device)(uint32_t h_device)
{
	(void)h_device;
	last_nt_status = D3DKMT_NV_STATUS_NOT_SUPPORTED;
	return last_nt_status;
}
int32_t CTIL_N(host_d3dkmt_nv_escape)(uint32_t h_adapter, uint32_t h_device, uint32_t h_context, uint32_t flags,
					uint32_t off, uint32_t size)
{
	(void)h_adapter;
	(void)h_device;
	(void)h_context;
	(void)flags;
	(void)nv_arg_at(off, size);
	last_nt_status = D3DKMT_NV_STATUS_NOT_SUPPORTED;
	return last_nt_status;
}
uint32_t CTIL_N(host_d3dkmt_nv_admin_open)(void)
{
	last_nt_status = D3DKMT_NV_STATUS_NOT_SUPPORTED;
	return 0;
}
void CTIL_N(host_d3dkmt_nv_admin_close)(void) {}
int32_t CTIL_N(host_d3dkmt_nv_admin_ioctl)(uint32_t ioctl_code, uint32_t in_off, uint32_t in_size,
					     uint32_t out_off, uint32_t out_size)
{
	(void)ioctl_code;
	(void)nv_arg_at(in_off, in_size);
	(void)nv_arg_at(out_off, out_size);
	last_nt_status = D3DKMT_NV_STATUS_NOT_SUPPORTED;
	return -1;
}
uint64_t CTIL_N(host_d3dkmt_nv_now_ns)(void) { return 0; }
#endif
