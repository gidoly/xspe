/* nt_raw.h - raw Windows ntdll.dll sync, wait, and virtual-memory helpers (#3645).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included by win32.c, framewait.h, and standalone by tests/hostisa/nt_raw*.c.
 * Resolves ntdll.dll exports once via GetModuleHandleW(L"ntdll.dll") + GetProcAddress,
 * avoiding <winternl.h> / DDK headers and compiling cleanly under -std=c99 -Wall -Wextra -Werror:
 *   - Sync/wait: NtAlertThreadByThreadId, NtWaitForAlertByThreadId, NtWaitForMultipleObjects
 *   - Core VM:   NtAllocateVirtualMemory, NtFreeVirtualMemory, NtProtectVirtualMemory,
 *                NtQueryVirtualMemory
 *   - Ex VM:     NtAllocateVirtualMemoryEx, NtMapViewOfSectionEx, NtUnmapViewOfSectionEx
 *                (Windows 10 1803+ placeholders & section alias/CoW views)
 *
 * Missing exports leave the corresponding avail_* flag 0 and are reported by exact export
 * name via ctil_nt_raw_missing_name(), so older NT releases (Windows 7) and Windows 9x
 * (CTIL_WIN32_9X) cleanly fall back or refuse by name.
 */
#ifndef CTIL_WIN32_NT_RAW_H
#define CTIL_WIN32_NT_RAW_H

#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <stdint.h>
#include <string.h>

typedef LONG ctil_ntstatus_t;

#define CTIL_STATUS_SUCCESS           ((ctil_ntstatus_t)0x00000000L)
#define CTIL_STATUS_WAIT_0            ((ctil_ntstatus_t)0x00000000L)
#define CTIL_STATUS_ABANDONED_WAIT_0  ((ctil_ntstatus_t)0x00000080L)
#define CTIL_STATUS_ALERTED           ((ctil_ntstatus_t)0x00000101L)
#define CTIL_STATUS_TIMEOUT           ((ctil_ntstatus_t)0x00000102L)

/* OBJECT_WAIT_TYPE for NtWaitForMultipleObjects (frozen NT ABI: WaitAll=0, WaitAny=1). */
#define CTIL_NT_WAIT_ALL 0u
#define CTIL_NT_WAIT_ANY 1u
#define CTIL_NT_RAW_MAX_WAIT_COUNT 64u

/* Frozen NT ABI constants for virtual-memory calls. */
#define CTIL_NT_CURRENT_PROCESS ((HANDLE)(intptr_t)-1)
#define CTIL_NT_MEM_BASIC_INFO  0u

#ifndef MEM_RESERVE_PLACEHOLDER
#define MEM_RESERVE_PLACEHOLDER 0x00040000u
#endif
#ifndef MEM_REPLACE_PLACEHOLDER
#define MEM_REPLACE_PLACEHOLDER 0x00004000u
#endif
#ifndef MEM_PRESERVE_PLACEHOLDER
#define MEM_PRESERVE_PLACEHOLDER 0x00000002u
#endif

/* Required-export masks for ctil_nt_raw_missing_name(). */
#define CTIL_NT_RAW_REQ_ALERT      0x01u
#define CTIL_NT_RAW_REQ_WAIT_MULTI 0x02u
#define CTIL_NT_RAW_REQ_VM         0x04u
#define CTIL_NT_RAW_REQ_VM_EX      0x08u

typedef ctil_ntstatus_t (NTAPI *ctil_nt_alert_tid_fn)(HANDLE ThreadId);
typedef ctil_ntstatus_t (NTAPI *ctil_nt_wait_alert_tid_fn)(PVOID Address, PLARGE_INTEGER Timeout);
typedef ctil_ntstatus_t (NTAPI *ctil_nt_wait_multi_fn)(ULONG Count, const HANDLE *Handles,
							ULONG WaitType, BOOLEAN Alertable,
							PLARGE_INTEGER Timeout);
typedef ctil_ntstatus_t (NTAPI *ctil_nt_alloc_vm_fn)(HANDLE ProcessHandle, PVOID *BaseAddress,
						     ULONG_PTR ZeroBits, PSIZE_T RegionSize,
						     ULONG AllocationType, ULONG Protect);
typedef ctil_ntstatus_t (NTAPI *ctil_nt_free_vm_fn)(HANDLE ProcessHandle, PVOID *BaseAddress,
						    PSIZE_T RegionSize, ULONG FreeType);
typedef ctil_ntstatus_t (NTAPI *ctil_nt_protect_vm_fn)(HANDLE ProcessHandle, PVOID *BaseAddress,
						       PSIZE_T RegionSize, ULONG NewProtect,
						       PULONG OldProtect);
typedef ctil_ntstatus_t (NTAPI *ctil_nt_query_vm_fn)(HANDLE ProcessHandle, PVOID BaseAddress,
						     ULONG MemoryInformationClass,
						     PVOID MemoryInformation,
						     SIZE_T MemoryInformationLength,
						     PSIZE_T ReturnLength);
typedef ctil_ntstatus_t (NTAPI *ctil_nt_alloc_vm_ex_fn)(HANDLE ProcessHandle, PVOID *BaseAddress,
							PSIZE_T RegionSize, ULONG AllocationType,
							ULONG PageProtection,
							PVOID ExtendedParameters,
							ULONG ExtendedParameterCount);
typedef ctil_ntstatus_t (NTAPI *ctil_nt_map_section_ex_fn)(HANDLE SectionHandle,
							   HANDLE ProcessHandle,
							   PVOID *BaseAddress,
							   PLARGE_INTEGER SectionOffset,
							   PSIZE_T ViewSize, ULONG AllocationType,
							   ULONG PageProtection,
							   PVOID ExtendedParameters,
							   ULONG ExtendedParameterCount);
typedef ctil_ntstatus_t (NTAPI *ctil_nt_unmap_section_ex_fn)(HANDLE ProcessHandle,
							     PVOID BaseAddress, ULONG Flags);

struct ctil_nt_raw_api {
	int resolved;
	int avail_alert;      /* 1 when NtAlertThreadByThreadId + NtWaitForAlertByThreadId resolved */
	int avail_wait_multi; /* 1 when NtWaitForMultipleObjects resolved */
	int avail_vm;         /* 1 when core Nt{Allocate,Free,Protect,Query}VirtualMemory resolved */
	int avail_vm_ex;      /* 1 when Win10 1803+ Nt{AllocateVirtualMemory,MapViewOfSection,UnmapViewOfSection}Ex resolved */
	ctil_nt_alert_tid_fn p_alert_tid;
	ctil_nt_wait_alert_tid_fn p_wait_alert_tid;
	ctil_nt_wait_multi_fn p_wait_multi;
	ctil_nt_alloc_vm_fn p_alloc_vm;
	ctil_nt_free_vm_fn p_free_vm;
	ctil_nt_protect_vm_fn p_protect_vm;
	ctil_nt_query_vm_fn p_query_vm;
	ctil_nt_alloc_vm_ex_fn p_alloc_vm_ex;
	ctil_nt_map_section_ex_fn p_map_section_ex;
	ctil_nt_unmap_section_ex_fn p_unmap_section_ex;
};

static inline void ctil_nt_raw_resolve(struct ctil_nt_raw_api *api)
{
	memset(api, 0, sizeof *api);
	api->resolved = 1;
#ifndef CTIL_WIN32_9X
	{
		HMODULE ntdll = GetModuleHandleW(L"ntdll.dll");
		FARPROC fp;
		if (!ntdll)
			return;
		fp = GetProcAddress(ntdll, "NtAlertThreadByThreadId");
		if (fp)
			memcpy(&api->p_alert_tid, &fp, sizeof api->p_alert_tid);
		fp = GetProcAddress(ntdll, "NtWaitForAlertByThreadId");
		if (fp)
			memcpy(&api->p_wait_alert_tid, &fp, sizeof api->p_wait_alert_tid);
		fp = GetProcAddress(ntdll, "NtWaitForMultipleObjects");
		if (fp)
			memcpy(&api->p_wait_multi, &fp, sizeof api->p_wait_multi);
		fp = GetProcAddress(ntdll, "NtAllocateVirtualMemory");
		if (fp)
			memcpy(&api->p_alloc_vm, &fp, sizeof api->p_alloc_vm);
		fp = GetProcAddress(ntdll, "NtFreeVirtualMemory");
		if (fp)
			memcpy(&api->p_free_vm, &fp, sizeof api->p_free_vm);
		fp = GetProcAddress(ntdll, "NtProtectVirtualMemory");
		if (fp)
			memcpy(&api->p_protect_vm, &fp, sizeof api->p_protect_vm);
		fp = GetProcAddress(ntdll, "NtQueryVirtualMemory");
		if (fp)
			memcpy(&api->p_query_vm, &fp, sizeof api->p_query_vm);
		fp = GetProcAddress(ntdll, "NtAllocateVirtualMemoryEx");
		if (fp)
			memcpy(&api->p_alloc_vm_ex, &fp, sizeof api->p_alloc_vm_ex);
		fp = GetProcAddress(ntdll, "NtMapViewOfSectionEx");
		if (fp)
			memcpy(&api->p_map_section_ex, &fp, sizeof api->p_map_section_ex);
		fp = GetProcAddress(ntdll, "NtUnmapViewOfSectionEx");
		if (fp)
			memcpy(&api->p_unmap_section_ex, &fp, sizeof api->p_unmap_section_ex);
		api->avail_alert = (api->p_alert_tid != NULL && api->p_wait_alert_tid != NULL) ? 1 : 0;
		api->avail_wait_multi = (api->p_wait_multi != NULL) ? 1 : 0;
		api->avail_vm = (api->p_alloc_vm != NULL && api->p_free_vm != NULL &&
				 api->p_protect_vm != NULL && api->p_query_vm != NULL) ? 1 : 0;
		api->avail_vm_ex = (api->avail_vm && api->p_alloc_vm_ex != NULL &&
				    api->p_map_section_ex != NULL && api->p_unmap_section_ex != NULL) ? 1 : 0;
	}
#endif
}

static struct ctil_nt_raw_api ctil_nt_raw_g;
#ifndef CTIL_WIN32_9X
static INIT_ONCE ctil_nt_raw_once = INIT_ONCE_STATIC_INIT;

static BOOL CALLBACK ctil_nt_raw_init_cb(PINIT_ONCE once, PVOID param, PVOID *ctx)
{
	(void)once;
	(void)param;
	(void)ctx;
	ctil_nt_raw_resolve(&ctil_nt_raw_g);
	return TRUE;
}
#endif

static inline const struct ctil_nt_raw_api *ctil_nt_raw_get(void)
{
#ifndef CTIL_WIN32_9X
	InitOnceExecuteOnce(&ctil_nt_raw_once, ctil_nt_raw_init_cb, NULL, NULL);
#else
	if (!ctil_nt_raw_g.resolved)
		ctil_nt_raw_resolve(&ctil_nt_raw_g);
#endif
	return &ctil_nt_raw_g;
}

static inline int ctil_nt_raw_avail(const struct ctil_nt_raw_api *api)
{
	return (api && api->avail_alert && api->avail_wait_multi) ? 1 : 0;
}

static inline int ctil_nt_raw_alert_avail(const struct ctil_nt_raw_api *api)
{
	return (api && api->avail_alert) ? 1 : 0;
}

static inline int ctil_nt_raw_wait_multi_avail(const struct ctil_nt_raw_api *api)
{
	return (api && api->avail_wait_multi) ? 1 : 0;
}

static inline int ctil_nt_raw_vm_avail(const struct ctil_nt_raw_api *api)
{
	return (api && api->avail_vm) ? 1 : 0;
}

static inline int ctil_nt_raw_vm_ex_avail(const struct ctil_nt_raw_api *api)
{
	return (api && api->avail_vm_ex) ? 1 : 0;
}

/* Return the exact name of the first missing ntdll.dll export in req_mask, or NULL if all are resolved. */
static inline const char *ctil_nt_raw_missing_name(const struct ctil_nt_raw_api *api, unsigned req_mask)
{
	if (!api || !api->resolved)
		return "ntdll.dll";
	if (req_mask & CTIL_NT_RAW_REQ_ALERT) {
		if (!api->p_alert_tid)
			return "NtAlertThreadByThreadId";
		if (!api->p_wait_alert_tid)
			return "NtWaitForAlertByThreadId";
	}
	if (req_mask & CTIL_NT_RAW_REQ_WAIT_MULTI) {
		if (!api->p_wait_multi)
			return "NtWaitForMultipleObjects";
	}
	if (req_mask & (CTIL_NT_RAW_REQ_VM | CTIL_NT_RAW_REQ_VM_EX)) {
		if (!api->p_alloc_vm)
			return "NtAllocateVirtualMemory";
		if (!api->p_free_vm)
			return "NtFreeVirtualMemory";
		if (!api->p_protect_vm)
			return "NtProtectVirtualMemory";
		if (!api->p_query_vm)
			return "NtQueryVirtualMemory";
	}
	if (req_mask & CTIL_NT_RAW_REQ_VM_EX) {
		if (!api->p_alloc_vm_ex)
			return "NtAllocateVirtualMemoryEx";
		if (!api->p_map_section_ex)
			return "NtMapViewOfSectionEx";
		if (!api->p_unmap_section_ex)
			return "NtUnmapViewOfSectionEx";
	}
	return NULL;
}

static inline PLARGE_INTEGER ctil_nt_raw_timeout(uint64_t timeout_us, LARGE_INTEGER *storage)
{
	uint64_t cap = UINT64_MAX / 20ull;
	if (timeout_us == UINT64_MAX)
		return NULL;
	if (timeout_us == 0) {
		storage->QuadPart = 0;
		return storage;
	}
	if (timeout_us > cap)
		timeout_us = cap;
	storage->QuadPart = -(LONGLONG)(timeout_us * 10ull);
	return storage;
}

/* Alert thread TID parked in NtWaitForAlertByThreadId (or pre-arm its alert bit).
 * Returns 0 on success, -2 if unavailable or NTSTATUS error. */
static inline int ctil_nt_raw_alert(const struct ctil_nt_raw_api *api, DWORD tid)
{
	ctil_ntstatus_t st;
	if (!api || !api->avail_alert || !api->p_alert_tid || tid == 0)
		return -2;
	st = api->p_alert_tid((HANDLE)(uintptr_t)tid);
	return st >= 0 ? 0 : -2;
}

/* Wait for NtAlertThreadByThreadId on the calling thread, optionally recording raw NTSTATUS.
 * timeout_us: 0 = non-blocking poll, UINT64_MAX = infinite, else relative microseconds.
 * Returns 0 when alerted/woken, -1 on timeout, -2 if unavailable or NTSTATUS error. */
static inline int ctil_nt_raw_wait_alert_status(const struct ctil_nt_raw_api *api, void *addr,
						uint64_t timeout_us, ctil_ntstatus_t *out_status)
{
	LARGE_INTEGER to;
	PLARGE_INTEGER pto;
	ctil_ntstatus_t st;
	if (out_status)
		*out_status = 0;
	if (!api || !api->avail_alert || !api->p_wait_alert_tid)
		return -2;
	pto = ctil_nt_raw_timeout(timeout_us, &to);
	st = api->p_wait_alert_tid(addr, pto);
	if (out_status)
		*out_status = st;
	if (st == CTIL_STATUS_ALERTED || st == CTIL_STATUS_SUCCESS)
		return 0;
	if (st == CTIL_STATUS_TIMEOUT)
		return -1;
	return -2;
}

static inline int ctil_nt_raw_wait_alert(const struct ctil_nt_raw_api *api, void *addr, uint64_t timeout_us)
{
	return ctil_nt_raw_wait_alert_status(api, addr, timeout_us, NULL);
}

/* Atomic kernel multi-object wait via NtWaitForMultipleObjects (wait_all=0: WaitAny, wait_all=1: WaitAll),
 * optionally recording raw NTSTATUS.
 * timeout_us: 0 = non-blocking poll, UINT64_MAX = infinite, else relative microseconds.
 * Returns 0 on ready (writing *out_index to 0..count-1, or 0 for WaitAll), -1 on timeout, -2 on error/unavailable. */
static inline int ctil_nt_raw_wait_multiple_status(const struct ctil_nt_raw_api *api, const HANDLE *handles,
						   uint32_t count, uint8_t wait_all, uint64_t timeout_us,
						   uint32_t *out_index, ctil_ntstatus_t *out_status)
{
	LARGE_INTEGER to;
	PLARGE_INTEGER pto;
	ctil_ntstatus_t st;
	if (out_status)
		*out_status = 0;
	if (!api || !api->avail_wait_multi || !api->p_wait_multi ||
	    !handles || count == 0 || count > CTIL_NT_RAW_MAX_WAIT_COUNT)
		return -2;
	pto = ctil_nt_raw_timeout(timeout_us, &to);
	st = api->p_wait_multi((ULONG)count, handles,
			       wait_all ? CTIL_NT_WAIT_ALL : CTIL_NT_WAIT_ANY,
			       FALSE, pto);
	if (out_status)
		*out_status = st;
	if (st == CTIL_STATUS_TIMEOUT)
		return -1;
	if (st >= CTIL_STATUS_WAIT_0 && st < CTIL_STATUS_WAIT_0 + (ctil_ntstatus_t)count) {
		if (out_index)
			*out_index = (uint32_t)(st - CTIL_STATUS_WAIT_0);
		return 0;
	}
	if (st >= CTIL_STATUS_ABANDONED_WAIT_0 && st < CTIL_STATUS_ABANDONED_WAIT_0 + (ctil_ntstatus_t)count) {
		if (out_index)
			*out_index = (uint32_t)(st - CTIL_STATUS_ABANDONED_WAIT_0);
		return 0;
	}
	return -2;
}

static inline int ctil_nt_raw_wait_multiple(const struct ctil_nt_raw_api *api, const HANDLE *handles,
					    uint32_t count, uint8_t wait_all, uint64_t timeout_us,
					    uint32_t *out_index)
{
	return ctil_nt_raw_wait_multiple_status(api, handles, count, wait_all, timeout_us, out_index, NULL);
}

/* ---- Raw ntdll.dll virtual-memory and placeholder/section-view helpers (#3645) ---- */

static inline int ctil_nt_raw_vm_query(const struct ctil_nt_raw_api *api, const void *addr,
				       MEMORY_BASIC_INFORMATION *mbi, SIZE_T mbi_size,
				       SIZE_T *out_len)
{
	SIZE_T ret_len = 0;
	ctil_ntstatus_t st;
	if (!api || !api->avail_vm || !api->p_query_vm || !mbi)
		return -2;
	st = api->p_query_vm(CTIL_NT_CURRENT_PROCESS, (PVOID)(uintptr_t)addr,
			     CTIL_NT_MEM_BASIC_INFO, mbi, mbi_size, &ret_len);
	if (out_len)
		*out_len = ret_len;
	return st >= 0 ? 0 : -2;
}

static inline int ctil_nt_raw_vm_protect(const struct ctil_nt_raw_api *api, void *addr,
					 SIZE_T size, ULONG new_prot, DWORD *old_prot)
{
	PVOID base = addr;
	SIZE_T len = size;
	ULONG prev = 0;
	ctil_ntstatus_t st;
	if (!api || !api->avail_vm || !api->p_protect_vm)
		return -2;
	st = api->p_protect_vm(CTIL_NT_CURRENT_PROCESS, &base, &len, new_prot, &prev);
	if (st < 0)
		return -2;
	if (old_prot)
		*old_prot = (DWORD)prev;
	return 0;
}

static inline int ctil_nt_raw_vm_alloc(const struct ctil_nt_raw_api *api, void **base_inout,
				       SIZE_T *size_inout, ULONG alloc_type, ULONG protect)
{
	ctil_ntstatus_t st;
	if (!api || !api->avail_vm || !api->p_alloc_vm || !base_inout || !size_inout)
		return -2;
	st = api->p_alloc_vm(CTIL_NT_CURRENT_PROCESS, base_inout, 0, size_inout, alloc_type, protect);
	return st >= 0 ? 0 : -2;
}

static inline int ctil_nt_raw_vm_free(const struct ctil_nt_raw_api *api, void *addr,
				      SIZE_T size, ULONG free_type)
{
	PVOID base = addr;
	SIZE_T len = size;
	ctil_ntstatus_t st;
	if (!api || !api->avail_vm || !api->p_free_vm)
		return -2;
	st = api->p_free_vm(CTIL_NT_CURRENT_PROCESS, &base, &len, free_type);
	return st >= 0 ? 0 : -2;
}

static inline int ctil_nt_raw_vm_alloc_ex(const struct ctil_nt_raw_api *api, void **base_inout,
					  SIZE_T *size_inout, ULONG alloc_type, ULONG protect)
{
	ctil_ntstatus_t st;
	if (!api || !api->avail_vm_ex || !api->p_alloc_vm_ex || !base_inout || !size_inout)
		return -2;
	st = api->p_alloc_vm_ex(CTIL_NT_CURRENT_PROCESS, base_inout, size_inout,
				alloc_type, protect, NULL, 0);
	return st >= 0 ? 0 : -2;
}

static inline int ctil_nt_raw_map_section_ex(const struct ctil_nt_raw_api *api, HANDLE section,
					     void **base_inout, uint64_t offset,
					     SIZE_T *view_size_inout, ULONG alloc_type,
					     ULONG protect)
{
	LARGE_INTEGER li;
	ctil_ntstatus_t st;
	if (!api || !api->avail_vm_ex || !api->p_map_section_ex || !base_inout || !view_size_inout)
		return -2;
	li.QuadPart = (LONGLONG)offset;
	st = api->p_map_section_ex(section, CTIL_NT_CURRENT_PROCESS, base_inout,
				   &li, view_size_inout, alloc_type, protect, NULL, 0);
	return st >= 0 ? 0 : -2;
}

static inline int ctil_nt_raw_unmap_section_ex(const struct ctil_nt_raw_api *api,
					       void *base, ULONG flags)
{
	ctil_ntstatus_t st;
	if (!api || !api->avail_vm_ex || !api->p_unmap_section_ex)
		return -2;
	st = api->p_unmap_section_ex(CTIL_NT_CURRENT_PROCESS, base, flags);
	return st >= 0 ? 0 : -2;
}

#endif
