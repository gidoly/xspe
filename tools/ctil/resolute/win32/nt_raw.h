/* nt_raw.h - raw Windows ntdll.dll sync and wait helpers (XSPE_SYNC_HOST=nt_raw / XSPE_WAIT_HOST=nt_raw, #3645).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included by win32.c, framewait.h, and standalone by tests/hostisa/nt_raw.c.
 * Resolves NtAlertThreadByThreadId, NtWaitForAlertByThreadId, and NtWaitForMultipleObjects
 * directly from ntdll.dll via GetModuleHandleW(L"ntdll.dll") + GetProcAddress, avoiding
 * <winternl.h> / DDK headers and compiling cleanly under -std=c99 -Wall -Wextra -Werror.
 *
 * On Windows 9x (CTIL_WIN32_9X) or older NT releases without NtAlertThreadByThreadId
 * (< Windows 8 / NT 6.2), resolution leaves avail_alert == 0 so callers cleanly fall back
 * or refuse by name.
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

typedef ctil_ntstatus_t (NTAPI *ctil_nt_alert_tid_fn)(HANDLE ThreadId);
typedef ctil_ntstatus_t (NTAPI *ctil_nt_wait_alert_tid_fn)(PVOID Address, PLARGE_INTEGER Timeout);
typedef ctil_ntstatus_t (NTAPI *ctil_nt_wait_multi_fn)(ULONG Count, const HANDLE *Handles,
							ULONG WaitType, BOOLEAN Alertable,
							PLARGE_INTEGER Timeout);

struct ctil_nt_raw_api {
	int resolved;
	int avail_alert;      /* 1 when NtAlertThreadByThreadId + NtWaitForAlertByThreadId resolved */
	int avail_wait_multi; /* 1 when NtWaitForMultipleObjects resolved */
	ctil_nt_alert_tid_fn p_alert_tid;
	ctil_nt_wait_alert_tid_fn p_wait_alert_tid;
	ctil_nt_wait_multi_fn p_wait_multi;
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
		api->avail_alert = (api->p_alert_tid != NULL && api->p_wait_alert_tid != NULL) ? 1 : 0;
		api->avail_wait_multi = (api->p_wait_multi != NULL) ? 1 : 0;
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

#endif
