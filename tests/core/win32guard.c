/* win32guard.c - Win32 guard bound, per-page rollback granularity, and VEH concurrent-open checks (#4291).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>
#include <stdlib.h>

#include "unix.h"

#ifndef MEM_PRESERVE_PLACEHOLDER
#define MEM_PRESERVE_PLACEHOLDER 0x00000002u
#endif

static uint32_t g_tag = 0x4291u;
const struct ctil_state_var CTIL_N(state)[] = {
	{"tag", &g_tag, sizeof g_tag},
	{NULL, NULL, 0}
};

static const uint64_t ROLLBACK_PAGE = 0x11000ull;
static const uint64_t DECLINE_PAGE = 0x40000ull;
static const uint64_t RACE_PAGE = 0x50000ull;

static volatile LONG g_rollback_faults;
static volatile LONG g_decline_faults;
static volatile LONG g_declined_propagated;
static volatile LONG g_unexpected_propagated;
static volatile LONG g_race_stop;

static void check(int ok, const char *what)
{
	if (!ok) {
		fprintf(stderr, "win32guard failed: %s\n", what);
		abort();
	}
}

uint32_t CTIL_N(wmem_fault)(uint64_t ea)
{
	if (ea >= ROLLBACK_PAGE && ea < ROLLBACK_PAGE + 0x1000ull) {
		InterlockedIncrement(&g_rollback_faults);
		CTIL_N(host_wmem_guard)(ROLLBACK_PAGE, 0x1000u, 0);
		return 1;
	}
	if (ea >= DECLINE_PAGE && ea < DECLINE_PAGE + 0x1000ull) {
		InterlockedIncrement(&g_decline_faults);
		return 0;
	}
	if (ea >= RACE_PAGE && ea < RACE_PAGE + 0x1000ull) {
		CTIL_N(host_wmem_guard)(RACE_PAGE, 0x1000u, 0);
		return 1;
	}
	return 0;
}

static LONG CALLBACK catch_propagated(EXCEPTION_POINTERS *ep)
{
	uintptr_t addr, base;
	DWORD old_prot = 0;
	if (!ep || !ep->ExceptionRecord ||
	    ep->ExceptionRecord->ExceptionCode != EXCEPTION_ACCESS_VIOLATION ||
	    ep->ExceptionRecord->NumberParameters < 2 || !CTIL_N(wmem))
		return EXCEPTION_CONTINUE_SEARCH;
	addr = (uintptr_t)ep->ExceptionRecord->ExceptionInformation[1];
	base = (uintptr_t)CTIL_N(wmem);
	if (addr >= base + (uintptr_t)DECLINE_PAGE && addr < base + (uintptr_t)DECLINE_PAGE + 0x1000u) {
		InterlockedIncrement(&g_declined_propagated);
		VirtualProtect((void *)(base + (uintptr_t)DECLINE_PAGE), 0x1000u, PAGE_READWRITE, &old_prot);
		return EXCEPTION_CONTINUE_EXECUTION;
	}
	if (addr >= base + (uintptr_t)RACE_PAGE && addr < base + (uintptr_t)RACE_PAGE + 0x1000u) {
		InterlockedIncrement(&g_unexpected_propagated);
		VirtualProtect((void *)(base + (uintptr_t)RACE_PAGE), 0x1000u, PAGE_READWRITE, &old_prot);
		return EXCEPTION_CONTINUE_EXECUTION;
	}
	return EXCEPTION_CONTINUE_SEARCH;
}

static DWORD WINAPI race_toggler(LPVOID unused)
{
	(void)unused;
	while (!InterlockedCompareExchange(&g_race_stop, 0, 0)) {
		(void)CTIL_N(host_wmem_guard)(RACE_PAGE, 0x1000u, 1);
		(void)CTIL_N(host_wmem_guard)(RACE_PAGE, 0x1000u, 0);
	}
	return 0;
}

static void check_wmem_bound(void)
{
	const uint64_t wsize = UINT64_C(1) << 20; /* 1 MiB */
	CTIL_N(host_wmem_reserve)(20);
	/* Spare tail starts at wsize; host_wmem_guard must reject it and ranges crossing it. */
	check(CTIL_N(host_wmem_guard)(wsize, 0x1000u, 1) == -1, "guard in spare tail must fail");
	check(CTIL_N(host_wmem_guard)(wsize - 0x1000u, 0x2000u, 1) == -1, "guard crossing wmem_size must fail");
	/* Last valid page inside wmem_size must succeed. */
	check(CTIL_N(host_wmem_guard)(wsize - 0x1000u, 0x1000u, 1) == 0, "guard last valid page");
	check(CTIL_N(host_wmem_guard)(wsize - 0x1000u, 0x1000u, 0) == 0, "unguard last valid page");
}

static void check_rollback_granularity(void)
{
	const uint64_t chunk0 = 0x10000ull;
	const uint64_t chunk1 = 0x20000ull;
	MEMORY_BASIC_INFORMATION mbi;
	uint64_t off;
	void *p1;

	/* Commit chunk0 [0x10000, 0x20000) as PAGE_READWRITE. */
	CTIL_N(host_wmem_write32)(chunk0, 0x11112222u);
	CTIL_N(host_wmem_write32)(ROLLBACK_PAGE, 0x33334444u);
	CTIL_N(host_wmem_write32)(chunk0 + 0xF000u, 0x55556666u);

	/* Guard only page 1 (0x11000..0x12000) inside chunk0. */
	check(CTIL_N(host_wmem_guard)(ROLLBACK_PAGE, 0x1000u, 1) == 0, "pre-guard page 1");

	/* Split and release chunk1 [0x20000, 0x30000) so it becomes MEM_FREE and forces guard_range to fail. */
	p1 = CTIL_N(wmem) + chunk1;
	(void)VirtualFree(p1, 0x10000u, MEM_RELEASE | MEM_PRESERVE_PLACEHOLDER);
	check(VirtualFree(p1, 0, MEM_RELEASE) != 0, "release chunk1 placeholder to MEM_FREE");
	check(VirtualQuery(p1, &mbi, sizeof mbi) && mbi.State == MEM_FREE, "chunk1 is MEM_FREE");

	/* Guarding [0x10000, 0x30000) must fail on chunk1 and roll back chunk0 without reopening page 1. */
	check(CTIL_N(host_wmem_guard)(chunk0, 0x20000u, 1) == -1, "guard across MEM_FREE chunk1 must fail");

	for (off = 0; off < 0x10000u; off += 0x1000u) {
		DWORD want = (chunk0 + off == ROLLBACK_PAGE) ? PAGE_NOACCESS : PAGE_READWRITE;
		check(VirtualQuery(CTIL_N(wmem) + chunk0 + off, &mbi, sizeof mbi) &&
		      mbi.State == MEM_COMMIT && (mbi.Protect & 0xFFu) == want,
		      chunk0 + off == ROLLBACK_PAGE ? "page 1 remained PAGE_NOACCESS after rollback"
						    : "non-guarded page restored to PAGE_READWRITE after rollback");
	}

	/* Reading page 0 must not fault; reading page 1 must trigger wmem_fault. */
	check(CTIL_N(host_wmem_read32)(chunk0) == 0x11112222u, "page 0 readable after rollback");
	check(g_rollback_faults == 0, "no fault on page 0");
	check(CTIL_N(host_wmem_read32)(ROLLBACK_PAGE) == 0x33334444u, "page 1 fault handled");
	check(g_rollback_faults == 1, "page 1 fault fired once");
}

static void check_veh_decline_and_race(void)
{
	PVOID h;
	HANDLE th;
	int i;

	h = AddVectoredExceptionHandler(0, catch_propagated);
	check(h != NULL, "install catch_propagated VEH");

	/* 1. Declined fault must propagate past mem_veh to catch_propagated. */
	CTIL_N(host_wmem_write32)(DECLINE_PAGE, 0xABCD1234u);
	check(CTIL_N(host_wmem_guard)(DECLINE_PAGE, 0x1000u, 1) == 0, "guard DECLINE_PAGE");
	check(CTIL_N(host_wmem_read32)(DECLINE_PAGE) == 0xABCD1234u, "declined fault recovered by outer VEH");
	check(g_decline_faults == 1, "wmem_fault called once for declined page");
	check(g_declined_propagated == 1, "declined fault propagated to outer VEH");

	/* 2. Concurrent guard/unguard race: mem_veh_try must retry when another thread opens the page. */
	CTIL_N(host_wmem_write32)(RACE_PAGE, 0x13572468u);
	g_race_stop = 0;
	th = CreateThread(NULL, 0, race_toggler, NULL, 0, NULL);
	check(th != NULL, "CreateThread race_toggler");
	for (i = 0; i < 4000; i++) {
		uint32_t v = CTIL_N(host_wmem_read32)(RACE_PAGE);
		check(v == 0x13572468u, "race read value");
	}
	InterlockedExchange(&g_race_stop, 1);
	WaitForSingleObject(th, INFINITE);
	CloseHandle(th);
	check(CTIL_N(host_wmem_guard)(RACE_PAGE, 0x1000u, 0) == 0, "unguard RACE_PAGE");
	check(g_unexpected_propagated == 0, "concurrent-open race must never propagate unhandled fault");

	RemoveVectoredExceptionHandler(h);
}

void CTIL_N(main)(void)
{
	check_wmem_bound();
	check_rollback_granularity();
	check_veh_decline_and_race();
	printf("win32guard ok\n");
}
