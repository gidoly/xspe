/* nt_raw_vm.c - functional test and priced microbenchmark for raw ntdll.dll VM & placeholder mappings (#3645).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Functional checks:
 *   1. Once-at-start ntdll.dll resolution for core VM and Win10 1803+ placeholder/section exports.
 *   2. Refusal-by-name (ctil_nt_raw_missing_name): each missing export is reported by exact name,
 *      and simulated Windows 7 / 9x tables cleanly refuse unavailable operations with -2.
 *   3. Core VM: NtAllocateVirtualMemory (reserve + commit), NtQueryVirtualMemory (exact MBI match
 *      against VirtualQuery), NtProtectVirtualMemory (RW -> NOACCESS -> RW with old_prot check),
 *      and NtFreeVirtualMemory (MEM_DECOMMIT + MEM_RELEASE).
 *   4. Placeholders & section views (Windows 10 1803+): NtAllocateVirtualMemoryEx placeholder reserve,
 *      NtFreeVirtualMemory(MEM_RELEASE | MEM_PRESERVE_PLACEHOLDER) split, NtAllocateVirtualMemoryEx
 *      replace-placeholder commit, NtMapViewOfSectionEx two-slot alias coherency + PAGE_WRITECOPY
 *      copy-on-write isolation, and NtUnmapViewOfSectionEx(MEM_PRESERVE_PLACEHOLDER).
 *
 * Pass --bench to measure raw ntdll.dll vs Win32 kernel32/kernelbase wrapper latency (median, p99 in ns)
 * across NtQueryVirtualMemory vs VirtualQuery, NtProtectVirtualMemory vs VirtualProtect,
 * NtAllocateVirtualMemory+NtFreeVirtualMemory vs VirtualAlloc+VirtualFree, and
 * NtMapViewOfSectionEx+NtUnmapViewOfSectionEx vs MapViewOfFile3+UnmapViewOfFileEx.
 */
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "nt_raw.h"

static int failed;

static void check(const char *what, int ok)
{
	if (!ok) {
		fprintf(stderr, "FAIL: %s\n", what);
		failed = 1;
	}
}

static uint64_t now_ns(void)
{
	static LARGE_INTEGER freq;
	LARGE_INTEGER now;
	if (freq.QuadPart == 0)
		QueryPerformanceFrequency(&freq);
	QueryPerformanceCounter(&now);
	return (uint64_t)(now.QuadPart / freq.QuadPart) * 1000000000ull +
	       (uint64_t)(now.QuadPart % freq.QuadPart) * 1000000000ull / (uint64_t)freq.QuadPart;
}

static int cmp_u64(const void *a, const void *b)
{
	uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
	return x < y ? -1 : x > y ? 1 : 0;
}

/* ---- 1 & 2. Resolution and refusal-by-name ---- */

static void test_missing_by_name(const struct ctil_nt_raw_api *live)
{
	struct ctil_nt_raw_api sim;
	const char *miss;
	MEMORY_BASIC_INFORMATION mbi;
	void *b = NULL;
	SIZE_T s = 0x1000u;

	memset(&sim, 0, sizeof sim);
	miss = ctil_nt_raw_missing_name(&sim, CTIL_NT_RAW_REQ_VM);
	check("missing: unresolved reports ntdll.dll", miss != NULL && strcmp(miss, "ntdll.dll") == 0);

	/* Simulate each individual missing export and verify exact refusal name */
	sim = *live;
	sim.p_query_vm = NULL;
	sim.avail_vm = 0;
	miss = ctil_nt_raw_missing_name(&sim, CTIL_NT_RAW_REQ_VM);
	check("missing: NtQueryVirtualMemory named",
	      miss != NULL && strcmp(miss, "NtQueryVirtualMemory") == 0);
	check("missing: vm_query refuses (-2)",
	      ctil_nt_raw_vm_query(&sim, &sim, &mbi, sizeof mbi, NULL) == -2);

	sim = *live;
	sim.p_protect_vm = NULL;
	sim.avail_vm = 0;
	miss = ctil_nt_raw_missing_name(&sim, CTIL_NT_RAW_REQ_VM);
	check("missing: NtProtectVirtualMemory named",
	      miss != NULL && strcmp(miss, "NtProtectVirtualMemory") == 0);

	sim = *live;
	sim.p_alloc_vm = NULL;
	sim.avail_vm = 0;
	miss = ctil_nt_raw_missing_name(&sim, CTIL_NT_RAW_REQ_VM);
	check("missing: NtAllocateVirtualMemory named",
	      miss != NULL && strcmp(miss, "NtAllocateVirtualMemory") == 0);
	check("missing: vm_alloc refuses (-2)",
	      ctil_nt_raw_vm_alloc(&sim, &b, &s, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE) == -2);

	sim = *live;
	sim.p_free_vm = NULL;
	sim.avail_vm = 0;
	miss = ctil_nt_raw_missing_name(&sim, CTIL_NT_RAW_REQ_VM);
	check("missing: NtFreeVirtualMemory named",
	      miss != NULL && strcmp(miss, "NtFreeVirtualMemory") == 0);

	/* Simulate Windows 7 (core VM present, Win10 1803+ Ex VM absent) */
	sim = *live;
	sim.p_alloc_vm_ex = NULL;
	sim.avail_vm_ex = 0;
	miss = ctil_nt_raw_missing_name(&sim, CTIL_NT_RAW_REQ_VM_EX);
	check("missing: NtAllocateVirtualMemoryEx named",
	      miss != NULL && strcmp(miss, "NtAllocateVirtualMemoryEx") == 0);
	check("missing: vm_alloc_ex refuses (-2)",
	      ctil_nt_raw_vm_alloc_ex(&sim, &b, &s, MEM_RESERVE | MEM_RESERVE_PLACEHOLDER, PAGE_NOACCESS) == -2);
	check("missing: core vm still available on Win7 sim", ctil_nt_raw_vm_avail(&sim) == 1);

	sim = *live;
	sim.p_map_section_ex = NULL;
	sim.avail_vm_ex = 0;
	miss = ctil_nt_raw_missing_name(&sim, CTIL_NT_RAW_REQ_VM_EX);
	check("missing: NtMapViewOfSectionEx named",
	      miss != NULL && strcmp(miss, "NtMapViewOfSectionEx") == 0);

	sim = *live;
	sim.p_unmap_section_ex = NULL;
	sim.avail_vm_ex = 0;
	miss = ctil_nt_raw_missing_name(&sim, CTIL_NT_RAW_REQ_VM_EX);
	check("missing: NtUnmapViewOfSectionEx named",
	      miss != NULL && strcmp(miss, "NtUnmapViewOfSectionEx") == 0);
}

/* ---- 3. Core VM: alloc, query, protect, decommit, release ---- */

static void test_core_vm(const struct ctil_nt_raw_api *api)
{
	void *base = NULL;
	SIZE_T sz = 0x10000u;
	MEMORY_BASIC_INFORMATION mbi_nt, mbi_w32;
	SIZE_T ret_len = 0;
	DWORD old_prot = 0;
	uint8_t *p;

	check("core_vm: avail", ctil_nt_raw_vm_avail(api) == 1);
	check("core_vm: missing_name is NULL",
	      ctil_nt_raw_missing_name(api, CTIL_NT_RAW_REQ_VM) == NULL);

	check("core_vm: alloc 64 KiB RW",
	      ctil_nt_raw_vm_alloc(api, &base, &sz, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE) == 0 &&
	      base != NULL && sz >= 0x10000u);
	if (!base)
		return;

	p = (uint8_t *)base;
	p[0] = 0x5Au;
	p[0x1000u] = 0xA5u;

	memset(&mbi_nt, 0, sizeof mbi_nt);
	memset(&mbi_w32, 0, sizeof mbi_w32);
	check("core_vm: NtQueryVirtualMemory succeeds",
	      ctil_nt_raw_vm_query(api, p, &mbi_nt, sizeof mbi_nt, &ret_len) == 0 &&
	      ret_len == sizeof mbi_nt);
	check("core_vm: VirtualQuery matches NtQueryVirtualMemory",
	      VirtualQuery(p, &mbi_w32, sizeof mbi_w32) == sizeof mbi_w32 &&
	      mbi_nt.BaseAddress == mbi_w32.BaseAddress &&
	      mbi_nt.AllocationBase == mbi_w32.AllocationBase &&
	      mbi_nt.RegionSize == mbi_w32.RegionSize &&
	      mbi_nt.State == mbi_w32.State &&
	      mbi_nt.Protect == mbi_w32.Protect &&
	      mbi_nt.Type == mbi_w32.Type);

	/* Protect first 4 KiB page to PAGE_NOACCESS and restore to PAGE_READWRITE */
	check("core_vm: protect page -> PAGE_NOACCESS",
	      ctil_nt_raw_vm_protect(api, p, 0x1000u, PAGE_NOACCESS, &old_prot) == 0 &&
	      (old_prot & 0xFFu) == PAGE_READWRITE);
	check("core_vm: query reflects PAGE_NOACCESS",
	      ctil_nt_raw_vm_query(api, p, &mbi_nt, sizeof mbi_nt, NULL) == 0 &&
	      mbi_nt.State == MEM_COMMIT && (mbi_nt.Protect & 0xFFu) == PAGE_NOACCESS);
	check("core_vm: protect page -> PAGE_READWRITE",
	      ctil_nt_raw_vm_protect(api, p, 0x1000u, PAGE_READWRITE, &old_prot) == 0 &&
	      (old_prot & 0xFFu) == PAGE_NOACCESS);
	check("core_vm: data preserved across protect", p[0] == 0x5Au && p[0x1000u] == 0xA5u);

	/* Decommit second page and verify MEM_RESERVE */
	check("core_vm: decommit page 1",
	      ctil_nt_raw_vm_free(api, p + 0x1000u, 0x1000u, MEM_DECOMMIT) == 0);
	check("core_vm: query reflects MEM_RESERVE after decommit",
	      ctil_nt_raw_vm_query(api, p + 0x1000u, &mbi_nt, sizeof mbi_nt, NULL) == 0 &&
	      mbi_nt.State == MEM_RESERVE);

	/* Full release */
	check("core_vm: release full region",
	      ctil_nt_raw_vm_free(api, base, 0, MEM_RELEASE) == 0);
}

/* ---- 4. Placeholders, section alias, and PAGE_WRITECOPY CoW ---- */

static void test_placeholders_and_sections(const struct ctil_nt_raw_api *api)
{
	void *arena = NULL;
	SIZE_T total = 0x40000u; /* 256 KiB = 4 x 64 KiB chunks */
	uint8_t *base;
	void *p;
	SIZE_T chunk;
	HANDLE sec;
	MEMORY_BASIC_INFORMATION mbi;

	if (!ctil_nt_raw_vm_ex_avail(api)) {
		printf("nt_raw_vm: Ex VM unavailable (%s), skipping placeholder test\n",
		       ctil_nt_raw_missing_name(api, CTIL_NT_RAW_REQ_VM_EX));
		return;
	}
	check("vm_ex: missing_name is NULL",
	      ctil_nt_raw_missing_name(api, CTIL_NT_RAW_REQ_VM_EX) == NULL);

	check("vm_ex: reserve 256 KiB placeholder",
	      ctil_nt_raw_vm_alloc_ex(api, &arena, &total, MEM_RESERVE | MEM_RESERVE_PLACEHOLDER,
				      PAGE_NOACCESS) == 0 && arena != NULL);
	if (!arena)
		return;
	base = (uint8_t *)arena;

	/* Split chunk 0, chunk 1, chunk 2 out of the 256 KiB placeholder */
	check("vm_ex: split chunk 0",
	      ctil_nt_raw_vm_free(api, base + 0x00000u, 0x10000u, MEM_RELEASE | MEM_PRESERVE_PLACEHOLDER) == 0);
	check("vm_ex: split chunk 1",
	      ctil_nt_raw_vm_free(api, base + 0x10000u, 0x10000u, MEM_RELEASE | MEM_PRESERVE_PLACEHOLDER) == 0);
	check("vm_ex: split chunk 2",
	      ctil_nt_raw_vm_free(api, base + 0x20000u, 0x10000u, MEM_RELEASE | MEM_PRESERVE_PLACEHOLDER) == 0);

	/* Replace chunk 0 with private committed memory */
	p = base + 0x00000u;
	chunk = 0x10000u;
	check("vm_ex: replace chunk 0 with private RW",
	      ctil_nt_raw_vm_alloc_ex(api, &p, &chunk, MEM_RESERVE | MEM_COMMIT | MEM_REPLACE_PLACEHOLDER,
				      PAGE_READWRITE) == 0 && p == base);
	base[0] = 0x33u;
	check("vm_ex: chunk 0 private RW readable", base[0] == 0x33u);

	/* Create a 64 KiB paging-file section and map it into chunk 1 (RW) and chunk 2 (RW alias) */
	sec = CreateFileMappingW(INVALID_HANDLE_VALUE, NULL, PAGE_READWRITE, 0, 0x10000u, NULL);
	check("vm_ex: create 64 KiB section", sec != NULL);
	if (sec) {
		p = base + 0x10000u;
		chunk = 0x10000u;
		check("vm_ex: map section into chunk 1 (RW)",
		      ctil_nt_raw_map_section_ex(api, sec, &p, 0, &chunk, MEM_REPLACE_PLACEHOLDER,
						 PAGE_READWRITE) == 0 && p == base + 0x10000u);
		p = base + 0x20000u;
		chunk = 0x10000u;
		check("vm_ex: map section alias into chunk 2 (RW)",
		      ctil_nt_raw_map_section_ex(api, sec, &p, 0, &chunk, MEM_REPLACE_PLACEHOLDER,
						 PAGE_READWRITE) == 0 && p == base + 0x20000u);

		/* Verify hardware alias coherency */
		base[0x10000u + 7] = 0x7Eu;
		check("vm_ex: alias coherency chunk 1 -> chunk 2", base[0x20000u + 7] == 0x7Eu);
		base[0x20000u + 19] = 0xC3u;
		check("vm_ex: alias coherency chunk 2 -> chunk 1", base[0x10000u + 19] == 0xC3u);

		/* Unmap chunk 2 preserving placeholder, then remap as PAGE_WRITECOPY (CoW) */
		check("vm_ex: unmap chunk 2 preserving placeholder",
		      ctil_nt_raw_unmap_section_ex(api, base + 0x20000u, MEM_PRESERVE_PLACEHOLDER) == 0);
		check("vm_ex: chunk 2 back to placeholder reserve",
		      ctil_nt_raw_vm_query(api, base + 0x20000u, &mbi, sizeof mbi, NULL) == 0 &&
		      mbi.State == MEM_RESERVE && mbi.Type == MEM_PRIVATE);

		p = base + 0x20000u;
		chunk = 0x10000u;
		check("vm_ex: remap chunk 2 as PAGE_WRITECOPY",
		      ctil_nt_raw_map_section_ex(api, sec, &p, 0, &chunk, MEM_REPLACE_PLACEHOLDER,
						 PAGE_WRITECOPY) == 0 && p == base + 0x20000u);
		check("vm_ex: CoW view reads shared byte", base[0x20000u + 7] == 0x7Eu);
		base[0x20000u + 7] = 0x99u;
		check("vm_ex: CoW write isolated from chunk 1",
		      base[0x20000u + 7] == 0x99u && base[0x10000u + 7] == 0x7Eu);

		/* Unmap chunk 1 and chunk 2 back to placeholders */
		check("vm_ex: unmap chunk 1",
		      ctil_nt_raw_unmap_section_ex(api, base + 0x10000u, MEM_PRESERVE_PLACEHOLDER) == 0);
		check("vm_ex: unmap chunk 2",
		      ctil_nt_raw_unmap_section_ex(api, base + 0x20000u, MEM_PRESERVE_PLACEHOLDER) == 0);
		CloseHandle(sec);
	}

	/* Revert chunk 0 to placeholder and coalesce/release all 4 chunks */
	check("vm_ex: revert chunk 0 to placeholder",
	      ctil_nt_raw_vm_free(api, base + 0x00000u, 0x10000u, MEM_RELEASE | MEM_PRESERVE_PLACEHOLDER) == 0);
	check("vm_ex: release chunk 0", ctil_nt_raw_vm_free(api, base + 0x00000u, 0, MEM_RELEASE) == 0);
	check("vm_ex: release chunk 1", ctil_nt_raw_vm_free(api, base + 0x10000u, 0, MEM_RELEASE) == 0);
	check("vm_ex: release chunk 2", ctil_nt_raw_vm_free(api, base + 0x20000u, 0, MEM_RELEASE) == 0);
	check("vm_ex: release chunk 3", ctil_nt_raw_vm_free(api, base + 0x30000u, 0, MEM_RELEASE) == 0);
}

/* ---- Priced microbenchmark (--bench): raw ntdll vs Win32 kernel32/kernelbase ---- */

typedef PVOID (WINAPI *bench_va2_fn)(HANDLE, PVOID, SIZE_T, ULONG, ULONG, void *, ULONG);
typedef PVOID (WINAPI *bench_mv3_fn)(HANDLE, HANDLE, PVOID, ULONG64, SIZE_T, ULONG, ULONG, void *, ULONG);
typedef BOOL (WINAPI *bench_uvex_fn)(PVOID, ULONG);

static void print_pair(const char *label, const uint64_t *nt_s, const uint64_t *w32_s,
		       size_t n, uint64_t batch)
{
	uint64_t *a = (uint64_t *)malloc(n * sizeof *a);
	uint64_t *b = (uint64_t *)malloc(n * sizeof *b);
	double nt_med, nt_p99, w32_med, w32_p99, pct;
	if (!a || !b) {
		free(a);
		free(b);
		return;
	}
	memcpy(a, nt_s, n * sizeof *a);
	memcpy(b, w32_s, n * sizeof *b);
	qsort(a, n, sizeof *a, cmp_u64);
	qsort(b, n, sizeof *b, cmp_u64);
	nt_med = (double)a[n / 2] / (double)batch;
	nt_p99 = (double)a[(n * 99) / 100] / (double)batch;
	w32_med = (double)b[n / 2] / (double)batch;
	w32_p99 = (double)b[(n * 99) / 100] / (double)batch;
	pct = w32_med > 0.0 ? (100.0 * (w32_med - nt_med) / w32_med) : 0.0;
	printf("BENCH %-26s ntdll med=%6.1f p99=%6.1f ns | win32 med=%6.1f p99=%6.1f ns | delta=%+.1f%%\n",
	       label, nt_med, nt_p99, w32_med, w32_p99, pct);
	free(a);
	free(b);
}

static void run_bench(const struct ctil_nt_raw_api *api)
{
	enum { N = 256, BATCH_FAST = 64, BATCH_MAP = 16 };
	uint64_t *nt_s = (uint64_t *)malloc(N * sizeof *nt_s);
	uint64_t *w32_s = (uint64_t *)malloc(N * sizeof *w32_s);
	void *pg = NULL;
	SIZE_T pg_sz = 0x10000u;
	MEMORY_BASIC_INFORMATION mbi;
	DWORD old_p = 0;
	int i, k;

	if (!nt_s || !w32_s) {
		free(nt_s);
		free(w32_s);
		return;
	}

	if (ctil_nt_raw_vm_alloc(api, &pg, &pg_sz, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE) != 0) {
		free(nt_s);
		free(w32_s);
		return;
	}

	/* Warmup */
	for (i = 0; i < 256; i++) {
		(void)ctil_nt_raw_vm_query(api, pg, &mbi, sizeof mbi, NULL);
		(void)VirtualQuery(pg, &mbi, sizeof mbi);
	}

	/* 1. NtQueryVirtualMemory vs VirtualQuery (batched to avoid 100 ns QPC quantization) */
	for (i = 0; i < N; i++) {
		uint64_t t0 = now_ns();
		for (k = 0; k < BATCH_FAST; k++)
			(void)ctil_nt_raw_vm_query(api, pg, &mbi, sizeof mbi, NULL);
		nt_s[i] = now_ns() - t0;

		t0 = now_ns();
		for (k = 0; k < BATCH_FAST; k++)
			(void)VirtualQuery(pg, &mbi, sizeof mbi);
		w32_s[i] = now_ns() - t0;
	}
	print_pair("vm_query", nt_s, w32_s, N, BATCH_FAST);

	/* 2. NtProtectVirtualMemory vs VirtualProtect (RW -> NOACCESS -> RW pair) */
	for (i = 0; i < N; i++) {
		uint64_t t0 = now_ns();
		for (k = 0; k < BATCH_FAST; k++) {
			(void)ctil_nt_raw_vm_protect(api, pg, 0x1000u, PAGE_NOACCESS, &old_p);
			(void)ctil_nt_raw_vm_protect(api, pg, 0x1000u, PAGE_READWRITE, &old_p);
		}
		nt_s[i] = now_ns() - t0;

		t0 = now_ns();
		for (k = 0; k < BATCH_FAST; k++) {
			(void)VirtualProtect(pg, 0x1000u, PAGE_NOACCESS, &old_p);
			(void)VirtualProtect(pg, 0x1000u, PAGE_READWRITE, &old_p);
		}
		w32_s[i] = now_ns() - t0;
	}
	print_pair("vm_protect_pair", nt_s, w32_s, N, BATCH_FAST);

	/* 3. NtAllocateVirtualMemory + NtFreeVirtualMemory vs VirtualAlloc + VirtualFree (64 KiB) */
	for (i = 0; i < N; i++) {
		uint64_t t0 = now_ns();
		for (k = 0; k < BATCH_MAP; k++) {
			void *b = NULL;
			SIZE_T s = 0x10000u;
			(void)ctil_nt_raw_vm_alloc(api, &b, &s, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
			(void)ctil_nt_raw_vm_free(api, b, 0, MEM_RELEASE);
		}
		nt_s[i] = now_ns() - t0;

		t0 = now_ns();
		for (k = 0; k < BATCH_MAP; k++) {
			void *b = VirtualAlloc(NULL, 0x10000u, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
			(void)VirtualFree(b, 0, MEM_RELEASE);
		}
		w32_s[i] = now_ns() - t0;
	}
	print_pair("vm_alloc_free_64k", nt_s, w32_s, N, BATCH_MAP);

	/* 4. NtMapViewOfSectionEx + NtUnmapViewOfSectionEx vs MapViewOfFile3 + UnmapViewOfFileEx */
	if (ctil_nt_raw_vm_ex_avail(api)) {
		HMODULE kb = GetModuleHandleA("kernelbase.dll");
		bench_va2_fn p_va2 = NULL;
		bench_mv3_fn p_mv3 = NULL;
		bench_uvex_fn p_uvex = NULL;
		HANDLE sec = CreateFileMappingW(INVALID_HANDLE_VALUE, NULL, PAGE_READWRITE, 0, 0x10000u, NULL);
		void *ph = NULL;
		SIZE_T ph_sz = 0x10000u;
		if (kb) {
			FARPROC f1 = GetProcAddress(kb, "VirtualAlloc2");
			FARPROC f2 = GetProcAddress(kb, "MapViewOfFile3");
			FARPROC f3 = GetProcAddress(kb, "UnmapViewOfFileEx");
			if (f1 && f2 && f3) {
				memcpy(&p_va2, &f1, sizeof p_va2);
				memcpy(&p_mv3, &f2, sizeof p_mv3);
				memcpy(&p_uvex, &f3, sizeof p_uvex);
			}
		}
		if (sec && p_va2 && p_mv3 && p_uvex &&
		    ctil_nt_raw_vm_alloc_ex(api, &ph, &ph_sz, MEM_RESERVE | MEM_RESERVE_PLACEHOLDER,
					    PAGE_NOACCESS) == 0 && ph) {
			for (i = 0; i < N; i++) {
				uint64_t t0 = now_ns();
				for (k = 0; k < BATCH_MAP; k++) {
					void *b = ph;
					SIZE_T vs = 0x10000u;
					(void)ctil_nt_raw_map_section_ex(api, sec, &b, 0, &vs,
									 MEM_REPLACE_PLACEHOLDER, PAGE_READWRITE);
					(void)ctil_nt_raw_unmap_section_ex(api, ph, MEM_PRESERVE_PLACEHOLDER);
				}
				nt_s[i] = now_ns() - t0;

				t0 = now_ns();
				for (k = 0; k < BATCH_MAP; k++) {
					(void)p_mv3(sec, NULL, ph, 0, 0x10000u, MEM_REPLACE_PLACEHOLDER,
						    PAGE_READWRITE, NULL, 0);
					(void)p_uvex(ph, MEM_PRESERVE_PLACEHOLDER);
				}
				w32_s[i] = now_ns() - t0;
			}
			print_pair("vm_map_unmap_ph_64k", nt_s, w32_s, N, BATCH_MAP);
			(void)ctil_nt_raw_vm_free(api, ph, 0, MEM_RELEASE);
		}
		if (sec)
			CloseHandle(sec);
	}

	(void)ctil_nt_raw_vm_free(api, pg, 0, MEM_RELEASE);
	free(nt_s);
	free(w32_s);
}

int main(int argc, char **argv)
{
	const struct ctil_nt_raw_api *api = ctil_nt_raw_get();
	int bench = (argc > 1 && strcmp(argv[1], "--bench") == 0);

	check("resolve: resolved flag set", api->resolved == 1);
	check("resolve: core VM available", ctil_nt_raw_vm_avail(api) == 1);

	test_missing_by_name(api);
	test_core_vm(api);
	test_placeholders_and_sections(api);

	if (bench && !failed)
		run_bench(api);

	if (failed) {
		fprintf(stderr, "hostisa_nt_raw_vm: FAIL\n");
		return 1;
	}
	printf("hostisa_nt_raw_vm: PASS (vm=%d, vm_ex=%d)\n",
	       ctil_nt_raw_vm_avail(api), ctil_nt_raw_vm_ex_avail(api));
	return 0;
}
