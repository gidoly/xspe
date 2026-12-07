/* win32.c - the win32 resolute's out-of-line host functions and start-up.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Minimal Windows resolute for PR 1: console output, demand-committed flat and
 * wide guest memory (VirtualAlloc + vectored exception handler), monotonic
 * clocks (QueryPerformanceCounter), and process start-up. Features not yet
 * implemented on Win32 (memory aliasing) trap or refuse explicitly, once.
 */
#define WIN32_LEAN_AND_MEAN
#include <windows.h>

#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "ctilrt.h"
#include "win32.h"

uint8_t *CTIL_N(mem);
uint8_t *CTIL_N(wmem);

static uint64_t wmem_size;
static int CTIL_N(argc);
static char **CTIL_N(argv);
static int exit_status;

void CTIL_N(trap)(const char *what, const char *where)
{
	fflush(stdout);
	fprintf(stderr, CTIL_NAME ": trap: %s at %s\n", what, where);
	abort();
}

/* ---- console (src/core/console.lisp) ---- */

static int console_error;
#define CONSOLE (console_error ? stderr : stdout)
static int console_mid;

static void console_ends(int c)
{
	if (!console_error)
		console_mid = c != '\n';
}

void CTIL_N(host_write_string)(const char *s)
{
	fputs(s, CONSOLE);
	if (*s)
		console_ends((unsigned char)s[strlen(s) - 1]);
}

void CTIL_N(host_write_dec)(int64_t x)
{
	fprintf(CONSOLE, "%" PRId64, x);
	console_ends(0);
}

void CTIL_N(host_write_udec)(uint64_t x)
{
	fprintf(CONSOLE, "%" PRIu64, x);
	console_ends(0);
}

void CTIL_N(host_write_hex)(uint64_t x, uint8_t digits)
{
	fprintf(CONSOLE, "%0*" PRIX64, (int)digits, x);
	console_ends(0);
}

void CTIL_N(host_newline)(void)
{
	putc('\n', CONSOLE);
	console_ends('\n');
}

void CTIL_N(host_fresh_line)(void)
{
	if (console_mid) {
		putc('\n', stdout);
		console_mid = 0;
	}
}

void CTIL_N(host_write_char)(uint32_t c)
{
	putc((int)(c & 0xFFu), CONSOLE);
	console_ends((int)(c & 0xFFu));
}

void CTIL_N(host_console_error)(uint8_t on)
{
	fflush(CONSOLE);
	console_error = on != 0;
}

/* ---- clocks ---- */

static uint64_t mono_ns(void)
{
	static LARGE_INTEGER freq;
	LARGE_INTEGER now;
	if (freq.QuadPart == 0)
		QueryPerformanceFrequency(&freq);
	QueryPerformanceCounter(&now);
	return (uint64_t)(now.QuadPart / freq.QuadPart) * UINT64_C(1000000000) +
	       (uint64_t)(now.QuadPart % freq.QuadPart) * UINT64_C(1000000000) / (uint64_t)freq.QuadPart;
}

uint64_t CTIL_N(host_timebase)(void)
{
	uint64_t ns = mono_ns();
	return ns / UINT64_C(1000000000) * UINT64_C(79800000) +
	       ns % UINT64_C(1000000000) * UINT64_C(798) / UINT64_C(10000);
}

uint64_t CTIL_N(host_a64_counter)(uint32_t hz)
{
	uint64_t ns = mono_ns();
	return ns / UINT64_C(1000000000) * hz + ns % UINT64_C(1000000000) * hz / UINT64_C(1000000000);
}

uint64_t CTIL_N(host_a32_counter)(void)
{
	return CTIL_N(host_a64_counter)(19200000u);
}

uint64_t CTIL_N(host_time_usec)(uint32_t clock)
{
	(void)clock;
	return mono_ns() / UINT64_C(1000);
}

uint64_t CTIL_N(host_sched_usec)(void)
{
	return mono_ns() / UINT64_C(1000);
}

/* ---- guest memory: demand-committed VirtualAlloc via VEH ---- */

static int try_commit_in(uintptr_t addr, uint8_t *base, uint64_t size)
{
	uintptr_t lo, hi, page;
	SIZE_T chunk;
	if (!base || size == 0)
		return 0;
	lo = (uintptr_t)base;
	hi = lo + (uintptr_t)size;
	if (addr < lo || addr >= hi)
		return 0;
	/* Commit 64 KiB when aligned inside the reservation, else 4 KiB */
	page = addr & ~(uintptr_t)0xFFFFu;
	chunk = 0x10000u;
	if (page < lo || page + chunk > hi) {
		page = addr & ~(uintptr_t)0xFFFu;
		chunk = 0x1000u;
	}
	return VirtualAlloc((void *)page, chunk, MEM_COMMIT, PAGE_READWRITE) != NULL;
}

static LONG CALLBACK mem_veh(EXCEPTION_POINTERS *ep)
{
	if (ep->ExceptionRecord->ExceptionCode == EXCEPTION_ACCESS_VIOLATION &&
	    ep->ExceptionRecord->NumberParameters >= 2) {
		uintptr_t addr = (uintptr_t)ep->ExceptionRecord->ExceptionInformation[1];
		if (try_commit_in(addr, CTIL_N(mem), CTIL_MEM_SIZE + 4096u))
			return EXCEPTION_CONTINUE_EXECUTION;
		if (try_commit_in(addr, CTIL_N(wmem), wmem_size + 4096u))
			return EXCEPTION_CONTINUE_EXECUTION;
	}
	return EXCEPTION_CONTINUE_SEARCH;
}

static int mem_map(void)
{
	void *m;
	if (!AddVectoredExceptionHandler(1, mem_veh))
		return -1;
	m = VirtualAlloc(NULL, (SIZE_T)(CTIL_MEM_SIZE + 4096u), MEM_RESERVE, PAGE_NOACCESS);
	if (!m)
		return -1;
	CTIL_N(mem) = (uint8_t *)m;
	return 0;
}

void CTIL_N(host_mem_outside)(uint32_t ea)
{
	fflush(stdout);
	fprintf(stderr, CTIL_NAME ": guest address 0x%08" PRIX32 " is outside the mapped window (top 0x%08" PRIX32 ")\n",
		ea, (uint32_t)CTIL_MEM_TOP);
	abort();
}

uint32_t CTIL_N(host_mem_base)(void)
{
	return (uint32_t)(uintptr_t)CTIL_N(mem);
}

uint64_t CTIL_N(host_mem_hash)(uint32_t ea, uint32_t bytes)
{
	uint64_t h = UINT64_C(0xCBF29CE484222325), w;
	uint32_t i = 0, k;
#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
	if (CTIL_MEM_RANGE_FITS(ea, bytes)) {
		const uint8_t *p = CTIL_N(mem_span)(ea, bytes);
		if (p) {
			for (; i + 8 <= bytes; i += 8) {
				memcpy(&w, p + i, 8);
				h = (h ^ w) * UINT64_C(0x9E3779B97F4A7C15);
				h ^= h >> 32;
			}
		}
	}
#endif
	for (; i + 8 <= bytes; i += 8) {
		w = 0;
		for (k = 0; k < 8; k++)
			w |= (uint64_t)*CTIL_N(mem_at)((uint32_t)(ea + i + k)) << (8 * k);
		h = (h ^ w) * UINT64_C(0x9E3779B97F4A7C15);
		h ^= h >> 32;
	}
	for (; i < bytes; i++)
		h = (h ^ *CTIL_N(mem_at)((uint32_t)(ea + i))) * UINT64_C(0x100000001B3);
	return h;
}

void CTIL_N(host_mem_zero)(uint32_t ea, uint32_t bytes)
{
	uint32_t i;
	if (bytes != 0 && bytes - 1u <= CTIL_MEM_TOP && CTIL_MEM_FITS(ea, bytes)) {
		uint8_t *p = CTIL_N(mem_span)(ea, bytes);
		if (p) {
			memset(p, 0, bytes);
			return;
		}
	}
	for (i = 0; i < bytes; i++)
		*CTIL_N(mem_at)((uint32_t)(ea + i)) = 0;
}

void CTIL_N(host_wmem_reserve)(uint8_t bits)
{
	void *m;
	if (CTIL_N(wmem))
		return;
	if (bits >= 64)
		CTIL_N(trap)("wide guest space is too large", "CTIL_N(host_wmem_reserve)");
	wmem_size = UINT64_C(1) << bits;
	m = VirtualAlloc(NULL, (SIZE_T)(wmem_size + 4096u), MEM_RESERVE, PAGE_NOACCESS);
	if (!m)
		CTIL_N(trap)("VirtualAlloc of the wide guest space failed", "CTIL_N(host_wmem_reserve)");
	CTIL_N(wmem) = (uint8_t *)m;
}

void CTIL_N(host_wmem_zero)(uint64_t to, uint64_t size)
{
	if (size == 0)
		return;
	memset(CTIL_N(wmem) + to, 0, (size_t)size);
}

void CTIL_N(host_wmem_alias)(uint64_t to, uint64_t from, uint64_t size)
{
	(void)to;
	(void)from;
	(void)size;
	CTIL_N(trap)("wide memory aliasing is not yet implemented on win32", "CTIL_N(host_wmem_alias)");
}

void CTIL_N(host_wmem_unalias)(uint64_t to, uint64_t size)
{
	(void)to;
	(void)size;
	CTIL_N(trap)("wide memory unaliasing is not yet implemented on win32", "CTIL_N(host_wmem_unalias)");
}

void CTIL_N(host_fmem_share)(uint32_t from, uint32_t size)
{
	(void)from;
	(void)size;
	CTIL_N(trap)("flat memory sharing is not yet implemented on win32", "CTIL_N(host_fmem_share)");
}

void CTIL_N(host_fmem_alias)(uint32_t to, uint32_t from, uint32_t size)
{
	(void)to;
	(void)from;
	(void)size;
	CTIL_N(trap)("flat memory aliasing is not yet implemented on win32", "CTIL_N(host_fmem_alias)");
}

void CTIL_N(host_fmem_unalias)(uint32_t to, uint32_t size)
{
	(void)to;
	(void)size;
	CTIL_N(trap)("flat memory unaliasing is not yet implemented on win32", "CTIL_N(host_fmem_unalias)");
}

/* ---- atomics ---- */

static SRWLOCK cas_lock = SRWLOCK_INIT;

void CTIL_N(host_cas_lock)(void)
{
	AcquireSRWLockExclusive(&cas_lock);
}

void CTIL_N(host_cas_unlock)(void)
{
	ReleaseSRWLockExclusive(&cas_lock);
}

uint8_t CTIL_N(host_wmem_cas128)(uint64_t ea, uint64_t oldlo, uint64_t oldhi, uint64_t newlo, uint64_t newhi)
{
	uint8_t r;
	CTIL_N(host_cas_lock)();
	r = CTIL_N(host_wmem_read64)(ea) == oldlo && CTIL_N(host_wmem_read64)(ea + 8) == oldhi;
	if (r) {
		CTIL_N(host_wmem_write64)(ea, newlo);
		CTIL_N(host_wmem_write64)(ea + 8, newhi);
	}
	CTIL_N(host_cas_unlock)();
	return r;
}

CTIL_N(u128) CTIL_N(host_wmem_cmpxchg128)(uint64_t ea, CTIL_N(u128) v, CTIL_N(u128) c)
{
	CTIL_N(u128) o;
	CTIL_N(host_cas_lock)();
	o.lo = CTIL_N(host_wmem_read64)(ea);
	o.hi = CTIL_N(host_wmem_read64)(ea + 8);
	if (o.lo == c.lo && o.hi == c.hi) {
		CTIL_N(host_wmem_write64)(ea, v.lo);
		CTIL_N(host_wmem_write64)(ea + 8, v.hi);
	}
	CTIL_N(host_cas_unlock)();
	return o;
}

/* ---- CLI, process, misc ---- */

void CTIL_N(host_write_bytes)(uint32_t ea, uint32_t len)
{
	uint32_t i;
	for (i = 0; i < len; i++)
		putc(*CTIL_N(mem_at)((uint32_t)(ea + i)), stdout);
}

int32_t CTIL_N(host_arg)(uint32_t i, uint32_t ea, uint32_t max)
{
	size_t n;
	if (i >= (uint32_t)CTIL_N(argc))
		return -1;
	n = strlen(CTIL_N(argv)[i]);
	if (n > max)
		n = max;
	CTIL_N(mem_copy_to)(ea, (const uint8_t *)CTIL_N(argv)[i], (uint32_t)n);
	return (int32_t)n;
}

void CTIL_N(host_process_exit)(int32_t status)
{
	exit_status = (int)status;
	fflush(stdout);
	exit(exit_status);
}

int32_t CTIL_N(host_stop_requested)(void)
{
	return 0;
}

int32_t CTIL_N(host_rsx_dump_open)(uint32_t kind, uint64_t id)
{
	(void)kind;
	(void)id;
	return 0;
}

void CTIL_N(host_rsx_dump_word)(uint32_t w)
{
	(void)w;
}

void CTIL_N(host_rsx_dump_close)(void)
{
}

/* the entry the description defines with (define-entry ... "main" ...) */
void CTIL_N(main)(void);

int main(int argc, char **argv)
{
	if (mem_map() != 0) {
		fprintf(stderr, CTIL_NAME ": VirtualAlloc of guest memory failed (error %lu)\n",
			(unsigned long)GetLastError());
		return 1;
	}
	CTIL_N(argc) = argc;
	CTIL_N(argv) = argv;
	CTIL_N(main)();
	fflush(stdout);
	return exit_status;
}
