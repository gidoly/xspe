/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Lock-free 4 KiB physical wide-memory (wmem) write-watch clock table shared by
 * Win32 (VirtualProtect PAGE_READONLY + VEH) and POSIX (mprotect PROT_READ + SIGSEGV/SIGBUS).
 *
 * Invariants:
 *  1. Fault handlers NEVER acquire any lock and NEVER call into the GPU thread or Lisp.
 *  2. host_wmem_watch_arm NEVER downgrades a gpuown PAGE_NOACCESS / PROT_NONE page to READONLY.
 *  3. wmem_watch_clock starts at 1 and increments atomically on every watched write fault
 *     or reset; lookups compare against seen_clock in O(1) before scanning 4 KiB page slots.
 */
#ifndef XSPE_RESOLUTE_COMMON_WMEM_WATCH_H
#define XSPE_RESOLUTE_COMMON_WMEM_WATCH_H

#include <stdint.h>

#define WMEM_WATCH_SLOTS 65536u
#define WMEM_WATCH_MASK  65535u
#define WMEM_WATCH_MAX_PAGES 4096u
#define WMEM_WATCH_BITSET_MAX_PA (16ull << 30)
#define WMEM_WATCH_BITSET_WORDS  65536u /* 65536 * 64 * 4 KiB = 16 GiB exact 1-bit-per-4KiB */

static uint64_t wmem_watch_clock = 1u;
static uint64_t wmem_watch_all_gen = 0u;
static uint32_t wmem_watch_active = 0u;
static uint32_t wmem_watch_in_flight = 0u;
static uint64_t wmem_watch_gen[WMEM_WATCH_SLOTS];
static uint64_t wmem_noaccess_bits[WMEM_WATCH_BITSET_WORDS];

static inline void wmem_bit_set(uint64_t *bits, uint64_t pg4k)
{
	if (pg4k < ((uint64_t)WMEM_WATCH_BITSET_WORDS << 6))
		__atomic_fetch_or(&bits[pg4k >> 6], UINT64_C(1) << (pg4k & 63u), __ATOMIC_RELEASE);
}

static inline void wmem_bit_clear(uint64_t *bits, uint64_t pg4k)
{
	if (pg4k < ((uint64_t)WMEM_WATCH_BITSET_WORDS << 6))
		__atomic_fetch_and(&bits[pg4k >> 6], ~(UINT64_C(1) << (pg4k & 63u)), __ATOMIC_RELEASE);
}

static inline int wmem_bit_test(const uint64_t *bits, uint64_t pg4k)
{
	if (pg4k >= ((uint64_t)WMEM_WATCH_BITSET_WORDS << 6))
		return 0;
	return (__atomic_load_n(&bits[pg4k >> 6], __ATOMIC_ACQUIRE) & (UINT64_C(1) << (pg4k & 63u))) != 0u;
}

static inline int wmem_noaccess_any(uint64_t sp0, uint64_t sp1)
{
	uint64_t sp;
	for (sp = sp0; sp <= sp1; sp++) {
		if (wmem_bit_test(wmem_noaccess_bits, sp))
			return 1;
	}
	return 0;
}

static inline void wmem_watch_wait_no_faults(void)
{
	while (__atomic_load_n(&wmem_watch_in_flight, __ATOMIC_SEQ_CST) != 0u) {
#if !defined(__xspe_cc__) && !defined(_MSC_VER)
#if defined(__x86_64__) || defined(_M_X64) || defined(__i386__)
		__asm__ __volatile__("pause" ::: "memory");
#elif defined(__aarch64__)
		__asm__ __volatile__("yield" ::: "memory");
#endif
#endif
	}
}

static inline uint32_t wmem_watch_slot(uint64_t pg4k)
{
	return (uint32_t)((pg4k ^ (pg4k >> 16)) & (uint64_t)WMEM_WATCH_MASK);
}

static inline void wmem_watch_cas_max(uint64_t *dst, uint64_t val)
{
	uint64_t cur = __atomic_load_n(dst, __ATOMIC_ACQUIRE);
	while (cur < val && !__atomic_compare_exchange_n(dst, &cur, val, 0, __ATOMIC_RELEASE, __ATOMIC_ACQUIRE))
		;
}

static inline void wmem_watch_fault_begin(void)
{
	__atomic_add_fetch(&wmem_watch_in_flight, 1u, __ATOMIC_SEQ_CST);
}

static inline void wmem_watch_fault_end(void)
{
	__atomic_sub_fetch(&wmem_watch_in_flight, 1u, __ATOMIC_SEQ_CST);
}

/* Async-signal-safe, lock-free notification that [pa, pa + bytes) in wmem was written. */
static inline void wmem_watch_note_write(uint64_t pa, uint64_t bytes)
{
	uint64_t p0, p1, np, c, k;
	if (bytes == 0u)
		return;
	wmem_watch_fault_begin();
	c = __atomic_add_fetch(&wmem_watch_clock, 1u, __ATOMIC_SEQ_CST);
	p0 = pa >> 12;
	p1 = (bytes > UINT64_MAX - pa ? UINT64_MAX : pa + bytes - 1u) >> 12;
	np = (p1 - p0) + 1u;
	if (np > WMEM_WATCH_MAX_PAGES) {
		wmem_watch_cas_max(&wmem_watch_all_gen, c);
		wmem_watch_fault_end();
		return;
	}
	for (k = 0; k < np; k++) {
		uint32_t s = wmem_watch_slot(p0 + k);
		wmem_watch_cas_max(&wmem_watch_gen[s], c);
	}
	wmem_watch_fault_end();
}

static inline uint64_t wmem_watch_clock_read(void)
{
	uint64_t c = __atomic_load_n(&wmem_watch_clock, __ATOMIC_SEQ_CST);
	if (__atomic_load_n(&wmem_watch_in_flight, __ATOMIC_SEQ_CST) != 0u ||
	    __atomic_load_n(&wmem_watch_clock, __ATOMIC_SEQ_CST) != c)
		return 0u;
	return c;
}

static inline void wmem_watch_reset_all(void)
{
	uint64_t c;
	wmem_watch_fault_begin();
	c = __atomic_add_fetch(&wmem_watch_clock, 1u, __ATOMIC_SEQ_CST);
	wmem_watch_cas_max(&wmem_watch_all_gen, c);
	wmem_watch_fault_end();
}

/* Returns 1 if any 4 KiB physical page in [pa, pa + bytes) was written after SINCE, else 0. */
static inline uint32_t wmem_watch_written_since(uint64_t pa, uint64_t bytes, uint64_t since)
{
	uint64_t now, allg, p0, p1, np, k;
	if (bytes == 0u)
		return 0u;
	now = __atomic_load_n(&wmem_watch_clock, __ATOMIC_SEQ_CST);
	if (__atomic_load_n(&wmem_watch_in_flight, __ATOMIC_SEQ_CST) != 0u)
		return 1u;
	if (now == since) {
		if (__atomic_load_n(&wmem_watch_in_flight, __ATOMIC_SEQ_CST) != 0u ||
		    __atomic_load_n(&wmem_watch_clock, __ATOMIC_SEQ_CST) != now)
			return 1u;
		return 0u;
	}
	allg = __atomic_load_n(&wmem_watch_all_gen, __ATOMIC_ACQUIRE);
	if (since == 0u || since > now || allg > since)
		return 1u;
	p0 = pa >> 12;
	p1 = (bytes > UINT64_MAX - pa ? UINT64_MAX : pa + bytes - 1u) >> 12;
	np = (p1 - p0) + 1u;
	if (np > WMEM_WATCH_MAX_PAGES)
		return 1u;
	for (k = 0; k < np; k++) {
		uint32_t s = wmem_watch_slot(p0 + k);
		if (__atomic_load_n(&wmem_watch_gen[s], __ATOMIC_ACQUIRE) > since)
			return 1u;
	}
	if (__atomic_load_n(&wmem_watch_in_flight, __ATOMIC_SEQ_CST) != 0u ||
	    __atomic_load_n(&wmem_watch_clock, __ATOMIC_SEQ_CST) != now)
		return 1u;
	return 0u;
}

#endif /* XSPE_RESOLUTE_COMMON_WMEM_WATCH_H */
