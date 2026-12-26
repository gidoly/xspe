/* cas128_fallback_race.c - race 128-bit fallback CAS/cmpxchg128 against 64-bit atomics on the same address.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled with -DCTIL_FORCE_CAS128_FALLBACK against win32.c or unix.c so
 * host_wmem_cas128 / host_wmem_cmpxchg128 take the host_cas_lock fallback path
 * (as on hosts without hardware 16-byte CAS, e.g. riscv64). Verifies that
 * wrapping both 128-bit and 64-bit atomics in host_line_lock/host_line_unlock
 * prevents torn 128-bit observations and lost updates.
 */
#ifdef _WIN32
#include "win32.h"
#include <windows.h>
#else
#include "unix.h"
#include <pthread.h>
#endif
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

uint8_t CTIL_N(state)[64];

extern void CTIL_N(host_wmem_reserve)(uint8_t bits);
extern uint8_t CTIL_N(host_wmem_cas128)(uint64_t ea, uint64_t oldlo, uint64_t oldhi, uint64_t newlo, uint64_t newhi);
extern CTIL_N(u128) CTIL_N(host_wmem_cmpxchg128)(uint64_t ea, CTIL_N(u128) v, CTIL_N(u128) c);
extern void CTIL_N(host_line_lock)(uint64_t ea);
extern void CTIL_N(host_line_unlock)(uint64_t ea);

#define TARGET_EA ((uint64_t)0x10000u)
#define ITERS     25000

static volatile int g_torn = 0;
static volatile int g_fail = 0;

/* Invariant on (lo, hi) at TARGET_EA:
 *   lo[31:0]  = 128-bit cas128 counter
 *   lo[63:32] = 128-bit cmpxchg128 counter
 *   hi[31:0]  = 64-bit cas64 counter (in upper halfword TARGET_EA+8)
 *   hi[63:32] = lo[31:0] ^ lo[63:32] ^ 0xA5A55A5Au (checksum updated atomically by 128-bit ops)
 * Wait: 64-bit threads only touch lo[63:32] or hi[31:0]? Even stronger:
 *   - T0 (cas128):      atomically increments lo by 1 AND sets hi = ~lo (preserves hi == ~lo!)
 *   - T1 (cmpxchg128):  atomically increments lo by 1 AND sets hi = ~lo (preserves hi == ~lo!)
 *   - T2 (cas64 pair):  under host_line_lock, reads lo, CAS64 lo -> lo+1, writes hi = ~new_lo (preserves hi == ~lo!)
 *   - T3 (rmw64 add):   under host_line_lock, RMW64-add lo by 1 and updates hi = ~(old_lo+1) (preserves hi == ~lo!)
 * Any interleaving between 128-bit fallback (host_cas_lock) and 64-bit atomics WITHOUT mutual
 * line-lock exclusion would immediately break hi == ~lo (torn 128-bit pair) or lose increments!
 */
#ifdef _WIN32
static DWORD WINAPI worker_fn(LPVOID arg)
#else
static void *worker_fn(void *arg)
#endif
{
	int id = *(int *)arg;
	int i;
	for (i = 0; i < ITERS; i++) {
		if (id == 0) {
			/* 128-bit host_wmem_cas128 under host_line_lock */
			for (;;) {
				uint64_t lo, hi, nlo, nhi;
				uint8_t ok;
				CTIL_N(host_line_lock)(TARGET_EA);
				lo = CTIL_N(host_wmem_read64)(TARGET_EA);
				hi = CTIL_N(host_wmem_read64)(TARGET_EA + 8);
				if (hi != ~lo)
					__atomic_store_n(&g_torn, 1, __ATOMIC_RELAXED);
				nlo = lo + 1u;
				nhi = ~nlo;
				ok = CTIL_N(host_wmem_cas128)(TARGET_EA, lo, hi, nlo, nhi);
				CTIL_N(host_line_unlock)(TARGET_EA);
				if (ok)
					break;
			}
		} else if (id == 1) {
			/* 128-bit host_wmem_cmpxchg128 under host_line_lock */
			for (;;) {
				uint64_t lo, hi;
				CTIL_N(u128) cmp, val, old;
				CTIL_N(host_line_lock)(TARGET_EA);
				lo = CTIL_N(host_wmem_read64)(TARGET_EA);
				hi = CTIL_N(host_wmem_read64)(TARGET_EA + 8);
				if (hi != ~lo)
					__atomic_store_n(&g_torn, 1, __ATOMIC_RELAXED);
				cmp.lo = lo;
				cmp.hi = hi;
				val.lo = lo + 1u;
				val.hi = ~val.lo;
				old = CTIL_N(host_wmem_cmpxchg128)(TARGET_EA, val, cmp);
				CTIL_N(host_line_unlock)(TARGET_EA);
				if (old.hi != ~old.lo)
					__atomic_store_n(&g_torn, 1, __ATOMIC_RELAXED);
				if (old.lo == cmp.lo && old.hi == cmp.hi)
					break;
			}
		} else if (id == 2) {
			/* 64-bit host_wmem_cas64 racing on the exact same 128-bit address under host_line_lock */
			for (;;) {
				uint64_t lo, hi, nlo;
				uint8_t ok;
				CTIL_N(host_line_lock)(TARGET_EA);
				lo = CTIL_N(host_wmem_read64)(TARGET_EA);
				hi = CTIL_N(host_wmem_read64)(TARGET_EA + 8);
				if (hi != ~lo)
					__atomic_store_n(&g_torn, 1, __ATOMIC_RELAXED);
				nlo = lo + 1u;
				ok = CTIL_N(host_wmem_cas64)(TARGET_EA, lo, nlo);
				if (ok)
					CTIL_N(host_wmem_write64)(TARGET_EA + 8, ~nlo);
				CTIL_N(host_line_unlock)(TARGET_EA);
				if (ok)
					break;
			}
		} else {
			/* 64-bit host_wmem_rmw64 (add=0) racing on TARGET_EA under host_line_lock */
			uint64_t old_lo, hi;
			CTIL_N(host_line_lock)(TARGET_EA);
			hi = CTIL_N(host_wmem_read64)(TARGET_EA + 8);
			old_lo = CTIL_N(host_wmem_rmw64)(TARGET_EA, 0, 1u, 0u);
			if (hi != ~old_lo)
				__atomic_store_n(&g_torn, 1, __ATOMIC_RELAXED);
			CTIL_N(host_wmem_write64)(TARGET_EA + 8, ~(old_lo + 1u));
			CTIL_N(host_line_unlock)(TARGET_EA);
		}
	}
#ifdef _WIN32
	return 0;
#else
	return NULL;
#endif
}

void CTIL_N(main)(void)
{
	int ids[4] = { 0, 1, 2, 3 };
	uint64_t lo, hi;
	int i;

	CTIL_N(host_wmem_reserve)(36);
	CTIL_N(host_wmem_write64)(TARGET_EA, 0u);
	CTIL_N(host_wmem_write64)(TARGET_EA + 8, ~((uint64_t)0u));

	/* Verify single-thread fallback semantics directly */
	if (CTIL_N(host_wmem_cas128)(TARGET_EA, 0u, ~((uint64_t)0u), 1u, ~((uint64_t)1u)) != 1u) {
		fprintf(stderr, "cas128 fallback initial swap failed\n");
		exit(1);
	}
	if (CTIL_N(host_wmem_cas128)(TARGET_EA, 0u, ~((uint64_t)0u), 2u, ~((uint64_t)2u)) != 0u) {
		fprintf(stderr, "cas128 fallback mismatch succeeded unexpectedly\n");
		exit(1);
	}
	CTIL_N(host_wmem_write64)(TARGET_EA, 0u);
	CTIL_N(host_wmem_write64)(TARGET_EA + 8, ~((uint64_t)0u));

#ifdef _WIN32
	{
		HANDLE th[4];
		for (i = 0; i < 4; i++) {
			th[i] = CreateThread(NULL, 0, worker_fn, &ids[i], 0, NULL);
			if (!th[i]) {
				fprintf(stderr, "CreateThread failed\n");
				exit(1);
			}
		}
		WaitForMultipleObjects(4, th, TRUE, INFINITE);
		for (i = 0; i < 4; i++)
			CloseHandle(th[i]);
	}
#else
	{
		pthread_t th[4];
		for (i = 0; i < 4; i++) {
			if (pthread_create(&th[i], NULL, worker_fn, &ids[i]) != 0) {
				fprintf(stderr, "pthread_create failed\n");
				exit(1);
			}
		}
		for (i = 0; i < 4; i++)
			pthread_join(th[i], NULL);
	}
#endif

	lo = CTIL_N(host_wmem_read64)(TARGET_EA);
	hi = CTIL_N(host_wmem_read64)(TARGET_EA + 8);
	if (g_torn || g_fail || lo != (uint64_t)(4 * ITERS) || hi != ~lo) {
		fprintf(stderr, "FAIL: torn=%d lo=%llu hi=0x%016llx want=%u\n",
			g_torn, (unsigned long long)lo, (unsigned long long)hi, (unsigned)(4 * ITERS));
		exit(1);
	}
	printf("cas128_fallback_race: PASS (4 threads x %d iters = %llu, 0 torn)\n",
	       ITERS, (unsigned long long)lo);
}
