/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Unit and concurrency stress tests for tools/ctil/resolute/common/wmem_watch.h
 * and tools/ctil/resolute/common/async_wmem_watch.h (both threaded and -DCTIL_ONE_THREAD). */

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "wmem_watch.h"
#include "async_wmem_watch.h"

#define CHECK(cond, msg)                                                                           \
	do {                                                                                       \
		if (!(cond)) {                                                                     \
			fprintf(stderr, "FAIL (%s:%d): %s\n", __FILE__, __LINE__, (msg));          \
			exit(1);                                                                   \
		}                                                                                  \
	} while (0)

struct mock_watch_ctx {
#ifdef CTIL_ONE_THREAD
	int unused_lock;
#elif defined(_WIN32)
	CRITICAL_SECTION lock;
#else
	pthread_mutex_t lock;
#endif
	uint64_t protect_calls;
	uint64_t protect_pages;
	uint64_t drain_calls;
	uint64_t last_pa;
	uint64_t last_bytes;
	uint64_t noaccess_violations;
	uint64_t call_pas[256];
	uint64_t call_bytes[256];
	uint32_t call_count;
};

static void mock_lock_init(struct mock_watch_ctx *m)
{
	memset(m, 0, sizeof(*m));
#ifdef CTIL_ONE_THREAD
	(void)m;
#elif defined(_WIN32)
	InitializeCriticalSection(&m->lock);
#else
	pthread_mutex_init(&m->lock, NULL);
#endif
}

static void mock_lock_destroy(struct mock_watch_ctx *m)
{
#ifdef CTIL_ONE_THREAD
	(void)m;
#elif defined(_WIN32)
	DeleteCriticalSection(&m->lock);
#else
	pthread_mutex_destroy(&m->lock);
#endif
}

static void mock_lock(struct mock_watch_ctx *m)
{
#ifdef CTIL_ONE_THREAD
	(void)m;
#elif defined(_WIN32)
	EnterCriticalSection(&m->lock);
#else
	pthread_mutex_lock(&m->lock);
#endif
}

static void mock_unlock(struct mock_watch_ctx *m)
{
#ifdef CTIL_ONE_THREAD
	(void)m;
#elif defined(_WIN32)
	LeaveCriticalSection(&m->lock);
#else
	pthread_mutex_unlock(&m->lock);
#endif
}

static void mock_reset_stats(struct mock_watch_ctx *m)
{
	mock_lock(m);
	m->protect_calls = 0u;
	m->protect_pages = 0u;
	m->drain_calls = 0u;
	m->last_pa = 0u;
	m->last_bytes = 0u;
	m->noaccess_violations = 0u;
	m->call_count = 0u;
	mock_unlock(m);
}

/* Mock backend protect callback mirroring win32.c / unix.c safety invariants:
 *  - Never downgrades any page in wmem_noaccess_bits.
 *  - Sets wmem_armed_bits with RELEASE strictly after protect succeeds.
 *  - Handles concurrent fault via clock/wait_no_faults Dekker check. */
static int mock_rearm_cb(void *ctx, uint64_t pa, uint64_t bytes)
{
	struct mock_watch_ctx *m = (struct mock_watch_ctx *)ctx;
	uint64_t sp0, sp1, sp;
	wmem_watch_word c0;

	if (bytes == 0u)
		return 0;
	sp0 = pa >> 12;
	sp1 = (pa + bytes - 1u) >> 12;

	mock_lock(m);
	if (wmem_noaccess_any(sp0, sp1)) {
		/* Under lock, a concurrent gpuown transition could have set noaccess;
		 * verify we never arm those pages. */
		for (sp = sp0; sp <= sp1; sp++) {
			if (wmem_bit_test(wmem_noaccess_bits, sp))
				continue;
			c0 = __atomic_load_n(&wmem_watch_clock, __ATOMIC_SEQ_CST);
			wmem_bit_set(wmem_armed_bits, sp);
			__atomic_thread_fence(__ATOMIC_SEQ_CST);
			wmem_watch_wait_no_faults();
			if (wmem_watch_written_since(sp << 12, 4096u, c0) != 0u) {
				wmem_bit_clear(wmem_armed_bits, sp);
				wmem_rearm_hint_set(sp << 12);
			}
		}
		mock_unlock(m);
		return 0;
	}
	c0 = __atomic_load_n(&wmem_watch_clock, __ATOMIC_SEQ_CST);
	m->protect_calls++;
	m->protect_pages += (sp1 - sp0) + 1u;
	m->last_pa = pa;
	m->last_bytes = bytes;
	if (m->call_count < 256u) {
		m->call_pas[m->call_count] = pa;
		m->call_bytes[m->call_count] = bytes;
		m->call_count++;
	}
	for (sp = sp0; sp <= sp1; sp++) {
		if (wmem_bit_test(wmem_noaccess_bits, sp))
			m->noaccess_violations++;
		wmem_bit_set(wmem_armed_bits, sp);
	}
	__atomic_thread_fence(__ATOMIC_SEQ_CST);
	wmem_watch_wait_no_faults();
	if (wmem_watch_written_since(pa, bytes, c0) != 0u) {
		for (sp = sp0; sp <= sp1; sp++) {
			if (wmem_watch_written_since(sp << 12, 4096u, c0) != 0u) {
				wmem_bit_clear(wmem_armed_bits, sp);
				wmem_rearm_hint_set(sp << 12);
			}
		}
	}
	mock_unlock(m);
	return 0;
}

static void mock_drain_cb(void *ctx)
{
	struct mock_watch_ctx *m = (struct mock_watch_ctx *)ctx;
	__atomic_fetch_add(&m->drain_calls, 1u, __ATOMIC_RELAXED);
}

/* Mock arm helper mirroring host_wmem_watch_arm lock-free fast path + coalesced slow path. */
static int mock_arm_range(struct mock_watch_ctx *m, struct async_wmem_watch *w, uint64_t pa, uint64_t bytes)
{
	uint64_t sp0, sp1, sp;
	if (bytes == 0u)
		return 0;
	sp0 = pa >> 12;
	sp1 = (pa + bytes - 1u) >> 12;
	if (wmem_bits_all_armed_and_accessible(sp0, sp1)) {
		async_wmem_watch_poke(w);
		return 0;
	}
	mock_lock(m);
	if (wmem_noaccess_any(sp0, sp1)) {
		mock_unlock(m);
		return -1;
	}
	/* Coalesce contiguous unarmed pages in [sp0, sp1] into single protect callback. */
	sp = sp0;
	while (sp <= sp1) {
		uint64_t r0, r1;
		while (sp <= sp1 && wmem_bit_test(wmem_armed_bits, sp))
			sp++;
		if (sp > sp1)
			break;
		r0 = sp;
		while (sp <= sp1 && !wmem_bit_test(wmem_armed_bits, sp))
			sp++;
		r1 = sp - 1u;
		m->protect_calls++;
		m->protect_pages += (r1 - r0) + 1u;
		m->last_pa = r0 << 12;
		m->last_bytes = ((r1 - r0) + 1u) << 12;
		for (uint64_t k = r0; k <= r1; k++) {
			wmem_bit_set(wmem_armed_bits, k);
			wmem_bit_set(wmem_was_armed_bits, k);
		}
	}
	mock_unlock(m);
	async_wmem_watch_poke(w);
	return 0;
}

static void sim_write_fault(uint64_t pa)
{
	uint64_t sp = pa >> 12;
	wmem_watch_fault_begin();
	__atomic_thread_fence(__ATOMIC_SEQ_CST);
	if (!wmem_bit_test(wmem_noaccess_bits, sp)) {
		wmem_bit_clear(wmem_armed_bits, sp);
		wmem_rearm_hint_set(pa);
		wmem_watch_note_write(pa, 4096u);
	}
	wmem_watch_fault_end();
}

/* Test 1: Armed-bitset fast-path hit/miss + 64 contiguous pages coalesced into 1 callback,
 * and re-arming triggers 0 protect callbacks. */
static void test_fastpath_and_coalesce(void)
{
	struct mock_watch_ctx m;
	struct async_wmem_watch w;
	uint64_t base_pa = UINT64_C(0x100000); /* 1 MiB (page 256, inside chunk 0) */
	uint64_t i;
	int started;

	wmem_watch_clear_all_bits();
	wmem_watch_reset_all();
	__atomic_store_n(&wmem_watch_active, 1u, __ATOMIC_RELEASE);
	mock_lock_init(&m);

	started = async_wmem_watch_start(&w, mock_rearm_cb, mock_drain_cb, &m, 4096u,
					 UINT64_C(64) << 20, 0u);
#ifdef CTIL_ONE_THREAD
	CHECK(started == 0, "CTIL_ONE_THREAD must not spawn a worker thread");
#else
	CHECK(started == 1, "threaded build must start worker thread");
#endif

	/* Before arming: fast-path bitset check must miss. */
	CHECK(wmem_bits_all_armed_and_accessible(base_pa >> 12, (base_pa >> 12) + 63u) == 0,
	      "unarmed range must miss fast path");

	/* Arm 64 contiguous pages -> 1 coalesced protect call. */
	CHECK(mock_arm_range(&m, &w, base_pa, 64u * 4096u) == 0, "arm 64 pages");
	CHECK(m.protect_calls == 1u, "initial 64-page arm must coalesce into 1 protect call");
	CHECK(m.protect_pages == 64u, "initial 64-page arm must protect 64 pages");
	CHECK(wmem_bits_all_armed_and_accessible(base_pa >> 12, (base_pa >> 12) + 63u) == 1,
	      "armed range must hit fast path");

	/* Arming seqlock gate: odd seq rejects fast path, and begin+end advances seq by +2 (no ABA). */
	{
		wmem_watch_word s0 = __atomic_load_n(&wmem_arming_seq, __ATOMIC_ACQUIRE);
		CHECK((s0 & (wmem_watch_word)1u) == 0u, "wmem_arming_seq must be even at rest");
		wmem_arming_begin();
		CHECK((__atomic_load_n(&wmem_arming_seq, __ATOMIC_ACQUIRE) & (wmem_watch_word)1u) == 1u,
		      "wmem_arming_seq must be odd during arming");
		CHECK(wmem_fast_armed_check(base_pa >> 12, (base_pa >> 12) + 63u) == 0,
		      "wmem_fast_armed_check must fall through while wmem_arming_seq is odd");
		wmem_arming_end();
		CHECK(__atomic_load_n(&wmem_arming_seq, __ATOMIC_ACQUIRE) == s0 + (wmem_watch_word)2u,
		      "wmem_arming_seq must advance monotonically by +2 across begin+end (no ABA)");
		CHECK(wmem_fast_armed_check(base_pa >> 12, (base_pa >> 12) + 63u) == 1,
		      "wmem_fast_armed_check must succeed once wmem_arming_seq is even and stable");
	}

	/* wmem_watch_clear_range must clear both armed and was_armed bits. */
	wmem_watch_clear_range(base_pa, 4u * 4096u);
	CHECK(wmem_bit_test(wmem_armed_bits, base_pa >> 12) == 0 &&
	      wmem_bit_test(wmem_was_armed_bits, base_pa >> 12) == 0,
	      "wmem_watch_clear_range must clear both armed and was_armed bits");
	CHECK(mock_arm_range(&m, &w, base_pa, 4u * 4096u) == 0, "re-arm cleared subrange");

	/* Re-arming already-armed range must hit lock-free fast path -> 0 protect calls. */
	mock_reset_stats(&m);
	CHECK(mock_arm_range(&m, &w, base_pa, 64u * 4096u) == 0, "re-arm hit fast path");
	CHECK(m.protect_calls == 0u, "already-armed range must trigger 0 protect callbacks");

	/* Fault all 64 contiguous pages, then poke + drain worker -> 1 coalesced protect callback. */
	for (i = 0u; i < 64u; i++)
		sim_write_fault(base_pa + i * 4096u);
	CHECK(wmem_bits_all_armed_and_accessible(base_pa >> 12, (base_pa >> 12) + 63u) == 0,
	      "faulted range must miss fast path");

	async_wmem_watch_poke(&w);
	async_wmem_watch_drain(&w);

	CHECK(m.protect_calls == 1u, "64 contiguous faulted pages must coalesce into 1 rearm callback");
	CHECK(m.protect_pages == 64u, "rearm callback must cover all 64 pages");
	CHECK(m.last_pa == base_pa && m.last_bytes == 64u * 4096u, "rearm range must match exact 64-page span");
	CHECK(m.drain_calls == 1u, "drain_fn must fire once when rearm work was done");
	CHECK(wmem_bits_all_armed_and_accessible(base_pa >> 12, (base_pa >> 12) + 63u) == 1,
	      "range must be armed again after worker sweep");

	/* Re-arming again after worker re-armed must trigger 0 protect callbacks. */
	mock_reset_stats(&m);
	CHECK(mock_arm_range(&m, &w, base_pa, 64u * 4096u) == 0, "post-rearm arm must hit fast path");
	async_wmem_watch_poke(&w);
	async_wmem_watch_drain(&w);
	CHECK(m.protect_calls == 0u, "second re-arm with no faults must trigger 0 protect callbacks");

	/* Cross-word and cross-2MiB-chunk boundary coalescing (pages 508..516). */
	{
		uint64_t cross_pa = UINT64_C(508) << 12;
		uint64_t cross_bytes = 9u * 4096u; /* spans 2 MiB boundary at page 512 */
		CHECK(mock_arm_range(&m, &w, cross_pa, cross_bytes) == 0, "arm cross-chunk range");
		mock_reset_stats(&m);
		for (i = 0u; i < 9u; i++)
			sim_write_fault(cross_pa + i * 4096u);
		async_wmem_watch_poke(&w);
		async_wmem_watch_drain(&w);
		CHECK(m.protect_calls == 1u, "cross-2MiB-chunk contiguous pages must coalesce into 1 run");
		CHECK(m.last_pa == cross_pa && m.last_bytes == cross_bytes, "cross-chunk span must match");
		CHECK(wmem_bits_all_armed_and_accessible(508u, 516u) == 1, "cross-chunk range armed");
	}

	async_wmem_watch_stop(&w);
	mock_lock_destroy(&m);
}

/* Test 2: wmem_noaccess_bits non-downgrade invariant (4 KiB and 16 KiB host pages). */
static void test_noaccess_non_downgrade(void)
{
	struct mock_watch_ctx m;
	struct async_wmem_watch w;
	uint64_t i;

	wmem_watch_clear_all_bits();
	wmem_watch_reset_all();
	__atomic_store_n(&wmem_watch_active, 1u, __ATOMIC_RELEASE);
	mock_lock_init(&m);

	(void)async_wmem_watch_start(&w, mock_rearm_cb, NULL, &m, 4096u, UINT64_C(64) << 20, 0u);

	/* Mark pages 0..63 as previously armed, unarmed now, with pages 20..29 marked noaccess. */
	for (i = 0u; i < 64u; i++)
		wmem_bit_set(wmem_was_armed_bits, i);
	for (i = 20u; i <= 29u; i++)
		wmem_bit_set(wmem_noaccess_bits, i);
	wmem_rearm_hint_set(0u);

	async_wmem_watch_poke(&w);
	async_wmem_watch_drain(&w);

	CHECK(m.noaccess_violations == 0u, "worker must NEVER touch a noaccess page");
	CHECK(m.call_count == 2u, "noaccess hole must split 0..63 into 2 runs (0..19 and 30..63)");
	CHECK(m.call_pas[0] == 0u && m.call_bytes[0] == 20u * 4096u, "first run must be pages 0..19");
	CHECK(m.call_pas[1] == 30u * 4096u && m.call_bytes[1] == 34u * 4096u, "second run must be pages 30..63");
	CHECK(wmem_bits_all_armed_and_accessible(0u, 19u) == 1, "pages 0..19 armed");
	CHECK(wmem_bits_all_armed_and_accessible(30u, 63u) == 1, "pages 30..63 armed");
	CHECK(wmem_bits_all_armed_and_accessible(0u, 63u) == 0, "full range must fail fast path due to noaccess");
	for (i = 20u; i <= 29u; i++)
		CHECK(wmem_bit_test(wmem_armed_bits, i) == 0, "noaccess page must remain unarmed");
	async_wmem_watch_stop(&w);

	/* Also verify 16 KiB OS page size: a single 4 KiB noaccess subpage must skip the entire 16 KiB OS page. */
	wmem_watch_clear_all_bits();
	mock_reset_stats(&m);
	(void)async_wmem_watch_start(&w, mock_rearm_cb, NULL, &m, 16384u, UINT64_C(64) << 20,
				     ASYNC_SUBMIT_MODE_DETERMINISTIC);
	for (i = 0u; i < 12u; i++)
		wmem_bit_set(wmem_was_armed_bits, i);
	/* Page 5 is inside 16 KiB OS page [4..7]. */
	wmem_bit_set(wmem_noaccess_bits, 5u);
	wmem_rearm_hint_set(0u);
	async_wmem_watch_poke(&w);
	CHECK(m.noaccess_violations == 0u, "16 KiB host page must not downgrade 4 KiB noaccess subpage");
	CHECK(m.call_count == 2u, "16 KiB host page with noaccess subpage must split into [0..3] and [8..11]");
	CHECK(m.call_pas[0] == 0u && m.call_bytes[0] == 16384u, "first 16 KiB run");
	CHECK(m.call_pas[1] == 32768u && m.call_bytes[1] == 16384u, "second 16 KiB run");
	CHECK(wmem_bit_test(wmem_armed_bits, 5u) == 0, "noaccess subpage must remain unarmed");
	async_wmem_watch_stop(&w);

	mock_lock_destroy(&m);
}

/* Test 3: Concurrent fault + background re-arm + GPU arm stress test (zero missed writes). */
struct stress_args {
	struct mock_watch_ctx *m;
	struct async_wmem_watch *w;
	uint32_t stop;
	uint64_t faults_done;
	uint64_t missed_writes;
};

#ifndef CTIL_ONE_THREAD
static void stress_fault_loop(struct stress_args *a)
{
	uint64_t iter = 0u;
	while (__atomic_load_n(&a->stop, __ATOMIC_ACQUIRE) == 0u) {
		uint64_t pg = (iter * 7u + 3u) & 127u; /* 128 pages = 512 KiB */
		uint64_t pa = pg << 12;
		uint64_t clk = wmem_watch_clock_read();
		sim_write_fault(pa);
		if (clk != 0u && !wmem_bit_test(wmem_noaccess_bits, pg)) {
			if (wmem_watch_written_since(pa, 4096u, clk) == 0u)
				__atomic_fetch_add(&a->missed_writes, 1u, __ATOMIC_RELAXED);
		}
		__atomic_fetch_add(&a->faults_done, 1u, __ATOMIC_RELAXED);
		iter++;
	}
}

#ifdef _WIN32
static DWORD WINAPI stress_fault_thread(LPVOID arg)
{
	stress_fault_loop((struct stress_args *)arg);
	return 0;
}
#else
static void *stress_fault_thread(void *arg)
{
	stress_fault_loop((struct stress_args *)arg);
	return NULL;
}
#endif
#endif /* !CTIL_ONE_THREAD */

static void test_concurrent_stress(void)
{
	struct mock_watch_ctx m;
	struct async_wmem_watch w;
	struct stress_args sa;
	uint64_t i;

	wmem_watch_clear_all_bits();
	wmem_watch_reset_all();
	__atomic_store_n(&wmem_watch_active, 1u, __ATOMIC_RELEASE);
	mock_lock_init(&m);
	memset(&sa, 0, sizeof(sa));
	sa.m = &m;
	sa.w = &w;

	(void)async_wmem_watch_start(&w, mock_rearm_cb, NULL, &m, 4096u, UINT64_C(64) << 20, 0u);
	CHECK(mock_arm_range(&m, &w, 0u, 128u * 4096u) == 0, "arm stress arena");

#ifdef CTIL_ONE_THREAD
	for (i = 0u; i < 4000u; i++) {
		uint64_t pg = (i * 7u + 3u) & 127u;
		uint64_t pa = pg << 12;
		uint64_t clk = wmem_watch_clock_read();
		sim_write_fault(pa);
		if (clk != 0u)
			CHECK(wmem_watch_written_since(pa, 4096u, clk) != 0u, "zero missed writes inline");
		if ((i & 31u) == 31u)
			async_wmem_watch_poke(&w);
	}
	async_wmem_watch_drain(&w);
	CHECK(m.noaccess_violations == 0u, "zero noaccess violations inline");
#else
	{
#ifdef _WIN32
		HANDLE th = CreateThread(NULL, 0, stress_fault_thread, &sa, 0, NULL);
		CHECK(th != NULL, "spawn stress fault thread");
#else
		pthread_t th;
		CHECK(pthread_create(&th, NULL, stress_fault_thread, &sa) == 0, "spawn stress fault thread");
#endif
		for (i = 0u; i < 2000u; i++) {
			uint64_t base = (i & 3u) * 32u * 4096u;
			/* Periodically toggle noaccess on page 64 under lock to test race safety. */
			if ((i & 63u) == 0u) {
				mock_lock(&m);
				wmem_bit_set(wmem_noaccess_bits, 64u);
				wmem_bit_clear(wmem_armed_bits, 64u);
				wmem_bit_clear(wmem_was_armed_bits, 64u);
				mock_unlock(&m);
			} else if ((i & 63u) == 32u) {
				mock_lock(&m);
				wmem_bit_clear(wmem_noaccess_bits, 64u);
				wmem_bit_set(wmem_was_armed_bits, 64u);
				mock_unlock(&m);
			}
			(void)mock_arm_range(&m, &w, base, 32u * 4096u);
			async_wmem_watch_poke(&w);
		}
		__atomic_store_n(&sa.stop, 1u, __ATOMIC_RELEASE);
#ifdef _WIN32
		WaitForSingleObject(th, INFINITE);
		CloseHandle(th);
#else
		pthread_join(th, NULL);
#endif
		async_wmem_watch_drain(&w);
		CHECK(sa.missed_writes == 0u, "concurrent stress must have zero missed writes");
		CHECK(m.noaccess_violations == 0u, "concurrent stress must have zero noaccess violations");
		CHECK(__atomic_load_n(&w.worker_tid, __ATOMIC_ACQUIRE) != async_wmem_watch_self_tid(),
		      "worker must execute on a separate OS thread");
	}
#endif
	async_wmem_watch_stop(&w);
	mock_lock_destroy(&m);
}

/* Test 4: Deterministic / disabled / CTIL_ONE_THREAD inline bypass. */
static void test_modes_and_bypass(void)
{
	struct mock_watch_ctx m;
	struct async_wmem_watch w;
	uint64_t i;
	int started;

	mock_lock_init(&m);

	/* Deterministic mode: no worker thread, inline synchronous sweep on poke. */
	wmem_watch_clear_all_bits();
	wmem_watch_reset_all();
	mock_reset_stats(&m);
	started = async_wmem_watch_start(&w, mock_rearm_cb, mock_drain_cb, &m, 4096u,
					 UINT64_C(64) << 20, ASYNC_SUBMIT_MODE_DETERMINISTIC);
	CHECK(started == 0, "DETERMINISTIC mode must not start worker thread");
	CHECK(w.running == 0, "DETERMINISTIC mode running == 0");
	for (i = 0u; i < 8u; i++)
		wmem_bit_set(wmem_was_armed_bits, i);
	wmem_rearm_hint_set(0u);
	async_wmem_watch_poke(&w);
	CHECK(w.inline_sweeps == 1u, "DETERMINISTIC poke must run inline sweep");
	CHECK(w.worker_sweeps == 0u, "DETERMINISTIC mode must have 0 worker sweeps");
	CHECK(m.protect_calls == 1u && m.protect_pages == 8u, "DETERMINISTIC inline sweep must coalesce 8 pages");
	CHECK(wmem_bits_all_armed_and_accessible(0u, 7u) == 1, "DETERMINISTIC pages armed inline");
	async_wmem_watch_stop(&w);

	/* Disable mode: no worker thread, poke and drain are no-ops. */
	wmem_watch_clear_all_bits();
	wmem_watch_reset_all();
	mock_reset_stats(&m);
	started = async_wmem_watch_start(&w, mock_rearm_cb, mock_drain_cb, &m, 4096u,
					 UINT64_C(64) << 20, ASYNC_SUBMIT_MODE_DISABLE);
	CHECK(started == 0, "DISABLE mode must not start worker thread");
	for (i = 0u; i < 8u; i++)
		wmem_bit_set(wmem_was_armed_bits, i);
	wmem_rearm_hint_set(0u);
	async_wmem_watch_poke(&w);
	async_wmem_watch_drain(&w);
	CHECK(m.protect_calls == 0u, "DISABLE mode must not invoke protect callback");
	CHECK(w.inline_sweeps == 0u && w.worker_sweeps == 0u, "DISABLE mode must do 0 sweeps");
	async_wmem_watch_stop(&w);

	/* Runtime toggle to DETERMINISTIC mode switches sweeps inline without destroying locks/CVs. */
	wmem_watch_clear_all_bits();
	wmem_watch_reset_all();
	mock_reset_stats(&m);
	(void)async_wmem_watch_start(&w, mock_rearm_cb, NULL, &m, 4096u, UINT64_C(64) << 20, 0u);
	async_wmem_watch_set_mode(&w, ASYNC_SUBMIT_MODE_DETERMINISTIC);
	for (i = 0u; i < 4u; i++)
		wmem_bit_set(wmem_was_armed_bits, i);
	wmem_rearm_hint_set(0u);
	async_wmem_watch_poke(&w);
	CHECK(w.inline_sweeps == 1u && w.worker_sweeps == 0u && m.protect_calls == 1u && m.protect_pages == 4u,
	      "post-toggle DETERMINISTIC poke must run inline with 0 worker sweeps");
	async_wmem_watch_stop(&w);
	async_wmem_watch_stop(&w); /* idempotent double-stop */

	/* Starting directly in DETERMINISTIC mode (as from CLI --deterministic) stays inline. */
	wmem_watch_clear_all_bits();
	wmem_watch_reset_all();
	mock_reset_stats(&m);
	started = async_wmem_watch_start(&w, mock_rearm_cb, NULL, &m, 4096u, UINT64_C(64) << 20,
					 ASYNC_SUBMIT_MODE_DETERMINISTIC);
	CHECK(started == 0, "DETERMINISTIC start must not spawn worker thread");
	for (i = 0u; i < 4u; i++)
		wmem_bit_set(wmem_was_armed_bits, i);
	wmem_rearm_hint_set(0u);
	async_wmem_watch_poke(&w);
	CHECK(w.inline_sweeps == 1u && w.worker_sweeps == 0u && m.protect_calls == 1u && m.protect_pages == 4u,
	      "DETERMINISTIC start poke must run inline with 0 worker sweeps");
	async_wmem_watch_stop(&w);

	mock_lock_destroy(&m);
}

int main(void)
{
	test_fastpath_and_coalesce();
	test_noaccess_non_downgrade();
	test_concurrent_stress();
	test_modes_and_bypass();
#ifdef CTIL_ONE_THREAD
	printf("async_wmem_watch_one_thread ok\n");
#else
	printf("async_wmem_watch ok\n");
#endif
	return 0;
}
