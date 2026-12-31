/* async_retire.c - deterministic perf & correctness test for common/async_retire.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#if !defined(_WIN32) && !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif

#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include "async_retire.h"

#if !defined(CTIL_ONE_THREAD) && !defined(_WIN32)
#include <time.h>
#endif

static void test_sleep_ms(uint32_t ms)
{
#ifdef CTIL_ONE_THREAD
	(void)ms;
#elif defined(_WIN32)
	Sleep((DWORD)ms);
#else
	struct timespec ts;
	ts.tv_sec = (time_t)(ms / 1000u);
	ts.tv_nsec = (long)(ms % 1000u) * 1000000L;
	(void)nanosleep(&ts, NULL);
#endif
}

struct retire_state {
	uint64_t main_tid;
	uint64_t expected_next;
	uint64_t freed_count;
	uint64_t order_errors;
	uint64_t ptr_errors;
	uint64_t off_thread_runs;
	uint64_t sum;
	uint64_t sim_gpu_completed;
	uint32_t burn_iters;
	volatile uint64_t burn_sink;
};

static void test_free_fn(void *ctx, const struct gpu_defer_entry *e)
{
	struct retire_state *st = (struct retire_state *)ctx;
	uint64_t id = e->u0;
	uint32_t k;
	if (id != st->expected_next)
		st->order_errors++;
	st->expected_next = id + 1u;
	if (e->p0 != (void *)(uintptr_t)(id * 16u))
		st->ptr_errors++;
	if (async_submit_self_tid() != st->main_tid)
		st->off_thread_runs++;
	if (st->burn_iters != 0u) {
		uint64_t acc = e->u1;
		for (k = 0u; k < st->burn_iters; k++)
			acc = acc * 6364136223846793005ULL + (uint64_t)k + 1u;
		st->burn_sink = acc;
	}
	st->sum += e->u1;
	__atomic_fetch_add(&st->freed_count, 1u, __ATOMIC_RELEASE);
}

static uint64_t test_poll_fn(void *ctx)
{
	struct retire_state *st = (struct retire_state *)ctx;
	return __atomic_load_n(&st->sim_gpu_completed, __ATOMIC_ACQUIRE);
}

static int test_fifo_ticket_gating(void)
{
	struct gpu_timeline tl;
	struct async_retire q;
	struct retire_state st;
	uint64_t t1, t2, t3, t4;

	gpu_timeline_init(&tl);
	memset(&st, 0, sizeof st);
	st.main_tid = async_submit_self_tid();
	st.expected_next = 1u;

	if (async_retire_start(&q, &tl, test_free_fn, NULL, &st, 0u) != 0) {
		fprintf(stderr, "test1: async_retire_start failed\n");
		return 1;
	}

	t1 = gpu_timeline_next(&tl);
	t2 = gpu_timeline_next(&tl);
	t3 = gpu_timeline_next(&tl);
	t4 = gpu_timeline_next(&tl);

	(void)async_retire_push(&q, t1, 1u, 0u, 1u, 10u, (void *)(uintptr_t)(1u * 16u));
	(void)async_retire_push(&q, t2, 2u, 0u, 2u, 20u, (void *)(uintptr_t)(2u * 16u));
	(void)async_retire_push(&q, t2, 2u, 0u, 3u, 30u, (void *)(uintptr_t)(3u * 16u));
	(void)async_retire_push(&q, t3, 3u, 0u, 4u, 40u, (void *)(uintptr_t)(4u * 16u));
	(void)async_retire_push(&q, t4, 4u, 0u, 5u, 50u, (void *)(uintptr_t)(5u * 16u));

	/* Must NEVER free early while completed == 0 */
	test_sleep_ms(10u);
	async_retire_drain(&q, 0);
	if (__atomic_load_n(&st.freed_count, __ATOMIC_ACQUIRE) != 0u || async_retire_retired(&q) != 0u) {
		fprintf(stderr, "test1: freed early: freed=%llu retired=%llu\n",
			(unsigned long long)__atomic_load_n(&st.freed_count, __ATOMIC_ACQUIRE),
			(unsigned long long)async_retire_retired(&q));
		async_retire_stop(&q);
		return 1;
	}

	/* Advance timeline to t2 -> entries 1, 2, 3 must drain; 4 and 5 must stay pending */
	gpu_timeline_note_completed(&tl, t2);
	async_retire_poke(&q);
	async_retire_drain(&q, 0);
	if (__atomic_load_n(&st.freed_count, __ATOMIC_ACQUIRE) != 3u || async_retire_retired(&q) != 3u) {
		fprintf(stderr, "test1: partial drain failed: freed=%llu retired=%llu\n",
			(unsigned long long)__atomic_load_n(&st.freed_count, __ATOMIC_ACQUIRE),
			(unsigned long long)async_retire_retired(&q));
		async_retire_stop(&q);
		return 1;
	}
	test_sleep_ms(10u);
	if (__atomic_load_n(&st.freed_count, __ATOMIC_ACQUIRE) != 3u) {
		fprintf(stderr, "test1: entries 4..5 freed early\n");
		async_retire_stop(&q);
		return 1;
	}

	/* Advance timeline to t4 -> remaining entries 4, 5 drain */
	gpu_timeline_note_completed(&tl, t4);
	async_retire_poke(&q);
	async_retire_drain(&q, 0);
	async_retire_stop(&q);

	if (st.freed_count != 5u || st.order_errors != 0u || st.ptr_errors != 0u ||
	    st.sum != 150u || q.enqueued != 5u || q.retired != 5u) {
		fprintf(stderr, "test1: final check failed: freed=%llu ord=%llu ptr=%llu sum=%llu\n",
			(unsigned long long)st.freed_count, (unsigned long long)st.order_errors,
			(unsigned long long)st.ptr_errors, (unsigned long long)st.sum);
		return 1;
	}
#ifndef CTIL_ONE_THREAD
	if (st.off_thread_runs != 5u || q.worker_tid == st.main_tid || q.sync_fallbacks != 0u) {
		fprintf(stderr, "test1: expected off-thread runs=5 got=%llu\n",
			(unsigned long long)st.off_thread_runs);
		return 1;
	}
#else
	if (st.off_thread_runs != 0u || q.sync_fallbacks != 5u) {
		fprintf(stderr, "test1: CTIL_ONE_THREAD expected inline fallback\n");
		return 1;
	}
#endif
	return 0;
}

static int test_poll_and_force_drain(void)
{
	struct gpu_timeline tl;
	struct async_retire q;
	struct retire_state st;
	uint64_t t1, t2, t3;

	gpu_timeline_init(&tl);
	memset(&st, 0, sizeof st);
	st.main_tid = async_submit_self_tid();
	st.expected_next = 1u;

	if (async_retire_start(&q, &tl, test_free_fn, test_poll_fn, &st, 0u) != 0) {
		fprintf(stderr, "test2: async_retire_start failed\n");
		return 1;
	}

	t1 = gpu_timeline_next(&tl);
	t2 = gpu_timeline_next(&tl);
	t3 = gpu_timeline_next(&tl);

	(void)async_retire_push(&q, t1, 1u, 0u, 1u, 1u, (void *)(uintptr_t)(1u * 16u));
	(void)async_retire_push(&q, t2, 1u, 0u, 2u, 2u, (void *)(uintptr_t)(2u * 16u));
	(void)async_retire_push(&q, t3, 1u, 0u, 3u, 3u, (void *)(uintptr_t)(3u * 16u));

	test_sleep_ms(10u);
	if (__atomic_load_n(&st.freed_count, __ATOMIC_ACQUIRE) != 0u) {
		fprintf(stderr, "test2: freed before poll advanced\n");
		async_retire_stop(&q);
		return 1;
	}

	/* Advance simulated GPU counter without calling gpu_timeline_note_completed or poke */
	__atomic_store_n(&st.sim_gpu_completed, t2, __ATOMIC_RELEASE);
#ifndef CTIL_ONE_THREAD
	{
		uint32_t waited = 0u;
		while (async_retire_retired(&q) < 2u && waited < 500u) {
			test_sleep_ms(2u);
			waited += 2u;
		}
	}
#else
	async_retire_drain(&q, 0);
#endif
	if (__atomic_load_n(&st.freed_count, __ATOMIC_ACQUIRE) != 2u || async_retire_retired(&q) != 2u) {
		fprintf(stderr, "test2: poll_fn did not retire 1..2: freed=%llu retired=%llu\n",
			(unsigned long long)__atomic_load_n(&st.freed_count, __ATOMIC_ACQUIRE),
			(unsigned long long)async_retire_retired(&q));
		async_retire_stop(&q);
		return 1;
	}

	/* Force-drain must retire entry 3 even though sim_gpu_completed == 2 < t3 */
	async_retire_drain(&q, 1);
	if (__atomic_load_n(&st.freed_count, __ATOMIC_ACQUIRE) != 3u || async_retire_retired(&q) != 3u) {
		fprintf(stderr, "test2: force_drain failed: freed=%llu retired=%llu\n",
			(unsigned long long)__atomic_load_n(&st.freed_count, __ATOMIC_ACQUIRE),
			(unsigned long long)async_retire_retired(&q));
		async_retire_stop(&q);
		return 1;
	}
	async_retire_stop(&q);
	if (st.order_errors != 0u || st.ptr_errors != 0u || st.sum != 6u || q.poll_calls == 0u) {
		fprintf(stderr, "test2: final check failed: ord=%llu sum=%llu polls=%llu\n",
			(unsigned long long)st.order_errors, (unsigned long long)st.sum,
			(unsigned long long)q.poll_calls);
		return 1;
	}
	return 0;
}

static int test_immediate_burst_backpressure(void)
{
	struct gpu_timeline tl;
	struct async_retire q;
	struct retire_state st;
	const uint64_t N = 2048u;
	uint64_t i, expected_sum = 0u;

	gpu_timeline_init(&tl);
	memset(&st, 0, sizeof st);
	st.main_tid = async_submit_self_tid();
	st.expected_next = 1u;
#ifndef CTIL_ONE_THREAD
	st.burn_iters = 16u;
#endif

	if (async_retire_start(&q, &tl, test_free_fn, NULL, &st, 0u) != 0) {
		fprintf(stderr, "test3: async_retire_start failed\n");
		return 1;
	}

	for (i = 1u; i <= N; i++) {
		uint64_t payload = i * 7u + 3u;
		uint64_t seq = async_retire_push(&q, 0u, 9u, 0u, i, payload, (void *)(uintptr_t)(i * 16u));
		expected_sum += payload;
		if (seq != i) {
			fprintf(stderr, "test3: unexpected seq %llu != %llu\n",
				(unsigned long long)seq, (unsigned long long)i);
			async_retire_stop(&q);
			return 1;
		}
	}

	async_retire_drain(&q, 0);
	async_retire_stop(&q);

	if (st.freed_count != N || st.order_errors != 0u || st.ptr_errors != 0u ||
	    st.sum != expected_sum || q.enqueued != N || q.retired != N) {
		fprintf(stderr, "test3: burst failed: freed=%llu/%llu ord=%llu ptr=%llu sum=%llu/%llu\n",
			(unsigned long long)st.freed_count, (unsigned long long)N,
			(unsigned long long)st.order_errors, (unsigned long long)st.ptr_errors,
			(unsigned long long)st.sum, (unsigned long long)expected_sum);
		return 1;
	}
#ifndef CTIL_ONE_THREAD
	if (st.off_thread_runs != N || q.sync_fallbacks != 0u) {
		fprintf(stderr, "test3: expected off_thread_runs=%llu got=%llu\n",
			(unsigned long long)N, (unsigned long long)st.off_thread_runs);
		return 1;
	}
#endif
	return 0;
}

static int test_inline_mode(uint32_t mode, const char *label)
{
	struct gpu_timeline tl;
	struct async_retire q;
	struct retire_state st;
	uint64_t t1, t2;

	gpu_timeline_init(&tl);
	memset(&st, 0, sizeof st);
	st.main_tid = async_submit_self_tid();
	st.expected_next = 1u;

	if (async_retire_start(&q, &tl, test_free_fn, NULL, &st, mode) != 0 || q.running != 0) {
		fprintf(stderr, "test4(%s): unexpectedly started worker\n", label);
		return 1;
	}

	/* ticket == 0 executes immediately inline */
	(void)async_retire_push(&q, 0u, 1u, 0u, 1u, 11u, (void *)(uintptr_t)(1u * 16u));
	if (st.freed_count != 1u || st.off_thread_runs != 0u) {
		fprintf(stderr, "test4(%s): immediate ticket=0 not inline\n", label);
		async_retire_stop(&q);
		return 1;
	}

	/* ticket > completed defers into inline_ring, and a subsequent ticket == 0 stays behind it (FIFO) */
	t1 = gpu_timeline_next(&tl);
	t2 = gpu_timeline_next(&tl);
	(void)async_retire_push(&q, t1, 1u, 0u, 2u, 22u, (void *)(uintptr_t)(2u * 16u));
	(void)async_retire_push(&q, 0u, 1u, 0u, 3u, 33u, (void *)(uintptr_t)(3u * 16u));
	(void)async_retire_push(&q, t2, 1u, 0u, 4u, 44u, (void *)(uintptr_t)(4u * 16u));
	if (st.freed_count != 1u) {
		fprintf(stderr, "test4(%s): deferred or FIFO-queued entry freed early\n", label);
		async_retire_stop(&q);
		return 1;
	}

	/* Advance to t1 and drain -> entries 2 (t1) and 3 (ticket=0 behind t1) drain in FIFO order */
	gpu_timeline_note_completed(&tl, t1);
	async_retire_drain(&q, 0);
	if (st.freed_count != 3u) {
		fprintf(stderr, "test4(%s): drain(0) failed: freed=%llu\n",
			label, (unsigned long long)st.freed_count);
		async_retire_stop(&q);
		return 1;
	}

	/* Stop must drain remaining pending entry (t2 > completed) */
	async_retire_stop(&q);
	if (st.freed_count != 4u || st.order_errors != 0u || st.ptr_errors != 0u ||
	    st.sum != 110u || st.off_thread_runs != 0u || q.retired != 4u) {
		fprintf(stderr, "test4(%s): stop drain failed: freed=%llu ord=%llu sum=%llu ret=%llu\n",
			label, (unsigned long long)st.freed_count, (unsigned long long)st.order_errors,
			(unsigned long long)st.sum, (unsigned long long)q.retired);
		return 1;
	}
	return 0;
}

static int test_full_ring_nonblocking_refusal(void)
{
	struct gpu_timeline tl;
	struct async_retire q;
	struct retire_state st;
	uint64_t t1, i, seq;

	gpu_timeline_init(&tl);
	memset(&st, 0, sizeof st);
	st.main_tid = async_submit_self_tid();
	st.expected_next = 1u;

	if (async_retire_start(&q, &tl, test_free_fn, NULL, &st, 0u) != 0) {
		fprintf(stderr, "test6: async_retire_start failed\n");
		return 1;
	}

	t1 = gpu_timeline_next(&tl);
	for (i = 1u; i <= (uint64_t)ASYNC_RETIRE_CAP; i++) {
		seq = async_retire_push(&q, t1, 7u, 0u, i, i, (void *)(uintptr_t)(i * 16u));
		if (seq != i) {
			fprintf(stderr, "test6: fill seq %llu != %llu\n",
				(unsigned long long)seq, (unsigned long long)i);
			async_retire_stop(&q);
			return 1;
		}
	}

#ifndef CTIL_ONE_THREAD
	/* 1025th push while head ticket > completed must refuse immediately (return 0) without blocking */
	seq = async_retire_push(&q, t1, 7u, 0u, (uint64_t)ASYNC_RETIRE_CAP + 1u, 1u,
		(void *)(uintptr_t)(((uint64_t)ASYNC_RETIRE_CAP + 1u) * 16u));
	if (seq != 0u || q.enqueued != (uint64_t)ASYNC_RETIRE_CAP ||
	    __atomic_load_n(&st.freed_count, __ATOMIC_ACQUIRE) != 0u) {
		fprintf(stderr, "test6: expected non-blocking refusal (seq=0), got seq=%llu enq=%llu freed=%llu\n",
			(unsigned long long)seq, (unsigned long long)q.enqueued,
			(unsigned long long)__atomic_load_n(&st.freed_count, __ATOMIC_ACQUIRE));
		async_retire_stop(&q);
		return 1;
	}
#endif

	/* Advancing timeline lets worker drain and the 1025th push succeed */
	gpu_timeline_note_completed(&tl, t1);
	async_retire_poke(&q);
	async_retire_drain(&q, 0);

	seq = async_retire_push(&q, t1, 7u, 0u, (uint64_t)ASYNC_RETIRE_CAP + 1u, 1u,
		(void *)(uintptr_t)(((uint64_t)ASYNC_RETIRE_CAP + 1u) * 16u));
	if (seq != (uint64_t)ASYNC_RETIRE_CAP + 1u) {
		fprintf(stderr, "test6: post-advance push failed: seq=%llu\n", (unsigned long long)seq);
		async_retire_stop(&q);
		return 1;
	}

	async_retire_drain(&q, 0);
	async_retire_stop(&q);

	if (st.freed_count != (uint64_t)ASYNC_RETIRE_CAP + 1u || st.order_errors != 0u ||
	    st.ptr_errors != 0u || q.retired != (uint64_t)ASYNC_RETIRE_CAP + 1u) {
		fprintf(stderr, "test6: final check failed: freed=%llu ord=%llu ptr=%llu ret=%llu\n",
			(unsigned long long)st.freed_count, (unsigned long long)st.order_errors,
			(unsigned long long)st.ptr_errors, (unsigned long long)q.retired);
		return 1;
	}
	return 0;
}

static int test_stop_drains_pending(void)
{
	struct gpu_timeline tl;
	struct async_retire q;
	struct retire_state st;
	uint64_t i;
	const uint64_t N = 16u;

	gpu_timeline_init(&tl);
	memset(&st, 0, sizeof st);
	st.main_tid = async_submit_self_tid();
	st.expected_next = 1u;

	if (async_retire_start(&q, &tl, test_free_fn, NULL, &st, 0u) != 0) {
		fprintf(stderr, "test5: async_retire_start failed\n");
		return 1;
	}

	for (i = 1u; i <= N; i++) {
		uint64_t t = gpu_timeline_next(&tl);
		(void)async_retire_push(&q, t, 5u, 0u, i, i, (void *)(uintptr_t)(i * 16u));
	}

	test_sleep_ms(10u);
	if (__atomic_load_n(&st.freed_count, __ATOMIC_ACQUIRE) != 0u) {
		fprintf(stderr, "test5: pending entries freed before stop\n");
		async_retire_stop(&q);
		return 1;
	}

	/* Stop must drain all remaining pending entries regardless of ticket */
	async_retire_stop(&q);
	if (st.freed_count != N || st.order_errors != 0u || st.ptr_errors != 0u ||
	    q.retired != N || q.running != 0) {
		fprintf(stderr, "test5: stop drain failed: freed=%llu ord=%llu ret=%llu run=%d\n",
			(unsigned long long)st.freed_count, (unsigned long long)st.order_errors,
			(unsigned long long)q.retired, q.running);
		return 1;
	}
	return 0;
}

int main(void)
{
	if (test_fifo_ticket_gating() != 0)
		return 1;
	if (test_poll_and_force_drain() != 0)
		return 1;
	if (test_immediate_burst_backpressure() != 0)
		return 1;
	if (test_inline_mode(ASYNC_SUBMIT_MODE_DETERMINISTIC, "deterministic") != 0)
		return 1;
	if (test_inline_mode(ASYNC_SUBMIT_MODE_DISABLE, "disable") != 0)
		return 1;
	if (test_stop_drains_pending() != 0)
		return 1;
	if (test_full_ring_nonblocking_refusal() != 0)
		return 1;
	printf("async_retire ok\n");
	return 0;
}
