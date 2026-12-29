/* async_submit.c - deterministic perf & correctness test for common/async_submit.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include "async_submit.h"

struct test_state {
	uint64_t main_tid;
	uint64_t expected_next;
	uint64_t order_errors;
	uint64_t off_thread_runs;
	uint64_t sum;
	uint64_t fail_at;
	uint32_t burn_iters;
	volatile uint64_t burn_sink;
};

static int test_worker(void *ctx, const struct async_submit_job *job)
{
	struct test_state *st = (struct test_state *)ctx;
	uint64_t id = job->u[0];
	uint64_t payload = job->u[1];
	uint32_t k;
	if (id != st->expected_next)
		st->order_errors++;
	st->expected_next = id + 1u;
	if (async_submit_self_tid() != st->main_tid)
		st->off_thread_runs++;
	if (st->burn_iters != 0u) {
		uint64_t acc = payload;
		for (k = 0; k < st->burn_iters; k++)
			acc = acc * 6364136223846793005ULL + (uint64_t)k + 1u;
		st->burn_sink = acc;
	}
	st->sum += payload;
	if (st->fail_at != 0 && id == st->fail_at)
		return -7;
	return 0;
}

int main(void)
{
	struct async_submit q;
	struct test_state st;
	struct async_submit_job job;
	uint64_t i, tail_seq = 0, expected_sum = 0;
	const uint64_t N = 256u;
	int err;

	/* 1. Off-thread FIFO execution, wait_seq, drain, and deterministic counters */
	memset(&st, 0, sizeof st);
	st.main_tid = async_submit_self_tid();
	st.expected_next = 1u;
	if (async_submit_start(&q, test_worker, &st) != 0) {
		fprintf(stderr, "async_submit_start failed\n");
		return 1;
	}
	if (async_submit_err(&q) != 0 || async_submit_wait_seq(&q, 0) != 0) {
		fprintf(stderr, "initial async_submit_err != 0\n");
		async_submit_stop(&q);
		return 1;
	}
	for (i = 1u; i <= N; i++) {
		memset(&job, 0, sizeof job);
		job.u[0] = i;
		job.u[1] = i * 3u + 1u;
		expected_sum += job.u[1];
		uint64_t seq = async_submit_push(&q, &job);
		if (seq != i) {
			fprintf(stderr, "unexpected seq %llu != %llu\n",
				(unsigned long long)seq, (unsigned long long)i);
			async_submit_stop(&q);
			return 1;
		}
		if (i == N - 2u)
			tail_seq = seq;
	}
	err = async_submit_wait_seq(&q, tail_seq);
	if (err != 0 || async_submit_completed(&q) < tail_seq || async_submit_err(&q) != 0) {
		fprintf(stderr, "wait_seq failed: err=%d completed=%llu\n",
			err, (unsigned long long)async_submit_completed(&q));
		async_submit_stop(&q);
		return 1;
	}
	err = async_submit_drain(&q);
	if (err != 0 || async_submit_err(&q) != 0 || async_submit_completed(&q) != N) {
		fprintf(stderr, "drain failed: err=%d completed=%llu\n",
			err, (unsigned long long)async_submit_completed(&q));
		async_submit_stop(&q);
		return 1;
	}
	async_submit_stop(&q);
	if (err != 0 || st.order_errors != 0 || st.off_thread_runs != N ||
	    st.sum != expected_sum || q.enqueued != N || q.completed != N ||
	    q.worker_runs != N || q.sync_fallbacks != 0 || q.worker_tid == st.main_tid) {
		fprintf(stderr,
			"async check failed: err=%d order_err=%llu off=%llu sum=%llu/%llu enq=%llu comp=%llu wr=%llu sf=%llu\n",
			err, (unsigned long long)st.order_errors, (unsigned long long)st.off_thread_runs,
			(unsigned long long)st.sum, (unsigned long long)expected_sum,
			(unsigned long long)q.enqueued, (unsigned long long)q.completed,
			(unsigned long long)q.worker_runs, (unsigned long long)q.sync_fallbacks);
		return 1;
	}

	/* 2. Error propagation from worker thread */
	memset(&st, 0, sizeof st);
	st.main_tid = async_submit_self_tid();
	st.expected_next = 1u;
	st.fail_at = 5u;
	if (async_submit_start(&q, test_worker, &st) != 0) {
		fprintf(stderr, "async_submit_start (err test) failed\n");
		return 1;
	}
	for (i = 1u; i <= 10u; i++) {
		memset(&job, 0, sizeof job);
		job.u[0] = i;
		job.u[1] = i;
		(void)async_submit_push(&q, &job);
	}
	err = async_submit_drain(&q);
	if (err != -7 || async_submit_err(&q) != -7 || async_submit_wait_seq(&q, 0) != -7 ||
	    async_submit_completed(&q) != 10u) {
		fprintf(stderr, "error propagation (running) failed: err=%d qerr=%d comp=%llu\n",
			err, async_submit_err(&q), (unsigned long long)async_submit_completed(&q));
		async_submit_stop(&q);
		return 1;
	}
	async_submit_stop(&q);
	if (async_submit_err(&q) != -7 || st.order_errors != 0 || async_submit_completed(&q) != 10u) {
		fprintf(stderr, "error propagation failed: err=%d order=%llu comp=%llu\n",
			async_submit_err(&q), (unsigned long long)st.order_errors,
			(unsigned long long)async_submit_completed(&q));
		return 1;
	}

	/* 3. Synchronous fallback when worker is not started */
	memset(&q, 0, sizeof q);
	memset(&st, 0, sizeof st);
	st.main_tid = async_submit_self_tid();
	st.expected_next = 1u;
	q.fn = test_worker;
	q.ctx = &st;
	for (i = 1u; i <= 8u; i++) {
		memset(&job, 0, sizeof job);
		job.u[0] = i;
		job.u[1] = 10u;
		(void)async_submit_push(&q, &job);
	}
	if (q.sync_fallbacks != 8u || q.completed != 8u || st.sum != 80u || st.off_thread_runs != 0) {
		fprintf(stderr, "sync fallback failed: sf=%llu comp=%llu sum=%llu off=%llu\n",
			(unsigned long long)q.sync_fallbacks, (unsigned long long)q.completed,
			(unsigned long long)st.sum, (unsigned long long)st.off_thread_runs);
		return 1;
	}

	/* 4. core:concplan inline mode (allow_async=0) and present-open mode bits (32, 64) */
	if (async_submit_mode_allows(0u) != 1 ||
	    async_submit_mode_allows(ASYNC_SUBMIT_MODE_DETERMINISTIC) != 0 ||
	    async_submit_mode_allows(ASYNC_SUBMIT_MODE_DISABLE) != 0 ||
	    async_submit_mode_allows(ASYNC_SUBMIT_MODE_DETERMINISTIC | ASYNC_SUBMIT_MODE_DISABLE) != 0) {
		fprintf(stderr, "async_submit_mode_allows failed\n");
		return 1;
	}
	memset(&st, 0, sizeof st);
	st.main_tid = async_submit_self_tid();
	st.expected_next = 1u;
	if (async_submit_start_ex(&q, test_worker, &st, 0) != 0 || q.running != 0) {
		fprintf(stderr, "async_submit_start_ex(allow_async=0) unexpectedly started worker\n");
		return 1;
	}
	for (i = 1u; i <= 8u; i++) {
		memset(&job, 0, sizeof job);
		job.u[0] = i;
		job.u[1] = 5u;
		(void)async_submit_push(&q, &job);
	}
	async_submit_stop(&q);
	if (q.sync_fallbacks != 8u || q.worker_runs != 0 || q.completed != 8u ||
	    st.sum != 40u || st.off_thread_runs != 0) {
		fprintf(stderr, "inline mode failed: sf=%llu wr=%llu comp=%llu sum=%llu off=%llu\n",
			(unsigned long long)q.sync_fallbacks, (unsigned long long)q.worker_runs,
			(unsigned long long)q.completed, (unsigned long long)st.sum,
			(unsigned long long)st.off_thread_runs);
		return 1;
	}

	/* 5. High-throughput lock-free SPSC burst (50k jobs): FIFO, wake-skipping, batching, zero lost wakeups */
	{
		const uint64_t M = 50000u;
		uint64_t burst_sum = 0u;
		memset(&st, 0, sizeof st);
		st.main_tid = async_submit_self_tid();
		st.expected_next = 1u;
		if (async_submit_start(&q, test_worker, &st) != 0) {
			fprintf(stderr, "async_submit_start (50k stress) failed\n");
			return 1;
		}
		for (i = 1u; i <= M; i++) {
			memset(&job, 0, sizeof job);
			job.u[0] = i;
			job.u[1] = (i & 255u) + 1u;
			burst_sum += job.u[1];
			(void)async_submit_push(&q, &job);
			if ((i & 4095u) == 0u) {
				if (async_submit_wait_seq(&q, i - 16u) != 0) {
					fprintf(stderr, "50k wait_seq failed at %llu\n", (unsigned long long)i);
					async_submit_stop(&q);
					return 1;
				}
			}
		}
		err = async_submit_drain(&q);
		async_submit_stop(&q);
		if (err != 0 || st.order_errors != 0 || st.off_thread_runs != M ||
		    st.sum != burst_sum || q.enqueued != M || q.completed != M ||
		    q.worker_runs != M || q.worker_batches == 0) {
			fprintf(stderr,
				"50k SPSC stress failed: err=%d ord=%llu off=%llu sum=%llu/%llu comp=%llu skips=%llu batches=%llu runs=%llu\n",
				err, (unsigned long long)st.order_errors, (unsigned long long)st.off_thread_runs,
				(unsigned long long)st.sum, (unsigned long long)burst_sum,
				(unsigned long long)q.completed, (unsigned long long)q.wake_skips,
				(unsigned long long)q.worker_batches, (unsigned long long)q.worker_runs);
			return 1;
		}
	}

	/* 6. Ring-full backpressure with slow consumer + clean stop drain (no explicit drain before stop) */
	{
		const uint64_t B = ASYNC_SUBMIT_CAP * 4u;
		uint64_t bp_sum = 0u;
		memset(&st, 0, sizeof st);
		st.main_tid = async_submit_self_tid();
		st.expected_next = 1u;
		st.burn_iters = 5000u;
		if (async_submit_start(&q, test_worker, &st) != 0) {
			fprintf(stderr, "async_submit_start (backpressure) failed\n");
			return 1;
		}
		for (i = 1u; i <= B; i++) {
			memset(&job, 0, sizeof job);
			job.u[0] = i;
			job.u[1] = i;
			bp_sum += i;
			(void)async_submit_push(&q, &job);
		}
		async_submit_stop(&q);
		if (st.order_errors != 0 || st.off_thread_runs != B || st.sum != bp_sum ||
		    q.enqueued != B || q.completed != B || q.worker_runs != B || q.full_waits == 0) {
			fprintf(stderr,
				"backpressure/stop-drain failed: ord=%llu off=%llu sum=%llu/%llu comp=%llu full_waits=%llu\n",
				(unsigned long long)st.order_errors, (unsigned long long)st.off_thread_runs,
				(unsigned long long)st.sum, (unsigned long long)bp_sum,
				(unsigned long long)q.completed, (unsigned long long)q.full_waits);
			return 1;
		}
	}

	/* 7. Regression: push immediately before async_submit_stop() drains 100% with 0 drops */
	{
		uint64_t iter;
		for (iter = 0u; iter < 200u; iter++) {
			uint64_t batch = 1u + (iter % ASYNC_SUBMIT_CAP);
			uint64_t total = 0u, exp_sum = 0u, k;
			memset(&st, 0, sizeof st);
			st.main_tid = async_submit_self_tid();
			st.expected_next = 1u;
			if (async_submit_start(&q, test_worker, &st) != 0) {
				fprintf(stderr, "async_submit_start (stop-drain iter %llu) failed\n",
					(unsigned long long)iter);
				return 1;
			}
			if ((iter & 1u) != 0u) {
				/* Prime worker to idle-exit boundary before pushing final burst + stop */
				memset(&job, 0, sizeof job);
				job.u[0] = 1u;
				job.u[1] = 11u;
				exp_sum += job.u[1];
				total = 1u;
				(void)async_submit_push(&q, &job);
				if (async_submit_drain(&q) != 0) {
					fprintf(stderr, "stop-drain warmup failed at iter %llu\n",
						(unsigned long long)iter);
					async_submit_stop(&q);
					return 1;
				}
			}
			for (k = 1u; k <= batch; k++) {
				total++;
				memset(&job, 0, sizeof job);
				job.u[0] = total;
				job.u[1] = total * 7u + iter;
				exp_sum += job.u[1];
				(void)async_submit_push(&q, &job);
			}
			async_submit_stop(&q);
			if (st.order_errors != 0 || st.off_thread_runs != total ||
			    st.sum != exp_sum || q.enqueued != total ||
			    q.completed != total || q.worker_runs != total) {
				fprintf(stderr,
					"stop-drain regression failed iter=%llu: ord=%llu off=%llu/%llu sum=%llu/%llu enq=%llu comp=%llu wr=%llu\n",
					(unsigned long long)iter, (unsigned long long)st.order_errors,
					(unsigned long long)st.off_thread_runs, (unsigned long long)total,
					(unsigned long long)st.sum, (unsigned long long)exp_sum,
					(unsigned long long)q.enqueued, (unsigned long long)q.completed,
					(unsigned long long)q.worker_runs);
				return 1;
			}
		}
	}

	printf("async_submit ok\n");
	return 0;
}
