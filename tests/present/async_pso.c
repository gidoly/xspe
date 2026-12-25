/* async_pso.c - deterministic perf & correctness test for common/async_pso.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "async_pso.h"

struct pso_test_ctx {
	uint64_t main_tid;
	uint64_t expected_next;
	uint64_t order_errors;
	uint64_t off_thread_runs;
	uint64_t on_thread_runs;
	uint64_t cleaned_up;
	uint64_t fail_at;
};

struct pso_item {
	struct pso_test_ctx *ctx;
	uint64_t id;
	uint64_t key;
	int heap_owned;
};

static int pso_compile_worker(void *arg, uint64_t *out_handle)
{
	struct pso_item *it = (struct pso_item *)arg;
	struct pso_test_ctx *ctx = it->ctx;
	if (it->id != ctx->expected_next)
		ctx->order_errors++;
	ctx->expected_next = it->id + 1u;
	if (async_pso_self_tid() != ctx->main_tid)
		ctx->off_thread_runs++;
	else
		ctx->on_thread_runs++;
	if (ctx->fail_at != 0 && it->id == ctx->fail_at) {
		if (out_handle)
			*out_handle = 0;
		return -11;
	}
	if (out_handle)
		*out_handle = (it->key << 16) | it->id;
	return 0;
}

static void pso_item_cleanup(void *arg)
{
	struct pso_item *it = (struct pso_item *)arg;
	it->ctx->cleaned_up++;
	if (it->heap_owned)
		free(it);
}

int main(void)
{
	struct async_pso q;
	struct pso_test_ctx ctx;
	uint64_t i;
	const uint64_t N = 128u;

	/* 0. Setting parser checks (ASYNC_PSO setting + present-open mode bit 32 for --deterministic) */
	if (async_pso_setting_deterministic(NULL, NULL) != 0 ||
	    async_pso_setting_deterministic("1", NULL) != 0 ||
	    async_pso_setting_deterministic("1", "0") != 0 ||
	    async_pso_setting_deterministic("0", NULL) != 1 ||
	    async_pso_setting_deterministic("off", NULL) != 1 ||
	    async_pso_setting_deterministic("false", NULL) != 1 ||
	    async_pso_setting_deterministic(NULL, "1") != 1 ||
	    async_pso_setting_deterministic(NULL, "true") != 1 ||
	    (((32u & 32u) != 0u) || async_pso_setting_deterministic("1", NULL)) != 1 ||
	    (((0u & 32u) != 0u) || async_pso_setting_deterministic("1", NULL)) != 0) {
		fprintf(stderr, "async_pso_setting_deterministic failed\n");
		return 1;
	}

	/* 1. Off-thread cold PSO compile via async_pso_compile with per-job error isolation */
	memset(&ctx, 0, sizeof ctx);
	ctx.main_tid = async_pso_self_tid();
	ctx.expected_next = 1u;
	ctx.fail_at = 17u;
	if (async_pso_start(&q, 0) != 0) {
		fprintf(stderr, "async_pso_start(0) failed\n");
		return 1;
	}
	for (i = 1u; i <= N; i++) {
		struct pso_item it;
		uint64_t handle = 0;
		int err;
		it.ctx = &ctx;
		it.id = i;
		it.key = i * 7u + 3u;
		it.heap_owned = 0;
		err = async_pso_compile(&q, pso_compile_worker, &it, &handle);
		if (i == ctx.fail_at) {
			if (err != -11 || handle != 0) {
				fprintf(stderr, "expected compile error at %llu, got err=%d handle=%llu\n",
					(unsigned long long)i, err, (unsigned long long)handle);
				async_pso_stop(&q);
				return 1;
			}
		} else {
			uint64_t want = (it.key << 16) | i;
			if (err != 0 || handle != want) {
				fprintf(stderr, "compile mismatch at %llu: err=%d handle=%llu want=%llu\n",
					(unsigned long long)i, err, (unsigned long long)handle,
					(unsigned long long)want);
				async_pso_stop(&q);
				return 1;
			}
		}
	}
	async_pso_stop(&q);
	if (ctx.order_errors != 0 || ctx.off_thread_runs != N || ctx.on_thread_runs != 0 ||
	    q.worker_runs != N || q.deterministic_runs != 0 || q.sync_fallbacks != 0 ||
	    q.worker_tid == ctx.main_tid || async_pso_err(&q) != -11) {
		fprintf(stderr,
			"off-thread compile check failed: order=%llu off=%llu on=%llu wr=%llu det=%llu sf=%llu err=%d\n",
			(unsigned long long)ctx.order_errors, (unsigned long long)ctx.off_thread_runs,
			(unsigned long long)ctx.on_thread_runs, (unsigned long long)q.worker_runs,
			(unsigned long long)q.deterministic_runs, (unsigned long long)q.sync_fallbacks,
			async_pso_err(&q));
		return 1;
	}

	/* 2. Background async_pso_enqueue + heap cleanup + shutdown drain without leaks/UAF */
	memset(&ctx, 0, sizeof ctx);
	ctx.main_tid = async_pso_self_tid();
	ctx.expected_next = 1u;
	if (async_pso_start(&q, 0) != 0) {
		fprintf(stderr, "async_pso_start (enqueue test) failed\n");
		return 1;
	}
	for (i = 1u; i <= 64u; i++) {
		struct pso_item *it = (struct pso_item *)malloc(sizeof *it);
		struct async_pso_job job;
		uint64_t seq;
		if (!it) {
			fprintf(stderr, "malloc failed\n");
			async_pso_stop(&q);
			return 1;
		}
		it->ctx = &ctx;
		it->id = i;
		it->key = i + 100u;
		it->heap_owned = 1;
		memset(&job, 0, sizeof job);
		job.fn = pso_compile_worker;
		job.cleanup = pso_item_cleanup;
		job.arg = it;
		seq = async_pso_enqueue(&q, &job);
		if (seq != i) {
			fprintf(stderr, "enqueue seq mismatch %llu != %llu\n",
				(unsigned long long)seq, (unsigned long long)i);
			async_pso_stop(&q);
			return 1;
		}
		if (i == 32u) {
			if (async_pso_wait_seq(&q, seq) != 0 || !async_pso_poll_seq(&q, seq)) {
				fprintf(stderr, "wait_seq/poll_seq failed at 32\n");
				async_pso_stop(&q);
				return 1;
			}
		}
	}
	/* Stop immediately without explicit drain: async_pso_stop must drain all 64 jobs & run cleanup */
	async_pso_stop(&q);
	if (ctx.order_errors != 0 || ctx.off_thread_runs != 64u || ctx.cleaned_up != 64u ||
	    async_pso_completed(&q) != 64u || async_pso_err(&q) != 0) {
		fprintf(stderr, "shutdown drain failed: order=%llu off=%llu clean=%llu comp=%llu err=%d\n",
			(unsigned long long)ctx.order_errors, (unsigned long long)ctx.off_thread_runs,
			(unsigned long long)ctx.cleaned_up, (unsigned long long)async_pso_completed(&q),
			async_pso_err(&q));
		return 1;
	}

	/* 3. Deterministic mode (deterministic=1 at start): strictly ordered on caller thread */
	memset(&ctx, 0, sizeof ctx);
	ctx.main_tid = async_pso_self_tid();
	ctx.expected_next = 1u;
	if (async_pso_start(&q, 1) != 0 || q.running != 0 || q.deterministic != 1) {
		fprintf(stderr, "async_pso_start(1) failed\n");
		return 1;
	}
	for (i = 1u; i <= 32u; i++) {
		struct pso_item it;
		uint64_t handle = 0;
		int err;
		it.ctx = &ctx;
		it.id = i;
		it.key = i * 5u;
		it.heap_owned = 0;
		err = async_pso_compile(&q, pso_compile_worker, &it, &handle);
		if (err != 0 || handle != ((it.key << 16) | i)) {
			fprintf(stderr, "deterministic compile failed at %llu\n", (unsigned long long)i);
			return 1;
		}
	}
	async_pso_stop(&q);
	if (ctx.order_errors != 0 || ctx.off_thread_runs != 0 || ctx.on_thread_runs != 32u ||
	    q.deterministic_runs != 32u || q.sync_fallbacks != 0 || q.worker_runs != 0) {
		fprintf(stderr, "deterministic mode failed: order=%llu off=%llu on=%llu det=%llu sf=%llu wr=%llu\n",
			(unsigned long long)ctx.order_errors, (unsigned long long)ctx.off_thread_runs,
			(unsigned long long)ctx.on_thread_runs, (unsigned long long)q.deterministic_runs,
			(unsigned long long)q.sync_fallbacks, (unsigned long long)q.worker_runs);
		return 1;
	}

	/* 4. Dynamic deterministic toggle on a running worker */
	memset(&ctx, 0, sizeof ctx);
	ctx.main_tid = async_pso_self_tid();
	ctx.expected_next = 1u;
	if (async_pso_start(&q, 0) != 0) {
		fprintf(stderr, "async_pso_start (toggle test) failed\n");
		return 1;
	}
	for (i = 1u; i <= 8u; i++) {
		struct pso_item it = { &ctx, i, i, 0 };
		uint64_t h = 0;
		if (async_pso_compile(&q, pso_compile_worker, &it, &h) != 0) {
			async_pso_stop(&q);
			return 1;
		}
	}
	async_pso_set_deterministic(&q, 1);
	for (i = 9u; i <= 16u; i++) {
		struct pso_item it = { &ctx, i, i, 0 };
		uint64_t h = 0;
		if (async_pso_compile(&q, pso_compile_worker, &it, &h) != 0) {
			async_pso_stop(&q);
			return 1;
		}
	}
	async_pso_set_deterministic(&q, 0);
	for (i = 17u; i <= 24u; i++) {
		struct pso_item it = { &ctx, i, i, 0 };
		uint64_t h = 0;
		if (async_pso_compile(&q, pso_compile_worker, &it, &h) != 0) {
			async_pso_stop(&q);
			return 1;
		}
	}
	async_pso_stop(&q);
	if (ctx.order_errors != 0 || ctx.off_thread_runs != 16u || ctx.on_thread_runs != 8u ||
	    q.worker_runs != 16u || q.deterministic_runs != 8u) {
		fprintf(stderr, "dynamic toggle failed: order=%llu off=%llu on=%llu wr=%llu det=%llu\n",
			(unsigned long long)ctx.order_errors, (unsigned long long)ctx.off_thread_runs,
			(unsigned long long)ctx.on_thread_runs, (unsigned long long)q.worker_runs,
			(unsigned long long)q.deterministic_runs);
		return 1;
	}

	/* 5. Transparent synchronous fallback when worker is not started */
	memset(&q, 0, sizeof q);
	memset(&ctx, 0, sizeof ctx);
	ctx.main_tid = async_pso_self_tid();
	ctx.expected_next = 1u;
	for (i = 1u; i <= 8u; i++) {
		struct pso_item it = { &ctx, i, i + 1u, 0 };
		uint64_t h = 0;
		if (async_pso_compile(&q, pso_compile_worker, &it, &h) != 0 || h != (((i + 1u) << 16) | i)) {
			fprintf(stderr, "sync fallback compile failed at %llu\n", (unsigned long long)i);
			return 1;
		}
	}
	if (q.sync_fallbacks != 8u || q.completed != 8u || ctx.on_thread_runs != 8u || ctx.off_thread_runs != 0) {
		fprintf(stderr, "sync fallback counters failed: sf=%llu comp=%llu on=%llu off=%llu\n",
			(unsigned long long)q.sync_fallbacks, (unsigned long long)q.completed,
			(unsigned long long)ctx.on_thread_runs, (unsigned long long)ctx.off_thread_runs);
		return 1;
	}

	printf("async_pso ok\n");
	return 0;
}
