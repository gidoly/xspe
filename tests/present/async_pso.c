/* async_pso.c - deterministic perf & correctness test for common/async_pso.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "async_pso.h"

struct keyed_test_ctx {
	uint64_t main_tid;
	volatile long compiled;
	volatile long cleaned;
	volatile long dropped;
	volatile long off_thread;
};

struct keyed_item {
	struct keyed_test_ctx *ctx;
	uint64_t key;
	int fail;
};

static void atomic_inc(volatile long *p)
{
#ifdef _WIN32
	InterlockedIncrement(p);
#else
	__atomic_add_fetch(p, 1, __ATOMIC_RELAXED);
#endif
}

static int keyed_compile_fn(void *arg, uint64_t *out_handle)
{
	struct keyed_item *it = (struct keyed_item *)arg;
	if (async_pso_self_tid() != it->ctx->main_tid)
		atomic_inc(&it->ctx->off_thread);
	atomic_inc(&it->ctx->compiled);
	if (it->fail) {
		if (out_handle)
			*out_handle = 0u;
		return -7;
	}
	if (out_handle)
		*out_handle = (it->key << 8) | 0xA5u;
	return 0;
}

static void keyed_cleanup_fn(void *arg)
{
	struct keyed_item *it = (struct keyed_item *)arg;
	if (!it)
		return;
	atomic_inc(&it->ctx->cleaned);
	free(it);
}

static void keyed_drop_fn(void *ctx, uint64_t handle)
{
	struct keyed_test_ctx *t = (struct keyed_test_ctx *)ctx;
	if (t && handle != 0u)
		atomic_inc(&t->dropped);
}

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

	/* 6. core:concplan mode bits (32 deterministic, 128 disable) and ASYNC_PSO setting */
	if (async_pso_mode_deterministic(0u, NULL) != 0 ||
	    async_pso_mode_deterministic(ASYNC_PSO_MODE_DETERMINISTIC, NULL) != 1 ||
	    async_pso_mode_deterministic(ASYNC_PSO_MODE_DISABLE, NULL) != 1 ||
	    async_pso_mode_deterministic(0u, "0") != 1 ||
	    async_pso_mode_deterministic(0u, "1") != 0) {
		fprintf(stderr, "async_pso_mode_deterministic failed\n");
		return 1;
	}

	/* 7. Worker count / priority-tier heuristics and thread setting parser */
	if (async_pso_default_workers(0, 2) != 2 ||
	    async_pso_default_workers(0, 4) != 2 ||
	    async_pso_default_workers(0, 8) != 6 ||
	    async_pso_default_workers(0, 32) != (int)ASYNC_PSO_MAX_WORKERS ||
	    async_pso_default_workers(3, 16) != 3 ||
	    async_pso_low_workers(2) != 0 ||
	    async_pso_low_workers(6) != 4 ||
	    async_pso_parse_threads(NULL) != 0 ||
	    async_pso_parse_threads("") != 0 ||
	    async_pso_parse_threads("0") != 0 ||
	    async_pso_parse_threads("4") != 4 ||
	    async_pso_parse_threads("99") != (int)ASYNC_PSO_MAX_WORKERS) {
		fprintf(stderr, "async_pso worker count/priority heuristic failed\n");
		return 1;
	}

	/* 8. Multi-worker non-blocking keyed PSO pool: dedup, hold/release, poll->READY, leak-free stop */
	{
		struct keyed_test_ctx kctx;
		uint64_t h = 0u;
		int err = 0;
		memset(&kctx, 0, sizeof kctx);
		kctx.main_tid = async_pso_self_tid();
		if (async_pso_start_n(&q, 0, 4) != 0) {
			fprintf(stderr, "async_pso_start_n(0, 4) failed\n");
			return 1;
		}
		if (q.worker_count != 4u || q.low_prio_workers != 2u) {
			fprintf(stderr, "unexpected worker_count=%u low=%u\n",
				(unsigned)q.worker_count, (unsigned)q.low_prio_workers);
			async_pso_stop(&q);
			return 1;
		}
		async_pso_hold(&q, 1);
		if (async_pso_poll_key(&q, 0x101u, &h, &err) != ASYNC_PSO_MISS) {
			fprintf(stderr, "expected MISS before submit\n");
			async_pso_stop(&q);
			return 1;
		}
		for (i = 1u; i <= 16u; i++) {
			struct keyed_item *it = (struct keyed_item *)calloc(1, sizeof *it);
			int st;
			it->ctx = &kctx;
			it->key = 0x100u + i;
			st = async_pso_submit_keyed(&q, it->key, keyed_compile_fn, keyed_cleanup_fn,
				keyed_drop_fn, &kctx, it, &h, &err);
			if (st != ASYNC_PSO_PENDING) {
				fprintf(stderr, "expected PENDING while held at %llu\n", (unsigned long long)i);
				async_pso_stop(&q);
				return 1;
			}
		}
		/* Duplicate key submit while queued must deduplicate and clean up duplicate arg immediately. */
		{
			struct keyed_item *dup = (struct keyed_item *)calloc(1, sizeof *dup);
			int st;
			dup->ctx = &kctx;
			dup->key = 0x101u;
			st = async_pso_submit_keyed(&q, dup->key, keyed_compile_fn, keyed_cleanup_fn,
				keyed_drop_fn, &kctx, dup, &h, &err);
			if (st != ASYNC_PSO_PENDING || kctx.cleaned != 1) {
				fprintf(stderr, "duplicate keyed submit failed: st=%d cleaned=%ld\n", st, kctx.cleaned);
				async_pso_stop(&q);
				return 1;
			}
		}
		if (async_pso_idle(&q) != 0) {
			fprintf(stderr, "expected non-idle while keyed slots queued\n");
			async_pso_stop(&q);
			return 1;
		}
		async_pso_hold(&q, 0);
		(void)async_pso_drain(&q);
		if (async_pso_idle(&q) != 1 || kctx.compiled != 16 || kctx.cleaned != 17 || kctx.off_thread != 16) {
			fprintf(stderr, "keyed drain failed: idle=%d comp=%ld clean=%ld off=%ld\n",
				async_pso_idle(&q), kctx.compiled, kctx.cleaned, kctx.off_thread);
			async_pso_stop(&q);
			return 1;
		}
		/* Harvest first 12 handles; leave 4 uncollected DONE handles + 2 queued (held) jobs for stop cleanup. */
		for (i = 1u; i <= 12u; i++) {
			int st = async_pso_poll_key(&q, 0x100u + i, &h, &err);
			if (st != ASYNC_PSO_READY || err != 0 || h != (((0x100u + i) << 8) | 0xA5u)) {
				fprintf(stderr, "keyed harvest failed at %llu: st=%d err=%d h=%llx\n",
					(unsigned long long)i, st, err, (unsigned long long)h);
				async_pso_stop(&q);
				return 1;
			}
		}
		async_pso_hold(&q, 1);
		for (i = 17u; i <= 18u; i++) {
			struct keyed_item *it = (struct keyed_item *)calloc(1, sizeof *it);
			it->ctx = &kctx;
			it->key = 0x100u + i;
			(void)async_pso_submit_keyed(&q, it->key, keyed_compile_fn, keyed_cleanup_fn,
				keyed_drop_fn, &kctx, it, &h, &err);
		}
		async_pso_stop(&q);
		if (kctx.cleaned != 19 || kctx.dropped != 4) {
			fprintf(stderr, "stop leak check failed: cleaned=%ld (want 19) dropped=%ld (want 4)\n",
				kctx.cleaned, kctx.dropped);
			return 1;
		}
	}

	/* 9. Deterministic mode keyed submit runs synchronously inline */
	{
		struct keyed_test_ctx kctx;
		struct keyed_item *it;
		uint64_t h = 0u;
		int err = 0;
		int st;
		memset(&kctx, 0, sizeof kctx);
		kctx.main_tid = async_pso_self_tid();
		if (async_pso_start(&q, 1) != 0) {
			fprintf(stderr, "async_pso_start(1) keyed failed\n");
			return 1;
		}
		it = (struct keyed_item *)calloc(1, sizeof *it);
		it->ctx = &kctx;
		it->key = 0x222u;
		st = async_pso_submit_keyed(&q, it->key, keyed_compile_fn, keyed_cleanup_fn,
			keyed_drop_fn, &kctx, it, &h, &err);
		async_pso_stop(&q);
		if (st != ASYNC_PSO_READY || err != 0 || h != ((0x222ull << 8) | 0xA5u) ||
		    kctx.compiled != 1 || kctx.cleaned != 1 || kctx.off_thread != 0) {
			fprintf(stderr, "deterministic keyed submit failed: st=%d err=%d comp=%ld off=%ld\n",
				st, err, kctx.compiled, kctx.off_thread);
			return 1;
		}
	}

	printf("async_pso ok\n");
	return 0;
}
