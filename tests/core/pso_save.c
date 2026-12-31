/* pso_save.c - unit and concurrency tests for tools/ctil/resolute/common/pso_save.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#if !defined(_WIN32) && !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif
#include <stdio.h>
#include <stdlib.h>
#ifndef _WIN32
#include <time.h>
#endif

#include "async_pso.h"
#include "pso_save.h"

static void check_cond(int cond, const char *msg)
{
	if (!cond) {
		fprintf(stderr, "pso_save FAIL: %s\n", msg);
		exit(1);
	}
}

struct mt_save_ctx {
	struct pso_save_st *st;
	uint32_t started_gen;
	int status;
	int block;
	int32_t entered;
	int32_t release;
};

static int mt_save_job(void *arg, uint64_t *out_handle)
{
	struct mt_save_ctx *c = (struct mt_save_ctx *)arg;
#ifndef CTIL_ONE_THREAD
	if (c->block) {
		pso_save_store_i32(&c->entered, 1);
		while (pso_save_load_i32(&c->release) == 0) {
#ifdef _WIN32
			Sleep(1);
#else
			struct timespec ts;
			ts.tv_sec = 0;
			ts.tv_nsec = 1000000L;
			nanosleep(&ts, NULL);
#endif
		}
	}
#endif
	pso_save_finish(c->st, c->started_gen, c->status);
	if (out_handle)
		*out_handle = (uint64_t)(c->status > 0 ? 1 : 0);
	return 0;
}

int main(void)
{
	struct pso_save_st st;
	uint32_t g = 0;
	const uint64_t Q = 1000ull;

	/* 1. Clean init & disabled string parser */
	pso_save_init(&st, Q);
	check_cond(st.quiet_ns == Q, "custom quiet_ns");
	check_cond(!pso_save_is_dirty(&st), "clean after init");
	check_cond(!pso_save_needs_exit_flush(&st), "no exit flush after init");
	check_cond(!pso_save_ready(&st, 5000ull), "not ready when clean");
	check_cond(!pso_save_try_begin(&st, 5000ull, 1, &g), "no begin when clean");
	check_cond(pso_save_str_is_disabled("0") == 1, "disabled '0'");
	check_cond(pso_save_str_is_disabled("OFF") == 1, "disabled 'OFF'");
	check_cond(pso_save_str_is_disabled("none") == 1, "disabled 'none'");
	check_cond(pso_save_str_is_disabled("False") == 1, "disabled 'False'");
	check_cond(pso_save_str_is_disabled("/tmp/cache") == 0, "enabled path");
	check_cond(pso_save_str_is_disabled(NULL) == 0, "NULL not disabled");

	/* Default quiet window when 0 passed */
	pso_save_init(&st, 0);
	check_cond(st.quiet_ns == PSO_SAVE_DEFAULT_QUIET_NS, "default quiet_ns");

	/* 2. Warmup suppression, lock-free ready pre-check, and idle gating */
	pso_save_init(&st, Q);
	pso_save_note(&st, 100ull);
	check_cond(pso_save_is_dirty(&st), "dirty after note");
	check_cond(pso_save_needs_exit_flush(&st), "exit flush needed after note");
	check_cond(!pso_save_ready(&st, 500ull), "not ready before quiet_ns");
	check_cond(!pso_save_ready(&st, 1099ull), "not ready at quiet_ns-1");
	check_cond(pso_save_ready(&st, 1100ull), "ready at quiet_ns");
	check_cond(!pso_save_try_begin(&st, 1200ull, 0, &g), "suppressed when queue busy");

	/* New compile resets quiet window */
	pso_save_note(&st, 1050ull);
	check_cond(!pso_save_ready(&st, 2000ull), "not ready after reset");
	check_cond(pso_save_try_begin(&st, 2050ull, 1, &g), "begins at reset + quiet_ns");
	check_cond(g == 2u, "started_gen matches gen");

	/* Non-reentrancy while in_flight */
	check_cond(!pso_save_ready(&st, 5000ull), "not ready while in_flight");
	check_cond(!pso_save_try_begin(&st, 5000ull, 1, &g), "suppressed while in_flight");

	/* 3. Concurrent gen_after != gen_started dirty preservation */
	pso_save_note(&st, 2100ull); /* gen becomes 3 while gen=2 save is in flight */
	pso_save_finish(&st, 2u, 1); /* gen=2 save succeeds */
	check_cond(pso_save_is_dirty(&st), "dirty preserved after concurrent note");
	check_cond(pso_save_needs_exit_flush(&st), "exit flush preserved after concurrent note");
	check_cond(!pso_save_try_begin(&st, 3099ull, 1, &g), "waits full quiet_ns after concurrent note");
	check_cond(pso_save_try_begin(&st, 3100ull, 1, &g), "begins for gen=3");
	check_cond(g == 3u, "started_gen is 3");
	pso_save_finish(&st, 3u, 1);
	check_cond(!pso_save_is_dirty(&st), "clean once latest gen saved");
	check_cond(!pso_save_needs_exit_flush(&st), "no exit flush once latest gen saved");

	/* 4. Transient failure re-arming and retry rate-limiting */
	pso_save_note(&st, 4000ull);
	check_cond(pso_save_try_begin(&st, 5000ull, 1, &g), "begins for gen=4");
	check_cond(g == 4u, "started_gen is 4");
	pso_save_finish(&st, 4u, 0); /* transient save failure */
	check_cond(pso_save_is_dirty(&st), "dirty preserved on transient failure");
	check_cond(pso_save_needs_exit_flush(&st), "exit flush needed on transient failure");
	check_cond(!pso_save_try_begin(&st, 5500ull, 1, &g), "retry rate-limited after failure");
	check_cond(pso_save_try_begin(&st, 6000ull, 1, &g), "retries after quiet_ns");
	check_cond(g == 4u, "retry started_gen still 4");
	pso_save_finish(&st, 4u, 1);
	check_cond(!pso_save_is_dirty(&st), "clean after retry succeeds");

	/* 5. Permanent non-retryable outcome disables further periodic saves */
	pso_save_note(&st, 7000ull);
	check_cond(pso_save_try_begin(&st, 8000ull, 1, &g), "begins for gen=5");
	pso_save_finish(&st, g, -1); /* e.g. cache disabled or over cap */
	check_cond(pso_save_is_disabled(&st) == 1, "disabled after permanent failure");
	check_cond(!pso_save_is_dirty(&st), "not dirty after permanent failure");
	check_cond(!pso_save_needs_exit_flush(&st), "no exit flush after permanent failure");
	pso_save_note(&st, 9000ull);
	check_cond(!pso_save_try_begin(&st, 20000ull, 1, &g), "no retry storm when disabled");

	/* 6. async_pso offload gating & real cross-thread integration */
	{
		struct async_pso q;
		struct mt_save_ctx ctx;
		struct async_pso_job job;
		uint64_t seq;
		int threaded = 0;

		pso_save_init(&st, Q);
		async_pso_start(&q, 0);
		check_cond(async_pso_idle(&q) == 1, "async_pso idle after start");
#ifdef CTIL_ONE_THREAD
		check_cond(async_pso_can_offload(&q) == 0, "no offload under CTIL_ONE_THREAD");
#else
		if (q.running) {
			threaded = 1;
			check_cond(async_pso_can_offload(&q) == 1, "can offload when worker running");
			async_pso_set_deterministic(&q, 1);
			check_cond(async_pso_can_offload(&q) == 0, "no offload when deterministic");
			async_pso_set_deterministic(&q, 0);
			check_cond(async_pso_can_offload(&q) == 1, "offload restored after deterministic=0");
		} else {
			check_cond(async_pso_can_offload(&q) == 0, "no offload when worker failed to start");
		}
#endif
		pso_save_note(&st, 100ull);
		check_cond(pso_save_try_begin(&st, 1200ull, async_pso_idle(&q), &g), "mt begin");
		ctx.st = &st;
		ctx.started_gen = g;
		ctx.status = 1;
		ctx.block = threaded;
		ctx.entered = 0;
		ctx.release = 0;
		memset(&job, 0, sizeof job);
		job.fn = mt_save_job;
		job.arg = &ctx;
		seq = async_pso_enqueue(&q, &job);
		check_cond(seq != 0, "mt enqueue");
#ifndef CTIL_ONE_THREAD
		if (threaded) {
			while (pso_save_load_i32(&ctx.entered) == 0) {
#ifdef _WIN32
				Sleep(1);
#else
				struct timespec ts;
				ts.tv_sec = 0;
				ts.tv_nsec = 1000000L;
				nanosleep(&ts, NULL);
#endif
			}
			/* Worker is mid-save: queue must report non-idle */
			check_cond(async_pso_idle(&q) == 0, "async_pso busy while save job blocked");
			/* Draw thread compiles a new PSO while worker is mid-save */
			pso_save_note(&st, 1300ull);
			pso_save_store_i32(&ctx.release, 1);
		}
#endif
		async_pso_stop(&q);
		if (threaded)
			check_cond(pso_save_needs_exit_flush(&st) == 1, "mt dirty preserved across threads");
		else
			check_cond(pso_save_needs_exit_flush(&st) == 0, "sync run cleared dirty");
	}

	/* 7. Bounded dirty-count (>= 64) and max_dirty_ns (15 s) flush triggers */
	{
		uint32_t i;
		pso_save_init(&st, 0);
		check_cond(st.quiet_ns == 5000000000ull, "default quiet_ns is 5 s");
		check_cond(st.max_dirty_ns == 15000000000ull, "default max_dirty_ns is 15 s");
		check_cond(st.max_dirty_cnt == 64u, "default max_dirty_cnt is 64");

		/* 63 continuous compiles within quiet_ns do not flush early */
		for (i = 0; i < 63u; i++)
			pso_save_note(&st, 1000ull + (uint64_t)i * 1000ull);
		check_cond(pso_save_load_u32(&st.dirty_since_save) == 63u, "63 dirty notes tracked");
		check_cond(!pso_save_ready(&st, 64000ull), "not ready at 63 dirty notes");

		/* 64th compile triggers ready even before quiet_ns, still gated by queue_idle */
		pso_save_note(&st, 65000ull);
		check_cond(pso_save_load_u32(&st.dirty_since_save) == 64u, "64 dirty notes tracked");
		check_cond(pso_save_ready(&st, 65000ull), "ready at 64 dirty notes");
		check_cond(!pso_save_try_begin(&st, 65000ull, 0, &g), "dirty-count flush gated by queue_idle");
		check_cond(pso_save_load_u32(&st.dirty_since_save) == 64u, "dirty count kept while busy");
		check_cond(pso_save_try_begin(&st, 65000ull, 1, &g), "dirty-count flush begins when idle");
		check_cond(g == 64u, "started_gen is 64");
		check_cond(pso_save_load_u32(&st.dirty_since_save) == 0u, "dirty count reset on begin");
		pso_save_finish(&st, g, 1);
		check_cond(!pso_save_is_dirty(&st), "clean after dirty-count flush");

		/* Steady stream of compiles resetting quiet_ns still flushes at max_dirty_ns (15 s) */
		pso_save_init(&st, 0);
		pso_save_note(&st, 1000ull);
		pso_save_note(&st, 4000001000ull);
		pso_save_note(&st, 8000001000ull);
		pso_save_note(&st, 12000001000ull);
		check_cond(!pso_save_ready(&st, 15000000999ull), "not ready at max_dirty_ns - 1");
		check_cond(pso_save_ready(&st, 15000001000ull), "ready at max_dirty_ns");
		check_cond(!pso_save_try_begin(&st, 15000001000ull, 0, &g), "max_dirty_ns gated by queue_idle");
		check_cond(pso_save_try_begin(&st, 15000001000ull, 1, &g), "max_dirty_ns begins when idle");
		check_cond(g == 4u, "started_gen is 4");
		pso_save_finish(&st, g, 1);
		check_cond(!pso_save_is_dirty(&st), "clean after max_dirty_ns flush");
	}

	puts("pso_save ok");
	return 0;
}
