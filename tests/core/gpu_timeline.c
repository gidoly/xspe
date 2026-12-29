/* gpu_timeline.c - standalone tests for common/gpu_timeline.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#include "gpu_timeline.h"

static void check(int cond, const char *what)
{
	if (!cond) {
		fprintf(stderr, "gpu_timeline test failed: %s\n", what);
		exit(1);
	}
}

struct free_log {
	uint64_t seq[2048];
	uint32_t kind[2048];
	uint32_t n;
};

static void record_free(void *ctx, const struct gpu_defer_entry *e)
{
	struct free_log *log = (struct free_log *)ctx;
	check(log->n < 2048u, "free_log overflow");
	log->seq[log->n] = e->u0;
	log->kind[log->n] = e->kind;
	log->n++;
}

int main(void)
{
	struct gpu_timeline tl;
	struct gpu_defer_ring ring;
	struct free_log log;
	uint32_t i;

	/* 1. Monotonic tickets, defer ticket, fast-path skip, lost-device guard */
	gpu_timeline_init(&tl);
	check(gpu_timeline_completed(&tl) == 0u, "initial completed == 0");
	check(gpu_timeline_is_done(&tl, 0u) == 1, "ticket 0 always done");
	check(gpu_timeline_defer_ticket(&tl, 0) == 0u, "idle defer ticket == 0");
	check(gpu_timeline_defer_ticket(&tl, 1) == 1u, "recording defer ticket == 1");

	check(gpu_timeline_next(&tl) == 1u, "ticket 1");
	check(gpu_timeline_next(&tl) == 2u, "ticket 2");
	check(gpu_timeline_next(&tl) == 3u, "ticket 3");
	check(gpu_timeline_defer_ticket(&tl, 0) == 3u, "submitted defer ticket == 3");
	check(gpu_timeline_defer_ticket(&tl, 1) == 4u, "recording defer ticket == 4");

	check(gpu_timeline_is_done(&tl, 1u) == 0, "ticket 1 not yet done");
	check(gpu_timeline_note_completed(&tl, UINT64_MAX) == 0, "reject UINT64_MAX lost-device value");
	check(gpu_timeline_note_completed(&tl, 4u) == 0, "reject val > next_ticket");
	check(gpu_timeline_completed(&tl) == 0u, "completed unchanged after bogus values");

	check(gpu_timeline_note_completed(&tl, 2u) == 1, "note completed 2");
	check(gpu_timeline_completed(&tl) == 2u, "completed == 2");
	check(gpu_timeline_note_completed(&tl, 1u) == 1, "older value accepted without regression");
	check(gpu_timeline_completed(&tl) == 2u, "completed stays monotonic at 2");

	check(gpu_timeline_is_done(&tl, 1u) == 1, "ticket 1 fast-path done");
	check(gpu_timeline_is_done(&tl, 2u) == 1, "ticket 2 fast-path done");
	check(gpu_timeline_is_done(&tl, 3u) == 0, "ticket 3 still pending");
	check(tl.wait_skips == 2u, "two wait skips recorded");

	gpu_timeline_note_wait(&tl, 3u);
	check(tl.waits == 1u, "one wait recorded");
	check(gpu_timeline_completed(&tl) == 3u, "completed advanced to 3");
	check(gpu_timeline_is_done(&tl, 3u) == 1, "ticket 3 now fast-path done");

	/* 2. FIFO deferred-free ring: partial reclaim, wrap-around, and dynamic growth */
	gpu_defer_init(&ring);
	memset(&log, 0, sizeof log);

	/* Push 40 entries across tickets 1..4 */
	for (i = 0; i < 40u; i++) {
		uint64_t t = (uint64_t)(i / 10u) + 1u;
		check(gpu_defer_push(&ring, t, (i & 3u) + 1u, 0u, (uint64_t)i, 0u, NULL) == 0, "push initial");
	}
	check(ring.count == 40u && ring.cap == 64u, "initial cap 64");

	/* Reclaim through ticket 2 -> first 20 entries in FIFO order */
	check(gpu_defer_reclaim(&ring, 2u, record_free, &log) == 20u, "reclaim 20");
	check(ring.count == 20u && log.n == 20u, "20 remaining");
	for (i = 0; i < 20u; i++)
		check(log.seq[i] == (uint64_t)i, "FIFO order on first reclaim");

	/* Push 500 more entries to force wrap-around + multiple doublings (64 -> 128 -> 256 -> 512 -> 1024) */
	for (i = 40u; i < 540u; i++) {
		uint64_t t = (uint64_t)(i / 10u) + 1u;
		check(gpu_defer_push(&ring, t, 7u, 0u, (uint64_t)i, 0u, NULL) == 0, "push grow");
	}
	check(ring.count == 520u && ring.cap == 1024u, "grew to cap 1024");

	/* Partial reclaim through ticket 30 -> entries 20..299 (280 entries) */
	check(gpu_defer_reclaim(&ring, 30u, record_free, &log) == 280u, "reclaim 280 across wrap+grow");
	check(log.n == 300u && ring.count == 240u, "300 total reclaimed, 240 pending");
	for (i = 0; i < 300u; i++)
		check(log.seq[i] == (uint64_t)i, "strict FIFO preserved across wrap+grow");

	/* Drain all remaining on teardown */
	check(gpu_defer_drain_all(&ring, record_free, &log) == 240u, "drain_all 240");
	check(log.n == 540u && ring.count == 0u, "all 540 drained");
	check(ring.pushed_total == 540u && ring.reclaimed_total == 540u, "telemetry totals match");
	for (i = 0; i < 540u; i++)
		check(log.seq[i] == (uint64_t)i, "full 540 FIFO order");

	gpu_defer_destroy(&ring, record_free, &log);
	check(ring.entries == NULL && ring.cap == 0u && ring.count == 0u, "destroyed cleanly");

	fputs("gpu_timeline ok\n", stdout);
	return 0;
}
