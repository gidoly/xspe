/* SPDX-License-Identifier: GPL-3.0-or-later */
/* pbuf_pool.c - standalone C99 unit tests for tools/ctil/resolute/common/pbuf_pool.h */
#include <stdio.h>
#include <stdlib.h>
#include "pbuf_pool.h"
#include "gpu_timeline.h"

#define CHECK(cond, msg)                                                                           \
	do {                                                                                       \
		if (!(cond)) {                                                                     \
			fprintf(stderr, "FAIL: %s (line %d)\n", (msg), __LINE__);                  \
			return 1;                                                                  \
		}                                                                                  \
	} while (0)

struct destroy_log {
	uint32_t count;
	uint64_t handles[32];
	uint64_t bytes;
};

static void test_destroy_cb(uint64_t handle, uint32_t slab_idx, uint64_t slab_off, uint64_t size, void *ctx)
{
	struct destroy_log *log = (struct destroy_log *)ctx;
	(void)slab_idx;
	(void)slab_off;
	if (log->count < 32u)
		log->handles[log->count] = handle;
	log->count++;
	log->bytes += size;
}

static void on_defer_destroy(void *ctx, const struct gpu_defer_entry *e)
{
	uint64_t *freed = (uint64_t *)ctx;
	if (freed && e && e->kind == 4u)
		*freed = e->u0;
}

int main(void)
{
	struct pbuf_pool pool;
	struct destroy_log log;
	uint32_t id1, id2, id3, drained, nev = 0u;
	uint64_t evicted[8];

	/* 1. Budget-bounded allocation, LRU touch, and epoch-gated deferred retirement */
	memset(&log, 0, sizeof log);
	pbuf_pool_init(&pool, 64u * 1024u);
	CHECK(pool.budget_bytes == 64u * 1024u, "init budget");

	id1 = pbuf_pool_alloc(&pool, 0x101u, 32u * 1024u, 0u, 0u, 1u, NULL, NULL, 0u);
	id2 = pbuf_pool_alloc(&pool, 0x102u, 32u * 1024u, 0u, 32u * 1024u, 1u, NULL, NULL, 0u);
	CHECK(id1 != 0u && id2 != 0u, "alloc two 32K buffers");
	CHECK(pool.live_count == 2u && pool.live_bytes == 64u * 1024u, "live 64K");

	/* Touch id1 so id2 becomes LRU */
	CHECK(pbuf_pool_touch(&pool, id1) == 1, "touch id1");
	CHECK(pool.lru_head == id2 && pool.lru_tail == id1, "id2 is LRU head after touch");

	/* Silent eviction without evicted_out must be rejected atomically */
	CHECK(pbuf_pool_alloc(&pool, 0x103u, 32u * 1024u, 0u, 64u * 1024u, 2u, NULL, NULL, 0u) == 0u,
	      "silent evict without output buffer rejected");
	CHECK(pool.evicts == 0u && pool.live_count == 2u && pool.live_bytes == 64u * 1024u,
	      "live entries intact after silent-evict reject");

	/* Allocating 32K with evicted_out must evict id2 (handle 0x102) at retire_epoch=2 and report it */
	id3 = pbuf_pool_alloc(&pool, 0x103u, 32u * 1024u, 0u, 64u * 1024u, 2u, evicted, &nev, 8u);
	CHECK(id3 != 0u && nev == 1u && evicted[0] == 0x102u, "alloc id3 reports evicted id2");
	CHECK(pool.evicts == 1u && pool.live_count == 2u && pool.live_bytes == 64u * 1024u, "post-evict accounting");
	CHECK(pool.nretired == 1u && pool.retired[0].handle == 0x102u && pool.retired[0].epoch == 2u,
	      "evicted id2 queued at epoch 2");

	/* Draining at epoch 1 must NOT destroy epoch 2 retired entry */
	drained = pbuf_pool_drain(&pool, 1u, test_destroy_cb, &log);
	CHECK(drained == 0u && log.count == 0u && pool.nretired == 1u, "epoch 1 drain keeps epoch 2");

	/* Draining at epoch 2 destroys handle 0x102 */
	drained = pbuf_pool_drain(&pool, 2u, test_destroy_cb, &log);
	CHECK(drained == 1u && log.count == 1u && log.handles[0] == 0x102u && pool.nretired == 0u,
	      "epoch 2 drain destroys id2");

	/* Oversized allocation (> budget) is rejected without evicting live entries */
	CHECK(pbuf_pool_alloc(&pool, 0x999u, 128u * 1024u, 0u, 0u, 3u, evicted, &nev, 8u) == 0u && nev == 0u,
	      "oversized alloc rejected");
	CHECK(pool.live_count == 2u, "live entries intact after oversized reject");

	/* Free + reset cleans remaining live and retired handles */
	CHECK(pbuf_pool_free(&pool, id1, 3u) == 1, "free id1");
	CHECK(pool.live_count == 1u && pool.nretired == 1u, "free id1 moves to retired");
	pbuf_pool_reset(&pool, test_destroy_cb, &log);
	CHECK(pool.live_count == 0u && pool.live_bytes == 0u && pool.nretired == 0u, "reset clears pool");
	CHECK(log.count == 3u && log.bytes == 96u * 1024u, "all 3 handles destroyed");

	/* 2. 4 KiB dirty-page run coalescing */
	{
		uint64_t bits[4];
		struct pbuf_dirty_run runs[8];
		uint32_t nruns, dbytes;

		/* Clean buffer -> 0 runs */
		memset(bits, 0, sizeof bits);
		nruns = pbuf_coalesce_runs(bits, 16u, 0u, 65536u, runs, 8u, &dbytes);
		CHECK(nruns == 0u && dbytes == 0u, "clean buffer -> 0 runs");

		/* Single middle page (page 4 of 16) -> 1 run at 16K..20K */
		bits[0] = UINT64_C(1) << 4;
		nruns = pbuf_coalesce_runs(bits, 16u, 0u, 65536u, runs, 8u, &dbytes);
		CHECK(nruns == 1u && dbytes == 4096u && runs[0].dst_off == 16384u && runs[0].len == 4096u,
		      "single dirty page");

		/* Adjacent pages 1,2 + isolated page 10 -> 2 runs (8K + 4K = 12K) */
		bits[0] = (UINT64_C(1) << 1) | (UINT64_C(1) << 2) | (UINT64_C(1) << 10);
		nruns = pbuf_coalesce_runs(bits, 16u, 0u, 65536u, runs, 8u, &dbytes);
		CHECK(nruns == 2u && dbytes == 12288u, "two coalesced runs total 12K");
		CHECK(runs[0].dst_off == 4096u && runs[0].len == 8192u, "run 0 is pages 1..2");
		CHECK(runs[1].dst_off == 40960u && runs[1].len == 4096u, "run 1 is page 10");

		/* Unaligned start (page_off=512) and unaligned tail (total_bytes=9000 -> spans 3 pages: 0,1,2) */
		/* Page 0 covers [0, 3584), Page 1 covers [3584, 7680), Page 2 covers [7680, 9000) */
		bits[0] = (UINT64_C(1) << 0) | (UINT64_C(1) << 2);
		nruns = pbuf_coalesce_runs(bits, 3u, 512u, 9000u, runs, 8u, &dbytes);
		CHECK(nruns == 2u, "unaligned 2 runs");
		CHECK(runs[0].dst_off == 0u && runs[0].len == 3584u, "unaligned head run clamped");
		CHECK(runs[1].dst_off == 7680u && runs[1].len == 1320u, "unaligned tail run clamped");
		CHECK(dbytes == 3584u + 1320u, "unaligned dirty bytes exact");

		/* Overflow (> max_runs=2) collapses into single full-range run [0, total_bytes) */
		bits[0] = (UINT64_C(1) << 0) | (UINT64_C(1) << 2) | (UINT64_C(1) << 4);
		nruns = pbuf_coalesce_runs(bits, 16u, 0u, 65536u, runs, 2u, &dbytes);
		CHECK(nruns == 1u && dbytes == 65536u && runs[0].dst_off == 0u && runs[0].len == 65536u,
		      "overflow collapses to full-range run");
	}

	/* 3. Atomic eviction: retire-limit and max_evicted failures must never destroy live entries */
	{
		uint32_t k, saved_head, ids[4];
		uint64_t saved_evicts;
		pbuf_pool_init(&pool, 64u * 1024u);
		/* Fill retired queue to PBUF_POOL_MAX_RETIRE - 1 (1 retire slot left) */
		for (k = 0u; k < PBUF_POOL_MAX_RETIRE - 1u; k++) {
			uint32_t tid = pbuf_pool_alloc(&pool, UINT64_C(0x1000) + k, 4096u, 0u, 0u, 5u, NULL, NULL, 0u);
			CHECK(tid != 0u, "fill retire queue alloc");
			CHECK(pbuf_pool_free(&pool, tid, 5u) == 1, "fill retire queue free");
		}
		CHECK(pool.nretired == PBUF_POOL_MAX_RETIRE - 1u && pool.live_count == 0u,
		      "retire queue has 1 slot left");
		/* Allocate 4 x 16 KiB = 64 KiB live entries */
		for (k = 0u; k < 4u; k++) {
			ids[k] = pbuf_pool_alloc(&pool, UINT64_C(0x2000) + k, 16u * 1024u, 0u,
			                         (uint64_t)k * 16u * 1024u, 6u, NULL, NULL, 0u);
			CHECK(ids[k] != 0u, "alloc 4x16K live entries");
		}
		CHECK(pool.live_count == 4u && pool.live_bytes == 64u * 1024u, "4 live entries fill 64K");
		saved_evicts = pool.evicts;
		saved_head = pool.lru_head;
		/* Requesting 48 KiB needs 3 evictions, but only 1 retire slot remains -> must fail atomically */
		CHECK(pbuf_pool_alloc(&pool, 0xBEEFu, 48u * 1024u, 0u, 0u, 7u, evicted, &nev, 8u) == 0u && nev == 0u,
		      "multi-evict exceeding retire limit rejected");
		CHECK(pool.live_count == 4u && pool.live_bytes == 64u * 1024u,
		      "all 4 live entries preserved on retire-limit failure");
		CHECK(pool.nretired == PBUF_POOL_MAX_RETIRE - 1u && pool.evicts == saved_evicts &&
		      pool.lru_head == saved_head,
		      "no partial eviction or LRU mutation on failure");
		for (k = 0u; k < 4u; k++)
			CHECK(pool.entries[ids[k] - 1u].active == 1u, "each live entry still active");
		/* Requesting 16 KiB needs 1 eviction -> fits in last retire slot and reports exact handle */
		CHECK(pbuf_pool_alloc(&pool, 0xCAFEu, 16u * 1024u, 0u, 0u, 7u, evicted, &nev, 1u) != 0u &&
		      nev == 1u && evicted[0] == UINT64_C(0x2000),
		      "single evict fits last retire slot and reports handle");
		CHECK(pool.nretired == PBUF_POOL_MAX_RETIRE && pool.live_count == 4u &&
		      pool.live_bytes == 64u * 1024u && pool.evicts == saved_evicts + 1u,
		      "retire queue now full after single evict");
		/* Now 0 retire slots remain: any eviction-needing alloc must fail atomically */
		CHECK(pbuf_pool_alloc(&pool, 0xDEADu, 16u * 1024u, 0u, 0u, 8u, evicted, &nev, 8u) == 0u && nev == 0u,
		      "alloc fails when retire queue full");
		CHECK(pool.live_count == 4u && pool.live_bytes == 64u * 1024u &&
		      pool.evicts == saved_evicts + 1u,
		      "live entries intact when retire queue full");
		/* Drain retire queue and verify max_evicted < needed also fails atomically */
		CHECK(pbuf_pool_drain(&pool, 10u, NULL, NULL) == PBUF_POOL_MAX_RETIRE, "drain full retire queue");
		CHECK(pbuf_pool_alloc(&pool, 0xFACEu, 48u * 1024u, 0u, 0u, 9u, evicted, &nev, 2u) == 0u && nev == 0u,
		      "max_evicted < needed fails atomically");
		CHECK(pool.live_count == 4u && pool.live_bytes == 64u * 1024u &&
		      pool.evicts == saved_evicts + 1u,
		      "live entries intact when max_evicted too small");
		pbuf_pool_reset(&pool, NULL, NULL);
		CHECK(pool.live_count == 0u && pool.nretired == 0u, "reset after atomic eviction test");
	}

	/* 7. Retire-queue overflow handoff to dynamically growing gpu_defer_ring (no premature destroy/flush) */
	{
		struct gpu_defer_ring defer_ring;
		struct destroy_log dlog;
		uint32_t k, ov_id;
		uint64_t defer_freed = 0u;
		pbuf_pool_init(&pool, 64u * 1024u);
		gpu_defer_init(&defer_ring);
		memset(&dlog, 0, sizeof dlog);
		for (k = 0u; k < PBUF_POOL_MAX_RETIRE; k++) {
			uint32_t tmp = pbuf_pool_alloc(&pool, UINT64_C(0x5000) + k, 4096u, 0u, 0u, 10u, NULL, NULL, 0u);
			CHECK(tmp != 0u && pbuf_pool_free(&pool, tmp, 10u) == 1, "fill retire slot for overflow test");
		}
		CHECK(pool.nretired == PBUF_POOL_MAX_RETIRE, "retire queue saturated at 512");
		ov_id = pbuf_pool_alloc(&pool, UINT64_C(0x9999), 8192u, 0u, UINT64_C(0x8888), 10u, NULL, NULL, 0u);
		CHECK(ov_id != 0u && pool.live_count == 1u && pool.live_bytes == 8192u, "alloc overflow candidate");
		/* pbuf_pool_free fails because retire queue is full; hand off to gpu_defer_ring at epoch 12 */
		CHECK(pbuf_pool_free(&pool, ov_id, 12u) == 0, "pbuf_pool_free reports full retire queue");
		{
			struct pbuf_entry *e = &pool.entries[ov_id - 1u];
			CHECK(gpu_defer_push(&defer_ring, 12u, 4u, 0u, e->handle, e->slab_off, NULL) == 0,
			      "overflow handed off to gpu_defer_ring");
			pbuf_pool_lru_unlink(&pool, ov_id);
			pool.live_bytes -= e->size;
			pool.live_count--;
			memset(e, 0, sizeof *e);
		}
		CHECK(pool.live_count == 0u && pool.live_bytes == 0u, "overflow entry unlinked cleanly");
		/* Reclaim at epoch 11: pool entries (epoch 10) drain, but overflow entry (epoch 12) stays alive */
		CHECK(pbuf_pool_drain(&pool, 11u, test_destroy_cb, &dlog) == PBUF_POOL_MAX_RETIRE, "pool drains epoch 10");
		CHECK(dlog.count == PBUF_POOL_MAX_RETIRE, "pool destroy callback invoked 512 times");
		gpu_defer_reclaim(&defer_ring, 11u, on_defer_destroy, &defer_freed);
		CHECK(defer_freed == 0u, "overflow handle NOT destroyed before epoch 12");
		/* Reclaim at epoch 12: overflow handle destroyed cleanly */
		gpu_defer_reclaim(&defer_ring, 12u, on_defer_destroy, &defer_freed);
		CHECK(defer_freed == UINT64_C(0x9999), "overflow handle destroyed at epoch 12");
		gpu_defer_destroy(&defer_ring, on_defer_destroy, &defer_freed);
	}

	printf("pbuf_pool ok\n");
	return 0;
}
