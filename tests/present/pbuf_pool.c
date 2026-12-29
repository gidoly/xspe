/* SPDX-License-Identifier: GPL-3.0-or-later */
/* pbuf_pool.c - standalone C99 unit tests for tools/ctil/resolute/common/pbuf_pool.h */
#include <stdio.h>
#include <stdlib.h>
#include "pbuf_pool.h"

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

int main(void)
{
	struct pbuf_pool pool;
	struct destroy_log log;
	uint32_t id1, id2, id3, drained;

	/* 1. Budget-bounded allocation, LRU touch, and epoch-gated deferred retirement */
	memset(&log, 0, sizeof log);
	pbuf_pool_init(&pool, 64u * 1024u);
	CHECK(pool.budget_bytes == 64u * 1024u, "init budget");

	id1 = pbuf_pool_alloc(&pool, 0x101u, 32u * 1024u, 0u, 0u, 1u);
	id2 = pbuf_pool_alloc(&pool, 0x102u, 32u * 1024u, 0u, 32u * 1024u, 1u);
	CHECK(id1 != 0u && id2 != 0u, "alloc two 32K buffers");
	CHECK(pool.live_count == 2u && pool.live_bytes == 64u * 1024u, "live 64K");

	/* Touch id1 so id2 becomes LRU */
	CHECK(pbuf_pool_touch(&pool, id1) == 1, "touch id1");
	CHECK(pool.lru_head == id2 && pool.lru_tail == id1, "id2 is LRU head after touch");

	/* Allocating 32K must evict id2 (handle 0x102) at retire_epoch=2 */
	id3 = pbuf_pool_alloc(&pool, 0x103u, 32u * 1024u, 0u, 64u * 1024u, 2u);
	CHECK(id3 != 0u, "alloc id3 triggers LRU eviction");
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
	CHECK(pbuf_pool_alloc(&pool, 0x999u, 128u * 1024u, 0u, 0u, 3u) == 0u, "oversized alloc rejected");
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

	printf("pbuf_pool ok\n");
	return 0;
}
