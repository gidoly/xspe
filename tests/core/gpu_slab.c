/* gpu_slab.c - standalone tests for common/gpu_slab.h sub-allocator.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "gpu_slab.h"

static void check(int ok, const char *what)
{
	if (!ok) {
		fprintf(stderr, "gpu_slab test failed: %s\n", what);
		abort();
	}
}

static uint32_t g_backing_live;
static uint32_t g_backing_freed;
static uint64_t g_backing_next = UINT64_C(0x100000000); /* > 32-bit handle test */

static uint64_t mock_alloc_slab(void)
{
	g_backing_live++;
	return g_backing_next++;
}

static void mock_free_slab(uint64_t backing, void *ctx)
{
	(void)ctx;
	check(backing >= UINT64_C(0x100000000), "mock_free_slab 64-bit handle preserved");
	g_backing_live--;
	g_backing_freed++;
}

static int alloc_with_grow(struct gpu_slab_pool *pool, uint32_t tag, uint64_t size, uint64_t align,
	struct gpu_slab_block *out, uint64_t *out_backing)
{
	uint64_t bk;
	int idx;
	if (gpu_slab_try_alloc(pool, tag, size, align, out, out_backing))
		return 1;
	if (size == 0u || size > pool->max_alloc)
		return 0;
	bk = mock_alloc_slab();
	idx = gpu_slab_add_slab(pool, tag, bk, pool->slab_size);
	if (idx < 0) {
		mock_free_slab(bk, NULL);
		return 0;
	}
	check(gpu_slab_alloc_from_slab(&pool->slabs[idx], (uint32_t)idx, size, align, out),
	      "alloc_from_new_slab");
	if (out_backing)
		*out_backing = bk;
	return 1;
}

static uint32_t xorshift32(uint32_t *s)
{
	uint32_t x = *s;
	x ^= x << 13;
	x ^= x >> 17;
	x ^= x << 5;
	*s = x;
	return x;
}

int main(void)
{
	struct gpu_slab_pool pool;
	struct gpu_slab_block a, b, c, d;
	uint64_t bk = 0u;

	/* 1. Alignment, non-pow2 guard, & left/right/both coalescing */
	gpu_slab_pool_init(&pool, UINT64_C(64) << 20, UINT64_C(32) << 20);
	check(alloc_with_grow(&pool, 0u, 4096u, 4096u, &a, &bk), "alloc a");
	check(bk >= UINT64_C(0x100000000), "64-bit backing returned intact");
	check(a.off == 0u && a.size == 4096u, "a off/size");
	check(!gpu_slab_try_alloc(&pool, 0u, 4096u, 0u, &b, &bk), "align==0 rejected");
	check(!gpu_slab_try_alloc(&pool, 0u, 4096u, 3u, &b, &bk), "non-pow2 align rejected");
	check(alloc_with_grow(&pool, 0u, 1000u, 65536u, &b, &bk), "alloc b aligned 64K");
	check((b.off & 65535u) == 0u && b.off == 65536u, "b 64K aligned");
	check(alloc_with_grow(&pool, 0u, 4096u, 4194304u, &c, &bk), "alloc c aligned 4M");
	check((c.off & 4194303u) == 0u && c.off == 4194304u, "c 4M aligned");

	/* Free a (left), c (right), then b (middle -> coalesces both sides into 1 full span) */
	gpu_slab_free(&pool, &a);
	gpu_slab_free(&pool, &c);
	gpu_slab_free(&pool, &b);
	check(pool.slabs[0].live_count == 0u, "live_count == 0");
	check(pool.slabs[0].nspans == 1u, "coalesced into 1 span");
	check(pool.slabs[0].spans[0].off == 0u && pool.slabs[0].spans[0].size == pool.slab_size,
	      "full slab recovered");

	/* 2. >32 MiB bypass */
	check(!alloc_with_grow(&pool, 0u, (UINT64_C(32) << 20) + 4096u, 65536u, &d, &bk),
	      ">32 MiB bypasses slab");

	/* 3. Multi-slab growth + pool_tag isolation + OOM reclaim (keep_one=1 vs keep_one=0) */
	check(alloc_with_grow(&pool, 0u, UINT64_C(32) << 20, 65536u, &a, &bk), "slab0 half1");
	check(alloc_with_grow(&pool, 0u, UINT64_C(32) << 20, 65536u, &b, &bk), "slab0 half2");
	check(alloc_with_grow(&pool, 0u, UINT64_C(32) << 20, 65536u, &c, &bk), "slab1 half1");
	check(alloc_with_grow(&pool, 1u, UINT64_C(16) << 20, 65536u, &d, &bk), "tag1 slab");
	check(c.slab != a.slab && d.slab != a.slab && d.slab != c.slab, "distinct slabs");

	gpu_slab_free(&pool, &a);
	gpu_slab_free(&pool, &b);
	gpu_slab_free(&pool, &c);
	check(gpu_slab_reclaim_empty(&pool, 1, mock_free_slab, NULL) == 1u, "reclaim keep_one=1");
	check(gpu_slab_reclaim_empty(&pool, 0, mock_free_slab, NULL) == 1u, "reclaim keep_one=0");
	check(g_backing_live == 1u, "only live tag-1 slab remains");
	gpu_slab_free(&pool, &d);
	gpu_slab_pool_destroy(&pool, mock_free_slab, NULL);
	check(g_backing_live == 0u && g_backing_freed > 0u, "destroy freed all slabs");

	/* 4. 100,000 randomized alloc/free fuzzing: zero overlaps, zero leaks, full coalesce */
	{
		enum { SLOTS = 256 };
		struct gpu_slab_block live[SLOTS];
		uint32_t rng = 0xCAFEBABEu, iter, i, j;
		uint64_t aligns[4] = { 4096u, 65536u, 262144u, 4194304u };
		memset(live, 0, sizeof live);
		gpu_slab_pool_init(&pool, UINT64_C(64) << 20, UINT64_C(16) << 20);
		for (iter = 0; iter < 100000u; iter++) {
			uint32_t s = xorshift32(&rng) & (SLOTS - 1u);
			if (live[s].active) {
				gpu_slab_free(&pool, &live[s]);
			} else {
				uint64_t al = aligns[xorshift32(&rng) & 3u];
				uint64_t sz = ((uint64_t)(xorshift32(&rng) % 512u) + 1u) * 4096u;
				uint32_t tag = xorshift32(&rng) & 1u;
				if (alloc_with_grow(&pool, tag, sz, al, &live[s], &bk)) {
					check((live[s].off & (al - 1u)) == 0u, "fuzz alignment");
					check(live[s].off + live[s].size <= pool.slab_size, "fuzz bounds");
					if ((iter & 31u) == 0u) {
						for (j = 0; j < SLOTS; j++) {
							if (j == s || !live[j].active || live[j].slab != live[s].slab)
								continue;
							check(live[s].off + live[s].size <= live[j].off ||
							      live[j].off + live[j].size <= live[s].off,
							      "fuzz non-overlap");
						}
					}
				}
			}
		}
		for (i = 0; i < SLOTS; i++) {
			if (live[i].active)
				gpu_slab_free(&pool, &live[i]);
		}
		for (i = 0; i < pool.nslabs; i++) {
			if (!pool.slabs[i].backing)
				continue;
			check(pool.slabs[i].live_count == 0u, "fuzz live_count == 0");
			check(pool.slabs[i].nspans == 1u, "fuzz full coalesce");
			check(pool.slabs[i].spans[0].off == 0u &&
			      pool.slabs[i].spans[0].size == pool.slab_size, "fuzz full bytes");
		}
		gpu_slab_pool_destroy(&pool, mock_free_slab, NULL);
		check(g_backing_live == 0u, "fuzz all slabs freed");
	}

	fputs("gpu_slab ok\n", stdout);
	return 0;
}
