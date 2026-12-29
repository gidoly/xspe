/* pbuf_pool.h - host-neutral persistent GPU buffer pool, LRU budget, and 4 KiB dirty-run coalescer.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Pure C99, zero platform headers, zero <stdatomic.h>.
 * Manages opaque host device-local buffer handles (VkBuffer, ID3D12Resource, MTLBuffer)
 * with LRU eviction under a configurable VRAM byte budget, deferred epoch-gated retirement,
 * and byte-exact 4 KiB dirty-page run coalescing for sub-range GPU patching.
 */
#ifndef CTIL_PBUF_POOL_H
#define CTIL_PBUF_POOL_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>

#define PBUF_POOL_MAX_ENTRIES    256u
#define PBUF_POOL_DEFAULT_BUDGET (UINT64_C(64) << 20)
#define PBUF_POOL_MAX_RETIRE     512u
#define PBUF_MAX_DIRTY_RUNS      64u
#define PBUF_PAGE_SHIFT          12u
#define PBUF_PAGE_SIZE           (UINT32_C(1) << PBUF_PAGE_SHIFT)

struct pbuf_dirty_run {
	uint32_t dst_off;
	uint32_t len;
};

struct pbuf_entry {
	uint64_t handle;
	uint64_t size;
	uint64_t last_use;
	uint64_t slab_off;
	uint32_t slab_idx;
	uint32_t active;
	uint32_t prev; /* 1-based LRU list index, 0 = none */
	uint32_t next; /* 1-based LRU list index, 0 = none */
};

struct pbuf_retired {
	uint64_t handle;
	uint64_t size;
	uint64_t epoch;
	uint64_t slab_off;
	uint32_t slab_idx;
};

struct pbuf_pool {
	uint64_t budget_bytes;
	uint64_t live_bytes;
	uint64_t use_clock;
	uint64_t allocs;
	uint64_t evicts;
	uint64_t retired_drained;
	uint32_t live_count;
	uint32_t lru_head; /* 1-based least-recently-used entry, 0 = empty */
	uint32_t lru_tail; /* 1-based most-recently-used entry, 0 = empty */
	uint32_t nretired;
	struct pbuf_entry entries[PBUF_POOL_MAX_ENTRIES];
	struct pbuf_retired retired[PBUF_POOL_MAX_RETIRE];
};

typedef void (*pbuf_destroy_fn)(uint64_t handle, uint32_t slab_idx, uint64_t slab_off, uint64_t size, void *ctx);

static inline void pbuf_pool_init(struct pbuf_pool *pool, uint64_t budget_bytes)
{
	if (!pool)
		return;
	memset(pool, 0, sizeof *pool);
	pool->budget_bytes = budget_bytes ? budget_bytes : PBUF_POOL_DEFAULT_BUDGET;
}

static inline void pbuf_pool_lru_unlink(struct pbuf_pool *pool, uint32_t id)
{
	struct pbuf_entry *e = &pool->entries[id - 1u];
	if (e->prev)
		pool->entries[e->prev - 1u].next = e->next;
	else
		pool->lru_head = e->next;
	if (e->next)
		pool->entries[e->next - 1u].prev = e->prev;
	else
		pool->lru_tail = e->prev;
	e->prev = 0u;
	e->next = 0u;
}

static inline void pbuf_pool_lru_push_tail(struct pbuf_pool *pool, uint32_t id)
{
	struct pbuf_entry *e = &pool->entries[id - 1u];
	e->prev = pool->lru_tail;
	e->next = 0u;
	if (pool->lru_tail)
		pool->entries[pool->lru_tail - 1u].next = id;
	else
		pool->lru_head = id;
	pool->lru_tail = id;
}

static inline int pbuf_pool_touch(struct pbuf_pool *pool, uint32_t id)
{
	struct pbuf_entry *e;
	if (!pool || id == 0u || id > PBUF_POOL_MAX_ENTRIES)
		return 0;
	e = &pool->entries[id - 1u];
	if (!e->active)
		return 0;
	e->last_use = ++pool->use_clock;
	if (pool->lru_tail != id) {
		pbuf_pool_lru_unlink(pool, id);
		pbuf_pool_lru_push_tail(pool, id);
	}
	return 1;
}

static inline int pbuf_pool_retire_entry(struct pbuf_pool *pool, uint32_t id, uint64_t retire_epoch)
{
	struct pbuf_entry *e;
	struct pbuf_retired *r;
	if (!pool || id == 0u || id > PBUF_POOL_MAX_ENTRIES)
		return 0;
	e = &pool->entries[id - 1u];
	if (!e->active || pool->nretired >= PBUF_POOL_MAX_RETIRE)
		return 0;
	pbuf_pool_lru_unlink(pool, id);
	r = &pool->retired[pool->nretired++];
	r->handle = e->handle;
	r->size = e->size;
	r->epoch = retire_epoch;
	r->slab_off = e->slab_off;
	r->slab_idx = e->slab_idx;
	if (pool->live_bytes >= e->size)
		pool->live_bytes -= e->size;
	else
		pool->live_bytes = 0u;
	if (pool->live_count > 0u)
		pool->live_count--;
	memset(e, 0, sizeof *e);
	return 1;
}

static inline uint32_t pbuf_pool_evict_lru(struct pbuf_pool *pool, uint64_t retire_epoch, uint64_t *out_handle)
{
	uint32_t id;
	uint64_t h;
	if (!pool || !pool->lru_head)
		return 0u;
	id = pool->lru_head;
	h = pool->entries[id - 1u].handle;
	if (!pbuf_pool_retire_entry(pool, id, retire_epoch))
		return 0u;
	pool->evicts++;
	if (out_handle)
		*out_handle = h;
	return id;
}

/* Allocate an entry in POOL. Never silently evicts live handles: if LRU evictions are
 * required to satisfy budget/slot limits, EVICTED_OUT and NEVICTED_OUT must be non-NULL
 * with sufficient MAX_EVICTED and retire-queue headroom, else allocation fails atomically
 * without mutating any live entry. */
static inline uint32_t pbuf_pool_alloc(struct pbuf_pool *pool, uint64_t handle, uint64_t size,
	uint32_t slab_idx, uint64_t slab_off, uint64_t retire_epoch,
	uint64_t *evicted_out, uint32_t *nevicted_out, uint32_t max_evicted)
{
	uint32_t i, id = 0u, nev = 0u;
	struct pbuf_entry *e;
	if (nevicted_out)
		*nevicted_out = 0u;
	if (!pool || handle == 0u || size == 0u || size > pool->budget_bytes)
		return 0u;
	/* Pre-flight atomic eviction check: verify enough LRU entries can be retired
	 * without exceeding PBUF_POOL_MAX_RETIRE and that caller can receive every evicted handle. */
	{
		uint64_t sim_bytes = pool->live_bytes;
		uint32_t sim_count = pool->live_count;
		uint32_t cur = pool->lru_head;
		uint32_t needed = 0u;
		while ((sim_bytes > pool->budget_bytes || size > pool->budget_bytes - sim_bytes) ||
		       sim_count >= PBUF_POOL_MAX_ENTRIES) {
			if (!cur || pool->nretired + needed >= PBUF_POOL_MAX_RETIRE)
				return 0u;
			if (!evicted_out || !nevicted_out || needed >= max_evicted)
				return 0u;
			e = &pool->entries[cur - 1u];
			if (!e->active)
				return 0u;
			if (sim_bytes >= e->size)
				sim_bytes -= e->size;
			else
				sim_bytes = 0u;
			if (sim_count > 0u)
				sim_count--;
			needed++;
			cur = e->next;
		}
	}
	while (((pool->live_bytes > pool->budget_bytes || size > pool->budget_bytes - pool->live_bytes) ||
	        pool->live_count >= PBUF_POOL_MAX_ENTRIES) &&
	       pool->lru_head != 0u) {
		uint64_t ev_handle = 0u;
		if (!pbuf_pool_evict_lru(pool, retire_epoch, &ev_handle))
			return 0u;
		evicted_out[nev++] = ev_handle;
	}
	if (nevicted_out)
		*nevicted_out = nev;
	if ((pool->live_bytes > pool->budget_bytes || size > pool->budget_bytes - pool->live_bytes) ||
	    pool->live_count >= PBUF_POOL_MAX_ENTRIES)
		return 0u;
	for (i = 0u; i < PBUF_POOL_MAX_ENTRIES; i++) {
		if (!pool->entries[i].active) {
			id = i + 1u;
			break;
		}
	}
	if (!id)
		return 0u;
	e = &pool->entries[id - 1u];
	e->handle = handle;
	e->size = size;
	e->last_use = ++pool->use_clock;
	e->slab_off = slab_off;
	e->slab_idx = slab_idx;
	e->active = 1u;
	e->prev = 0u;
	e->next = 0u;
	pbuf_pool_lru_push_tail(pool, id);
	pool->live_bytes += size;
	pool->live_count++;
	pool->allocs++;
	return id;
}

static inline int pbuf_pool_free(struct pbuf_pool *pool, uint32_t id, uint64_t retire_epoch)
{
	return pbuf_pool_retire_entry(pool, id, retire_epoch);
}

static inline uint32_t pbuf_pool_drain(struct pbuf_pool *pool, uint64_t completed_epoch,
	pbuf_destroy_fn destroy_cb, void *ctx)
{
	uint32_t i, keep = 0u, drained = 0u;
	if (!pool)
		return 0u;
	for (i = 0u; i < pool->nretired; i++) {
		struct pbuf_retired r = pool->retired[i];
		if (r.epoch <= completed_epoch) {
			if (destroy_cb)
				destroy_cb(r.handle, r.slab_idx, r.slab_off, r.size, ctx);
			drained++;
		} else {
			pool->retired[keep++] = r;
		}
	}
	pool->nretired = keep;
	pool->retired_drained += drained;
	return drained;
}

static inline void pbuf_pool_reset(struct pbuf_pool *pool, pbuf_destroy_fn destroy_cb, void *ctx)
{
	uint32_t i;
	if (!pool)
		return;
	for (i = 0u; i < PBUF_POOL_MAX_ENTRIES; i++) {
		if (pool->entries[i].active) {
			if (destroy_cb)
				destroy_cb(pool->entries[i].handle, pool->entries[i].slab_idx,
					pool->entries[i].slab_off, pool->entries[i].size, ctx);
			memset(&pool->entries[i], 0, sizeof pool->entries[i]);
		}
	}
	for (i = 0u; i < pool->nretired; i++) {
		struct pbuf_retired r = pool->retired[i];
		if (destroy_cb)
			destroy_cb(r.handle, r.slab_idx, r.slab_off, r.size, ctx);
	}
	pool->live_bytes = 0u;
	pool->live_count = 0u;
	pool->lru_head = 0u;
	pool->lru_tail = 0u;
	pool->nretired = 0u;
}

/* Coalesce 4 KiB dirty-page bitmask into byte-exact buffer-relative [dst_off, dst_off + len) runs.
 *   dirty_bits:   bit k is 1 if page k (0 <= k < num_pages) is dirty
 *   num_pages:    number of 4 KiB pages overlapping [guest_addr, guest_addr + total_bytes)
 *   page_off:     guest_addr & 4095u (sub-page start offset)
 *   total_bytes:  buffer byte length
 *   out_runs:     caller array of capacity max_runs
 *   out_dirty_bytes: optional total byte count across emitted runs
 * Returns number of emitted runs (0 if clean; collapses to 1 full-range run on overflow).
 */
static inline uint32_t pbuf_coalesce_runs(const uint64_t *dirty_bits, uint32_t num_pages,
	uint32_t page_off, uint32_t total_bytes, struct pbuf_dirty_run *out_runs,
	uint32_t max_runs, uint32_t *out_dirty_bytes)
{
	uint32_t k, nruns = 0u, dbytes = 0u;
	uint32_t run_start = 0u, run_end = 0u;
	int in_run = 0;

	if (out_dirty_bytes)
		*out_dirty_bytes = 0u;
	if (!dirty_bits || !out_runs || max_runs == 0u || num_pages == 0u || total_bytes == 0u)
		return 0u;
	page_off &= (PBUF_PAGE_SIZE - 1u);

	for (k = 0u; k < num_pages; k++) {
		int dirty = ((dirty_bits[k >> 6] >> (k & 63u)) & UINT64_C(1)) != 0u;
		if (dirty) {
			uint64_t raw_a = (uint64_t)k * PBUF_PAGE_SIZE;
			uint64_t raw_b = raw_a + PBUF_PAGE_SIZE;
			uint64_t rel_a = raw_a <= (uint64_t)page_off ? 0u : (raw_a - page_off);
			uint64_t rel_b = raw_b <= (uint64_t)page_off ? 0u : (raw_b - page_off);
			uint32_t a, b;
			if (rel_a >= (uint64_t)total_bytes)
				break;
			a = (uint32_t)rel_a;
			b = rel_b >= (uint64_t)total_bytes ? total_bytes : (uint32_t)rel_b;
			if (a >= b)
				continue;
			if (in_run && a == run_end) {
				run_end = b;
			} else {
				if (in_run) {
					if (nruns >= max_runs) {
						out_runs[0].dst_off = 0u;
						out_runs[0].len = total_bytes;
						if (out_dirty_bytes)
							*out_dirty_bytes = total_bytes;
						return 1u;
					}
					out_runs[nruns].dst_off = run_start;
					out_runs[nruns].len = run_end - run_start;
					dbytes += out_runs[nruns].len;
					nruns++;
				}
				run_start = a;
				run_end = b;
				in_run = 1;
			}
		}
	}
	if (in_run) {
		if (nruns >= max_runs) {
			out_runs[0].dst_off = 0u;
			out_runs[0].len = total_bytes;
			if (out_dirty_bytes)
				*out_dirty_bytes = total_bytes;
			return 1u;
		}
		out_runs[nruns].dst_off = run_start;
		out_runs[nruns].len = run_end - run_start;
		dbytes += out_runs[nruns].len;
		nruns++;
	}
	if (out_dirty_bytes)
		*out_dirty_bytes = dbytes;
	return nruns;
}

#endif /* CTIL_PBUF_POOL_H */
