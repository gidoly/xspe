/* gpu_slab.h - backend-agnostic GPU memory slab sub-allocator.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Sub-allocates aligned ranges from large fixed-size backing slabs (VkDeviceMemory
 * on Vulkan, ID3D12Heap on DX12, MTLHeap on Metal) using a sorted free-list with
 * neighbor coalescing. Eliminates steady-state kernel allocation/destruction churn
 * (e.g. WDDM NtGdiDdDDICreateAllocation2 / NtGdiDdDDIDestroyAllocation2) when
 * textures, render targets, and buffers are created and retired.
 *
 * Callers MUST NOT call gpu_slab_free() until the GPU has finished referencing
 * the resource (post-fence retirement path).
 */
#ifndef CTIL_GPU_SLAB_H
#define CTIL_GPU_SLAB_H

#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#define GPU_SLAB_DEFAULT_SIZE (UINT64_C(64) << 20)
#define GPU_SLAB_MAX_ALLOC    (UINT64_C(32) << 20)
#define GPU_SLAB_MAX_SLABS    64u

struct gpu_slab_span {
	uint64_t off;
	uint64_t size;
};

struct gpu_slab_block {
	uint32_t slab;
	uint32_t active;
	uint64_t off;
	uint64_t size;
};

struct gpu_slab {
	uint64_t backing; /* 0 = unused slot; non-zero = backend handle/pointer */
	uint64_t total_size;
	uint64_t free_bytes;
	uint32_t live_count;
	uint32_t pool_tag;
	struct gpu_slab_span *spans;
	uint32_t nspans;
	uint32_t capspans;
};

struct gpu_slab_pool {
	struct gpu_slab slabs[GPU_SLAB_MAX_SLABS];
	uint32_t nslabs;
	uint64_t slab_size;
	uint64_t max_alloc;
};

typedef void (*gpu_slab_free_fn)(uint64_t backing, void *ctx);

static inline void gpu_slab_pool_init(struct gpu_slab_pool *pool, uint64_t slab_size, uint64_t max_alloc)
{
	memset(pool, 0, sizeof *pool);
	pool->slab_size = slab_size ? slab_size : GPU_SLAB_DEFAULT_SIZE;
	pool->max_alloc = max_alloc ? max_alloc : (pool->slab_size >> 1);
}

static inline int gpu_slab_ensure_spans(struct gpu_slab *s, uint32_t need)
{
	uint32_t cap;
	struct gpu_slab_span *next;
	if (need <= s->capspans)
		return 1;
	if (need > (uint32_t)(SIZE_MAX / sizeof *next))
		return 0;
	cap = s->capspans ? s->capspans : 16u;
	while (cap < need) {
		if (cap > (UINT32_MAX >> 1) || (size_t)cap > (SIZE_MAX / sizeof *next) / 2u) {
			cap = need;
			break;
		}
		cap *= 2u;
	}
	next = (struct gpu_slab_span *)realloc(s->spans, (size_t)cap * sizeof *next);
	if (!next)
		return 0;
	s->spans = next;
	s->capspans = cap;
	return 1;
}

static inline int gpu_slab_add_slab(struct gpu_slab_pool *pool, uint32_t pool_tag,
	uint64_t backing, uint64_t total_size)
{
	uint32_t idx = GPU_SLAB_MAX_SLABS, i;
	struct gpu_slab *s;
	if (!backing || total_size == 0u)
		return -1;
	for (i = 0; i < pool->nslabs; i++) {
		if (!pool->slabs[i].backing) {
			idx = i;
			break;
		}
	}
	if (idx == GPU_SLAB_MAX_SLABS) {
		if (pool->nslabs >= GPU_SLAB_MAX_SLABS)
			return -1;
		idx = pool->nslabs++;
	}
	s = &pool->slabs[idx];
	memset(s, 0, sizeof *s);
	if (!gpu_slab_ensure_spans(s, 1u))
		return -1;
	s->backing = backing;
	s->total_size = total_size;
	s->free_bytes = total_size;
	s->live_count = 0u;
	s->pool_tag = pool_tag;
	s->spans[0].off = 0u;
	s->spans[0].size = total_size;
	s->nspans = 1u;
	return (int)idx;
}

static inline int gpu_slab_alloc_from_slab(struct gpu_slab *s, uint32_t slab_idx, uint64_t size, uint64_t align,
	struct gpu_slab_block *out)
{
	uint32_t i;
	uint64_t mask;
	if (!s->backing || size == 0u || align == 0u || (align & (align - 1u)) != 0u || s->free_bytes < size)
		return 0;
	mask = align - 1u;
	for (i = 0; i < s->nspans; i++) {
		uint64_t off = s->spans[i].off;
		uint64_t len = s->spans[i].size;
		uint64_t aligned = (off + mask) & ~mask;
		uint64_t pad;
		if (aligned < off)
			continue; /* overflow guard */
		pad = aligned - off;
		if (pad > len || (len - pad) < size)
			continue;
		{
			uint64_t tail = len - pad - size;
			if (pad > 0u && tail > 0u) {
				if (!gpu_slab_ensure_spans(s, s->nspans + 1u))
					return 0;
				if (i + 1u < s->nspans)
					memmove(&s->spans[i + 2u], &s->spans[i + 1u],
						(size_t)(s->nspans - i - 1u) * sizeof s->spans[0]);
				s->spans[i].off = off;
				s->spans[i].size = pad;
				s->spans[i + 1u].off = aligned + size;
				s->spans[i + 1u].size = tail;
				s->nspans++;
			} else if (pad > 0u) {
				s->spans[i].off = off;
				s->spans[i].size = pad;
			} else if (tail > 0u) {
				s->spans[i].off = aligned + size;
				s->spans[i].size = tail;
			} else {
				if (i + 1u < s->nspans)
					memmove(&s->spans[i], &s->spans[i + 1u],
						(size_t)(s->nspans - i - 1u) * sizeof s->spans[0]);
				s->nspans--;
			}
			s->free_bytes -= size;
			s->live_count++;
			out->slab = slab_idx;
			out->active = 1u;
			out->off = aligned;
			out->size = size;
			return 1;
		}
	}
	return 0;
}

static inline int gpu_slab_try_alloc(struct gpu_slab_pool *pool, uint32_t pool_tag, uint64_t size, uint64_t align,
	struct gpu_slab_block *out, uint64_t *out_backing)
{
	uint32_t i;
	if (!pool || !out || size == 0u || size > pool->max_alloc)
		return 0;
	for (i = 0; i < pool->nslabs; i++) {
		struct gpu_slab *s = &pool->slabs[i];
		if (s->backing && s->pool_tag == pool_tag &&
		    gpu_slab_alloc_from_slab(s, i, size, align, out)) {
			if (out_backing)
				*out_backing = s->backing;
			return 1;
		}
	}
	return 0;
}

static inline void gpu_slab_free(struct gpu_slab_pool *pool, struct gpu_slab_block *block)
{
	struct gpu_slab *s;
	uint64_t off, end;
	uint32_t lo, hi, pos;
	int merge_left = 0, merge_right = 0;
	if (!pool || !block || !block->active)
		return;
	if (block->slab >= pool->nslabs) {
		block->active = 0u;
		return;
	}
	s = &pool->slabs[block->slab];
	if (!s->backing) {
		block->active = 0u;
		return;
	}
	if (s->live_count > 0u)
		s->live_count--;
	if (s->live_count == 0u) {
		/* Entire slab is free: reset to single full span even if realloc failed earlier. */
		if (s->capspans > 0u) {
			s->spans[0].off = 0u;
			s->spans[0].size = s->total_size;
			s->nspans = 1u;
			s->free_bytes = s->total_size;
		}
		block->active = 0u;
		block->slab = 0u;
		block->off = 0u;
		block->size = 0u;
		return;
	}
	off = block->off;
	end = off + block->size;
	/* Binary search for insertion point keeping spans sorted by off. */
	lo = 0u;
	hi = s->nspans;
	while (lo < hi) {
		uint32_t mid = lo + ((hi - lo) >> 1);
		if (s->spans[mid].off < off)
			lo = mid + 1u;
		else
			hi = mid;
	}
	pos = lo;
	if (pos > 0u && s->spans[pos - 1u].off + s->spans[pos - 1u].size == off)
		merge_left = 1;
	if (pos < s->nspans && end == s->spans[pos].off)
		merge_right = 1;
	if (merge_left && merge_right) {
		s->spans[pos - 1u].size += block->size + s->spans[pos].size;
		if (pos + 1u < s->nspans)
			memmove(&s->spans[pos], &s->spans[pos + 1u],
				(size_t)(s->nspans - pos - 1u) * sizeof s->spans[0]);
		s->nspans--;
		s->free_bytes += block->size;
	} else if (merge_left) {
		s->spans[pos - 1u].size += block->size;
		s->free_bytes += block->size;
	} else if (merge_right) {
		s->spans[pos].off = off;
		s->spans[pos].size += block->size;
		s->free_bytes += block->size;
	} else if (gpu_slab_ensure_spans(s, s->nspans + 1u)) {
		if (pos < s->nspans)
			memmove(&s->spans[pos + 1u], &s->spans[pos],
				(size_t)(s->nspans - pos) * sizeof s->spans[0]);
		s->spans[pos].off = off;
		s->spans[pos].size = block->size;
		s->nspans++;
		s->free_bytes += block->size;
	}
	block->active = 0u;
	block->slab = 0u;
	block->off = 0u;
	block->size = 0u;
}

/* Reclaim completely empty slabs (live_count == 0). When keep_one != 0, retains
 * one warm empty slab per pool_tag; when keep_one == 0 (OOM drain), frees all
 * empty slabs. Never shifts active slab indices. */
static inline uint32_t gpu_slab_reclaim_empty(struct gpu_slab_pool *pool, int keep_one,
	gpu_slab_free_fn free_cb, void *ctx)
{
	uint32_t i, j, freed = 0u;
	uint32_t kept_tags[GPU_SLAB_MAX_SLABS];
	uint32_t nkept = 0u;
	if (!pool)
		return 0u;
	for (i = 0; i < pool->nslabs; i++) {
		struct gpu_slab *s = &pool->slabs[i];
		if (!s->backing || s->live_count != 0u)
			continue;
		if (keep_one) {
			int seen = 0;
			for (j = 0; j < nkept; j++) {
				if (kept_tags[j] == s->pool_tag) {
					seen = 1;
					break;
				}
			}
			if (!seen && nkept < GPU_SLAB_MAX_SLABS) {
				kept_tags[nkept++] = s->pool_tag;
				continue;
			}
		}
		if (free_cb)
			free_cb(s->backing, ctx);
		free(s->spans);
		memset(s, 0, sizeof *s);
		freed++;
	}
	return freed;
}

static inline void gpu_slab_pool_destroy(struct gpu_slab_pool *pool, gpu_slab_free_fn free_cb, void *ctx)
{
	uint32_t i;
	if (!pool)
		return;
	for (i = 0; i < pool->nslabs; i++) {
		struct gpu_slab *s = &pool->slabs[i];
		if (s->backing && free_cb)
			free_cb(s->backing, ctx);
		free(s->spans);
	}
	memset(pool, 0, sizeof *pool);
}

#endif /* CTIL_GPU_SLAB_H */
