/* gpu_timeline.h - platform-neutral monotonic GPU timeline & deferred-free ring (pure C99).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Shared by tools/ctil/resolute/vulkan/present.c (VkSemaphore timeline),
 * tools/ctil/resolute/dx12/present.c (ID3D12Fence), and
 * tools/ctil/resolute/metal/present.m (MTLSharedEvent).
 *
 * Zero platform/POSIX headers and zero C11 <stdatomic.h>: compiles cleanly
 * under strict C99 (-std=c99 -Wall -Wextra -Werror) and MSVC (/W4 /WX).
 */
#ifndef CTIL_COMMON_GPU_TIMELINE_H
#define CTIL_COMMON_GPU_TIMELINE_H

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#if defined(_MSC_VER) && !defined(__clang__)
#include <intrin.h>
#endif

#define GPU_TL_FN static inline

GPU_TL_FN uint64_t gpu_tl_atomic_load_u64(const uint64_t *p)
{
#if defined(__GNUC__) || defined(__clang__) || defined(__xspe_cc__)
	return __atomic_load_n(p, __ATOMIC_ACQUIRE);
#elif defined(_MSC_VER)
	return (uint64_t)_InterlockedCompareExchange64((volatile __int64 *)p, 0, 0);
#else
#error "gpu_timeline.h: no atomic load is named for this compiler"
#endif
}

GPU_TL_FN void gpu_tl_atomic_store_u64(uint64_t *p, uint64_t v)
{
#if defined(__GNUC__) || defined(__clang__) || defined(__xspe_cc__)
	__atomic_store_n(p, v, __ATOMIC_RELEASE);
#elif defined(_MSC_VER)
	(void)_InterlockedExchange64((volatile __int64 *)p, (__int64)v);
#else
#error "gpu_timeline.h: no atomic store is named for this compiler"
#endif
}

GPU_TL_FN int gpu_tl_atomic_cas_u64(uint64_t *p, uint64_t *expected, uint64_t desired)
{
#if defined(__GNUC__) || defined(__clang__) || defined(__xspe_cc__)
	return __atomic_compare_exchange_n(p, expected, desired, 0, __ATOMIC_RELEASE, __ATOMIC_RELAXED);
#elif defined(_MSC_VER)
	__int64 exp = (__int64)(*expected);
	__int64 prev = _InterlockedCompareExchange64((volatile __int64 *)p, (__int64)desired, exp);
	if (prev == exp)
		return 1;
	*expected = (uint64_t)prev;
	return 0;
#else
#error "gpu_timeline.h: no atomic compare-and-swap is named for this compiler"
#endif
}

/* ---- Monotonic 64-bit timeline ticket tracker ------------------------------------------------ */

struct gpu_timeline {
	uint64_t next_ticket;
	uint64_t completed_cache; /* atomic monotonic lower bound on GPU completed value */
	uint64_t waits;           /* blocking waits performed */
	uint64_t wait_skips;      /* waits elided via completed_cache fast path */
};

GPU_TL_FN void gpu_timeline_init(struct gpu_timeline *tl)
{
	if (!tl)
		return;
	memset(tl, 0, sizeof *tl);
	gpu_tl_atomic_store_u64(&tl->next_ticket, 0u);
}

/* Issue the next monotonic submission ticket (1, 2, 3, ...). */
GPU_TL_FN uint64_t gpu_timeline_next(struct gpu_timeline *tl)
{
	uint64_t t = gpu_tl_atomic_load_u64(&tl->next_ticket) + 1u;
	gpu_tl_atomic_store_u64(&tl->next_ticket, t);
	return t;
}

/* Ticket that may still reference resources destroyed right now. */
GPU_TL_FN uint64_t gpu_timeline_defer_ticket(const struct gpu_timeline *tl, int recording)
{
	uint64_t cur = gpu_tl_atomic_load_u64(&tl->next_ticket);
	return recording ? (cur + 1u) : cur;
}

/* Read the monotonic lower bound of completed tickets. */
GPU_TL_FN uint64_t gpu_timeline_completed(const struct gpu_timeline *tl)
{
	return gpu_tl_atomic_load_u64(&tl->completed_cache);
}

/* Record an observed GPU completion counter value.
 * Rejects bogus lost-device values (e.g. UINT64_MAX > next_ticket) -> returns 0;
 * returns 1 when valid (and monotonically advances completed_cache). */
GPU_TL_FN int gpu_timeline_note_completed(struct gpu_timeline *tl, uint64_t val)
{
	uint64_t prev;
	if (!tl)
		return 0;
	if (val > gpu_tl_atomic_load_u64(&tl->next_ticket))
		return 0;
	prev = gpu_tl_atomic_load_u64(&tl->completed_cache);
	while (val > prev) {
		if (gpu_tl_atomic_cas_u64(&tl->completed_cache, &prev, val))
			break;
	}
	return 1;
}

/* Fast-path check: returns 1 if ticket is already known completed without touching the driver. */
GPU_TL_FN int gpu_timeline_is_done(struct gpu_timeline *tl, uint64_t ticket)
{
	if (ticket == 0u)
		return 1;
	if (gpu_tl_atomic_load_u64(&tl->completed_cache) >= ticket) {
		tl->wait_skips++;
		return 1;
	}
	return 0;
}

/* Record a completed blocking wait on waited_ticket. */
GPU_TL_FN void gpu_timeline_note_wait(struct gpu_timeline *tl, uint64_t waited_ticket)
{
	if (!tl)
		return;
	tl->waits++;
	if (waited_ticket > 0u)
		gpu_timeline_note_completed(tl, waited_ticket);
}

/* ---- Timeline-gated FIFO deferred-free ring -------------------------------------------------- */

struct gpu_defer_entry {
	uint64_t ticket;
	uint32_t kind;
	uint32_t flags;
	uint64_t u0;
	uint64_t u1;
	void *p0;
};

typedef void (*gpu_defer_free_fn)(void *ctx, const struct gpu_defer_entry *e);

struct gpu_defer_ring {
	struct gpu_defer_entry *entries;
	uint32_t head;
	uint32_t count;
	uint32_t cap;
	uint64_t pushed_total;
	uint64_t reclaimed_total;
};

GPU_TL_FN void gpu_defer_init(struct gpu_defer_ring *r)
{
	if (!r)
		return;
	memset(r, 0, sizeof *r);
}

GPU_TL_FN int gpu_defer_grow(struct gpu_defer_ring *r)
{
	uint32_t ncap = r->cap ? (r->cap * 2u) : 64u;
	struct gpu_defer_entry *ne;
	size_t max_cap = SIZE_MAX / sizeof *ne;
	if (ncap < r->cap || (size_t)ncap > max_cap)
		return -1;
	ne = (struct gpu_defer_entry *)malloc((size_t)ncap * sizeof *ne);
	if (!ne)
		return -1;
	if (r->count > 0u) {
		uint32_t first = r->cap - r->head;
		if (first > r->count)
			first = r->count;
		memcpy(ne, r->entries + r->head, (size_t)first * sizeof *ne);
		if (r->count > first)
			memcpy(ne + first, r->entries, (size_t)(r->count - first) * sizeof *ne);
	}
	free(r->entries);
	r->entries = ne;
	r->head = 0u;
	r->cap = ncap;
	return 0;
}

GPU_TL_FN int gpu_defer_push(struct gpu_defer_ring *r, uint64_t ticket, uint32_t kind,
	uint32_t flags, uint64_t u0, uint64_t u1, void *p0)
{
	uint32_t idx;
	struct gpu_defer_entry *e;
	if (!r)
		return -1;
	if (r->count == r->cap && gpu_defer_grow(r) != 0)
		return -1;
	idx = (r->head + r->count) & (r->cap - 1u);
	e = &r->entries[idx];
	e->ticket = ticket;
	e->kind = kind;
	e->flags = flags;
	e->u0 = u0;
	e->u1 = u1;
	e->p0 = p0;
	r->count++;
	r->pushed_total++;
	return 0;
}

/* Reclaim all head entries whose ticket <= completed_ticket in strict FIFO order. */
GPU_TL_FN uint32_t gpu_defer_reclaim(struct gpu_defer_ring *r, uint64_t completed_ticket,
	gpu_defer_free_fn fn, void *ctx)
{
	uint32_t n = 0u;
	if (!r || !r->entries)
		return 0u;
	while (r->count > 0u) {
		struct gpu_defer_entry e = r->entries[r->head];
		if (e.ticket > completed_ticket)
			break;
		r->head = (r->head + 1u) & (r->cap - 1u);
		r->count--;
		r->reclaimed_total++;
		n++;
		if (fn)
			fn(ctx, &e);
	}
	return n;
}

/* Drain all pending entries regardless of ticket (for wait-idle / teardown). */
GPU_TL_FN uint32_t gpu_defer_drain_all(struct gpu_defer_ring *r, gpu_defer_free_fn fn, void *ctx)
{
	uint32_t n = 0u;
	if (!r || !r->entries)
		return 0u;
	while (r->count > 0u) {
		struct gpu_defer_entry e = r->entries[r->head];
		r->head = (r->head + 1u) & (r->cap - 1u);
		r->count--;
		r->reclaimed_total++;
		n++;
		if (fn)
			fn(ctx, &e);
	}
	return n;
}

/* Drain all remaining entries (if fn != NULL) and free backing storage. */
GPU_TL_FN void gpu_defer_destroy(struct gpu_defer_ring *r, gpu_defer_free_fn fn, void *ctx)
{
	if (!r)
		return;
	if (fn)
		gpu_defer_drain_all(r, fn, ctx);
	free(r->entries);
	memset(r, 0, sizeof *r);
}

/* ---- N-slot in-flight command-buffer ring decoupled from 2-slot upload ring ------------------ */

#define GPU_SLOT_MAX 8u

struct gpu_slot_ring {
	uint64_t order[GPU_SLOT_MAX];  /* monotonic submission order (0 when idle) */
	uint8_t up_slot[GPU_SLOT_MAX]; /* 2-slot upload-ring half (0 or 1) owned by each slot */
	uint64_t next_order;
	uint32_t cur_up;               /* active 2-slot upload-ring half (0 or 1) */
	int up_switched;               /* 1 after frame_end flipped cur_up; retire on next begin */
};

GPU_TL_FN void gpu_slot_ring_init(struct gpu_slot_ring *sr)
{
	if (sr)
		memset(sr, 0, sizeof *sr);
}

GPU_TL_FN int gpu_slot_any(const int *submitted, uint32_t n)
{
	uint32_t i;
	for (i = 0; i < n; i++)
		if (submitted[i])
			return 1;
	return 0;
}

GPU_TL_FN uint32_t gpu_slot_newest(const struct gpu_slot_ring *sr, const int *submitted, uint32_t n, uint32_t fallback)
{
	uint32_t i, best = fallback;
	uint64_t best_ord = 0;
	for (i = 0; i < n; i++) {
		if (submitted[i] && sr->order[i] >= best_ord) {
			best_ord = sr->order[i];
			best = i;
		}
	}
	return best;
}

GPU_TL_FN uint32_t gpu_slot_oldest(const struct gpu_slot_ring *sr, const int *submitted, uint32_t n)
{
	uint32_t i, best = n;
	uint64_t best_ord = UINT64_MAX;
	for (i = 0; i < n; i++) {
		if (submitted[i] && sr->order[i] <= best_ord) {
			best_ord = sr->order[i];
			best = i;
		}
	}
	return best;
}

GPU_TL_FN uint32_t gpu_slot_oldest_up(const struct gpu_slot_ring *sr, const int *submitted, uint32_t n, uint32_t up)
{
	uint32_t i, best = n;
	uint64_t best_ord = UINT64_MAX;
	for (i = 0; i < n; i++) {
		if (submitted[i] && sr->up_slot[i] == (uint8_t)up && sr->order[i] <= best_ord) {
			best_ord = sr->order[i];
			best = i;
		}
	}
	return best;
}

GPU_TL_FN uint32_t gpu_slot_oldest_ordered(const struct gpu_slot_ring *sr, const int *submitted, uint32_t n,
					   uint32_t target, const uint32_t *hash_px, const uint32_t *q_used,
					   uint32_t q_mark_n)
{
	uint32_t i, best = n;
	uint64_t best_ord = sr->order[target];
	for (i = 0; i < n; i++) {
		if (i == target || !submitted[i] || sr->order[i] >= best_ord)
			continue;
		if ((hash_px[target] && hash_px[i]) || (q_mark_n > 0u && q_used[i] > 0u)) {
			best_ord = sr->order[i];
			best = i;
		}
	}
	return best;
}

GPU_TL_FN void gpu_slot_mark_submitted(struct gpu_slot_ring *sr, uint32_t s)
{
	sr->up_slot[s] = (uint8_t)sr->cur_up;
	sr->order[s] = ++sr->next_order;
}

GPU_TL_FN void gpu_slot_advance(struct gpu_slot_ring *sr, uint32_t *slot, uint32_t in_flight, int flip_up)
{
	if (in_flight > 1u) {
		*slot = (*slot + 1u) % in_flight;
		if (flip_up) {
			sr->cur_up ^= 1u;
			sr->up_switched = 1;
		}
	}
}

GPU_TL_FN uint32_t gpu_slot_hash_conflict(const int *submitted, const uint32_t *hash_px, uint32_t n, uint32_t s)
{
	uint32_t i, bank = s & 1u;
	for (i = 0; i < n; i++)
		if (i != s && submitted[i] && hash_px[i] && ((i & 1u) == bank))
			return i;
	return n;
}

#endif
