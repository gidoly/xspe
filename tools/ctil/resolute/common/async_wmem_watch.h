/* async_wmem_watch.h - off-thread coalesced wmem write-watch re-arm worker (pure C99).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Shared by tools/ctil/resolute/win32/win32.c and tools/ctil/resolute/unix/unix.c to
 * coalesce recently faulted write-watch pages in 2 MiB chunks and re-arm them off the
 * guest/GPU thread via a backend protect callback.
 *
 * Safety invariants:
 *  1. Fault handlers call only wait-free wmem_rearm_hint_set(pa) (never locks/syscalls).
 *  2. The worker NEVER arms any page with wmem_noaccess_bits set (gpuown PAGE_NOACCESS /
 *     PROT_NONE protection is never downgraded).
 *  3. Honors CTIL_ONE_THREAD and ASYNC_SUBMIT_MODE_DETERMINISTIC / ASYNC_SUBMIT_MODE_DISABLE.
 */
#ifndef CTIL_COMMON_ASYNC_WMEM_WATCH_H
#define CTIL_COMMON_ASYNC_WMEM_WATCH_H

#include <stdint.h>
#include <string.h>

#include "wmem_watch.h"

#ifdef CTIL_ONE_THREAD
/* Single-thread target: inline synchronous bypass, zero OS threads. */
#elif defined(_WIN32)
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#else
#include <pthread.h>
#endif

#ifndef ASYNC_SUBMIT_MODE_DETERMINISTIC
#define ASYNC_SUBMIT_MODE_DETERMINISTIC 32u
#endif
#ifndef ASYNC_SUBMIT_MODE_DISABLE
#define ASYNC_SUBMIT_MODE_DISABLE       64u
#endif

#if defined(__GNUC__) || defined(__clang__)
#define ASYNC_WMEM_WATCH_FN static __attribute__((unused))
#else
#define ASYNC_WMEM_WATCH_FN static inline
#endif

typedef int (*async_wmem_watch_rearm_fn)(void *ctx, uint64_t pa, uint64_t bytes);
typedef void (*async_wmem_watch_drain_fn)(void *ctx);

struct async_wmem_watch {
#ifdef CTIL_ONE_THREAD
	int unused_lock;
#elif defined(_WIN32)
	CRITICAL_SECTION lock;
	CONDITION_VARIABLE cv_work;
	CONDITION_VARIABLE cv_done;
	HANDLE thread;
#else
	pthread_mutex_t lock;
	pthread_cond_t cv_work;
	pthread_cond_t cv_done;
	pthread_t thread;
#endif
	async_wmem_watch_rearm_fn rearm_fn;
	async_wmem_watch_drain_fn drain_fn;
	void *ctx;
	uint64_t page_size;
	uint64_t max_pa;
	uint32_t mode;
	int running;
	int stop;
	uint32_t worker_sleeping;
	uint32_t wake_requested;
	uint32_t worker_idle;
	uint64_t worker_tid;

	/* Telemetry / test counters */
	uint64_t pokes;
	uint64_t wake_skips;
	uint64_t chunks_scanned;
	uint64_t runs_rearmed;
	uint64_t pages_rearmed;
	uint64_t worker_sweeps;
	uint64_t inline_sweeps;
	uint64_t drain_calls;
	uint64_t rearm_errors;
};

static inline uint64_t async_wmem_watch_self_tid(void)
{
#ifdef CTIL_ONE_THREAD
	return 1u;
#elif defined(_WIN32)
	return (uint64_t)GetCurrentThreadId();
#else
	return (uint64_t)(uintptr_t)pthread_self();
#endif
}

ASYNC_WMEM_WATCH_FN int async_wmem_watch_mode_allows(uint32_t mode)
{
#ifdef CTIL_ONE_THREAD
	(void)mode;
	return 0;
#else
	return (mode & (ASYNC_SUBMIT_MODE_DETERMINISTIC | ASYNC_SUBMIT_MODE_DISABLE)) == 0u ? 1 : 0;
#endif
}

static inline unsigned async_wmem_watch_ctz(wmem_watch_word x)
{
#if defined(__GNUC__) || defined(__clang__)
	if (WMEM_WATCH_WORD_BITS == 32u)
		return (unsigned)__builtin_ctz((unsigned)x);
	return (unsigned)__builtin_ctzll((unsigned long long)x);
#else
	unsigned n = 0u;
	while ((x & (wmem_watch_word)1u) == 0u) {
		x >>= 1u;
		n++;
	}
	return n;
#endif
}

static inline void async_wmem_watch_emit_run(struct async_wmem_watch *w, uint64_t pg_start, uint64_t pg_end,
					     uint64_t *any_rearmed)
{
	uint64_t page = w->page_size;
	uint64_t pa0, pa1, cur;
	if (!w->rearm_fn || pg_start >= pg_end)
		return;
	if (page < 4096u || (page & (page - 1u)) != 0u)
		page = 4096u;
	pa0 = (pg_start << 12) & ~(page - 1u);
	pa1 = ((pg_end << 12) + page - 1u) & ~(page - 1u);
	if (pa1 > w->max_pa)
		pa1 = w->max_pa & ~(page - 1u);
	if (pa0 >= pa1)
		return;
	if (page == 4096u) {
		int rc = w->rearm_fn(w->ctx, pa0, pa1 - pa0);
		if (rc == 0) {
			__atomic_fetch_add(&w->runs_rearmed, 1u, __ATOMIC_RELAXED);
			__atomic_fetch_add(&w->pages_rearmed, (pa1 - pa0) >> 12, __ATOMIC_RELAXED);
			*any_rearmed = 1u;
		} else {
			__atomic_fetch_add(&w->rearm_errors, 1u, __ATOMIC_RELAXED);
		}
		return;
	}
	/* Host page > 4 KiB: split around any OS page that contains a noaccess 4 KiB subpage. */
	cur = pa0;
	while (cur < pa1) {
		uint64_t sub_start, sub_end;
		while (cur < pa1 && wmem_noaccess_any(cur >> 12, (cur + page - 1u) >> 12))
			cur += page;
		if (cur >= pa1)
			break;
		sub_start = cur;
		while (cur < pa1 && !wmem_noaccess_any(cur >> 12, (cur + page - 1u) >> 12))
			cur += page;
		sub_end = cur;
		if (sub_end > sub_start) {
			int rc = w->rearm_fn(w->ctx, sub_start, sub_end - sub_start);
			if (rc == 0) {
				__atomic_fetch_add(&w->runs_rearmed, 1u, __ATOMIC_RELAXED);
				__atomic_fetch_add(&w->pages_rearmed, (sub_end - sub_start) >> 12, __ATOMIC_RELAXED);
				*any_rearmed = 1u;
			} else {
				__atomic_fetch_add(&w->rearm_errors, 1u, __ATOMIC_RELAXED);
			}
		}
	}
}

/* Drain wmem_rearm_chunk_bits, coalesce contiguous dirty pages into maximal runs,
 * and invoke rearm_fn(ctx, pa0, bytes) for each run (never touching noaccess pages). */
ASYNC_WMEM_WATCH_FN uint64_t async_wmem_watch_sweep(struct async_wmem_watch *w)
{
	uint64_t max_pa, max_pages;
	uint64_t cw;
	uint64_t run_start = 0u, run_end = 0u;
	uint64_t any_rearmed = 0u;
	int in_run = 0;

	if (!w)
		return 0u;
	max_pa = w->max_pa <= WMEM_WATCH_BITSET_MAX_PA ? w->max_pa : WMEM_WATCH_BITSET_MAX_PA;
	max_pages = max_pa >> 12;

	/* Clear pending flag BEFORE swapping chunk words so concurrent faults re-set it. */
	__atomic_store_n(&wmem_rearm_pending, 0u, __ATOMIC_SEQ_CST);

	for (cw = 0u; cw < WMEM_REARM_CHUNK_WORDS; cw++) {
		wmem_watch_word cw_bits = __atomic_exchange_n(&wmem_rearm_chunk_bits[cw],
							      (wmem_watch_word)0u, __ATOMIC_ACQ_REL);
		while (cw_bits != 0u) {
			unsigned bit = async_wmem_watch_ctz(cw_bits);
			uint64_t chunk_idx = cw * WMEM_WATCH_WORD_BITS + (uint64_t)bit;
			uint64_t pg_lo = chunk_idx * WMEM_REARM_CHUNK_PAGES;
			uint64_t pg_hi = pg_lo + WMEM_REARM_CHUNK_PAGES;
			uint64_t ww0, ww1, ww;

			cw_bits &= (cw_bits - (wmem_watch_word)1u);
			if (pg_lo >= max_pages)
				continue;
			if (pg_hi > max_pages)
				pg_hi = max_pages;
			__atomic_fetch_add(&w->chunks_scanned, 1u, __ATOMIC_RELAXED);

			ww0 = pg_lo / WMEM_WATCH_WORD_BITS;
			ww1 = (pg_hi + WMEM_WATCH_WORD_BITS - 1u) / WMEM_WATCH_WORD_BITS;
			for (ww = ww0; ww < ww1; ww++) {
				wmem_watch_word was = __atomic_load_n(&wmem_was_armed_bits[ww], __ATOMIC_ACQUIRE);
				wmem_watch_word arm = __atomic_load_n(&wmem_armed_bits[ww], __ATOMIC_ACQUIRE);
				wmem_watch_word noa = __atomic_load_n(&wmem_noaccess_bits[ww], __ATOMIC_ACQUIRE);
				wmem_watch_word need = was & ~arm & ~noa;
				uint64_t base_pg = ww * WMEM_WATCH_WORD_BITS;

				if (base_pg + WMEM_WATCH_WORD_BITS > pg_hi) {
					unsigned rem = (unsigned)(pg_hi - base_pg);
					if (rem < WMEM_WATCH_WORD_BITS)
						need &= wmem_word_range_mask(0u, rem - 1u);
				}

				if (need == ~(wmem_watch_word)0u && base_pg + WMEM_WATCH_WORD_BITS <= pg_hi) {
					if (in_run && run_end == base_pg) {
						run_end = base_pg + WMEM_WATCH_WORD_BITS;
					} else {
						if (in_run)
							async_wmem_watch_emit_run(w, run_start, run_end, &any_rearmed);
						run_start = base_pg;
						run_end = base_pg + WMEM_WATCH_WORD_BITS;
						in_run = 1;
					}
					continue;
				}
				if (need == 0u) {
					if (in_run) {
						async_wmem_watch_emit_run(w, run_start, run_end, &any_rearmed);
						in_run = 0;
					}
					continue;
				}
				while (need != 0u) {
					unsigned b = async_wmem_watch_ctz(need);
					uint64_t pg = base_pg + (uint64_t)b;
					need &= (need - (wmem_watch_word)1u);
					if (in_run && run_end == pg) {
						run_end = pg + 1u;
					} else {
						if (in_run)
							async_wmem_watch_emit_run(w, run_start, run_end, &any_rearmed);
						run_start = pg;
						run_end = pg + 1u;
						in_run = 1;
					}
				}
			}
		}
	}
	if (in_run)
		async_wmem_watch_emit_run(w, run_start, run_end, &any_rearmed);

	if (any_rearmed && w->drain_fn) {
		w->drain_fn(w->ctx);
		__atomic_fetch_add(&w->drain_calls, 1u, __ATOMIC_RELAXED);
	}
	return any_rearmed;
}

#ifndef CTIL_ONE_THREAD
static inline void async_wmem_watch_lock(struct async_wmem_watch *w)
{
#ifdef _WIN32
	EnterCriticalSection(&w->lock);
#else
	pthread_mutex_lock(&w->lock);
#endif
}

static inline void async_wmem_watch_unlock(struct async_wmem_watch *w)
{
#ifdef _WIN32
	LeaveCriticalSection(&w->lock);
#else
	pthread_mutex_unlock(&w->lock);
#endif
}

static inline void async_wmem_watch_wait_work(struct async_wmem_watch *w)
{
#ifdef _WIN32
	SleepConditionVariableCS(&w->cv_work, &w->lock, INFINITE);
#else
	pthread_cond_wait(&w->cv_work, &w->lock);
#endif
}

static inline void async_wmem_watch_wait_done(struct async_wmem_watch *w)
{
#ifdef _WIN32
	SleepConditionVariableCS(&w->cv_done, &w->lock, INFINITE);
#else
	pthread_cond_wait(&w->cv_done, &w->lock);
#endif
}

static inline void async_wmem_watch_wake_work(struct async_wmem_watch *w)
{
#ifdef _WIN32
	WakeConditionVariable(&w->cv_work);
#else
	pthread_cond_signal(&w->cv_work);
#endif
}

static inline void async_wmem_watch_wake_done(struct async_wmem_watch *w)
{
#ifdef _WIN32
	WakeAllConditionVariable(&w->cv_done);
#else
	pthread_cond_broadcast(&w->cv_done);
#endif
}

static void async_wmem_watch_loop(struct async_wmem_watch *w)
{
	__atomic_store_n(&w->worker_tid, async_wmem_watch_self_tid(), __ATOMIC_RELEASE);
	for (;;) {
		uint32_t cur_mode = __atomic_load_n(&w->mode, __ATOMIC_ACQUIRE);
		if (async_wmem_watch_mode_allows(cur_mode) &&
		    (__atomic_load_n(&wmem_rearm_pending, __ATOMIC_ACQUIRE) != 0u ||
		     __atomic_load_n(&w->wake_requested, __ATOMIC_ACQUIRE) != 0u)) {
			__atomic_store_n(&w->worker_idle, 0u, __ATOMIC_RELEASE);
			__atomic_store_n(&w->wake_requested, 0u, __ATOMIC_SEQ_CST);
			(void)async_wmem_watch_sweep(w);
			__atomic_fetch_add(&w->worker_sweeps, 1u, __ATOMIC_RELAXED);
			continue;
		}
		if (__atomic_load_n(&w->stop, __ATOMIC_ACQUIRE) != 0)
			break;

		async_wmem_watch_lock(w);
		if (!async_wmem_watch_mode_allows(__atomic_load_n(&w->mode, __ATOMIC_ACQUIRE)))
			__atomic_store_n(&w->wake_requested, 0u, __ATOMIC_SEQ_CST);
		__atomic_store_n(&w->worker_idle, 1u, __ATOMIC_SEQ_CST);
		async_wmem_watch_wake_done(w);
		__atomic_store_n(&w->worker_sleeping, 1u, __ATOMIC_SEQ_CST);
		if (__atomic_load_n(&w->stop, __ATOMIC_SEQ_CST) == 0 &&
		    (!async_wmem_watch_mode_allows(__atomic_load_n(&w->mode, __ATOMIC_SEQ_CST)) ||
		     (__atomic_load_n(&wmem_rearm_pending, __ATOMIC_SEQ_CST) == 0u &&
		      __atomic_load_n(&w->wake_requested, __ATOMIC_SEQ_CST) == 0u))) {
			async_wmem_watch_wait_work(w);
		}
		__atomic_store_n(&w->worker_sleeping, 0u, __ATOMIC_RELAXED);
		async_wmem_watch_unlock(w);
	}
	async_wmem_watch_lock(w);
	__atomic_store_n(&w->worker_idle, 1u, __ATOMIC_SEQ_CST);
	async_wmem_watch_wake_done(w);
	async_wmem_watch_unlock(w);
}

#ifdef _WIN32
static DWORD WINAPI async_wmem_watch_thread_proc(LPVOID arg)
{
	async_wmem_watch_loop((struct async_wmem_watch *)arg);
	return 0;
}
#else
static void *async_wmem_watch_thread_proc(void *arg)
{
	async_wmem_watch_loop((struct async_wmem_watch *)arg);
	return NULL;
}
#endif
#endif /* !CTIL_ONE_THREAD */

/* Start the background coalesced re-arm worker (or configure inline/disabled bypass).
 * Returns 1 if background worker thread is running, 0 if inline/disabled bypass. */
ASYNC_WMEM_WATCH_FN int async_wmem_watch_start(struct async_wmem_watch *w,
					       async_wmem_watch_rearm_fn rearm_fn,
					       async_wmem_watch_drain_fn drain_fn,
					       void *ctx,
					       uint64_t page_size,
					       uint64_t max_pa,
					       uint32_t mode)
{
	if (!w)
		return 0;
	memset(w, 0, sizeof(*w));
	w->rearm_fn = rearm_fn;
	w->drain_fn = drain_fn;
	w->ctx = ctx;
	w->page_size = (page_size >= 4096u && (page_size & (page_size - 1u)) == 0u) ? page_size : 4096u;
	w->max_pa = max_pa;
	w->mode = mode;
	w->worker_idle = 1u;
	if (!async_wmem_watch_mode_allows(mode))
		return 0;
#ifndef CTIL_ONE_THREAD
#ifdef _WIN32
	InitializeCriticalSection(&w->lock);
	InitializeConditionVariable(&w->cv_work);
	InitializeConditionVariable(&w->cv_done);
	w->thread = CreateThread(NULL, 0, async_wmem_watch_thread_proc, w, 0, NULL);
	if (!w->thread) {
		DeleteCriticalSection(&w->lock);
		return 0;
	}
#else
	if (pthread_mutex_init(&w->lock, NULL) != 0)
		return 0;
	if (pthread_cond_init(&w->cv_work, NULL) != 0) {
		pthread_mutex_destroy(&w->lock);
		return 0;
	}
	if (pthread_cond_init(&w->cv_done, NULL) != 0) {
		pthread_cond_destroy(&w->cv_work);
		pthread_mutex_destroy(&w->lock);
		return 0;
	}
	if (pthread_create(&w->thread, NULL, async_wmem_watch_thread_proc, w) != 0) {
		pthread_cond_destroy(&w->cv_done);
		pthread_cond_destroy(&w->cv_work);
		pthread_mutex_destroy(&w->lock);
		return 0;
	}
#endif
	__atomic_store_n(&w->running, 1, __ATOMIC_RELEASE);
	return 1;
#else
	return 0;
#endif
}

/* Zero-lock fast poke: wakes the worker only when wmem_rearm_pending is non-zero
 * and the worker is parked. In deterministic / CTIL_ONE_THREAD mode, runs inline. */
ASYNC_WMEM_WATCH_FN void async_wmem_watch_poke(struct async_wmem_watch *w)
{
	uint32_t cur_mode;
	if (!w)
		return;
	if (__atomic_load_n(&wmem_rearm_pending, __ATOMIC_ACQUIRE) == 0u)
		return;
	cur_mode = __atomic_load_n(&w->mode, __ATOMIC_ACQUIRE);
	if ((cur_mode & ASYNC_SUBMIT_MODE_DISABLE) != 0u)
		return;
	if ((cur_mode & ASYNC_SUBMIT_MODE_DETERMINISTIC) != 0u ||
	    !__atomic_load_n(&w->running, __ATOMIC_ACQUIRE)) {
		(void)async_wmem_watch_sweep(w);
		__atomic_fetch_add(&w->inline_sweeps, 1u, __ATOMIC_RELAXED);
		return;
	}
#ifndef CTIL_ONE_THREAD
	__atomic_fetch_add(&w->pokes, 1u, __ATOMIC_RELAXED);
	__atomic_store_n(&w->wake_requested, 1u, __ATOMIC_SEQ_CST);
	if (__atomic_load_n(&w->worker_sleeping, __ATOMIC_SEQ_CST) != 0u) {
		async_wmem_watch_lock(w);
		async_wmem_watch_wake_work(w);
		async_wmem_watch_unlock(w);
	} else {
		__atomic_fetch_add(&w->wake_skips, 1u, __ATOMIC_RELAXED);
	}
#endif
}

/* Wait for all pending re-arm chunks to be processed (or run inline in bypass mode). */
ASYNC_WMEM_WATCH_FN void async_wmem_watch_drain(struct async_wmem_watch *w)
{
	uint32_t cur_mode;
	if (!w)
		return;
	cur_mode = __atomic_load_n(&w->mode, __ATOMIC_ACQUIRE);
	if ((cur_mode & ASYNC_SUBMIT_MODE_DISABLE) != 0u)
		return;
	if ((cur_mode & ASYNC_SUBMIT_MODE_DETERMINISTIC) != 0u ||
	    !__atomic_load_n(&w->running, __ATOMIC_ACQUIRE)) {
		if (__atomic_load_n(&wmem_rearm_pending, __ATOMIC_ACQUIRE) != 0u) {
			(void)async_wmem_watch_sweep(w);
			__atomic_fetch_add(&w->inline_sweeps, 1u, __ATOMIC_RELAXED);
		}
		return;
	}
#ifndef CTIL_ONE_THREAD
	async_wmem_watch_lock(w);
	while (__atomic_load_n(&w->stop, __ATOMIC_ACQUIRE) == 0 &&
	       async_wmem_watch_mode_allows(__atomic_load_n(&w->mode, __ATOMIC_ACQUIRE)) &&
	       (__atomic_load_n(&wmem_rearm_pending, __ATOMIC_SEQ_CST) != 0u ||
		__atomic_load_n(&w->wake_requested, __ATOMIC_SEQ_CST) != 0u ||
		__atomic_load_n(&w->worker_idle, __ATOMIC_SEQ_CST) == 0u)) {
		if (__atomic_load_n(&wmem_rearm_pending, __ATOMIC_SEQ_CST) != 0u) {
			__atomic_store_n(&w->wake_requested, 1u, __ATOMIC_SEQ_CST);
			async_wmem_watch_wake_work(w);
		}
		async_wmem_watch_wait_done(w);
	}
	async_wmem_watch_unlock(w);
#endif
}

/* Stop and join the background worker cleanly (shutdown only; concurrent-caller safe). */
ASYNC_WMEM_WATCH_FN void async_wmem_watch_stop(struct async_wmem_watch *w)
{
	if (!w || __atomic_exchange_n(&w->running, 0, __ATOMIC_ACQ_REL) == 0)
		return;
#ifndef CTIL_ONE_THREAD
	async_wmem_watch_lock(w);
	__atomic_store_n(&w->stop, 1, __ATOMIC_SEQ_CST);
	async_wmem_watch_wake_work(w);
	async_wmem_watch_unlock(w);
#ifdef _WIN32
	WaitForSingleObject(w->thread, INFINITE);
	CloseHandle(w->thread);
	w->thread = NULL;
	DeleteCriticalSection(&w->lock);
#else
	pthread_join(w->thread, NULL);
	pthread_cond_destroy(&w->cv_done);
	pthread_cond_destroy(&w->cv_work);
	pthread_mutex_destroy(&w->lock);
#endif
#endif
}

/* Update mode flags atomically without destroying locks/CVs (lock/CV destruction stays
 * strictly in async_wmem_watch_stop at shutdown to prevent runtime UAF). */
ASYNC_WMEM_WATCH_FN void async_wmem_watch_set_mode(struct async_wmem_watch *w, uint32_t mode)
{
	if (!w)
		return;
	__atomic_store_n(&w->mode, mode, __ATOMIC_RELEASE);
}

#endif /* CTIL_COMMON_ASYNC_WMEM_WATCH_H */
