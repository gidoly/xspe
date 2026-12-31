/* async_retire.h - lock-free bounded SPSC off-thread GPU resource retirement ring (pure C99).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Shared by host graphics backends to move deferred GPU handle/buffer destruction
 * off the guest/GPU thread while preserving strict FIFO retirement order and
 * monotonic GPU timeline gating.
 *
 * Two modes in one ring:
 *  - ticket == 0: immediate offload (worker destroys immediately without waiting on timeline).
 *  - ticket >  0: timeline-gated offload (worker waits until gpu_timeline_completed(tl) >= ticket,
 *                 optionally polling poll_fn(ctx) and parking on cv_work with a short timed wait
 *                 until async_retire_poke(q) wakes it).
 *
 * Design: cache-line-separated lock-free SPSC ring (1024 slots) using GCC/Clang __atomic_*
 * built-ins (strict C99, no <stdatomic.h>), consumer cached-head batch draining, and a
 * SEQ_CST sleep-flag handshake so mutexes/CVs are touched only when a side parks.
 */
#ifndef CTIL_COMMON_ASYNC_RETIRE_H
#define CTIL_COMMON_ASYNC_RETIRE_H

#include <stdint.h>
#include <string.h>

#include "async_submit.h"
#include "gpu_timeline.h"

#if !defined(CTIL_ONE_THREAD) && !defined(_WIN32)
#include <time.h>
#if !defined(CLOCK_REALTIME)
#include <sys/time.h>
#endif
#endif

#define ASYNC_RETIRE_CAP 1024u
#define ASYNC_RETIRE_MASK (ASYNC_RETIRE_CAP - 1u)
#define ASYNC_RETIRE_WAIT_MS 2u

#if defined(__GNUC__) || defined(__clang__)
#define ASYNC_RETIRE_FN static __attribute__((unused))
#else
#define ASYNC_RETIRE_FN static
#endif

typedef void (*async_retire_free_fn)(void *ctx, const struct gpu_defer_entry *e);
typedef uint64_t (*async_retire_poll_fn)(void *ctx);

struct async_retire {
	/* Cold configuration and slow-path park/wake primitives */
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
	struct gpu_timeline *tl;
	async_retire_free_fn free_fn;
	async_retire_poll_fn poll_fn;
	void *ctx;
	int running;
	int stop;
	int force_drain;
	uint64_t worker_tid;

	/* Inline fallback queue used when !running (deterministic/disable/CTIL_ONE_THREAD) */
	struct gpu_defer_ring inline_ring;

	/* Producer-owned cache line */
	uint8_t pad_prod[64];
	uint64_t enqueued;
	uint64_t cached_retired;
	uint32_t putter_sleeps;
	uint64_t wake_skips;
	uint64_t full_waits;
	uint64_t drain_waits;
	uint64_t sync_fallbacks;
	uint64_t pokes;

	/* Consumer-owned cache line */
	uint8_t pad_cons[64];
	uint64_t retired;
	uint64_t cached_enqueued;
	uint32_t taker_sleeps;
	uint64_t worker_runs;
	uint64_t worker_batches;
	uint64_t poll_calls;

	/* SPSC ring buffer */
	uint8_t pad_ring[64];
	struct gpu_defer_entry ring[ASYNC_RETIRE_CAP];
};

#ifndef CTIL_ONE_THREAD
static inline void async_retire_lock(struct async_retire *q)
{
#ifdef _WIN32
	EnterCriticalSection(&q->lock);
#else
	pthread_mutex_lock(&q->lock);
#endif
}

static inline void async_retire_unlock(struct async_retire *q)
{
#ifdef _WIN32
	LeaveCriticalSection(&q->lock);
#else
	pthread_mutex_unlock(&q->lock);
#endif
}

static inline void async_retire_wait_work(struct async_retire *q)
{
#ifdef _WIN32
	SleepConditionVariableCS(&q->cv_work, &q->lock, INFINITE);
#else
	pthread_cond_wait(&q->cv_work, &q->lock);
#endif
}

static inline void async_retire_wait_work_ms(struct async_retire *q, uint32_t ms)
{
#ifdef _WIN32
	SleepConditionVariableCS(&q->cv_work, &q->lock, (DWORD)ms);
#else
	struct timespec ts;
#ifdef CLOCK_REALTIME
	clock_gettime(CLOCK_REALTIME, &ts);
#else
	struct timeval tv;
	gettimeofday(&tv, NULL);
	ts.tv_sec = tv.tv_sec;
	ts.tv_nsec = (long)tv.tv_usec * 1000L;
#endif
	ts.tv_nsec += (long)ms * 1000000L;
	while (ts.tv_nsec >= 1000000000L) {
		ts.tv_nsec -= 1000000000L;
		ts.tv_sec += 1;
	}
	(void)pthread_cond_timedwait(&q->cv_work, &q->lock, &ts);
#endif
}

static inline void async_retire_wait_done(struct async_retire *q)
{
#ifdef _WIN32
	SleepConditionVariableCS(&q->cv_done, &q->lock, INFINITE);
#else
	pthread_cond_wait(&q->cv_done, &q->lock);
#endif
}

static inline void async_retire_wake_work(struct async_retire *q)
{
#ifdef _WIN32
	WakeConditionVariable(&q->cv_work);
#else
	pthread_cond_signal(&q->cv_work);
#endif
}

static inline void async_retire_wake_done(struct async_retire *q)
{
#ifdef _WIN32
	WakeAllConditionVariable(&q->cv_done);
#else
	pthread_cond_broadcast(&q->cv_done);
#endif
}

static inline uint64_t async_retire_poll_timeline(struct async_retire *q)
{
	uint64_t comp;
	if (!q->tl)
		return UINT64_MAX;
	comp = gpu_timeline_completed(q->tl);
	if (q->poll_fn) {
		uint64_t polled = q->poll_fn(q->ctx);
		q->poll_calls++;
		if (polled > 0u) {
			gpu_timeline_note_completed(q->tl, polled);
			comp = gpu_timeline_completed(q->tl);
		}
	}
	return comp;
}

static void async_retire_loop(struct async_retire *q)
{
	__atomic_store_n(&q->worker_tid, async_submit_self_tid(), __ATOMIC_RELEASE);
	for (;;) {
		uint64_t ret = q->retired;
		uint64_t enq = q->cached_enqueued;
		int stopping, forcing;
		if (ret == enq) {
			enq = __atomic_load_n(&q->enqueued, __ATOMIC_ACQUIRE);
			q->cached_enqueued = enq;
		}
		stopping = __atomic_load_n(&q->stop, __ATOMIC_ACQUIRE);
		forcing = __atomic_load_n(&q->force_drain, __ATOMIC_ACQUIRE);
		if (ret < enq) {
			struct gpu_defer_entry head = q->ring[ret & ASYNC_RETIRE_MASK];
			uint64_t comp = q->tl ? gpu_timeline_completed(q->tl) : UINT64_MAX;
			int ready = (stopping != 0 || forcing != 0 || head.ticket == 0u || head.ticket <= comp);
			if (!ready && q->poll_fn) {
				comp = async_retire_poll_timeline(q);
				ready = (head.ticket <= comp);
			}
			if (ready) {
				q->worker_batches++;
				do {
					struct gpu_defer_entry e = q->ring[ret & ASYNC_RETIRE_MASK];
					if (!stopping && !forcing && e.ticket > 0u && e.ticket > comp) {
						comp = q->tl ? gpu_timeline_completed(q->tl) : UINT64_MAX;
						if (e.ticket > comp && q->poll_fn)
							comp = async_retire_poll_timeline(q);
						if (e.ticket > comp) {
							stopping = __atomic_load_n(&q->stop, __ATOMIC_ACQUIRE);
							forcing = __atomic_load_n(&q->force_drain, __ATOMIC_ACQUIRE);
							if (!stopping && !forcing)
								break;
						}
					}
					if (q->free_fn)
						q->free_fn(q->ctx, &e);
					ret++;
					q->worker_runs++;
					__atomic_store_n(&q->retired, ret, __ATOMIC_RELEASE);
					if (__atomic_load_n(&q->putter_sleeps, __ATOMIC_RELAXED) != 0u) {
						async_retire_lock(q);
						async_retire_wake_done(q);
						async_retire_unlock(q);
					}
					if (ret == enq) {
						enq = __atomic_load_n(&q->enqueued, __ATOMIC_ACQUIRE);
						q->cached_enqueued = enq;
					}
				} while (ret < enq);
				/* SEQ_CST fence at batch end so a waiting producer never misses final retired */
				__atomic_thread_fence(__ATOMIC_SEQ_CST);
				if (__atomic_load_n(&q->putter_sleeps, __ATOMIC_SEQ_CST) != 0u) {
					async_retire_lock(q);
					async_retire_wake_done(q);
					async_retire_unlock(q);
				}
				continue;
			}
			/* Head entry is timeline-gated and still pending: park briefly until poked or timeout */
			async_retire_lock(q);
			__atomic_store_n(&q->taker_sleeps, 1u, __ATOMIC_SEQ_CST);
			stopping = __atomic_load_n(&q->stop, __ATOMIC_SEQ_CST);
			forcing = __atomic_load_n(&q->force_drain, __ATOMIC_SEQ_CST);
			comp = q->tl ? gpu_timeline_completed(q->tl) : UINT64_MAX;
			if (!stopping && !forcing && head.ticket > comp)
				async_retire_wait_work_ms(q, ASYNC_RETIRE_WAIT_MS);
			__atomic_store_n(&q->taker_sleeps, 0u, __ATOMIC_RELAXED);
			async_retire_unlock(q);
			continue;
		}
		if (stopping != 0) {
			enq = __atomic_load_n(&q->enqueued, __ATOMIC_ACQUIRE);
			q->cached_enqueued = enq;
			if (ret == enq)
				break;
			continue;
		}

		async_retire_lock(q);
		__atomic_store_n(&q->taker_sleeps, 1u, __ATOMIC_SEQ_CST);
		enq = __atomic_load_n(&q->enqueued, __ATOMIC_SEQ_CST);
		q->cached_enqueued = enq;
		if (ret == enq && __atomic_load_n(&q->stop, __ATOMIC_SEQ_CST) == 0)
			async_retire_wait_work(q);
		__atomic_store_n(&q->taker_sleeps, 0u, __ATOMIC_RELAXED);
		async_retire_unlock(q);
	}
}

#ifdef _WIN32
static DWORD WINAPI async_retire_thread_proc(LPVOID arg)
{
	async_retire_loop((struct async_retire *)arg);
	return 0;
}
#else
static void *async_retire_thread_proc(void *arg)
{
	async_retire_loop((struct async_retire *)arg);
	return NULL;
}
#endif
#endif /* !CTIL_ONE_THREAD */

static inline uint64_t async_retire_inline_completed(struct async_retire *q)
{
	uint64_t comp;
	if (!q->tl)
		return UINT64_MAX;
	comp = gpu_timeline_completed(q->tl);
	if (q->poll_fn) {
		uint64_t polled = q->poll_fn(q->ctx);
		q->poll_calls++;
		if (polled > 0u) {
			gpu_timeline_note_completed(q->tl, polled);
			comp = gpu_timeline_completed(q->tl);
		}
	}
	return comp;
}

ASYNC_RETIRE_FN int async_retire_start(struct async_retire *q, struct gpu_timeline *tl,
	async_retire_free_fn free_fn, async_retire_poll_fn poll_fn, void *ctx, uint32_t mode)
{
	if (!q)
		return -1;
	memset(q, 0, sizeof *q);
	q->tl = tl;
	q->free_fn = free_fn;
	q->poll_fn = poll_fn;
	q->ctx = ctx;
	gpu_defer_init(&q->inline_ring);
#ifdef CTIL_ONE_THREAD
	(void)mode;
	return 0;
#else
	if (!async_submit_mode_allows(mode))
		return 0;
#ifdef _WIN32
	InitializeCriticalSection(&q->lock);
	InitializeConditionVariable(&q->cv_work);
	InitializeConditionVariable(&q->cv_done);
	q->thread = CreateThread(NULL, 0, async_retire_thread_proc, q, 0, NULL);
	if (!q->thread) {
		DeleteCriticalSection(&q->lock);
		return -1;
	}
#else
	if (pthread_mutex_init(&q->lock, NULL) != 0)
		return -1;
	if (pthread_cond_init(&q->cv_work, NULL) != 0) {
		pthread_mutex_destroy(&q->lock);
		return -1;
	}
	if (pthread_cond_init(&q->cv_done, NULL) != 0) {
		pthread_cond_destroy(&q->cv_work);
		pthread_mutex_destroy(&q->lock);
		return -1;
	}
	if (pthread_create(&q->thread, NULL, async_retire_thread_proc, q) != 0) {
		pthread_cond_destroy(&q->cv_done);
		pthread_cond_destroy(&q->cv_work);
		pthread_mutex_destroy(&q->lock);
		return -1;
	}
#endif
	q->running = 1;
	return 0;
#endif
}

ASYNC_RETIRE_FN uint64_t async_retire_push(struct async_retire *q, uint64_t ticket, uint32_t kind,
	uint32_t flags, uint64_t u0, uint64_t u1, void *p0)
{
	struct gpu_defer_entry e;
#ifndef CTIL_ONE_THREAD
	uint64_t enq, seq;
#endif
	if (!q)
		return 0u;
	e.ticket = ticket;
	e.kind = kind;
	e.flags = flags;
	e.u0 = u0;
	e.u1 = u1;
	e.p0 = p0;

	if (!q->running) {
		uint64_t comp = q->tl ? gpu_timeline_completed(q->tl) : UINT64_MAX;
		if (q->inline_ring.count > 0u) {
			uint32_t n = gpu_defer_reclaim(&q->inline_ring, comp, q->free_fn, q->ctx);
			q->retired += (uint64_t)n;
		}
		if (q->inline_ring.count == 0u && (ticket == 0u || ticket <= comp)) {
			q->enqueued++;
			q->sync_fallbacks++;
			if (q->free_fn)
				q->free_fn(q->ctx, &e);
			q->retired++;
			return q->enqueued;
		}
		if (gpu_defer_push(&q->inline_ring, ticket, kind, flags, u0, u1, p0) != 0)
			return 0u;
		q->enqueued++;
		q->sync_fallbacks++;
		return q->enqueued;
	}
#ifdef CTIL_ONE_THREAD
	return q->enqueued;
#else
	enq = q->enqueued;
	if ((enq - q->cached_retired) >= ASYNC_RETIRE_CAP) {
		q->cached_retired = __atomic_load_n(&q->retired, __ATOMIC_ACQUIRE);
		if ((enq - q->cached_retired) >= ASYNC_RETIRE_CAP) {
			uint64_t comp = q->tl ? gpu_timeline_completed(q->tl) : UINT64_MAX;
			uint64_t head_ticket = q->ring[q->cached_retired & ASYNC_RETIRE_MASK].ticket;
			if (head_ticket > 0u && head_ticket > comp)
				return 0u;
			q->full_waits++;
			while ((enq - q->cached_retired) >= ASYNC_RETIRE_CAP) {
				comp = q->tl ? gpu_timeline_completed(q->tl) : UINT64_MAX;
				head_ticket = q->ring[q->cached_retired & ASYNC_RETIRE_MASK].ticket;
				if (head_ticket > 0u && head_ticket > comp)
					return 0u;
				async_retire_lock(q);
				async_retire_wake_work(q);
				(void)__atomic_fetch_add(&q->putter_sleeps, 1u, __ATOMIC_SEQ_CST);
				q->cached_retired = __atomic_load_n(&q->retired, __ATOMIC_SEQ_CST);
				if ((enq - q->cached_retired) >= ASYNC_RETIRE_CAP) {
					comp = q->tl ? gpu_timeline_completed(q->tl) : UINT64_MAX;
					head_ticket = q->ring[q->cached_retired & ASYNC_RETIRE_MASK].ticket;
					if (head_ticket == 0u || head_ticket <= comp)
						async_retire_wait_done(q);
				}
				(void)__atomic_fetch_sub(&q->putter_sleeps, 1u, __ATOMIC_RELAXED);
				async_retire_unlock(q);
				q->cached_retired = __atomic_load_n(&q->retired, __ATOMIC_ACQUIRE);
			}
		}
	}
	q->ring[enq & ASYNC_RETIRE_MASK] = e;
	seq = enq + 1u;
	__atomic_store_n(&q->enqueued, seq, __ATOMIC_SEQ_CST);
	if (__atomic_load_n(&q->taker_sleeps, __ATOMIC_SEQ_CST) != 0u) {
		async_retire_lock(q);
		async_retire_wake_work(q);
		async_retire_unlock(q);
	} else {
		q->wake_skips++;
	}
	return seq;
#endif
}

ASYNC_RETIRE_FN void async_retire_poke(struct async_retire *q)
{
	if (!q)
		return;
	if (!q->running) {
		if (q->inline_ring.count > 0u) {
			uint64_t comp = async_retire_inline_completed(q);
			uint32_t n = gpu_defer_reclaim(&q->inline_ring, comp, q->free_fn, q->ctx);
			q->retired += (uint64_t)n;
		}
		return;
	}
#ifndef CTIL_ONE_THREAD
	q->pokes++;
	__atomic_thread_fence(__ATOMIC_SEQ_CST);
	if (__atomic_load_n(&q->taker_sleeps, __ATOMIC_SEQ_CST) != 0u) {
		async_retire_lock(q);
		async_retire_wake_work(q);
		async_retire_unlock(q);
	} else {
		q->wake_skips++;
	}
#endif
}

ASYNC_RETIRE_FN uint64_t async_retire_retired(struct async_retire *q)
{
	if (!q)
		return 0u;
#ifdef CTIL_ONE_THREAD
	return q->retired;
#else
	if (!q->running)
		return q->retired;
	return __atomic_load_n(&q->retired, __ATOMIC_ACQUIRE);
#endif
}

ASYNC_RETIRE_FN void async_retire_drain(struct async_retire *q, int force_all)
{
#ifndef CTIL_ONE_THREAD
	uint64_t enq, ret, target;
#endif
	if (!q)
		return;
	if (!q->running) {
		if (force_all) {
			uint32_t n = gpu_defer_drain_all(&q->inline_ring, q->free_fn, q->ctx);
			q->retired += (uint64_t)n;
		} else if (q->inline_ring.count > 0u) {
			uint64_t comp = async_retire_inline_completed(q);
			uint32_t n = gpu_defer_reclaim(&q->inline_ring, comp, q->free_fn, q->ctx);
			q->retired += (uint64_t)n;
		}
		return;
	}
#ifndef CTIL_ONE_THREAD
	enq = q->enqueued;
	ret = __atomic_load_n(&q->retired, __ATOMIC_ACQUIRE);
	if (ret >= enq)
		return;
	if (force_all) {
		target = enq;
		async_retire_lock(q);
		__atomic_store_n(&q->force_drain, 1, __ATOMIC_SEQ_CST);
		async_retire_wake_work(q);
		async_retire_unlock(q);
	} else {
		uint64_t comp = q->tl ? gpu_timeline_completed(q->tl) : UINT64_MAX;
		target = ret;
		while (target < enq && q->ring[target & ASYNC_RETIRE_MASK].ticket <= comp)
			target++;
		if (target <= ret)
			return;
		async_retire_poke(q);
	}
	(void)__atomic_fetch_add(&q->drain_waits, 1u, __ATOMIC_RELAXED);
	while (__atomic_load_n(&q->retired, __ATOMIC_ACQUIRE) < target) {
		async_retire_lock(q);
		(void)__atomic_fetch_add(&q->putter_sleeps, 1u, __ATOMIC_SEQ_CST);
		if (__atomic_load_n(&q->retired, __ATOMIC_SEQ_CST) < target)
			async_retire_wait_done(q);
		(void)__atomic_fetch_sub(&q->putter_sleeps, 1u, __ATOMIC_RELAXED);
		async_retire_unlock(q);
	}
	if (force_all) {
		async_retire_lock(q);
		__atomic_store_n(&q->force_drain, 0, __ATOMIC_SEQ_CST);
		async_retire_unlock(q);
	}
#endif
}

ASYNC_RETIRE_FN void async_retire_stop(struct async_retire *q)
{
	if (!q)
		return;
	if (!q->running) {
		uint32_t n = gpu_defer_drain_all(&q->inline_ring, q->free_fn, q->ctx);
		q->retired += (uint64_t)n;
		gpu_defer_destroy(&q->inline_ring, NULL, NULL);
		return;
	}
#ifndef CTIL_ONE_THREAD
	async_retire_lock(q);
	__atomic_store_n(&q->stop, 1, __ATOMIC_SEQ_CST);
	async_retire_wake_work(q);
	async_retire_unlock(q);
#ifdef _WIN32
	WaitForSingleObject(q->thread, INFINITE);
	CloseHandle(q->thread);
	q->thread = NULL;
	DeleteCriticalSection(&q->lock);
#else
	pthread_join(q->thread, NULL);
	pthread_cond_destroy(&q->cv_done);
	pthread_cond_destroy(&q->cv_work);
	pthread_mutex_destroy(&q->lock);
#endif
	q->running = 0;
	gpu_defer_destroy(&q->inline_ring, NULL, NULL);
#endif
}

#endif /* CTIL_COMMON_ASYNC_RETIRE_H */
