/* async_submit.h - lock-free bounded SPSC off-thread GPU submission worker (pure C99).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Shared by tools/ctil/resolute/dx12/present.c, tools/ctil/resolute/vulkan/present.c,
 * and tools/ctil/resolute/metal/present.m to move queue submission
 * (ExecuteCommandLists/Signal/Present, vkQueueSubmit, MTL4CommandQueue commit/present)
 * off the guest/GPU thread while preserving strict FIFO command order and deterministic
 * drain barriers for fence waits, readbacks, resizes, and teardown.
 *
 * Design: cache-line-separated lock-free SPSC ring (64 slots) using GCC/Clang __atomic_*
 * built-ins (strict C99, no <stdatomic.h>), consumer cached-head batch draining, and a
 * SEQ_CST sleep-flag handshake so mutexes/CVs are touched only when a side parks.
 */
#ifndef CTIL_COMMON_ASYNC_SUBMIT_H
#define CTIL_COMMON_ASYNC_SUBMIT_H

#include <stdint.h>
#include <string.h>

#ifdef CTIL_ONE_THREAD
/* Single-thread target (e.g. LV2 / bare-metal): inline synchronous execution, zero OS threads. */
#elif defined(_WIN32)
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#else
#include <pthread.h>
#endif

#define ASYNC_SUBMIT_CAP 64u
#define ASYNC_SUBMIT_MASK (ASYNC_SUBMIT_CAP - 1u)
#define ASYNC_SUBMIT_SPIN_ITERS 64u
#define ASYNC_SUBMIT_MODE_DETERMINISTIC 32u
#define ASYNC_SUBMIT_MODE_DISABLE       64u

#if defined(__GNUC__) || defined(__clang__)
#define ASYNC_SUBMIT_FN static __attribute__((unused))
#else
#define ASYNC_SUBMIT_FN static
#endif

struct async_submit_job {
	uint64_t u[6];
	void *p[2];
};

typedef int (*async_submit_fn)(void *ctx, const struct async_submit_job *job);

struct async_submit {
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
	async_submit_fn fn;
	void *ctx;
	int running;
	int stop;
	uint64_t worker_tid;

	/* Producer-owned cache line */
	uint8_t pad_prod[64];
	uint64_t enqueued;
	uint64_t cached_completed;
	uint32_t putter_sleeps;
	uint64_t wake_skips;
	uint64_t full_waits;
	uint64_t drain_waits;
	uint64_t sync_fallbacks;

	/* Consumer-owned cache line */
	uint8_t pad_cons[64];
	uint64_t completed;
	uint64_t cached_enqueued;
	uint32_t taker_sleeps;
	uint64_t worker_runs;
	uint64_t worker_batches;
	int last_err;

	/* SPSC ring buffer */
	uint8_t pad_ring[64];
	struct async_submit_job ring[ASYNC_SUBMIT_CAP];
};

static inline uint64_t async_submit_self_tid(void)
{
#ifdef CTIL_ONE_THREAD
	return 1u;
#elif defined(_WIN32)
	return (uint64_t)GetCurrentThreadId();
#else
	return (uint64_t)(uintptr_t)pthread_self();
#endif
}

ASYNC_SUBMIT_FN int async_submit_mode_allows(uint32_t mode)
{
#ifdef CTIL_ONE_THREAD
	(void)mode;
	return 0;
#else
	return (mode & (ASYNC_SUBMIT_MODE_DETERMINISTIC | ASYNC_SUBMIT_MODE_DISABLE)) == 0u ? 1 : 0;
#endif
}

#ifndef CTIL_ONE_THREAD
static inline void async_submit_cpu_relax(void)
{
#if defined(__x86_64__) || defined(_M_X64) || defined(__i386__) || defined(_M_IX86)
	__asm__ __volatile__("pause");
#elif defined(__aarch64__) || defined(_M_ARM64)
	__asm__ __volatile__("yield");
#else
	__asm__ __volatile__("" ::: "memory");
#endif
}

static inline void async_submit_lock(struct async_submit *q)
{
#ifdef _WIN32
	EnterCriticalSection(&q->lock);
#else
	pthread_mutex_lock(&q->lock);
#endif
}

static inline void async_submit_unlock(struct async_submit *q)
{
#ifdef _WIN32
	LeaveCriticalSection(&q->lock);
#else
	pthread_mutex_unlock(&q->lock);
#endif
}

static inline void async_submit_wait_work(struct async_submit *q)
{
#ifdef _WIN32
	SleepConditionVariableCS(&q->cv_work, &q->lock, INFINITE);
#else
	pthread_cond_wait(&q->cv_work, &q->lock);
#endif
}

static inline void async_submit_wait_done(struct async_submit *q)
{
#ifdef _WIN32
	SleepConditionVariableCS(&q->cv_done, &q->lock, INFINITE);
#else
	pthread_cond_wait(&q->cv_done, &q->lock);
#endif
}

static inline void async_submit_wake_work(struct async_submit *q)
{
#ifdef _WIN32
	WakeConditionVariable(&q->cv_work);
#else
	pthread_cond_signal(&q->cv_work);
#endif
}

static inline void async_submit_wake_done(struct async_submit *q)
{
#ifdef _WIN32
	WakeAllConditionVariable(&q->cv_done);
#else
	pthread_cond_broadcast(&q->cv_done);
#endif
}

static void async_submit_loop(struct async_submit *q)
{
	__atomic_store_n(&q->worker_tid, async_submit_self_tid(), __ATOMIC_RELEASE);
	for (;;) {
		uint64_t comp = q->completed;
		uint64_t enq = q->cached_enqueued;
		if (comp == enq) {
			enq = __atomic_load_n(&q->enqueued, __ATOMIC_ACQUIRE);
			q->cached_enqueued = enq;
		}
		if (comp < enq) {
			q->worker_batches++;
			do {
				struct async_submit_job job = q->ring[comp & ASYNC_SUBMIT_MASK];
				int err = q->fn ? q->fn(q->ctx, &job) : 0;
				if (err != 0 && __atomic_load_n(&q->last_err, __ATOMIC_RELAXED) == 0)
					__atomic_store_n(&q->last_err, err, __ATOMIC_RELEASE);
				comp++;
				q->worker_runs++;
				__atomic_store_n(&q->completed, comp, __ATOMIC_RELEASE);
				if (__atomic_load_n(&q->putter_sleeps, __ATOMIC_RELAXED) != 0u) {
					async_submit_lock(q);
					async_submit_wake_done(q);
					async_submit_unlock(q);
				}
				if (comp == enq) {
					enq = __atomic_load_n(&q->enqueued, __ATOMIC_ACQUIRE);
					q->cached_enqueued = enq;
				}
			} while (comp < enq);
			/* SEQ_CST fence at batch end so a waiting producer never misses the final completed */
			__atomic_thread_fence(__ATOMIC_SEQ_CST);
			if (__atomic_load_n(&q->putter_sleeps, __ATOMIC_SEQ_CST) != 0u) {
				async_submit_lock(q);
				async_submit_wake_done(q);
				async_submit_unlock(q);
			}
			continue;
		}
		if (__atomic_load_n(&q->stop, __ATOMIC_ACQUIRE) != 0)
			break;

		/* Short bounded spin before parking to absorb bursty submits without syscalls */
		{
			uint32_t spins = 0u;
			while (spins < ASYNC_SUBMIT_SPIN_ITERS) {
				async_submit_cpu_relax();
				enq = __atomic_load_n(&q->enqueued, __ATOMIC_ACQUIRE);
				if (enq > comp || __atomic_load_n(&q->stop, __ATOMIC_ACQUIRE) != 0) {
					q->cached_enqueued = enq;
					break;
				}
				spins++;
			}
			if (q->cached_enqueued > comp)
				continue;
			if (__atomic_load_n(&q->stop, __ATOMIC_ACQUIRE) != 0)
				break;
		}

		async_submit_lock(q);
		__atomic_store_n(&q->taker_sleeps, 1u, __ATOMIC_SEQ_CST);
		enq = __atomic_load_n(&q->enqueued, __ATOMIC_SEQ_CST);
		q->cached_enqueued = enq;
		if (comp == enq && __atomic_load_n(&q->stop, __ATOMIC_SEQ_CST) == 0)
			async_submit_wait_work(q);
		__atomic_store_n(&q->taker_sleeps, 0u, __ATOMIC_RELAXED);
		async_submit_unlock(q);
	}
}

#ifdef _WIN32
static DWORD WINAPI async_submit_thread_proc(LPVOID arg)
{
	async_submit_loop((struct async_submit *)arg);
	return 0;
}
#else
static void *async_submit_thread_proc(void *arg)
{
	async_submit_loop((struct async_submit *)arg);
	return NULL;
}
#endif
#endif /* !CTIL_ONE_THREAD */

ASYNC_SUBMIT_FN int async_submit_start_ex(struct async_submit *q, async_submit_fn fn, void *ctx, int allow_async)
{
	memset(q, 0, sizeof *q);
	q->fn = fn;
	q->ctx = ctx;
#ifdef CTIL_ONE_THREAD
	(void)allow_async;
	return 0;
#else
	if (!allow_async)
		return 0;
#ifdef _WIN32
	InitializeCriticalSection(&q->lock);
	InitializeConditionVariable(&q->cv_work);
	InitializeConditionVariable(&q->cv_done);
	q->thread = CreateThread(NULL, 0, async_submit_thread_proc, q, 0, NULL);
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
	if (pthread_create(&q->thread, NULL, async_submit_thread_proc, q) != 0) {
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

ASYNC_SUBMIT_FN int async_submit_start(struct async_submit *q, async_submit_fn fn, void *ctx)
{
	return async_submit_start_ex(q, fn, ctx, 1);
}

ASYNC_SUBMIT_FN uint64_t async_submit_push(struct async_submit *q, const struct async_submit_job *job)
{
#ifndef CTIL_ONE_THREAD
	uint64_t enq, seq;
#endif
	if (!q->running) {
		int err = q->fn ? q->fn(q->ctx, job) : 0;
		if (err != 0 && q->last_err == 0)
			q->last_err = err;
		q->enqueued++;
		q->completed++;
		q->sync_fallbacks++;
		return q->enqueued;
	}
#ifdef CTIL_ONE_THREAD
	return q->enqueued;
#else
	enq = q->enqueued;
	if ((enq - q->cached_completed) >= ASYNC_SUBMIT_CAP) {
		q->cached_completed = __atomic_load_n(&q->completed, __ATOMIC_ACQUIRE);
		if ((enq - q->cached_completed) >= ASYNC_SUBMIT_CAP) {
			uint32_t spins = 0u;
			q->full_waits++;
			while ((enq - q->cached_completed) >= ASYNC_SUBMIT_CAP) {
				if (spins < ASYNC_SUBMIT_SPIN_ITERS) {
					async_submit_cpu_relax();
					spins++;
					q->cached_completed = __atomic_load_n(&q->completed, __ATOMIC_ACQUIRE);
					continue;
				}
				async_submit_lock(q);
				__atomic_store_n(&q->putter_sleeps, 1u, __ATOMIC_SEQ_CST);
				q->cached_completed = __atomic_load_n(&q->completed, __ATOMIC_SEQ_CST);
				if ((enq - q->cached_completed) >= ASYNC_SUBMIT_CAP)
					async_submit_wait_done(q);
				__atomic_store_n(&q->putter_sleeps, 0u, __ATOMIC_RELAXED);
				async_submit_unlock(q);
				q->cached_completed = __atomic_load_n(&q->completed, __ATOMIC_ACQUIRE);
				spins = 0u;
			}
		}
	}
	q->ring[enq & ASYNC_SUBMIT_MASK] = *job;
	seq = enq + 1u;
	__atomic_store_n(&q->enqueued, seq, __ATOMIC_SEQ_CST);
	if (__atomic_load_n(&q->taker_sleeps, __ATOMIC_SEQ_CST) != 0u) {
		async_submit_lock(q);
		async_submit_wake_work(q);
		async_submit_unlock(q);
	} else {
		q->wake_skips++;
	}
	return seq;
#endif
}

ASYNC_SUBMIT_FN int async_submit_err(struct async_submit *q)
{
#ifdef CTIL_ONE_THREAD
	return q->last_err;
#else
	if (!q->running)
		return q->last_err;
	return __atomic_load_n(&q->last_err, __ATOMIC_ACQUIRE);
#endif
}

ASYNC_SUBMIT_FN uint64_t async_submit_completed(struct async_submit *q)
{
#ifdef CTIL_ONE_THREAD
	return q->completed;
#else
	if (!q->running)
		return q->completed;
	return __atomic_load_n(&q->completed, __ATOMIC_ACQUIRE);
#endif
}

ASYNC_SUBMIT_FN int async_submit_wait_seq(struct async_submit *q, uint64_t seq)
{
#ifdef CTIL_ONE_THREAD
	(void)seq;
	return q->last_err;
#else
	uint32_t spins = 0u;
	if (seq == 0)
		return async_submit_err(q);
	if (!q->running)
		return q->last_err;
	if (__atomic_load_n(&q->completed, __ATOMIC_ACQUIRE) >= seq)
		return __atomic_load_n(&q->last_err, __ATOMIC_ACQUIRE);
	q->drain_waits++;
	while (__atomic_load_n(&q->completed, __ATOMIC_ACQUIRE) < seq) {
		if (spins < ASYNC_SUBMIT_SPIN_ITERS) {
			async_submit_cpu_relax();
			spins++;
			continue;
		}
		async_submit_lock(q);
		__atomic_store_n(&q->putter_sleeps, 1u, __ATOMIC_SEQ_CST);
		if (__atomic_load_n(&q->completed, __ATOMIC_SEQ_CST) < seq)
			async_submit_wait_done(q);
		__atomic_store_n(&q->putter_sleeps, 0u, __ATOMIC_RELAXED);
		async_submit_unlock(q);
		spins = 0u;
	}
	return __atomic_load_n(&q->last_err, __ATOMIC_ACQUIRE);
#endif
}

ASYNC_SUBMIT_FN int async_submit_drain(struct async_submit *q)
{
#ifdef CTIL_ONE_THREAD
	return q->last_err;
#else
	if (!q->running)
		return q->last_err;
	return async_submit_wait_seq(q, q->enqueued);
#endif
}

ASYNC_SUBMIT_FN void async_submit_stop(struct async_submit *q)
{
#ifdef CTIL_ONE_THREAD
	(void)q;
	return;
#else
	if (!q->running)
		return;
	async_submit_lock(q);
	__atomic_store_n(&q->stop, 1, __ATOMIC_SEQ_CST);
	async_submit_wake_work(q);
	async_submit_unlock(q);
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
#endif
}

#endif /* CTIL_COMMON_ASYNC_SUBMIT_H */
