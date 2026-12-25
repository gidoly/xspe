/* async_submit.h - bounded SPSC off-thread GPU submission worker (pure C99).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Shared by tools/ctil/resolute/dx12/present.c and tools/ctil/resolute/vulkan/present.c
 * to move queue submission (ExecuteCommandLists/Signal/Present, vkQueueSubmit) off the
 * guest CPU thread while preserving strict FIFO command order and deterministic drain
 * barriers for fence waits, readbacks, resizes, and teardown.
 */
#ifndef CTIL_COMMON_ASYNC_SUBMIT_H
#define CTIL_COMMON_ASYNC_SUBMIT_H

#include <stdint.h>
#include <string.h>

#ifdef _WIN32
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#else
#include <pthread.h>
#endif

#define ASYNC_SUBMIT_CAP 8u
#define ASYNC_SUBMIT_MASK (ASYNC_SUBMIT_CAP - 1u)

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
#ifdef _WIN32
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
	struct async_submit_job ring[ASYNC_SUBMIT_CAP];
	uint64_t enqueued;
	uint64_t completed;
	uint64_t worker_runs;
	uint64_t sync_fallbacks;
	uint64_t drain_waits;
	uint64_t worker_tid;
	async_submit_fn fn;
	void *ctx;
	int running;
	int stop;
	int last_err;
};

static inline uint64_t async_submit_self_tid(void)
{
#ifdef _WIN32
	return (uint64_t)GetCurrentThreadId();
#else
	return (uint64_t)(uintptr_t)pthread_self();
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
	async_submit_lock(q);
	q->worker_tid = async_submit_self_tid();
	for (;;) {
		struct async_submit_job job;
		int err;
		while (!q->stop && q->completed == q->enqueued)
			async_submit_wait_work(q);
		if (q->stop && q->completed == q->enqueued)
			break;
		job = q->ring[q->completed & ASYNC_SUBMIT_MASK];
		async_submit_unlock(q);

		err = q->fn ? q->fn(q->ctx, &job) : 0;

		async_submit_lock(q);
		if (err != 0 && q->last_err == 0)
			q->last_err = err;
		q->completed++;
		q->worker_runs++;
		async_submit_wake_done(q);
	}
	async_submit_unlock(q);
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

ASYNC_SUBMIT_FN int async_submit_start(struct async_submit *q, async_submit_fn fn, void *ctx)
{
	memset(q, 0, sizeof *q);
	q->fn = fn;
	q->ctx = ctx;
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
}

ASYNC_SUBMIT_FN uint64_t async_submit_push(struct async_submit *q, const struct async_submit_job *job)
{
	uint64_t seq;
	if (!q->running) {
		int err = q->fn ? q->fn(q->ctx, job) : 0;
		if (err != 0 && q->last_err == 0)
			q->last_err = err;
		q->enqueued++;
		q->completed++;
		q->sync_fallbacks++;
		return q->enqueued;
	}
	async_submit_lock(q);
	while ((q->enqueued - q->completed) >= ASYNC_SUBMIT_CAP)
		async_submit_wait_done(q);
	q->ring[q->enqueued & ASYNC_SUBMIT_MASK] = *job;
	q->enqueued++;
	seq = q->enqueued;
	async_submit_wake_work(q);
	async_submit_unlock(q);
	return seq;
}

ASYNC_SUBMIT_FN int async_submit_err(struct async_submit *q)
{
	int err;
	if (!q->running)
		return q->last_err;
	async_submit_lock(q);
	err = q->last_err;
	async_submit_unlock(q);
	return err;
}

ASYNC_SUBMIT_FN uint64_t async_submit_completed(struct async_submit *q)
{
	uint64_t completed;
	if (!q->running)
		return q->completed;
	async_submit_lock(q);
	completed = q->completed;
	async_submit_unlock(q);
	return completed;
}

ASYNC_SUBMIT_FN int async_submit_wait_seq(struct async_submit *q, uint64_t seq)
{
	int err;
	if (seq == 0)
		return async_submit_err(q);
	if (!q->running)
		return q->last_err;
	async_submit_lock(q);
	if (q->completed < seq) {
		q->drain_waits++;
		while (q->completed < seq)
			async_submit_wait_done(q);
	}
	err = q->last_err;
	async_submit_unlock(q);
	return err;
}

ASYNC_SUBMIT_FN int async_submit_drain(struct async_submit *q)
{
	int err;
	if (!q->running)
		return q->last_err;
	async_submit_lock(q);
	if (q->completed < q->enqueued) {
		q->drain_waits++;
		while (q->completed < q->enqueued)
			async_submit_wait_done(q);
	}
	err = q->last_err;
	async_submit_unlock(q);
	return err;
}

ASYNC_SUBMIT_FN void async_submit_stop(struct async_submit *q)
{
	if (!q->running)
		return;
	async_submit_lock(q);
	q->stop = 1;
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
}

#endif /* CTIL_COMMON_ASYNC_SUBMIT_H */
