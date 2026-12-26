/* async_pso.h - bounded off-thread cold shader/PSO compilation worker (pure C99).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Shared by tools/ctil/resolute/dx12/{dx12.c,present.c} and
 * tools/ctil/resolute/vulkan/{vulkan.c,present.c} to move cold shader/PSO
 * compilation (CreateGraphicsPipelineState, CreateComputePipelineState,
 * vkCreateGraphicsPipelines, vkCreateComputePipelines) off the draw thread
 * while keeping deterministic runs synchronous/ordered and providing a
 * transparent synchronous fallback if worker thread creation fails.
 */
#ifndef CTIL_COMMON_ASYNC_PSO_H
#define CTIL_COMMON_ASYNC_PSO_H

#include <stdint.h>
#include <string.h>

#ifdef CTIL_ONE_THREAD
/* Single-thread target (e.g. LV2 / bare-metal): inline synchronous compilation, zero OS threads. */
#elif defined(_WIN32)
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#else
#include <pthread.h>
#endif

#define ASYNC_PSO_CAP 32u
#define ASYNC_PSO_MASK (ASYNC_PSO_CAP - 1u)
#define ASYNC_PSO_MODE_DETERMINISTIC 32u
#define ASYNC_PSO_MODE_DISABLE       128u

#if defined(__GNUC__) || defined(__clang__)
#define ASYNC_PSO_FN static __attribute__((unused))
#else
#define ASYNC_PSO_FN static inline
#endif

typedef int (*async_pso_fn)(void *arg, uint64_t *out_handle);
typedef void (*async_pso_cleanup_fn)(void *arg);

struct async_pso_job {
	async_pso_fn fn;
	async_pso_cleanup_fn cleanup;
	void *arg;
	uint64_t *out_handle;
	int *out_err;
};

struct async_pso {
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
	struct async_pso_job ring[ASYNC_PSO_CAP];
	uint64_t enqueued;
	uint64_t completed;
	uint64_t worker_runs;
	uint64_t deterministic_runs;
	uint64_t sync_fallbacks;
	uint64_t drain_waits;
	uint64_t worker_tid;
	uint64_t last_handle;
	int running;
	int deterministic;
	int stop;
	int last_err;
};

static inline uint64_t async_pso_self_tid(void)
{
#ifdef CTIL_ONE_THREAD
	return 1u;
#elif defined(_WIN32)
	return (uint64_t)GetCurrentThreadId();
#else
	return (uint64_t)(uintptr_t)pthread_self();
#endif
}

#ifndef CTIL_ONE_THREAD
static inline void async_pso_lock(struct async_pso *q)
{
#ifdef _WIN32
	EnterCriticalSection(&q->lock);
#else
	pthread_mutex_lock(&q->lock);
#endif
}

static inline void async_pso_unlock(struct async_pso *q)
{
#ifdef _WIN32
	LeaveCriticalSection(&q->lock);
#else
	pthread_mutex_unlock(&q->lock);
#endif
}

static inline void async_pso_wait_work(struct async_pso *q)
{
#ifdef _WIN32
	SleepConditionVariableCS(&q->cv_work, &q->lock, INFINITE);
#else
	pthread_cond_wait(&q->cv_work, &q->lock);
#endif
}

static inline void async_pso_wait_done(struct async_pso *q)
{
#ifdef _WIN32
	SleepConditionVariableCS(&q->cv_done, &q->lock, INFINITE);
#else
	pthread_cond_wait(&q->cv_done, &q->lock);
#endif
}

static inline void async_pso_wake_work(struct async_pso *q)
{
#ifdef _WIN32
	WakeConditionVariable(&q->cv_work);
#else
	pthread_cond_signal(&q->cv_work);
#endif
}

static inline void async_pso_wake_done(struct async_pso *q)
{
#ifdef _WIN32
	WakeAllConditionVariable(&q->cv_done);
#else
	pthread_cond_broadcast(&q->cv_done);
#endif
}
#endif /* !CTIL_ONE_THREAD */

ASYNC_PSO_FN int async_pso_setting_deterministic(const char *async_pso_val, const char *det_val)
{
	if (async_pso_val &&
	    (strcmp(async_pso_val, "0") == 0 || strcmp(async_pso_val, "off") == 0 ||
	     strcmp(async_pso_val, "false") == 0))
		return 1;
	if (det_val &&
	    strcmp(det_val, "0") != 0 && strcmp(det_val, "off") != 0 &&
	    strcmp(det_val, "false") != 0)
		return 1;
	return 0;
}

ASYNC_PSO_FN int async_pso_mode_deterministic(uint32_t mode, const char *async_pso_val)
{
#ifdef CTIL_ONE_THREAD
	(void)mode;
	(void)async_pso_val;
	return 1;
#else
	return ((mode & (ASYNC_PSO_MODE_DETERMINISTIC | ASYNC_PSO_MODE_DISABLE)) != 0u ||
		async_pso_setting_deterministic(async_pso_val, NULL)) ? 1 : 0;
#endif
}

#ifndef CTIL_ONE_THREAD
static void async_pso_loop(struct async_pso *q)
{
	async_pso_lock(q);
	q->worker_tid = async_pso_self_tid();
	for (;;) {
		struct async_pso_job job;
		uint64_t handle = 0;
		int err = 0;
		while (!q->stop && q->completed == q->enqueued)
			async_pso_wait_work(q);
		if (q->stop && q->completed == q->enqueued)
			break;
		job = q->ring[q->completed & ASYNC_PSO_MASK];
		async_pso_unlock(q);

		if (job.fn)
			err = job.fn(job.arg, &handle);
		if (job.cleanup)
			job.cleanup(job.arg);

		async_pso_lock(q);
		if (job.out_handle)
			*job.out_handle = handle;
		if (job.out_err)
			*job.out_err = err;
		q->last_handle = handle;
		if (err != 0 && q->last_err == 0)
			q->last_err = err;
		q->completed++;
		q->worker_runs++;
		async_pso_wake_done(q);
	}
	async_pso_unlock(q);
}

#ifdef _WIN32
static DWORD WINAPI async_pso_thread_proc(LPVOID arg)
{
	async_pso_loop((struct async_pso *)arg);
	return 0;
}
#else
static void *async_pso_thread_proc(void *arg)
{
	async_pso_loop((struct async_pso *)arg);
	return NULL;
}
#endif
#endif /* !CTIL_ONE_THREAD */

ASYNC_PSO_FN int async_pso_start(struct async_pso *q, int deterministic)
{
	if (!q)
		return -1;
	memset(q, 0, sizeof *q);
#ifdef CTIL_ONE_THREAD
	q->deterministic = deterministic ? 1 : 0;
	return 0;
#else
	q->deterministic = deterministic ? 1 : 0;
	if (q->deterministic)
		return 0;
#ifdef _WIN32
	InitializeCriticalSection(&q->lock);
	InitializeConditionVariable(&q->cv_work);
	InitializeConditionVariable(&q->cv_done);
	q->thread = CreateThread(NULL, 0, async_pso_thread_proc, q, 0, NULL);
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
	if (pthread_create(&q->thread, NULL, async_pso_thread_proc, q) != 0) {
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

static uint64_t async_pso_run_sync(struct async_pso *q, const struct async_pso_job *job, int is_det)
{
	uint64_t handle = 0;
	int err = job->fn ? job->fn(job->arg, &handle) : 0;
	if (job->cleanup)
		job->cleanup(job->arg);
	if (job->out_handle)
		*job->out_handle = handle;
	if (job->out_err)
		*job->out_err = err;
	q->last_handle = handle;
	if (err != 0 && q->last_err == 0)
		q->last_err = err;
	q->enqueued++;
	q->completed++;
	if (is_det)
		q->deterministic_runs++;
	else
		q->sync_fallbacks++;
	return q->enqueued;
}

ASYNC_PSO_FN uint64_t async_pso_enqueue(struct async_pso *q, const struct async_pso_job *job)
{
#ifndef CTIL_ONE_THREAD
	uint64_t seq;
#endif
	if (!q || !job)
		return 0;
	if (!q->running)
		return async_pso_run_sync(q, job, q->deterministic);
#ifdef CTIL_ONE_THREAD
	return async_pso_run_sync(q, job, q->deterministic);
#else
	async_pso_lock(q);
	if (q->deterministic) {
		uint64_t handle = 0;
		int err;
		while (q->completed < q->enqueued) {
			q->drain_waits++;
			async_pso_wait_done(q);
		}
		async_pso_unlock(q);
		err = job->fn ? job->fn(job->arg, &handle) : 0;
		if (job->cleanup)
			job->cleanup(job->arg);
		async_pso_lock(q);
		if (job->out_handle)
			*job->out_handle = handle;
		if (job->out_err)
			*job->out_err = err;
		q->last_handle = handle;
		if (err != 0 && q->last_err == 0)
			q->last_err = err;
		q->enqueued++;
		q->completed++;
		q->deterministic_runs++;
		seq = q->enqueued;
		async_pso_unlock(q);
		return seq;
	}
	while ((q->enqueued - q->completed) >= ASYNC_PSO_CAP)
		async_pso_wait_done(q);
	q->ring[q->enqueued & ASYNC_PSO_MASK] = *job;
	q->enqueued++;
	seq = q->enqueued;
	async_pso_wake_work(q);
	async_pso_unlock(q);
	return seq;
#endif
}

ASYNC_PSO_FN int async_pso_err(struct async_pso *q)
{
	if (!q)
		return -1;
#ifdef CTIL_ONE_THREAD
	return q->last_err;
#else
	int err;
	if (!q->running)
		return q->last_err;
	async_pso_lock(q);
	err = q->last_err;
	async_pso_unlock(q);
	return err;
#endif
}

ASYNC_PSO_FN uint64_t async_pso_completed(struct async_pso *q)
{
	if (!q)
		return 0;
#ifdef CTIL_ONE_THREAD
	return q->completed;
#else
	uint64_t completed;
	if (!q->running)
		return q->completed;
	async_pso_lock(q);
	completed = q->completed;
	async_pso_unlock(q);
	return completed;
#endif
}

ASYNC_PSO_FN int async_pso_poll_seq(struct async_pso *q, uint64_t seq)
{
	if (!q || seq == 0)
		return 1;
	return async_pso_completed(q) >= seq ? 1 : 0;
}

ASYNC_PSO_FN int async_pso_idle(struct async_pso *q)
{
	if (!q)
		return 1;
#ifdef CTIL_ONE_THREAD
	return 1;
#else
	int idle;
	if (!q->running)
		return 1;
	async_pso_lock(q);
	idle = (q->completed >= q->enqueued) ? 1 : 0;
	async_pso_unlock(q);
	return idle;
#endif
}

ASYNC_PSO_FN int async_pso_can_offload(const struct async_pso *q)
{
#ifdef CTIL_ONE_THREAD
	(void)q;
	return 0;
#else
	return (q && q->running && !q->deterministic) ? 1 : 0;
#endif
}

ASYNC_PSO_FN int async_pso_wait_seq(struct async_pso *q, uint64_t seq)
{
	if (!q)
		return -1;
	if (seq == 0)
		return async_pso_err(q);
#ifdef CTIL_ONE_THREAD
	return q->last_err;
#else
	int err;
	if (!q->running)
		return q->last_err;
	async_pso_lock(q);
	if (q->completed < seq) {
		q->drain_waits++;
		while (q->completed < seq)
			async_pso_wait_done(q);
	}
	err = q->last_err;
	async_pso_unlock(q);
	return err;
#endif
}

ASYNC_PSO_FN int async_pso_drain(struct async_pso *q)
{
	if (!q)
		return -1;
#ifdef CTIL_ONE_THREAD
	return q->last_err;
#else
	int err;
	if (!q->running)
		return q->last_err;
	async_pso_lock(q);
	if (q->completed < q->enqueued) {
		q->drain_waits++;
		while (q->completed < q->enqueued)
			async_pso_wait_done(q);
	}
	err = q->last_err;
	async_pso_unlock(q);
	return err;
#endif
}

ASYNC_PSO_FN void async_pso_set_deterministic(struct async_pso *q, int deterministic)
{
	int det = deterministic ? 1 : 0;
	if (!q)
		return;
#ifdef CTIL_ONE_THREAD
	q->deterministic = det;
	return;
#else
	if (!q->running) {
		q->deterministic = det;
		return;
	}
	async_pso_lock(q);
	if (det && q->completed < q->enqueued) {
		q->drain_waits++;
		while (q->completed < q->enqueued)
			async_pso_wait_done(q);
	}
	q->deterministic = det;
	async_pso_unlock(q);
#endif
}

ASYNC_PSO_FN int async_pso_compile(struct async_pso *q, async_pso_fn fn, void *arg, uint64_t *out_handle)
{
	struct async_pso_job job;
	uint64_t handle = 0;
	int err = 0;
	uint64_t seq;
	if (!fn)
		return -1;
	if (!q)
		return fn(arg, out_handle);
	memset(&job, 0, sizeof job);
	job.fn = fn;
	job.arg = arg;
	job.out_handle = &handle;
	job.out_err = &err;
	seq = async_pso_enqueue(q, &job);
	if (seq == 0)
		return -1;
	(void)async_pso_wait_seq(q, seq);
	if (out_handle)
		*out_handle = handle;
	return err;
}

ASYNC_PSO_FN void async_pso_stop(struct async_pso *q)
{
#ifdef CTIL_ONE_THREAD
	(void)q;
	return;
#else
	if (!q || !q->running)
		return;
	async_pso_lock(q);
	q->stop = 1;
	async_pso_wake_work(q);
	async_pso_unlock(q);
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

#endif /* CTIL_COMMON_ASYNC_PSO_H */
