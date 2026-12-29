/* async_pso.h - host-neutral multi-threaded async shader/PSO compilation pool (pure C99).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Shared by tools/ctil/resolute/vulkan/{vulkan.c,present.c},
 * tools/ctil/resolute/dx12/{dx12.c,present.c}, and
 * tools/ctil/resolute/metal/{metal.m,present.m} to compile cold graphics and
 * compute PSOs off the draw thread across a priority-tiered worker pool while
 * keeping deterministic runs synchronous/ordered and providing a transparent
 * synchronous fallback on CTIL_ONE_THREAD or when worker startup fails.
 */
#ifndef CTIL_COMMON_ASYNC_PSO_H
#define CTIL_COMMON_ASYNC_PSO_H

#include <stdint.h>
#include <stdlib.h>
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
#include <sys/resource.h>
#include <unistd.h>
#ifdef __APPLE__
#include <pthread/qos.h>
#endif
#endif

#define ASYNC_PSO_CAP         32u
#define ASYNC_PSO_MASK        (ASYNC_PSO_CAP - 1u)
#define ASYNC_PSO_SLOTS       64u
#define ASYNC_PSO_MAX_WORKERS 12u
#define ASYNC_PSO_MODE_DETERMINISTIC 32u
#define ASYNC_PSO_MODE_DISABLE       128u

#if defined(__GNUC__) || defined(__clang__)
#define ASYNC_PSO_FN static __attribute__((unused))
#else
#define ASYNC_PSO_FN static inline
#endif

enum async_pso_slot_state {
	ASYNC_PSO_SLOT_FREE = 0,
	ASYNC_PSO_SLOT_QUEUED = 1,
	ASYNC_PSO_SLOT_MAKING = 2,
	ASYNC_PSO_SLOT_DONE = 3
};

enum async_pso_poll_status {
	ASYNC_PSO_MISS = 0,
	ASYNC_PSO_PENDING = 1,
	ASYNC_PSO_READY = 2
};

typedef int (*async_pso_fn)(void *arg, uint64_t *out_handle);
typedef void (*async_pso_cleanup_fn)(void *arg);
typedef void (*async_pso_drop_fn)(void *ctx, uint64_t handle);

struct async_pso_job {
	async_pso_fn fn;
	async_pso_cleanup_fn cleanup;
	void *arg;
	uint64_t *out_handle;
	int *out_err;
};

struct async_pso_slot {
	uint64_t key;
	async_pso_fn fn;
	async_pso_cleanup_fn cleanup;
	async_pso_drop_fn drop_handle;
	void *drop_ctx;
	void *arg;
	uint64_t handle;
	int err;
	uint8_t state;
};

struct async_pso;

struct async_pso_worker_ctx {
	struct async_pso *q;
	uint32_t index;
	int low_prio;
};

struct async_pso {
#ifdef CTIL_ONE_THREAD
	int unused_lock;
#elif defined(_WIN32)
	CRITICAL_SECTION lock;
	CONDITION_VARIABLE cv_work;
	CONDITION_VARIABLE cv_done;
	HANDLE threads[ASYNC_PSO_MAX_WORKERS];
#else
	pthread_mutex_t lock;
	pthread_cond_t cv_work;
	pthread_cond_t cv_done;
	pthread_t threads[ASYNC_PSO_MAX_WORKERS];
#endif
	struct async_pso_worker_ctx worker_ctx[ASYNC_PSO_MAX_WORKERS];
	struct async_pso_job ring[ASYNC_PSO_CAP];
	struct async_pso_slot slots[ASYNC_PSO_SLOTS];
	uint64_t enqueued;
	uint64_t completed;
	uint64_t worker_runs;
	uint64_t deterministic_runs;
	uint64_t sync_fallbacks;
	uint64_t drain_waits;
	uint64_t worker_tid;
	uint64_t last_handle;
	uint32_t worker_count;
	uint32_t low_prio_workers;
	uint32_t slots_queued;
	uint32_t slots_making;
	uint32_t slots_done;
	uint32_t slot_scan;
	int fifo_busy;
	int held;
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

ASYNC_PSO_FN int async_pso_cpu_count(void)
{
#ifdef CTIL_ONE_THREAD
	return 1;
#elif defined(_WIN32)
	SYSTEM_INFO si;
	GetSystemInfo(&si);
	return si.dwNumberOfProcessors > 0u ? (int)si.dwNumberOfProcessors : 2;
#else
	long n = sysconf(_SC_NPROCESSORS_ONLN);
	return n > 0 ? (int)n : 2;
#endif
}

ASYNC_PSO_FN int async_pso_default_workers(int setting, int cpus)
{
	int n;
	if (setting > 0) {
		n = setting;
	} else {
		n = cpus - 2;
		if (n < 2)
			n = 2;
		if (n > (int)ASYNC_PSO_MAX_WORKERS)
			n = (int)ASYNC_PSO_MAX_WORKERS;
	}
	if (n < 1)
		n = 1;
	if (n > (int)ASYNC_PSO_MAX_WORKERS)
		n = (int)ASYNC_PSO_MAX_WORKERS;
	return n;
}

ASYNC_PSO_FN int async_pso_low_workers(int workers)
{
	return workers > 2 ? workers - 2 : 0;
}

ASYNC_PSO_FN int async_pso_parse_threads(const char *val)
{
	char *end = NULL;
	long n;
	if (!val || !val[0])
		return 0;
	n = strtol(val, &end, 10);
	if (end == val || n <= 0)
		return 0;
	if (n > (long)ASYNC_PSO_MAX_WORKERS)
		n = (long)ASYNC_PSO_MAX_WORKERS;
	return (int)n;
}

#ifndef CTIL_ONE_THREAD
static inline void async_pso_set_low_priority(void)
{
#ifdef _WIN32
	(void)SetThreadPriority(GetCurrentThread(), THREAD_PRIORITY_BELOW_NORMAL);
#elif defined(__APPLE__)
	(void)pthread_set_qos_class_self_np(QOS_CLASS_UTILITY, 0);
#else
	(void)setpriority(PRIO_PROCESS, 0, 10);
#endif
}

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

static inline void async_pso_wake_work_all(struct async_pso *q)
{
#ifdef _WIN32
	WakeAllConditionVariable(&q->cv_work);
#else
	pthread_cond_broadcast(&q->cv_work);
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
static void async_pso_loop(struct async_pso_worker_ctx *w)
{
	struct async_pso *q = w->q;
	if (w->low_prio)
		async_pso_set_low_priority();

	async_pso_lock(q);
	if (w->index == 0u || q->worker_tid == 0u)
		q->worker_tid = async_pso_self_tid();

	for (;;) {
		/* 1. Strictly ordered FIFO ring (async_pso_enqueue / async_pso_compile / pso_save). */
		if (!q->held && !q->fifo_busy && q->completed < q->enqueued) {
			struct async_pso_job job = q->ring[q->completed & ASYNC_PSO_MASK];
			uint64_t handle = 0;
			int err = 0;
			q->fifo_busy = 1;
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
			q->fifo_busy = 0;
			async_pso_wake_done(q);
			if (q->completed < q->enqueued)
				async_pso_wake_work(q);
			else if (q->stop)
				async_pso_wake_work_all(q);
			continue;
		}

		/* 2. Parallel keyed PSO compile slots (non-blocking draw-thread path). */
		if (!q->held && q->slots_queued > 0u) {
			uint32_t i, slot_idx = ASYNC_PSO_SLOTS;
			for (i = 0u; i < ASYNC_PSO_SLOTS; i++) {
				uint32_t idx = (q->slot_scan + i) % ASYNC_PSO_SLOTS;
				if (q->slots[idx].state == ASYNC_PSO_SLOT_QUEUED) {
					slot_idx = idx;
					q->slot_scan = (idx + 1u) % ASYNC_PSO_SLOTS;
					break;
				}
			}
			if (slot_idx < ASYNC_PSO_SLOTS) {
				struct async_pso_slot *s = &q->slots[slot_idx];
				async_pso_fn fn = s->fn;
				async_pso_cleanup_fn cleanup = s->cleanup;
				void *arg = s->arg;
				uint64_t handle = 0;
				int err = 0;
				s->state = ASYNC_PSO_SLOT_MAKING;
				s->fn = NULL;
				s->cleanup = NULL;
				s->arg = NULL;
				q->slots_queued--;
				q->slots_making++;
				async_pso_unlock(q);

				if (fn)
					err = fn(arg, &handle);
				if (cleanup)
					cleanup(arg);

				async_pso_lock(q);
				s->handle = handle;
				s->err = err;
				s->state = ASYNC_PSO_SLOT_DONE;
				q->slots_making--;
				q->slots_done++;
				q->worker_runs++;
				async_pso_wake_done(q);
				if (q->stop && q->slots_queued == 0u)
					async_pso_wake_work_all(q);
				continue;
			}
		}

		if (q->stop && q->completed == q->enqueued && !q->fifo_busy && q->slots_queued == 0u) {
			async_pso_wake_work_all(q);
			break;
		}

		async_pso_wait_work(q);
	}
	async_pso_unlock(q);
}

#ifdef _WIN32
static DWORD WINAPI async_pso_thread_proc(LPVOID arg)
{
	async_pso_loop((struct async_pso_worker_ctx *)arg);
	return 0;
}
#else
static void *async_pso_thread_proc(void *arg)
{
	async_pso_loop((struct async_pso_worker_ctx *)arg);
	return NULL;
}
#endif
#endif /* !CTIL_ONE_THREAD */

ASYNC_PSO_FN int async_pso_start_n(struct async_pso *q, int deterministic, int workers)
{
	if (!q)
		return -1;
	memset(q, 0, sizeof *q);
#ifdef CTIL_ONE_THREAD
	(void)workers;
	q->deterministic = deterministic ? 1 : 0;
	return 0;
#else
	q->deterministic = deterministic ? 1 : 0;
	if (q->deterministic)
		return 0;
	{
		uint32_t want = (uint32_t)async_pso_default_workers(workers, async_pso_cpu_count());
		uint32_t low = (uint32_t)async_pso_low_workers((int)want);
		uint32_t i;
#ifdef _WIN32
		InitializeCriticalSection(&q->lock);
		InitializeConditionVariable(&q->cv_work);
		InitializeConditionVariable(&q->cv_done);
		for (i = 0u; i < want; i++) {
			q->worker_ctx[i].q = q;
			q->worker_ctx[i].index = i;
			q->worker_ctx[i].low_prio = (i >= (want - low)) ? 1 : 0;
			q->threads[i] = CreateThread(NULL, 0, async_pso_thread_proc, &q->worker_ctx[i], 0, NULL);
			if (!q->threads[i])
				break;
			q->worker_count++;
			if (q->worker_ctx[i].low_prio)
				q->low_prio_workers++;
		}
		if (q->worker_count == 0u) {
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
		for (i = 0u; i < want; i++) {
			q->worker_ctx[i].q = q;
			q->worker_ctx[i].index = i;
			q->worker_ctx[i].low_prio = (i >= (want - low)) ? 1 : 0;
			if (pthread_create(&q->threads[i], NULL, async_pso_thread_proc, &q->worker_ctx[i]) != 0)
				break;
			q->worker_count++;
			if (q->worker_ctx[i].low_prio)
				q->low_prio_workers++;
		}
		if (q->worker_count == 0u) {
			pthread_cond_destroy(&q->cv_done);
			pthread_cond_destroy(&q->cv_work);
			pthread_mutex_destroy(&q->lock);
			return -1;
		}
#endif
	}
	q->running = 1;
	return 0;
#endif
}

ASYNC_PSO_FN int async_pso_start(struct async_pso *q, int deterministic)
{
	return async_pso_start_n(q, deterministic, 0);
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
		while (q->completed < q->enqueued || q->fifo_busy) {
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

ASYNC_PSO_FN int async_pso_poll_key(struct async_pso *q, uint64_t key, uint64_t *out_handle, int *out_err)
{
	uint32_t i;
	if (!q || key == 0u)
		return ASYNC_PSO_MISS;
#ifdef CTIL_ONE_THREAD
	(void)i;
	(void)out_handle;
	(void)out_err;
	return ASYNC_PSO_MISS;
#else
	if (!q->running)
		return ASYNC_PSO_MISS;
	async_pso_lock(q);
	for (i = 0u; i < ASYNC_PSO_SLOTS; i++) {
		struct async_pso_slot *s = &q->slots[i];
		if (s->state == ASYNC_PSO_SLOT_FREE || s->key != key)
			continue;
		if (s->state == ASYNC_PSO_SLOT_DONE) {
			if (out_handle)
				*out_handle = s->handle;
			if (out_err)
				*out_err = s->err;
			s->state = ASYNC_PSO_SLOT_FREE;
			s->key = 0u;
			s->handle = 0u;
			s->err = 0;
			s->drop_handle = NULL;
			s->drop_ctx = NULL;
			if (q->slots_done > 0u)
				q->slots_done--;
			async_pso_unlock(q);
			return ASYNC_PSO_READY;
		}
		async_pso_unlock(q);
		return ASYNC_PSO_PENDING;
	}
	async_pso_unlock(q);
	return ASYNC_PSO_MISS;
#endif
}

ASYNC_PSO_FN int async_pso_submit_keyed(struct async_pso *q, uint64_t key,
	async_pso_fn fn, async_pso_cleanup_fn cleanup,
	async_pso_drop_fn drop_handle, void *drop_ctx, void *arg,
	uint64_t *out_handle, int *out_err)
{
	if (!q || !fn || key == 0u) {
		if (cleanup)
			cleanup(arg);
		return ASYNC_PSO_MISS;
	}
#ifdef CTIL_ONE_THREAD
	(void)drop_handle;
	(void)drop_ctx;
	{
		uint64_t handle = 0;
		int err = fn(arg, &handle);
		if (cleanup)
			cleanup(arg);
		if (out_handle)
			*out_handle = handle;
		if (out_err)
			*out_err = err;
		if (q->deterministic)
			q->deterministic_runs++;
		else
			q->sync_fallbacks++;
		return ASYNC_PSO_READY;
	}
#else
	if (!q->running) {
		uint64_t handle = 0;
		int err = fn(arg, &handle);
		if (cleanup)
			cleanup(arg);
		if (out_handle)
			*out_handle = handle;
		if (out_err)
			*out_err = err;
		if (q->deterministic)
			q->deterministic_runs++;
		else
			q->sync_fallbacks++;
		return ASYNC_PSO_READY;
	}
	async_pso_lock(q);
	if (q->deterministic) {
		uint64_t handle = 0;
		int err;
		while (q->completed < q->enqueued || q->fifo_busy ||
		       q->slots_queued > 0u || q->slots_making > 0u) {
			q->drain_waits++;
			async_pso_wait_done(q);
		}
		async_pso_unlock(q);
		err = fn(arg, &handle);
		if (cleanup)
			cleanup(arg);
		async_pso_lock(q);
		if (out_handle)
			*out_handle = handle;
		if (out_err)
			*out_err = err;
		q->deterministic_runs++;
		async_pso_unlock(q);
		return ASYNC_PSO_READY;
	}
	{
		uint32_t i, free_idx = ASYNC_PSO_SLOTS;
		for (i = 0u; i < ASYNC_PSO_SLOTS; i++) {
			struct async_pso_slot *s = &q->slots[i];
			if (s->state == ASYNC_PSO_SLOT_FREE) {
				if (free_idx == ASYNC_PSO_SLOTS)
					free_idx = i;
				continue;
			}
			if (s->key == key) {
				if (s->state == ASYNC_PSO_SLOT_DONE) {
					if (out_handle)
						*out_handle = s->handle;
					if (out_err)
						*out_err = s->err;
					s->state = ASYNC_PSO_SLOT_FREE;
					s->key = 0u;
					s->handle = 0u;
					s->err = 0;
					s->drop_handle = NULL;
					s->drop_ctx = NULL;
					if (q->slots_done > 0u)
						q->slots_done--;
					async_pso_unlock(q);
					if (cleanup)
						cleanup(arg);
					return ASYNC_PSO_READY;
				}
				async_pso_unlock(q);
				if (cleanup)
					cleanup(arg);
				return ASYNC_PSO_PENDING;
			}
		}
		if (free_idx == ASYNC_PSO_SLOTS) {
			/* Pool saturated: skip without stalling the draw thread. */
			async_pso_unlock(q);
			if (cleanup)
				cleanup(arg);
			return ASYNC_PSO_PENDING;
		}
		{
			struct async_pso_slot *s = &q->slots[free_idx];
			s->key = key;
			s->fn = fn;
			s->cleanup = cleanup;
			s->drop_handle = drop_handle;
			s->drop_ctx = drop_ctx;
			s->arg = arg;
			s->handle = 0u;
			s->err = 0;
			s->state = ASYNC_PSO_SLOT_QUEUED;
			q->slots_queued++;
			async_pso_wake_work(q);
		}
	}
	async_pso_unlock(q);
	return ASYNC_PSO_PENDING;
#endif
}

ASYNC_PSO_FN void async_pso_hold(struct async_pso *q, int held)
{
	if (!q)
		return;
#ifdef CTIL_ONE_THREAD
	q->held = held ? 1 : 0;
#else
	if (!q->running) {
		q->held = held ? 1 : 0;
		return;
	}
	async_pso_lock(q);
	q->held = held ? 1 : 0;
	if (!q->held)
		async_pso_wake_work_all(q);
	async_pso_unlock(q);
#endif
}

ASYNC_PSO_FN int async_pso_err(struct async_pso *q)
{
	if (!q)
		return -1;
#ifdef CTIL_ONE_THREAD
	return q->last_err;
#else
	{
		int err;
		if (!q->running)
			return q->last_err;
		async_pso_lock(q);
		err = q->last_err;
		async_pso_unlock(q);
		return err;
	}
#endif
}

ASYNC_PSO_FN uint64_t async_pso_completed(struct async_pso *q)
{
	if (!q)
		return 0;
#ifdef CTIL_ONE_THREAD
	return q->completed;
#else
	{
		uint64_t completed;
		if (!q->running)
			return q->completed;
		async_pso_lock(q);
		completed = q->completed;
		async_pso_unlock(q);
		return completed;
	}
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
	{
		int idle;
		if (!q->running)
			return 1;
		async_pso_lock(q);
		idle = (q->completed >= q->enqueued && !q->fifo_busy &&
			q->slots_queued == 0u && q->slots_making == 0u) ? 1 : 0;
		async_pso_unlock(q);
		return idle;
	}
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
	{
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
	}
#endif
}

ASYNC_PSO_FN int async_pso_drain(struct async_pso *q)
{
	if (!q)
		return -1;
#ifdef CTIL_ONE_THREAD
	return q->last_err;
#else
	{
		int err;
		if (!q->running)
			return q->last_err;
		async_pso_lock(q);
		if (q->completed < q->enqueued || q->fifo_busy ||
		    q->slots_queued > 0u || q->slots_making > 0u) {
			q->drain_waits++;
			while (q->completed < q->enqueued || q->fifo_busy ||
			       q->slots_queued > 0u || q->slots_making > 0u)
				async_pso_wait_done(q);
		}
		err = q->last_err;
		async_pso_unlock(q);
		return err;
	}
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
	if (det && (q->completed < q->enqueued || q->fifo_busy ||
		    q->slots_queued > 0u || q->slots_making > 0u)) {
		q->drain_waits++;
		while (q->completed < q->enqueued || q->fifo_busy ||
		       q->slots_queued > 0u || q->slots_making > 0u)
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
	async_pso_cleanup_fn dropped_cleanups[ASYNC_PSO_SLOTS];
	void *dropped_args[ASYNC_PSO_SLOTS];
	uint32_t dropped_n = 0u;
	uint32_t i;
	if (!q || !q->running)
		return;
	async_pso_lock(q);
	q->stop = 1;
	q->held = 0;
	/* Cancel queued-but-unstarted keyed PSO jobs immediately so teardown does not stall. */
	for (i = 0u; i < ASYNC_PSO_SLOTS; i++) {
		struct async_pso_slot *s = &q->slots[i];
		if (s->state == ASYNC_PSO_SLOT_QUEUED) {
			if (s->cleanup) {
				dropped_cleanups[dropped_n] = s->cleanup;
				dropped_args[dropped_n] = s->arg;
				dropped_n++;
			}
			s->state = ASYNC_PSO_SLOT_FREE;
			s->key = 0u;
			s->fn = NULL;
			s->cleanup = NULL;
			s->drop_handle = NULL;
			s->drop_ctx = NULL;
			s->arg = NULL;
			if (q->slots_queued > 0u)
				q->slots_queued--;
		}
	}
	async_pso_wake_work_all(q);
	async_pso_unlock(q);

	for (i = 0u; i < dropped_n; i++)
		dropped_cleanups[i](dropped_args[i]);

#ifdef _WIN32
	for (i = 0u; i < q->worker_count; i++) {
		if (q->threads[i]) {
			WaitForSingleObject(q->threads[i], INFINITE);
			CloseHandle(q->threads[i]);
			q->threads[i] = NULL;
		}
	}
	DeleteCriticalSection(&q->lock);
#else
	for (i = 0u; i < q->worker_count; i++)
		pthread_join(q->threads[i], NULL);
	pthread_cond_destroy(&q->cv_done);
	pthread_cond_destroy(&q->cv_work);
	pthread_mutex_destroy(&q->lock);
#endif
	/* Release any compiled-but-uncollected keyed handles so zero GPU objects leak. */
	for (i = 0u; i < ASYNC_PSO_SLOTS; i++) {
		struct async_pso_slot *s = &q->slots[i];
		if (s->state == ASYNC_PSO_SLOT_DONE) {
			if (s->handle != 0u && s->drop_handle)
				s->drop_handle(s->drop_ctx, s->handle);
			s->state = ASYNC_PSO_SLOT_FREE;
			s->key = 0u;
			s->handle = 0u;
			s->drop_handle = NULL;
			s->drop_ctx = NULL;
		}
	}
	q->slots_done = 0u;
	q->worker_count = 0u;
	q->low_prio_workers = 0u;
	q->running = 0;
#endif
}

#endif /* CTIL_COMMON_ASYNC_PSO_H */
