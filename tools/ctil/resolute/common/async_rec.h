/* async_rec.h - lock-free SPSC byte-ring off-thread command recorder (pure C99).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Shared host-neutral off-thread command recording ring buffer. Producer
 * threads reserve 16-byte aligned variable-size packets in a power-of-two byte
 * ring, stage commands in an adaptive producer-local byte batch derived from
 * ring capacity and publish with a single atomic head release (or immediately
 * on milestone/publish/flush/drain/low-space), and use spin-then-park
 * backpressure when the ring fills.
 *
 * Design: cache-line-separated SPSC byte ring using GCC/Clang __atomic_*
 * built-ins (strict C99, no <stdatomic.h>), 16-byte packet headers with
 * wrap-skip (op == 0), milestone early-wake tracking, re-entrancy guard, and
 * transparent inline execution for deterministic/disabled/CTIL_ONE_THREAD runs.
 */
#ifndef CTIL_COMMON_ASYNC_REC_H
#define CTIL_COMMON_ASYNC_REC_H

#if !defined(CTIL_ONE_THREAD) && !defined(_WIN32)
#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200809L
#endif
#endif

#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#ifdef CTIL_ONE_THREAD
/* Single-thread target: inline synchronous execution, zero OS threads. */
#elif defined(_WIN32)
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#else
#include <pthread.h>
#include <sched.h>
#include <time.h>
#endif

#define ASYNC_REC_DEFAULT_CAP   (4u << 20)
#define ASYNC_REC_MIN_CAP       (4u << 10)
#define ASYNC_REC_PUBLISH_BYTES (32u << 10)
#define ASYNC_REC_SPIN_NS       200000u
#define ASYNC_REC_PARK_MS       100u
#define ASYNC_REC_OP_SKIP       0u
#define ASYNC_REC_F_MILESTONE   1u

#ifndef ASYNC_SUBMIT_MODE_DETERMINISTIC
#define ASYNC_SUBMIT_MODE_DETERMINISTIC 32u
#endif
#ifndef ASYNC_SUBMIT_MODE_DISABLE
#define ASYNC_SUBMIT_MODE_DISABLE       64u
#endif

#if defined(__GNUC__) || defined(__clang__)
#define ASYNC_REC_FN static __attribute__((unused))
#else
#define ASYNC_REC_FN static
#endif

struct async_rec_hdr {
	uint32_t op;            /* 0 = wrap skip; >=1 = backend opcode */
	uint32_t size;          /* total bytes incl. header, multiple of 16 */
	uint32_t payload_bytes; /* exact payload size */
	uint32_t flags;         /* bit 0: ASYNC_REC_F_MILESTONE */
};

typedef int (*async_rec_exec_fn)(void *ctx, uint32_t op, const void *payload,
				 uint32_t bytes, uint64_t milestone_seq);

struct async_rec {
	/* Cold configuration and slow-path park/wake primitives */
#ifdef CTIL_ONE_THREAD
	int unused_lock;
#elif defined(_WIN32)
	CRITICAL_SECTION lock;
	CONDITION_VARIABLE cv_work;
	CONDITION_VARIABLE cv_room;
	HANDLE thread;
	uint64_t qpc_freq;
#else
	pthread_mutex_t lock;
	pthread_cond_t cv_work;
	pthread_cond_t cv_room;
	pthread_t thread;
#endif
	async_rec_exec_fn fn;
	void *ctx;
	uint8_t *buf;
	uint32_t cap;
	uint32_t mask;
	uint8_t *inline_buf;
	uint32_t inline_cap;
	int running;
	int stop;
	uint64_t worker_tid;

	/* Producer-private hot cache line (never touched by consumer) */
	uint8_t pad_prod[64];
	uint64_t pending;
	uint64_t published_head;
	uint64_t cached_tail;
	uint64_t milestone_enq;
	uint32_t pending_cmds;
	uint32_t batch_bytes;
	uint32_t min_batch_bytes;
	uint32_t max_batch_bytes;
	uint32_t cur_op;
	uint32_t cur_size;
	uint32_t cur_payload;
	uint8_t *cur_ptr;
	int cur_inline;
	uint64_t wake_skips;
	uint64_t spin_waits;
	uint64_t park_waits;
	uint64_t wraps;
	uint64_t oversize_rejects;
	uint64_t inline_runs;
	uint64_t publishes;

	/* Producer-published shared line (written on publish/park, read by consumer) */
	uint8_t pad_prod_pub[64];
	uint64_t head;
	uint32_t putter_sleeps;

	/* Consumer-private hot cache line (never touched by producer) */
	uint8_t pad_cons[64];
	uint64_t cached_head;
	uint64_t worker_runs;
	uint64_t worker_batches;
	uint64_t idle_spin_ns;
	uint64_t idle_spin_hits;
	uint64_t idle_spin_misses;

	/* Consumer-published shared line (written on tail-batch/milestone/sleep) */
	uint8_t pad_cons_pub[64];
	uint64_t tail;
	uint64_t milestone_done;
	uint32_t taker_sleeps;
	int last_err;
};

static inline uint32_t async_rec_align16(uint32_t n)
{
	return (n + 15u) & ~15u;
}

static inline uint32_t async_rec_pow2_cap(uint32_t cap)
{
	uint32_t p = ASYNC_REC_MIN_CAP;
	if (cap == 0u)
		return ASYNC_REC_DEFAULT_CAP;
	while (p < cap && p < (1u << 30))
		p <<= 1;
	return p;
}

static inline uint64_t async_rec_self_tid(void)
{
#ifdef CTIL_ONE_THREAD
	return 1u;
#elif defined(_WIN32)
	return (uint64_t)GetCurrentThreadId();
#else
	return (uint64_t)(uintptr_t)pthread_self();
#endif
}

ASYNC_REC_FN int async_rec_mode_allows(uint32_t mode, const char *env_val)
{
#ifdef CTIL_ONE_THREAD
	(void)mode;
	(void)env_val;
	return 0;
#else
	if ((mode & (ASYNC_SUBMIT_MODE_DETERMINISTIC | ASYNC_SUBMIT_MODE_DISABLE)) != 0u)
		return 0;
	if (env_val != NULL && env_val[0] == '0' && env_val[1] == '\0')
		return 0;
	return 1;
#endif
}

#ifndef CTIL_ONE_THREAD
static inline void async_rec_lock(struct async_rec *q)
{
#ifdef _WIN32
	EnterCriticalSection(&q->lock);
#else
	pthread_mutex_lock(&q->lock);
#endif
}

static inline void async_rec_unlock(struct async_rec *q)
{
#ifdef _WIN32
	LeaveCriticalSection(&q->lock);
#else
	pthread_mutex_unlock(&q->lock);
#endif
}

static inline void async_rec_wait_work(struct async_rec *q)
{
#ifdef _WIN32
	SleepConditionVariableCS(&q->cv_work, &q->lock, INFINITE);
#else
	pthread_cond_wait(&q->cv_work, &q->lock);
#endif
}

static inline void async_rec_wait_room_timed(struct async_rec *q, uint32_t ms)
{
#ifdef _WIN32
	SleepConditionVariableCS(&q->cv_room, &q->lock, (DWORD)ms);
#else
	struct timespec ts;
	clock_gettime(CLOCK_REALTIME, &ts);
	ts.tv_sec += (time_t)(ms / 1000u);
	ts.tv_nsec += (long)((ms % 1000u) * 1000000u);
	if (ts.tv_nsec >= 1000000000L) {
		ts.tv_sec += 1;
		ts.tv_nsec -= 1000000000L;
	}
	(void)pthread_cond_timedwait(&q->cv_room, &q->lock, &ts);
#endif
}

static inline void async_rec_wake_work(struct async_rec *q)
{
#ifdef _WIN32
	WakeConditionVariable(&q->cv_work);
#else
	pthread_cond_signal(&q->cv_work);
#endif
}

static inline void async_rec_wake_room(struct async_rec *q)
{
#ifdef _WIN32
	WakeAllConditionVariable(&q->cv_room);
#else
	pthread_cond_broadcast(&q->cv_room);
#endif
}

static inline uint64_t async_rec_now_ns(const struct async_rec *q)
{
#ifdef _WIN32
	LARGE_INTEGER c;
	uint64_t ticks, freq = q->qpc_freq;
	QueryPerformanceCounter(&c);
	ticks = (uint64_t)c.QuadPart;
	if (freq == 0u)
		return 0u;
	return (ticks / freq) * 1000000000ULL +
	       ((ticks % freq) * 1000000000ULL) / freq;
#else
	struct timespec ts;
	(void)q;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000ULL + (uint64_t)ts.tv_nsec;
#endif
}

static inline void async_rec_yield(void)
{
#ifdef _WIN32
	(void)SwitchToThread();
#else
	(void)sched_yield();
#endif
}

#if (defined(__GNUC__) || defined(__clang__)) && !defined(__xspe_cc__) && \
    (defined(__x86_64__) || defined(__i386__) || defined(__aarch64__) || defined(__arm__))
#define ASYNC_REC_HAS_CPU_RELAX 1
#else
#define ASYNC_REC_HAS_CPU_RELAX 0
#endif

static inline void async_rec_cpu_relax(void)
{
#if (defined(__GNUC__) || defined(__clang__)) && !defined(__xspe_cc__) && \
    (defined(__x86_64__) || defined(__i386__))
	__asm__ __volatile__("pause" ::: "memory");
#elif (defined(__GNUC__) || defined(__clang__)) && !defined(__xspe_cc__) && \
      (defined(__aarch64__) || defined(__arm__))
	__asm__ __volatile__("yield" ::: "memory");
#else
	async_rec_yield();
#endif
}

static void async_rec_loop(struct async_rec *q)
{
	uint32_t tail_flush_bytes = q->cap / 4u;
	uint64_t tail = q->tail;
	uint64_t pub_tail = tail;

	if (tail_flush_bytes > ASYNC_REC_PUBLISH_BYTES)
		tail_flush_bytes = ASYNC_REC_PUBLISH_BYTES;
	if (tail_flush_bytes == 0u)
		tail_flush_bytes = 1u;

	__atomic_store_n(&q->worker_tid, async_rec_self_tid(), __ATOMIC_RELEASE);
	for (;;) {
		uint64_t head = q->cached_head;
		if (tail == head) {
			head = __atomic_load_n(&q->head, __ATOMIC_ACQUIRE);
			q->cached_head = head;
		}
		if (tail < head) {
			q->worker_batches++;
			do {
				uint32_t off = (uint32_t)(tail & q->mask);
				const struct async_rec_hdr *hdr =
					(const struct async_rec_hdr *)(q->buf + off);
				uint32_t op = hdr->op;
				uint32_t sz = hdr->size;
				uint32_t pbytes = hdr->payload_bytes;
				uint32_t flags = hdr->flags;
				uint64_t mseq = 0u;

				if (op != ASYNC_REC_OP_SKIP) {
					int err;
					if ((flags & ASYNC_REC_F_MILESTONE) != 0u)
						mseq = q->milestone_done + 1u;
					err = q->fn ? q->fn(q->ctx, op,
							    q->buf + off + sizeof *hdr,
							    pbytes, mseq)
						    : 0;
					if (err != 0 &&
					    __atomic_load_n(&q->last_err, __ATOMIC_RELAXED) == 0)
						__atomic_store_n(&q->last_err, err, __ATOMIC_RELEASE);
					q->worker_runs++;
				}
				tail += sz;
				if ((flags & ASYNC_REC_F_MILESTONE) != 0u) {
					__atomic_store_n(&q->tail, tail, __ATOMIC_RELEASE);
					pub_tail = tail;
					__atomic_store_n(&q->milestone_done, mseq, __ATOMIC_SEQ_CST);
					if (__atomic_load_n(&q->putter_sleeps, __ATOMIC_SEQ_CST) != 0u) {
						async_rec_lock(q);
						async_rec_wake_room(q);
						async_rec_unlock(q);
					}
				} else if ((tail - pub_tail) >= tail_flush_bytes) {
					__atomic_store_n(&q->tail, tail, __ATOMIC_RELEASE);
					pub_tail = tail;
					if (__atomic_load_n(&q->putter_sleeps, __ATOMIC_RELAXED) != 0u) {
						async_rec_lock(q);
						async_rec_wake_room(q);
						async_rec_unlock(q);
					}
				}
				if (tail == head) {
					head = __atomic_load_n(&q->head, __ATOMIC_ACQUIRE);
					q->cached_head = head;
				}
			} while (tail < head);
			if (tail != pub_tail) {
				__atomic_store_n(&q->tail, tail, __ATOMIC_RELEASE);
				pub_tail = tail;
			}
			/* SEQ_CST fence at batch end so a waiting producer never misses final tail */
			__atomic_thread_fence(__ATOMIC_SEQ_CST);
			if (__atomic_load_n(&q->putter_sleeps, __ATOMIC_SEQ_CST) != 0u) {
				async_rec_lock(q);
				async_rec_wake_room(q);
				async_rec_unlock(q);
			}
#if ASYNC_REC_HAS_CPU_RELAX
			if (q->idle_spin_ns == 0u)
				q->idle_spin_ns = ASYNC_REC_SPIN_NS / 32u;
#endif
			continue;
		}
#if ASYNC_REC_HAS_CPU_RELAX
		if (q->idle_spin_ns != 0u) {
			uint64_t t0 = async_rec_now_ns(q);
			uint64_t max_spin = ASYNC_REC_SPIN_NS / 4u;
			uint64_t min_spin = ASYNC_REC_SPIN_NS / 64u;
			uint32_t polls = 0u;
			if (t0 != 0u) {
				for (;;) {
					head = __atomic_load_n(&q->head, __ATOMIC_ACQUIRE);
					if (tail < head) {
						uint64_t elapsed = async_rec_now_ns(q) - t0;
						uint64_t target = elapsed * 2u;
						if (target < min_spin)
							target = min_spin;
						if (target > max_spin)
							target = max_spin;
						q->idle_spin_ns = (q->idle_spin_ns + target) / 2u;
						if (q->idle_spin_ns < min_spin)
							q->idle_spin_ns = min_spin;
						if (q->idle_spin_ns > max_spin)
							q->idle_spin_ns = max_spin;
						q->idle_spin_hits++;
						q->cached_head = head;
						break;
					}
					if (__atomic_load_n(&q->stop, __ATOMIC_ACQUIRE) != 0)
						break;
					async_rec_cpu_relax();
					if ((++polls & 15u) == 0u) {
						uint64_t now = async_rec_now_ns(q);
						if (now == 0u || (now - t0) >= q->idle_spin_ns) {
							q->idle_spin_misses++;
							q->idle_spin_ns >>= 1;
							if (q->idle_spin_ns < min_spin)
								q->idle_spin_ns = 0u;
							break;
						}
					}
				}
				if (tail < head)
					continue;
			}
		}
#endif
		if (__atomic_load_n(&q->stop, __ATOMIC_ACQUIRE) != 0) {
			head = __atomic_load_n(&q->head, __ATOMIC_ACQUIRE);
			q->cached_head = head;
			if (tail == head)
				break;
			continue;
		}

		async_rec_lock(q);
		__atomic_store_n(&q->taker_sleeps, 1u, __ATOMIC_SEQ_CST);
		head = __atomic_load_n(&q->head, __ATOMIC_SEQ_CST);
		q->cached_head = head;
		if (tail == head && __atomic_load_n(&q->stop, __ATOMIC_SEQ_CST) == 0)
			async_rec_wait_work(q);
		__atomic_store_n(&q->taker_sleeps, 0u, __ATOMIC_RELAXED);
		async_rec_unlock(q);
	}
}

#ifdef _WIN32
static DWORD WINAPI async_rec_thread_proc(LPVOID arg)
{
	async_rec_loop((struct async_rec *)arg);
	return 0;
}
#else
static void *async_rec_thread_proc(void *arg)
{
	async_rec_loop((struct async_rec *)arg);
	return NULL;
}
#endif
#endif /* !CTIL_ONE_THREAD */

ASYNC_REC_FN int async_rec_start_ex(struct async_rec *q, async_rec_exec_fn fn,
				    void *ctx, uint32_t cap_bytes, int allow_async)
{
	memset(q, 0, sizeof *q);
	q->fn = fn;
	q->ctx = ctx;
#ifdef CTIL_ONE_THREAD
	(void)cap_bytes;
	(void)allow_async;
	return 0;
#else
	if (!allow_async)
		return 0;
	q->cap = async_rec_pow2_cap(cap_bytes);
	q->mask = q->cap - 1u;
	q->max_batch_bytes = q->cap / 8u;
	if (q->max_batch_bytes > ASYNC_REC_PUBLISH_BYTES)
		q->max_batch_bytes = ASYNC_REC_PUBLISH_BYTES;
	if (q->max_batch_bytes < (uint32_t)sizeof(struct async_rec_hdr))
		q->max_batch_bytes = (uint32_t)sizeof(struct async_rec_hdr);
	q->min_batch_bytes = q->max_batch_bytes / 16u;
	if (q->min_batch_bytes < (uint32_t)sizeof(struct async_rec_hdr) * 4u)
		q->min_batch_bytes = (uint32_t)sizeof(struct async_rec_hdr) * 4u;
	if (q->min_batch_bytes > q->max_batch_bytes)
		q->min_batch_bytes = q->max_batch_bytes;
	q->batch_bytes = q->min_batch_bytes;
#if ASYNC_REC_HAS_CPU_RELAX
	q->idle_spin_ns = ASYNC_REC_SPIN_NS / 16u;
#else
	q->idle_spin_ns = 0u;
#endif
	q->buf = (uint8_t *)malloc(q->cap);
	if (!q->buf) {
		q->cap = 0u;
		q->mask = 0u;
		return -1;
	}
#ifdef _WIN32
	{
		LARGE_INTEGER freq;
		QueryPerformanceFrequency(&freq);
		q->qpc_freq = (uint64_t)freq.QuadPart;
	}
	InitializeCriticalSection(&q->lock);
	InitializeConditionVariable(&q->cv_work);
	InitializeConditionVariable(&q->cv_room);
	q->thread = CreateThread(NULL, 0, async_rec_thread_proc, q, 0, NULL);
	if (!q->thread) {
		DeleteCriticalSection(&q->lock);
		free(q->buf);
		q->buf = NULL;
		return -1;
	}
#else
	if (pthread_mutex_init(&q->lock, NULL) != 0) {
		free(q->buf);
		q->buf = NULL;
		return -1;
	}
	if (pthread_cond_init(&q->cv_work, NULL) != 0) {
		pthread_mutex_destroy(&q->lock);
		free(q->buf);
		q->buf = NULL;
		return -1;
	}
	if (pthread_cond_init(&q->cv_room, NULL) != 0) {
		pthread_cond_destroy(&q->cv_work);
		pthread_mutex_destroy(&q->lock);
		free(q->buf);
		q->buf = NULL;
		return -1;
	}
	if (pthread_create(&q->thread, NULL, async_rec_thread_proc, q) != 0) {
		pthread_cond_destroy(&q->cv_room);
		pthread_cond_destroy(&q->cv_work);
		pthread_mutex_destroy(&q->lock);
		free(q->buf);
		q->buf = NULL;
		return -1;
	}
#endif
	q->running = 1;
	return 0;
#endif
}

ASYNC_REC_FN void async_rec_publish(struct async_rec *q)
{
#ifdef CTIL_ONE_THREAD
	(void)q;
	return;
#else
	uint64_t batch_sz;
	if (!q->running || q->pending == q->published_head)
		return;
	batch_sz = q->pending - q->published_head;
	q->published_head = q->pending;
	q->pending_cmds = 0u;
	__atomic_store_n(&q->head, q->published_head, __ATOMIC_SEQ_CST);
	q->publishes++;
	if (__atomic_load_n(&q->taker_sleeps, __ATOMIC_SEQ_CST) != 0u) {
		async_rec_lock(q);
		async_rec_wake_work(q);
		async_rec_unlock(q);
		if (q->batch_bytes > q->min_batch_bytes) {
			uint32_t next = q->batch_bytes >> 1;
			q->batch_bytes = next > q->min_batch_bytes
					 ? next : q->min_batch_bytes;
		}
	} else {
		q->wake_skips++;
		if (batch_sz >= (uint64_t)q->batch_bytes &&
		    q->batch_bytes < q->max_batch_bytes) {
			uint32_t next = q->batch_bytes << 1;
			q->batch_bytes = (next > q->max_batch_bytes ||
					  next < q->batch_bytes)
					 ? q->max_batch_bytes : next;
		}
	}
#endif
}

ASYNC_REC_FN void async_rec_flush(struct async_rec *q)
{
	async_rec_publish(q);
}

#ifndef CTIL_ONE_THREAD
static void async_rec_room_wait(struct async_rec *q, uint32_t need)
{
	uint64_t t0;
	if ((q->pending + need - q->cached_tail) <= q->cap)
		return;
	q->cached_tail = __atomic_load_n(&q->tail, __ATOMIC_ACQUIRE);
	if ((q->pending + need - q->cached_tail) <= q->cap)
		return;
	async_rec_publish(q);
	q->spin_waits++;
	t0 = async_rec_now_ns(q);
	for (;;) {
		async_rec_yield();
		q->cached_tail = __atomic_load_n(&q->tail, __ATOMIC_ACQUIRE);
		if ((q->pending + need - q->cached_tail) <= q->cap)
			return;
		if ((async_rec_now_ns(q) - t0) >= ASYNC_REC_SPIN_NS)
			break;
	}
	q->park_waits++;
	while ((q->pending + need - q->cached_tail) > q->cap) {
		async_rec_lock(q);
		(void)__atomic_fetch_add(&q->putter_sleeps, 1u, __ATOMIC_SEQ_CST);
		q->cached_tail = __atomic_load_n(&q->tail, __ATOMIC_SEQ_CST);
		if ((q->pending + need - q->cached_tail) > q->cap)
			async_rec_wait_room_timed(q, ASYNC_REC_PARK_MS);
		(void)__atomic_fetch_sub(&q->putter_sleeps, 1u, __ATOMIC_RELAXED);
		async_rec_unlock(q);
		q->cached_tail = __atomic_load_n(&q->tail, __ATOMIC_ACQUIRE);
	}
}
#endif

ASYNC_REC_FN void *async_rec_reserve(struct async_rec *q, uint32_t op,
				     uint32_t payload_bytes)
{
	uint32_t need;
	if (op == ASYNC_REC_OP_SKIP || payload_bytes > 0x7FFFFFF0u)
		return NULL;
	need = (uint32_t)sizeof(struct async_rec_hdr) + async_rec_align16(payload_bytes);
	if (!q->running) {
		uint32_t req = payload_bytes > 16u ? payload_bytes : 16u;
		if (req > q->inline_cap) {
			uint32_t ncap = q->inline_cap ? q->inline_cap : 256u;
			uint8_t *nb;
			while (ncap < req && ncap < (1u << 30))
				ncap <<= 1;
			if (ncap < req)
				ncap = req;
			nb = (uint8_t *)realloc(q->inline_buf, ncap);
			if (!nb)
				return NULL;
			q->inline_buf = nb;
			q->inline_cap = ncap;
		}
		q->cur_op = op;
		q->cur_size = need;
		q->cur_payload = payload_bytes;
		q->cur_ptr = q->inline_buf;
		q->cur_inline = 1;
		return (void *)q->inline_buf;
	}
#ifdef CTIL_ONE_THREAD
	return NULL;
#else
	if (need > q->cap / 2u) {
		q->oversize_rejects++;
		return NULL;
	}
	{
		uint32_t off = (uint32_t)(q->pending & q->mask);
		uint32_t to_end = q->cap - off;
		struct async_rec_hdr *hdr;
		if (need <= to_end) {
			async_rec_room_wait(q, need);
			hdr = (struct async_rec_hdr *)(q->buf + off);
		} else {
			struct async_rec_hdr *skip;
			async_rec_room_wait(q, to_end + need);
			skip = (struct async_rec_hdr *)(q->buf + off);
			skip->op = ASYNC_REC_OP_SKIP;
			skip->size = to_end;
			skip->payload_bytes = 0u;
			skip->flags = 0u;
			q->pending += to_end;
			q->wraps++;
			hdr = (struct async_rec_hdr *)q->buf;
		}
		hdr->op = op;
		hdr->size = need;
		hdr->payload_bytes = payload_bytes;
		hdr->flags = 0u;
		q->cur_op = op;
		q->cur_size = need;
		q->cur_payload = payload_bytes;
		q->cur_ptr = (uint8_t *)hdr;
		q->cur_inline = 0;
		return (void *)((uint8_t *)hdr + sizeof *hdr);
	}
#endif
}

ASYNC_REC_FN void async_rec_commit(struct async_rec *q)
{
	if (!q->cur_ptr)
		return;
	if (!q->running || q->cur_inline) {
		int err = q->fn ? q->fn(q->ctx, q->cur_op, q->cur_ptr,
					q->cur_payload, 0u)
				: 0;
		if (err != 0 && q->last_err == 0)
			q->last_err = err;
		q->inline_runs++;
		q->cur_ptr = NULL;
		q->cur_op = 0u;
		q->cur_size = 0u;
		q->cur_payload = 0u;
		q->cur_inline = 0;
		return;
	}
	q->pending += q->cur_size;
	q->pending_cmds++;
	q->cur_ptr = NULL;
	q->cur_op = 0u;
	q->cur_size = 0u;
	q->cur_payload = 0u;
	if ((q->pending - q->published_head) >= (uint64_t)q->batch_bytes)
		async_rec_publish(q);
}

ASYNC_REC_FN int async_rec_push(struct async_rec *q, uint32_t op,
				const void *payload, uint32_t payload_bytes)
{
	void *dst;
	if (payload_bytes != 0u && payload == NULL)
		return -1;
	dst = async_rec_reserve(q, op, payload_bytes);
	if (!dst)
		return -1;
	if (payload_bytes != 0u)
		memcpy(dst, payload, payload_bytes);
	async_rec_commit(q);
	return 0;
}

ASYNC_REC_FN uint64_t async_rec_commit_milestone(struct async_rec *q)
{
	uint64_t seq;
	if (!q->cur_ptr)
		return q->milestone_enq;
	seq = ++q->milestone_enq;
	if (!q->running || q->cur_inline) {
		int err = q->fn ? q->fn(q->ctx, q->cur_op, q->cur_ptr,
					q->cur_payload, seq)
				: 0;
		if (err != 0 && q->last_err == 0)
			q->last_err = err;
		q->milestone_done = seq;
		q->inline_runs++;
		q->cur_ptr = NULL;
		q->cur_op = 0u;
		q->cur_size = 0u;
		q->cur_payload = 0u;
		q->cur_inline = 0;
		return seq;
	}
	((struct async_rec_hdr *)q->cur_ptr)->flags |= ASYNC_REC_F_MILESTONE;
	q->pending += q->cur_size;
	q->pending_cmds++;
	q->cur_ptr = NULL;
	q->cur_op = 0u;
	q->cur_size = 0u;
	q->cur_payload = 0u;
	async_rec_publish(q);
	return seq;
}

ASYNC_REC_FN int async_rec_err(struct async_rec *q)
{
#ifdef CTIL_ONE_THREAD
	return q->last_err;
#else
	if (!q->running)
		return q->last_err;
	return __atomic_load_n(&q->last_err, __ATOMIC_ACQUIRE);
#endif
}

ASYNC_REC_FN uint64_t async_rec_behind_bytes(struct async_rec *q)
{
#ifdef CTIL_ONE_THREAD
	(void)q;
	return 0u;
#else
	uint64_t t;
	if (!q->running)
		return 0u;
	t = __atomic_load_n(&q->tail, __ATOMIC_ACQUIRE);
	return q->pending >= t ? (q->pending - t) : 0u;
#endif
}

ASYNC_REC_FN int async_rec_wait_milestone(struct async_rec *q, uint64_t seq)
{
#ifdef CTIL_ONE_THREAD
	(void)seq;
	return q->last_err;
#else
	if (!q->running || seq == 0u)
		return async_rec_err(q);
	if (__atomic_load_n(&q->worker_tid, __ATOMIC_ACQUIRE) == async_rec_self_tid())
		return async_rec_err(q);
	if (q->pending != q->published_head)
		async_rec_publish(q);
	if (__atomic_load_n(&q->milestone_done, __ATOMIC_ACQUIRE) >= seq)
		return __atomic_load_n(&q->last_err, __ATOMIC_ACQUIRE);
	while (__atomic_load_n(&q->milestone_done, __ATOMIC_ACQUIRE) < seq) {
		async_rec_lock(q);
		(void)__atomic_fetch_add(&q->putter_sleeps, 1u, __ATOMIC_SEQ_CST);
		if (__atomic_load_n(&q->milestone_done, __ATOMIC_SEQ_CST) < seq)
			async_rec_wait_room_timed(q, ASYNC_REC_PARK_MS);
		(void)__atomic_fetch_sub(&q->putter_sleeps, 1u, __ATOMIC_RELAXED);
		async_rec_unlock(q);
	}
	return __atomic_load_n(&q->last_err, __ATOMIC_ACQUIRE);
#endif
}

ASYNC_REC_FN int async_rec_drain(struct async_rec *q)
{
#ifdef CTIL_ONE_THREAD
	return q->last_err;
#else
	uint64_t target;
	if (!q->running)
		return q->last_err;
	if (__atomic_load_n(&q->worker_tid, __ATOMIC_ACQUIRE) == async_rec_self_tid())
		return async_rec_err(q);
	async_rec_publish(q);
	target = q->published_head;
	if (__atomic_load_n(&q->tail, __ATOMIC_ACQUIRE) < target) {
		while (__atomic_load_n(&q->tail, __ATOMIC_ACQUIRE) < target) {
			async_rec_lock(q);
			(void)__atomic_fetch_add(&q->putter_sleeps, 1u, __ATOMIC_SEQ_CST);
			if (__atomic_load_n(&q->tail, __ATOMIC_SEQ_CST) < target)
				async_rec_wait_room_timed(q, ASYNC_REC_PARK_MS);
			(void)__atomic_fetch_sub(&q->putter_sleeps, 1u, __ATOMIC_RELAXED);
			async_rec_unlock(q);
		}
	}
	q->cached_tail = __atomic_load_n(&q->tail, __ATOMIC_ACQUIRE);
	return __atomic_load_n(&q->last_err, __ATOMIC_ACQUIRE);
#endif
}

ASYNC_REC_FN void async_rec_stop(struct async_rec *q)
{
#ifndef CTIL_ONE_THREAD
	if (q->running) {
		async_rec_publish(q);
		async_rec_lock(q);
		__atomic_store_n(&q->stop, 1, __ATOMIC_SEQ_CST);
		async_rec_wake_work(q);
		async_rec_unlock(q);
#ifdef _WIN32
		WaitForSingleObject(q->thread, INFINITE);
		CloseHandle(q->thread);
		q->thread = NULL;
		DeleteCriticalSection(&q->lock);
#else
		pthread_join(q->thread, NULL);
		pthread_cond_destroy(&q->cv_room);
		pthread_cond_destroy(&q->cv_work);
		pthread_mutex_destroy(&q->lock);
#endif
		q->running = 0;
	}
#endif
	free(q->buf);
	q->buf = NULL;
	q->cap = 0u;
	q->mask = 0u;
	free(q->inline_buf);
	q->inline_buf = NULL;
	q->inline_cap = 0u;
}

#endif /* CTIL_COMMON_ASYNC_REC_H */
