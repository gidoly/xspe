/* gpuown_mbox.h - deadlock-free GPU-thread fault mailbox for wide-memory page traps (pure C99).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included by win32.c and unix.c after host_sched_held / host_sched_signal.
 * Serializes concurrent guest CPU page faults on GPU-owned pages and hands them
 * off to the GPU thread (or handles inline when self-thread, deterministic, or
 * caller holds sched_lock while GPU is idle) so the GPU thread flushes & unguards
 * the faulting page(s) before waking the CPU thread to retry.
 */
#ifndef CTIL_COMMON_GPUOWN_MBOX_H
#define CTIL_COMMON_GPUOWN_MBOX_H

#include <stdint.h>

void CTIL_N(host_gpuown_mbox_arm)(uint32_t unit_who, uint8_t on);
void CTIL_N(host_gpuown_mbox_enter_gpu)(void);
uint32_t CTIL_N(host_gpuown_mbox_leave_gpu)(void);
uint32_t CTIL_N(host_gpuown_mbox_pending_p)(void);
uint32_t CTIL_N(host_gpuown_mbox_submit)(uint64_t pa, uint32_t is_write);
uint32_t CTIL_N(host_gpuown_mbox_take)(void);
uint64_t CTIL_N(host_gpuown_mbox_pa)(void);
uint32_t CTIL_N(host_gpuown_mbox_write)(void);
void CTIL_N(host_gpuown_mbox_reply)(uint32_t res);

#ifdef CTIL_ONE_THREAD

#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_ARM
void CTIL_N(host_gpuown_mbox_arm)(uint32_t unit_who, uint8_t on) { (void)unit_who; (void)on; }
#endif
#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_ENTER_GPU
void CTIL_N(host_gpuown_mbox_enter_gpu)(void) {}
#endif
#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_LEAVE_GPU
uint32_t CTIL_N(host_gpuown_mbox_leave_gpu)(void) { return 0u; }
#endif
#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_PENDING_P
uint32_t CTIL_N(host_gpuown_mbox_pending_p)(void) { return 0u; }
#endif
#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_SUBMIT
uint32_t CTIL_N(host_gpuown_mbox_submit)(uint64_t pa, uint32_t is_write) { (void)pa; (void)is_write; return 2u; }
#endif
#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_TAKE
uint32_t CTIL_N(host_gpuown_mbox_take)(void) { return 0u; }
#endif
#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_PA
uint64_t CTIL_N(host_gpuown_mbox_pa)(void) { return 0u; }
#endif
#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_WRITE
uint32_t CTIL_N(host_gpuown_mbox_write)(void) { return 0u; }
#endif
#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_REPLY
void CTIL_N(host_gpuown_mbox_reply)(uint32_t res) { (void)res; }
#endif

#else /* !CTIL_ONE_THREAD */

#if defined(_WIN32)
typedef SRWLOCK gpuown_mbox_mtx_t;
typedef CONDITION_VARIABLE gpuown_mbox_cv_t;
#define GPUOWN_MBOX_MTX_INIT SRWLOCK_INIT
#define GPUOWN_MBOX_CV_INIT  CONDITION_VARIABLE_INIT
static inline void gpuown_mbox_lock(gpuown_mbox_mtx_t *m) { AcquireSRWLockExclusive(m); }
static inline void gpuown_mbox_unlock(gpuown_mbox_mtx_t *m) { ReleaseSRWLockExclusive(m); }
static inline void gpuown_mbox_wait(gpuown_mbox_cv_t *cv, gpuown_mbox_mtx_t *m) {
	SleepConditionVariableSRW(cv, m, INFINITE, 0);
}
static inline void gpuown_mbox_wait_ms(gpuown_mbox_cv_t *cv, gpuown_mbox_mtx_t *m, uint32_t ms) {
	SleepConditionVariableSRW(cv, m, (DWORD)ms, 0);
}
static inline void gpuown_mbox_wake_one(gpuown_mbox_cv_t *cv) { WakeConditionVariable(cv); }
static inline void gpuown_mbox_wake_all(gpuown_mbox_cv_t *cv) { WakeAllConditionVariable(cv); }
#else
#include <time.h>
typedef pthread_mutex_t gpuown_mbox_mtx_t;
typedef pthread_cond_t gpuown_mbox_cv_t;
#define GPUOWN_MBOX_MTX_INIT PTHREAD_MUTEX_INITIALIZER
#define GPUOWN_MBOX_CV_INIT  PTHREAD_COND_INITIALIZER
static inline void gpuown_mbox_lock(gpuown_mbox_mtx_t *m) { pthread_mutex_lock(m); }
static inline void gpuown_mbox_unlock(gpuown_mbox_mtx_t *m) { pthread_mutex_unlock(m); }
static inline void gpuown_mbox_wait(gpuown_mbox_cv_t *cv, gpuown_mbox_mtx_t *m) {
	pthread_cond_wait(cv, m);
}
static inline void gpuown_mbox_wait_ms(gpuown_mbox_cv_t *cv, gpuown_mbox_mtx_t *m, uint32_t ms) {
	struct timespec ts;
	clock_gettime(CLOCK_REALTIME, &ts);
	ts.tv_nsec += (long)ms * 1000000L;
	while (ts.tv_nsec >= 1000000000L) {
		ts.tv_nsec -= 1000000000L;
		ts.tv_sec += 1;
	}
	(void)pthread_cond_timedwait(cv, m, &ts);
}
static inline void gpuown_mbox_wake_one(gpuown_mbox_cv_t *cv) { pthread_cond_signal(cv); }
static inline void gpuown_mbox_wake_all(gpuown_mbox_cv_t *cv) { pthread_cond_broadcast(cv); }
#endif

static struct {
	gpuown_mbox_mtx_t mtx;
	gpuown_mbox_cv_t slot_cv;
	gpuown_mbox_cv_t done_cv;
	gpuown_mbox_cv_t gpu_idle_cv;
	uint8_t armed;
	uint8_t gpu_busy;
	uint8_t req_busy;
	uint8_t req_pending;
	uint8_t req_done;
	uint32_t gpu_unit_who;
	uint32_t pending_flag;
	uint64_t req_pa;
	uint32_t req_write;
	uint32_t req_result;
	uint64_t cur_pa;
	uint32_t cur_write;
} CTIL_N(gpuown_mbox) = {
	GPUOWN_MBOX_MTX_INIT,
	GPUOWN_MBOX_CV_INIT,
	GPUOWN_MBOX_CV_INIT,
	GPUOWN_MBOX_CV_INIT,
	0, 0, 0, 0, 0,
	0u, 0u, 0u, 0u, 0u, 0u, 0u
};

static __thread uint32_t CTIL_N(gpuown_gpu_depth) = 0u;

#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_ARM
void CTIL_N(host_gpuown_mbox_arm)(uint32_t unit_who, uint8_t on)
{
	gpuown_mbox_lock(&CTIL_N(gpuown_mbox).mtx);
	CTIL_N(gpuown_mbox).armed = on ? 1u : 0u;
	CTIL_N(gpuown_mbox).gpu_unit_who = unit_who;
	if (!on) {
		CTIL_N(gpuown_mbox).req_pending = 0u;
		__atomic_store_n(&CTIL_N(gpuown_mbox).pending_flag, 0u, __ATOMIC_RELEASE);
		gpuown_mbox_wake_all(&CTIL_N(gpuown_mbox).done_cv);
		gpuown_mbox_wake_all(&CTIL_N(gpuown_mbox).slot_cv);
		gpuown_mbox_wake_all(&CTIL_N(gpuown_mbox).gpu_idle_cv);
	}
	gpuown_mbox_unlock(&CTIL_N(gpuown_mbox).mtx);
}
#endif

#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_ENTER_GPU
void CTIL_N(host_gpuown_mbox_enter_gpu)(void)
{
	CTIL_N(gpuown_gpu_depth)++;
	if (CTIL_N(gpuown_gpu_depth) == 1u) {
		gpuown_mbox_lock(&CTIL_N(gpuown_mbox).mtx);
		CTIL_N(gpuown_mbox).gpu_busy = 1u;
		gpuown_mbox_unlock(&CTIL_N(gpuown_mbox).mtx);
	}
}
#endif

#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_LEAVE_GPU
uint32_t CTIL_N(host_gpuown_mbox_leave_gpu)(void)
{
	if (CTIL_N(gpuown_gpu_depth) > 1u) {
		CTIL_N(gpuown_gpu_depth)--;
		return 0u;
	}
	gpuown_mbox_lock(&CTIL_N(gpuown_mbox).mtx);
	if (CTIL_N(gpuown_mbox).req_pending) {
		gpuown_mbox_unlock(&CTIL_N(gpuown_mbox).mtx);
		return 1u;
	}
	CTIL_N(gpuown_mbox).gpu_busy = 0u;
	gpuown_mbox_wake_all(&CTIL_N(gpuown_mbox).gpu_idle_cv);
	gpuown_mbox_unlock(&CTIL_N(gpuown_mbox).mtx);
	CTIL_N(gpuown_gpu_depth) = 0u;
	return 0u;
}
#endif

#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_PENDING_P
uint32_t CTIL_N(host_gpuown_mbox_pending_p)(void)
{
	return __atomic_load_n(&CTIL_N(gpuown_mbox).pending_flag, __ATOMIC_ACQUIRE);
}
#endif

#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_SUBMIT
static inline void gpuown_mbox_wake_gpu(uint32_t who)
{
	if (sched_held) {
		CTIL_N(host_sched_signal)(who);
	} else {
		CTIL_N(host_sched_lock)();
		CTIL_N(host_sched_signal)(who);
		CTIL_N(host_sched_unlock)();
	}
}

uint32_t CTIL_N(host_gpuown_mbox_submit)(uint64_t pa, uint32_t is_write)
{
	uint8_t need_wake;
	uint8_t done, armed_now;
	uint32_t wake_who;
	uint32_t res;

	/* Self-thread guard: GPU thread (or nested inline drain) handles directly without blocking. */
	if (CTIL_N(gpuown_gpu_depth) > 0u)
		return 2u;

	gpuown_mbox_lock(&CTIL_N(gpuown_mbox).mtx);
	if (!CTIL_N(gpuown_mbox).armed) {
		gpuown_mbox_unlock(&CTIL_N(gpuown_mbox).mtx);
		return 2u;
	}
	/* Caller holds sched_lock: NEVER drop sched_lock (would break caller's critical section).
	 * Wait on gpu_idle_cv until the GPU finishes its unlocked turn (maxwell-run never takes
	 * sched_lock before leave_gpu), then claim gpu_busy=1 and handle inline (3u). */
	if (sched_held) {
		while (CTIL_N(gpuown_mbox).gpu_busy && CTIL_N(gpuown_mbox).armed)
			gpuown_mbox_wait(&CTIL_N(gpuown_mbox).gpu_idle_cv, &CTIL_N(gpuown_mbox).mtx);
		if (!CTIL_N(gpuown_mbox).armed) {
			gpuown_mbox_unlock(&CTIL_N(gpuown_mbox).mtx);
			return 2u;
		}
		CTIL_N(gpuown_mbox).gpu_busy = 1u;
		CTIL_N(gpuown_gpu_depth) = 1u;
		gpuown_mbox_unlock(&CTIL_N(gpuown_mbox).mtx);
		return 3u;
	}
	while (CTIL_N(gpuown_mbox).req_busy && CTIL_N(gpuown_mbox).armed)
		gpuown_mbox_wait(&CTIL_N(gpuown_mbox).slot_cv, &CTIL_N(gpuown_mbox).mtx);
	if (!CTIL_N(gpuown_mbox).armed) {
		gpuown_mbox_unlock(&CTIL_N(gpuown_mbox).mtx);
		return 2u;
	}
	CTIL_N(gpuown_mbox).req_busy = 1u;
	CTIL_N(gpuown_mbox).req_pa = pa;
	CTIL_N(gpuown_mbox).req_write = is_write;
	CTIL_N(gpuown_mbox).req_result = 0u;
	CTIL_N(gpuown_mbox).req_done = 0u;
	CTIL_N(gpuown_mbox).req_pending = 1u;
	__atomic_store_n(&CTIL_N(gpuown_mbox).pending_flag, 1u, __ATOMIC_RELEASE);
	need_wake = CTIL_N(gpuown_mbox).gpu_busy ? 0u : 1u;
	wake_who = CTIL_N(gpuown_mbox).gpu_unit_who;
	gpuown_mbox_unlock(&CTIL_N(gpuown_mbox).mtx);

	if (need_wake)
		gpuown_mbox_wake_gpu(wake_who);

	gpuown_mbox_lock(&CTIL_N(gpuown_mbox).mtx);
	while (!CTIL_N(gpuown_mbox).req_done && CTIL_N(gpuown_mbox).armed) {
		gpuown_mbox_wait_ms(&CTIL_N(gpuown_mbox).done_cv, &CTIL_N(gpuown_mbox).mtx, 1u);
		if (!CTIL_N(gpuown_mbox).req_done && CTIL_N(gpuown_mbox).armed &&
		    !CTIL_N(gpuown_mbox).gpu_busy && CTIL_N(gpuown_mbox).req_pending) {
			uint32_t w = CTIL_N(gpuown_mbox).gpu_unit_who;
			gpuown_mbox_unlock(&CTIL_N(gpuown_mbox).mtx);
			gpuown_mbox_wake_gpu(w);
			gpuown_mbox_lock(&CTIL_N(gpuown_mbox).mtx);
		}
	}
	done = CTIL_N(gpuown_mbox).req_done;
	armed_now = CTIL_N(gpuown_mbox).armed;
	res = done ? CTIL_N(gpuown_mbox).req_result : 0u;
	CTIL_N(gpuown_mbox).req_busy = 0u;
	gpuown_mbox_wake_one(&CTIL_N(gpuown_mbox).slot_cv);
	gpuown_mbox_unlock(&CTIL_N(gpuown_mbox).mtx);
	if (!done && !armed_now)
		return 2u;
	return res ? 1u : 0u;
}
#endif

#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_TAKE
uint32_t CTIL_N(host_gpuown_mbox_take)(void)
{
	gpuown_mbox_lock(&CTIL_N(gpuown_mbox).mtx);
	if (!CTIL_N(gpuown_mbox).req_pending) {
		gpuown_mbox_unlock(&CTIL_N(gpuown_mbox).mtx);
		return 0u;
	}
	CTIL_N(gpuown_mbox).req_pending = 0u;
	__atomic_store_n(&CTIL_N(gpuown_mbox).pending_flag, 0u, __ATOMIC_RELEASE);
	CTIL_N(gpuown_mbox).cur_pa = CTIL_N(gpuown_mbox).req_pa;
	CTIL_N(gpuown_mbox).cur_write = CTIL_N(gpuown_mbox).req_write;
	gpuown_mbox_unlock(&CTIL_N(gpuown_mbox).mtx);
	return 1u;
}
#endif

#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_PA
uint64_t CTIL_N(host_gpuown_mbox_pa)(void) { return CTIL_N(gpuown_mbox).cur_pa; }
#endif

#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_WRITE
uint32_t CTIL_N(host_gpuown_mbox_write)(void) { return CTIL_N(gpuown_mbox).cur_write; }
#endif

#ifndef CTIL_HOST_BODY_HOST_GPUOWN_MBOX_REPLY
void CTIL_N(host_gpuown_mbox_reply)(uint32_t res)
{
	gpuown_mbox_lock(&CTIL_N(gpuown_mbox).mtx);
	CTIL_N(gpuown_mbox).req_result = res;
	CTIL_N(gpuown_mbox).req_done = 1u;
	gpuown_mbox_wake_all(&CTIL_N(gpuown_mbox).done_cv);
	gpuown_mbox_unlock(&CTIL_N(gpuown_mbox).mtx);
}
#endif

#endif /* CTIL_ONE_THREAD */
#endif /* CTIL_COMMON_GPUOWN_MBOX_H */
