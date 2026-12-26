/* pso_save.h - shared quiet-window off-thread PSO cache persistence controller (pure C99).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Shared by tools/ctil/resolute/vulkan/present.c and
 * tools/ctil/resolute/dx12/present.c so compiled pipeline caches are
 * persisted incrementally to disk after a quiet window (default 20 s)
 * when the async_pso worker is idle, avoiding warmup contention while
 * protecting against data loss on abrupt termination.
 *
 * Threading model:
 * - pso_save_init() / pso_save_disable() run at device open (or worker on
 *   permanent non-retryable failure).
 * - pso_save_note(), pso_save_ready(), and pso_save_try_begin() run on the
 *   draw thread.
 * - pso_save_finish() runs on the async_pso worker thread (or draw thread
 *   if enqueue fails).
 * - pso_save_needs_exit_flush() runs on the draw thread after worker drain.
 * - Uses ONLY 32-bit atomic operations so 32-bit x86 (-march=i486 / win98se)
 *   never emits libatomic 64-bit helper calls.
 */
#ifndef CTIL_COMMON_PSO_SAVE_H
#define CTIL_COMMON_PSO_SAVE_H

#include <stdint.h>
#include <string.h>

#if defined(_MSC_VER) && !defined(CTIL_ONE_THREAD)
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#endif

#define PSO_SAVE_DEFAULT_QUIET_NS 20000000000ull /* 20 s quiet window */

struct pso_save_st {
	uint64_t quiet_ns;        /* immutable after init */
	uint64_t last_compile_ns; /* draw-thread only */
	uint32_t gen;             /* draw-thread only: bumped on each new PSO */
	uint32_t done_gen;        /* 32-bit atomic: last generation persisted */
	int32_t in_flight;        /* 32-bit atomic: 1 while background save active */
	int32_t disabled;         /* 32-bit atomic: 1 when cache disabled or over cap */
};

static inline uint32_t pso_save_load_u32(const uint32_t *p)
{
#ifdef CTIL_ONE_THREAD
	return *p;
#elif defined(_MSC_VER)
	return (uint32_t)ReadAcquire((const volatile LONG *)p);
#else
	return __atomic_load_n(p, __ATOMIC_ACQUIRE);
#endif
}

static inline void pso_save_store_u32(uint32_t *p, uint32_t v)
{
#ifdef CTIL_ONE_THREAD
	*p = v;
#elif defined(_MSC_VER)
	WriteRelease((volatile LONG *)p, (LONG)v);
#else
	__atomic_store_n(p, v, __ATOMIC_RELEASE);
#endif
}

static inline int32_t pso_save_load_i32(const int32_t *p)
{
#ifdef CTIL_ONE_THREAD
	return *p;
#elif defined(_MSC_VER)
	return (int32_t)ReadAcquire((const volatile LONG *)p);
#else
	return __atomic_load_n(p, __ATOMIC_ACQUIRE);
#endif
}

static inline void pso_save_store_i32(int32_t *p, int32_t v)
{
#ifdef CTIL_ONE_THREAD
	*p = v;
#elif defined(_MSC_VER)
	WriteRelease((volatile LONG *)p, (LONG)v);
#else
	__atomic_store_n(p, v, __ATOMIC_RELEASE);
#endif
}

static inline int pso_save_str_is_disabled(const char *s)
{
	if (!s || !s[0])
		return 0;
	if (strcmp(s, "0") == 0)
		return 1;
	if ((s[0] == 'o' || s[0] == 'O') && (s[1] == 'f' || s[1] == 'F') &&
	    (s[2] == 'f' || s[2] == 'F') && s[3] == '\0')
		return 1;
	if ((s[0] == 'n' || s[0] == 'N') && (s[1] == 'o' || s[1] == 'O') &&
	    (s[2] == 'n' || s[2] == 'N') && (s[3] == 'e' || s[3] == 'E') && s[4] == '\0')
		return 1;
	if ((s[0] == 'f' || s[0] == 'F') && (s[1] == 'a' || s[1] == 'A') &&
	    (s[2] == 'l' || s[2] == 'L') && (s[3] == 's' || s[3] == 'S') &&
	    (s[4] == 'e' || s[4] == 'E') && s[5] == '\0')
		return 1;
	return 0;
}

static inline void pso_save_init(struct pso_save_st *st, uint64_t quiet_ns)
{
	if (!st)
		return;
	memset(st, 0, sizeof *st);
	st->quiet_ns = quiet_ns ? quiet_ns : PSO_SAVE_DEFAULT_QUIET_NS;
}

static inline void pso_save_disable(struct pso_save_st *st)
{
	if (!st)
		return;
	pso_save_store_i32(&st->disabled, 1);
}

static inline int pso_save_is_disabled(const struct pso_save_st *st)
{
	if (!st)
		return 1;
	return pso_save_load_i32(&st->disabled) != 0 ? 1 : 0;
}

static inline void pso_save_note(struct pso_save_st *st, uint64_t now_ns)
{
	if (!st)
		return;
	st->gen++;
	st->last_compile_ns = now_ns;
}

static inline int pso_save_is_dirty(const struct pso_save_st *st)
{
	if (!st || pso_save_is_disabled(st))
		return 0;
	return st->gen != pso_save_load_u32(&st->done_gen) ? 1 : 0;
}

/* Lock-free pre-check on the draw thread so callers avoid acquiring the
 * async_pso mutex until the full quiet window has elapsed. */
static inline int pso_save_ready(const struct pso_save_st *st, uint64_t now_ns)
{
	if (!st)
		return 0;
	if (pso_save_load_i32(&st->disabled) != 0)
		return 0;
	if (pso_save_load_i32(&st->in_flight) != 0)
		return 0;
	if (st->gen == pso_save_load_u32(&st->done_gen))
		return 0;
	if (now_ns < st->last_compile_ns ||
	    (now_ns - st->last_compile_ns) < st->quiet_ns)
		return 0;
	return 1;
}

static inline int pso_save_try_begin(struct pso_save_st *st, uint64_t now_ns,
				     int queue_idle, uint32_t *out_gen)
{
	if (!st || !out_gen)
		return 0;
	if (!pso_save_ready(st, now_ns))
		return 0;
	if (!queue_idle)
		return 0;
	*out_gen = st->gen;
	/* Rate-limit retries if the background write fails transiently. */
	st->last_compile_ns = now_ns;
	pso_save_store_i32(&st->in_flight, 1);
	return 1;
}

/* status > 0: persisted cleanly; status == 0: transient failure (retry after
 * quiet_ns); status < 0: permanent non-retryable outcome (e.g. cache disabled
 * or serialized blob exceeds cap), disables further periodic saves. */
static inline void pso_save_finish(struct pso_save_st *st, uint32_t started_gen, int status)
{
	if (!st)
		return;
	if (status > 0) {
		pso_save_store_u32(&st->done_gen, started_gen);
	} else if (status < 0) {
		pso_save_store_u32(&st->done_gen, started_gen);
		pso_save_store_i32(&st->disabled, 1);
	}
	pso_save_store_i32(&st->in_flight, 0);
}

static inline int pso_save_needs_exit_flush(const struct pso_save_st *st)
{
	return pso_save_is_dirty(st);
}

#endif /* CTIL_COMMON_PSO_SAVE_H */
