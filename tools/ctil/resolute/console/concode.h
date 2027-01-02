/* concode.h - the recompiler's code region on a console (src/rec/hosts.lisp): the blocks and stubs placed in it, the
 * links between blocks and the counters, for one or more host threads that run blocks.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included once, by the system's code file, after its header and chainrec.h, with:
 *
 *   CON_CODE_BYTES                        the blocks' bytes, the Lisp's +code-size+; CON_CODE_STUB_BYTES follow
 *   CON_CODE_LINKS                        the link cells, the Lisp's +code-links+
 *   uint8_t *con_code_base(void)          where the region runs
 *   void con_code_put(at, buf, n)         the N bytes of BUF at region offset AT, ready to run
 *   CON_REC_LOCK(), CON_REC_UNLOCK()      optional, on a system with host threads: translation lock (LOCK returns 1
 *                                         when it waited for another thread, 0 otherwise)
 *   CON_LINK_LOCK(), CON_LINK_UNLOCK()    optional, on a system with host threads: serializes lazy link-table init,
 *                                         code_runners registration, and single-runner cell refills
 *   CON_COUNTS_LOCK(), CON_COUNTS_UNLOCK() optional, on a system with host threads, which call con_counts_leave()
 *                                         as they end
 *   CON_CODE_ISYNC()                      optional, on a system with host threads whose I-fetch needs a local context-
 *                                         synchronizing barrier (PowerPC isync, AArch64 isb) when entering code after
 *                                         another hardware thread committed or reset blocks
 *   CON_CODE_OWN()                        optional, on a system that still restricts blocks to one host thread
 */
#ifndef CTIL_CONCODE_H
#define CTIL_CONCODE_H

#define CODE_FULL 0xFFFFFFFFu

static uint32_t used, resets, stubs;

/* Bounded block directory for offline/shutdown profiler attribution (sorted by AT between resets; written under
 * host_rec_lock, published via con_prof_blocks_n release). */
enum { CON_PROF_BLOCKS = 16384u };
struct con_prof_block {
	uint32_t at, len;
};
static struct con_prof_block con_prof_blocks[CON_PROF_BLOCKS];
static uint32_t con_prof_blocks_n;

#ifndef CON_CODE_OWN
#define CON_CODE_OWN() ((void)0)
#endif
#ifndef CON_REC_LOCK
#define CON_REC_LOCK() 0u
#define CON_REC_UNLOCK() ((void)0)
#endif
#ifndef CON_LINK_LOCK
#define CON_LINK_LOCK() ((void)0)
#define CON_LINK_UNLOCK() ((void)0)
#endif

#ifdef CON_CODE_ISYNC
/* Monotonic commit/reset sequence: writer bumps with release after con_code_put's broadcast icbi/sync; another
 * hardware thread entering host_code_run* observes the new epoch (acquire) and issues CON_CODE_ISYNC() once to flush
 * any prefetched instructions from its local fetch buffer. */
static uint32_t code_epoch;
static CTIL_THREAD_OWN uint32_t code_seen_epoch;

static inline void con_code_epoch_bump(int synced)
{
	uint32_t e = __atomic_add_fetch(&code_epoch, 1u, __ATOMIC_RELEASE);
	if (synced)
		code_seen_epoch = e;
}

static inline void con_code_enter_sync(void)
{
	uint32_t e = __atomic_load_n(&code_epoch, __ATOMIC_RELAXED);
	if (__builtin_expect(code_seen_epoch != e, 0)) {
		e = __atomic_load_n(&code_epoch, __ATOMIC_ACQUIRE);
		CON_CODE_ISYNC();
		code_seen_epoch = e;
	}
}
#else
static inline void con_code_epoch_bump(int synced) { (void)synced; }
static inline void con_code_enter_sync(void) {}
#endif

void CTIL_N(host_code_reset)(void)
{
	__atomic_store_n(&used, 0u, __ATOMIC_RELEASE);
	__atomic_store_n(&con_prof_blocks_n, 0u, __ATOMIC_RELEASE);
	con_code_epoch_bump(0);
	__atomic_add_fetch(&resets, 1u, __ATOMIC_RELEASE);
}

uint32_t CTIL_N(host_code_used)(void) { return __atomic_load_n(&used, __ATOMIC_ACQUIRE); }
uint32_t CTIL_N(host_code_resets)(void) { return __atomic_load_n(&resets, __ATOMIC_ACQUIRE); }
uint32_t CTIL_N(host_code_fault_off)(void) { return CODE_FULL; }
uint64_t CTIL_N(host_code_fault_reg)(uint32_t r) { (void)r; return 0u; }
uint32_t CTIL_N(host_code_fault_retired)(void) { return 0u; }
uint64_t CTIL_N(host_code_fault_vreg_lo)(uint32_t r) { (void)r; return 0u; }
uint64_t CTIL_N(host_code_fault_vreg_hi)(uint32_t r) { (void)r; return 0u; }
void CTIL_N(host_code_fastmem_set)(uint8_t on) { (void)on; }
uint64_t CTIL_N(host_code_base)(void) { return (uint64_t)(uintptr_t)con_code_base(); }

uint32_t CTIL_N(host_code_commit)(const uint8_t *buf, uint32_t len)
{
	CON_CODE_OWN();
	uint32_t at = __atomic_load_n(&used, __ATOMIC_RELAXED); /* on 16 bytes, as unix.c counts it: the recompiler asks USED + LEN before it gives a block */
	uint32_t n;
	if ((uint64_t)at + len > CON_CODE_BYTES)
		return CODE_FULL;
	con_code_put(at, buf, len);
	n = __atomic_load_n(&con_prof_blocks_n, __ATOMIC_RELAXED);
	if (n < CON_PROF_BLOCKS) {
		con_prof_blocks[n].at = at;
		con_prof_blocks[n].len = len;
		__atomic_store_n(&con_prof_blocks_n, n + 1u, __ATOMIC_RELEASE);
	}
	__atomic_store_n(&used, (at + len + 15u) & ~15u, __ATOMIC_RELEASE);
	con_code_epoch_bump(1);
	return at;
}

uint64_t CTIL_N(host_code_stub)(const uint8_t *buf, uint32_t len)
{
	CON_CODE_OWN();
	uint32_t at = CON_CODE_BYTES + ((stubs + 15u) & ~15u);
	if ((uint64_t)at + len > CON_CODE_BYTES + CON_CODE_STUB_BYTES)
		CTIL_N(trap)("the code stubs are full", "host_code_stub");
	con_code_put(at, buf, len);
	stubs = at + len - CON_CODE_BYTES;
	con_code_epoch_bump(1);
	return (uint64_t)(uintptr_t)(con_code_base() + at);
}

/* ---- links between blocks: unix.c has the words of both structures, which the blocks' code reads ---- */

struct code_link {
	uint64_t entry, pc;
	uint32_t len, taken;
	uint64_t epoch;
};
_Static_assert(sizeof(struct code_link) == 32, "a link cell is 32 bytes");
#ifdef CON_CODE_LINKS_ALLOC
static struct code_link *links;
static struct code_link *con_links(void)
{
	struct code_link *t = __atomic_load_n(&links, __ATOMIC_ACQUIRE);
	if (!t) {
		CON_LINK_LOCK();
		t = __atomic_load_n(&links, __ATOMIC_RELAXED);
		if (!t) {
			t = (struct code_link *)CON_CODE_LINKS_ALLOC((uint32_t)(CON_CODE_LINKS * sizeof(struct code_link)));
			__atomic_store_n(&links, t, __ATOMIC_RELEASE);
		}
		CON_LINK_UNLOCK();
	}
	return t;
}
static struct code_link *con_links_now(void) { return __atomic_load_n(&links, __ATOMIC_ACQUIRE); }
#else
static struct code_link links[CON_CODE_LINKS];
static struct code_link *con_links(void) { return links; }
static struct code_link *con_links_now(void) { return links; }
#endif

#ifndef CTIL_ONE_THREAD
/* Host threads that have entered host_code_run_chain: with more than one, a filled cell keeps its target until
 * emptied (entry == CODE_FULL), matching unix.c's lock-free 0 -> 1 CAS rule on l->taken. */
static uint32_t code_runners;
static CTIL_THREAD_OWN uint8_t code_runner;
#endif

static CTIL_THREAD_OWN struct {
	uint32_t total, left;
	uint64_t last;
	uint32_t native, pending_cell;
	uint64_t pending_pc;
	uint32_t pending_gen, probed, inst, unused;
	uint64_t stamps;
	uint64_t ras;
} chain = { .pending_cell = CODE_FULL };
CTIL_CHAIN_LAYOUT(__typeof__(chain));

uint64_t CTIL_N(host_code_link_at)(uint32_t cell)
{
	CTIL_CHECK(cell < CON_CODE_LINKS, "link cell out of range", "CTIL_N(host_code_link_at)");
	return (uint64_t)(uintptr_t)&con_links()[cell];
}

void CTIL_N(host_code_link)(uint32_t cell, uint32_t entry, uint64_t pc, uint32_t len)
{
	struct code_link *l;
	uint64_t e;
	CTIL_CHECK(cell < CON_CODE_LINKS, "link cell out of range", "CTIL_N(host_code_link)");
	l = &con_links()[cell];
	if (entry == CODE_FULL) {
		__atomic_store_n(&l->entry, 0u, __ATOMIC_RELEASE);
		__atomic_store_n(&l->pc, pc, __ATOMIC_RELAXED);
		__atomic_store_n(&l->len, len, __ATOMIC_RELAXED);
		__atomic_store_n(&l->taken, 0u, __ATOMIC_RELEASE);
		return;
	}
	e = (uint64_t)(uintptr_t)(con_code_base() + entry);
#ifdef CTIL_ONE_THREAD
	l->taken = 1u;
	l->pc = pc;
	l->len = len;
	l->entry = e;
#else
	if (__atomic_load_n(&l->entry, __ATOMIC_ACQUIRE) == e)
		return;
	if (__atomic_load_n(&code_runners, __ATOMIC_ACQUIRE) > 1u) {
		uint32_t expected = 0u;
		if (__atomic_load_n(&l->taken, __ATOMIC_ACQUIRE))
			return;
		if (!__atomic_compare_exchange_n(&l->taken, &expected, 1u, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE))
			return;
		__atomic_store_n(&l->pc, pc, __ATOMIC_RELAXED);
		__atomic_store_n(&l->len, len, __ATOMIC_RELAXED);
		__atomic_store_n(&l->entry, e, __ATOMIC_RELEASE);
		return;
	}
	CON_LINK_LOCK();
	if (__atomic_load_n(&code_runners, __ATOMIC_RELAXED) > 1u) {
		uint32_t expected = 0u;
		CON_LINK_UNLOCK();
		if (!__atomic_compare_exchange_n(&l->taken, &expected, 1u, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE))
			return;
		__atomic_store_n(&l->pc, pc, __ATOMIC_RELAXED);
		__atomic_store_n(&l->len, len, __ATOMIC_RELAXED);
		__atomic_store_n(&l->entry, e, __ATOMIC_RELEASE);
		return;
	}
	__atomic_store_n(&l->taken, 1u, __ATOMIC_RELAXED);
	__atomic_store_n(&l->pc, pc, __ATOMIC_RELAXED);
	__atomic_store_n(&l->len, len, __ATOMIC_RELAXED);
	__atomic_store_n(&l->entry, e, __ATOMIC_RELEASE);
	CON_LINK_UNLOCK();
#endif
}

void CTIL_N(host_code_link_jmp)(uint32_t cell, uint32_t jmp_off, uint32_t miss_off,
                                uint32_t cmp_off, uint32_t chain_off, uint32_t max_need)
{
	(void)cell; (void)jmp_off; (void)miss_off; (void)cmp_off; (void)chain_off; (void)max_need;
}

/* the reference's mark of a cell whose exit probes: nothing to keep here */
void CTIL_N(host_code_link_probe_set)(uint32_t cell, uint8_t v) { (void)cell, (void)v; }

uint32_t CTIL_N(host_code_unlink)(uint64_t lo, uint64_t hi, uint32_t n)
{
	struct code_link *t = con_links_now();
	uint32_t c, k = 0;
	CTIL_CHECK(n <= CON_CODE_LINKS, "link cells out of range", "CTIL_N(host_code_unlink)");
	if (!t)
		return 0;
	for (c = 0; c < n; c++)
		if (__atomic_load_n(&t[c].entry, __ATOMIC_ACQUIRE)) {
			uint64_t pc = __atomic_load_n(&t[c].pc, __ATOMIC_RELAXED);
			if (pc >= lo && pc < hi) {
				CTIL_N(host_code_link)(c, CODE_FULL, 0, 0);
				k++;
			}
		}
	return k;
}

uint32_t CTIL_N(host_code_run)(uint32_t entry, void *cpu)
{
	CON_CODE_OWN();
	uint32_t (*block)(void *, uint8_t *) = (uint32_t (*)(void *, uint8_t *))(uintptr_t)(con_code_base() + entry);
	con_code_enter_sync();
	return block(cpu, CTIL_N(mem));
}

uint32_t CTIL_N(host_code_run_rsp)(uint32_t entry, void *cpu)
{
	CON_CODE_OWN();
	return CTIL_N(host_code_run)(entry, cpu);
}

uint32_t CTIL_N(host_code_run_vu)(uint32_t entry, void *cpu)
{
	CON_CODE_OWN();
	return CTIL_N(host_code_run)(entry, cpu);
}

uint32_t CTIL_N(host_code_run_chain)(uint32_t entry, void *cpu, uint32_t left)
{
	CON_CODE_OWN();
	uint32_t (*block)(void *, uint8_t *, void *) = (uint32_t (*)(void *, uint8_t *, void *))(uintptr_t)(con_code_base() + entry);
#ifndef CTIL_ONE_THREAD
	if (!code_runner) {
		CON_LINK_LOCK();
		__atomic_store_n(&code_runners, __atomic_load_n(&code_runners, __ATOMIC_RELAXED) + 1u, __ATOMIC_RELEASE);
		CON_LINK_UNLOCK();
		code_runner = 1u;
	}
#endif
	con_code_enter_sync();
	chain.total = chain.native = chain.probed = 0;
	chain.left = left;
	chain.last = 0;
	return block(cpu, CTIL_N(mem), &chain);
}

uint32_t CTIL_N(host_code_chain_probed)(void) { return chain.probed; }
uint32_t CTIL_N(host_code_chain_native)(void) { return chain.native; }

uint32_t CTIL_N(host_code_last_cell)(void)
{
	struct code_link *t = con_links_now();
	return (chain.last && t) ? (uint32_t)((struct code_link *)(uintptr_t)chain.last - t) : CODE_FULL;
}

void CTIL_N(host_rec_pending_set)(uint32_t cell, uint64_t pc, uint32_t gen)
{
	chain.pending_cell = cell;
	chain.pending_pc = pc;
	chain.pending_gen = gen;
}
uint32_t CTIL_N(host_rec_pending_cell)(void) { return chain.pending_cell; }
uint64_t CTIL_N(host_rec_pending_pc)(void) { return chain.pending_pc; }
uint32_t CTIL_N(host_rec_pending_gen)(void) { return chain.pending_gen; }
void CTIL_N(host_code_chain_ras_set)(uint64_t p) { chain.ras = p; }

/* ---- translation lock and per-thread run counters ---- */

uint8_t CTIL_N(host_rec_lock)(void) { return CON_REC_LOCK(); }
void CTIL_N(host_rec_unlock)(void) { CON_REC_UNLOCK(); }
CTIL_THREAD_OWN struct CTIL_N(rec_counts) CTIL_N(rec_counts_mine);
CTIL_THREAD_OWN struct CTIL_N(lcode_thread) CTIL_N(lcode_mine);
struct CTIL_N(rec_counts) *CTIL_N(rec_counts_here)(void)
{
	if (!CTIL_N(rec_counts_mine).joined)
		CTIL_N(rec_counts_join)();
	return &CTIL_N(rec_counts_mine);
}

/* the counters: each thread's own, and their sum; an ended thread's stay in it */
#ifndef CON_COUNTS_LOCK
#define CON_COUNTS_LOCK() ((void)0)
#define CON_COUNTS_UNLOCK() ((void)0)
#endif
static struct CTIL_N(rec_counts) *counts_all;
static uint64_t counts_gone[REC_COUNTS];

void CTIL_N(rec_counts_join)(void)
{
	struct CTIL_N(rec_counts) *c = &CTIL_N(rec_counts_mine);
	CON_COUNTS_LOCK();
	c->next = counts_all;
	counts_all = c;
	c->joined = 1;
	CON_COUNTS_UNLOCK();
}

/* the calling thread ends */
void con_counts_leave(void)
{
	struct CTIL_N(rec_counts) *c = &CTIL_N(rec_counts_mine), **q;
	int k;
	if (!c->joined)
		return;
	CON_COUNTS_LOCK();
	for (k = 0; k < REC_COUNTS; k++) {
		counts_gone[k] += __atomic_load_n(&c->n[k], __ATOMIC_RELAXED);
		__atomic_store_n(&c->n[k], 0u, __ATOMIC_RELAXED);
	}
	for (q = &counts_all; *q; q = &(*q)->next)
		if (*q == c) {
			*q = c->next;
			break;
		}
	c->next = NULL;
	c->joined = 0;
	CON_COUNTS_UNLOCK();
}

uint64_t CTIL_N(host_rec_count)(uint32_t k)
{
	const struct CTIL_N(rec_counts) *c;
	uint64_t n;
	CTIL_CHECK(k < REC_COUNTS, "counter out of range", "CTIL_N(host_rec_count)");
	CON_COUNTS_LOCK();
	n = counts_gone[k];
	for (c = counts_all; c; c = c->next)
		n += __atomic_load_n(&c->n[k], __ATOMIC_RELAXED);
	CON_COUNTS_UNLOCK();
	return n;
}

#endif
