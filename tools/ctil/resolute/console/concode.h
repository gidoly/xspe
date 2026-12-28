/* concode.h - the recompiler's code region on a console (src/rec/hosts.lisp): the blocks and stubs placed in it, the
 * links between blocks and the counters, for one thread that runs blocks. SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included once, by the system's code file, after its header and chainrec.h, with:
 *
 *   CON_CODE_BYTES                        the blocks' bytes, the Lisp's +code-size+; CON_CODE_STUB_BYTES follow
 *   CON_CODE_LINKS                        the link cells, the Lisp's +code-links+
 *   uint8_t *con_code_base(void)          where the region runs
 *   void con_code_put(at, buf, n)         the N bytes of BUF at region offset AT, ready to run
 *   CON_COUNTS_LOCK(), CON_COUNTS_UNLOCK() optional, on a system with host threads, which call con_counts_leave()
 *                                         as they end
 *   CON_CODE_OWN()                        optional, on a system with host threads: the calling thread is the one
 *                                         that makes and runs blocks, or the run ends
 */
#ifndef CTIL_CONCODE_H
#define CTIL_CONCODE_H

#define CODE_FULL 0xFFFFFFFFu

static uint32_t used, resets, stubs;

/* Bounded block directory for offline/shutdown profiler attribution (sorted by AT between resets). */
enum { CON_PROF_BLOCKS = 16384u };
struct con_prof_block {
	uint32_t at, len;
};
static struct con_prof_block con_prof_blocks[CON_PROF_BLOCKS];
static uint32_t con_prof_blocks_n;

#ifndef CON_CODE_OWN
#define CON_CODE_OWN() ((void)0)
#endif

void CTIL_N(host_code_reset)(void)
{
	used = 0;
	con_prof_blocks_n = 0;
	resets++;
}

uint32_t CTIL_N(host_code_used)(void) { return used; }
uint32_t CTIL_N(host_code_resets)(void) { return resets; }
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
	uint32_t at = used; /* on 16 bytes, as unix.c counts it: the recompiler asks USED + LEN before it gives a block */
	if ((uint64_t)at + len > CON_CODE_BYTES)
		return CODE_FULL;
	con_code_put(at, buf, len);
	if (con_prof_blocks_n < CON_PROF_BLOCKS) {
		con_prof_blocks[con_prof_blocks_n].at = at;
		con_prof_blocks[con_prof_blocks_n].len = len;
		con_prof_blocks_n++;
	}
	used = (at + len + 15u) & ~15u;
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
	if (!links)
		links = (struct code_link *)CON_CODE_LINKS_ALLOC((uint32_t)(CON_CODE_LINKS * sizeof(struct code_link)));
	return links;
}
#else
static struct code_link links[CON_CODE_LINKS];
static struct code_link *con_links(void) { return links; }
#endif

static struct {
	uint32_t total, left;
	uint64_t last;
	uint32_t native, pending_cell;
	uint64_t pending_pc;
	uint32_t pending_gen, probed, inst, unused;
	uint64_t stamps;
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
	CTIL_CHECK(cell < CON_CODE_LINKS, "link cell out of range", "CTIL_N(host_code_link)");
	l = &con_links()[cell];
	l->entry = entry == CODE_FULL ? 0 : (uint64_t)(uintptr_t)(con_code_base() + entry);
	l->pc = pc;
	l->len = len;
	l->taken = entry != CODE_FULL;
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
	uint32_t c, k = 0;
	CTIL_CHECK(n <= CON_CODE_LINKS, "link cells out of range", "CTIL_N(host_code_unlink)");
#ifdef CON_CODE_LINKS_ALLOC
	if (!links)
		return 0;
#endif
	for (c = 0; c < n; c++)
		if (links[c].entry && links[c].pc >= lo && links[c].pc < hi) {
			CTIL_N(host_code_link)(c, CODE_FULL, 0, 0);
			k++;
		}
	return k;
}

uint32_t CTIL_N(host_code_run)(uint32_t entry, void *cpu)
{
	CON_CODE_OWN();
	uint32_t (*block)(void *, uint8_t *) = (uint32_t (*)(void *, uint8_t *))(uintptr_t)(con_code_base() + entry);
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
	chain.total = chain.native = chain.probed = 0;
	chain.left = left;
	chain.last = 0;
	return block(cpu, CTIL_N(mem), &chain);
}

uint32_t CTIL_N(host_code_chain_probed)(void) { return chain.probed; }
uint32_t CTIL_N(host_code_chain_native)(void) { return chain.native; }

uint32_t CTIL_N(host_code_last_cell)(void)
{
#ifdef CON_CODE_LINKS_ALLOC
	return (chain.last && links) ? (uint32_t)((struct code_link *)(uintptr_t)chain.last - links) : CODE_FULL;
#else
	return chain.last ? (uint32_t)((struct code_link *)(uintptr_t)chain.last - links) : CODE_FULL;
#endif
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

/* ---- one thread runs blocks: no translation lock ---- */

uint8_t CTIL_N(host_rec_lock)(void) { return 0; }
void CTIL_N(host_rec_unlock)(void) { }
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
	for (k = 0; k < REC_COUNTS; k++)
		counts_gone[k] += c->n[k];
	for (q = &counts_all; *q; q = &(*q)->next)
		if (*q == c) {
			*q = c->next;
			break;
		}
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
