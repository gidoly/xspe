/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * malloc.c: <stdlib.h>'s memory management ([C23] 7.24.3), xcc's C library.
 *
 * Size classes, no header on a small block. Memory comes in slabs of 64 KiB,
 * aligned to their size, from the program's page source (__xcc_pages, the
 * sys call map); a slab holds blocks of one class, and its first 16 bytes
 * say which and the slab's index, so free() finds both from a block's
 * address alone. A request above the largest class (16 KiB) has slabs of
 * its own, the size asked in their header.
 *
 * The state is tables, as ctil and xcc keep theirs: a slab is a u32 index
 * into g_malloc.page (its address in 64 KiB pages) and .slabs (how many it
 * spans), and a block is a u32 handle, its slab's index and its place in the
 * slab in 8-byte units. Index 0, handle 0 and class 0 are none. A class's
 * free blocks are a list of handles, each kept in the first 4 bytes of the
 * free block before it. A freed large block waits in .kept for a request it
 * fits (up to twice its size) while the kept ones span at most KEPT slabs
 * (16 MiB, what they keep resident); past that its pages go back to the page
 * source and its index to the unused ones. The page source never gives an
 * address twice: without the classes up to 16 KiB and the kept blocks, a
 * program that takes and frees middle-sized blocks by the million (xcc on
 * the nx kit's C) would use up its addresses.
 *
 * Its limits: XCC_MALLOC_SLABS slabs at once (a handle keeps 19 bits for the
 * index: 32 GiB of small slabs), 2^32 slabs in one block, addresses below
 * 2^48. A request past one, or one the page source refuses, gives NULL with
 * ENOMEM and a line on stderr that names the request and the limit.
 *
 * Why so: ctil asks for some 200,000 small blocks a run, frees a quarter
 * (tools/xcc/libc/README.md has the counts); a header of 16 bytes on a block
 * of 8, as other allocators keep, doubles what it uses. A block is aligned
 * as C asks for its size: 8 bytes up to 8, 16 above.
 *
 * Thread-safe via a 3-state futex mutex (0 unlocked, 1 locked uncontended,
 * 2 locked contended) with zero syscall overhead on the uncontended path.
 */
#include <errno.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <xcc/sys.h>

#define SLAB 65536u		/* a slab's size and alignment */
#define HEAD 16u		/* its header */
#define BIG 0xFFFFFFFFu		/* the class of a large block's slabs */
#define PLACE 13u		/* a handle's bits for a block's place in its slab, in 8-byte units */
#define PLACES ((1u << PLACE) - 1)
#ifndef XCC_MALLOC_SLABS
#define XCC_MALLOC_SLABS 524287	/* the last slab index, the 32 - PLACE bits a handle has for it */
#endif
#if XCC_MALLOC_SLABS < 1 || XCC_MALLOC_SLABS > 524287
#error "XCC_MALLOC_SLABS is the last slab index: from 1 to 524287 (2^19 - 1)"
#endif
#define KEPT 256u		/* the most slabs the kept large blocks span (16 MiB) */

/* the program's page source: n bytes (a multiple of SLAB) of zeros aligned
 * to SLAB, or NULL; and their return */
void *__xcc_pages(size_t n);
void __xcc_unpages(void *p, size_t n);

/* class 0 is none */
static const uint32_t class_size[] = {
	0, 8, 16, 32, 48, 64, 80, 96, 112, 128, 160, 192, 224, 256, 320, 384, 448,
	512, 640, 768, 896, 1024, 1280, 1536, 1792, 2048, 2560, 3072, 3584, 4096,
	5120, 6144, 7168, 8192, 10240, 12288, 16384
};
#define NCLASS (sizeof class_size / sizeof class_size[0])

/* a slab's first HEAD bytes */
struct slab {
	uint32_t cls;		/* the class, or BIG */
	uint32_t index;		/* the slab's index */
	uint64_t size;		/* BIG: the bytes asked; else unused */
};

static struct {
	uint32_t page[XCC_MALLOC_SLABS + 1];	/* each slab's address / SLAB; 0 for an unused index */
	uint32_t slabs[XCC_MALLOC_SLABS + 1];	/* the slabs it spans; for an unused index, the next one */
	uint32_t nslab;				/* the indices given so far, 1 to nslab */
	uint32_t unused;			/* an unused index below nslab, 0 for none */
	void *free[NCLASS];			/* each class's free blocks: direct intrusive LIFO pointer list */
	char *carve_cur[NCLASS];		/* next uncarved block pointer in the class's active slab */
	char *carve_end[NCLASS];		/* end of the class's active slab */
	uint32_t kept[KEPT + 1];		/* the kept large blocks' indices, 1 to nkept */
	uint32_t nkept;
	uint32_t kept_slabs;			/* the slabs they span */
} g_malloc;

/* Set to 1 with release semantics by pthread_create() before spawning the first child thread.
 * Single-threaded programs skip the futex mutex completely; multi-threaded programs take it. */
uint32_t __xcc_threaded;

static struct slab *
slab_at(uint32_t index)
{
	return (struct slab *)((uintptr_t)g_malloc.page[index] * SLAB);
}

static struct slab *
slab_of(void *p)
{
	return (struct slab *)((uintptr_t)p & ~(uintptr_t)(SLAB - 1));
}

/* O(1) size-to-class mapping matching class_size[1..NCLASS-1] for n <= 16384 */
static uint32_t
size_class(size_t n)
{
	if (n <= 128u)
		return n <= 8u ? 1u : (uint32_t)((n + 15u) >> 4) + 1u;
	if (n <= 1024u) {
		if (n <= 256u)
			return (uint32_t)((n + 31u) >> 5) + 5u;
		if (n <= 512u)
			return (uint32_t)((n + 63u) >> 6) + 9u;
		return (uint32_t)((n + 127u) >> 7) + 13u;
	}
	if (n <= 4096u) {
		if (n <= 2048u)
			return (uint32_t)((n + 255u) >> 8) + 17u;
		return (uint32_t)((n + 511u) >> 9) + 21u;
	}
	if (n <= 8192u)
		return (uint32_t)((n + 1023u) >> 10) + 25u;
	if (n <= 12288u)
		return n <= 10240u ? 34u : 35u;
	return 36u;
}

static size_t
put(char *b, size_t n, const char *s)
{
	while (*s)
		b[n++] = *s++;
	return n;
}

static size_t
put_u(char *b, size_t n, uint64_t v)
{
	char d[20];
	int k = 0;

	do
		d[k++] = (char)('0' + v % 10);
	while ((v /= 10) != 0);
	while (k > 0)
		b[n++] = d[--k];
	return n;
}

/* a request refused: ENOMEM, and on stderr the bytes asked, then why (what,
 * the limit's value, after) */
static void *
refuse(size_t asked, const char *what, uint64_t limit, const char *after)
{
	char b[256];
	size_t n = put(b, 0, "malloc: ");

	n = put_u(b, n, asked);
	n = put(b, n, " bytes asked, refused: ");
	n = put(b, n, what);
	n = put_u(b, n, limit);
	n = put(b, n, after);
	b[n++] = '\n';
	(void)__xcc_sys(XCC_SYS_WRITE, 2, (long long)(uintptr_t)b, (long long)n, 0, 0, 0);
	errno = ENOMEM;
	return NULL;
}

/* n slabs from the page source, their header written: the slab's index, or
 * 0 (refused) */
static uint32_t
slab_new(uint32_t n, uint32_t cls, size_t asked)
{
	uint32_t i;
	struct slab *s;

	if (g_malloc.unused == 0 && g_malloc.nslab == XCC_MALLOC_SLABS) {
		(void)refuse(asked, "the slab table holds ", XCC_MALLOC_SLABS,
		    " slabs, each one in use (XCC_MALLOC_SLABS)");
		return 0;
	}
	if ((s = __xcc_pages((size_t)n * SLAB)) == NULL) {
		(void)refuse(asked, "the page source (the sys call map) gave none of the ", (uint64_t)n * SLAB,
		    " bytes asked of it");
		return 0;
	}
	if ((uintptr_t)s / SLAB > UINT32_MAX) {
		__xcc_unpages(s, (size_t)n * SLAB);
		(void)refuse(asked, "the page source gave the address ", (uint64_t)(uintptr_t)s, ", at or past 2^48");
		return 0;
	}
	if ((i = g_malloc.unused) != 0)
		g_malloc.unused = g_malloc.slabs[i];
	else
		i = ++g_malloc.nslab;
	g_malloc.page[i] = (uint32_t)((uintptr_t)s / SLAB);
	g_malloc.slabs[i] = n;
	s->cls = cls;
	s->index = i;
	return i;
}

/* a kept large block of n to 2n slabs, taken from the list: its index, or 0 */
static uint32_t
kept_take(uint32_t n)
{
	uint32_t k, i;

	for (k = 1; k <= g_malloc.nkept; k++) {
		i = g_malloc.kept[k];
		if (g_malloc.slabs[i] >= n && g_malloc.slabs[i] <= 2 * (uint64_t)n) {
			g_malloc.kept[k] = g_malloc.kept[g_malloc.nkept];
			g_malloc.kept[g_malloc.nkept--] = 0;
			g_malloc.kept_slabs -= g_malloc.slabs[i];
			return i;
		}
	}
	return 0;
}

static uint32_t g_malloc_lock;

static void
malloc_lock(void)
{
	uint32_t c = 0;

	if (__atomic_compare_exchange_n(&g_malloc_lock, &c, 1u, 0, __ATOMIC_ACQUIRE, __ATOMIC_RELAXED))
		return;
	if (c != 2u)
		c = __atomic_exchange_n(&g_malloc_lock, 2u, __ATOMIC_ACQUIRE);
	while (c != 0u) {
		(void)__xcc_sys(XCC_SYS_FUTEX_WAIT, (long long)(uintptr_t)&g_malloc_lock, 2, 0, 0, 0, 0);
		c = __atomic_exchange_n(&g_malloc_lock, 2u, __ATOMIC_ACQUIRE);
	}
}

static void
malloc_unlock(void)
{
	if (__atomic_exchange_n(&g_malloc_lock, 0u, __ATOMIC_RELEASE) == 2u)
		(void)__xcc_sys(XCC_SYS_FUTEX_WAKE, (long long)(uintptr_t)&g_malloc_lock, 1, 0, 0, 0, 0);
}

static void *
malloc_slow_unlocked(size_t n)
{
	uint32_t c, i;
	uint32_t sz;
	char *cur;
	void *p;

	if (n > class_size[NCLASS - 1]) {
		struct slab *s;
		uint64_t whole;

		if (n > (uint64_t)UINT32_MAX * SLAB - HEAD)
			return refuse(n, "a block spans at most ", (uint64_t)UINT32_MAX * SLAB - HEAD,
			    " bytes (2^32 slabs of 64 KiB)");
		whole = ((uint64_t)n + HEAD + SLAB - 1) / SLAB;
		if ((i = kept_take((uint32_t)whole)) == 0 && (i = slab_new((uint32_t)whole, BIG, n)) == 0)
			return NULL;
		s = slab_at(i);
		s->cls = BIG;
		s->size = n;
		return (char *)s + HEAD;
	}
	c = size_class(n);
	if ((p = g_malloc.free[c]) != NULL) {
		g_malloc.free[c] = *(void **)p;
		return p;
	}
	sz = class_size[c];
	cur = g_malloc.carve_cur[c];
	if (cur == NULL || cur + sz > g_malloc.carve_end[c]) {
		struct slab *s;

		if ((i = slab_new(1, c, n)) == 0)
			return NULL;
		s = slab_at(i);
		cur = (char *)s + HEAD;
		g_malloc.carve_end[c] = (char *)s + SLAB;
	}
	g_malloc.carve_cur[c] = cur + sz;
	return cur;
}

void *
malloc(size_t n)
{
	void *p;

	if (!__xcc_threaded) {
		if (n <= 128u) {
			uint32_t c = n <= 8u ? 1u : (uint32_t)((n + 15u) >> 4) + 1u;

			p = g_malloc.free[c];
			if (p != NULL) {
				g_malloc.free[c] = *(void **)p;
				return p;
			}
			{
				char *cur = g_malloc.carve_cur[c];
				uint32_t sz = class_size[c];

				if (cur != NULL && cur + sz <= g_malloc.carve_end[c]) {
					g_malloc.carve_cur[c] = cur + sz;
					return cur;
				}
			}
		}
		return malloc_slow_unlocked(n);
	}
	malloc_lock();
	p = malloc_slow_unlocked(n);
	malloc_unlock();
	return p;
}

static void
free_big_unlocked(struct slab *s)
{
	uint32_t i = s->index;

	if (g_malloc.kept_slabs + g_malloc.slabs[i] <= KEPT) {
		g_malloc.kept[++g_malloc.nkept] = i;
		g_malloc.kept_slabs += g_malloc.slabs[i];
		return;
	}
	__xcc_unpages(s, (size_t)g_malloc.slabs[i] * SLAB);
	g_malloc.page[i] = 0;
	g_malloc.slabs[i] = g_malloc.unused;
	g_malloc.unused = i;
}

void
free(void *p)
{
	struct slab *s;
	uint32_t cls;

	if (p == NULL)
		return;
	if (!__xcc_threaded) {
		s = slab_of(p);
		cls = s->cls;
		if (cls != BIG) {
			*(void **)p = g_malloc.free[cls];
			g_malloc.free[cls] = p;
			return;
		}
		free_big_unlocked(s);
		return;
	}
	malloc_lock();
	s = slab_of(p);
	cls = s->cls;
	if (cls != BIG) {
		*(void **)p = g_malloc.free[cls];
		g_malloc.free[cls] = p;
	} else {
		free_big_unlocked(s);
	}
	malloc_unlock();
}

void *
calloc(size_t n, size_t m)
{
	void *p;

	if (m && n > SIZE_MAX / m) {
		errno = ENOMEM;
		return NULL;
	}
	p = malloc(n * m);
	if (p)
		memset(p, 0, n * m);
	return p;
}

/* the block itself while the new size fits its class (or its slabs) */
void *
realloc(void *p, size_t n)
{
	struct slab *s;
	size_t have;
	void *q;
	uint32_t mt;

	if (p == NULL)
		return malloc(n);
	if (n == 0) {
		/* C23 leaves it undefined; as glibc: freed, and no block */
		free(p);
		return NULL;
	}
	mt = __xcc_threaded;
	if (mt)
		malloc_lock();
	s = slab_of(p);
	if (s->cls == BIG) {
		have = s->size;
		if (n <= (size_t)g_malloc.slabs[s->index] * SLAB - HEAD && n > class_size[NCLASS - 1]) {
			s->size = n;
			if (mt)
				malloc_unlock();
			return p;
		}
	} else {
		have = class_size[s->cls];
		if (n <= have && n > class_size[s->cls - 1]) {
			if (mt)
				malloc_unlock();
			return p;
		}
	}
	q = malloc_slow_unlocked(n);
	if (mt)
		malloc_unlock();
	if (q == NULL)
		return NULL;
	memcpy(q, p, have < n ? have : n);
	free(p);
	return q;
}
