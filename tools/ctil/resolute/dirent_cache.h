/* dirent_cache.h - bounded LRU directory entry cache for win32.c and unix.c.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Scans each directory once into a flat name arena and sorts in place, keeping
 * up to DIR_CACHE_SLOTS directories hot so recursive walks do not re-scan
 * parent folders. In-process directory mutations bump a generation counter,
 * and hits re-verify both generation and host directory modification stamp.
 */
#ifndef XSPE_DIRENT_CACHE_H
#define XSPE_DIRENT_CACHE_H

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#define DIR_CACHE_SLOTS 64u
#define DIR_CACHE_ISDIR UINT32_C(0x80000000)
#define DIR_CACHE_LEN_MASK UINT32_C(0x7fffffff)
#define DIR_CACHE_ENOENT (-1)

struct dir_cache_entry {
	uint32_t off;
	uint32_t flags; /* name_len | (is_dir ? DIR_CACHE_ISDIR : 0) */
};

struct dir_cache_slot {
	char *path;
	size_t path_len;
	uint64_t lru_tick;
	uint64_t gen;
	uint64_t stamp_sec;
	uint64_t stamp_nsec;
	uint32_t count;
	struct dir_cache_entry *entries;
	char *arena;
};

struct dir_cache_build {
	struct dir_cache_entry *entries;
	uint32_t count;
	uint32_t cap;
	char *arena;
	size_t arena_used;
	size_t arena_cap;
};

#ifdef _WIN32
static SRWLOCK dir_cache_lock = SRWLOCK_INIT;
#define dir_cache_acquire() AcquireSRWLockExclusive(&dir_cache_lock)
#define dir_cache_release() ReleaseSRWLockExclusive(&dir_cache_lock)
#else
static pthread_mutex_t dir_cache_lock = PTHREAD_MUTEX_INITIALIZER;
#define dir_cache_acquire() pthread_mutex_lock(&dir_cache_lock)
#define dir_cache_release() pthread_mutex_unlock(&dir_cache_lock)
#endif

static struct dir_cache_slot dir_cache[DIR_CACHE_SLOTS];
static uint64_t dir_cache_tick;
static uint64_t dir_cache_gen;

static void dir_cache_bump(void)
{
	dir_cache_acquire();
	dir_cache_gen++;
	dir_cache_release();
}

static void dir_cache_build_free(struct dir_cache_build *b)
{
	free(b->entries);
	free(b->arena);
	b->entries = NULL;
	b->arena = NULL;
	b->count = 0;
	b->cap = 0;
	b->arena_used = 0;
	b->arena_cap = 0;
}

static int dir_cache_push(struct dir_cache_build *b, const char *name, size_t nlen, int is_dir)
{
	size_t need;
	if (nlen > DIR_CACHE_LEN_MASK || b->count == UINT32_MAX || b->arena_used > SIZE_MAX - nlen - 1u)
		return 0;
	if (b->count == b->cap) {
		uint32_t ncap = b->cap ? b->cap * 2u : 64u;
		struct dir_cache_entry *ne;
		if (b->cap > UINT32_C(0x7fffffff) / (uint32_t)sizeof *ne)
			return 0;
		ne = (struct dir_cache_entry *)realloc(b->entries, (size_t)ncap * sizeof *ne);
		if (!ne)
			return 0;
		b->entries = ne;
		b->cap = ncap;
	}
	need = b->arena_used + nlen + 1u;
	if (need > b->arena_cap) {
		size_t ncap = b->arena_cap ? b->arena_cap : 1024u;
		char *na;
		while (ncap < need) {
			if (ncap > SIZE_MAX / 2u) {
				ncap = need;
				break;
			}
			ncap *= 2u;
		}
		na = (char *)realloc(b->arena, ncap);
		if (!na)
			return 0;
		b->arena = na;
		b->arena_cap = ncap;
	}
	if (b->arena_used > UINT32_MAX)
		return 0;
	memcpy(b->arena + b->arena_used, name, nlen);
	b->arena[b->arena_used + nlen] = 0;
	b->entries[b->count].off = (uint32_t)b->arena_used;
	b->entries[b->count].flags = (uint32_t)nlen | (is_dir ? DIR_CACHE_ISDIR : 0u);
	b->count++;
	b->arena_used = need;
	return 1;
}

static void dir_cache_sift(struct dir_cache_entry *e, uint32_t start, uint32_t end, const char *arena)
{
	uint32_t root = start;
	while (root < end / 2u) {
		uint32_t child = root * 2u + 1u;
		uint32_t swap = root;
		if (strcmp(arena + e[swap].off, arena + e[child].off) < 0)
			swap = child;
		if (child + 1u < end && strcmp(arena + e[swap].off, arena + e[child + 1u].off) < 0)
			swap = child + 1u;
		if (swap == root)
			return;
		{
			struct dir_cache_entry tmp = e[root];
			e[root] = e[swap];
			e[swap] = tmp;
		}
		root = swap;
	}
}

static void dir_cache_sort(struct dir_cache_entry *e, uint32_t n, const char *arena)
{
	uint32_t i;
	if (n < 2u)
		return;
	for (i = n / 2u; i > 0u; i--)
		dir_cache_sift(e, i - 1u, n, arena);
	for (i = n - 1u; i > 0u; i--) {
		struct dir_cache_entry tmp = e[0];
		e[0] = e[i];
		e[i] = tmp;
		dir_cache_sift(e, 0u, i, arena);
	}
}

static int32_t dir_cache_extract(const struct dir_cache_entry *entries, uint32_t count, const char *arena,
				 uint32_t index, uint32_t max, char *sbuf, size_t scap, char **hbuf, size_t *out_k)
{
	size_t k;
	int is_dir;
	*hbuf = NULL;
	*out_k = 0;
	if (index >= count)
		return DIR_CACHE_ENOENT;
	k = (size_t)(entries[index].flags & DIR_CACHE_LEN_MASK);
	is_dir = (entries[index].flags & DIR_CACHE_ISDIR) != 0;
	if (k > max)
		k = max;
	if (k > 0u) {
		const char *src = arena + entries[index].off;
		if (k <= scap) {
			memcpy(sbuf, src, k);
		} else {
			char *tmp = (char *)malloc(k);
			if (!tmp)
				return DIR_CACHE_ENOENT;
			memcpy(tmp, src, k);
			*hbuf = tmp;
		}
		*out_k = k;
	}
	return (int32_t)k + (is_dir ? 0x10000 : 0);
}

static int dir_cache_find_path(const char *p, size_t plen)
{
	uint32_t i;
	for (i = 0u; i < DIR_CACHE_SLOTS; i++) {
		if (dir_cache[i].path && dir_cache[i].path_len == plen && memcmp(dir_cache[i].path, p, plen) == 0)
			return (int)i;
	}
	return -1;
}

static int dir_cache_lookup(const char *p, size_t plen, uint64_t stamp_sec, uint64_t stamp_nsec, uint32_t index,
			    uint32_t max, char *sbuf, size_t scap, char **hbuf, size_t *out_k, int32_t *out_rc,
			    uint64_t *gen_out)
{
	int idx;
	dir_cache_acquire();
	*gen_out = dir_cache_gen;
	idx = dir_cache_find_path(p, plen);
	if (idx >= 0) {
		struct dir_cache_slot *s = &dir_cache[idx];
		if (s->gen == dir_cache_gen && s->stamp_sec == stamp_sec && s->stamp_nsec == stamp_nsec) {
			s->lru_tick = ++dir_cache_tick;
			*out_rc = dir_cache_extract(s->entries, s->count, s->arena, index, max, sbuf, scap, hbuf,
						    out_k);
			dir_cache_release();
			return 1;
		}
	}
	dir_cache_release();
	return 0;
}

static int32_t dir_cache_store(const char *p, size_t plen, uint64_t gen_snap, uint64_t stamp_sec, uint64_t stamp_nsec,
			       struct dir_cache_build *b, uint32_t index, uint32_t max, char *sbuf, size_t scap,
			       char **hbuf, size_t *out_k)
{
	int32_t rc = dir_cache_extract(b->entries, b->count, b->arena, index, max, sbuf, scap, hbuf, out_k);
	int idx;
	uint32_t i, vic = 0u;
	uint64_t min_tick = UINT64_MAX;
	dir_cache_acquire();
	if (dir_cache_gen != gen_snap) {
		dir_cache_release();
		dir_cache_build_free(b);
		return rc;
	}
	idx = dir_cache_find_path(p, plen);
	if (idx >= 0) {
		vic = (uint32_t)idx;
	} else {
		for (i = 0u; i < DIR_CACHE_SLOTS; i++) {
			if (!dir_cache[i].path) {
				vic = i;
				break;
			}
			if (dir_cache[i].lru_tick < min_tick) {
				min_tick = dir_cache[i].lru_tick;
				vic = i;
			}
		}
	}
	{
		struct dir_cache_slot *s = &dir_cache[vic];
		char *pcopy = (char *)malloc(plen + 1u);
		if (!pcopy) {
			dir_cache_release();
			dir_cache_build_free(b);
			return rc;
		}
		memcpy(pcopy, p, plen + 1u);
		free(s->path);
		free(s->entries);
		free(s->arena);
		s->path = pcopy;
		s->path_len = plen;
		s->lru_tick = ++dir_cache_tick;
		s->gen = gen_snap;
		s->stamp_sec = stamp_sec;
		s->stamp_nsec = stamp_nsec;
		s->count = b->count;
		s->entries = b->entries;
		s->arena = b->arena;
		b->entries = NULL;
		b->arena = NULL;
		b->count = 0;
		b->cap = 0;
		b->arena_used = 0;
		b->arena_cap = 0;
	}
	dir_cache_release();
	return rc;
}

#endif /* XSPE_DIRENT_CACHE_H */
