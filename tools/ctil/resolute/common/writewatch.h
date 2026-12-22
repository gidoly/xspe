/* writewatch.h - OS dirty-page tracking (Win32 GetWriteWatch + portable Unix fallback).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Provides a page-aligned anonymous RW memory region with OS-level CPU write tracking:
 *   - Win32: VirtualAlloc(..., MEM_RESERVE | MEM_COMMIT | MEM_WRITE_WATCH, PAGE_READWRITE),
 *            GetWriteWatch(), ResetWriteWatch(), VirtualFree(..., MEM_RELEASE).
 *            Falls back gracefully to plain VirtualAlloc (supported == 0) if MEM_WRITE_WATCH
 *            is unavailable.
 *   - Unix:  mmap(..., PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0),
 *            munmap() with supported == 0 so callers cleanly fall back without Linux-only
 *            dependencies on BSD/macOS.
 *
 * Intended for guest memory pools (texcache / cbuf / host-imported GPU buffers) to query
 * which host pages the CPU wrote since the last sync without full-pool hashing, per-word
 * scanning, or VEH write-fault overhead.
 */
#ifndef CTIL_COMMON_WRITEWATCH_H
#define CTIL_COMMON_WRITEWATCH_H

#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#if defined(_WIN32)
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#ifndef MEM_WRITE_WATCH
#define MEM_WRITE_WATCH 0x00200000u
#endif
#ifndef WRITE_WATCH_FLAG_RESET
#define WRITE_WATCH_FLAG_RESET 0x01u
#endif
#else
#include <sys/mman.h>
#include <unistd.h>
#if defined(MAP_ANONYMOUS)
#define CTIL_WW_MAP_ANON MAP_ANONYMOUS
#elif defined(MAP_ANON)
#define CTIL_WW_MAP_ANON MAP_ANON
#else
#error "writewatch.h: neither MAP_ANONYMOUS nor MAP_ANON is defined"
#endif
#endif

#if defined(__GNUC__) || defined(__clang__)
#define CTIL_WW_FN static inline __attribute__((unused))
#else
#define CTIL_WW_FN static inline
#endif

#define CTIL_WW_OK           0  /* success; all dirty pages in range fit in out_page_indices */
#define CTIL_WW_MORE         1  /* success, truncated: more dirty pages remain in range */
#define CTIL_WW_UNSUPPORTED -1  /* OS write-watch unavailable on this mapping; caller must fall back */
#define CTIL_WW_ERR         -2  /* invalid argument or OS call failure */

#define CTIL_WW_STACK_ADDRS  256u

typedef struct ctil_ww {
	uint8_t *base;
	size_t   size;       /* page-rounded allocation size in bytes */
	size_t   page_size;  /* OS page size in bytes (power of two) */
	size_t   num_pages;  /* size / page_size */
	int      supported;  /* 1 if OS write-watch is active, 0 on fallback */
} ctil_ww_t;

CTIL_WW_FN size_t ctil_ww_os_page_size(void)
{
#if defined(_WIN32)
	SYSTEM_INFO si;
	GetSystemInfo(&si);
	return si.dwPageSize ? (size_t)si.dwPageSize : 4096u;
#else
	long ps = sysconf(_SC_PAGESIZE);
	return (ps > 0) ? (size_t)ps : 4096u;
#endif
}

CTIL_WW_FN size_t ctil_ww_page_size(const ctil_ww_t *ww)
{
	return ww ? ww->page_size : 0u;
}

CTIL_WW_FN int ctil_ww_supported(const ctil_ww_t *ww)
{
	return (ww && ww->base && ww->supported) ? 1 : 0;
}

CTIL_WW_FN int ctil_ww_alloc(size_t size, ctil_ww_t *out)
{
	size_t ps, rounded;
	void *p;
	int sup = 0;

	if (!out)
		return CTIL_WW_ERR;
	memset(out, 0, sizeof(*out));
	if (size == 0u)
		return CTIL_WW_ERR;

	ps = ctil_ww_os_page_size();
	if (ps == 0u || (ps & (ps - 1u)) != 0u)
		ps = 4096u;
	if (size > SIZE_MAX - (ps - 1u))
		return CTIL_WW_ERR;
	rounded = (size + ps - 1u) & ~(ps - 1u);

#if defined(_WIN32)
	p = VirtualAlloc(NULL, (SIZE_T)rounded,
	                 MEM_RESERVE | MEM_COMMIT | MEM_WRITE_WATCH,
	                 PAGE_READWRITE);
	if (p) {
		sup = 1;
	} else {
		p = VirtualAlloc(NULL, (SIZE_T)rounded,
		                 MEM_RESERVE | MEM_COMMIT,
		                 PAGE_READWRITE);
		if (!p)
			return CTIL_WW_ERR;
		sup = 0;
	}
#else
	p = mmap(NULL, rounded, PROT_READ | PROT_WRITE,
	         MAP_PRIVATE | CTIL_WW_MAP_ANON, -1, 0);
	if (p == MAP_FAILED)
		return CTIL_WW_ERR;
	sup = 0;
#endif

	out->base = (uint8_t *)p;
	out->size = rounded;
	out->page_size = ps;
	out->num_pages = rounded / ps;
	out->supported = sup;
	return CTIL_WW_OK;
}

CTIL_WW_FN void ctil_ww_free(ctil_ww_t *ww)
{
	if (!ww)
		return;
	if (ww->base) {
#if defined(_WIN32)
		VirtualFree(ww->base, 0, MEM_RELEASE);
#else
		if (ww->size)
			munmap(ww->base, ww->size);
#endif
	}
	memset(ww, 0, sizeof(*ww));
}

CTIL_WW_FN int ctil_ww_reset(ctil_ww_t *ww, size_t offset, size_t len)
{
	if (!ww || !ww->base || ww->page_size == 0u)
		return CTIL_WW_ERR;
	if (offset > ww->size || len > ww->size - offset)
		return CTIL_WW_ERR;
	if (len == 0u || !ww->supported)
		return CTIL_WW_OK;

#if defined(_WIN32)
	{
		size_t ps = ww->page_size;
		size_t start = offset & ~(ps - 1u);
		size_t end_unaligned = offset + len;
		size_t rem = end_unaligned & (ps - 1u);
		size_t end = rem ? (end_unaligned + (ps - rem)) : end_unaligned;
		if (end > ww->size)
			end = ww->size;
		if (ResetWriteWatch(ww->base + start, (SIZE_T)(end - start)) != 0u)
			return CTIL_WW_ERR;
	}
#endif
	return CTIL_WW_OK;
}

/* Pre-fault demand-zero pages in [offset, offset + len) and clear their
 * write-watch bits. On Win32, first-touching a demand-zero MEM_WRITE_WATCH
 * page (even via a read) faults in a physical zero page and sets the dirty
 * bit; calling ctil_ww_prefault once guarantees subsequent reads never
 * report false-positive dirty pages. */
CTIL_WW_FN int ctil_ww_prefault(ctil_ww_t *ww, size_t offset, size_t len)
{
	size_t ps, start, end, pos;
	volatile uint8_t *vmem;
	uint8_t sink = 0u;
	if (!ww || !ww->base || ww->page_size == 0u)
		return CTIL_WW_ERR;
	if (offset > ww->size || len > ww->size - offset)
		return CTIL_WW_ERR;
	if (len == 0u)
		return CTIL_WW_OK;
	ps = ww->page_size;
	start = offset & ~(ps - 1u);
	end = offset + len;
	if ((end & (ps - 1u)) != 0u)
		end += ps - (end & (ps - 1u));
	if (end > ww->size)
		end = ww->size;
	vmem = (volatile uint8_t *)ww->base;
	for (pos = start; pos < end; pos += ps)
		sink ^= vmem[pos];
	(void)sink;
	return ctil_ww_reset(ww, start, end - start);
}

#if defined(_WIN32)
CTIL_WW_FN size_t ctil_ww_sort_dedup(size_t *arr, size_t n)
{
	size_t h = 1u, i, j, out;
	if (n <= 1u)
		return n;
	while (h < n / 3u)
		h = h * 3u + 1u;
	while (h >= 1u) {
		for (i = h; i < n; i++) {
			size_t v = arr[i];
			j = i;
			while (j >= h && arr[j - h] > v) {
				arr[j] = arr[j - h];
				j -= h;
			}
			arr[j] = v;
		}
		h /= 3u;
	}
	out = 1u;
	for (i = 1u; i < n; i++) {
		if (arr[i] != arr[out - 1u])
			arr[out++] = arr[i];
	}
	return out;
}
#endif

CTIL_WW_FN int ctil_ww_query(ctil_ww_t *ww, size_t offset, size_t len,
                             size_t *out_page_indices, size_t max_pages,
                             size_t *out_count, int reset_after)
{
	if (out_count)
		*out_count = 0u;
	if (!ww || !ww->base || ww->page_size == 0u || !out_count)
		return CTIL_WW_ERR;
	if (max_pages > 0u && !out_page_indices)
		return CTIL_WW_ERR;
	if (offset > ww->size || len > ww->size - offset)
		return CTIL_WW_ERR;
	if (!ww->supported)
		return CTIL_WW_UNSUPPORTED;
	if (len == 0u)
		return CTIL_WW_OK;

#if defined(_WIN32)
	{
		size_t ps = ww->page_size;
		size_t start = offset & ~(ps - 1u);
		size_t end_unaligned = offset + len;
		size_t rem = end_unaligned & (ps - 1u);
		size_t end = rem ? (end_unaligned + (ps - rem)) : end_unaligned;
		size_t q_len, range_pages, fetch_cap;
		PVOID stack_addrs[CTIL_WW_STACK_ADDRS];
		PVOID *addrs = stack_addrs;
		ULONG_PTR cnt;
		DWORD gran = 0u;
		DWORD flags = reset_after ? (DWORD)WRITE_WATCH_FLAG_RESET : 0u;
		int more = 0;
		size_t emitted = 0u, i;

		if (end > ww->size)
			end = ww->size;
		q_len = end - start;
		range_pages = q_len / ps;
		if (range_pages == 0u)
			return CTIL_WW_OK;

		if (max_pages == 0u) {
			PVOID peek_addr = NULL;
			ULONG_PTR peek_cnt = 1u;
			if (GetWriteWatch(0u, ww->base + start, (SIZE_T)q_len,
			                  &peek_addr, &peek_cnt, &gran) != 0u)
				return CTIL_WW_ERR;
			return (peek_cnt > 0u) ? CTIL_WW_MORE : CTIL_WW_OK;
		}

		if (reset_after) {
			fetch_cap = (max_pages < range_pages) ? max_pages : range_pages;
		} else {
			fetch_cap = (max_pages < range_pages) ? (max_pages + 1u) : range_pages;
		}

		if (fetch_cap > CTIL_WW_STACK_ADDRS) {
			addrs = (PVOID *)malloc(fetch_cap * sizeof(PVOID));
			if (!addrs)
				return CTIL_WW_ERR;
		}

		cnt = (ULONG_PTR)fetch_cap;
		if (GetWriteWatch(flags, ww->base + start, (SIZE_T)q_len,
		                  addrs, &cnt, &gran) != 0u) {
			if (addrs != stack_addrs)
				free(addrs);
			return CTIL_WW_ERR;
		}

		if (reset_after) {
			if ((size_t)cnt == max_pages && max_pages < range_pages) {
				PVOID peek_addr = NULL;
				ULONG_PTR peek_cnt = 1u;
				if (GetWriteWatch(0u, ww->base + start, (SIZE_T)q_len,
				                  &peek_addr, &peek_cnt, &gran) != 0u) {
					if (addrs != stack_addrs)
						free(addrs);
					return CTIL_WW_ERR;
				}
				more = (peek_cnt > 0u) ? 1 : 0;
			}
		} else {
			if ((size_t)cnt > max_pages) {
				more = 1;
				cnt = (ULONG_PTR)max_pages;
			}
		}

		for (i = 0u; i < (size_t)cnt; i++) {
			uintptr_t addr = (uintptr_t)addrs[i];
			uintptr_t base = (uintptr_t)ww->base;
			if (addr >= base) {
				size_t pg = (size_t)((addr - base) / ps);
				if (pg < ww->num_pages)
					out_page_indices[emitted++] = pg;
			}
		}

		if (addrs != stack_addrs)
			free(addrs);

		emitted = ctil_ww_sort_dedup(out_page_indices, emitted);
		*out_count = emitted;
		return more ? CTIL_WW_MORE : CTIL_WW_OK;
	}
#else
	(void)out_page_indices;
	(void)max_pages;
	(void)reset_after;
	return CTIL_WW_UNSUPPORTED;
#endif
}

#endif /* CTIL_COMMON_WRITEWATCH_H */
