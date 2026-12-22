/* filerd_xform.h - lazy fault-handler page-transform & OS-evictable page regions.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Maps file-backed regions into guest RAM with zero upfront decryption/decompression cost:
 *   1. Registered pages start inaccessible (PAGE_NOACCESS on Win32, PROT_NONE on Unix).
 *   2. On first access fault, the fault handler (mem_veh on Win32, SA_SIGINFO SIGSEGV/SIGBUS on Unix)
 *      commits/unprotects the single faulting page, reads raw bytes from the backing file at
 *      file_off + (page - base), invokes the registered per-page transform callback, sets the page
 *      to READONLY (if a write-fault hook is registered) or READWRITE, and resumes execution.
 *   3. Clean transformed pages can be evicted back to the OS via filerd_xform_evict()
 *      (MEM_RESET + PAGE_NOACCESS on Win32; MADV_DONTNEED + PROT_NONE on Unix) so the OS never OOMs;
 *      subsequent accesses transparently re-fault and re-transform the page.
 *
 * Fault-handler invariants:
 *   - Fixed table of FILERD_XFORM_MAX_REGIONS (64) active regions.
 *   - Zero dynamic allocation (no malloc/free) and zero stdio inside the fault handler.
 *   - Async-signal-safe on Unix (atomic spinlock, pread, mprotect, pure-C transform callback);
 *     chains to any previously installed SIGSEGV/SIGBUS handler for addresses outside registered regions.
 *   - VEH-safe on Win32 (SRWLOCK, ReadFile, VirtualQuery/VirtualAlloc/VirtualProtect).
 */
#ifndef CTIL_FILERD_XFORM_H
#define CTIL_FILERD_XFORM_H

#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#if defined(_WIN32)
#include <windows.h>
#ifndef MEM_RESET
#define MEM_RESET 0x00080000u
#endif
typedef HANDLE filerd_xform_file_t;
#else
#include <errno.h>
#include <signal.h>
#include <sys/mman.h>
#include <unistd.h>
typedef int filerd_xform_file_t;
#endif

#define FILERD_XFORM_MAX_REGIONS 64u
#define FILERD_XFORM_MAX_PAGESZ  65536u
#define FILERD_XFORM_INLINE_BYTES 64u /* 256 pages (1 MiB @ 4 KiB) without heap allocation */

/* Page states (2 bits per page):
 *   0 (COLD)  : inaccessible (PAGE_NOACCESS / PROT_NONE), not yet faulted or evicted.
 *   1 (CLEAN) : populated by read_fn, no guest writes recorded; eligible for OS eviction.
 *   2 (DIRTY) : write_fn fired after a guest write; preserved across filerd_xform_evict(). */
#define FX_PG_COLD  0u
#define FX_PG_CLEAN 1u
#define FX_PG_DIRTY 2u

typedef int (*filerd_xform_read_fn)(uint8_t *page_dst, const uint8_t *raw_src,
                                    uint64_t file_off, uint32_t page_len, void *ctx);

typedef int (*filerd_xform_write_fn)(uint8_t *page_ptr, uint64_t file_off,
                                     uint32_t page_len, void *ctx);

struct filerd_xform_region {
	int active;
	uint8_t *base;
	size_t len;
	size_t npages;
	filerd_xform_file_t file;
	uint64_t file_off;
	uint64_t file_len; /* 0 = read until actual OS EOF */
	filerd_xform_read_fn read_fn;
	filerd_xform_write_fn write_fn;
	void *ctx;
	uint8_t *pg_state;
	int pg_state_heap;
	uint8_t inline_state[FILERD_XFORM_INLINE_BYTES];
};

#if defined(__GNUC__) || defined(__clang__)
#define FX_MAYBE_UNUSED __attribute__((unused))
#else
#define FX_MAYBE_UNUSED
#endif

static struct filerd_xform_region fx_regions[FILERD_XFORM_MAX_REGIONS];
static uint8_t fx_raw_buf[FILERD_XFORM_MAX_PAGESZ];
static size_t fx_cached_pagesz;

#if defined(_WIN32)
static SRWLOCK fx_lock = SRWLOCK_INIT;
#ifndef FILERD_XFORM_EXTERNAL_VEH
static PVOID fx_veh_handle;
#endif
static inline void fx_lock_acquire(void) { AcquireSRWLockExclusive(&fx_lock); }
static inline void fx_lock_release(void) { ReleaseSRWLockExclusive(&fx_lock); }
#else
static volatile int fx_spin;
static int fx_sig_installed;
static struct sigaction fx_old_segv;
#if defined(SIGBUS)
static struct sigaction fx_old_bus;
#endif
static inline void fx_lock_acquire(void)
{
	while (__atomic_test_and_set(&fx_spin, __ATOMIC_ACQUIRE)) {
	}
}
static inline void fx_lock_release(void)
{
	__atomic_clear(&fx_spin, __ATOMIC_RELEASE);
}
#endif

static inline size_t filerd_xform_pagesize(void)
{
	if (!fx_cached_pagesz) {
#if defined(_WIN32)
		SYSTEM_INFO si;
		GetSystemInfo(&si);
		fx_cached_pagesz = si.dwPageSize ? (size_t)si.dwPageSize : 4096u;
#else
		long v = sysconf(_SC_PAGESIZE);
		fx_cached_pagesz = v > 0 ? (size_t)v : 4096u;
#endif
	}
	return fx_cached_pagesz;
}

static inline unsigned fx_pg_get(const struct filerd_xform_region *r, size_t idx)
{
	return (unsigned)((r->pg_state[idx >> 2] >> ((idx & 3u) * 2u)) & 3u);
}

static inline void fx_pg_set(struct filerd_xform_region *r, size_t idx, unsigned st)
{
	unsigned shift = (unsigned)((idx & 3u) * 2u);
	r->pg_state[idx >> 2] = (uint8_t)((r->pg_state[idx >> 2] & ~(3u << shift)) | ((st & 3u) << shift));
}

static inline int64_t fx_read_raw(filerd_xform_file_t file, uint8_t *dst, uint32_t len, uint64_t off)
{
	if (len == 0)
		return 0;
#if defined(_WIN32)
	{
		OVERLAPPED ov;
		DWORD got = 0;
		memset(&ov, 0, sizeof ov);
		ov.Offset = (DWORD)(off & 0xFFFFFFFFu);
		ov.OffsetHigh = (DWORD)(off >> 32);
		if (!ReadFile(file, dst, len, &got, &ov)) {
			DWORD err = GetLastError();
			if (err == ERROR_HANDLE_EOF)
				return 0;
			if (err == ERROR_IO_PENDING) {
				if (!GetOverlappedResult(file, &ov, &got, TRUE))
					return GetLastError() == ERROR_HANDLE_EOF ? 0 : -1;
				return (int64_t)got;
			}
			return -1;
		}
		return (int64_t)got;
	}
#else
	{
		size_t done = 0;
		while (done < len) {
			ssize_t k = pread(file, dst + done, len - done, (off_t)(off + done));
			if (k < 0) {
				if (errno == EINTR)
					continue;
				return done > 0 ? (int64_t)done : -1;
			}
			if (k == 0)
				break;
			done += (size_t)k;
		}
		return (int64_t)done;
	}
#endif
}

static inline int fx_make_page_rw(uint8_t *pg, size_t ps)
{
#if defined(_WIN32)
#ifdef FILERD_XFORM_COMMIT_PAGE
	(void)ps;
	return FILERD_XFORM_COMMIT_PAGE((uintptr_t)pg);
#else
	MEMORY_BASIC_INFORMATION mbi;
	if (!VirtualQuery(pg, &mbi, sizeof mbi))
		return 0;
	if (mbi.State == MEM_COMMIT) {
		DWORD old_prot = 0;
		if ((mbi.Protect & 0xFFu) == PAGE_READWRITE)
			return 1;
		return VirtualProtect(pg, ps, PAGE_READWRITE, &old_prot) != 0;
	}
	if (mbi.State == MEM_RESERVE)
		return VirtualAlloc(pg, ps, MEM_COMMIT, PAGE_READWRITE) != NULL;
	return 0;
#endif
#else
	return mprotect(pg, ps, PROT_READ | PROT_WRITE) == 0;
#endif
}

static inline int fx_set_page_prot(uint8_t *pg, size_t ps, int writable, int readable)
{
#if defined(_WIN32)
	DWORD prot = !readable ? PAGE_NOACCESS : (writable ? PAGE_READWRITE : PAGE_READONLY);
	DWORD old_prot = 0;
	return VirtualProtect(pg, ps, prot, &old_prot) != 0;
#else
	int prot = !readable ? PROT_NONE : (writable ? (PROT_READ | PROT_WRITE) : PROT_READ);
	return mprotect(pg, ps, prot) == 0;
#endif
}

/* Fault handler core (zero malloc, zero stdio, async-signal-safe on Unix, VEH-safe on Win32).
 * Returns 1 if the fault was handled and the instruction should resume, 0 otherwise. */
static inline int filerd_xform_handle_fault(uintptr_t addr, int is_write)
{
	size_t ps = fx_cached_pagesz;
	int handled = 0;
	if (!ps)
		return 0;

	fx_lock_acquire();
	for (unsigned i = 0; i < FILERD_XFORM_MAX_REGIONS; i++) {
		struct filerd_xform_region *r = &fx_regions[i];
		uintptr_t lo, hi;
		size_t idx;
		uint8_t *pg;
		uint64_t foff;
		unsigned st;
		if (!r->active)
			continue;
		lo = (uintptr_t)r->base;
		hi = lo + r->len;
		if (addr < lo || addr >= hi)
			continue;

		idx = (size_t)((addr - lo) / ps);
		pg = r->base + idx * ps;
		foff = r->file_off + (uint64_t)idx * (uint64_t)ps;
		st = fx_pg_get(r, idx);

		if (st == FX_PG_COLD) {
			size_t avail = ps;
			int64_t got;
			if (r->file_len > 0) {
				uint64_t rel = (uint64_t)idx * (uint64_t)ps;
				if (rel >= r->file_len)
					avail = 0;
				else if (r->file_len - rel < avail)
					avail = (size_t)(r->file_len - rel);
			}
			if (!fx_make_page_rw(pg, ps))
				break;
			got = fx_read_raw(r->file, fx_raw_buf, (uint32_t)avail, foff);
			if (got < 0) {
				(void)fx_set_page_prot(pg, ps, 0, 0);
				break;
			}
			if ((size_t)got < ps)
				memset(fx_raw_buf + (size_t)got, 0, ps - (size_t)got);
			if ((size_t)got < ps)
				memset(pg + (size_t)got, 0, ps - (size_t)got);
			if (r->read_fn) {
				if (r->read_fn(pg, fx_raw_buf, foff, (uint32_t)got, r->ctx) != 0) {
					(void)fx_set_page_prot(pg, ps, 0, 0);
					break;
				}
			} else if (got > 0) {
				memcpy(pg, fx_raw_buf, (size_t)got);
			}
			if (r->write_fn) {
				if (!fx_set_page_prot(pg, ps, 0, 1))
					break;
			}
			fx_pg_set(r, idx, FX_PG_CLEAN);
			handled = 1;
		} else if (st == FX_PG_CLEAN) {
			if (!r->write_fn) {
				/* Another thread already populated and left the page READWRITE */
				handled = 1;
			} else if (is_write == 0) {
				/* Racing read fault after another thread populated the page as READONLY */
				handled = 1;
			} else {
				/* Write fault on a clean READONLY page: upgrade to RW and fire write hook */
				uint32_t plen = (uint32_t)ps;
				if (r->file_len > 0) {
					uint64_t rel = (uint64_t)idx * (uint64_t)ps;
					if (rel >= r->file_len)
						plen = 0;
					else if (r->file_len - rel < plen)
						plen = (uint32_t)(r->file_len - rel);
				}
				if (!fx_set_page_prot(pg, ps, 1, 1))
					break;
				if (r->write_fn(pg, foff, plen, r->ctx) != 0) {
					(void)fx_set_page_prot(pg, ps, 0, 1);
					break;
				}
				fx_pg_set(r, idx, FX_PG_DIRTY);
				handled = 1;
			}
		} else {
			/* FX_PG_DIRTY: already populated and writable (racing fault from another thread) */
			handled = 1;
		}
		break;
	}
	fx_lock_release();
	return handled;
}

#if defined(_WIN32)
static inline int filerd_xform_veh_try(EXCEPTION_POINTERS *ep)
{
	if (ep->ExceptionRecord->ExceptionCode == EXCEPTION_ACCESS_VIOLATION &&
	    ep->ExceptionRecord->NumberParameters >= 2) {
		uintptr_t addr = (uintptr_t)ep->ExceptionRecord->ExceptionInformation[1];
		int is_write = ep->ExceptionRecord->ExceptionInformation[0] == 1 ? 1 : 0;
		return filerd_xform_handle_fault(addr, is_write);
	}
	return 0;
}

#ifndef FILERD_XFORM_EXTERNAL_VEH
static FX_MAYBE_UNUSED LONG CALLBACK fx_standalone_veh(EXCEPTION_POINTERS *ep)
{
	if (filerd_xform_veh_try(ep))
		return EXCEPTION_CONTINUE_EXECUTION;
	return EXCEPTION_CONTINUE_SEARCH;
}
#endif
#else
static FX_MAYBE_UNUSED void fx_sig_handler(int sig, siginfo_t *info, void *uctx)
{
	struct sigaction *old_sa;
	if (info && filerd_xform_handle_fault((uintptr_t)info->si_addr, -1))
		return;

#if defined(SIGBUS)
	old_sa = (sig == SIGBUS) ? &fx_old_bus : &fx_old_segv;
#else
	old_sa = &fx_old_segv;
#endif
	if ((old_sa->sa_flags & SA_SIGINFO) && old_sa->sa_sigaction) {
		old_sa->sa_sigaction(sig, info, uctx);
		return;
	}
	if (old_sa->sa_handler == SIG_IGN)
		return;
	if (old_sa->sa_handler != SIG_DFL && old_sa->sa_handler != NULL) {
		old_sa->sa_handler(sig);
		return;
	}
	{
		struct sigaction dfl;
		memset(&dfl, 0, sizeof dfl);
		dfl.sa_handler = SIG_DFL;
		sigemptyset(&dfl.sa_mask);
		(void)sigaction(sig, &dfl, NULL);
	}
}
#endif

static inline int fx_ensure_handler(void)
{
#if defined(_WIN32)
#ifndef FILERD_XFORM_EXTERNAL_VEH
	if (!fx_veh_handle) {
		fx_veh_handle = AddVectoredExceptionHandler(1, fx_standalone_veh);
		if (!fx_veh_handle)
			return -1;
	}
#endif
	return 0;
#else
	if (!fx_sig_installed) {
		struct sigaction sa;
		memset(&sa, 0, sizeof sa);
		sa.sa_sigaction = fx_sig_handler;
		sa.sa_flags = SA_SIGINFO;
		sigemptyset(&sa.sa_mask);
		if (sigaction(SIGSEGV, &sa, &fx_old_segv) != 0)
			return -1;
#if defined(SIGBUS)
		if (sigaction(SIGBUS, &sa, &fx_old_bus) != 0) {
			(void)sigaction(SIGSEGV, &fx_old_segv, NULL);
			return -1;
		}
#endif
		fx_sig_installed = 1;
	}
	return 0;
#endif
}

/* Protect [base, base+len) to inaccessible (NOACCESS / PROT_NONE).
 * On Win32, MEM_RESERVE subranges are already inaccessible and left uncommitted;
 * only MEM_COMMIT subranges are protected to PAGE_NOACCESS. */
static inline int fx_protect_none_range(uint8_t *base, size_t len)
{
#if defined(_WIN32)
	uintptr_t cur = (uintptr_t)base;
	uintptr_t end = cur + len;
	while (cur < end) {
		MEMORY_BASIC_INFORMATION mbi;
		uintptr_t next;
		if (!VirtualQuery((void *)cur, &mbi, sizeof mbi))
			return -1;
		next = (uintptr_t)mbi.BaseAddress + mbi.RegionSize;
		if (next > end)
			next = end;
		if (mbi.State == MEM_COMMIT) {
			DWORD old_prot = 0;
			if (!VirtualProtect((void *)cur, (SIZE_T)(next - cur), PAGE_NOACCESS, &old_prot))
				return -1;
		}
		cur = next > cur ? next : cur + 4096u;
	}
	return 0;
#else
	return mprotect(base, len, PROT_NONE) == 0 ? 0 : -1;
#endif
}

static inline void fx_restore_rw_range(uint8_t *base, size_t len)
{
#if defined(_WIN32)
	uintptr_t cur = (uintptr_t)base;
	uintptr_t end = cur + len;
	while (cur < end) {
		MEMORY_BASIC_INFORMATION mbi;
		uintptr_t next;
		if (!VirtualQuery((void *)cur, &mbi, sizeof mbi))
			break;
		next = (uintptr_t)mbi.BaseAddress + mbi.RegionSize;
		if (next > end)
			next = end;
		if (mbi.State == MEM_COMMIT) {
			DWORD old_prot = 0;
			(void)VirtualProtect((void *)cur, (SIZE_T)(next - cur), PAGE_READWRITE, &old_prot);
		}
		cur = next > cur ? next : cur + 4096u;
	}
#else
	(void)mprotect(base, len, PROT_READ | PROT_WRITE);
#endif
}

/* Register a file-backed lazy-transform region [base, base+len).
 * base and len must be page-aligned; pages are marked inaccessible immediately with 0 upfront transforms.
 * Returns 0 on success, -1 on invalid arguments or table full. */
static inline int filerd_xform_register(void *base, size_t len, filerd_xform_file_t file,
                                        uint64_t file_off, uint64_t file_len,
                                        filerd_xform_read_fn read_fn,
                                        filerd_xform_write_fn write_fn, void *ctx)
{
	size_t ps = filerd_xform_pagesize();
	size_t npages, state_bytes;
	uint8_t *state_buf = NULL;
	int use_heap = 0;
	int slot = -1;
	uintptr_t lo = (uintptr_t)base;
	uintptr_t hi = lo + len;

	if (!base || len == 0 || ps == 0 || ps > FILERD_XFORM_MAX_PAGESZ)
		return -1;
	if ((lo & (ps - 1u)) != 0 || (len & (ps - 1u)) != 0 || hi < lo)
		return -1;
#if defined(_WIN32)
	if (file == INVALID_HANDLE_VALUE || file == NULL)
		return -1;
#else
	if (file < 0)
		return -1;
#endif

	npages = len / ps;
	state_bytes = (npages + 3u) / 4u;
	if (state_bytes > FILERD_XFORM_INLINE_BYTES) {
		state_buf = (uint8_t *)calloc(state_bytes, 1);
		if (!state_buf)
			return -1;
		use_heap = 1;
	}

	fx_lock_acquire();
	if (fx_ensure_handler() != 0) {
		fx_lock_release();
		if (use_heap)
			free(state_buf);
		return -1;
	}
	for (unsigned i = 0; i < FILERD_XFORM_MAX_REGIONS; i++) {
		if (fx_regions[i].active) {
			uintptr_t rlo = (uintptr_t)fx_regions[i].base;
			uintptr_t rhi = rlo + fx_regions[i].len;
			if (lo < rhi && hi > rlo) {
				fx_lock_release();
				if (use_heap)
					free(state_buf);
				return -1;
			}
		} else if (slot < 0) {
			slot = (int)i;
		}
	}
	if (slot < 0) {
		fx_lock_release();
		if (use_heap)
			free(state_buf);
		return -1;
	}
	if (fx_protect_none_range((uint8_t *)base, len) != 0) {
		fx_lock_release();
		if (use_heap)
			free(state_buf);
		return -1;
	}
	{
		struct filerd_xform_region *r = &fx_regions[slot];
		r->base = (uint8_t *)base;
		r->len = len;
		r->npages = npages;
		r->file = file;
		r->file_off = file_off;
		r->file_len = file_len;
		r->read_fn = read_fn;
		r->write_fn = write_fn;
		r->ctx = ctx;
		if (use_heap) {
			r->pg_state = state_buf;
			r->pg_state_heap = 1;
		} else {
			memset(r->inline_state, 0, state_bytes);
			r->pg_state = r->inline_state;
			r->pg_state_heap = 0;
		}
		r->active = 1;
	}
	fx_lock_release();
	return 0;
}

/* Unregister a transform region by its base address and restore committed pages to RW.
 * Returns 0 on success, -1 if not found. */
static inline int filerd_xform_unregister(void *base)
{
	uint8_t *heap_to_free = NULL;
	uint8_t *restore_base = NULL;
	size_t restore_len = 0;
	int found = 0;

	if (!base)
		return -1;
	fx_lock_acquire();
	for (unsigned i = 0; i < FILERD_XFORM_MAX_REGIONS; i++) {
		struct filerd_xform_region *r = &fx_regions[i];
		if (r->active && r->base == (uint8_t *)base) {
			restore_base = r->base;
			restore_len = r->len;
			if (r->pg_state_heap)
				heap_to_free = r->pg_state;
			memset(r, 0, sizeof *r);
			found = 1;
			break;
		}
	}
	fx_lock_release();

	if (!found)
		return -1;
	fx_restore_rw_range(restore_base, restore_len);
	if (heap_to_free)
		free(heap_to_free);
	return 0;
}

/* Evict clean transformed pages in [base, base+len) back to the OS so physical RAM is reclaimed
 * without OOM; future accesses transparently re-fault and re-transform.
 * Dirty pages (written after write_fn fired) are preserved.
 * Returns number of pages evicted (>= 0), or -1 on invalid arguments. */
static inline int64_t filerd_xform_evict(void *base, size_t len)
{
	size_t ps = filerd_xform_pagesize();
	uintptr_t lo = (uintptr_t)base;
	uintptr_t hi = lo + len;
	int64_t evicted = 0;

	if (!base || len == 0 || ps == 0 || (lo & (ps - 1u)) != 0 || (len & (ps - 1u)) != 0 || hi < lo)
		return -1;

	fx_lock_acquire();
	for (unsigned i = 0; i < FILERD_XFORM_MAX_REGIONS; i++) {
		struct filerd_xform_region *r = &fx_regions[i];
		uintptr_t rlo, rhi, ilo, ihi;
		size_t first, last;
		if (!r->active)
			continue;
		rlo = (uintptr_t)r->base;
		rhi = rlo + r->len;
		if (lo >= rhi || hi <= rlo)
			continue;
		ilo = lo > rlo ? lo : rlo;
		ihi = hi < rhi ? hi : rhi;
		first = (size_t)((ilo - rlo) / ps);
		last = (size_t)((ihi - rlo) / ps);
		for (size_t idx = first; idx < last; idx++) {
			uint8_t *pg;
			if (fx_pg_get(r, idx) != FX_PG_CLEAN)
				continue;
			pg = r->base + idx * ps;
#if defined(_WIN32)
			{
				MEMORY_BASIC_INFORMATION mbi;
				if (VirtualQuery(pg, &mbi, sizeof mbi) && mbi.State == MEM_COMMIT) {
					DWORD old_prot = 0;
					if ((mbi.Protect & 0xFFu) != PAGE_READWRITE)
						(void)VirtualProtect(pg, ps, PAGE_READWRITE, &old_prot);
					(void)VirtualAlloc(pg, ps, MEM_RESET, PAGE_READWRITE);
					(void)VirtualProtect(pg, ps, PAGE_NOACCESS, &old_prot);
				}
			}
#else
#if defined(MADV_DONTNEED)
			(void)madvise(pg, ps, MADV_DONTNEED);
#elif defined(POSIX_MADV_DONTNEED)
			(void)posix_madvise(pg, ps, POSIX_MADV_DONTNEED);
#endif
			(void)mprotect(pg, ps, PROT_NONE);
#endif
			fx_pg_set(r, idx, FX_PG_COLD);
			evicted++;
		}
	}
	fx_lock_release();
	return evicted;
}

#endif /* CTIL_FILERD_XFORM_H */
