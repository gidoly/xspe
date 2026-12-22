/* filerd_cow.c - zero-copy copy-on-write (COW) tests for CTIL_FILE_MMAP (tools/ctil/resolute/{unix,win32}/filerd.h).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Verifies:
 *   1. Aligned 128 KiB+ read into fresh guest RAM returns exact file bytes (and is MEM_MAPPED + PAGE_WRITECOPY on
 *      Windows when placeholders are available).
 *   2. Writing to those guest RAM pages mutates guest RAM (COW) while the host file on disk stays unchanged.
 *   3. Re-reading a different file or offset into the same aligned guest VA (including COW-dirtied pages) updates
 *      guest RAM cleanly without corrupting the backing files.
 *   4. Unaligned offsets (same-phase head+middle+tail and mismatched-phase), partial-page tails, and EOF truncation
 *      return exact bytes without disturbing neighboring sentinel bytes.
 */
#if defined(_WIN32)
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#else
#define _XOPEN_SOURCE 700
#define _DEFAULT_SOURCE
#include <fcntl.h>
#include <sys/mman.h>
#include <unistd.h>
#ifndef MAP_ANON
#define MAP_ANON MAP_ANONYMOUS
#endif
#endif

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define HOST_FILE_MAX 4
#define ARENA_SIZE (512u * 1024u)
#define FILE_A_SIZE (256u * 1024u + 137u)
#define FILE_B_SIZE (192u * 1024u + 73u)

#if defined(_WIN32)
#ifndef MEM_RESERVE_PLACEHOLDER
#define MEM_RESERVE_PLACEHOLDER 0x00040000u
#endif
#ifndef MEM_REPLACE_PLACEHOLDER
#define MEM_REPLACE_PLACEHOLDER 0x00004000u
#endif
#ifndef MEM_PRESERVE_PLACEHOLDER
#define MEM_PRESERVE_PLACEHOLDER 0x00000002u
#endif

typedef PVOID (WINAPI *test_va2_fn)(HANDLE, PVOID, SIZE_T, ULONG, ULONG, void *, ULONG);
typedef PVOID (WINAPI *test_mv3_fn)(HANDLE, HANDLE, PVOID, ULONG64, SIZE_T, ULONG, ULONG, void *, ULONG);
typedef BOOL (WINAPI *test_uvex_fn)(PVOID, ULONG);

static test_va2_fn t_va2;
static test_mv3_fn t_mv3;
static test_uvex_fn t_uvex;
static uint8_t *t_arena;
static int t_has_ph;

static int t_ph_ready(void)
{
	static int done;
	if (!done) {
		HMODULE kb = GetModuleHandleA("kernelbase.dll");
		if (kb) {
			FARPROC f1 = GetProcAddress(kb, "VirtualAlloc2");
			FARPROC f2 = GetProcAddress(kb, "MapViewOfFile3");
			FARPROC f3 = GetProcAddress(kb, "UnmapViewOfFileEx");
			if (f1 && f2 && f3) {
				memcpy(&t_va2, &f1, sizeof t_va2);
				memcpy(&t_mv3, &f2, sizeof t_mv3);
				memcpy(&t_uvex, &f3, sizeof t_uvex);
			}
		}
		done = 1;
	}
	return t_va2 != NULL && t_mv3 != NULL && t_uvex != NULL;
}

static int t_placeholder_needs_split(const MEMORY_BASIC_INFORMATION *mbi, uintptr_t page, SIZE_T chunk)
{
	return mbi->AllocationBase != (void *)page || mbi->BaseAddress != (void *)page || mbi->RegionSize != chunk;
}

static void t_ensure_committed(const void *ptr, uint32_t bytes)
{
	uintptr_t p = (uintptr_t)ptr, end = p + bytes, cur = p & ~(uintptr_t)0xFFFu;
	uintptr_t lo = (uintptr_t)t_arena, hi = lo + ARENA_SIZE;
	if (!t_arena || bytes == 0 || p < lo || end > hi)
		return;
	while (cur < end) {
		MEMORY_BASIC_INFORMATION mbi;
		if (VirtualQuery((void *)cur, &mbi, sizeof mbi) && mbi.State == MEM_COMMIT) {
			uintptr_t next = (uintptr_t)mbi.BaseAddress + mbi.RegionSize;
			cur = next > cur ? next : cur + 0x1000u;
			continue;
		}
		if (t_has_ph) {
			uintptr_t page = cur & ~(uintptr_t)0xFFFFu;
			if (VirtualQuery((void *)page, &mbi, sizeof mbi) && mbi.Type == MEM_PRIVATE &&
			    mbi.State == MEM_RESERVE) {
				if (t_placeholder_needs_split(&mbi, page, 0x10000u))
					VirtualFree((void *)page, 0x10000u, MEM_RELEASE | MEM_PRESERVE_PLACEHOLDER);
				t_va2(NULL, (void *)page, 0x10000u, MEM_RESERVE | MEM_COMMIT | MEM_REPLACE_PLACEHOLDER,
				      PAGE_READWRITE, NULL, 0);
			}
			cur = page + 0x10000u;
		} else {
			VirtualAlloc((void *)cur, 0x1000u, MEM_COMMIT, PAGE_READWRITE);
			cur += 0x1000u;
		}
	}
}

static int t_cow_in_arena(const void *ptr, uint64_t bytes)
{
	uintptr_t p = (uintptr_t)ptr, lo = (uintptr_t)t_arena;
	if (!t_has_ph || !t_arena || bytes == 0)
		return 0;
	return p >= lo && (uint64_t)(p - lo) <= ARENA_SIZE && bytes <= ARENA_SIZE - (uint64_t)(p - lo);
}

static int t_map_cow_chunk(HANDLE sec, uint8_t *dst, uint64_t off)
{
	MEMORY_BASIC_INFORMATION mbi;
	if (!VirtualQuery(dst, &mbi, sizeof mbi))
		return 0;
	if (mbi.Type == MEM_PRIVATE && mbi.State == MEM_RESERVE && mbi.AllocationProtect == PAGE_NOACCESS) {
		if (t_placeholder_needs_split(&mbi, (uintptr_t)dst, 0x10000u) &&
		    !VirtualFree(dst, 0x10000u, MEM_RELEASE | MEM_PRESERVE_PLACEHOLDER))
			return 0;
		return t_mv3(sec, NULL, dst, off, 0x10000u, MEM_REPLACE_PLACEHOLDER, PAGE_WRITECOPY, NULL, 0) != NULL;
	}
	if (mbi.Type == MEM_MAPPED && mbi.AllocationProtect == PAGE_WRITECOPY && mbi.AllocationBase == (void *)dst) {
		if (!t_uvex(dst, MEM_PRESERVE_PLACEHOLDER))
			return 0;
		return t_mv3(sec, NULL, dst, off, 0x10000u, MEM_REPLACE_PLACEHOLDER, PAGE_WRITECOPY, NULL, 0) != NULL;
	}
	return 0;
}

#define FILERD_COMMIT(dst, len) t_ensure_committed((dst), (uint32_t)(len))
#define FILERD_COW_IN_ARENA(dst, len) t_cow_in_arena((dst), (len))
#define FILERD_MAP_COW_CHUNK(sec, dst, off) t_map_cow_chunk((sec), (dst), (off))
#endif

#include "filerd.h"

static int failed;

static void check(const char *what, long long got, long long want)
{
	printf("%s %s: %lld", got == want ? "ok" : "FAIL", what, got);
	if (got != want)
		printf(" (wanted %lld)", want);
	printf("\n");
	if (got != want)
		failed = 1;
}

static uint8_t byte_a(uint64_t off) { return (uint8_t)(off * 7u + (off >> 8) + 1u); }
static uint8_t byte_b(uint64_t off) { return (uint8_t)(off * 13u + (off >> 7) + 0x5Au); }

static long long differs_fn(const uint8_t *dst, uint64_t off, uint64_t n, uint8_t (*fn)(uint64_t))
{
	for (uint64_t i = 0; i < n; i++)
		if (dst[i] != fn(off + i))
			return (long long)i;
	return -1;
}

#if defined(_WIN32)
typedef HANDLE test_fh;

static test_fh make_file(const char *dir, const char *name, uint32_t size, uint8_t (*fn)(uint64_t), char *path,
			 size_t max)
{
	uint8_t *b = (uint8_t *)malloc(size ? size : 1);
	HANDLE fh;
	DWORD put = 0;
	snprintf(path, max, "%s/%s", dir, name);
	for (uint32_t i = 0; i < size; i++)
		b[i] = fn(i);
	fh = CreateFileA(path, GENERIC_READ | GENERIC_WRITE, FILE_SHARE_READ, NULL, CREATE_ALWAYS,
			 FILE_ATTRIBUTE_NORMAL, NULL);
	if (fh == INVALID_HANDLE_VALUE || (size > 0 && (!WriteFile(fh, b, size, &put, NULL) || put != size))) {
		fprintf(stderr, "cannot create %s (error %lu)\n", path, (unsigned long)GetLastError());
		exit(2);
	}
	free(b);
	return fh;
}

static long long disk_differs(test_fh fh, uint64_t off, uint32_t n, uint8_t (*fn)(uint64_t))
{
	uint8_t *b = (uint8_t *)malloc(n ? n : 1);
	OVERLAPPED ov;
	DWORD got = 0;
	long long diff;
	memset(&ov, 0, sizeof ov);
	ov.Offset = (DWORD)(off & 0xFFFFFFFFu);
	ov.OffsetHigh = (DWORD)(off >> 32);
	if (!ReadFile(fh, b, n, &got, &ov) || got != n) {
		free(b);
		return 0;
	}
	diff = differs_fn(b, off, n, fn);
	free(b);
	return diff;
}

static void close_and_unlink(test_fh fh, const char *path)
{
	CloseHandle(fh);
	DeleteFileA(path);
}

static uint8_t *alloc_arena(void)
{
	if (t_ph_ready()) {
		t_arena = (uint8_t *)t_va2(NULL, NULL, ARENA_SIZE, MEM_RESERVE | MEM_RESERVE_PLACEHOLDER, PAGE_NOACCESS,
					   NULL, 0);
		if (t_arena) {
			t_has_ph = 1;
			return t_arena;
		}
	}
	t_arena = (uint8_t *)VirtualAlloc(NULL, ARENA_SIZE, MEM_RESERVE, PAGE_NOACCESS);
	t_has_ph = 0;
	return t_arena;
}

static void free_arena(uint8_t *arena)
{
	if (!arena)
		return;
	if (t_has_ph) {
		uint64_t off = 0;
		while (off < ARENA_SIZE) {
			MEMORY_BASIC_INFORMATION mbi;
			if (!VirtualQuery(arena + off, &mbi, sizeof mbi))
				break;
			if (mbi.Type == MEM_MAPPED) {
				t_uvex(mbi.AllocationBase, MEM_PRESERVE_PLACEHOLDER);
				off = (uint64_t)((uintptr_t)mbi.AllocationBase - (uintptr_t)arena) + 0x10000u;
			} else if (mbi.Type == MEM_PRIVATE && mbi.State == MEM_COMMIT) {
				VirtualFree(mbi.AllocationBase, 0x10000u, MEM_RELEASE | MEM_PRESERVE_PLACEHOLDER);
				off = (uint64_t)((uintptr_t)mbi.AllocationBase - (uintptr_t)arena) + 0x10000u;
			} else {
				off = (uint64_t)((uintptr_t)mbi.BaseAddress + mbi.RegionSize - (uintptr_t)arena);
			}
		}
	}
	VirtualFree(arena, 0, MEM_RELEASE);
}

#else
typedef int test_fh;

static test_fh make_file(const char *dir, const char *name, uint32_t size, uint8_t (*fn)(uint64_t), char *path,
			 size_t max)
{
	uint8_t *b = (uint8_t *)malloc(size ? size : 1);
	int fd;
	snprintf(path, max, "%s/%s", dir, name);
	for (uint32_t i = 0; i < size; i++)
		b[i] = fn(i);
	fd = open(path, O_RDWR | O_CREAT | O_TRUNC, 0644);
	if (fd < 0 || write(fd, b, size) != (ssize_t)size) {
		perror(path);
		exit(2);
	}
	free(b);
	return fd;
}

static long long disk_differs(test_fh fd, uint64_t off, uint32_t n, uint8_t (*fn)(uint64_t))
{
	uint8_t *b = (uint8_t *)malloc(n ? n : 1);
	ssize_t got = pread(fd, b, n, (off_t)off);
	long long diff = got == (ssize_t)n ? differs_fn(b, off, n, fn) : 0;
	free(b);
	return diff;
}

static void close_and_unlink(test_fh fd, const char *path)
{
	close(fd);
	unlink(path);
}

static uint8_t *alloc_arena(void)
{
	void *m = mmap(NULL, ARENA_SIZE, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
	return m == MAP_FAILED ? NULL : (uint8_t *)m;
}

static void free_arena(uint8_t *arena)
{
	if (arena)
		munmap(arena, ARENA_SIZE);
}
#endif

int main(int argc, char **argv)
{
	uint8_t *arena;
	struct filerd_piece p[4];
	char path_a[4096], path_b[4096];
	test_fh fa, fb;

	if (argc != 2) {
		fprintf(stderr, "usage: filerd_cow FOLDER\n");
		return 2;
	}
	arena = alloc_arena();
	if (!arena) {
		fprintf(stderr, "cannot reserve %u byte arena\n", ARENA_SIZE);
		return 2;
	}
	fa = make_file(argv[1], "filerd_cow_a.bin", FILE_A_SIZE, byte_a, path_a, sizeof path_a);
	fb = make_file(argv[1], "filerd_cow_b.bin", FILE_B_SIZE, byte_b, path_b, sizeof path_b);

	/* 1. Aligned 128 KiB + 137 byte read into fresh guest RAM at +64 KiB */
	p[0].dst = arena + 0x10000u;
	p[0].off = 0x10000u;
	p[0].len = 0x20000u + 137u;
	check("aligned 128 KiB+137 read", filerd_batch(0, fa, p, 1), 0x20000u + 137u);
	check("aligned read bytes", differs_fn(arena + 0x10000u, 0x10000u, 0x20000u + 137u, byte_a), -1);
#if defined(_WIN32)
	if (t_has_ph) {
		MEMORY_BASIC_INFORMATION mbi;
		int ok = VirtualQuery(arena + 0x10000u, &mbi, sizeof mbi) && mbi.Type == MEM_MAPPED &&
			 mbi.AllocationProtect == PAGE_WRITECOPY;
		check("win32 chunk 0 is MEM_MAPPED PAGE_WRITECOPY", ok, 1);
		ok = VirtualQuery(arena + 0x20000u, &mbi, sizeof mbi) && mbi.Type == MEM_MAPPED &&
		     mbi.AllocationProtect == PAGE_WRITECOPY;
		check("win32 chunk 1 is MEM_MAPPED PAGE_WRITECOPY", ok, 1);
	}
#endif

	/* 2. COW write isolation: mutate guest RAM across both 64 KiB chunks; file A on disk stays unchanged */
	arena[0x10000u] ^= 0xFFu;
	arena[0x11000u] ^= 0x55u;
	arena[0x20000u] ^= 0xAAu;
	arena[0x2FFFFu] ^= 0x33u;
	check("guest COW write 0", arena[0x10000u], (uint8_t)(byte_a(0x10000u) ^ 0xFFu));
	check("guest COW write 1", arena[0x11000u], (uint8_t)(byte_a(0x11000u) ^ 0x55u));
	check("guest COW write 2", arena[0x20000u], (uint8_t)(byte_a(0x20000u) ^ 0xAAu));
	check("guest COW write 3", arena[0x2FFFFu], (uint8_t)(byte_a(0x2FFFFu) ^ 0x33u));
	check("file A on disk unchanged after COW writes", disk_differs(fa, 0x10000u, 0x20000u + 137u, byte_a), -1);

	/* 3. Re-read file B into the same aligned guest VA (replacing COW-dirtied pages) */
	p[0].dst = arena + 0x10000u;
	p[0].off = 0;
	p[0].len = 0x20000u;
	check("re-read file B over same VA", filerd_batch(1, fb, p, 1), 0x20000u);
	check("file B bytes at same VA", differs_fn(arena + 0x10000u, 0, 0x20000u, byte_b), -1);
	arena[0x10000u] ^= 0x77u;
	check("file B on disk unchanged after COW write", disk_differs(fb, 0, 0x20000u, byte_b), -1);

	/* Re-read file A at offset 0 over the same VA */
	p[0].dst = arena + 0x10000u;
	p[0].off = 0;
	p[0].len = 0x20000u;
	check("re-read file A at offset 0 over same VA", filerd_batch(0, fa, p, 1), 0x20000u);
	check("file A offset 0 bytes", differs_fn(arena + 0x10000u, 0, 0x20000u, byte_a), -1);

	/* 4. Unaligned same-phase head + aligned middle + tail, with sentinels */
#if defined(_WIN32)
	/* Commit first and third 64 KiB chunks for sentinels, leaving middle 64 KiB (+0x50000) as a placeholder */
	t_ensure_committed(arena + 0x40000u, 0x10000u);
	t_ensure_committed(arena + 0x60000u, 0x20000u);
	memset(arena + 0x40000u, 0xA5, 0x10000u);
	memset(arena + 0x60000u, 0xA5, 0x20000u);
#else
	memset(arena + 0x40000u, 0xA5, 0x40000u);
#endif
	p[0].dst = arena + 0x40000u + 123u;
	p[0].off = 123u;
	p[0].len = 0x20000u;
	check("same-phase unaligned 128 KiB read", filerd_batch(0, fa, p, 1), 0x20000u);
	check("same-phase unaligned bytes", differs_fn(arena + 0x40000u + 123u, 123u, 0x20000u, byte_a), -1);
	check("same-phase leading sentinel", arena[0x40000u + 122u], 0xA5);
	check("same-phase trailing sentinel", arena[0x40000u + 123u + 0x20000u], 0xA5);
#if defined(_WIN32)
	if (t_has_ph) {
		MEMORY_BASIC_INFORMATION mbi;
		int ok = VirtualQuery(arena + 0x50000u, &mbi, sizeof mbi) && mbi.Type == MEM_MAPPED &&
			 mbi.AllocationProtect == PAGE_WRITECOPY;
		check("same-phase middle 64 KiB chunk is MEM_MAPPED PAGE_WRITECOPY", ok, 1);
	}
#endif

	/* Mismatched-phase unaligned read */
	memset(arena + 0x40000u, 0x5A, 0x40000u);
	p[0].dst = arena + 0x40000u + 77u;
	p[0].off = 5000u;
	p[0].len = 70000u;
	check("mismatched-phase unaligned read", filerd_batch(0, fa, p, 1), 70000u);
	check("mismatched-phase bytes", differs_fn(arena + 0x40000u + 77u, 5000u, 70000u, byte_a), -1);
	check("mismatched-phase leading sentinel", arena[0x40000u + 76u], 0x5A);
	check("mismatched-phase trailing sentinel", arena[0x40000u + 77u + 70000u], 0x5A);

	/* EOF truncation into aligned VA without touching bytes past EOF */
	memset(arena + 0x40000u, 0xCC, 0x20000u);
	p[0].dst = arena + 0x40000u;
	p[0].off = 0x30000u;
	p[0].len = 0x20000u;
	check("EOF-truncated read", filerd_batch(0, fa, p, 1), 0x10000u + 137u);
	check("EOF-truncated bytes", differs_fn(arena + 0x40000u, 0x30000u, 0x10000u + 137u, byte_a), -1);
	check("byte past EOF untouched", arena[0x40000u + 0x10000u + 137u], 0xCC);

	filerd_forget(0);
	filerd_forget(1);
	close_and_unlink(fa, path_a);
	close_and_unlink(fb, path_b);
	free_arena(arena);
	return failed;
}
