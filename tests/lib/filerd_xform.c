/* filerd_xform.c - cross-platform tests for lazy fault-handler page-transform & OS eviction
 * (tools/ctil/resolute/common/filerd_xform.h).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Verifies:
 *   1. Registering an encrypted (counter-mode XOR) 4-page file-backed region triggers 0 upfront transforms.
 *   2. Reading page 0 and page 2 invokes read_fn exactly once per touched page (untouched pages 1 and 3 stay cold,
 *      transform count == 2) and returns exact decrypted bytes.
 *   3. Re-reading page 0 and page 2 hits warm RAM with 0 additional faults (transform count stays 2).
 *   4. Optional write_fn fires when writing to a clean (or cold) page for dirty-tracking, while the host file on
 *      disk stays completely unchanged.
 *   5. filerd_xform_evict() evicts clean pages back to the OS (preserving dirty pages), and re-reading an evicted
 *      page transparently re-faults (transform count increments by 1) and returns exact decrypted bytes.
 *   6. Unregistering cleans up cleanly and does not break normal demand-commit VEH / RAM access.
 */
#if defined(_WIN32)
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#define FILERD_XFORM_EXTERNAL_VEH 1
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

#include "filerd_xform.h"

#define TEST_PAGES  4u
#define ARENA_PAGES 8u

struct xor_ctx {
	uint32_t seed;
	volatile uint32_t read_faults;
	volatile uint32_t write_faults;
	volatile uint64_t last_write_off;
};

static uint8_t plain_byte(uint64_t off)
{
	return (uint8_t)((off * 131u + (off >> 8) * 17u + 0x29u) & 0xFFu);
}

static uint8_t keystream_byte(uint64_t off, uint32_t seed)
{
	uint64_t x = off ^ ((uint64_t)seed * 0x9E3779B97F4A7C15ull);
	x ^= x >> 30;
	x *= 0xBF58476D1CE4E5B9ull;
	x ^= x >> 27;
	return (uint8_t)(x & 0xFFu);
}

static int xor_decrypt_page(uint8_t *page_dst, const uint8_t *raw_src,
                            uint64_t file_off, uint32_t page_len, void *ctx)
{
	struct xor_ctx *xc = (struct xor_ctx *)ctx;
	for (uint32_t i = 0; i < page_len; i++)
		page_dst[i] = (uint8_t)(raw_src[i] ^ keystream_byte(file_off + i, xc->seed));
	xc->read_faults++;
	return 0;
}

static int dirty_write_hook(uint8_t *page_ptr, uint64_t file_off,
                            uint32_t page_len, void *ctx)
{
	struct xor_ctx *xc = (struct xor_ctx *)ctx;
	(void)page_ptr;
	(void)page_len;
	xc->write_faults++;
	xc->last_write_off = file_off;
	return 0;
}

#if defined(_WIN32)
static uint8_t *t_arena;
static size_t t_arena_len;
static volatile uint32_t t_demand_commits;

static LONG CALLBACK test_mem_veh(EXCEPTION_POINTERS *ep)
{
	if (filerd_xform_veh_try(ep))
		return EXCEPTION_CONTINUE_EXECUTION;
	if (ep->ExceptionRecord->ExceptionCode == EXCEPTION_ACCESS_VIOLATION &&
	    ep->ExceptionRecord->NumberParameters >= 2 && t_arena) {
		uintptr_t addr = (uintptr_t)ep->ExceptionRecord->ExceptionInformation[1];
		uintptr_t lo = (uintptr_t)t_arena;
		uintptr_t hi = lo + t_arena_len;
		if (addr >= lo && addr < hi) {
			size_t ps = filerd_xform_pagesize();
			uintptr_t pg = addr & ~(uintptr_t)(ps - 1u);
			MEMORY_BASIC_INFORMATION mbi;
			if (VirtualQuery((void *)pg, &mbi, sizeof mbi) && mbi.State == MEM_RESERVE &&
			    VirtualAlloc((void *)pg, ps, MEM_COMMIT, PAGE_READWRITE)) {
				t_demand_commits++;
				return EXCEPTION_CONTINUE_EXECUTION;
			}
		}
	}
	return EXCEPTION_CONTINUE_SEARCH;
}
#endif

static int verify_plain_page(const volatile uint8_t *page, uint64_t base_off, size_t ps, const char *label)
{
	for (size_t i = 0; i < ps; i++) {
		uint8_t want = plain_byte(base_off + i);
		if (page[i] != want) {
			fprintf(stderr, "FAIL [%s]: off=%llu got=0x%02x want=0x%02x\n",
			        label, (unsigned long long)(base_off + i), page[i], want);
			return -1;
		}
	}
	return 0;
}

static int verify_cipher_file(const char *path, size_t total_len, uint32_t seed)
{
	FILE *fp = fopen(path, "rb");
	uint8_t *buf;
	size_t got;
	if (!fp) {
		fprintf(stderr, "FAIL: cannot reopen %s\n", path);
		return -1;
	}
	buf = (uint8_t *)malloc(total_len);
	if (!buf) {
		fclose(fp);
		return -1;
	}
	got = fread(buf, 1, total_len, fp);
	fclose(fp);
	if (got != total_len) {
		fprintf(stderr, "FAIL: cipher file truncated (%zu != %zu)\n", got, total_len);
		free(buf);
		return -1;
	}
	for (size_t i = 0; i < total_len; i++) {
		uint8_t want = (uint8_t)(plain_byte(i) ^ keystream_byte(i, seed));
		if (buf[i] != want) {
			fprintf(stderr, "FAIL: host file mutated at off=%zu (got=0x%02x want=0x%02x)\n",
			        i, buf[i], want);
			free(buf);
			return -1;
		}
	}
	free(buf);
	return 0;
}

int main(int argc, char **argv)
{
	const char *dir = (argc > 1 && argv[1][0]) ? argv[1] : ".";
	char path[512];
	size_t ps = filerd_xform_pagesize();
	size_t file_len = TEST_PAGES * ps;
	size_t arena_len = ARENA_PAGES * ps;
	uint8_t *arena = NULL;
	uint8_t *cipher = NULL;
	const uint32_t seed = 0x13579BDFu;
	filerd_xform_file_t fh;
	int rc = 1;

#if defined(_WIN32)
	PVOID veh = NULL;
#endif

	if (snprintf(path, sizeof path, "%s/lib_filerd_xform_test.bin", dir) >= (int)sizeof path) {
		fprintf(stderr, "FAIL: path too long\n");
		return 1;
	}

	cipher = (uint8_t *)malloc(file_len);
	if (!cipher) {
		fprintf(stderr, "FAIL: malloc\n");
		return 1;
	}
	for (size_t i = 0; i < file_len; i++)
		cipher[i] = (uint8_t)(plain_byte(i) ^ keystream_byte(i, seed));

	{
		FILE *fp = fopen(path, "wb");
		if (!fp || fwrite(cipher, 1, file_len, fp) != file_len) {
			fprintf(stderr, "FAIL: write test file %s\n", path);
			if (fp)
				fclose(fp);
			free(cipher);
			return 1;
		}
		fclose(fp);
	}
	free(cipher);

#if defined(_WIN32)
	fh = CreateFileA(path, GENERIC_READ, FILE_SHARE_READ, NULL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
	if (fh == INVALID_HANDLE_VALUE) {
		fprintf(stderr, "FAIL: CreateFileA(%s) err=%lu\n", path, (unsigned long)GetLastError());
		remove(path);
		return 1;
	}
	arena = (uint8_t *)VirtualAlloc(NULL, arena_len, MEM_RESERVE, PAGE_NOACCESS);
	if (!arena) {
		fprintf(stderr, "FAIL: VirtualAlloc err=%lu\n", (unsigned long)GetLastError());
		CloseHandle(fh);
		remove(path);
		return 1;
	}
	t_arena = arena;
	t_arena_len = arena_len;
	veh = AddVectoredExceptionHandler(1, test_mem_veh);
	if (!veh) {
		fprintf(stderr, "FAIL: AddVectoredExceptionHandler\n");
		VirtualFree(arena, 0, MEM_RELEASE);
		CloseHandle(fh);
		remove(path);
		return 1;
	}
#else
	fh = open(path, O_RDONLY);
	if (fh < 0) {
		fprintf(stderr, "FAIL: open(%s)\n", path);
		remove(path);
		return 1;
	}
	arena = (uint8_t *)mmap(NULL, arena_len, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
	if (arena == MAP_FAILED) {
		fprintf(stderr, "FAIL: mmap\n");
		close(fh);
		remove(path);
		return 1;
	}
#endif

	/* --- Suite A: Lazy read-only transform, warm hits, OS eviction, and demand-commit coexistence --- */
	{
		struct xor_ctx xc;
		int64_t evicted;
		memset(&xc, 0, sizeof xc);
		xc.seed = seed;

		if (filerd_xform_register(arena, file_len, fh, 0, file_len, xor_decrypt_page, NULL, &xc) != 0) {
			fprintf(stderr, "FAIL [A]: register failed\n");
			goto out;
		}
		/* 1. Zero upfront transforms */
		if (xc.read_faults != 0) {
			fprintf(stderr, "FAIL [A1]: upfront read_faults=%u want 0\n", xc.read_faults);
			goto out;
		}

		/* 2. Reading page 0 and page 2 faults exactly once per touched page */
		if (verify_plain_page(arena + 0 * ps, 0 * ps, ps, "A2-pg0") != 0 ||
		    verify_plain_page(arena + 2 * ps, 2 * ps, ps, "A2-pg2") != 0)
			goto out;
		if (xc.read_faults != 2) {
			fprintf(stderr, "FAIL [A2]: read_faults=%u want 2\n", xc.read_faults);
			goto out;
		}

		/* 3. Re-reading page 0 and page 2 hits warm RAM with 0 additional faults */
		if (verify_plain_page(arena + 0 * ps, 0 * ps, ps, "A3-pg0") != 0 ||
		    verify_plain_page(arena + 2 * ps, 2 * ps, ps, "A3-pg2") != 0)
			goto out;
		if (xc.read_faults != 2) {
			fprintf(stderr, "FAIL [A3]: warm re-read read_faults=%u want 2\n", xc.read_faults);
			goto out;
		}

		/* Coexistence: accessing non-transform arena page 5 works via normal RAM / demand-commit */
		((volatile uint8_t *)arena)[5 * ps + 42] = 0xABu;
		if (((volatile uint8_t *)arena)[5 * ps + 42] != 0xABu || xc.read_faults != 2) {
			fprintf(stderr, "FAIL [A-coexist]: non-xform page broken\n");
			goto out;
		}

		/* 5. Evict clean page 0 back to OS and transparently re-fault it */
		evicted = filerd_xform_evict(arena, ps);
		if (evicted != 1) {
			fprintf(stderr, "FAIL [A5]: evicted=%lld want 1\n", (long long)evicted);
			goto out;
		}
		if (verify_plain_page(arena + 0 * ps, 0 * ps, ps, "A5-refault-pg0") != 0)
			goto out;
		if (xc.read_faults != 3) {
			fprintf(stderr, "FAIL [A5]: post-evict read_faults=%u want 3\n", xc.read_faults);
			goto out;
		}
		/* Page 2 was not evicted, stays warm */
		if (verify_plain_page(arena + 2 * ps, 2 * ps, ps, "A5-warm-pg2") != 0 || xc.read_faults != 3) {
			fprintf(stderr, "FAIL [A5]: pg2 unexpected fault (read_faults=%u)\n", xc.read_faults);
			goto out;
		}

		/* 6. Unregister cleans up and does not break normal demand-commit on page 3 */
		if (filerd_xform_unregister(arena) != 0) {
			fprintf(stderr, "FAIL [A6]: unregister failed\n");
			goto out;
		}
		((volatile uint8_t *)arena)[3 * ps + 9] = 0xCDu;
		if (((volatile uint8_t *)arena)[3 * ps + 9] != 0xCDu || xc.read_faults != 3) {
			fprintf(stderr, "FAIL [A6]: post-unregister access broken (read_faults=%u)\n", xc.read_faults);
			goto out;
		}
#if defined(_WIN32)
		if (t_demand_commits < 2) {
			fprintf(stderr, "FAIL [A6]: expected Win32 demand-commit fallback (commits=%u)\n",
			        t_demand_commits);
			goto out;
		}
#endif
	}

	/* --- Suite B: Write-fault hook (dirty tracking), selective eviction, and host file isolation --- */
	{
		struct xor_ctx xc;
		int64_t evicted;
		uint8_t expect0, expect2;
		memset(&xc, 0, sizeof xc);
		xc.seed = seed;

		if (filerd_xform_register(arena, file_len, fh, 0, file_len,
		                          xor_decrypt_page, dirty_write_hook, &xc) != 0) {
			fprintf(stderr, "FAIL [B]: register failed\n");
			goto out;
		}
		if (xc.read_faults != 0 || xc.write_faults != 0) {
			fprintf(stderr, "FAIL [B1]: upfront faults r=%u w=%u\n", xc.read_faults, xc.write_faults);
			goto out;
		}

		/* Read page 0 -> clean (READONLY) */
		if (verify_plain_page(arena + 0 * ps, 0 * ps, ps, "B-rd-pg0") != 0)
			goto out;
		if (xc.read_faults != 1 || xc.write_faults != 0) {
			fprintf(stderr, "FAIL [B2]: after read pg0 r=%u w=%u\n", xc.read_faults, xc.write_faults);
			goto out;
		}

		/* Write to clean page 0 -> write hook fires once */
		expect0 = (uint8_t)(plain_byte(17) ^ 0x5Au);
		((volatile uint8_t *)arena)[17] = expect0;
		if (xc.read_faults != 1 || xc.write_faults != 1 || xc.last_write_off != 0 ||
		    ((volatile uint8_t *)arena)[17] != expect0) {
			fprintf(stderr, "FAIL [B3]: after write pg0 r=%u w=%u off=%llu\n",
			        (unsigned)xc.read_faults, (unsigned)xc.write_faults,
			        (unsigned long long)xc.last_write_off);
			goto out;
		}
		/* Second write to dirty page 0 -> 0 extra faults */
		((volatile uint8_t *)arena)[18] ^= 0xA5u;
		if (xc.write_faults != 1) {
			fprintf(stderr, "FAIL [B3]: second write faulted (w=%u)\n", (unsigned)xc.write_faults);
			goto out;
		}

		/* Write directly to cold page 2 -> populates page 2 via read_fn, then fires write_fn */
		expect2 = (uint8_t)(plain_byte(2 * ps + 5) ^ 0x3Cu);
		((volatile uint8_t *)arena)[2 * ps + 5] = expect2;
		if (xc.read_faults != 2 || xc.write_faults != 2 || xc.last_write_off != 2 * ps ||
		    ((volatile uint8_t *)arena)[2 * ps + 5] != expect2 ||
		    ((volatile uint8_t *)arena)[2 * ps + 6] != plain_byte(2 * ps + 6)) {
			fprintf(stderr, "FAIL [B4]: cold write pg2 r=%u w=%u off=%llu\n",
			        (unsigned)xc.read_faults, (unsigned)xc.write_faults,
			        (unsigned long long)xc.last_write_off);
			goto out;
		}

		/* Read page 1 -> stays clean */
		if (verify_plain_page(arena + 1 * ps, 1 * ps, ps, "B-rd-pg1") != 0 ||
		    xc.read_faults != 3 || xc.write_faults != 2) {
			fprintf(stderr, "FAIL [B5]: read pg1 r=%u w=%u\n", xc.read_faults, xc.write_faults);
			goto out;
		}

		/* Evict entire 4-page region: only clean page 1 is evicted; dirty pages 0 & 2 are preserved */
		evicted = filerd_xform_evict(arena, file_len);
		if (evicted != 1) {
			fprintf(stderr, "FAIL [B6]: evicted=%lld want 1\n", (long long)evicted);
			goto out;
		}
		if (verify_plain_page(arena + 1 * ps, 1 * ps, ps, "B6-refault-pg1") != 0 ||
		    xc.read_faults != 4 || xc.write_faults != 2) {
			fprintf(stderr, "FAIL [B6]: refault pg1 r=%u w=%u\n", xc.read_faults, xc.write_faults);
			goto out;
		}
		if (((volatile uint8_t *)arena)[17] != expect0 ||
		    ((volatile uint8_t *)arena)[2 * ps + 5] != expect2 ||
		    xc.read_faults != 4 || xc.write_faults != 2) {
			fprintf(stderr, "FAIL [B6]: dirty pages corrupted or re-faulted\n");
			goto out;
		}

		if (filerd_xform_unregister(arena) != 0) {
			fprintf(stderr, "FAIL [B7]: unregister failed\n");
			goto out;
		}
	}

	/* Verify host file on disk was never modified */
	if (verify_cipher_file(path, file_len, seed) != 0)
		goto out;

	printf("PASS: lib_filerd_xform (pagesize=%zu)\n", ps);
	rc = 0;

out:
#if defined(_WIN32)
	if (veh)
		RemoveVectoredExceptionHandler(veh);
	if (arena)
		VirtualFree(arena, 0, MEM_RELEASE);
	CloseHandle(fh);
#else
	if (arena && arena != MAP_FAILED)
		munmap(arena, arena_len);
	close(fh);
#endif
	remove(path);
	return rc;
}
