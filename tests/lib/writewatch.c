/* writewatch.c - cross-platform unit tests for OS dirty-page tracking
 * (tools/ctil/resolute/common/writewatch.h).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Verifies:
 *   1. Allocation, page alignment, initial reset() -> query() returns 0 dirty pages
 *      (or CTIL_WW_UNSUPPORTED on platforms without OS write-watch).
 *   2. Writing to scattered pages (0, 3, 15 out of 32) -> query(..., reset_after=1)
 *      reports exactly those 3 pages and NOT untouched read-only pages.
 *   3. Immediate second query() after reset_after=1 returns 0 dirty pages.
 *   4. Sub-range query + explicit reset(offset, len) only clears the targeted range.
 *   5. Small output array (max_pages=2 when 5 pages are dirty) reports CTIL_WW_MORE,
 *      avoids buffer overrun, and drains all 5 pages cleanly across continuation calls.
 *   6. Invalid-argument rejection and clean free() (including double-free safety).
 */
#if !defined(_WIN32)
#if defined(__APPLE__) && !defined(_DARWIN_C_SOURCE)
#define _DARWIN_C_SOURCE
#endif
#if defined(__FreeBSD__) && !defined(__BSD_VISIBLE)
#define __BSD_VISIBLE 1
#endif
#if !defined(_DEFAULT_SOURCE)
#define _DEFAULT_SOURCE
#endif
#endif

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "writewatch.h"

#define TEST_PAGES 32u

static int fail(const char *msg)
{
	fprintf(stderr, "FAIL: %s\n", msg);
	return 1;
}

static int check_pages_eq(const size_t *got, size_t got_n,
                          const size_t *want, size_t want_n,
                          const char *label)
{
	size_t i;
	if (got_n != want_n) {
		fprintf(stderr, "FAIL [%s]: count got=%lu want=%lu\n",
		        label, (unsigned long)got_n, (unsigned long)want_n);
		return -1;
	}
	for (i = 0u; i < want_n; i++) {
		if (got[i] != want[i]) {
			fprintf(stderr, "FAIL [%s]: idx %lu got=%lu want=%lu\n",
			        label, (unsigned long)i, (unsigned long)got[i], (unsigned long)want[i]);
			return -1;
		}
	}
	return 0;
}

int main(void)
{
	ctil_ww_t ww;
	size_t ps, total_bytes;
	size_t pages[TEST_PAGES];
	size_t cnt = 999u;
	int rc;

	/* 0. Invalid allocation rejected */
	if (ctil_ww_alloc(0u, &ww) != CTIL_WW_ERR)
		return fail("alloc(0) should fail");
	if (ctil_ww_alloc(4096u, NULL) != CTIL_WW_ERR)
		return fail("alloc(NULL) should fail");

	/* 1. Allocate 32 pages and verify alignment & metadata */
	ps = ctil_ww_os_page_size();
	if (ps < 4096u || (ps & (ps - 1u)) != 0u)
		return fail("unexpected OS page size");
	total_bytes = TEST_PAGES * ps;

	if (ctil_ww_alloc(total_bytes, &ww) != CTIL_WW_OK)
		return fail("ctil_ww_alloc failed");
	if (!ww.base || ww.size != total_bytes || ww.num_pages != TEST_PAGES)
		return fail("unexpected ww metadata after alloc");
	if (ctil_ww_page_size(&ww) != ps)
		return fail("ctil_ww_page_size mismatch");
	if (((uintptr_t)ww.base & (ps - 1u)) != 0u)
		return fail("ww.base is not page-aligned");

#if defined(_WIN32)
	if (!ctil_ww_supported(&ww))
		return fail("expected MEM_WRITE_WATCH support on Win32");
#endif

	/* Initial prefault + reset + query (avoids Win32 demand-zero read faults) */
	if (ctil_ww_prefault(&ww, 0u, ww.size) != CTIL_WW_OK)
		return fail("initial prefault failed");

	rc = ctil_ww_query(&ww, 0u, ww.size, pages, TEST_PAGES, &cnt, 0);
	if (!ctil_ww_supported(&ww)) {
		/* Portable fallback path (Unix / non-writewatch) */
		volatile uint8_t *vmem = (volatile uint8_t *)ww.base;
		if (rc != CTIL_WW_UNSUPPORTED || cnt != 0u)
			return fail("fallback query should return CTIL_WW_UNSUPPORTED and count 0");
		vmem[0] = 0x5Au;
		vmem[15u * ps] = 0xA5u;
		if (vmem[0] != 0x5Au || vmem[15u * ps] != 0xA5u)
			return fail("fallback memory read/write failed");
		if (ctil_ww_reset(&ww, 0u, ww.size) != CTIL_WW_OK)
			return fail("fallback reset failed");
		ctil_ww_free(&ww);
		ctil_ww_free(&ww);
		printf("lib_writewatch: PASS (fallback mode, page_size=%lu)\n", (unsigned long)ps);
		return 0;
	}

	if (rc != CTIL_WW_OK || cnt != 0u)
		return fail("initial query after reset should return 0 dirty pages");

	/* 2. Scattered writes (pages 0, 3, 15) + reads from untouched pages */
	{
		volatile uint8_t *vmem = (volatile uint8_t *)ww.base;
		uint8_t sink = 0u;
		const size_t want_3[3] = { 0u, 3u, 15u };

		sink ^= vmem[1u * ps];
		sink ^= vmem[2u * ps + 17u];
		sink ^= vmem[14u * ps];
		sink ^= vmem[31u * ps + ps - 1u];
		(void)sink;

		vmem[15u * ps + 123u] = 0x11u;
		vmem[0u * ps + 7u] = 0x22u;
		vmem[3u * ps + ps - 1u] = 0x33u;

		rc = ctil_ww_query(&ww, 0u, ww.size, pages, TEST_PAGES, &cnt, 1);
		if (rc != CTIL_WW_OK)
			return fail("scattered query failed");
		if (check_pages_eq(pages, cnt, want_3, 3u, "scattered") != 0)
			return 1;
	}

	/* 3. Immediate second query after reset_after=1 returns 0 dirty pages */
	rc = ctil_ww_query(&ww, 0u, ww.size, pages, TEST_PAGES, &cnt, 0);
	if (rc != CTIL_WW_OK || cnt != 0u)
		return fail("second query after reset_after=1 should return 0 dirty pages");

	/* 4. Sub-range query + explicit reset(offset, len) only clears targeted range */
	{
		volatile uint8_t *vmem = (volatile uint8_t *)ww.base;
		const size_t want_sub[2] = { 5u, 10u };
		const size_t want_rem[2] = { 2u, 20u };

		vmem[2u * ps] = 1u;
		vmem[5u * ps + 4u] = 2u;
		vmem[10u * ps + 8u] = 3u;
		vmem[20u * ps + 12u] = 4u;

		/* Query [4..12) without resetting */
		rc = ctil_ww_query(&ww, 4u * ps, 8u * ps, pages, TEST_PAGES, &cnt, 0);
		if (rc != CTIL_WW_OK)
			return fail("sub-range query failed");
		if (check_pages_eq(pages, cnt, want_sub, 2u, "sub-range") != 0)
			return 1;

		/* Explicit reset of [4..12) only */
		if (ctil_ww_reset(&ww, 4u * ps, 8u * ps) != CTIL_WW_OK)
			return fail("sub-range reset failed");

		/* Full query should still see pages 2 and 20 */
		rc = ctil_ww_query(&ww, 0u, ww.size, pages, TEST_PAGES, &cnt, 1);
		if (rc != CTIL_WW_OK)
			return fail("post-sub-reset full query failed");
		if (check_pages_eq(pages, cnt, want_rem, 2u, "post-sub-reset") != 0)
			return 1;
	}

	/* 5. Small output array (max_pages=2 when 5 pages are dirty): truncation + continuation */
	{
		volatile uint8_t *vmem = (volatile uint8_t *)ww.base;
		const size_t want_5[5] = { 1u, 7u, 12u, 19u, 30u };
		const size_t sentinel = (size_t)0x5A5A5A5Au;
		size_t small[3];
		uint8_t seen[TEST_PAGES];
		size_t total_seen = 0u;
		int rounds = 0;
		size_t i;

		memset(seen, 0, sizeof(seen));
		vmem[1u * ps] = 0xA1u;
		vmem[7u * ps] = 0xA2u;
		vmem[12u * ps] = 0xA3u;
		vmem[19u * ps] = 0xA4u;
		vmem[30u * ps] = 0xA5u;

		/* Peek with max_pages=0 reports CTIL_WW_MORE */
		rc = ctil_ww_query(&ww, 0u, ww.size, NULL, 0u, &cnt, 0);
		if (rc != CTIL_WW_MORE || cnt != 0u)
			return fail("peek query with max_pages=0 should return CTIL_WW_MORE");

		/* Non-resetting truncated query */
		small[2] = sentinel;
		rc = ctil_ww_query(&ww, 0u, ww.size, small, 2u, &cnt, 0);
		if (rc != CTIL_WW_MORE || cnt != 2u || small[2] != sentinel)
			return fail("non-resetting small-buffer query failed or overran buffer");

		/* Resetting continuation loop should drain all 5 pages cleanly in 3 rounds */
		do {
			small[2] = sentinel;
			rc = ctil_ww_query(&ww, 0u, ww.size, small, 2u, &cnt, 1);
			if (rc != CTIL_WW_MORE && rc != CTIL_WW_OK)
				return fail("continuation query returned error");
			if (small[2] != sentinel)
				return fail("continuation query overran output buffer");
			if (cnt == 0u || cnt > 2u)
				return fail("continuation query returned unexpected batch size");
			for (i = 0u; i < cnt; i++) {
				if (small[i] >= TEST_PAGES || seen[small[i]])
					return fail("continuation query returned invalid or duplicate page");
				seen[small[i]] = 1u;
				total_seen++;
			}
			rounds++;
			if (rounds > 8)
				return fail("continuation loop did not terminate");
		} while (rc == CTIL_WW_MORE);

		if (total_seen != 5u)
			return fail("continuation loop did not collect all 5 dirty pages");
		for (i = 0u; i < 5u; i++) {
			if (!seen[want_5[i]])
				return fail("continuation loop missed an expected dirty page");
		}

		/* Drain complete: next query must be empty */
		rc = ctil_ww_query(&ww, 0u, ww.size, pages, TEST_PAGES, &cnt, 0);
		if (rc != CTIL_WW_OK || cnt != 0u)
			return fail("query after continuation drain should return 0 dirty pages");
	}

	/* 6. Edge cases & clean free */
	if (ctil_ww_query(&ww, ww.size + 1u, ps, pages, TEST_PAGES, &cnt, 0) != CTIL_WW_ERR)
		return fail("out-of-bounds query should fail");
	if (ctil_ww_reset(&ww, ww.size, 1u) != CTIL_WW_ERR)
		return fail("out-of-bounds reset should fail");
	if (ctil_ww_query(&ww, 0u, 0u, pages, TEST_PAGES, &cnt, 0) != CTIL_WW_OK || cnt != 0u)
		return fail("zero-length query should return CTIL_WW_OK with count 0");

	ctil_ww_free(&ww);
	ctil_ww_free(&ww); /* double-free safe */

	printf("lib_writewatch: PASS (OS write-watch active, page_size=%lu)\n", (unsigned long)ps);
	return 0;
}
