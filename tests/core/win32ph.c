/* win32ph.c - Win32 MEM_RESERVE_PLACEHOLDER split checks across commit and aliasing (fail-before -> pass-after).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdio.h>
#include <stdlib.h>

#include "unix.h"

static uint32_t g_tag = 0xCAFEBABEu;
const struct ctil_state_var CTIL_N(state)[] = {
	{"tag", &g_tag, sizeof g_tag},
	{NULL, NULL, 0}
};

static void check(int ok, const char *what)
{
	if (!ok) {
		fprintf(stderr, "win32ph failed: %s\n", what);
		abort();
	}
}

static void check_wmem_patterns(void)
{
	const uint64_t base = 0x10000000ull;
	const uint64_t a_base = 0x20000000ull;
	const uint64_t src = 0x20000000ull;

	CTIL_N(host_wmem_reserve)(39);

	/* 1. Multi-chunk VEH / try_commit_in on tail chunks and single-chunk gaps. */
	CTIL_N(host_wmem_write32)(base + 0x00000u, 0x11110000u);
	CTIL_N(host_wmem_write32)(base + 0x80000u, 0x11110008u);
	CTIL_N(host_wmem_write32)(base + 0x50000u, 0x11110005u);
	CTIL_N(host_wmem_write32)(base + 0x40000u, 0x11110004u); /* tail of [0x10000, 0x50000) */
	CTIL_N(host_wmem_write32)(base + 0x70000u, 0x11110007u); /* tail of [0x60000, 0x80000) */
	CTIL_N(host_wmem_write32)(base + 0x20000u, 0x11110002u);
	CTIL_N(host_wmem_write32)(base + 0x30000u, 0x11110003u); /* 64 KiB gap [0x30000, 0x40000) */
	CTIL_N(host_wmem_write32)(base + 0x60000u, 0x11110006u); /* 64 KiB gap [0x60000, 0x70000) */
	CTIL_N(host_wmem_write32)(base + 0x10000u, 0x11110001u); /* 64 KiB gap [0x10000, 0x20000) */
	check(CTIL_N(host_wmem_read32)(base + 0x40000u) == 0x11110004u, "wmem tail 0x40000");
	check(CTIL_N(host_wmem_read32)(base + 0x70000u) == 0x11110007u, "wmem tail 0x70000");
	check(CTIL_N(host_wmem_read32)(base + 0x30000u) == 0x11110003u, "wmem gap 0x30000");
	check(CTIL_N(host_wmem_read32)(base + 0x10000u) == 0x11110001u, "wmem gap 0x10000");

	/* Decommit and re-commit inside an already-split placeholder chunk. */
	CTIL_N(host_wmem_zero)(base + 0x40000u, 0x10000u);
	CTIL_N(host_wmem_write32)(base + 0x41000u, 0x22220004u);
	check(CTIL_N(host_wmem_read32)(base + 0x41000u) == 0x22220004u, "wmem recommit 0x41000");

	/* Exact mxdraw commit sequence relative to base 0x2000000000 (0x00, 0x50, 0x80, 0x40). */
	CTIL_N(host_wmem_write32)(0x2000000000ull + 0x00000u, 0xA0000000u);
	CTIL_N(host_wmem_write32)(0x2000000000ull + 0x50000u, 0xA0050000u);
	CTIL_N(host_wmem_write32)(0x2000000000ull + 0x80000u, 0xA0080000u);
	CTIL_N(host_wmem_write32)(0x2000000000ull + 0x40000u, 0xA0040000u);
	check(CTIL_N(host_wmem_read32)(0x2000000000ull + 0x40000u) == 0xA0040000u, "wmem mxdraw 0x40000");

	/* 2. alias_clear_chunk on tail chunks and single-chunk MEM_RESERVE placeholder gaps. */
	CTIL_N(host_wmem_write32)(src + 0x00000u, 0xDEADBEEFu);
	CTIL_N(host_wmem_write32)(a_base + 0x80000u, 0x33330008u);
	CTIL_N(host_wmem_write32)(a_base + 0x50000u, 0x33330005u);
	CTIL_N(host_wmem_write32)(a_base + 0x20000u, 0x33330002u);

	CTIL_N(host_wmem_alias)(a_base + 0x40000u, src, 0x10000u); /* tail of [0x30000, 0x50000) */
	CTIL_N(host_wmem_alias)(a_base + 0x70000u, src, 0x10000u); /* tail of [0x60000, 0x80000) */
	CTIL_N(host_wmem_alias)(a_base + 0x30000u, src, 0x10000u); /* 64 KiB gap [0x30000, 0x40000) */
	check(CTIL_N(host_wmem_read32)(a_base + 0x40000u) == 0xDEADBEEFu, "wmem alias tail 0x40000");
	check(CTIL_N(host_wmem_read32)(a_base + 0x70000u) == 0xDEADBEEFu, "wmem alias tail 0x70000");
	check(CTIL_N(host_wmem_read32)(a_base + 0x30000u) == 0xDEADBEEFu, "wmem alias gap 0x30000");

	/* host_wmem_unalias on an untouched single-chunk gap [0x60000, 0x70000). */
	CTIL_N(host_wmem_unalias)(a_base + 0x60000u, 0x10000u);
	CTIL_N(host_wmem_unalias)(a_base + 0x40000u, 0x10000u);
	CTIL_N(host_wmem_unalias)(a_base + 0x70000u, 0x10000u);
	CTIL_N(host_wmem_unalias)(a_base + 0x30000u, 0x10000u);
}

static void check_fmem_patterns(void)
{
	const uint32_t base = 0x10000000u;
	const uint32_t a_base = 0x20000000u;

	CTIL_N(host_mem_write32)(base + 0x00000u, 0x44440000u);
	CTIL_N(host_mem_write32)(base + 0x80000u, 0x44440008u);
	CTIL_N(host_mem_write32)(base + 0x50000u, 0x44440005u);
	CTIL_N(host_mem_write32)(base + 0x40000u, 0x44440004u);
	CTIL_N(host_mem_write32)(base + 0x20000u, 0x44440002u);
	CTIL_N(host_mem_write32)(base + 0x30000u, 0x44440003u);
	check(CTIL_N(host_mem_read32)(base + 0x40000u) == 0x44440004u, "fmem tail 0x40000");
	check(CTIL_N(host_mem_read32)(base + 0x30000u) == 0x44440003u, "fmem gap 0x30000");

	CTIL_N(host_mem_write32)(a_base + 0x00000u, 0x55551234u);
	CTIL_N(host_mem_write32)(a_base + 0x50000u, 0x55550005u);
	CTIL_N(host_mem_write32)(a_base + 0x20000u, 0x55550002u);
	CTIL_N(host_fmem_alias)(a_base + 0x40000u, a_base + 0x00000u, 0x10000u);
	CTIL_N(host_fmem_alias)(a_base + 0x30000u, a_base + 0x00000u, 0x10000u);
	check(CTIL_N(host_mem_read32)(a_base + 0x40000u) == 0x55551234u, "fmem alias tail 0x40000");
	check(CTIL_N(host_mem_read32)(a_base + 0x30000u) == 0x55551234u, "fmem alias gap 0x30000");
	CTIL_N(host_fmem_unalias)(a_base + 0x10000u, 0x10000u);
	CTIL_N(host_fmem_unalias)(a_base + 0x40000u, 0x10000u);
	CTIL_N(host_fmem_unalias)(a_base + 0x30000u, 0x10000u);
}

void CTIL_N(main)(void)
{
	check_wmem_patterns();
	check_fmem_patterns();
	printf("win32ph ok\n");
}
