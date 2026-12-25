/* dx12_d24_wb.c - regression test for DX12 D24_UNORM_S8_UINT startup readback probe (#4487).
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdint.h>
#include <stdio.h>

#include "dx12.h"

static int fails = 0;

static void check_u32(const char *label, uint32_t got, uint32_t want)
{
	if (got != want) {
		fprintf(stderr, "FAIL %s: got 0x%08X want 0x%08X\n", label, got, want);
		fails++;
	}
}

int main(void)
{
	/* 1.0f clear readback: 0x3F800000 on float-backed D24S8 (e.g. vkd3d-proton on AMD) vs 0x00FFFFFF native. */
	check_u32("probe_float_1.0", (uint32_t)dx12p_d24_probe_is_float(0x3F800000u), 1u);
	check_u32("probe_native_d24", (uint32_t)dx12p_d24_probe_is_float(0x00FFFFFFu), 0u);
	check_u32("probe_native_d24_stencil", (uint32_t)dx12p_d24_probe_is_float(0xFF000000u | 0x00FFFFFFu), 0u);
	check_u32("probe_zero", (uint32_t)dx12p_d24_probe_is_float(0x00000000u), 0u);
	check_u32("probe_other_float", (uint32_t)dx12p_d24_probe_is_float(0x3F199999u), 0u);

	if (fails != 0)
		return 1;
	printf("PASS: present_dx12_d24_wb\n");
	return 0;
}
