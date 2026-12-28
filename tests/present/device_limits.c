/* Exercise the production planner without a graphics SDK. Lisp checks each result.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdio.h>
#include "present_limits.h"

static void metal(unsigned gib, unsigned max_mib)
{
	struct present_limits p = present_mtl_limits((uint64_t)gib << 30, (uint64_t)max_mib << 20);
	printf("(check-mtl %u %u %u %u %u %u)\n", gib, max_mib, p.upload, p.images, p.frames, p.residency_cap);
}

int main(void)
{
	unsigned tier, gib;
	for (tier = 1; tier <= 3; ++tier) {
		for (gib = 2; gib <= 16; gib *= 8) {
			struct present_limits p = present_dx_limits((uint64_t)gib << 30, tier, 512, 256, 2048, 256, 32);
			printf("(check-dx %u %u %u %u %u %u %u %u %u %llu %u %u %u %u %u %u %u %u)\n",
			       tier, gib, p.upload, p.images, p.frames, p.tex_stage, p.writeback, p.ssbo, p.cs_cb,
			       (unsigned long long)p.pool_bytes, p.pool_count, p.pso_bytes, p.extra_srv, p.extra_cbv,
			       p.so_uav_tables_per_slot, p.cs_uav_tables_per_slot, p.detile_bytes, p.texdec_bytes);
			printf("(check-samplers %u %u)\n", p.samplers, p.frames);
		}
	}
	metal(4, 1024);
	metal(32, 4096);
	metal(32, 9);
	return 0;
}
