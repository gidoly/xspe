/* SPDX-License-Identifier: GPL-3.0-or-later */
#include <assert.h>
#include <stddef.h>
#include <stdint.h>
#include "capacity.h"

#define MIB (1ull << 20)
static int plan(struct vkp_capacity *c, uint64_t bytes, uint32_t sets)
{
	return vkp_capacity_for(c, bytes, bytes, bytes / 2, 32 * MIB, 256, 128, 512,
		12, 8, 4, sets, 4096);
}

int main(void)
{
	struct vkp_capacity small, large;
	assert(VKP_IMAGE_SLOTS == 4096);
	assert(plan(&small, 2048 * MIB, 4) == 0);
	assert(small.upload == 128 * MIB && small.chunk == 32 * MIB);
	assert(small.writeback == 16 * MIB && small.ssbo == 16 * MIB && small.alignment == 512);
	assert(small.textures == 8 && small.storage == 4 && small.sets > 4);
	assert(small.comp_sets_max >= small.sets && small.so_sets >= 1 && small.so_sets <= small.sets);
	assert(small.pool_bytes == 256 * MIB && small.pool <= small.images / 2);
	assert(plan(&large, 24576 * MIB, 8) == 0);
	assert(large.images == 2048); /* allocations / 2 = 2048 */
	{
		struct vkp_capacity wide;
		assert(vkp_capacity_for(&wide, 24576 * MIB, 24576 * MIB, 12288 * MIB, 32 * MIB, 256, 128, 512,
			12, 8, 4, 8, 8192) == 0);
		assert(wide.images == VKP_IMAGE_SLOTS);
	}
	assert(large.pool_bytes > small.pool_bytes && large.cache > small.cache);
	assert(large.upload / large.chunk <= VKP_CHUNK_SLOTS);
	assert(large.writeback > small.writeback && large.ssbo == 32 * MIB && large.sets > small.sets);
	assert(large.comp_sets_max > small.comp_sets_max && large.so_sets > small.so_sets);
	assert(plan(&small, 2048 * MIB, 2) < 0);
	assert(plan(&small, 512 * MIB, 4) == 0 && small.writeback == 8 * MIB && small.ssbo == 8 * MIB);
	assert(plan(&small, 64 * MIB, 4) < 0);
	assert(plan(&small, 0, 4) < 0);
	{
		struct vkp_capacity wide;
		assert(VKP_TEXTURE_SLOTS == 32);
		assert(vkp_capacity_for(&wide, 24576 * MIB, 24576 * MIB, 12288 * MIB, 32 * MIB, 256, 128, 512,
			64, 64, 8, 8, 4096) == 0);
		assert(wide.textures == 32);
	}
	{
		size_t c0 = 4u, c1 = (size_t)(UINT32_MAX / 2u) + 1u;
		assert(!(c0 > (size_t)(UINT32_MAX / 2u) || c0 * 2u > SIZE_MAX / sizeof(void *)));
		assert(c1 > (size_t)(UINT32_MAX / 2u));
	}
	{
		uint32_t u = 0, ch = 0, mask = 0;
		/* 1. 24 GiB ReBAR + bar_cap = 32 MiB -> 128 MiB / 16 MiB, slot-0 & slot-1 heads in BAR1 */
		vkp_bar_upload_plan(1024u << 20, 1024u << 20, 32u << 20, 24576ull * MIB, &u, &ch, &mask);
		assert(u == (128u << 20) && ch == (16u << 20) && mask == ((1u << 0) | (1u << 3)));
		/* 2. 8 GiB ReBAR + bar_cap = 32 MiB -> same */
		vkp_bar_upload_plan(512u << 20, 512u << 20, 32u << 20, 8192ull * MIB, &u, &ch, &mask);
		assert(u == (128u << 20) && ch == (16u << 20) && mask == ((1u << 0) | (1u << 3)));
		/* 3. 256 MiB non-ReBAR + bar_cap = 32 MiB -> stays in host RAM (bar_mask = 0) */
		vkp_bar_upload_plan(256u << 20, 256u << 20, 32u << 20, 256ull * MIB, &u, &ch, &mask);
		assert(mask == 0u);
		/* 4. 24 GiB uncapped (bar_cap = 0) -> unchanged 1024 MiB / 1024 MiB, mask = 1u */
		vkp_bar_upload_plan(1024u << 20, 1024u << 20, 0u, 24576ull * MIB, &u, &ch, &mask);
		assert(u == (1024u << 20) && ch == (1024u << 20) && mask == 1u);
	}
	return 0;
}
