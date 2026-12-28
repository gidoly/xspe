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
	return 0;
}
