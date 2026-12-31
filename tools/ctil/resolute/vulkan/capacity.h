/* SPDX-License-Identifier: GPL-3.0-or-later
 * Presenter resource policy. All sizes refer to available bytes, not heap indices.
 * Storage for upload handles and binding numbers is shared with the shader ABI. */
#ifndef XSPE_VK_CAPACITY_H
#define XSPE_VK_CAPACITY_H
#include <stdint.h>

enum { VKP_CHUNK_SLOTS = 8, VKP_TEXTURE_SLOTS = 32, VKP_IMAGE_SLOTS = 4096 };

struct vkp_capacity {
	uint64_t pool_bytes;
	uint32_t upload, chunk, writeback, ssbo, alignment, cache, images, pool, textures, sets, storage;
	uint32_t comp_sets_max, so_sets;
};

static uint64_t vkp_less(uint64_t a, uint64_t b) { return a < b ? a : b; }

static uint32_t vkp_pow2(uint64_t size)
{
	uint32_t n = 1;
	if (!size)
		return 0;
	while (n <= (size >> 1) && n < (1u << 30))
		n <<= 1;
	return n;
}

/* Leave room for guest resources, other processes and allocation padding. Reserve at
 * most 1/16 for uploads, 1/128 for transfers (subject to the GS minimum) and 1/8 for evictable targets. Power
 * of two chunks divide both the upload space and its double-buffered slots. */
static int vkp_capacity_for(struct vkp_capacity *c, uint64_t host, uint64_t local,
	uint64_t allocation, uint32_t ssbo, uint64_t storage_align, uint64_t copy_align,
	uint64_t atom, uint32_t sampled, uint32_t samplers, uint32_t storage,
	uint32_t bound_sets, uint32_t allocations)
{
	uint64_t visible = vkp_less(host, local);
	uint64_t alignment = copy_align > atom ? copy_align : atom;
	uint32_t slots = (uint32_t)vkp_less(allocations / 2, VKP_IMAGE_SLOTS);
	if (bound_sets < 4 || !sampled || !samplers || !storage || !slots || !alignment ||
	    alignment > UINT32_MAX || !storage_align)
		return -1;
	c->alignment = alignment < 4 ? 4 : (uint32_t)alignment;
	c->chunk = vkp_pow2(vkp_less(allocation, ssbo));
	c->upload = vkp_pow2(vkp_less(visible / 16, (uint64_t)c->chunk * VKP_CHUNK_SLOTS));
	if (c->chunk > c->upload)
		c->chunk = c->upload;
	c->writeback = vkp_pow2(vkp_less(visible / 128, allocation));
	/* The GS can transfer its whole 4 MiB into the lower half. Two UBOs
	   and the program data must fit in each usable upload chunk. */
	if (c->writeback < (8u << 20) && visible / 16 >= (8u << 20) && allocation >= (8u << 20))
		c->writeback = 8u << 20;
	if (c->writeback < (8u << 20) || c->writeback / 4 < c->alignment ||
	    c->chunk < (2u << 20) || c->chunk / 2 < storage_align)
		return -1;
	/* Persistent device-local compute SSBO writeback pool: survives across flush/present slots
	   (bit 31 tags offsets into this pool, so vkp_pow2's <= 1 GiB cap guarantees bit 31 == 0). */
	c->ssbo = vkp_pow2(vkp_less(local / 256, vkp_less(allocation, ssbo)));
	if (c->ssbo < c->writeback && local / 32 >= c->writeback &&
	    allocation >= c->writeback && ssbo >= c->writeback)
		c->ssbo = c->writeback;
	c->pool_bytes = local / 8;
	c->cache = vkp_pow2(visible / 256);
	c->images = (uint32_t)vkp_less(slots, local >> 20);
	c->pool = (uint32_t)vkp_less(c->images / 2, c->pool_bytes >> 21);
	c->textures = (uint32_t)vkp_less(VKP_TEXTURE_SLOTS, vkp_less(sampled, samplers));
	c->storage = storage;
	/* maxBoundDescriptorSets limits set indices in the layout, not the number
	   of draws in a pool. Budget one aligned descriptor table per draw, and allow
	   compute descriptor pools to grow dynamically up to 1/64 of visible memory per slot. */
	{
		uint64_t set_stride = (uint64_t)c->textures * 32 + c->alignment;
		c->sets = (uint32_t)vkp_less(UINT32_MAX / VKP_TEXTURE_SLOTS, visible / 1024 / set_stride);
		c->comp_sets_max = (uint32_t)vkp_less(UINT32_MAX / VKP_TEXTURE_SLOTS, visible / 64 / set_stride);
		if (c->comp_sets_max < c->sets)
			c->comp_sets_max = c->sets;
		c->so_sets = (uint32_t)vkp_less(c->sets, visible >> 21);
		if (c->so_sets == 0 && c->sets > 0)
			c->so_sets = 1;
	}
	return c->sets && c->pool ? 0 : -1;
}

/* Plan upload ring sizing and BAR1 chunk placement for a declarative BAR upload cap.
 * Pure and device-free: callers pass the capacity-planned upload/chunk bytes, the cost model's
 * bar_cap (0 = uncapped), and the BAR1 heap's free bytes. When bar_cap > 0 and >= 32 MiB,
 * target half of bar_cap per chunk (down to 2 MiB) so double-buffered frame slots each get a
 * BAR1 head chunk without exceeding bar_cap; cap total ring size to VKP_CHUNK_SLOTS chunks,
 * require 16x ring headroom on the BAR1 heap (rejecting 256 MiB non-ReBAR), and place BAR1
 * bits on slot 0's head, slot 1's head, then remaining chunks in order. */
static void vkp_bar_upload_plan(uint32_t upload, uint32_t chunk, uint32_t bar_cap, uint64_t bar_heap_free,
	uint32_t *out_upload, uint32_t *out_chunk, uint32_t *out_bar_mask)
{
	uint32_t u = upload, c = chunk, up_n, bar_chunks, has_tcb, avail, slot1_first, mask = 0u, rem, k;
	if (!upload || !chunk) {
		*out_upload = upload;
		*out_chunk = chunk;
		*out_bar_mask = 0u;
		return;
	}
	if (bar_cap == 0u) {
		up_n = upload / chunk;
		if (up_n > VKP_CHUNK_SLOTS)
			up_n = VKP_CHUNK_SLOTS;
		if (bar_heap_free >= 16ull * upload && up_n > 0u)
			mask = (up_n >= 32u) ? ~0u : ((1u << up_n) - 1u);
		*out_upload = upload;
		*out_chunk = chunk;
		*out_bar_mask = mask;
		return;
	}
	{
		uint32_t target = (bar_cap >= (32u << 20)) ? (bar_cap / 2u) : bar_cap;
		while (c > target && (c >> 1) >= (2u << 20))
			c >>= 1;
	}
	if (c > bar_cap) {
		*out_upload = upload;
		*out_chunk = chunk;
		*out_bar_mask = 0u;
		return;
	}
	if (u / c > VKP_CHUNK_SLOTS)
		u = c * VKP_CHUNK_SLOTS;
	if (bar_heap_free < 16ull * u) {
		*out_upload = upload;
		*out_chunk = chunk;
		*out_bar_mask = 0u;
		return;
	}
	up_n = u / c;
	has_tcb = (up_n >= 3u && (c >= (32u << 20) || (u >= (128u << 20) && c >= (16u << 20)))) ? 1u : 0u;
	avail = up_n - has_tcb;
	slot1_first = (avail & ~1u) / 2u;
	bar_chunks = bar_cap / c;
	if (bar_chunks > up_n)
		bar_chunks = up_n;
	rem = bar_chunks;
	if (rem > 0u && up_n > 0u) {
		mask |= 1u << 0;
		rem--;
	}
	if (rem > 0u && slot1_first > 0u && slot1_first < up_n) {
		mask |= 1u << slot1_first;
		rem--;
	}
	for (k = 0u; k < up_n && rem > 0u; k++) {
		if (!(mask & (1u << k))) {
			mask |= 1u << k;
			rem--;
		}
	}
	*out_upload = u;
	*out_chunk = c;
	*out_bar_mask = mask;
}
#endif
