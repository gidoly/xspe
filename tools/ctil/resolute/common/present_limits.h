/* Presenter working sets. No platform headers, so the same planner runs in device-free tests.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef CTIL_PRESENT_LIMITS_H
#define CTIL_PRESENT_LIMITS_H
#include <stdint.h>

/* Storage bounds, independent of how many entries the device actually uses. */
enum { PRESENT_IMAGE_SLOTS = 4096, PRESENT_POOL_SLOTS = 1024, PRESENT_SO_BUFS = 256, PRESENT_DX_SLOTS = 2, PRESENT_MTL_SLOTS = 3 };
struct present_limits {
	uint32_t upload, images, frames;
	uint32_t tex_stage, writeback, ssbo, cs_cb, pool_count, pso_bytes;
	uint32_t samplers, extra_srv, extra_cbv;
	uint32_t so_uav_tables_per_slot, cs_uav_tables_per_slot;
	uint32_t detile_bytes, texdec_bytes, residency_cap;
	uint64_t pool_bytes;
};

static inline uint32_t present_clamp(uint64_t n, uint32_t lo, uint32_t hi)
{
	return n < lo ? lo : n > hi ? hi : (uint32_t)n;
}

/* Keep the ring a power of two so halving on allocation failure preserves alignment. */
static inline uint32_t present_ring(uint64_t bytes)
{
	uint32_t n = 1u << 20;
	while (n < (1u << 29) && n <= bytes / 2)
		n *= 2;
	return n;
}

static inline struct present_limits present_dx_limits(uint64_t budget, uint32_t tier,
						      uint32_t tex_align, uint32_t cb_align,
						      uint32_t sampler_limit, uint32_t persistent, uint32_t units)
{
	struct present_limits l = {0};
	/* Spend 1/32 on upload, 1/16 on reusable targets, and at most one pool
	 * record per 2 MiB. Keep a full shared writeback batch even on small devices. */
	l.upload = present_ring(budget / 32);
	l.frames = present_clamp(l.upload / (32u << 20), 1, PRESENT_DX_SLOTS);
	l.images = present_clamp(budget >> 21, 256, PRESENT_IMAGE_SLOTS);
	l.pool_bytes = budget / 16;
	l.pool_count = present_clamp(l.pool_bytes >> 21, 1, PRESENT_POOL_SLOTS);
	l.tex_stage = present_clamp(l.upload / 4, 16u << 20, 128u << 20);
	l.tex_stage -= l.tex_stage % (tex_align * l.frames);
	l.writeback = present_clamp(l.upload / 16, 16u << 20, 32u << 20);
	l.ssbo = present_clamp(l.upload / 4, l.writeback, 128u << 20);
	l.cs_cb = l.ssbo / 32;
	l.cs_cb -= l.cs_cb % cb_align;
	l.pso_bytes = present_clamp(l.upload / 4, 64u << 20, 128u << 20);
	l.detile_bytes = present_clamp(l.upload / 4, 16u << 20, 64u << 20);
	l.texdec_bytes = present_clamp(l.upload / 4, 64u << 20, 128u << 20);
	/* Heap capacity is distinct from per-stage limits. Budget more transient
	 * tables when the tier permits unbounded SRVs (2+) and CBVs/UAVs (3).
	 * All tiers share the sampler ceiling. Reserve only whole tables. */
	l.extra_srv = l.frames * (l.upload / tex_align / (tier >= 2 ? 16u : 32u));
	l.extra_cbv = l.frames * (l.upload / cb_align / (tier >= 3 ? 32u : 64u));
	l.so_uav_tables_per_slot = present_clamp((l.upload >> 21) * (tier >= 2 ? 2u : 1u), 32u, 256u);
	{
		uint32_t cs_want = present_clamp((l.upload >> 18) * (tier >= 3 ? 4u : tier >= 2 ? 2u : 1u), 256u, 8192u);
		uint32_t heap_cap = tier >= 3 ? 2000000u : 1000000u;
		uint32_t used = l.images + l.extra_srv + 16u + l.extra_cbv +
				l.frames * l.so_uav_tables_per_slot * 16u;
		uint32_t room_tables = (heap_cap > used) ? ((heap_cap - used) / (l.frames * 16u)) : 0u;
		l.cs_uav_tables_per_slot = cs_want < room_tables ? cs_want : room_tables;
	}
	l.samplers = persistent + (sampler_limit - persistent) / (units * l.frames) * (units * l.frames);
	return l;
}

static inline struct present_limits present_mtl_limits(uint64_t working_set, uint64_t max_buffer)
{
	struct present_limits l = {0};
	/* Shared uploads compete with textures and render targets in the same working set. */
	uint64_t bytes = working_set / 256;
	l.upload = present_ring(bytes < max_buffer ? bytes : max_buffer);
	if (l.upload > max_buffer)
		l.upload = (uint32_t)max_buffer;
	l.images = present_clamp(working_set >> 22, 256, PRESENT_IMAGE_SLOTS);
	l.frames = present_clamp(l.upload / (8u << 20), 1, PRESENT_MTL_SLOTS);
	l.residency_cap = present_clamp(l.images / 8, 64u, 512u);
	return l;
}
#endif
