/* gpudisp.h - runtime GPU slot discovery as data for ctil (tools/btil/src/gpudisp.c).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef CTIL_GPUDISP_H
#define CTIL_GPUDISP_H

#include <stdint.h>

#define CTIL_GPU_SLOTS_MAX 16

enum {
	CTIL_GPU_TIER_SOFTWARE = 0,
	CTIL_GPU_TIER_WRAPPER = 1,
	CTIL_GPU_TIER_NATIVE = 2,
	CTIL_GPU_TIER_RAW = 3
};

struct ctil_gpu_slot {
	uint32_t index;
	const char *backend; /* "vk", "amdgpu", "i915", "adreno", ... */
	uint32_t vendor_id;
	uint32_t device_id;
	uint32_t driver_id;
	uint32_t driver_version;
	uint8_t tier;     /* CTIL_GPU_TIER_* */
	uint8_t shadowed; /* 1 when same (vendor, device) has a strictly higher tier */
	uint8_t discrete;
	uint8_t uma;
	uint8_t int64_ok;
	uint8_t ban_opsrem;
	uint32_t compute_queues;
	uint32_t shared_mem_bytes;
	uint32_t max_wg_invocations;
	uint64_t vram_mib;
	char name[256];
};

/* Discover currently available GPU slots without filtering candidates out; returns 0..max_slots. */
uint32_t ctil_gpu_discover(struct ctil_gpu_slot *out, uint32_t max_slots);

#endif
