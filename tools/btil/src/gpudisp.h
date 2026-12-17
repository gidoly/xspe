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

struct ctil_gpu_probe {
	uint32_t index;
	uint8_t ok;             /* 1 when compute probe executed, verified, and produced timings */
	uint8_t used_timestamp; /* 1 when GPU timestamp queries measured compute throughput */
	uint64_t launch_fs;     /* submit+wait round-trip latency of 1-WG dispatch (fs) */
	uint64_t wg_fs;         /* marginal GPU execution time per 64-invocation ALU workgroup (fs) */
	uint64_t op_fs;         /* effective time per 32-bit ALU op across the device (fs) */
	uint64_t copy_mbps;     /* host-visible -> device-local copy rate (MB/s), 0 if UMA/unmeasured */
	uint64_t cost_fs;       /* composite 64-WG reference batch cost (launch_fs + 64 * wg_fs, fs) */
};

struct ctil_cpu_probe {
	uint8_t ok;       /* 1 when CPU probe executed and produced timings */
	uint64_t op_fs;   /* effective time per 32-bit ALU op on the host CPU (fs) */
	uint64_t item_fs; /* effective time per 64-step work item on the host CPU (fs) */
};

/* Run compute calibration probes on slot_index (or all compute-capable slots when slot_index == UINT32_MAX).
 * Returns count of probe records written (0..max_slots); degrades cleanly to 0 on nogpu/xcc/headless. */
uint32_t ctil_gpu_probe(uint32_t slot_index, struct ctil_gpu_probe *out, uint32_t max_slots);

/* Run a fast CPU reference calibration probe matching the GPU ALU probe kernel. */
void ctil_cpu_probe(struct ctil_cpu_probe *out);

/* Split n items in whole gran across nslots (<= CTIL_GPU_SLOTS_MAX) by calibrated
 * launch[k] + items * per[k] (femtoseconds; per[k] == 0 excludes slot k).
 * Mirrors core:gpu-split exactly; returns 1 if at least one slot participates, 0 otherwise. */
int ctil_gpu_split(uint64_t n, uint64_t gran, uint32_t nslots,
                   const uint64_t *launch, const uint64_t *per,
                   uint64_t *out, uint64_t *out_end_fs);

struct ctil_gpu_dispatch_desc {
	uint32_t slot_index;       /* discovered Vulkan slot index */
	const uint32_t *spv_words; /* GLCompute SPIR-V module words */
	uint32_t spv_word_count;
	const uint32_t *u0_words;  /* set 1 binding 0 uniform buffer words (or NULL) */
	uint32_t u0_word_count;
	uint32_t *buf_words;       /* set 2 binding 0 storage buffer words (in/out) */
	uint32_t buf_word_count;
	uint32_t groups_x;
	uint32_t groups_y;
	uint32_t groups_z;
};

/* Dispatch a compiled grvspv GLCompute SPIR-V kernel on slot_index.
 * Returns 1 on success (buf_words updated in place), 0 on failure / nogpu / xcc / headless. */
int ctil_gpu_dispatch(const struct ctil_gpu_dispatch_desc *desc);

#endif
