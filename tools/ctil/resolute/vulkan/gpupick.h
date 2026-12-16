/* SPDX-License-Identifier: GPL-3.0-or-later */
/* gpupick.h: which of the system's Vulkan GPUs a run opens (docs/run.md, "The GPU a run opens").
 *
 * A device build's facts (its limits, formats, cost model) are of one GPU, which cmake/vkgpuid.cmake
 * wrote into <build>/gen/vkgpu.h by identity: vendorID, deviceID, driverID and deviceUUID. The run
 * opens that GPU wherever the loader enumerates it, so that another driver installed, or one left
 * out (VK_DRIVER_FILES), cannot move it to another GPU:
 *
 *   1. KIT_VK_DEVICE=<n> (CTIL_ENV("VK_DEVICE")) opens device n of the enumeration; a value that is no
 *      device of the system is said and not used.
 *   2. Else, a build with a device (CTIL_VK_GPU_VENDOR): the GPUs with its vendorID, deviceID and
 *      driverID (0: any); among several, the one with its deviceUUID, else the one at its place at
 *      configure (CTIL_VK_GPU_INDEX), else the first. None: the run refuses to open a GPU (its facts
 *      are of a GPU this system does not have), and says KIT_VK_DEVICE.
 *   3. Else (a build of spec, profile or dynamic limits): the first discrete GPU, else device 0.
 *
 * Plain C over the properties, with no Vulkan call: the presenter (present.c) and the GPU test runners
 * fill VkGpuId for each device; tests/present/gpupick.c checks it against stand-ins. */
#ifndef CTIL_VULKAN_GPUPICK_H
#define CTIL_VULKAN_GPUPICK_H
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

typedef struct VkGpuId {
	uint32_t vendor, device, driver; /* driver: VkDriverId, 0 when the device does not say */
	int discrete;                    /* VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU */
	int cpu;                         /* VK_PHYSICAL_DEVICE_TYPE_CPU */
	int has_uuid;
	uint8_t uuid[16];
} VkGpuId;

/* driver/provider tier for exposing all candidates as data; measured cost beats tier once probed */
enum { VKGPU_TIER_SOFTWARE = 0, VKGPU_TIER_WRAPPER = 1, VKGPU_TIER_NATIVE = 2 };

/* Named Khronos VkDriverId constants (from vulkan_core.h when included, else standalone header fallback) */
#ifdef VK_DRIVER_ID_GOOGLE_SWIFTSHADER
#define VKGPU_DRV_GOOGLE_SWIFTSHADER VK_DRIVER_ID_GOOGLE_SWIFTSHADER
#else
#define VKGPU_DRV_GOOGLE_SWIFTSHADER 10u
#endif
#ifdef VK_DRIVER_ID_MESA_LLVMPIPE
#define VKGPU_DRV_MESA_LLVMPIPE VK_DRIVER_ID_MESA_LLVMPIPE
#else
#define VKGPU_DRV_MESA_LLVMPIPE 13u
#endif
#ifdef VK_DRIVER_ID_MESA_VENUS
#define VKGPU_DRV_MESA_VENUS VK_DRIVER_ID_MESA_VENUS
#else
#define VKGPU_DRV_MESA_VENUS 22u
#endif
#ifdef VK_DRIVER_ID_MESA_DOZEN
#define VKGPU_DRV_MESA_DOZEN VK_DRIVER_ID_MESA_DOZEN
#else
#define VKGPU_DRV_MESA_DOZEN 23u
#endif
#ifdef VK_DRIVER_ID_MESA_KOSMICKRISP
#define VKGPU_DRV_MESA_KOSMICKRISP VK_DRIVER_ID_MESA_KOSMICKRISP
#else
#define VKGPU_DRV_MESA_KOSMICKRISP 28u
#endif
#ifdef VK_DRIVER_ID_MESA_GFXSTREAM
#define VKGPU_DRV_MESA_GFXSTREAM VK_DRIVER_ID_MESA_GFXSTREAM
#else
#define VKGPU_DRV_MESA_GFXSTREAM 29u
#endif
#ifdef VK_DRIVER_ID_NVIDIA_PROPRIETARY
#define VKGPU_DRV_NVIDIA_PROPRIETARY VK_DRIVER_ID_NVIDIA_PROPRIETARY
#else
#define VKGPU_DRV_NVIDIA_PROPRIETARY 4u
#endif
#ifdef VK_DRIVER_ID_AMD_PROPRIETARY
#define VKGPU_DRV_AMD_PROPRIETARY VK_DRIVER_ID_AMD_PROPRIETARY
#else
#define VKGPU_DRV_AMD_PROPRIETARY 1u
#endif
#ifdef VK_DRIVER_ID_INTEL_OPEN_SOURCE_MESA
#define VKGPU_DRV_INTEL_OPEN_SOURCE_MESA VK_DRIVER_ID_INTEL_OPEN_SOURCE_MESA
#else
#define VKGPU_DRV_INTEL_OPEN_SOURCE_MESA 6u
#endif
#ifdef VK_DRIVER_ID_MESA_NVK
#define VKGPU_DRV_MESA_NVK VK_DRIVER_ID_MESA_NVK
#else
#define VKGPU_DRV_MESA_NVK 24u
#endif

static inline int vkgpu_driver_tier(uint32_t driver_id, int is_cpu)
{
	if (is_cpu || driver_id == VKGPU_DRV_GOOGLE_SWIFTSHADER || driver_id == VKGPU_DRV_MESA_LLVMPIPE)
		return VKGPU_TIER_SOFTWARE;
	if (driver_id == VKGPU_DRV_MESA_VENUS || driver_id == VKGPU_DRV_MESA_DOZEN ||
	    driver_id == VKGPU_DRV_MESA_KOSMICKRISP || driver_id == VKGPU_DRV_MESA_GFXSTREAM)
		return VKGPU_TIER_WRAPPER;
	return VKGPU_TIER_NATIVE;
}

/* Classify every enumerated device by tier and mark shadowed[i] = 1 when another device with the same
 * (vendor, device) has a strictly higher driver tier (all devices remain in HAVE for cost-model selection). */
static inline void vkgpu_classify(const VkGpuId *have, uint32_t n, uint8_t *tiers, uint8_t *shadowed)
{
	uint32_t i, j;
	for (i = 0; i < n; i++) {
		tiers[i] = (uint8_t)vkgpu_driver_tier(have[i].driver, have[i].cpu);
		shadowed[i] = 0;
	}
	for (i = 0; i < n; i++) {
		if (!have[i].vendor && !have[i].device)
			continue;
		for (j = 0; j < n; j++) {
			if (i != j && have[j].vendor == have[i].vendor && have[j].device == have[i].device &&
			    tiers[j] > tiers[i]) {
				shadowed[i] = 1;
				break;
			}
		}
	}
}

/* the build's device, as gen/vkgpu.h gives it; has_uuid 0 when its UUID was not known */
typedef struct VkGpuWant {
	const char *name;
	uint32_t vendor, device, driver;
	int index; /* its place at configure */
	int has_uuid;
	uint8_t uuid[16];
} VkGpuWant;

/* "6d657361..." (32 hex digits) into U; 0 when S is not that */
static inline int vkgpu_parse_uuid(const char *s, uint8_t u[16])
{
	int i;
	if (!s || strlen(s) != 32)
		return 0;
	for (i = 0; i < 32; i++) {
		char c = s[i];
		int v = c >= '0' && c <= '9' ? c - '0' : c >= 'a' && c <= 'f' ? c - 'a' + 10 : c >= 'A' && c <= 'F' ? c - 'A' + 10 : -1;
		if (v < 0)
			return 0;
		if (i & 1)
			u[i / 2] = (uint8_t)(u[i / 2] | v);
		else
			u[i / 2] = (uint8_t)(v << 4);
	}
	return 1;
}

enum { VKGPU_ENV = 1, VKGPU_BUILD, VKGPU_DISCRETE, VKGPU_FIRST, VKGPU_ABSENT };

/* the device of HAVE[0..N) a run opens, or -1 (WHY VKGPU_ABSENT: the build's device is not there).
 * ENV: KIT_VK_DEVICE's value or NULL; *ENV_BAD set when it is given and no device. WANT: the build's
 * device or NULL. */
static inline int vkgpu_choose(const VkGpuId *have, uint32_t n, const char *env, const VkGpuWant *want, int *why,
			int *env_bad)
{
	uint32_t i;
	int pick = -1;
	*env_bad = 0;
	if (n == 0) {
		*why = VKGPU_ABSENT;
		return -1;
	}
	if (env) {
		char *end;
		unsigned long given = strtoul(env, &end, 10);
		if (end != env && !*end && given < n) {
			*why = VKGPU_ENV;
			return (int)given;
		}
		*env_bad = 1;
	}
	if (want) {
		for (i = 0; i < n; i++) {
			if (have[i].vendor != want->vendor || have[i].device != want->device)
				continue;
			if (want->driver && have[i].driver != want->driver)
				continue;
			if (want->has_uuid && have[i].has_uuid && !memcmp(have[i].uuid, want->uuid, 16)) {
				pick = (int)i; /* the very device */
				break;
			}
			if (pick < 0 || (int)i == want->index)
				pick = (int)i;
		}
		*why = pick >= 0 ? VKGPU_BUILD : VKGPU_ABSENT;
		return pick;
	}
	pick = -1;
	{
		int best_tier = -1;
		for (i = 0; i < n; i++) {
			int t = vkgpu_driver_tier(have[i].driver, have[i].cpu);
			if (have[i].discrete && t > best_tier) {
				best_tier = t;
				pick = (int)i;
			}
		}
		if (pick >= 0) {
			*why = VKGPU_DISCRETE;
			return pick;
		}
		for (i = 0; i < n; i++) {
			int t = vkgpu_driver_tier(have[i].driver, have[i].cpu);
			if (t > best_tier) {
				best_tier = t;
				pick = (int)i;
			}
		}
	}
	*why = VKGPU_FIRST;
	return pick >= 0 ? pick : 0;
}

/* the build's device from gen/vkgpu.h into W; 0 when the build has none */
static inline int vkgpu_build_want(VkGpuWant *w)
{
	memset(w, 0, sizeof *w);
#ifdef CTIL_VK_GPU_VENDOR
	w->name = CTIL_VK_GPU_NAME;
	w->vendor = CTIL_VK_GPU_VENDOR;
	w->device = CTIL_VK_GPU_DEVICE;
	w->driver = CTIL_VK_GPU_DRIVER;
	w->index = CTIL_VK_GPU_INDEX;
	w->has_uuid = vkgpu_parse_uuid(CTIL_VK_GPU_UUID, w->uuid);
	return 1;
#else
	return 0;
#endif
}

#if defined(VK_VERSION_1_2) && !defined(VK_NO_PROTOTYPES)
/* PD's identity (with <vulkan/vulkan.h> included first): its driverID and deviceUUID where it has Vulkan 1.2 */
static inline void vkgpu_id_of(VkPhysicalDevice pd, VkGpuId *id)
{
	VkPhysicalDeviceProperties pp;
	memset(id, 0, sizeof *id);
	vkGetPhysicalDeviceProperties(pd, &pp);
	id->vendor = pp.vendorID;
	id->device = pp.deviceID;
	id->discrete = pp.deviceType == VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU;
	id->cpu = pp.deviceType == VK_PHYSICAL_DEVICE_TYPE_CPU;
	if (VK_API_VERSION_MAJOR(pp.apiVersion) > 1 || VK_API_VERSION_MINOR(pp.apiVersion) >= 2) {
		VkPhysicalDeviceProperties2 p2;
		VkPhysicalDeviceDriverProperties dp;
		VkPhysicalDeviceIDProperties ip;
		memset(&p2, 0, sizeof p2);
		memset(&dp, 0, sizeof dp);
		memset(&ip, 0, sizeof ip);
		p2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2;
		dp.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DRIVER_PROPERTIES;
		ip.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_ID_PROPERTIES;
		p2.pNext = &dp;
		dp.pNext = &ip;
		vkGetPhysicalDeviceProperties2(pd, &p2);
		id->driver = (uint32_t)dp.driverID;
		id->has_uuid = 1;
		memcpy(id->uuid, ip.deviceUUID, 16);
	}
}
#endif

#endif
