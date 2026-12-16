/* gpudisp.c - backend-agnostic runtime GPU slot discovery for ctil (Phase 1.5, docs/plan.md).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Loads Vulkan dynamically at runtime (never hard-linked; degrades cleanly to 0 slots on nogpu,
 * xcc, headless, or cross-compile builds) and reports all enumerated candidates with driver tier,
 * (vendor, device) shadowing metadata, queue/UMA/int64 properties, and bans.h compute flags as
 * plain data to core:gpuslot. Zero environment-variable reads (tools/ci/check-getenv.py). */
#include "gpudisp.h"

#include <string.h>

#if !defined(CTIL_NO_GPU) && !defined(__XCC__) && defined(CTIL_HAVE_VULKAN_H)

#include "gpupick.h"
#include "bans.h"

#define VK_NO_PROTOTYPES
#include <vulkan/vulkan.h>

#ifdef _WIN32
typedef void (*ctil_dyn_fn)(void);
__declspec(dllimport) void *__stdcall LoadLibraryA(const char *);
__declspec(dllimport) ctil_dyn_fn __stdcall GetProcAddress(void *, const char *);
__declspec(dllimport) int __stdcall FreeLibrary(void *);

static void *vk_dlopen(void) { return LoadLibraryA("vulkan-1.dll"); }
static void vk_dlclose(void *h) { if (h) FreeLibrary(h); }
static PFN_vkVoidFunction vk_dlsym_gipa(void *h)
{
	union {
		ctil_dyn_fn fn;
		PFN_vkVoidFunction vk;
	} u;
	u.fn = GetProcAddress(h, "vkGetInstanceProcAddr");
	return u.vk;
}
static const char *ctil_sys_name(void) { return "windows"; }
#elif defined(__unix__) || defined(__APPLE__)
#include <dlfcn.h>

static void *vk_dlopen(void)
{
#ifdef __APPLE__
	void *h = dlopen("libvulkan.1.dylib", RTLD_LAZY | RTLD_LOCAL);
	return h ? h : dlopen("libMoltenVK.dylib", RTLD_LAZY | RTLD_LOCAL);
#else
	void *h = dlopen("libvulkan.so.1", RTLD_LAZY | RTLD_LOCAL);
	return h ? h : dlopen("libvulkan.so", RTLD_LAZY | RTLD_LOCAL);
#endif
}
static void vk_dlclose(void *h) { if (h) dlclose(h); }
static PFN_vkVoidFunction vk_dlsym_gipa(void *h)
{
	union {
		void *p;
		PFN_vkVoidFunction vk;
	} u;
	u.p = dlsym(h, "vkGetInstanceProcAddr");
	return u.vk;
}
static const char *ctil_sys_name(void)
{
#ifdef __linux__
	return "linux";
#elif defined(__FreeBSD__)
	return "freebsd";
#elif defined(__APPLE__)
	return "macos";
#else
	return "unix";
#endif
}
#else
static void *vk_dlopen(void) { return NULL; }
static void vk_dlclose(void *h) { (void)h; }
static PFN_vkVoidFunction vk_dlsym_gipa(void *h) { (void)h; return NULL; }
static const char *ctil_sys_name(void) { return "any"; }
#endif

static uint32_t ctil_discover_vk(struct ctil_gpu_slot *out, uint32_t max_slots)
{
	void *lib = vk_dlopen();
	PFN_vkGetInstanceProcAddr p_gipa;
	PFN_vkCreateInstance p_create;
	PFN_vkDestroyInstance p_destroy;
	PFN_vkEnumeratePhysicalDevices p_enum;
	PFN_vkGetPhysicalDeviceProperties p_props;
	PFN_vkGetPhysicalDeviceProperties2 p_props2;
	PFN_vkGetPhysicalDeviceFeatures p_feats;
	PFN_vkGetPhysicalDeviceQueueFamilyProperties p_queues;
	PFN_vkGetPhysicalDeviceMemoryProperties p_mem;
	VkApplicationInfo app;
	VkInstanceCreateInfo ici;
	VkInstance inst = VK_NULL_HANDLE;
	VkPhysicalDevice pds[CTIL_GPU_SLOTS_MAX];
	VkGpuId ids[CTIL_GPU_SLOTS_MAX];
	char name_bufs[CTIL_GPU_SLOTS_MAX][256];
	const char *name_ptrs[CTIL_GPU_SLOTS_MAX];
	uint8_t tiers[CTIL_GPU_SLOTS_MAX], shadowed[CTIL_GPU_SLOTS_MAX];
	uint32_t ndevs = 0, n = 0, i;

	if (!lib || max_slots == 0)
		goto done;
	{
		union {
			PFN_vkVoidFunction vf;
			PFN_vkGetInstanceProcAddr gipa;
		} u;
		u.vf = vk_dlsym_gipa(lib);
		p_gipa = u.gipa;
	}
	if (!p_gipa)
		goto done;

#define VK_SYM(dst, name)                               \
	do {                                            \
		union {                                 \
			PFN_vkVoidFunction vf;          \
			__typeof__(dst) fn;             \
		} _u;                                   \
		_u.vf = p_gipa(inst, name);             \
		dst = _u.fn;                            \
	} while (0)

	VK_SYM(p_create, "vkCreateInstance");
	if (!p_create)
		goto done;

	memset(&app, 0, sizeof app);
	app.sType = VK_STRUCTURE_TYPE_APPLICATION_INFO;
	app.pApplicationName = "xspe-ctil";
	app.apiVersion = VK_MAKE_API_VERSION(0, 1, 2, 0);
	memset(&ici, 0, sizeof ici);
	ici.sType = VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO;
	ici.pApplicationInfo = &app;
	if (p_create(&ici, NULL, &inst) != VK_SUCCESS || !inst) {
		app.apiVersion = VK_MAKE_API_VERSION(0, 1, 0, 0);
		if (p_create(&ici, NULL, &inst) != VK_SUCCESS || !inst)
			goto done;
	}

	VK_SYM(p_destroy, "vkDestroyInstance");
	VK_SYM(p_enum, "vkEnumeratePhysicalDevices");
	VK_SYM(p_props, "vkGetPhysicalDeviceProperties");
	VK_SYM(p_props2, "vkGetPhysicalDeviceProperties2");
	VK_SYM(p_feats, "vkGetPhysicalDeviceFeatures");
	VK_SYM(p_queues, "vkGetPhysicalDeviceQueueFamilyProperties");
	VK_SYM(p_mem, "vkGetPhysicalDeviceMemoryProperties");
#undef VK_SYM

	if (!p_destroy || !p_enum || !p_props || !p_feats || !p_queues || !p_mem)
		goto destroy_inst;

	if (p_enum(inst, &ndevs, NULL) != VK_SUCCESS || ndevs == 0)
		goto destroy_inst;
	if (ndevs > CTIL_GPU_SLOTS_MAX)
		ndevs = CTIL_GPU_SLOTS_MAX;
	if (ndevs > max_slots)
		ndevs = max_slots;
	if (p_enum(inst, &ndevs, pds) != VK_SUCCESS)
		goto destroy_inst;

	memset(ids, 0, sizeof ids);
	memset(out, 0, ndevs * sizeof out[0]);

	for (i = 0; i < ndevs; i++) {
		VkPhysicalDeviceProperties pp;
		VkPhysicalDeviceFeatures feats;
		VkPhysicalDeviceMemoryProperties mp;
		VkQueueFamilyProperties qf[32];
		uint32_t nqf = 32, qi, hi;
		uint32_t ded_compute = 0, any_compute = 0;
		uint64_t dev_bytes = 0;
		int has_host_vis = 0;
		struct vk_ban_device bdev;

		memset(&pp, 0, sizeof pp);
		p_props(pds[i], &pp);
		snprintf(name_bufs[i], sizeof name_bufs[i], "%s", pp.deviceName);
		name_ptrs[i] = name_bufs[i];
		snprintf(out[i].name, sizeof out[i].name, "%s", pp.deviceName);
		out[i].index = i;
		out[i].backend = "vk";
		out[i].vendor_id = pp.vendorID;
		out[i].device_id = pp.deviceID;
		out[i].driver_version = pp.driverVersion;
		out[i].discrete = pp.deviceType == VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU ? 1 : 0;
		out[i].shared_mem_bytes = pp.limits.maxComputeSharedMemorySize;
		out[i].max_wg_invocations = pp.limits.maxComputeWorkGroupInvocations;

		ids[i].vendor = pp.vendorID;
		ids[i].device = pp.deviceID;
		ids[i].discrete = out[i].discrete;
		ids[i].cpu = pp.deviceType == VK_PHYSICAL_DEVICE_TYPE_CPU ? 1 : 0;

		if (p_props2 && (VK_API_VERSION_MAJOR(pp.apiVersion) > 1 || VK_API_VERSION_MINOR(pp.apiVersion) >= 2)) {
			VkPhysicalDeviceProperties2 p2;
			VkPhysicalDeviceDriverProperties dp;
			memset(&p2, 0, sizeof p2);
			memset(&dp, 0, sizeof dp);
			p2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2;
			dp.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DRIVER_PROPERTIES;
			p2.pNext = &dp;
			p_props2(pds[i], &p2);
			ids[i].driver = (uint32_t)dp.driverID;
			out[i].driver_id = (uint32_t)dp.driverID;
		}

		memset(&feats, 0, sizeof feats);
		p_feats(pds[i], &feats);
		out[i].int64_ok = feats.shaderInt64 ? 1 : 0;

		p_queues(pds[i], &nqf, qf);
		for (qi = 0; qi < nqf; qi++) {
			if (qf[qi].queueFlags & VK_QUEUE_COMPUTE_BIT) {
				any_compute += qf[qi].queueCount;
				if (!(qf[qi].queueFlags & VK_QUEUE_GRAPHICS_BIT))
					ded_compute += qf[qi].queueCount;
			}
		}
		out[i].compute_queues = ded_compute ? ded_compute : any_compute;

		memset(&mp, 0, sizeof mp);
		p_mem(pds[i], &mp);
		for (hi = 0; hi < mp.memoryHeapCount; hi++) {
			if (mp.memoryHeaps[hi].flags & VK_MEMORY_HEAP_DEVICE_LOCAL_BIT)
				dev_bytes += mp.memoryHeaps[hi].size;
		}
		for (hi = 0; hi < mp.memoryTypeCount; hi++) {
			VkMemoryPropertyFlags pf = mp.memoryTypes[hi].propertyFlags;
			if ((pf & (VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT | VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT)) ==
			    (VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT | VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT))
				has_host_vis = 1;
		}
		out[i].vram_mib = dev_bytes >> 20;
		out[i].uma = (!out[i].discrete && !ids[i].cpu && has_host_vis) ? 1 : 0;

		bdev.driver_id = out[i].driver_id;
		bdev.driver_version = out[i].driver_version;
		bdev.system = ctil_sys_name();
		for (qi = 0; qi < (uint32_t)(sizeof vk_bans / sizeof vk_bans[0]); qi++) {
			if (strcmp(vk_bans[qi].key, "OpSRem") == 0 && strcmp(vk_bans[qi].action, "off") == 0 &&
			    vk_ban_holds(&vk_bans[qi], &bdev) == 1) {
				out[i].ban_opsrem = 1;
				break;
			}
		}
	}

	vkgpu_classify(ids, name_ptrs, ndevs, tiers, shadowed);
	for (i = 0; i < ndevs; i++) {
		out[i].tier = tiers[i];
		out[i].shadowed = shadowed[i];
	}
	n = ndevs;

destroy_inst:
	if (p_destroy && inst)
		p_destroy(inst, NULL);
done:
	vk_dlclose(lib);
	return n;
}

uint32_t ctil_gpu_discover(struct ctil_gpu_slot *out, uint32_t max_slots)
{
	if (!out || max_slots == 0)
		return 0;
	return ctil_discover_vk(out, max_slots);
}

#else

uint32_t ctil_gpu_discover(struct ctil_gpu_slot *out, uint32_t max_slots)
{
	(void)out;
	(void)max_slots;
	return 0;
}

#endif
