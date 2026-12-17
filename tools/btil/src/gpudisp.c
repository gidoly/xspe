/* gpudisp.c - backend-agnostic runtime GPU slot discovery for ctil (Phase 1.5, docs/plan.md).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Loads Vulkan dynamically at runtime (never hard-linked; degrades cleanly to 0 slots on nogpu,
 * xcc, headless, or cross-compile builds) and reports all enumerated candidates with driver tier,
 * (vendor, device) shadowing metadata, queue/UMA/int64 properties, and bans.h compute flags as
 * plain data to core:gpuslot. Zero environment-variable reads (tools/ci/check-getenv.py). */
#if !defined(__FreeBSD__) && !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif
#include "gpudisp.h"

#include <stdio.h>
#include <string.h>
#include <time.h>

#ifdef _WIN32
__declspec(dllimport) int __stdcall QueryPerformanceCounter(int64_t *);
__declspec(dllimport) int __stdcall QueryPerformanceFrequency(int64_t *);

static uint64_t probe_now_ns(void)
{
	static int64_t freq = 0;
	int64_t cnt = 0;
	if (freq == 0)
		QueryPerformanceFrequency(&freq);
	if (freq <= 0 || !QueryPerformanceCounter(&cnt) || cnt < 0)
		return 0;
	return ((uint64_t)cnt / (uint64_t)freq) * UINT64_C(1000000000) +
	       (((uint64_t)cnt % (uint64_t)freq) * UINT64_C(1000000000)) / (uint64_t)freq;
}
#elif defined(__unix__) || defined(__APPLE__) || defined(__XCC__)
static uint64_t probe_now_ns(void)
{
	struct timespec ts;
	if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0 || ts.tv_sec < 0 || ts.tv_nsec < 0)
		return 0;
	return (uint64_t)ts.tv_sec * UINT64_C(1000000000) + (uint64_t)ts.tv_nsec;
}
#else
static uint64_t probe_now_ns(void) { return 0; }
#endif

static uint64_t probe_median_u64(uint64_t *vals, uint32_t n)
{
	uint32_t i, j;
	for (i = 1; i < n; i++) {
		uint64_t key = vals[i];
		j = i;
		while (j > 0 && vals[j - 1] > key) {
			vals[j] = vals[j - 1];
			j--;
		}
		vals[j] = key;
	}
	return vals[n / 2];
}

#define PROBE_ALU_ITERS 64u
#define PROBE_CPU_ITEMS 4096u
#define PROBE_RUNS 5u

static uint32_t probe_alu_ref_item(uint32_t gid, uint32_t iters)
{
	uint32_t acc = gid ^ UINT32_C(0x9e3779b9);
	uint32_t k;
	for (k = 0; k < iters; k++) {
		acc = acc * UINT32_C(1664525) + UINT32_C(1013904223);
		acc ^= acc >> 16;
	}
	return acc;
}

void ctil_cpu_probe(struct ctil_cpu_probe *out)
{
	uint64_t samples[PROBE_RUNS];
	volatile uint32_t sink = 0;
	uint32_t r, i;
	uint64_t med_ns;
	if (!out)
		return;
	memset(out, 0, sizeof *out);
	/* 1 warm-up pass before timing */
	{
		uint32_t sum = 0;
		for (i = 0; i < PROBE_CPU_ITEMS; i++)
			sum ^= probe_alu_ref_item(i, PROBE_ALU_ITERS);
		sink = sum;
	}
	for (r = 0; r < PROBE_RUNS; r++) {
		uint64_t t0 = probe_now_ns(), t1;
		uint32_t sum = 0;
		for (i = 0; i < PROBE_CPU_ITEMS; i++)
			sum ^= probe_alu_ref_item(i, PROBE_ALU_ITERS);
		sink = sum;
		t1 = probe_now_ns();
		samples[r] = t1 > t0 ? t1 - t0 : 0;
	}
	(void)sink;
	med_ns = probe_median_u64(samples, PROBE_RUNS);
	if (med_ns == 0)
		return;
	out->ok = 1;
	out->item_fs = (med_ns * UINT64_C(1000000)) / PROBE_CPU_ITEMS;
	if (out->item_fs == 0)
		out->item_fs = 1;
	out->op_fs = (med_ns * UINT64_C(1000000)) / (PROBE_CPU_ITEMS * UINT64_C(256));
	if (out->op_fs == 0)
		out->op_fs = 1;
}

int ctil_gpu_split(uint64_t n, uint64_t gran, uint32_t nslots,
                   const uint64_t *launch, const uint64_t *per,
                   uint64_t *out, uint64_t *out_end_fs)
{
	uint32_t order[CTIL_GPU_SLOTS_MAX];
	uint32_t k, i, m = 0, best_k = 0, fast;
	double best_t = 0.0, sum_r = 0.0, sum_ar = 0.0;
	uint64_t g = gran ? gran : 1, given = 0, end = 0;

	if (out_end_fs)
		*out_end_fs = 0;
	if (!launch || !per || !out || nslots == 0)
		return 0;
	if (nslots > CTIL_GPU_SLOTS_MAX)
		nslots = CTIL_GPU_SLOTS_MAX;
	for (k = 0; k < nslots; k++)
		out[k] = 0;
	for (k = 0; k < nslots; k++) {
		if (per[k] > 0) {
			uint32_t j = m;
			while (j > 0 && launch[order[j - 1]] > launch[k]) {
				order[j] = order[j - 1];
				j--;
			}
			order[j] = k;
			m++;
		}
	}
	if (m == 0)
		return 0;
	if (n == 0)
		return 1;
	for (i = 0; i < m; i++) {
		uint32_t sk = order[i];
		double r = 1.0 / (double)per[sk];
		double tt;
		sum_r += r;
		sum_ar += (double)launch[sk] * r;
		tt = ((double)n + sum_ar) / sum_r;
		if (i == 0 || tt < best_t) {
			best_t = tt;
			best_k = i + 1;
		}
		if (i + 1 < m && (double)launch[order[i + 1]] >= best_t)
			break;
	}
	fast = order[0];
	for (i = 0; i < best_k; i++) {
		uint32_t sk = order[i];
		double items = (best_t - (double)launch[sk]) / (double)per[sk];
		uint64_t q, whole;
		if (items < 0.0)
			items = 0.0;
		q = (items / (double)g) >= (double)n ? (n / g) : (uint64_t)(items / (double)g);
		whole = g * q;
		if (whole > n - given)
			whole = n - given;
		out[sk] = whole;
		given += whole;
		if (per[sk] < per[fast])
			fast = sk;
	}
	out[fast] += n - given;
	for (k = 0; k < nslots; k++) {
		if (out[k] > 0) {
			uint64_t e = launch[k] + out[k] * per[k];
			if (e > end)
				end = e;
		}
	}
	if (out_end_fs)
		*out_end_fs = end;
	return 1;
}

#if !defined(CTIL_NO_GPU) && !defined(__XCC__) && defined(CTIL_HAVE_VULKAN_H)

#define VK_NO_PROTOTYPES
#include <vulkan/vulkan.h>
#include "gpupick.h"
#include "bans.h"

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

#define VK_SYM(gipa, inst, dst, name)                   \
	do {                                            \
		union {                                 \
			PFN_vkVoidFunction vf;          \
			__typeof__(dst) fn;             \
		} _u;                                   \
		_u.vf = (gipa)((inst), (name));         \
		(dst) = _u.fn;                          \
	} while (0)

struct vk_session {
	void *lib;
	PFN_vkGetInstanceProcAddr gipa;
	PFN_vkDestroyInstance destroy;
	PFN_vkEnumeratePhysicalDevices enum_pds;
	PFN_vkGetPhysicalDeviceProperties props;
	PFN_vkGetPhysicalDeviceProperties2 props2;
	PFN_vkGetPhysicalDeviceFeatures feats;
	PFN_vkGetPhysicalDeviceQueueFamilyProperties queues;
	PFN_vkGetPhysicalDeviceMemoryProperties mem;
	VkInstance inst;
	VkPhysicalDevice pds[CTIL_GPU_SLOTS_MAX];
	uint32_t ndevs;
};

static void vk_session_close(struct vk_session *s)
{
	if (s->destroy && s->inst)
		s->destroy(s->inst, NULL);
	vk_dlclose(s->lib);
	memset(s, 0, sizeof *s);
}

static int vk_session_open(struct vk_session *s, const char *app_name, uint32_t max_slots)
{
	PFN_vkCreateInstance p_create = NULL;
	VkApplicationInfo app;
	VkInstanceCreateInfo ici;

	memset(s, 0, sizeof *s);
	s->lib = vk_dlopen();
	if (!s->lib || max_slots == 0)
		goto fail;
	{
		union {
			PFN_vkVoidFunction vf;
			PFN_vkGetInstanceProcAddr gipa;
		} u;
		u.vf = vk_dlsym_gipa(s->lib);
		s->gipa = u.gipa;
	}
	if (!s->gipa)
		goto fail;
	VK_SYM(s->gipa, VK_NULL_HANDLE, p_create, "vkCreateInstance");
	if (!p_create)
		goto fail;

	memset(&app, 0, sizeof app);
	app.sType = VK_STRUCTURE_TYPE_APPLICATION_INFO;
	app.pApplicationName = app_name;
	app.apiVersion = VK_MAKE_API_VERSION(0, 1, 2, 0);
	memset(&ici, 0, sizeof ici);
	ici.sType = VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO;
	ici.pApplicationInfo = &app;
	if (p_create(&ici, NULL, &s->inst) != VK_SUCCESS || !s->inst) {
		app.apiVersion = VK_MAKE_API_VERSION(0, 1, 0, 0);
		if (p_create(&ici, NULL, &s->inst) != VK_SUCCESS || !s->inst)
			goto fail;
	}

	VK_SYM(s->gipa, s->inst, s->destroy, "vkDestroyInstance");
	VK_SYM(s->gipa, s->inst, s->enum_pds, "vkEnumeratePhysicalDevices");
	VK_SYM(s->gipa, s->inst, s->props, "vkGetPhysicalDeviceProperties");
	VK_SYM(s->gipa, s->inst, s->props2, "vkGetPhysicalDeviceProperties2");
	VK_SYM(s->gipa, s->inst, s->feats, "vkGetPhysicalDeviceFeatures");
	VK_SYM(s->gipa, s->inst, s->queues, "vkGetPhysicalDeviceQueueFamilyProperties");
	VK_SYM(s->gipa, s->inst, s->mem, "vkGetPhysicalDeviceMemoryProperties");
	if (!s->destroy || !s->enum_pds || !s->props || !s->feats || !s->queues || !s->mem)
		goto fail;

	if (s->enum_pds(s->inst, &s->ndevs, NULL) != VK_SUCCESS || s->ndevs == 0)
		goto fail;
	if (s->ndevs > CTIL_GPU_SLOTS_MAX)
		s->ndevs = CTIL_GPU_SLOTS_MAX;
	if (s->ndevs > max_slots)
		s->ndevs = max_slots;
	if (s->enum_pds(s->inst, &s->ndevs, s->pds) != VK_SUCCESS)
		goto fail;
	return 1;
fail:
	vk_session_close(s);
	return 0;
}

static uint32_t ctil_discover_vk(struct ctil_gpu_slot *out, uint32_t max_slots)
{
	struct vk_session vs;
	VkGpuId ids[CTIL_GPU_SLOTS_MAX];
	uint8_t tiers[CTIL_GPU_SLOTS_MAX], shadowed[CTIL_GPU_SLOTS_MAX];
	uint32_t i;

	if (!vk_session_open(&vs, "xspe-ctil", max_slots))
		return 0;

	memset(ids, 0, sizeof ids);
	memset(out, 0, vs.ndevs * sizeof out[0]);

	for (i = 0; i < vs.ndevs; i++) {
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
		vs.props(vs.pds[i], &pp);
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

		if (vs.props2 && (VK_API_VERSION_MAJOR(pp.apiVersion) > 1 || VK_API_VERSION_MINOR(pp.apiVersion) >= 2)) {
			VkPhysicalDeviceProperties2 p2;
			VkPhysicalDeviceDriverProperties dp;
			memset(&p2, 0, sizeof p2);
			memset(&dp, 0, sizeof dp);
			p2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2;
			dp.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DRIVER_PROPERTIES;
			p2.pNext = &dp;
			vs.props2(vs.pds[i], &p2);
			ids[i].driver = (uint32_t)dp.driverID;
			out[i].driver_id = (uint32_t)dp.driverID;
		}

		memset(&feats, 0, sizeof feats);
		vs.feats(vs.pds[i], &feats);
		out[i].int64_ok = feats.shaderInt64 ? 1 : 0;

		vs.queues(vs.pds[i], &nqf, qf);
		for (qi = 0; qi < nqf; qi++) {
			if (qf[qi].queueFlags & VK_QUEUE_COMPUTE_BIT) {
				any_compute += qf[qi].queueCount;
				if (!(qf[qi].queueFlags & VK_QUEUE_GRAPHICS_BIT))
					ded_compute += qf[qi].queueCount;
			}
		}
		out[i].compute_queues = ded_compute ? ded_compute : any_compute;

		memset(&mp, 0, sizeof mp);
		vs.mem(vs.pds[i], &mp);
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

	vkgpu_classify(ids, vs.ndevs, tiers, shadowed);
	for (i = 0; i < vs.ndevs; i++) {
		out[i].tier = tiers[i];
		out[i].shadowed = shadowed[i];
	}
	i = vs.ndevs;
	vk_session_close(&vs);
	return i;
}

/* SPIR-V 1.0 GLCompute probe shader (LocalSize=64, 1 storage buffer binding=0, 4-byte push constant iters):
 * computes gid ^ 0x9e3779b9u and runs iters steps of LCG + xorshift16, writing data[gid].
 * Validated with spirv-val --target-env vulkan1.0 (241 words). */
static const uint32_t spv_probe_alu[] = {
	0x07230203u, 0x00010000u, 0x00000000u, 0x0000002eu, 0x00000000u, 0x00020011u, 0x00000001u, 0x0003000eu,
	0x00000000u, 0x00000001u, 0x0006000fu, 0x00000005u, 0x00000001u, 0x6e69616du, 0x00000000u, 0x00000002u,
	0x00060010u, 0x00000001u, 0x00000011u, 0x00000040u, 0x00000001u, 0x00000001u, 0x00040047u, 0x00000002u,
	0x0000000bu, 0x0000001cu, 0x00040047u, 0x00000008u, 0x00000006u, 0x00000004u, 0x00030047u, 0x00000009u,
	0x00000003u, 0x00050048u, 0x00000009u, 0x00000000u, 0x00000023u, 0x00000000u, 0x00040047u, 0x0000000bu,
	0x00000022u, 0x00000000u, 0x00040047u, 0x0000000bu, 0x00000021u, 0x00000000u, 0x00030047u, 0x0000000du,
	0x00000002u, 0x00050048u, 0x0000000du, 0x00000000u, 0x00000023u, 0x00000000u, 0x00020013u, 0x00000003u,
	0x00030021u, 0x00000004u, 0x00000003u, 0x00040015u, 0x00000005u, 0x00000020u, 0x00000000u, 0x00020014u,
	0x00000018u, 0x00040017u, 0x00000006u, 0x00000005u, 0x00000003u, 0x00040020u, 0x00000007u, 0x00000001u,
	0x00000006u, 0x0003001du, 0x00000008u, 0x00000005u, 0x0003001eu, 0x00000009u, 0x00000008u, 0x00040020u,
	0x0000000au, 0x00000002u, 0x00000009u, 0x00040020u, 0x0000000cu, 0x00000002u, 0x00000005u, 0x0003001eu,
	0x0000000du, 0x00000005u, 0x00040020u, 0x0000000eu, 0x00000009u, 0x0000000du, 0x00040020u, 0x00000010u,
	0x00000009u, 0x00000005u, 0x0004002bu, 0x00000005u, 0x00000011u, 0x00000000u, 0x0004002bu, 0x00000005u,
	0x00000012u, 0x00000001u, 0x0004002bu, 0x00000005u, 0x00000014u, 0x9e3779b9u, 0x0004002bu, 0x00000005u,
	0x00000015u, 0x0019660du, 0x0004002bu, 0x00000005u, 0x00000016u, 0x3c6ef35fu, 0x0004002bu, 0x00000005u,
	0x00000017u, 0x00000010u, 0x0004003bu, 0x00000007u, 0x00000002u, 0x00000001u, 0x0004003bu, 0x0000000au,
	0x0000000bu, 0x00000002u, 0x0004003bu, 0x0000000eu, 0x0000000fu, 0x00000009u, 0x00050036u, 0x00000003u,
	0x00000001u, 0x00000000u, 0x00000004u, 0x000200f8u, 0x0000001au, 0x0004003du, 0x00000006u, 0x0000001bu,
	0x00000002u, 0x00050051u, 0x00000005u, 0x0000001cu, 0x0000001bu, 0x00000000u, 0x000500c6u, 0x00000005u,
	0x0000001du, 0x0000001cu, 0x00000014u, 0x00050041u, 0x00000010u, 0x0000001eu, 0x0000000fu, 0x00000011u,
	0x0004003du, 0x00000005u, 0x0000001fu, 0x0000001eu, 0x000200f9u, 0x00000020u, 0x000200f8u, 0x00000020u,
	0x000700f5u, 0x00000005u, 0x00000021u, 0x0000001du, 0x0000001au, 0x00000028u, 0x00000024u, 0x000700f5u,
	0x00000005u, 0x00000022u, 0x00000011u, 0x0000001au, 0x00000029u, 0x00000024u, 0x000500b0u, 0x00000018u,
	0x00000023u, 0x00000022u, 0x0000001fu, 0x000400f6u, 0x00000025u, 0x00000024u, 0x00000000u, 0x000400fau,
	0x00000023u, 0x00000026u, 0x00000025u, 0x000200f8u, 0x00000026u, 0x00050084u, 0x00000005u, 0x00000027u,
	0x00000021u, 0x00000015u, 0x00050080u, 0x00000005u, 0x0000002au, 0x00000027u, 0x00000016u, 0x000500c2u,
	0x00000005u, 0x0000002bu, 0x0000002au, 0x00000017u, 0x000500c6u, 0x00000005u, 0x00000028u, 0x0000002au,
	0x0000002bu, 0x00050080u, 0x00000005u, 0x00000029u, 0x00000022u, 0x00000012u, 0x000200f9u, 0x00000024u,
	0x000200f8u, 0x00000024u, 0x000200f9u, 0x00000020u, 0x000200f8u, 0x00000025u, 0x00060041u, 0x0000000cu,
	0x0000002cu, 0x0000000bu, 0x00000011u, 0x0000001cu, 0x0003003eu, 0x0000002cu, 0x00000021u, 0x000100fdu,
	0x00010038u,
};

static int32_t probe_find_mem(const VkPhysicalDeviceMemoryProperties *mp, uint32_t bits,
                              VkMemoryPropertyFlags want, VkMemoryPropertyFlags avoid)
{
	uint32_t i;
	for (i = 0; i < mp->memoryTypeCount; i++) {
		VkMemoryPropertyFlags f = mp->memoryTypes[i].propertyFlags;
		if ((bits & (1u << i)) && (f & want) == want && (f & avoid) == 0)
			return (int32_t)i;
	}
	return -1;
}

static int probe_alloc_buf(VkDevice dev, const VkPhysicalDeviceMemoryProperties *mp, VkDeviceSize bytes,
                           VkBufferUsageFlags usage, VkMemoryPropertyFlags want, VkMemoryPropertyFlags avoid,
                           PFN_vkCreateBuffer d_cbuf, PFN_vkGetBufferMemoryRequirements d_req,
                           PFN_vkAllocateMemory d_amem, PFN_vkBindBufferMemory d_bind,
                           VkBuffer *out_buf, VkDeviceMemory *out_mem)
{
	VkBufferCreateInfo bci;
	VkMemoryRequirements req;
	VkMemoryAllocateInfo mai;
	int32_t mt;
	memset(&bci, 0, sizeof bci);
	bci.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	bci.size = bytes;
	bci.usage = usage;
	bci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
	if (d_cbuf(dev, &bci, NULL, out_buf) != VK_SUCCESS)
		return 0;
	d_req(dev, *out_buf, &req);
	mt = probe_find_mem(mp, req.memoryTypeBits, want, avoid);
	if (mt < 0)
		return 0;
	memset(&mai, 0, sizeof mai);
	mai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
	mai.allocationSize = req.size;
	mai.memoryTypeIndex = (uint32_t)mt;
	if (d_amem(dev, &mai, NULL, out_mem) != VK_SUCCESS)
		return 0;
	return d_bind(dev, *out_buf, *out_mem, 0) == VK_SUCCESS;
}

static int probe_time_cpu_dispatch(VkDevice dev, VkQueue q, VkCommandBuffer cb, VkFence fence,
                                   VkPipeline pipe, VkPipelineLayout pl, VkDescriptorSet ds,
                                   uint32_t iters, uint32_t wgs,
                                   PFN_vkResetCommandBuffer d_rcb, PFN_vkBeginCommandBuffer d_bcb,
                                   PFN_vkEndCommandBuffer d_ecb, PFN_vkCmdBindPipeline d_bindp,
                                   PFN_vkCmdBindDescriptorSets d_bindds, PFN_vkCmdPushConstants d_push,
                                   PFN_vkCmdDispatch d_disp, PFN_vkResetFences d_rfences,
                                   PFN_vkQueueSubmit d_submit, PFN_vkWaitForFences d_wfences,
                                   uint64_t *out_med_ns)
{
	VkCommandBufferBeginInfo cbbi;
	VkSubmitInfo si;
	uint64_t samples[PROBE_RUNS];
	uint32_t r;

	d_rcb(cb, 0);
	memset(&cbbi, 0, sizeof cbbi);
	cbbi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	if (d_bcb(cb, &cbbi) != VK_SUCCESS)
		return 0;
	d_bindp(cb, VK_PIPELINE_BIND_POINT_COMPUTE, pipe);
	d_bindds(cb, VK_PIPELINE_BIND_POINT_COMPUTE, pl, 0, 1, &ds, 0, NULL);
	d_push(cb, pl, VK_SHADER_STAGE_COMPUTE_BIT, 0, sizeof iters, &iters);
	d_disp(cb, wgs, 1, 1);
	if (d_ecb(cb) != VK_SUCCESS)
		return 0;

	memset(&si, 0, sizeof si);
	si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
	si.commandBufferCount = 1;
	si.pCommandBuffers = &cb;
	d_rfences(dev, 1, &fence);
	if (d_submit(q, 1, &si, fence) != VK_SUCCESS ||
	    d_wfences(dev, 1, &fence, VK_TRUE, UINT64_MAX) != VK_SUCCESS)
		return 0;
	for (r = 0; r < PROBE_RUNS; r++) {
		uint64_t t0, t1;
		d_rfences(dev, 1, &fence);
		t0 = probe_now_ns();
		if (d_submit(q, 1, &si, fence) != VK_SUCCESS ||
		    d_wfences(dev, 1, &fence, VK_TRUE, UINT64_MAX) != VK_SUCCESS)
			return 0;
		t1 = probe_now_ns();
		samples[r] = t1 > t0 ? t1 - t0 : 0;
	}
	*out_med_ns = probe_median_u64(samples, PROBE_RUNS);
	return 1;
}

static void probe_one_vk_device(const struct vk_session *vs, VkPhysicalDevice pd,
                                uint32_t slot_index, struct ctil_gpu_probe *out)
{
	PFN_vkCreateDevice p_cdev;
	PFN_vkGetDeviceProcAddr p_gdpa;

	PFN_vkDestroyDevice d_destroy = NULL;
	PFN_vkGetDeviceQueue d_queue = NULL;
	PFN_vkDeviceWaitIdle d_idle = NULL;
	PFN_vkCreateCommandPool d_cpool = NULL;
	PFN_vkDestroyCommandPool d_dpool = NULL;
	PFN_vkAllocateCommandBuffers d_acb = NULL;
	PFN_vkResetCommandBuffer d_rcb = NULL;
	PFN_vkBeginCommandBuffer d_bcb = NULL;
	PFN_vkEndCommandBuffer d_ecb = NULL;
	PFN_vkCreateFence d_cfence = NULL;
	PFN_vkDestroyFence d_dfence = NULL;
	PFN_vkResetFences d_rfences = NULL;
	PFN_vkWaitForFences d_wfences = NULL;
	PFN_vkQueueSubmit d_submit = NULL;
	PFN_vkCreateBuffer d_cbuf = NULL;
	PFN_vkDestroyBuffer d_dbuf = NULL;
	PFN_vkGetBufferMemoryRequirements d_req = NULL;
	PFN_vkAllocateMemory d_amem = NULL;
	PFN_vkFreeMemory d_fmem = NULL;
	PFN_vkBindBufferMemory d_bind = NULL;
	PFN_vkMapMemory d_map = NULL;
	PFN_vkUnmapMemory d_unmap = NULL;
	PFN_vkCreateDescriptorSetLayout d_cdsl = NULL;
	PFN_vkDestroyDescriptorSetLayout d_ddsl = NULL;
	PFN_vkCreatePipelineLayout d_cpl = NULL;
	PFN_vkDestroyPipelineLayout d_dpl = NULL;
	PFN_vkCreateShaderModule d_csm = NULL;
	PFN_vkDestroyShaderModule d_dsm = NULL;
	PFN_vkCreateComputePipelines d_ccp = NULL;
	PFN_vkDestroyPipeline d_dp = NULL;
	PFN_vkCreateDescriptorPool d_cdp = NULL;
	PFN_vkDestroyDescriptorPool d_ddp = NULL;
	PFN_vkAllocateDescriptorSets d_ads = NULL;
	PFN_vkUpdateDescriptorSets d_uds = NULL;
	PFN_vkCmdBindPipeline d_bindp = NULL;
	PFN_vkCmdBindDescriptorSets d_bindds = NULL;
	PFN_vkCmdPushConstants d_push = NULL;
	PFN_vkCmdDispatch d_disp = NULL;
	PFN_vkCmdPipelineBarrier d_bar = NULL;
	PFN_vkCmdCopyBuffer d_copy = NULL;
	PFN_vkCreateQueryPool d_cqp = NULL;
	PFN_vkDestroyQueryPool d_dqp = NULL;
	PFN_vkCmdResetQueryPool d_rqp = NULL;
	PFN_vkCmdWriteTimestamp d_ts = NULL;
	PFN_vkGetQueryPoolResults d_qres = NULL;

	VkPhysicalDeviceProperties pp;
	VkPhysicalDeviceMemoryProperties mp;
	VkQueueFamilyProperties qf[32];
	uint32_t nqf = 32, qfam = UINT32_MAX, qi, ts_bits = 0;
	int have_ded = 0, discrete = 0;
	float qprio = 1.0f;
	VkDeviceQueueCreateInfo qci;
	VkDeviceCreateInfo dci;
	VkDevice dev = VK_NULL_HANDLE;
	VkQueue q = VK_NULL_HANDLE;
	VkCommandPool cpool = VK_NULL_HANDLE;
	VkCommandBuffer cb = VK_NULL_HANDLE;
	VkFence fence = VK_NULL_HANDLE;
	VkBuffer sbuf = VK_NULL_HANDLE, dbuf = VK_NULL_HANDLE, xsrc = VK_NULL_HANDLE;
	VkDeviceMemory smem = VK_NULL_HANDLE, dmem = VK_NULL_HANDLE, xmem = VK_NULL_HANDLE;
	VkDescriptorSetLayout dsl = VK_NULL_HANDLE;
	VkPipelineLayout pl = VK_NULL_HANDLE;
	VkShaderModule sm = VK_NULL_HANDLE;
	VkPipeline pipe = VK_NULL_HANDLE;
	VkDescriptorPool dp = VK_NULL_HANDLE;
	VkDescriptorSet ds = VK_NULL_HANDLE;
	VkQueryPool qp = VK_NULL_HANDLE;
	uint32_t r, iters = PROBE_ALU_ITERS;
	uint64_t wg_samples[PROBE_RUNS], cp_samples[PROBE_RUNS];
	uint64_t launch_ns = 0, delta_ns = 0;
	const uint32_t probe_wgs = 256u;
	const VkDeviceSize sbuf_bytes = (VkDeviceSize)probe_wgs * 64u * sizeof(uint32_t);
	const VkDeviceSize copy_bytes = 256u * 1024u;

	memset(out, 0, sizeof *out);
	out->index = slot_index;

	VK_SYM(vs->gipa, vs->inst, p_cdev, "vkCreateDevice");
	VK_SYM(vs->gipa, vs->inst, p_gdpa, "vkGetDeviceProcAddr");
	if (!p_cdev || !p_gdpa)
		return;

	memset(&pp, 0, sizeof pp);
	vs->props(pd, &pp);
	discrete = pp.deviceType == VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU ? 1 : 0;
	memset(&mp, 0, sizeof mp);
	vs->mem(pd, &mp);
	vs->queues(pd, &nqf, qf);
	for (qi = 0; qi < nqf; qi++) {
		if (qf[qi].queueFlags & VK_QUEUE_COMPUTE_BIT) {
			int ded = !(qf[qi].queueFlags & VK_QUEUE_GRAPHICS_BIT);
			if (qfam == UINT32_MAX || (ded && !have_ded)) {
				qfam = qi;
				have_ded = ded;
				ts_bits = qf[qi].timestampValidBits;
			}
		}
	}
	if (qfam == UINT32_MAX)
		return;

	memset(&qci, 0, sizeof qci);
	qci.sType = VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO;
	qci.queueFamilyIndex = qfam;
	qci.queueCount = 1;
	qci.pQueuePriorities = &qprio;
	memset(&dci, 0, sizeof dci);
	dci.sType = VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO;
	dci.queueCreateInfoCount = 1;
	dci.pQueueCreateInfos = &qci;
	if (p_cdev(pd, &dci, NULL, &dev) != VK_SUCCESS || dev == VK_NULL_HANDLE)
		return;

#define DSYM(dst, name)                                 \
	do {                                            \
		union {                                 \
			PFN_vkVoidFunction vf;          \
			__typeof__(dst) fn;             \
		} _u;                                   \
		_u.vf = p_gdpa(dev, name);              \
		dst = _u.fn;                            \
	} while (0)
	DSYM(d_destroy, "vkDestroyDevice");
	DSYM(d_queue, "vkGetDeviceQueue");
	DSYM(d_idle, "vkDeviceWaitIdle");
	DSYM(d_cpool, "vkCreateCommandPool");
	DSYM(d_dpool, "vkDestroyCommandPool");
	DSYM(d_acb, "vkAllocateCommandBuffers");
	DSYM(d_rcb, "vkResetCommandBuffer");
	DSYM(d_bcb, "vkBeginCommandBuffer");
	DSYM(d_ecb, "vkEndCommandBuffer");
	DSYM(d_cfence, "vkCreateFence");
	DSYM(d_dfence, "vkDestroyFence");
	DSYM(d_rfences, "vkResetFences");
	DSYM(d_wfences, "vkWaitForFences");
	DSYM(d_submit, "vkQueueSubmit");
	DSYM(d_cbuf, "vkCreateBuffer");
	DSYM(d_dbuf, "vkDestroyBuffer");
	DSYM(d_req, "vkGetBufferMemoryRequirements");
	DSYM(d_amem, "vkAllocateMemory");
	DSYM(d_fmem, "vkFreeMemory");
	DSYM(d_bind, "vkBindBufferMemory");
	DSYM(d_map, "vkMapMemory");
	DSYM(d_unmap, "vkUnmapMemory");
	DSYM(d_cdsl, "vkCreateDescriptorSetLayout");
	DSYM(d_ddsl, "vkDestroyDescriptorSetLayout");
	DSYM(d_cpl, "vkCreatePipelineLayout");
	DSYM(d_dpl, "vkDestroyPipelineLayout");
	DSYM(d_csm, "vkCreateShaderModule");
	DSYM(d_dsm, "vkDestroyShaderModule");
	DSYM(d_ccp, "vkCreateComputePipelines");
	DSYM(d_dp, "vkDestroyPipeline");
	DSYM(d_cdp, "vkCreateDescriptorPool");
	DSYM(d_ddp, "vkDestroyDescriptorPool");
	DSYM(d_ads, "vkAllocateDescriptorSets");
	DSYM(d_uds, "vkUpdateDescriptorSets");
	DSYM(d_bindp, "vkCmdBindPipeline");
	DSYM(d_bindds, "vkCmdBindDescriptorSets");
	DSYM(d_push, "vkCmdPushConstants");
	DSYM(d_disp, "vkCmdDispatch");
	DSYM(d_bar, "vkCmdPipelineBarrier");
	DSYM(d_copy, "vkCmdCopyBuffer");
	DSYM(d_cqp, "vkCreateQueryPool");
	DSYM(d_dqp, "vkDestroyQueryPool");
	DSYM(d_rqp, "vkCmdResetQueryPool");
	DSYM(d_ts, "vkCmdWriteTimestamp");
	DSYM(d_qres, "vkGetQueryPoolResults");
#undef DSYM

	if (!d_destroy || !d_queue || !d_cpool || !d_dpool || !d_acb || !d_rcb || !d_bcb || !d_ecb ||
	    !d_cfence || !d_dfence || !d_rfences || !d_wfences || !d_submit || !d_cbuf || !d_dbuf ||
	    !d_req || !d_amem || !d_fmem || !d_bind || !d_map || !d_unmap || !d_cdsl || !d_ddsl ||
	    !d_cpl || !d_dpl || !d_csm || !d_dsm || !d_ccp || !d_dp || !d_cdp || !d_ddp || !d_ads ||
	    !d_uds || !d_bindp || !d_bindds || !d_push || !d_disp || !d_bar)
		goto cleanup;

	d_queue(dev, qfam, 0, &q);

	{
		VkCommandPoolCreateInfo cpci;
		VkCommandBufferAllocateInfo cbai;
		VkFenceCreateInfo fci;
		memset(&cpci, 0, sizeof cpci);
		cpci.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
		cpci.flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT;
		cpci.queueFamilyIndex = qfam;
		if (d_cpool(dev, &cpci, NULL, &cpool) != VK_SUCCESS)
			goto cleanup;
		memset(&cbai, 0, sizeof cbai);
		cbai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
		cbai.commandPool = cpool;
		cbai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
		cbai.commandBufferCount = 1;
		if (d_acb(dev, &cbai, &cb) != VK_SUCCESS)
			goto cleanup;
		memset(&fci, 0, sizeof fci);
		fci.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
		if (d_cfence(dev, &fci, NULL, &fence) != VK_SUCCESS)
			goto cleanup;
	}

	if (!probe_alloc_buf(dev, &mp, sbuf_bytes, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
	                     VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT, 0,
	                     d_cbuf, d_req, d_amem, d_bind, &sbuf, &smem))
		goto cleanup;

	{
		VkDescriptorSetLayoutBinding bind;
		VkDescriptorSetLayoutCreateInfo dslci;
		VkPushConstantRange pcr;
		VkPipelineLayoutCreateInfo plci;
		VkShaderModuleCreateInfo smci;
		VkComputePipelineCreateInfo cpci;
		VkDescriptorPoolSize dps;
		VkDescriptorPoolCreateInfo dpci;
		VkDescriptorSetAllocateInfo dsai;
		VkDescriptorBufferInfo dbi;
		VkWriteDescriptorSet wds;

		memset(&bind, 0, sizeof bind);
		bind.binding = 0;
		bind.descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
		bind.descriptorCount = 1;
		bind.stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
		memset(&dslci, 0, sizeof dslci);
		dslci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
		dslci.bindingCount = 1;
		dslci.pBindings = &bind;
		if (d_cdsl(dev, &dslci, NULL, &dsl) != VK_SUCCESS)
			goto cleanup;

		memset(&pcr, 0, sizeof pcr);
		pcr.stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
		pcr.offset = 0;
		pcr.size = sizeof(uint32_t);
		memset(&plci, 0, sizeof plci);
		plci.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
		plci.setLayoutCount = 1;
		plci.pSetLayouts = &dsl;
		plci.pushConstantRangeCount = 1;
		plci.pPushConstantRanges = &pcr;
		if (d_cpl(dev, &plci, NULL, &pl) != VK_SUCCESS)
			goto cleanup;

		memset(&smci, 0, sizeof smci);
		smci.sType = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO;
		smci.codeSize = sizeof spv_probe_alu;
		smci.pCode = spv_probe_alu;
		if (d_csm(dev, &smci, NULL, &sm) != VK_SUCCESS)
			goto cleanup;

		memset(&cpci, 0, sizeof cpci);
		cpci.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
		cpci.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
		cpci.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
		cpci.stage.module = sm;
		cpci.stage.pName = "main";
		cpci.layout = pl;
		if (d_ccp(dev, VK_NULL_HANDLE, 1, &cpci, NULL, &pipe) != VK_SUCCESS)
			goto cleanup;

		memset(&dps, 0, sizeof dps);
		dps.type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
		dps.descriptorCount = 1;
		memset(&dpci, 0, sizeof dpci);
		dpci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
		dpci.maxSets = 1;
		dpci.poolSizeCount = 1;
		dpci.pPoolSizes = &dps;
		if (d_cdp(dev, &dpci, NULL, &dp) != VK_SUCCESS)
			goto cleanup;
		memset(&dsai, 0, sizeof dsai);
		dsai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
		dsai.descriptorPool = dp;
		dsai.descriptorSetCount = 1;
		dsai.pSetLayouts = &dsl;
		if (d_ads(dev, &dsai, &ds) != VK_SUCCESS)
			goto cleanup;
		memset(&dbi, 0, sizeof dbi);
		dbi.buffer = sbuf;
		dbi.offset = 0;
		dbi.range = sbuf_bytes;
		memset(&wds, 0, sizeof wds);
		wds.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
		wds.dstSet = ds;
		wds.dstBinding = 0;
		wds.descriptorCount = 1;
		wds.descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
		wds.pBufferInfo = &dbi;
		d_uds(dev, 1, &wds, 0, NULL);
	}

	if (ts_bits > 0 && pp.limits.timestampPeriod > 0.0f && d_cqp && d_dqp && d_rqp && d_ts && d_qres) {
		VkQueryPoolCreateInfo qpci;
		memset(&qpci, 0, sizeof qpci);
		qpci.sType = VK_STRUCTURE_TYPE_QUERY_POOL_CREATE_INFO;
		qpci.queryType = VK_QUERY_TYPE_TIMESTAMP;
		qpci.queryCount = 4;
		if (d_cqp(dev, &qpci, NULL, &qp) != VK_SUCCESS)
			qp = VK_NULL_HANDLE;
	}

	/* Probe A: minimal 1-WG noop (iters=0) submit+wait round-trip latency */
	if (!probe_time_cpu_dispatch(dev, q, cb, fence, pipe, pl, ds, 0u, 1u,
	                             d_rcb, d_bcb, d_ecb, d_bindp, d_bindds, d_push, d_disp,
	                             d_rfences, d_submit, d_wfences, &launch_ns))
		goto cleanup;

	/* Probe B: 1 WG vs 256 WGs with iters=64 (differential throughput + correctness check) */
	if (qp != VK_NULL_HANDLE) {
		VkCommandBufferBeginInfo cbbi;
		VkMemoryBarrier mb;
		VkSubmitInfo si;
		uint64_t ts_mask = ts_bits >= 64 ? ~UINT64_C(0) : ((UINT64_C(1) << ts_bits) - UINT64_C(1));
		d_rcb(cb, 0);
		memset(&cbbi, 0, sizeof cbbi);
		cbbi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
		if (d_bcb(cb, &cbbi) != VK_SUCCESS)
			goto cleanup;
		d_rqp(cb, qp, 0, 4);
		d_bindp(cb, VK_PIPELINE_BIND_POINT_COMPUTE, pipe);
		d_bindds(cb, VK_PIPELINE_BIND_POINT_COMPUTE, pl, 0, 1, &ds, 0, NULL);
		d_push(cb, pl, VK_SHADER_STAGE_COMPUTE_BIT, 0, sizeof iters, &iters);
		d_ts(cb, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, qp, 0);
		d_disp(cb, 1, 1, 1);
		memset(&mb, 0, sizeof mb);
		mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
		mb.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT;
		mb.dstAccessMask = VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT;
		d_bar(cb, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, 0, 1, &mb, 0,
		      NULL, 0, NULL);
		d_ts(cb, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, qp, 1);
		d_ts(cb, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, qp, 2);
		d_disp(cb, probe_wgs, 1, 1);
		d_ts(cb, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, qp, 3);
		if (d_ecb(cb) != VK_SUCCESS)
			goto cleanup;

		memset(&si, 0, sizeof si);
		si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
		si.commandBufferCount = 1;
		si.pCommandBuffers = &cb;
		d_rfences(dev, 1, &fence);
		if (d_submit(q, 1, &si, fence) != VK_SUCCESS ||
		    d_wfences(dev, 1, &fence, VK_TRUE, UINT64_MAX) != VK_SUCCESS)
			goto cleanup;
		for (r = 0; r < PROBE_RUNS; r++) {
			uint64_t qv[4] = {0, 0, 0, 0}, ts_s, ts_l, d_ticks;
			d_rfences(dev, 1, &fence);
			if (d_submit(q, 1, &si, fence) != VK_SUCCESS ||
			    d_wfences(dev, 1, &fence, VK_TRUE, UINT64_MAX) != VK_SUCCESS)
				goto cleanup;
			if (d_qres(dev, qp, 0, 4, sizeof qv, qv, sizeof(uint64_t),
			           VK_QUERY_RESULT_64_BIT | VK_QUERY_RESULT_WAIT_BIT) != VK_SUCCESS)
				goto cleanup;
			ts_s = (qv[1] - qv[0]) & ts_mask;
			ts_l = (qv[3] - qv[2]) & ts_mask;
			d_ticks = ts_l > ts_s ? ts_l - ts_s : ts_l;
			wg_samples[r] = (uint64_t)((double)d_ticks * (double)pp.limits.timestampPeriod);
		}
		delta_ns = probe_median_u64(wg_samples, PROBE_RUNS);
		out->used_timestamp = 1;
	} else {
		uint64_t small_ns = 0, large_ns = 0;
		if (!probe_time_cpu_dispatch(dev, q, cb, fence, pipe, pl, ds, iters, 1u,
		                             d_rcb, d_bcb, d_ecb, d_bindp, d_bindds, d_push, d_disp,
		                             d_rfences, d_submit, d_wfences, &small_ns))
			goto cleanup;
		if (!probe_time_cpu_dispatch(dev, q, cb, fence, pipe, pl, ds, iters, probe_wgs,
		                             d_rcb, d_bcb, d_ecb, d_bindp, d_bindds, d_push, d_disp,
		                             d_rfences, d_submit, d_wfences, &large_ns))
			goto cleanup;
		delta_ns = large_ns > small_ns ? large_ns - small_ns : large_ns;
	}

	/* Verify the GPU actually executed the shader and wrote the expected ALU result */
	{
		void *mapped = NULL;
		uint32_t got0 = 0, got_last = 0;
		uint32_t last_idx = probe_wgs * 64u - 1u;
		if (d_map(dev, smem, 0, sbuf_bytes, 0, &mapped) != VK_SUCCESS || !mapped)
			goto cleanup;
		got0 = ((const uint32_t *)mapped)[0];
		got_last = ((const uint32_t *)mapped)[last_idx];
		d_unmap(dev, smem);
		if (got0 != probe_alu_ref_item(0, iters) || got_last != probe_alu_ref_item(last_idx, iters))
			goto cleanup;
	}

	/* Probe C: host-visible -> device-local copy rate on discrete GPUs */
	if (discrete && d_copy &&
	    probe_alloc_buf(dev, &mp, copy_bytes, VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
	                    VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT, 0,
	                    d_cbuf, d_req, d_amem, d_bind, &xsrc, &xmem) &&
	    probe_alloc_buf(dev, &mp, copy_bytes, VK_BUFFER_USAGE_TRANSFER_DST_BIT,
	                    VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT,
	                    d_cbuf, d_req, d_amem, d_bind, &dbuf, &dmem)) {
		VkCommandBufferBeginInfo cbbi;
		VkBufferCopy reg;
		VkSubmitInfo si;
		d_rcb(cb, 0);
		memset(&cbbi, 0, sizeof cbbi);
		cbbi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
		if (d_bcb(cb, &cbbi) == VK_SUCCESS) {
			memset(&reg, 0, sizeof reg);
			reg.size = copy_bytes;
			if (qp != VK_NULL_HANDLE) {
				d_rqp(cb, qp, 0, 2);
				d_ts(cb, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, qp, 0);
			}
			d_copy(cb, xsrc, dbuf, 1, &reg);
			if (qp != VK_NULL_HANDLE)
				d_ts(cb, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, qp, 1);
			if (d_ecb(cb) == VK_SUCCESS) {
				memset(&si, 0, sizeof si);
				si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
				si.commandBufferCount = 1;
				si.pCommandBuffers = &cb;
				d_rfences(dev, 1, &fence);
				if (d_submit(q, 1, &si, fence) == VK_SUCCESS &&
				    d_wfences(dev, 1, &fence, VK_TRUE, UINT64_MAX) == VK_SUCCESS) {
					uint64_t ts_mask = ts_bits >= 64
					                       ? ~UINT64_C(0)
					                       : ((UINT64_C(1) << ts_bits) - UINT64_C(1));
					uint64_t cp_ns;
					for (r = 0; r < PROBE_RUNS; r++) {
						uint64_t t0 = probe_now_ns(), t1;
						d_rfences(dev, 1, &fence);
						if (d_submit(q, 1, &si, fence) != VK_SUCCESS ||
						    d_wfences(dev, 1, &fence, VK_TRUE, UINT64_MAX) != VK_SUCCESS) {
							cp_samples[r] = 0;
							continue;
						}
						t1 = probe_now_ns();
						if (qp != VK_NULL_HANDLE) {
							uint64_t qv[2] = {0, 0};
							if (d_qres(dev, qp, 0, 2, sizeof qv, qv, sizeof(uint64_t),
							           VK_QUERY_RESULT_64_BIT | VK_QUERY_RESULT_WAIT_BIT) ==
							    VK_SUCCESS) {
								uint64_t dt = (qv[1] - qv[0]) & ts_mask;
								cp_samples[r] = (uint64_t)((double)dt *
								                           (double)pp.limits.timestampPeriod);
								continue;
							}
						}
						cp_ns = t1 > t0 ? t1 - t0 : 0;
						cp_samples[r] = cp_ns > launch_ns ? cp_ns - launch_ns : cp_ns;
					}
					cp_ns = probe_median_u64(cp_samples, PROBE_RUNS);
					if (cp_ns > 0)
						out->copy_mbps = ((uint64_t)copy_bytes * UINT64_C(1000)) / cp_ns;
				}
			}
		}
	}

	out->launch_fs = launch_ns * UINT64_C(1000000);
	out->wg_fs = (delta_ns * UINT64_C(1000000)) / (probe_wgs - 1u);
	if (out->wg_fs == 0 && launch_ns > 0)
		out->wg_fs = 1;
	out->op_fs = out->wg_fs / (UINT64_C(64) * UINT64_C(256));
	if (out->wg_fs > 0 && out->op_fs == 0)
		out->op_fs = 1;
	out->cost_fs = out->launch_fs + UINT64_C(64) * out->wg_fs;
	out->ok = 1;

cleanup:
	if (d_idle && dev != VK_NULL_HANDLE)
		d_idle(dev);
	if (d_dqp && qp != VK_NULL_HANDLE)
		d_dqp(dev, qp, NULL);
	if (d_ddp && dp != VK_NULL_HANDLE)
		d_ddp(dev, dp, NULL);
	if (d_dp && pipe != VK_NULL_HANDLE)
		d_dp(dev, pipe, NULL);
	if (d_dsm && sm != VK_NULL_HANDLE)
		d_dsm(dev, sm, NULL);
	if (d_dpl && pl != VK_NULL_HANDLE)
		d_dpl(dev, pl, NULL);
	if (d_ddsl && dsl != VK_NULL_HANDLE)
		d_ddsl(dev, dsl, NULL);
	if (d_dbuf && dbuf != VK_NULL_HANDLE)
		d_dbuf(dev, dbuf, NULL);
	if (d_dbuf && xsrc != VK_NULL_HANDLE)
		d_dbuf(dev, xsrc, NULL);
	if (d_fmem && dmem != VK_NULL_HANDLE)
		d_fmem(dev, dmem, NULL);
	if (d_fmem && xmem != VK_NULL_HANDLE)
		d_fmem(dev, xmem, NULL);
	if (d_dbuf && sbuf != VK_NULL_HANDLE)
		d_dbuf(dev, sbuf, NULL);
	if (d_fmem && smem != VK_NULL_HANDLE)
		d_fmem(dev, smem, NULL);
	if (d_dfence && fence != VK_NULL_HANDLE)
		d_dfence(dev, fence, NULL);
	if (d_dpool && cpool != VK_NULL_HANDLE)
		d_dpool(dev, cpool, NULL);
	if (d_destroy && dev != VK_NULL_HANDLE)
		d_destroy(dev, NULL);
}

static uint32_t ctil_probe_vk(uint32_t slot_index, struct ctil_gpu_probe *out, uint32_t max_slots)
{
	struct vk_session vs;
	uint32_t count = 0, i;

	if (!vk_session_open(&vs, "xspe-ctil-probe", CTIL_GPU_SLOTS_MAX))
		return 0;

	if (slot_index != UINT32_MAX) {
		if (slot_index < vs.ndevs) {
			probe_one_vk_device(&vs, vs.pds[slot_index], slot_index, &out[0]);
			count = 1;
		}
	} else {
		for (i = 0; i < vs.ndevs && count < max_slots; i++) {
			VkQueueFamilyProperties qf[32];
			uint32_t nqf = 32, qi;
			int has_compute = 0;
			vs.queues(vs.pds[i], &nqf, qf);
			for (qi = 0; qi < nqf; qi++) {
				if (qf[qi].queueFlags & VK_QUEUE_COMPUTE_BIT) {
					has_compute = 1;
					break;
				}
			}
			if (has_compute)
				probe_one_vk_device(&vs, vs.pds[i], i, &out[count++]);
		}
	}

	vk_session_close(&vs);
	return count;
}

uint32_t ctil_gpu_discover(struct ctil_gpu_slot *out, uint32_t max_slots)
{
	if (!out || max_slots == 0)
		return 0;
	return ctil_discover_vk(out, max_slots);
}

uint32_t ctil_gpu_probe(uint32_t slot_index, struct ctil_gpu_probe *out, uint32_t max_slots)
{
	if (!out || max_slots == 0)
		return 0;
	return ctil_probe_vk(slot_index, out, max_slots);
}

static int ctil_dispatch_vk(const struct ctil_gpu_dispatch_desc *desc)
{
	struct vk_session vs;
	VkPhysicalDevice pd;
	VkPhysicalDeviceFeatures feats, enable_feats;
	VkPhysicalDeviceMemoryProperties mp;
	VkQueueFamilyProperties qf[32];
	uint32_t nqf = 32, qfam = UINT32_MAX, qi, gy, gz, i;
	int have_ded = 0, ok = 0;
	float qprio = 1.0f;

	PFN_vkCreateDevice p_cdev;
	PFN_vkGetDeviceProcAddr p_gdpa;
	PFN_vkDestroyDevice d_destroy = NULL;
	PFN_vkGetDeviceQueue d_queue = NULL;
	PFN_vkDeviceWaitIdle d_idle = NULL;
	PFN_vkCreateCommandPool d_cpool = NULL;
	PFN_vkDestroyCommandPool d_dpool = NULL;
	PFN_vkAllocateCommandBuffers d_acb = NULL;
	PFN_vkBeginCommandBuffer d_bcb = NULL;
	PFN_vkEndCommandBuffer d_ecb = NULL;
	PFN_vkCreateFence d_cfence = NULL;
	PFN_vkDestroyFence d_dfence = NULL;
	PFN_vkResetFences d_rfences = NULL;
	PFN_vkWaitForFences d_wfences = NULL;
	PFN_vkQueueSubmit d_submit = NULL;
	PFN_vkCreateBuffer d_cbuf = NULL;
	PFN_vkDestroyBuffer d_dbuf = NULL;
	PFN_vkGetBufferMemoryRequirements d_req = NULL;
	PFN_vkAllocateMemory d_amem = NULL;
	PFN_vkFreeMemory d_fmem = NULL;
	PFN_vkBindBufferMemory d_bind = NULL;
	PFN_vkMapMemory d_map = NULL;
	PFN_vkUnmapMemory d_unmap = NULL;
	PFN_vkCreateDescriptorSetLayout d_cdsl = NULL;
	PFN_vkDestroyDescriptorSetLayout d_ddsl = NULL;
	PFN_vkCreatePipelineLayout d_cpl = NULL;
	PFN_vkDestroyPipelineLayout d_dpl = NULL;
	PFN_vkCreateShaderModule d_csm = NULL;
	PFN_vkDestroyShaderModule d_dsm = NULL;
	PFN_vkCreateComputePipelines d_ccp = NULL;
	PFN_vkDestroyPipeline d_dp = NULL;
	PFN_vkCreateDescriptorPool d_cdp = NULL;
	PFN_vkDestroyDescriptorPool d_ddp = NULL;
	PFN_vkAllocateDescriptorSets d_ads = NULL;
	PFN_vkUpdateDescriptorSets d_uds = NULL;
	PFN_vkCmdBindPipeline d_bindp = NULL;
	PFN_vkCmdBindDescriptorSets d_bindds = NULL;
	PFN_vkCmdDispatch d_disp = NULL;

	VkDeviceQueueCreateInfo qci;
	VkDeviceCreateInfo dci;
	VkDevice dev = VK_NULL_HANDLE;
	VkQueue q = VK_NULL_HANDLE;
	VkCommandPool cpool = VK_NULL_HANDLE;
	VkCommandBuffer cb = VK_NULL_HANDLE;
	VkFence fence = VK_NULL_HANDLE;
	VkBuffer b0 = VK_NULL_HANDLE, b1 = VK_NULL_HANDLE, bs = VK_NULL_HANDLE;
	VkDeviceMemory m0 = VK_NULL_HANDLE, m1 = VK_NULL_HANDLE, ms = VK_NULL_HANDLE;
	VkDescriptorSetLayout sl[3] = {VK_NULL_HANDLE, VK_NULL_HANDLE, VK_NULL_HANDLE};
	VkPipelineLayout pl = VK_NULL_HANDLE;
	VkShaderModule sm = VK_NULL_HANDLE;
	VkPipeline pipe = VK_NULL_HANDLE;
	VkDescriptorPool dp = VK_NULL_HANDLE;
	VkDescriptorSet sets[3] = {VK_NULL_HANDLE, VK_NULL_HANDLE, VK_NULL_HANDLE};
	VkDeviceSize u0_bytes, u1_bytes = 64u, buf_bytes;
	void *mapped = NULL;

	if (!desc || !desc->spv_words || desc->spv_word_count == 0 ||
	    !desc->buf_words || desc->buf_word_count == 0 || desc->groups_x == 0)
		return 0;
	gy = desc->groups_y ? desc->groups_y : 1u;
	gz = desc->groups_z ? desc->groups_z : 1u;
	u0_bytes = (desc->u0_words && desc->u0_word_count > 0)
	               ? (VkDeviceSize)desc->u0_word_count * sizeof(uint32_t)
	               : (VkDeviceSize)64u;
	buf_bytes = (VkDeviceSize)desc->buf_word_count * sizeof(uint32_t);

	if (!vk_session_open(&vs, "xspe-ctil-dispatch", CTIL_GPU_SLOTS_MAX))
		return 0;
	if (desc->slot_index >= vs.ndevs) {
		vk_session_close(&vs);
		return 0;
	}
	pd = vs.pds[desc->slot_index];

	VK_SYM(vs.gipa, vs.inst, p_cdev, "vkCreateDevice");
	VK_SYM(vs.gipa, vs.inst, p_gdpa, "vkGetDeviceProcAddr");
	if (!p_cdev || !p_gdpa) {
		vk_session_close(&vs);
		return 0;
	}

	memset(&mp, 0, sizeof mp);
	vs.mem(pd, &mp);
	vs.queues(pd, &nqf, qf);
	for (qi = 0; qi < nqf; qi++) {
		if (qf[qi].queueFlags & VK_QUEUE_COMPUTE_BIT) {
			int ded = !(qf[qi].queueFlags & VK_QUEUE_GRAPHICS_BIT);
			if (qfam == UINT32_MAX || (ded && !have_ded)) {
				qfam = qi;
				have_ded = ded;
			}
		}
	}
	if (qfam == UINT32_MAX) {
		vk_session_close(&vs);
		return 0;
	}

	memset(&feats, 0, sizeof feats);
	memset(&enable_feats, 0, sizeof enable_feats);
	vs.feats(pd, &feats);
	if (feats.shaderInt64)
		enable_feats.shaderInt64 = VK_TRUE;

	memset(&qci, 0, sizeof qci);
	qci.sType = VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO;
	qci.queueFamilyIndex = qfam;
	qci.queueCount = 1;
	qci.pQueuePriorities = &qprio;
	memset(&dci, 0, sizeof dci);
	dci.sType = VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO;
	dci.queueCreateInfoCount = 1;
	dci.pQueueCreateInfos = &qci;
	if (feats.shaderInt64)
		dci.pEnabledFeatures = &enable_feats;
	if (p_cdev(pd, &dci, NULL, &dev) != VK_SUCCESS || dev == VK_NULL_HANDLE) {
		vk_session_close(&vs);
		return 0;
	}

#define DSYM(dst, name)                                 \
	do {                                            \
		union {                                 \
			PFN_vkVoidFunction vf;          \
			__typeof__(dst) fn;             \
		} _u;                                   \
		_u.vf = p_gdpa(dev, name);              \
		dst = _u.fn;                            \
	} while (0)
	DSYM(d_destroy, "vkDestroyDevice");
	DSYM(d_queue, "vkGetDeviceQueue");
	DSYM(d_idle, "vkDeviceWaitIdle");
	DSYM(d_cpool, "vkCreateCommandPool");
	DSYM(d_dpool, "vkDestroyCommandPool");
	DSYM(d_acb, "vkAllocateCommandBuffers");
	DSYM(d_bcb, "vkBeginCommandBuffer");
	DSYM(d_ecb, "vkEndCommandBuffer");
	DSYM(d_cfence, "vkCreateFence");
	DSYM(d_dfence, "vkDestroyFence");
	DSYM(d_rfences, "vkResetFences");
	DSYM(d_wfences, "vkWaitForFences");
	DSYM(d_submit, "vkQueueSubmit");
	DSYM(d_cbuf, "vkCreateBuffer");
	DSYM(d_dbuf, "vkDestroyBuffer");
	DSYM(d_req, "vkGetBufferMemoryRequirements");
	DSYM(d_amem, "vkAllocateMemory");
	DSYM(d_fmem, "vkFreeMemory");
	DSYM(d_bind, "vkBindBufferMemory");
	DSYM(d_map, "vkMapMemory");
	DSYM(d_unmap, "vkUnmapMemory");
	DSYM(d_cdsl, "vkCreateDescriptorSetLayout");
	DSYM(d_ddsl, "vkDestroyDescriptorSetLayout");
	DSYM(d_cpl, "vkCreatePipelineLayout");
	DSYM(d_dpl, "vkDestroyPipelineLayout");
	DSYM(d_csm, "vkCreateShaderModule");
	DSYM(d_dsm, "vkDestroyShaderModule");
	DSYM(d_ccp, "vkCreateComputePipelines");
	DSYM(d_dp, "vkDestroyPipeline");
	DSYM(d_cdp, "vkCreateDescriptorPool");
	DSYM(d_ddp, "vkDestroyDescriptorPool");
	DSYM(d_ads, "vkAllocateDescriptorSets");
	DSYM(d_uds, "vkUpdateDescriptorSets");
	DSYM(d_bindp, "vkCmdBindPipeline");
	DSYM(d_bindds, "vkCmdBindDescriptorSets");
	DSYM(d_disp, "vkCmdDispatch");
#undef DSYM

	if (!d_destroy || !d_queue || !d_cpool || !d_dpool || !d_acb || !d_bcb || !d_ecb ||
	    !d_cfence || !d_dfence || !d_rfences || !d_wfences || !d_submit || !d_cbuf || !d_dbuf ||
	    !d_req || !d_amem || !d_fmem || !d_bind || !d_map || !d_unmap || !d_cdsl || !d_ddsl ||
	    !d_cpl || !d_dpl || !d_csm || !d_dsm || !d_ccp || !d_dp || !d_cdp || !d_ddp || !d_ads ||
	    !d_uds || !d_bindp || !d_bindds || !d_disp)
		goto cleanup;

	d_queue(dev, qfam, 0, &q);

	{
		VkCommandPoolCreateInfo cpci;
		VkCommandBufferAllocateInfo cbai;
		VkFenceCreateInfo fci;
		memset(&cpci, 0, sizeof cpci);
		cpci.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
		cpci.queueFamilyIndex = qfam;
		if (d_cpool(dev, &cpci, NULL, &cpool) != VK_SUCCESS)
			goto cleanup;
		memset(&cbai, 0, sizeof cbai);
		cbai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
		cbai.commandPool = cpool;
		cbai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
		cbai.commandBufferCount = 1;
		if (d_acb(dev, &cbai, &cb) != VK_SUCCESS)
			goto cleanup;
		memset(&fci, 0, sizeof fci);
		fci.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
		if (d_cfence(dev, &fci, NULL, &fence) != VK_SUCCESS)
			goto cleanup;
	}

	if (!probe_alloc_buf(dev, &mp, u0_bytes, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT,
	                     VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT, 0,
	                     d_cbuf, d_req, d_amem, d_bind, &b0, &m0) ||
	    !probe_alloc_buf(dev, &mp, u1_bytes, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT,
	                     VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT, 0,
	                     d_cbuf, d_req, d_amem, d_bind, &b1, &m1) ||
	    !probe_alloc_buf(dev, &mp, buf_bytes, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
	                     VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT, 0,
	                     d_cbuf, d_req, d_amem, d_bind, &bs, &ms))
		goto cleanup;

	if (d_map(dev, m0, 0, u0_bytes, 0, &mapped) != VK_SUCCESS || !mapped)
		goto cleanup;
	if (desc->u0_words && desc->u0_word_count > 0)
		memcpy(mapped, desc->u0_words, (size_t)u0_bytes);
	else
		memset(mapped, 0, (size_t)u0_bytes);
	d_unmap(dev, m0);

	if (d_map(dev, m1, 0, u1_bytes, 0, &mapped) != VK_SUCCESS || !mapped)
		goto cleanup;
	memset(mapped, 0, (size_t)u1_bytes);
	d_unmap(dev, m1);

	if (d_map(dev, ms, 0, buf_bytes, 0, &mapped) != VK_SUCCESS || !mapped)
		goto cleanup;
	memcpy(mapped, desc->buf_words, (size_t)buf_bytes);
	d_unmap(dev, ms);

	{
		VkDescriptorSetLayoutBinding lb[2];
		VkDescriptorSetLayoutCreateInfo dl;
		VkPipelineLayoutCreateInfo pli;
		VkShaderModuleCreateInfo smci;
		VkComputePipelineCreateInfo cpci;
		VkDescriptorPoolSize dps[2];
		VkDescriptorPoolCreateInfo dpci;
		VkDescriptorSetAllocateInfo dsai;
		VkDescriptorBufferInfo dbi[3];
		VkWriteDescriptorSet w[3];
		VkCommandBufferBeginInfo cbbi;
		VkSubmitInfo si;

		memset(&dl, 0, sizeof dl);
		dl.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
		if (d_cdsl(dev, &dl, NULL, &sl[0]) != VK_SUCCESS)
			goto cleanup;
		memset(lb, 0, sizeof lb);
		for (i = 0; i < 2; i++) {
			lb[i].binding = i;
			lb[i].descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
			lb[i].descriptorCount = 1;
			lb[i].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
		}
		dl.bindingCount = 2;
		dl.pBindings = lb;
		if (d_cdsl(dev, &dl, NULL, &sl[1]) != VK_SUCCESS)
			goto cleanup;
		lb[0].binding = 0;
		lb[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
		dl.bindingCount = 1;
		dl.pBindings = lb;
		if (d_cdsl(dev, &dl, NULL, &sl[2]) != VK_SUCCESS)
			goto cleanup;

		memset(&pli, 0, sizeof pli);
		pli.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
		pli.setLayoutCount = 3;
		pli.pSetLayouts = sl;
		if (d_cpl(dev, &pli, NULL, &pl) != VK_SUCCESS)
			goto cleanup;

		memset(&smci, 0, sizeof smci);
		smci.sType = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO;
		smci.codeSize = (size_t)desc->spv_word_count * sizeof(uint32_t);
		smci.pCode = desc->spv_words;
		if (d_csm(dev, &smci, NULL, &sm) != VK_SUCCESS)
			goto cleanup;

		memset(&cpci, 0, sizeof cpci);
		cpci.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
		cpci.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
		cpci.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
		cpci.stage.module = sm;
		cpci.stage.pName = "main";
		cpci.layout = pl;
		if (d_ccp(dev, VK_NULL_HANDLE, 1, &cpci, NULL, &pipe) != VK_SUCCESS)
			goto cleanup;

		memset(dps, 0, sizeof dps);
		dps[0].type = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
		dps[0].descriptorCount = 2;
		dps[1].type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
		dps[1].descriptorCount = 1;
		memset(&dpci, 0, sizeof dpci);
		dpci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
		dpci.maxSets = 3;
		dpci.poolSizeCount = 2;
		dpci.pPoolSizes = dps;
		if (d_cdp(dev, &dpci, NULL, &dp) != VK_SUCCESS)
			goto cleanup;

		memset(&dsai, 0, sizeof dsai);
		dsai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
		dsai.descriptorPool = dp;
		dsai.descriptorSetCount = 3;
		dsai.pSetLayouts = sl;
		if (d_ads(dev, &dsai, sets) != VK_SUCCESS)
			goto cleanup;

		memset(dbi, 0, sizeof dbi);
		dbi[0].buffer = b0;
		dbi[0].range = u0_bytes;
		dbi[1].buffer = b1;
		dbi[1].range = u1_bytes;
		dbi[2].buffer = bs;
		dbi[2].range = buf_bytes;
		memset(w, 0, sizeof w);
		w[0].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
		w[0].dstSet = sets[1];
		w[0].dstBinding = 0;
		w[0].descriptorCount = 1;
		w[0].descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
		w[0].pBufferInfo = &dbi[0];
		w[1].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
		w[1].dstSet = sets[1];
		w[1].dstBinding = 1;
		w[1].descriptorCount = 1;
		w[1].descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
		w[1].pBufferInfo = &dbi[1];
		w[2].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
		w[2].dstSet = sets[2];
		w[2].dstBinding = 0;
		w[2].descriptorCount = 1;
		w[2].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
		w[2].pBufferInfo = &dbi[2];
		d_uds(dev, 3, w, 0, NULL);

		memset(&cbbi, 0, sizeof cbbi);
		cbbi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
		if (d_bcb(cb, &cbbi) != VK_SUCCESS)
			goto cleanup;
		d_bindp(cb, VK_PIPELINE_BIND_POINT_COMPUTE, pipe);
		d_bindds(cb, VK_PIPELINE_BIND_POINT_COMPUTE, pl, 0, 3, sets, 0, NULL);
		d_disp(cb, desc->groups_x, gy, gz);
		if (d_ecb(cb) != VK_SUCCESS)
			goto cleanup;

		memset(&si, 0, sizeof si);
		si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
		si.commandBufferCount = 1;
		si.pCommandBuffers = &cb;
		d_rfences(dev, 1, &fence);
		if (d_submit(q, 1, &si, fence) != VK_SUCCESS ||
		    d_wfences(dev, 1, &fence, VK_TRUE, UINT64_MAX) != VK_SUCCESS)
			goto cleanup;
	}

	if (d_map(dev, ms, 0, buf_bytes, 0, &mapped) != VK_SUCCESS || !mapped)
		goto cleanup;
	memcpy(desc->buf_words, mapped, (size_t)buf_bytes);
	d_unmap(dev, ms);
	ok = 1;

cleanup:
	if (d_idle && dev != VK_NULL_HANDLE)
		d_idle(dev);
	if (d_ddp && dp != VK_NULL_HANDLE)
		d_ddp(dev, dp, NULL);
	if (d_dp && pipe != VK_NULL_HANDLE)
		d_dp(dev, pipe, NULL);
	if (d_dsm && sm != VK_NULL_HANDLE)
		d_dsm(dev, sm, NULL);
	if (d_dpl && pl != VK_NULL_HANDLE)
		d_dpl(dev, pl, NULL);
	for (i = 0; i < 3; i++) {
		if (d_ddsl && sl[i] != VK_NULL_HANDLE)
			d_ddsl(dev, sl[i], NULL);
	}
	if (d_dbuf && b0 != VK_NULL_HANDLE)
		d_dbuf(dev, b0, NULL);
	if (d_dbuf && b1 != VK_NULL_HANDLE)
		d_dbuf(dev, b1, NULL);
	if (d_dbuf && bs != VK_NULL_HANDLE)
		d_dbuf(dev, bs, NULL);
	if (d_fmem && m0 != VK_NULL_HANDLE)
		d_fmem(dev, m0, NULL);
	if (d_fmem && m1 != VK_NULL_HANDLE)
		d_fmem(dev, m1, NULL);
	if (d_fmem && ms != VK_NULL_HANDLE)
		d_fmem(dev, ms, NULL);
	if (d_dfence && fence != VK_NULL_HANDLE)
		d_dfence(dev, fence, NULL);
	if (d_dpool && cpool != VK_NULL_HANDLE)
		d_dpool(dev, cpool, NULL);
	if (d_destroy && dev != VK_NULL_HANDLE)
		d_destroy(dev, NULL);
	vk_session_close(&vs);
	return ok;
}

int ctil_gpu_dispatch(const struct ctil_gpu_dispatch_desc *desc)
{
	return ctil_dispatch_vk(desc);
}

#else

uint32_t ctil_gpu_discover(struct ctil_gpu_slot *out, uint32_t max_slots)
{
	(void)out;
	(void)max_slots;
	return 0;
}

uint32_t ctil_gpu_probe(uint32_t slot_index, struct ctil_gpu_probe *out, uint32_t max_slots)
{
	(void)slot_index;
	(void)out;
	(void)max_slots;
	return 0;
}

int ctil_gpu_dispatch(const struct ctil_gpu_dispatch_desc *desc)
{
	(void)desc;
	return 0;
}

#endif
