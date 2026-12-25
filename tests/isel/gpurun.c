/* SPDX-License-Identifier: GPL-3.0-or-later */
/* gpurun: run the RSX/SPIR-V differential cases (tests/isel/rsxgpu.lisp) on
 * the Vulkan device and compare with the reference interpreter.
 *
 * gpurun DIR reads DIR/cases: one line per case,
 *   NAME INVOCATIONS COMPARE-MASK ABS REL
 * and for each case DIR/NAME.spv (a compute module from the translator's
 * harness mode), NAME.u0 and NAME.u1 (the uniform banks, set 1 bindings 0
 * and 1), NAME.in (the storage buffer, set 2 binding 0: 64 vec4s per
 * invocation, inputs in slots 0..31) and NAME.want (the reference: 64 vec4s
 * per invocation). NAME.st, when there is one, is the storage table of the constant banks (set 1
 * binding 2, a storage buffer: bank e's first word at word 2 e, its size in words at 2 e + 1, then the banks'
 * words; tests/isel/sm53gpu.lisp writes it for a program whose LDC reads a bank at an index read at run time).
 * A zero mask compares the whole storage table with NAME.st.want after dispatch.
 * The slots of COMPARE-MASK (bit k: slot 32 + k) of every
 * invocation must agree within ABS + REL * |want|, where the reference is
 * finite and below 1e30; with ABS below 0, bit for bit (an integer case:
 * SM53's registers, tests/isel/sm53gpu.lisp). NAME.skip, when there is one (64 words per
 * invocation, bit c of word 32 + k: component c of slot 32 + k), names the
 * lanes whose reference went through a NaN or an infinity in the
 * interpreter: a module that does not declare SignedZeroInfNanPreserve (the
 * spec's limits) promises nothing there, so they are counted, not compared.
 * Prints one line per case; exits 1 on a mismatch, 77 (SKIP) without a device. gpurun DIR EXT also writes
 * each case's storage buffer, as the device left it, to DIR/NAME.EXT, to compare with another host's
 * (tests/isel/rocmgpu.cmake: the SPIR-V path against the ROCm one).
 *
 * gpurun --bench DIR ROUNDS times each case of DIR/cases (tests/isel/rocmbench.cmake, beside hsarun's): the
 * case's files hold a block of invocations that is repeated up to its INVOCATIONS, the storage buffer is
 * device-local (filled from a host-visible stage before each round, outside the time), one dispatch warms,
 * then ROUNDS dispatches each print "NAME vk ROUND GPU-NS WALL-NS": the dispatch's time on the GPU (two
 * timestamp queries around it, by the device's timestampPeriod) and from its submit to its fence. The last
 * round's results must be the reference, bit for bit (an integer case's ABS -1 only).
 *
 * A module that declares the capability FMAKHR (OpFmaKHR, SPV_KHR_fma) runs where the device has
 * VK_KHR_shader_fma with shaderFmaFloat32, which gpurun then enables; elsewhere its case is not run, and not
 * counted as a difference.
 *
 * NAME.sub, when there is one (the layout of NAME.skip), names the lanes whose reference read or made an f32
 * subnormal (tests/isel/grvspv.lisp). On a device whose shaderDenormPreserveFloat32 is false (lavapipe) a
 * module's DenormPreserve is not kept, so those lanes are counted, not compared, and the count is said; on a
 * device that keeps subnormals they are compared as the others. */
#define _POSIX_C_SOURCE 200809L /* clock_gettime */
#include <vulkan/vulkan.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#if defined(__has_include)
#if __has_include("vkgpu.h")
#include "vkgpu.h" /* the build's GPU by identity (<build>/gen, cmake/vkgpuid.cmake) */
#endif
#endif
#include "../../tools/ctil/resolute/vulkan/gpupick.h"

static VkInstance inst;
static VkPhysicalDevice pd;
static VkDevice dev;
static VkQueue queue;
static uint32_t family;
static const char *dump_ext; /* gpurun DIR EXT: each case's result buffer to DIR/NAME.EXT */
static const char *vk_device; /* gpurun --vk-device N ...: the Vulkan device by index (gpupick.h) */
static int have_fma;          /* the device was made with VK_KHR_shader_fma and shaderFmaFloat32 */
static int keeps_denorms;     /* the device's shaderDenormPreserveFloat32 (Vulkan 1.2) */

/* NAME.EXT when it exists (n bytes), else NULL and n = 0 */
static void *slurp_optional(const char *dir, const char *name, const char *ext, size_t *n);

static void *slurp(const char *dir, const char *name, const char *ext, size_t *n)
{
	char path[1024];
	FILE *f;
	void *p;
	long len;
	snprintf(path, sizeof path, "%s/%s%s", dir, name, ext);
	f = fopen(path, "rb");
	if (!f) {
		fprintf(stderr, "gpurun: cannot open %s\n", path);
		exit(2);
	}
	fseek(f, 0, SEEK_END);
	len = ftell(f);
	fseek(f, 0, SEEK_SET);
	p = malloc((size_t)len + 16);
	if (!p || fread(p, 1, (size_t)len, f) != (size_t)len) {
		fprintf(stderr, "gpurun: cannot read %s\n", path);
		exit(2);
	}
	fclose(f);
	*n = (size_t)len;
	return p;
}

static void *slurp_optional(const char *dir, const char *name, const char *ext, size_t *n)
{
	char path[1024];
	FILE *f;
	snprintf(path, sizeof path, "%s/%s%s", dir, name, ext);
	f = fopen(path, "rb");
	if (!f) {
		*n = 0;
		return NULL;
	}
	fclose(f);
	return slurp(dir, name, ext, n);
}

static int32_t memory_type(uint32_t bits, VkMemoryPropertyFlags want)
{
	VkPhysicalDeviceMemoryProperties mp;
	uint32_t i;
	vkGetPhysicalDeviceMemoryProperties(pd, &mp);
	for (i = 0; i < mp.memoryTypeCount; i++)
		if ((bits & (1u << i)) && (mp.memoryTypes[i].propertyFlags & want) == want)
			return (int32_t)i;
	return -1;
}

struct buf {
	VkBuffer b;
	VkDeviceMemory m;
	void *p;
	VkDeviceSize size;
};

/* a buffer of SIZE in memory with the properties WANT (mapped when they hold HOST_VISIBLE) */
static void make_buffer_in(struct buf *b, VkDeviceSize size, VkBufferUsageFlags usage, VkMemoryPropertyFlags want)
{
	VkBufferCreateInfo bi;
	VkMemoryRequirements req;
	VkMemoryAllocateInfo ai;
	int32_t type;
	memset(&bi, 0, sizeof bi);
	bi.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	bi.size = size;
	bi.usage = usage;
	vkCreateBuffer(dev, &bi, NULL, &b->b);
	vkGetBufferMemoryRequirements(dev, b->b, &req);
	type = memory_type(req.memoryTypeBits, want);
	if (type < 0) {
		fprintf(stderr, "gpurun: no memory type with the properties %x for a buffer of %llu bytes\n", (unsigned)want,
			(unsigned long long)size);
		exit(2);
	}
	memset(&ai, 0, sizeof ai);
	ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
	ai.allocationSize = req.size;
	ai.memoryTypeIndex = (uint32_t)type;
	if (vkAllocateMemory(dev, &ai, NULL, &b->m) != VK_SUCCESS) {
		fprintf(stderr, "gpurun: cannot allocate %llu bytes of memory type %d\n", (unsigned long long)req.size, type);
		exit(2);
	}
	vkBindBufferMemory(dev, b->b, b->m, 0);
	b->p = NULL;
	if (want & VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT)
		vkMapMemory(dev, b->m, 0, size, 0, &b->p);
	b->size = size;
}

static void make_buffer(struct buf *b, VkDeviceSize size, VkBufferUsageFlags usage)
{
	VkBufferCreateInfo bi;
	VkMemoryRequirements req;
	VkMemoryAllocateInfo ai;
	memset(&bi, 0, sizeof bi);
	bi.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	bi.size = size;
	bi.usage = usage;
	vkCreateBuffer(dev, &bi, NULL, &b->b);
	vkGetBufferMemoryRequirements(dev, b->b, &req);
	memset(&ai, 0, sizeof ai);
	ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
	ai.allocationSize = req.size;
	ai.memoryTypeIndex = (uint32_t)memory_type(req.memoryTypeBits,
		VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
	vkAllocateMemory(dev, &ai, NULL, &b->m);
	vkBindBufferMemory(dev, b->b, b->m, 0);
	vkMapMemory(dev, b->m, 0, size, 0, &b->p);
	b->size = size;
}

static void free_buffer(struct buf *b)
{
	vkUnmapMemory(dev, b->m);
	vkDestroyBuffer(dev, b->b, NULL);
	vkFreeMemory(dev, b->m, NULL);
}

static int open_device(void)
{
	VkApplicationInfo app;
	VkInstanceCreateInfo ii;
	VkPhysicalDevice pds[8];
	uint32_t n = 8, i, nq = 16;
	VkQueueFamilyProperties qp[16];
	float prio = 1.0f;
	VkDeviceQueueCreateInfo qi;
	VkDeviceCreateInfo di;
	VkPhysicalDeviceFeatures feats, enable;
#ifdef VK_KHR_shader_fma
	VkExtensionProperties ext[512];
	uint32_t next = 512;
	VkPhysicalDeviceShaderFmaFeaturesKHR fma;
	VkPhysicalDeviceFeatures2 f2;
	const char *fma_name = VK_KHR_SHADER_FMA_EXTENSION_NAME;
#endif
	memset(&app, 0, sizeof app);
	app.sType = VK_STRUCTURE_TYPE_APPLICATION_INFO;
	app.apiVersion = VK_API_VERSION_1_2;
	memset(&ii, 0, sizeof ii);
	ii.sType = VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO;
	ii.pApplicationInfo = &app;
	if (vkCreateInstance(&ii, NULL, &inst) != VK_SUCCESS)
		return -1;
	if (vkEnumeratePhysicalDevices(inst, &n, pds) < 0 || n == 0)
		return -1;
	{
		/* the presenter's choice (gpupick.h): --vk-device, else the build's GPU, else the first discrete */
		VkGpuId ids[8];
		VkGpuWant want;
		VkPhysicalDeviceProperties pp;
		int why, bad, pick, has_want = vkgpu_build_want(&want);
		for (i = 0; i < n; i++)
			vkgpu_id_of(pds[i], &ids[i]);
		pick = vkgpu_choose(ids, n, vk_device, has_want ? &want : NULL, &why, &bad);
		if (pick < 0) {
			fprintf(stderr, "gpurun: the build's Vulkan device, %s, is none of this system's %u\n", want.name,
				(unsigned)n);
			return -1;
		}
		pd = pds[pick];
		vkGetPhysicalDeviceProperties(pd, &pp);
		fprintf(stderr, "gpurun: Vulkan device %d of %u, %s\n", pick, (unsigned)n, pp.deviceName);
		if (pp.apiVersion >= VK_API_VERSION_1_2) {
			VkPhysicalDeviceVulkan12Properties p12;
			VkPhysicalDeviceProperties2 p2;
			memset(&p12, 0, sizeof p12);
			p12.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_2_PROPERTIES;
			memset(&p2, 0, sizeof p2);
			p2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2;
			p2.pNext = &p12;
			vkGetPhysicalDeviceProperties2(pd, &p2);
			keeps_denorms = p12.shaderDenormPreserveFloat32 == VK_TRUE;
		}
	}
	vkGetPhysicalDeviceQueueFamilyProperties(pd, &nq, qp);
	for (family = 0; family < nq; family++)
		if (qp[family].queueFlags & VK_QUEUE_COMPUTE_BIT)
			break;
	if (family == nq)
		return -1;
	memset(&qi, 0, sizeof qi);
	qi.sType = VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO;
	qi.queueFamilyIndex = family;
	qi.queueCount = 1;
	qi.pQueuePriorities = &prio;
	memset(&di, 0, sizeof di);
	di.sType = VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO;
	di.queueCreateInfoCount = 1;
	di.pQueueCreateInfos = &qi;
	memset(&feats, 0, sizeof feats);
	memset(&enable, 0, sizeof enable);
	vkGetPhysicalDeviceFeatures(pd, &feats);
	if (feats.shaderInt64) {
		enable.shaderInt64 = VK_TRUE;
		di.pEnabledFeatures = &enable;
	}
#ifdef VK_KHR_shader_fma
	/* OpFmaKHR: enabled where the device has it */
	if (vkEnumerateDeviceExtensionProperties(pd, NULL, &next, ext) < 0)
		next = 0;
	for (i = 0; i < next; i++)
		if (!strcmp(ext[i].extensionName, fma_name))
			break;
	if (i < next) {
		memset(&fma, 0, sizeof fma);
		fma.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_SHADER_FMA_FEATURES_KHR;
		memset(&f2, 0, sizeof f2);
		f2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2;
		f2.pNext = &fma;
		vkGetPhysicalDeviceFeatures2(pd, &f2);
		if (fma.shaderFmaFloat32) {
			VkBool32 f64 = fma.shaderFmaFloat64;
			memset(&fma, 0, sizeof fma);
			fma.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_SHADER_FMA_FEATURES_KHR;
			fma.shaderFmaFloat32 = VK_TRUE;
			fma.shaderFmaFloat64 = f64;
			di.pNext = &fma;
			di.enabledExtensionCount = 1;
			di.ppEnabledExtensionNames = &fma_name;
			have_fma = 1;
		}
	}
#endif
	if (vkCreateDevice(pd, &di, NULL, &dev) != VK_SUCCESS)
		return -1;
	vkGetDeviceQueue(dev, family, 0, &queue);
	return 0;
}

/* a case's compute pipeline: the module, the three sets (0 textures, none here; 1 the two uniform banks and,
 * with a storage table, the table at binding 2; 2 the storage buffer) and one command buffer */
struct pipe {
	VkShaderModule mod;
	VkDescriptorSetLayout sl[3];
	VkPipelineLayout layout;
	VkPipeline pipe;
	VkDescriptorPool pool;
	VkDescriptorSet sets[3];
	VkCommandPool cpool;
	VkCommandBuffer cb;
};

/* P made for the module SPV on the banks B0, B1, the storage table BT (NULL: none) and the storage buffer BS
 * -> 0, or 2 when the device refuses it */
static int make_pipe(struct pipe *p, const uint32_t *spv, size_t nspv, const struct buf *b0, const struct buf *b1,
		     const struct buf *bt, const struct buf *bs)
{
	VkShaderModuleCreateInfo si;
	VkDescriptorSetLayoutBinding lb[3];
	VkDescriptorSetLayoutCreateInfo dl;
	VkPipelineLayoutCreateInfo pli;
	VkComputePipelineCreateInfo ci;
	VkDescriptorPoolSize ps[2];
	VkDescriptorPoolCreateInfo dpi;
	VkDescriptorSetAllocateInfo dai;
	VkDescriptorBufferInfo dbi[4];
	VkWriteDescriptorSet w[4];
	VkCommandPoolCreateInfo cpi;
	VkCommandBufferAllocateInfo cai;
	uint32_t i, nw = bt ? 4 : 3;

	memset(&si, 0, sizeof si);
	si.sType = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO;
	si.codeSize = nspv;
	si.pCode = spv;
	if (vkCreateShaderModule(dev, &si, NULL, &p->mod) != VK_SUCCESS)
		return 2;
	memset(lb, 0, sizeof lb);
	memset(&dl, 0, sizeof dl);
	dl.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
	vkCreateDescriptorSetLayout(dev, &dl, NULL, &p->sl[0]); /* set 0: textures, none here */
	for (i = 0; i < 2; i++) {
		lb[i].binding = i;
		lb[i].descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
		lb[i].descriptorCount = 1;
		lb[i].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
	}
	lb[2].binding = 2;
	lb[2].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
	lb[2].descriptorCount = 1;
	lb[2].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
	dl.bindingCount = bt ? 3 : 2;
	dl.pBindings = lb;
	vkCreateDescriptorSetLayout(dev, &dl, NULL, &p->sl[1]);
	lb[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
	dl.bindingCount = 1;
	vkCreateDescriptorSetLayout(dev, &dl, NULL, &p->sl[2]);
	memset(&pli, 0, sizeof pli);
	pli.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
	pli.setLayoutCount = 3;
	pli.pSetLayouts = p->sl;
	vkCreatePipelineLayout(dev, &pli, NULL, &p->layout);
	memset(&ci, 0, sizeof ci);
	ci.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
	ci.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
	ci.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
	ci.stage.module = p->mod;
	ci.stage.pName = "main";
	ci.layout = p->layout;
	if (vkCreateComputePipelines(dev, VK_NULL_HANDLE, 1, &ci, NULL, &p->pipe) != VK_SUCCESS)
		return 2;
	ps[0].type = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
	ps[0].descriptorCount = 2;
	ps[1].type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
	ps[1].descriptorCount = bt ? 2 : 1;
	memset(&dpi, 0, sizeof dpi);
	dpi.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
	dpi.maxSets = 3;
	dpi.poolSizeCount = 2;
	dpi.pPoolSizes = ps;
	vkCreateDescriptorPool(dev, &dpi, NULL, &p->pool);
	memset(&dai, 0, sizeof dai);
	dai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
	dai.descriptorPool = p->pool;
	dai.descriptorSetCount = 3;
	dai.pSetLayouts = p->sl;
	vkAllocateDescriptorSets(dev, &dai, p->sets);
	dbi[0].buffer = b0->b, dbi[0].offset = 0, dbi[0].range = b0->size;
	dbi[1].buffer = b1->b, dbi[1].offset = 0, dbi[1].range = b1->size;
	dbi[2].buffer = bs->b, dbi[2].offset = 0, dbi[2].range = bs->size;
	if (bt)
		dbi[3].buffer = bt->b, dbi[3].offset = 0, dbi[3].range = bt->size;
	memset(w, 0, sizeof w);
	for (i = 0; i < nw; i++) {
		/* 0 and 1 the banks (set 1), 2 the storage buffer (set 2), 3 the table (set 1 binding 2) */
		w[i].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
		w[i].dstSet = p->sets[i == 2 ? 2 : 1];
		w[i].dstBinding = i < 2 ? i : i == 2 ? 0 : 2;
		w[i].descriptorCount = 1;
		w[i].descriptorType = i < 2 ? VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER : VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
		w[i].pBufferInfo = &dbi[i];
	}
	vkUpdateDescriptorSets(dev, nw, w, 0, NULL);
	memset(&cpi, 0, sizeof cpi);
	cpi.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
	cpi.queueFamilyIndex = family;
	vkCreateCommandPool(dev, &cpi, NULL, &p->cpool);
	memset(&cai, 0, sizeof cai);
	cai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
	cai.commandPool = p->cpool;
	cai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
	cai.commandBufferCount = 1;
	vkAllocateCommandBuffers(dev, &cai, &p->cb);
	return 0;
}

static void free_pipe(struct pipe *p)
{
	uint32_t i;
	vkDestroyCommandPool(dev, p->cpool, NULL);
	vkDestroyDescriptorPool(dev, p->pool, NULL);
	vkDestroyPipeline(dev, p->pipe, NULL);
	vkDestroyPipelineLayout(dev, p->layout, NULL);
	for (i = 0; i < 3; i++)
		vkDestroyDescriptorSetLayout(dev, p->sl[i], NULL);
	vkDestroyShaderModule(dev, p->mod, NULL);
}

/* the pipeline bound with its sets 1 and 2 on CB */
static void bind_pipe(VkCommandBuffer cb, const struct pipe *p)
{
	vkCmdBindPipeline(cb, VK_PIPELINE_BIND_POINT_COMPUTE, p->pipe);
	vkCmdBindDescriptorSets(cb, VK_PIPELINE_BIND_POINT_COMPUTE, p->layout, 1, 2, &p->sets[1], 0, NULL);
}

/* does the module (N bytes) declare capability CAP (an OpCapability, opcode 17)? */
static int declares_capability(const uint32_t *spv, size_t n, uint32_t cap)
{
	size_t i = 5;
	while (i < n / 4) {
		uint32_t words = spv[i] >> 16, op = spv[i] & 0xFFFF;
		if (words == 0)
			return 0;
		if (op == 17 && words == 2 && i + 1 < n / 4 && spv[i + 1] == cap)
			return 1;
		if (op != 17 && op != 10 && op != 11) /* the capabilities come first, then OpExtension, OpExtInstImport */
			return 0;
		i += words;
	}
	return 0;
}

/* one case: -> 0 agreed, 1 differs, 2 could not run, 3 not run (no FMAKHR on the device) */
static int run_case(const char *dir, const char *name, uint32_t invocations, uint32_t mask, double abs_tol,
	double rel_tol)
{
	size_t nspv, nu0, nu1, nin, nwant;
	uint32_t *spv = slurp(dir, name, ".spv", &nspv);
	void *u0 = slurp(dir, name, ".u0", &nu0), *u1 = slurp(dir, name, ".u1", &nu1);
	void *in = slurp(dir, name, ".in", &nin);
	uint32_t *want = slurp(dir, name, ".want", &nwant);
	size_t nskip = 0, nst = 0, nsub = 0;
	uint32_t *skip = slurp_optional(dir, name, ".skip", &nskip);
	void *st = slurp_optional(dir, name, ".st", &nst);
	uint32_t *subn = keeps_denorms ? NULL : slurp_optional(dir, name, ".sub", &nsub);
	uint32_t skipped = 0, subs = 0;
	struct buf b0, b1, bs, bt;
	struct pipe p;
	VkCommandBuffer cb;
	VkCommandBufferBeginInfo bi;
	VkSubmitInfo sub;
	uint32_t g, k, c, bad = 0;
	const float *got;
	int rc = 0;

	if (!have_fma && declares_capability(spv, nspv, 6030)) /* FMAKHR */
		return 3;
	make_buffer(&b0, nu0, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT);
	make_buffer(&b1, nu1, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT);
	make_buffer(&bs, nin, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT);
	memcpy(b0.p, u0, nu0);
	memcpy(b1.p, u1, nu1);
	memcpy(bs.p, in, nin);
	if (st) {
		make_buffer(&bt, nst, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT);
		memcpy(bt.p, st, nst);
	}
	if (make_pipe(&p, spv, nspv, &b0, &b1, st ? &bt : NULL, &bs) != 0)
		return 2;
	cb = p.cb;
	memset(&bi, 0, sizeof bi);
	bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	vkBeginCommandBuffer(cb, &bi);
	bind_pipe(cb, &p);
	vkCmdDispatch(cb, (invocations + 63) / 64, 1, 1);
	vkEndCommandBuffer(cb);
	memset(&sub, 0, sizeof sub);
	sub.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
	sub.commandBufferCount = 1;
	sub.pCommandBuffers = &cb;
	vkQueueSubmit(queue, 1, &sub, VK_NULL_HANDLE);
	vkQueueWaitIdle(queue);

	if (!mask) {
		size_t nref = 0;
		void *ref = slurp(dir, name, ".st.want", &nref);
		if (!st || nref != nst || memcmp(bt.p, ref, nst) != 0) {
			fprintf(stderr, "%s: storage table differs after dispatch\n", name);
			bad++;
		}
		free(ref);
	}
	if (dump_ext) {
		char path[1024];
		FILE *df;
		snprintf(path, sizeof path, "%s/%s.%s", dir, name, dump_ext);
		df = fopen(path, "wb");
		if (!df || fwrite(bs.p, 1, nin, df) != nin || fclose(df) != 0) {
			fprintf(stderr, "gpurun: cannot write %s\n", path);
			exit(2);
		}
	}
	got = (const float *)bs.p;
	for (g = 0; g < invocations && bad < 4; g++)
		for (k = 0; k < 32; k++) {
			if (!(mask & (1u << k)))
				continue;
			for (c = 0; c < 4; c++) {
				uint32_t at = (g * 64 + 32 + k) * 4 + c;
				float a = got[at], b;
				if (skip && (size_t)(g * 64 + 32 + k) < nskip / 4 && (skip[g * 64 + 32 + k] >> c & 1u)) {
					skipped++;
					continue;
				}
				if (subn && (size_t)(g * 64 + 32 + k) < nsub / 4 && (subn[g * 64 + 32 + k] >> c & 1u)) {
					subs++;
					continue;
				}
				memcpy(&b, &want[at], 4);
				if (abs_tol < 0) {
					/* bit for bit: the words are integers */
					uint32_t wa, wb;
					memcpy(&wa, &got[at], 4);
					memcpy(&wb, &want[at], 4);
					if (wa != wb && bad++ < 4)
						printf("%s: invocation %u word %u: got %08x, the interpreter %08x\n", name, g,
						       (32 + k) * 4 + c, wa, wb);
					continue;
				}
				/* a non-finite or huge reference is where IEEE arithmetic and the
				   device's (0 * inf, NaN handling, the float environment's
				   freedoms) may part: not compared */
				int ok = !isfinite(b) || fabs((double)b) > 1e30 ||
					 (isfinite(a) && fabs((double)a - (double)b) <= abs_tol + rel_tol * fabs((double)b));
				if (!ok && bad++ < 4)
					printf("%s: invocation %u slot %u.%c: got %.9g, the interpreter %.9g\n", name, g, 32 + k,
					       "xyzw"[c], (double)a, (double)b);
			}
		}
	if (bad)
		rc = 1;
	else
		printf("%s: %u invocations agree%s", name, invocations, skipped || subs ? "" : "\n");
	if (!bad && skipped)
		printf(", %u lanes not compared (a NaN or an infinity on the interpreter's path)%s", skipped,
		       subs ? "" : "\n");
	if (!bad && subs)
		printf(", %u lanes not compared (an f32 subnormal on the reference's path; the device's "
		       "shaderDenormPreserveFloat32 is false)\n", subs);
	free_pipe(&p);
	free_buffer(&b0);
	free_buffer(&b1);
	free_buffer(&bs);
	if (st)
		free_buffer(&bt);
	free(spv), free(u0), free(u1), free(in), free(want), free(skip), free(st), free(subn);
	return rc;
}

static uint64_t now_ns(void)
{
	struct timespec t;
	clock_gettime(CLOCK_MONOTONIC, &t);
	return (uint64_t)t.tv_sec * 1000000000u + (uint64_t)t.tv_nsec;
}

/* COUNT invocations' words from FILE's block of N bytes, repeated: a new buffer; NULL (said) when COUNT is no
 * multiple of the block's invocations */
static uint32_t *tile(const char *name, const uint32_t *block, size_t n, uint32_t count)
{
	size_t per = n / 1024, i; /* 256 words an invocation */
	uint32_t *out;
	if (per == 0 || n % 1024 != 0 || count % per != 0) {
		printf("%s: %zu bytes hold no whole block of invocations that %u invocations repeat\n", name, n, count);
		return NULL;
	}
	out = malloc((size_t)count * 1024);
	if (!out) {
		fprintf(stderr, "gpurun: no memory for %u invocations\n", count);
		exit(2);
	}
	for (i = 0; i < count / per; i++)
		memcpy((char *)out + i * n, block, n);
	return out;
}

/* a barrier from the stages and accesses SRC to DST on every buffer */
static void barrier(VkCommandBuffer cb, VkPipelineStageFlags src_stage, VkAccessFlags src, VkPipelineStageFlags dst_stage,
		    VkAccessFlags dst)
{
	VkMemoryBarrier mb;
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	mb.srcAccessMask = src;
	mb.dstAccessMask = dst;
	vkCmdPipelineBarrier(cb, src_stage, dst_stage, 0, 1, &mb, 0, NULL, 0, NULL);
}

/* COUNT bytes copied from FROM to TO, waited for */
static void copy_now(VkCommandBuffer cb, const struct buf *from, const struct buf *to, VkDeviceSize count)
{
	VkCommandBufferBeginInfo bi;
	VkSubmitInfo sub;
	VkBufferCopy region;
	memset(&bi, 0, sizeof bi);
	bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	bi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
	vkBeginCommandBuffer(cb, &bi);
	barrier(cb, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT,
		VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_TRANSFER_WRITE_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
		VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT);
	region.srcOffset = 0;
	region.dstOffset = 0;
	region.size = count;
	vkCmdCopyBuffer(cb, from->b, to->b, 1, &region);
	vkEndCommandBuffer(cb);
	memset(&sub, 0, sizeof sub);
	sub.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
	sub.commandBufferCount = 1;
	sub.pCommandBuffers = &cb;
	vkQueueSubmit(queue, 1, &sub, VK_NULL_HANDLE);
	vkQueueWaitIdle(queue);
}

/* one case timed (the header's --bench): 0 when the last round agrees, 1 when it differs, 2 when it cannot run,
 * 3 when it is not run (no FMAKHR on the device) */
static int bench_case(const char *dir, const char *name, uint32_t invocations, double abs_tol, uint32_t rounds)
{
	size_t nspv, nu0, nu1, nin, nwant;
	uint32_t *spv = slurp(dir, name, ".spv", &nspv);
	void *u0 = slurp(dir, name, ".u0", &nu0), *u1 = slurp(dir, name, ".u1", &nu1);
	uint32_t *in_block = slurp(dir, name, ".in", &nin), *want_block = slurp(dir, name, ".want", &nwant);
	uint32_t *in, *want, r, i, bad = 0;
	VkDeviceSize bytes = (VkDeviceSize)invocations * 1024;
	VkPhysicalDeviceProperties pp;
	VkQueueFamilyProperties qp[16];
	uint32_t nq = 16;
	struct buf b0, b1, bs, stage;
	struct pipe p;
	VkCommandBuffer timed, copy;
	VkCommandBufferAllocateInfo cai;
	VkCommandBufferBeginInfo bi;
	VkQueryPoolCreateInfo qi;
	VkQueryPool qpool;
	VkFenceCreateInfo fi;
	VkFence fence;
	VkSubmitInfo sub;
	if (abs_tol >= 0) {
		printf("%s: ABS %g: --bench compares integer cases bit for bit only (ABS -1)\n", name, abs_tol);
		return 2;
	}
	if (!have_fma && declares_capability(spv, nspv, 6030)) /* FMAKHR */
		return 3;
	vkGetPhysicalDeviceProperties(pd, &pp);
	vkGetPhysicalDeviceQueueFamilyProperties(pd, &nq, qp);
	if (qp[family].timestampValidBits == 0 || pp.limits.timestampPeriod <= 0) {
		printf("%s: the queue family %u has no timestamps (%u valid bits, period %g ns)\n", name, family,
		       qp[family].timestampValidBits, (double)pp.limits.timestampPeriod);
		return 2;
	}
	if (nwant != nin || !(in = tile(name, in_block, nin, invocations)) || !(want = tile(name, want_block, nwant, invocations)))
		return 2;
	make_buffer(&b0, nu0, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT);
	make_buffer(&b1, nu1, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT);
	memcpy(b0.p, u0, nu0);
	memcpy(b1.p, u1, nu1);
	make_buffer_in(&bs, bytes,
		       VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
		       VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
	make_buffer(&stage, bytes, VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT);
	memcpy(stage.p, in, bytes);
	if (make_pipe(&p, spv, nspv, &b0, &b1, NULL, &bs) != 0)
		return 2;
	timed = p.cb;
	memset(&cai, 0, sizeof cai);
	cai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
	cai.commandPool = p.cpool;
	cai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
	cai.commandBufferCount = 1;
	vkAllocateCommandBuffers(dev, &cai, &copy);
	memset(&qi, 0, sizeof qi);
	qi.sType = VK_STRUCTURE_TYPE_QUERY_POOL_CREATE_INFO;
	qi.queryType = VK_QUERY_TYPE_TIMESTAMP;
	qi.queryCount = 2;
	vkCreateQueryPool(dev, &qi, NULL, &qpool);
	memset(&fi, 0, sizeof fi);
	fi.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
	vkCreateFence(dev, &fi, NULL, &fence);
	/* the timed buffer: the stage's copy made visible, a timestamp, the dispatch, a timestamp when it is done */
	memset(&bi, 0, sizeof bi);
	bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	vkBeginCommandBuffer(timed, &bi);
	vkCmdResetQueryPool(timed, qpool, 0, 2);
	barrier(timed, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_WRITE_BIT, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
		VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT);
	bind_pipe(timed, &p);
	vkCmdWriteTimestamp(timed, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, qpool, 0);
	vkCmdDispatch(timed, (invocations + 63) / 64, 1, 1);
	vkCmdWriteTimestamp(timed, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, qpool, 1);
	vkEndCommandBuffer(timed);
	memset(&sub, 0, sizeof sub);
	sub.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
	sub.commandBufferCount = 1;
	sub.pCommandBuffers = &timed;
	for (r = 0; r <= rounds; r++) {
		uint64_t t0, t1, ts[2];
		copy_now(copy, &stage, &bs, bytes);
		t0 = now_ns();
		if (vkQueueSubmit(queue, 1, &sub, fence) != VK_SUCCESS ||
		    vkWaitForFences(dev, 1, &fence, VK_TRUE, 10000000000ull) != VK_SUCCESS) {
			printf("%s: round %u's dispatch did not end in 10 s\n", name, r);
			return 2;
		}
		t1 = now_ns();
		vkResetFences(dev, 1, &fence);
		if (vkGetQueryPoolResults(dev, qpool, 0, 2, sizeof ts, ts, sizeof ts[0],
					  VK_QUERY_RESULT_64_BIT | VK_QUERY_RESULT_WAIT_BIT) != VK_SUCCESS) {
			printf("%s: round %u's timestamps are not there\n", name, r);
			return 2;
		}
		/* round 0 warms the caches and the pipeline; it is not printed */
		if (r > 0)
			printf("%s vk %u %llu %llu\n", name, r,
			       (unsigned long long)((double)(ts[1] - ts[0]) * (double)pp.limits.timestampPeriod),
			       (unsigned long long)(t1 - t0));
	}
	copy_now(copy, &bs, &stage, bytes);
	for (i = 0; i < invocations; i++) {
		uint32_t w;
		for (w = 128; w < 256; w++)
			if (((const uint32_t *)stage.p)[i * 256 + w] != want[i * 256 + w] && bad++ < 8)
				printf("%s: invocation %u word %u: got %08x, the interpreter %08x\n", name, i, w,
				       ((const uint32_t *)stage.p)[i * 256 + w], want[i * 256 + w]);
	}
	vkDestroyFence(dev, fence, NULL);
	vkDestroyQueryPool(dev, qpool, NULL);
	free_pipe(&p);
	free_buffer(&b0);
	free_buffer(&b1);
	free_buffer(&stage);
	vkDestroyBuffer(dev, bs.b, NULL);
	vkFreeMemory(dev, bs.m, NULL);
	free(spv), free(u0), free(u1), free(in_block), free(want_block), free(in), free(want);
	if (bad) {
		printf("%s: the timed run's results differ from the interpreter's in %u words\n", name, bad);
		return 1;
	}
	return 0;
}

/* flat-buffer cover-search differential check (rounds == 0) and device-local timed benchmark (rounds > 0) */
static int cover_case(const char *dir, const char *name, uint32_t n_cand, uint32_t rounds)
{
	size_t nspv, nu0, nu1, nin, nwant;
	uint32_t *spv = slurp(dir, name, ".spv", &nspv);
	void *u0 = slurp(dir, name, ".u0", &nu0), *u1 = slurp(dir, name, ".u1", &nu1);
	uint8_t *in = slurp(dir, name, ".in", &nin), *want = slurp(dir, name, ".want", &nwant);
	struct buf b0, b1, bs, stage;
	struct pipe p;
	VkCommandBufferBeginInfo bi;
	VkSubmitInfo sub;
	uint32_t groups = n_cand ? (n_cand + 63) / 64 : 1, bad = 0, i;
	const uint8_t *got = NULL;
	int rc = 0;

	if (nwant != nin || nin % 4 != 0) {
		printf("%s: cover buffer mismatch (in=%zu want=%zu)\n", name, nin, nwant);
		free(spv), free(u0), free(u1), free(in), free(want);
		return 2;
	}
	make_buffer(&b0, nu0, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT);
	make_buffer(&b1, nu1, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT);
	memcpy(b0.p, u0, nu0);
	memcpy(b1.p, u1, nu1);
	if (rounds == 0) {
		make_buffer(&bs, nin, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT);
		memcpy(bs.p, in, nin);
		if (make_pipe(&p, spv, nspv, &b0, &b1, NULL, &bs) != 0) {
			free_buffer(&b0), free_buffer(&b1), free_buffer(&bs);
			free(spv), free(u0), free(u1), free(in), free(want);
			return 2;
		}
		memset(&bi, 0, sizeof bi);
		bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
		vkBeginCommandBuffer(p.cb, &bi);
		bind_pipe(p.cb, &p);
		vkCmdDispatch(p.cb, groups, 1, 1);
		vkEndCommandBuffer(p.cb);
		memset(&sub, 0, sizeof sub);
		sub.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
		sub.commandBufferCount = 1;
		sub.pCommandBuffers = &p.cb;
		vkQueueSubmit(queue, 1, &sub, VK_NULL_HANDLE);
		vkQueueWaitIdle(queue);
		got = (const uint8_t *)bs.p;
	} else {
		VkPhysicalDeviceProperties pp;
		VkQueueFamilyProperties qp[16];
		uint32_t nq = 16, r;
		VkCommandBuffer timed, copy;
		VkCommandBufferAllocateInfo cai;
		VkQueryPoolCreateInfo qi;
		VkQueryPool qpool;
		VkFenceCreateInfo fi;
		VkFence fence;
		vkGetPhysicalDeviceProperties(pd, &pp);
		vkGetPhysicalDeviceQueueFamilyProperties(pd, &nq, qp);
		if (qp[family].timestampValidBits == 0 || pp.limits.timestampPeriod <= 0) {
			printf("%s: the queue family %u has no timestamps\n", name, family);
			free_buffer(&b0), free_buffer(&b1);
			free(spv), free(u0), free(u1), free(in), free(want);
			return 2;
		}
		make_buffer_in(&bs, nin,
			       VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_SRC_BIT |
			       VK_BUFFER_USAGE_TRANSFER_DST_BIT,
			       VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
		make_buffer(&stage, nin, VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT);
		memcpy(stage.p, in, nin);
		if (make_pipe(&p, spv, nspv, &b0, &b1, NULL, &bs) != 0)
			return 2;
		timed = p.cb;
		memset(&cai, 0, sizeof cai);
		cai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
		cai.commandPool = p.cpool;
		cai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
		cai.commandBufferCount = 1;
		vkAllocateCommandBuffers(dev, &cai, &copy);
		memset(&qi, 0, sizeof qi);
		qi.sType = VK_STRUCTURE_TYPE_QUERY_POOL_CREATE_INFO;
		qi.queryType = VK_QUERY_TYPE_TIMESTAMP;
		qi.queryCount = 2;
		vkCreateQueryPool(dev, &qi, NULL, &qpool);
		memset(&fi, 0, sizeof fi);
		fi.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
		vkCreateFence(dev, &fi, NULL, &fence);
		memset(&bi, 0, sizeof bi);
		bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
		vkBeginCommandBuffer(timed, &bi);
		vkCmdResetQueryPool(timed, qpool, 0, 2);
		barrier(timed, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_WRITE_BIT,
			VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT);
		bind_pipe(timed, &p);
		vkCmdWriteTimestamp(timed, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, qpool, 0);
		vkCmdDispatch(timed, groups, 1, 1);
		vkCmdWriteTimestamp(timed, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, qpool, 1);
		vkEndCommandBuffer(timed);
		memset(&sub, 0, sizeof sub);
		sub.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
		sub.commandBufferCount = 1;
		sub.pCommandBuffers = &timed;
		for (r = 0; r <= rounds; r++) {
			uint64_t t0, t1, ts[2];
			copy_now(copy, &stage, &bs, nin);
			t0 = now_ns();
			if (vkQueueSubmit(queue, 1, &sub, fence) != VK_SUCCESS ||
			    vkWaitForFences(dev, 1, &fence, VK_TRUE, 10000000000ull) != VK_SUCCESS) {
				printf("%s: round %u's dispatch did not end in 10 s\n", name, r);
				return 2;
			}
			t1 = now_ns();
			vkResetFences(dev, 1, &fence);
			if (vkGetQueryPoolResults(dev, qpool, 0, 2, sizeof ts, ts, sizeof ts[0],
						  VK_QUERY_RESULT_64_BIT | VK_QUERY_RESULT_WAIT_BIT) != VK_SUCCESS) {
				printf("%s: round %u's timestamps are not there\n", name, r);
				return 2;
			}
			if (r > 0)
				printf("%s vk %u %llu %llu\n", name, r,
				       (unsigned long long)((double)(ts[1] - ts[0]) * (double)pp.limits.timestampPeriod),
				       (unsigned long long)(t1 - t0));
		}
		copy_now(copy, &bs, &stage, nin);
		got = (const uint8_t *)stage.p;
		for (i = 0; i < (uint32_t)(nin / 4); i++) {
			uint32_t wa, wb;
			memcpy(&wa, got + (size_t)i * 4, 4);
			memcpy(&wb, want + (size_t)i * 4, 4);
			if (wa != wb && bad++ < 8)
				printf("%s: word %u: got %08x, want %08x\n", name, i, wa, wb);
		}
		vkDestroyFence(dev, fence, NULL);
		vkDestroyQueryPool(dev, qpool, NULL);
		free_pipe(&p);
		free_buffer(&b0), free_buffer(&b1), free_buffer(&stage);
		vkDestroyBuffer(dev, bs.b, NULL);
		vkFreeMemory(dev, bs.m, NULL);
		free(spv), free(u0), free(u1), free(in), free(want);
		if (bad) {
			printf("%s: timed run differs in %u words\n", name, bad);
			return 1;
		}
		return 0;
	}
	for (i = 0; i < (uint32_t)(nin / 4); i++) {
		uint32_t wa, wb;
		memcpy(&wa, got + (size_t)i * 4, 4);
		memcpy(&wb, want + (size_t)i * 4, 4);
		if (wa != wb && bad++ < 8)
			printf("%s: word %u: got %08x, want %08x\n", name, i, wa, wb);
	}
	if (bad)
		rc = 1;
	else
		printf("%s: %u candidates agree\n", name, n_cand);
	free_pipe(&p);
	free_buffer(&b0), free_buffer(&b1), free_buffer(&bs);
	free(spv), free(u0), free(u1), free(in), free(want);
	return rc;
}

int main(int argc, char **argv)
{
	char path[1024], name[256];
	const char *dir;
	/* --vk-device N first: the device by index, as the presenter's option (gpupick.h) */
	if (argc > 2 && strcmp(argv[1], "--vk-device") == 0) {
		vk_device = argv[2];
		argv[2] = argv[0];
		argv += 2;
		argc -= 2;
	}
	FILE *f;
	unsigned inv, mask;
	double a, r;
	int fails = 0, cases = 0, bench = argc > 1 && strcmp(argv[1], "--bench") == 0;
	int cover = argc > 1 && strcmp(argv[1], "--cover") == 0;
	int cover_bench = argc > 1 && strcmp(argv[1], "--cover-bench") == 0;
	uint32_t rounds = 0;
	if (bench || cover_bench) {
		char *end = NULL;
		if (argc != 4 || (rounds = (uint32_t)strtoul(argv[3], &end, 10)) == 0 || *end) {
			fprintf(stderr, "usage: gpurun %s DIR ROUNDS (ROUNDS from 1; '%s' given)\n", argv[1],
				argc > 3 ? argv[3] : "");
			return 2;
		}
		dir = argv[2];
	} else if (cover) {
		if (argc != 3) {
			fprintf(stderr, "usage: gpurun --cover DIR\n");
			return 2;
		}
		dir = argv[2];
	} else {
		if (argc != 2 && argc != 3) {
			fprintf(stderr, "usage: gpurun DIR [EXT] | --bench DIR ROUNDS | --cover DIR | --cover-bench DIR ROUNDS\n");
			return 2;
		}
		dump_ext = argc == 3 ? argv[2] : NULL;
		dir = argv[1];
	}
	if (open_device()) {
		printf("SKIP: no Vulkan device\n");
		return 77;
	}
	snprintf(path, sizeof path, "%s/cases", dir);
	f = fopen(path, "r");
	if (!f) {
		fprintf(stderr, "gpurun: no %s\n", path);
		return 2;
	}
	if (cover || cover_bench) {
		while (fscanf(f, "%255s %u", name, &inv) == 2) {
			int rc = cover_case(dir, name, inv, rounds);
			cases++;
			if (rc)
				fails++;
			if (rc == 2)
				printf("%s: could not run\n", name);
		}
	} else {
		while (fscanf(f, "%255s %u %x %lf %lf", name, &inv, &mask, &a, &r) == 5) {
			int rc = bench ? bench_case(dir, name, inv, a, rounds) : run_case(dir, name, inv, mask, a, r);
			if (rc == 3) {
				printf("%s: not run, the device has no shaderFmaFloat32\n", name);
				continue;
			}
			cases++;
			if (rc)
				fails++;
			if (rc == 2)
				printf("%s: could not run\n", name);
		}
	}
	fclose(f);
	printf("%d cases, %d differ\n", cases, fails);
	vkDestroyDevice(dev, NULL);
	vkDestroyInstance(inst, NULL);
	return fails ? 1 : 0;
}
