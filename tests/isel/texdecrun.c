/* SPDX-License-Identifier: GPL-3.0-or-later */
/* texdecrun: execute texdecg -> grvspv compute SPIR-V decoders on a Vulkan
 * device (lavapipe or hardware GPU) and verify decoded texels against the
 * lib/texfmt reference with exact bit diffs, max abs diff, PSNR, SSIM, and
 * CIE76 delta-E metrics.
 *
 * Usage: texdecrun DIR
 * Reads DIR/cases lines: NAME W H PIXEL_KIND OUT_BPP OUT_OFF GROUPS
 * and files: DIR/NAME.spv, DIR/NAME.u0, DIR/NAME.buf, DIR/NAME.want.
 * Exits 0 if all cases pass bit-for-bit, 1 on any diff, 77 without a device. */
#define _POSIX_C_SOURCE 200809L
#include <vulkan/vulkan.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#if defined(__has_include)
#if __has_include("vkgpu.h")
#include "vkgpu.h"
#endif
#endif
#include "../../tools/ctil/resolute/vulkan/gpupick.h"

static VkInstance inst;
static VkPhysicalDevice pd;
static VkDevice dev;
static VkQueue queue;
static uint32_t family;

static void *slurp(const char *dir, const char *name, const char *ext, size_t *n)
{
	char path[1024];
	FILE *f;
	void *p;
	long len;
	snprintf(path, sizeof path, "%s/%s%s", dir, name, ext);
	f = fopen(path, "rb");
	if (!f) {
		fprintf(stderr, "texdecrun: cannot open %s\n", path);
		exit(2);
	}
	fseek(f, 0, SEEK_END);
	len = ftell(f);
	fseek(f, 0, SEEK_SET);
	p = malloc((size_t)len + 16);
	if (!p || (len > 0 && fread(p, 1, (size_t)len, f) != (size_t)len)) {
		fprintf(stderr, "texdecrun: cannot read %s\n", path);
		exit(2);
	}
	fclose(f);
	*n = (size_t)len;
	return p;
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

static void buf_make(struct buf *o, VkDeviceSize size, VkBufferUsageFlags usage)
{
	VkBufferCreateInfo bci;
	VkMemoryRequirements mr;
	VkMemoryAllocateInfo mai;
	int32_t mt;
	memset(&bci, 0, sizeof bci);
	bci.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	bci.size = size;
	bci.usage = usage;
	bci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
	if (vkCreateBuffer(dev, &bci, NULL, &o->b) != VK_SUCCESS)
		exit(2);
	vkGetBufferMemoryRequirements(dev, o->b, &mr);
	mt = memory_type(mr.memoryTypeBits, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
	if (mt < 0)
		exit(2);
	memset(&mai, 0, sizeof mai);
	mai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
	mai.allocationSize = mr.size;
	mai.memoryTypeIndex = (uint32_t)mt;
	if (vkAllocateMemory(dev, &mai, NULL, &o->m) != VK_SUCCESS)
		exit(2);
	if (vkBindBufferMemory(dev, o->b, o->m, 0) != VK_SUCCESS)
		exit(2);
	if (vkMapMemory(dev, o->m, 0, size, 0, &o->p) != VK_SUCCESS)
		exit(2);
	o->size = size;
}

static void buf_free(struct buf *o)
{
	vkUnmapMemory(dev, o->m);
	vkDestroyBuffer(dev, o->b, NULL);
	vkFreeMemory(dev, o->m, NULL);
}

static int vk_open(void)
{
	VkApplicationInfo app;
	VkInstanceCreateInfo ici;
	VkPhysicalDevice devs[16];
	uint32_t nd = 16, nf = 0, i;
	VkQueueFamilyProperties qf[32];
	VkDeviceQueueCreateInfo qci;
	VkDeviceCreateInfo dci;
	float prio = 1.0f;
	VkPhysicalDeviceProperties props;

	memset(&app, 0, sizeof app);
	app.sType = VK_STRUCTURE_TYPE_APPLICATION_INFO;
	app.apiVersion = VK_API_VERSION_1_3;
	memset(&ici, 0, sizeof ici);
	ici.sType = VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO;
	ici.pApplicationInfo = &app;
	if (vkCreateInstance(&ici, NULL, &inst) != VK_SUCCESS)
		return 0;
	if (vkEnumeratePhysicalDevices(inst, &nd, devs) != VK_SUCCESS || nd == 0) {
		vkDestroyInstance(inst, NULL);
		return 0;
	}
#ifdef XSPE_VK_GPU_VENDOR
	{
		int pick = xspe_vk_pick(devs, nd, NULL, XSPE_VK_GPU_VENDOR, XSPE_VK_GPU_DEVICE, XSPE_VK_GPU_NAME);
		pd = devs[pick >= 0 ? pick : 0];
	}
#else
	pd = devs[0];
#endif
	vkGetPhysicalDeviceProperties(pd, &props);
	printf("device: %s\n", props.deviceName);
	vkGetPhysicalDeviceQueueFamilyProperties(pd, &nf, NULL);
	if (nf > 32)
		nf = 32;
	vkGetPhysicalDeviceQueueFamilyProperties(pd, &nf, qf);
	family = UINT32_MAX;
	for (i = 0; i < nf; i++)
		if (qf[i].queueFlags & VK_QUEUE_COMPUTE_BIT) {
			family = i;
			break;
		}
	if (family == UINT32_MAX) {
		vkDestroyInstance(inst, NULL);
		return 0;
	}
	memset(&qci, 0, sizeof qci);
	qci.sType = VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO;
	qci.queueFamilyIndex = family;
	qci.queueCount = 1;
	qci.pQueuePriorities = &prio;
	memset(&dci, 0, sizeof dci);
	dci.sType = VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO;
	dci.queueCreateInfoCount = 1;
	dci.pQueueCreateInfos = &qci;
	if (vkCreateDevice(pd, &dci, NULL, &dev) != VK_SUCCESS) {
		vkDestroyInstance(inst, NULL);
		return 0;
	}
	vkGetDeviceQueue(dev, family, 0, &queue);
	return 1;
}

static float f16_to_f32(uint16_t h)
{
	uint32_t s = (uint32_t)(h >> 15) << 31;
	uint32_t e = (h >> 10) & 31u;
	uint32_t m = h & 1023u;
	uint32_t u;
	float f;
	if (e == 0) {
		if (m == 0)
			u = s;
		else {
			e = 127 - 14;
			while ((m & 1024u) == 0) {
				m <<= 1;
				e--;
			}
			m &= 1023u;
			u = s | (e << 23) | (m << 13);
		}
	} else if (e == 31) {
		u = s | (255u << 23) | (m << 13);
	} else {
		u = s | ((e + (127 - 15)) << 23) | (m << 13);
	}
	memcpy(&f, &u, sizeof f);
	return f;
}

static void decode_pixel(const uint8_t *p, const char *kind, double rgba[4], int *nch, int *is_srgb, double *peak)
{
	if (strcmp(kind, "rgba8") == 0 || strcmp(kind, "rgba8_srgb") == 0) {
		rgba[0] = p[0] / 255.0;
		rgba[1] = p[1] / 255.0;
		rgba[2] = p[2] / 255.0;
		rgba[3] = p[3] / 255.0;
		*nch = 4;
		*is_srgb = strcmp(kind, "rgba8_srgb") == 0;
		*peak = 1.0;
	} else if (strcmp(kind, "r16u") == 0) {
		uint16_t v = (uint16_t)(p[0] | (p[1] << 8));
		rgba[0] = rgba[1] = rgba[2] = v / 65535.0;
		rgba[3] = 1.0;
		*nch = 1;
		*is_srgb = 0;
		*peak = 1.0;
	} else if (strcmp(kind, "r16s") == 0) {
		int16_t v = (int16_t)(uint16_t)(p[0] | (p[1] << 8));
		double d = v / 32767.0;
		if (d < -1.0)
			d = -1.0;
		rgba[0] = rgba[1] = rgba[2] = 0.5 * (d + 1.0);
		rgba[3] = 1.0;
		*nch = 1;
		*is_srgb = 0;
		*peak = 2.0;
	} else if (strcmp(kind, "rg16u") == 0) {
		uint16_t r = (uint16_t)(p[0] | (p[1] << 8));
		uint16_t g = (uint16_t)(p[2] | (p[3] << 8));
		rgba[0] = r / 65535.0;
		rgba[1] = g / 65535.0;
		rgba[2] = 0.0;
		rgba[3] = 1.0;
		*nch = 2;
		*is_srgb = 0;
		*peak = 1.0;
	} else if (strcmp(kind, "rg16s") == 0) {
		int16_t r = (int16_t)(uint16_t)(p[0] | (p[1] << 8));
		int16_t g = (int16_t)(uint16_t)(p[2] | (p[3] << 8));
		double dr = r / 32767.0, dg = g / 32767.0;
		if (dr < -1.0) dr = -1.0;
		if (dg < -1.0) dg = -1.0;
		rgba[0] = 0.5 * (dr + 1.0);
		rgba[1] = 0.5 * (dg + 1.0);
		rgba[2] = 0.0;
		rgba[3] = 1.0;
		*nch = 2;
		*is_srgb = 0;
		*peak = 2.0;
	} else if (strcmp(kind, "r32f") == 0) {
		float f;
		memcpy(&f, p, 4);
		rgba[0] = rgba[1] = rgba[2] = (double)f;
		rgba[3] = 1.0;
		*nch = 1;
		*is_srgb = 0;
		*peak = 1.0;
	} else if (strcmp(kind, "rg32f") == 0) {
		float f0, f1;
		memcpy(&f0, p, 4);
		memcpy(&f1, p + 4, 4);
		rgba[0] = (double)f0;
		rgba[1] = (double)f1;
		rgba[2] = 0.0;
		rgba[3] = 1.0;
		*nch = 2;
		*is_srgb = 0;
		*peak = 1.0;
	} else {
		/* rgba16f */
		uint16_t h0 = (uint16_t)(p[0] | (p[1] << 8));
		uint16_t h1 = (uint16_t)(p[2] | (p[3] << 8));
		uint16_t h2 = (uint16_t)(p[4] | (p[5] << 8));
		uint16_t h3 = (uint16_t)(p[6] | (p[7] << 8));
		rgba[0] = (double)f16_to_f32(h0);
		rgba[1] = (double)f16_to_f32(h1);
		rgba[2] = (double)f16_to_f32(h2);
		rgba[3] = (double)f16_to_f32(h3);
		*nch = 4;
		*is_srgb = 0;
		*peak = 1.0;
	}
}

static double srgb_to_lin(double c)
{
	if (c <= 0.0) return 0.0;
	if (c >= 1.0) return 1.0;
	return c <= 0.04045 ? c / 12.92 : pow((c + 0.055) / 1.055, 2.4);
}

static double lab_f(double t)
{
	return t > 0.008856451679 ? cbrt(t) : (7.787037037 * t + 16.0 / 116.0);
}

static void rgb_to_lab(double r, double g, double b, int is_srgb, double lab[3])
{
	double lr = is_srgb ? srgb_to_lin(r) : (r < 0.0 ? 0.0 : (r > 1.0 ? 1.0 : r));
	double lg = is_srgb ? srgb_to_lin(g) : (g < 0.0 ? 0.0 : (g > 1.0 ? 1.0 : g));
	double lb = is_srgb ? srgb_to_lin(b) : (b < 0.0 ? 0.0 : (b > 1.0 ? 1.0 : b));
	double X = (0.4124564 * lr + 0.3575761 * lg + 0.1804375 * lb) / 0.95047;
	double Y = (0.2126729 * lr + 0.7151522 * lg + 0.0721750 * lb) / 1.00000;
	double Z = (0.0193339 * lr + 0.1191920 * lg + 0.9503041 * lb) / 1.08883;
	double fx = lab_f(X), fy = lab_f(Y), fz = lab_f(Z);
	lab[0] = 116.0 * fy - 16.0;
	lab[1] = 500.0 * (fx - fy);
	lab[2] = 200.0 * (fy - fz);
}

static int run_case(const char *dir, const char *name, uint32_t w, uint32_t h,
                    const char *pkind, uint32_t out_bpp, uint32_t out_off, uint32_t groups)
{
	size_t spv_n, u0_n, buf_n, want_n;
	void *spv = slurp(dir, name, ".spv", &spv_n);
	void *u0 = slurp(dir, name, ".u0", &u0_n);
	void *buf_in = slurp(dir, name, ".buf", &buf_n);
	uint8_t *want = (uint8_t *)slurp(dir, name, ".want", &want_n);
	struct buf bu0, bss;
	VkShaderModuleCreateInfo smci;
	VkShaderModule mod = VK_NULL_HANDLE;
	VkDescriptorSetLayout sl[3];
	VkDescriptorSetLayoutBinding lb[3];
	VkDescriptorSetLayoutCreateInfo dl;
	VkPipelineLayoutCreateInfo pli;
	VkPipelineLayout layout = VK_NULL_HANDLE;
	VkComputePipelineCreateInfo cpci;
	VkPipeline pipe = VK_NULL_HANDLE;
	VkDescriptorPoolSize ps[2];
	VkDescriptorPoolCreateInfo dpi;
	VkDescriptorPool pool = VK_NULL_HANDLE;
	VkDescriptorSetAllocateInfo dsai;
	VkDescriptorSet sets[3];
	VkDescriptorBufferInfo dbi[3];
	VkWriteDescriptorSet wd[3];
	VkCommandPoolCreateInfo cp;
	VkCommandPool cpool = VK_NULL_HANDLE;
	VkCommandBufferAllocateInfo cbai;
	VkCommandBuffer cb = VK_NULL_HANDLE;
	VkCommandBufferBeginInfo cbbi;
	VkSubmitInfo si;
	VkFenceCreateInfo fci;
	VkFence fence = VK_NULL_HANDLE;
	uint32_t i, texels = w * h, differ = 0;
	uint8_t *got;
	double max_abs = 0.0, sse = 0.0, peak = 1.0;
	double mu_x = 0.0, mu_y = 0.0, var_x = 0.0, var_y = 0.0, cov = 0.0;
	double de_max = 0.0, de_sum = 0.0;
	double *lx, *ly;
	uint64_t ch_count = 0;

	buf_make(&bu0, (VkDeviceSize)u0_n, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT);
	buf_make(&bss, (VkDeviceSize)buf_n, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT);
	memcpy(bu0.p, u0, u0_n);
	memcpy(bss.p, buf_in, buf_n);

	memset(&smci, 0, sizeof smci);
	smci.sType = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO;
	smci.codeSize = spv_n;
	smci.pCode = (const uint32_t *)spv;
	if (vkCreateShaderModule(dev, &smci, NULL, &mod) != VK_SUCCESS)
		exit(2);

	/* set 0: empty; set 1: binding 0 UBO; set 2: bindings 1 & 2 SSBO */
	memset(&dl, 0, sizeof dl);
	dl.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
	vkCreateDescriptorSetLayout(dev, &dl, NULL, &sl[0]);

	memset(lb, 0, sizeof lb);
	lb[0].binding = 0;
	lb[0].descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
	lb[0].descriptorCount = 1;
	lb[0].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
	dl.bindingCount = 1;
	dl.pBindings = lb;
	vkCreateDescriptorSetLayout(dev, &dl, NULL, &sl[1]);

	lb[0].binding = 1;
	lb[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
	lb[0].descriptorCount = 1;
	lb[0].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
	lb[1].binding = 2;
	lb[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
	lb[1].descriptorCount = 1;
	lb[1].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
	dl.bindingCount = 2;
	dl.pBindings = lb;
	vkCreateDescriptorSetLayout(dev, &dl, NULL, &sl[2]);

	memset(&pli, 0, sizeof pli);
	pli.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
	pli.setLayoutCount = 3;
	pli.pSetLayouts = sl;
	vkCreatePipelineLayout(dev, &pli, NULL, &layout);

	memset(&cpci, 0, sizeof cpci);
	cpci.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
	cpci.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
	cpci.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
	cpci.stage.module = mod;
	cpci.stage.pName = "main";
	cpci.layout = layout;
	if (vkCreateComputePipelines(dev, VK_NULL_HANDLE, 1, &cpci, NULL, &pipe) != VK_SUCCESS) {
		fprintf(stderr, "texdecrun: pipeline creation failed for %s\n", name);
		exit(2);
	}

	ps[0].type = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
	ps[0].descriptorCount = 1;
	ps[1].type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
	ps[1].descriptorCount = 2;
	memset(&dpi, 0, sizeof dpi);
	dpi.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
	dpi.maxSets = 3;
	dpi.poolSizeCount = 2;
	dpi.pPoolSizes = ps;
	vkCreateDescriptorPool(dev, &dpi, NULL, &pool);

	memset(&dsai, 0, sizeof dsai);
	dsai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
	dsai.descriptorPool = pool;
	dsai.descriptorSetCount = 3;
	dsai.pSetLayouts = sl;
	vkAllocateDescriptorSets(dev, &dsai, sets);

	dbi[0].buffer = bu0.b; dbi[0].offset = 0; dbi[0].range = bu0.size;
	dbi[1].buffer = bss.b; dbi[1].offset = 0; dbi[1].range = bss.size;
	dbi[2].buffer = bss.b; dbi[2].offset = 0; dbi[2].range = bss.size;
	memset(wd, 0, sizeof wd);
	wd[0].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
	wd[0].dstSet = sets[1]; wd[0].dstBinding = 0; wd[0].descriptorCount = 1;
	wd[0].descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER; wd[0].pBufferInfo = &dbi[0];
	wd[1].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
	wd[1].dstSet = sets[2]; wd[1].dstBinding = 1; wd[1].descriptorCount = 1;
	wd[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER; wd[1].pBufferInfo = &dbi[1];
	wd[2].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
	wd[2].dstSet = sets[2]; wd[2].dstBinding = 2; wd[2].descriptorCount = 1;
	wd[2].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER; wd[2].pBufferInfo = &dbi[2];
	vkUpdateDescriptorSets(dev, 3, wd, 0, NULL);

	memset(&cp, 0, sizeof cp);
	cp.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
	cp.queueFamilyIndex = family;
	vkCreateCommandPool(dev, &cp, NULL, &cpool);
	memset(&cbai, 0, sizeof cbai);
	cbai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
	cbai.commandPool = cpool;
	cbai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
	cbai.commandBufferCount = 1;
	vkAllocateCommandBuffers(dev, &cbai, &cb);
	memset(&cbbi, 0, sizeof cbbi);
	cbbi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	cbbi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
	vkBeginCommandBuffer(cb, &cbbi);
	vkCmdBindPipeline(cb, VK_PIPELINE_BIND_POINT_COMPUTE, pipe);
	vkCmdBindDescriptorSets(cb, VK_PIPELINE_BIND_POINT_COMPUTE, layout, 0, 3, sets, 0, NULL);
	vkCmdDispatch(cb, groups, 1, 1);
	vkEndCommandBuffer(cb);

	memset(&fci, 0, sizeof fci);
	fci.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
	vkCreateFence(dev, &fci, NULL, &fence);
	memset(&si, 0, sizeof si);
	si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
	si.commandBufferCount = 1;
	si.pCommandBuffers = &cb;
	vkQueueSubmit(queue, 1, &si, fence);
	vkWaitForFences(dev, 1, &fence, VK_TRUE, UINT64_MAX);

	got = (uint8_t *)bss.p + out_off;
	lx = (double *)malloc(texels * sizeof(double));
	ly = (double *)malloc(texels * sizeof(double));
	if (!lx || !ly)
		exit(2);

	for (i = 0; i < texels; i++) {
		double gpx[4], wpx[4], gl[3], wl[3];
		int nch = 4, is_srgb = 0, c;
		if (memcmp(got + i * out_bpp, want + i * out_bpp, out_bpp) != 0)
			differ++;
		decode_pixel(got + i * out_bpp, pkind, gpx, &nch, &is_srgb, &peak);
		decode_pixel(want + i * out_bpp, pkind, wpx, &nch, &is_srgb, &peak);
		for (c = 0; c < nch; c++) {
			double d = fabs(gpx[c] - wpx[c]);
			if (isfinite(d)) {
				if (d > max_abs)
					max_abs = d;
				sse += d * d;
			}
			ch_count++;
		}
		lx[i] = 0.2126 * gpx[0] + 0.7152 * gpx[1] + 0.0722 * gpx[2];
		ly[i] = 0.2126 * wpx[0] + 0.7152 * wpx[1] + 0.0722 * wpx[2];
		if (!isfinite(lx[i])) lx[i] = 0.0;
		if (!isfinite(ly[i])) ly[i] = 0.0;
		mu_x += lx[i];
		mu_y += ly[i];
		rgb_to_lab(gpx[0], gpx[1], gpx[2], is_srgb, gl);
		rgb_to_lab(wpx[0], wpx[1], wpx[2], is_srgb, wl);
		{
			double de = sqrt((gl[0] - wl[0]) * (gl[0] - wl[0]) +
			                 (gl[1] - wl[1]) * (gl[1] - wl[1]) +
			                 (gl[2] - wl[2]) * (gl[2] - wl[2]));
			if (de > de_max)
				de_max = de;
			de_sum += de;
		}
	}
	mu_x /= (double)texels;
	mu_y /= (double)texels;
	for (i = 0; i < texels; i++) {
		double dx = lx[i] - mu_x, dy = ly[i] - mu_y;
		var_x += dx * dx;
		var_y += dy * dy;
		cov += dx * dy;
	}
	var_x /= (double)texels;
	var_y /= (double)texels;
	cov /= (double)texels;
	{
		double mse = ch_count ? (sse / (double)ch_count) : 0.0;
		double c1 = 0.0001 * peak * peak, c2 = 0.0009 * peak * peak;
		double ssim = ((2.0 * mu_x * mu_y + c1) * (2.0 * cov + c2)) /
		              ((mu_x * mu_x + mu_y * mu_y + c1) * (var_x + var_y + c2));
		double de_mean = de_sum / (double)texels;
		if (mse == 0.0)
			printf("%-16s texels=%3u differ=%u max_abs=%.6f psnr=inf      ssim=%.6f dE_max=%.4f dE_mean=%.4f\n",
			       name, texels, differ, max_abs, ssim, de_max, de_mean);
		else
			printf("%-16s texels=%3u differ=%u max_abs=%.6f psnr=%6.2fdB ssim=%.6f dE_max=%.4f dE_mean=%.4f\n",
			       name, texels, differ, max_abs, 10.0 * log10((peak * peak) / mse), ssim, de_max, de_mean);
	}

	free(lx);
	free(ly);
	vkDestroyFence(dev, fence, NULL);
	vkDestroyCommandPool(dev, cpool, NULL);
	vkDestroyDescriptorPool(dev, pool, NULL);
	vkDestroyPipeline(dev, pipe, NULL);
	vkDestroyPipelineLayout(dev, layout, NULL);
	vkDestroyDescriptorSetLayout(dev, sl[0], NULL);
	vkDestroyDescriptorSetLayout(dev, sl[1], NULL);
	vkDestroyDescriptorSetLayout(dev, sl[2], NULL);
	vkDestroyShaderModule(dev, mod, NULL);
	buf_free(&bu0);
	buf_free(&bss);
	free(spv);
	free(u0);
	free(buf_in);
	free(want);
	return differ == 0 ? 0 : 1;
}

int main(int argc, char **argv)
{
	char path[1024], line[256];
	FILE *f;
	int bad = 0, count = 0;
	if (argc < 2) {
		fprintf(stderr, "usage: texdecrun DIR\n");
		return 2;
	}
	if (!vk_open()) {
		printf("SKIP: no Vulkan device\n");
		return 77;
	}
	snprintf(path, sizeof path, "%s/cases", argv[1]);
	f = fopen(path, "r");
	if (!f) {
		fprintf(stderr, "texdecrun: cannot open %s\n", path);
		return 2;
	}
	while (fgets(line, sizeof line, f)) {
		char name[64], pkind[32];
		uint32_t w, h, bpp, off, groups;
		if (sscanf(line, "%63s %u %u %31s %u %u %u", name, &w, &h, pkind, &bpp, &off, &groups) == 7) {
			if (run_case(argv[1], name, w, h, pkind, bpp, off, groups) != 0)
				bad++;
			count++;
		}
	}
	fclose(f);
	vkDestroyDevice(dev, NULL);
	vkDestroyInstance(inst, NULL);
	printf("summary: %d/%d texdecg->grvspv cases bit-exact\n", count - bad, count);
	return bad ? 1 : 0;
}
