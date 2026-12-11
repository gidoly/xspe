/* floor_refusal.c - runtime test of XSPE_VK_LIMITS=dynamic floor refusal (<prefix>_vk_rt_fill + present.c).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef FLOOR_LIVE
#include "ctilrt.h"
#include "vulkan.h"

/* the save states' table the generated C gives (unix.c's host_state_save and _load read it): none here */
const struct ctil_state_var CTIL_N(state)[] = { { NULL, NULL, 0 } };

void CTIL_N(main)(void)
{
	if (CTIL_N(host_vkp_open)(64, 64, 0) == 0) {
		fprintf(stderr, "FAIL: host_vkp_open succeeded despite raised floor\n");
		CTIL_N(host_vkp_close)();
		exit(1);
	}
}
#else
#include <vulkan/vulkan.h>

/* Stand-in Vulkan device queries so vklimits.h's kit_vk_rt_fill can be tested deterministically. */
static uint32_t g_api_ver = VK_MAKE_API_VERSION(0, 1, 3, 0);
static VkBool32 g_robust_buffer_access = VK_TRUE;
static uint32_t g_max_push_constants = 256;

static void fill_passing_props(VkPhysicalDeviceProperties *p)
{
	memset(p, 0, sizeof *p);
	p->apiVersion = g_api_ver;
	snprintf(p->deviceName, sizeof p->deviceName, "MockGPU");
	p->limits.maxDrawIndirectCount = 1;
	p->limits.discreteQueuePriorities = 2;
	p->limits.maxImageDimension1D = 16384;
	p->limits.maxImageDimension2D = 16384;
	p->limits.maxImageDimension3D = 2048;
	p->limits.maxImageDimensionCube = 16384;
	p->limits.maxImageArrayLayers = 2048;
	p->limits.maxTexelBufferElements = 1u << 27;
	p->limits.maxUniformBufferRange = 65536;
	p->limits.maxStorageBufferRange = 1u << 27;
	p->limits.maxPushConstantsSize = g_max_push_constants;
	p->limits.maxMemoryAllocationCount = 4096;
	p->limits.maxSamplerAllocationCount = 4000;
	p->limits.bufferImageGranularity = 1024;
	p->limits.maxBoundDescriptorSets = 8;
	p->limits.maxPerStageDescriptorSamplers = 16;
	p->limits.maxPerStageDescriptorUniformBuffers = 15;
	p->limits.maxPerStageDescriptorStorageBuffers = 8;
	p->limits.maxPerStageDescriptorSampledImages = 16;
	p->limits.maxPerStageDescriptorStorageImages = 8;
	p->limits.maxPerStageDescriptorInputAttachments = 8;
	p->limits.maxPerStageResources = 200;
	p->limits.maxDescriptorSetSamplers = 96;
	p->limits.maxDescriptorSetUniformBuffers = 90;
	p->limits.maxDescriptorSetUniformBuffersDynamic = 8;
	p->limits.maxDescriptorSetStorageBuffers = 24;
	p->limits.maxDescriptorSetStorageBuffersDynamic = 4;
	p->limits.maxDescriptorSetSampledImages = 96;
	p->limits.maxDescriptorSetStorageImages = 24;
	p->limits.maxDescriptorSetInputAttachments = 8;
	p->limits.maxVertexInputAttributes = 16;
	p->limits.maxVertexInputBindings = 16;
	p->limits.maxVertexInputAttributeOffset = 2047;
	p->limits.maxVertexInputBindingStride = 2048;
	p->limits.maxVertexOutputComponents = 64;
	p->limits.maxFragmentInputComponents = 64;
	p->limits.maxFragmentOutputAttachments = 4;
	p->limits.maxFragmentCombinedOutputResources = 8;
	p->limits.maxComputeSharedMemorySize = 32768;
	p->limits.maxComputeWorkGroupCount[0] = 65535;
	p->limits.maxComputeWorkGroupCount[1] = 65535;
	p->limits.maxComputeWorkGroupCount[2] = 65535;
	p->limits.maxComputeWorkGroupInvocations = 1024;
	p->limits.maxComputeWorkGroupSize[0] = 1024;
	p->limits.maxComputeWorkGroupSize[1] = 1024;
	p->limits.maxComputeWorkGroupSize[2] = 64;
	p->limits.subPixelPrecisionBits = 8;
	p->limits.subTexelPrecisionBits = 8;
	p->limits.mipmapPrecisionBits = 8;
	p->limits.maxDrawIndexedIndexValue = 0xffffffffu;
	p->limits.maxSamplerLodBias = 2.0f;
	p->limits.maxSamplerAnisotropy = 16.0f;
	p->limits.maxViewports = 16;
	p->limits.maxViewportDimensions[0] = 16384;
	p->limits.maxViewportDimensions[1] = 16384;
	p->limits.viewportBoundsRange[0] = -32768.0f;
	p->limits.viewportBoundsRange[1] = 32767.0f;
	p->limits.viewportSubPixelBits = 8;
	p->limits.minMemoryMapAlignment = 64;
	p->limits.minTexelBufferOffsetAlignment = 64;
	p->limits.minUniformBufferOffsetAlignment = 64;
	p->limits.minStorageBufferOffsetAlignment = 64;
	p->limits.minTexelOffset = -8;
	p->limits.maxTexelOffset = 7;
	p->limits.minTexelGatherOffset = -8;
	p->limits.maxTexelGatherOffset = 7;
	p->limits.maxFramebufferWidth = 16384;
	p->limits.maxFramebufferHeight = 16384;
	p->limits.maxFramebufferLayers = 2048;
	p->limits.framebufferColorSampleCounts = 1 | 4;
	p->limits.framebufferDepthSampleCounts = 1 | 4;
	p->limits.framebufferStencilSampleCounts = 1 | 4;
	p->limits.framebufferNoAttachmentsSampleCounts = 1 | 4;
	p->limits.maxColorAttachments = 8;
	p->limits.sampledImageColorSampleCounts = 1 | 4;
	p->limits.sampledImageIntegerSampleCounts = 1 | 4;
	p->limits.sampledImageDepthSampleCounts = 1 | 4;
	p->limits.sampledImageStencilSampleCounts = 1 | 4;
	p->limits.storageImageSampleCounts = 1;
	p->limits.maxSampleMaskWords = 1;
	p->limits.maxClipDistances = 8;
	p->limits.maxCullDistances = 8;
	p->limits.maxCombinedClipAndCullDistances = 8;
	p->limits.pointSizeRange[0] = 1.0f;
	p->limits.pointSizeRange[1] = 64.0f;
	p->limits.lineWidthRange[0] = 1.0f;
	p->limits.lineWidthRange[1] = 8.0f;
	p->limits.pointSizeGranularity = 1.0f;
	p->limits.lineWidthGranularity = 1.0f;
	p->limits.optimalBufferCopyOffsetAlignment = 16;
	p->limits.optimalBufferCopyRowPitchAlignment = 16;
	p->limits.nonCoherentAtomSize = 64;
}

VKAPI_ATTR void VKAPI_CALL vkGetPhysicalDeviceProperties(VkPhysicalDevice pd, VkPhysicalDeviceProperties *p)
{
	(void)pd;
	fill_passing_props(p);
}

VKAPI_ATTR void VKAPI_CALL vkGetPhysicalDeviceProperties2(VkPhysicalDevice pd, VkPhysicalDeviceProperties2 *p2)
{
	VkBaseOutStructure *next;
	(void)pd;
	fill_passing_props(&p2->properties);
	for (next = (VkBaseOutStructure *)p2->pNext; next; next = next->pNext) {
#ifdef VK_VERSION_1_1
		if (next->sType == VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_1_PROPERTIES) {
			VkPhysicalDeviceVulkan11Properties *p11 = (VkPhysicalDeviceVulkan11Properties *)next;
			p11->subgroupSize = 32;
			p11->subgroupSupportedStages = VK_SHADER_STAGE_COMPUTE_BIT | VK_SHADER_STAGE_FRAGMENT_BIT;
			p11->subgroupSupportedOperations = VK_SUBGROUP_FEATURE_BASIC_BIT;
			p11->maxMultiviewViewCount = 6;
			p11->maxMultiviewInstanceIndex = 134217727;
			p11->maxPerSetDescriptors = 1024;
			p11->maxMemoryAllocationSize = 1073741824ull;
		}
#endif
#ifdef VK_VERSION_1_2
		if (next->sType == VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_2_PROPERTIES) {
			VkPhysicalDeviceVulkan12Properties *p12 = (VkPhysicalDeviceVulkan12Properties *)next;
			p12->supportedDepthResolveModes = VK_RESOLVE_MODE_SAMPLE_ZERO_BIT;
			p12->supportedStencilResolveModes = VK_RESOLVE_MODE_SAMPLE_ZERO_BIT;
			p12->maxTimelineSemaphoreValueDifference = 2147483647ull;
			p12->framebufferIntegerColorSampleCounts = 1;
		}
#endif
#ifdef VK_VERSION_1_3
		if (next->sType == VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_3_PROPERTIES) {
			VkPhysicalDeviceVulkan13Properties *p13 = (VkPhysicalDeviceVulkan13Properties *)next;
			p13->maxInlineUniformBlockSize = 256;
			p13->maxPerStageDescriptorInlineUniformBlocks = 4;
			p13->maxPerStageDescriptorUpdateAfterBindInlineUniformBlocks = 4;
			p13->maxDescriptorSetInlineUniformBlocks = 4;
			p13->maxDescriptorSetUpdateAfterBindInlineUniformBlocks = 4;
			p13->maxInlineUniformTotalSize = 256;
			p13->maxBufferSize = 1073741824ull;
		}
#endif
	}
}

VKAPI_ATTR void VKAPI_CALL vkGetPhysicalDeviceFeatures2(VkPhysicalDevice pd, VkPhysicalDeviceFeatures2 *f2)
{
	VkBaseOutStructure *next;
	(void)pd;
	memset(&f2->features, 0, sizeof f2->features);
	f2->features.robustBufferAccess = g_robust_buffer_access;
	for (next = (VkBaseOutStructure *)f2->pNext; next; next = next->pNext) {
#ifdef VK_VERSION_1_1
		if (next->sType == VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_1_FEATURES) {
			VkPhysicalDeviceVulkan11Features *f11 = (VkPhysicalDeviceVulkan11Features *)next;
			f11->multiview = VK_TRUE;
		}
#endif
#ifdef VK_VERSION_1_2
		if (next->sType == VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_2_FEATURES) {
			VkPhysicalDeviceVulkan12Features *f12 = (VkPhysicalDeviceVulkan12Features *)next;
			f12->samplerMirrorClampToEdge = VK_TRUE;
			f12->drawIndirectCount = VK_TRUE;
			f12->descriptorIndexing = VK_TRUE;
			f12->samplerFilterMinmax = VK_TRUE;
			f12->imagelessFramebuffer = VK_TRUE;
			f12->uniformBufferStandardLayout = VK_TRUE;
			f12->shaderSubgroupExtendedTypes = VK_TRUE;
			f12->separateDepthStencilLayouts = VK_TRUE;
			f12->hostQueryReset = VK_TRUE;
			f12->timelineSemaphore = VK_TRUE;
			f12->bufferDeviceAddress = VK_TRUE;
			f12->vulkanMemoryModel = VK_TRUE;
			f12->vulkanMemoryModelDeviceScope = VK_TRUE;
			f12->shaderOutputViewportIndex = VK_TRUE;
			f12->shaderOutputLayer = VK_TRUE;
			f12->subgroupBroadcastDynamicId = VK_TRUE;
		}
#endif
#ifdef VK_VERSION_1_3
		if (next->sType == VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_3_FEATURES) {
			VkPhysicalDeviceVulkan13Features *f13 = (VkPhysicalDeviceVulkan13Features *)next;
			f13->robustImageAccess = VK_TRUE;
			f13->inlineUniformBlock = VK_TRUE;
			f13->pipelineCreationCacheControl = VK_TRUE;
			f13->shaderDemoteToHelperInvocation = VK_TRUE;
			f13->shaderTerminateInvocation = VK_TRUE;
			f13->subgroupSizeControl = VK_TRUE;
			f13->computeFullSubgroups = VK_TRUE;
			f13->synchronization2 = VK_TRUE;
			f13->shaderZeroInitializeWorkgroupMemory = VK_TRUE;
			f13->dynamicRendering = VK_TRUE;
			f13->shaderIntegerDotProduct = VK_TRUE;
			f13->maintenance4 = VK_TRUE;
		}
#endif
	}
}

#include "vklimits.h"

int main(void)
{
	VkExtensionProperties ext[1];
	int rc;

	memset(ext, 0, sizeof ext);
#ifdef CASE_PASS
	rc = kit_vk_rt_fill(NULL, ext, 0);
	if (rc != 0) {
		fprintf(stderr, "FAIL CASE_PASS: expected 0, got %d\n", rc);
		return 1;
	}
#elif defined(CASE_LIMIT)
	rc = kit_vk_rt_fill(NULL, ext, 0);
	if (rc != -1) {
		fprintf(stderr, "FAIL CASE_LIMIT: expected -1, got %d\n", rc);
		return 1;
	}
#elif defined(CASE_FEATURE)
	g_robust_buffer_access = VK_FALSE;
	rc = kit_vk_rt_fill(NULL, ext, 0);
	if (rc != -1) {
		fprintf(stderr, "FAIL CASE_FEATURE: expected -1, got %d\n", rc);
		return 1;
	}
#elif defined(CASE_APIVER)
	g_api_ver = VK_MAKE_API_VERSION(0, 1, 1, 0);
	rc = kit_vk_rt_fill(NULL, ext, 0);
	if (rc != -1) {
		fprintf(stderr, "FAIL CASE_APIVER: expected -1, got %d\n", rc);
		return 1;
	}
#else
#error define CASE_PASS, CASE_LIMIT, CASE_FEATURE, or CASE_APIVER
#endif
	printf("floor_refusal ok\n");
	return 0;
}
#endif
