/* vk_compute_pool.c - live Vulkan compute descriptor empty-set reuse and growable pool chain test.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#if !defined(_WIN32) && !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <vulkan/vulkan.h>

#include "ctilrt.h"
#include "vulkan.h"
#include "unix.h"

/* the save states' table unix.c's host_state_save/_load read: none here */
const struct ctil_state_var CTIL_N(state)[] = { { NULL, NULL, 0 } };

#define CHECK(cond) do { \
	if (!(cond)) { \
		fprintf(stderr, "FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond); \
		exit(1); \
	} \
} while (0)

/* Valid SPIR-V 1.0 minimal compute shader (local_size 1,1,1, empty main). */
static const uint32_t min_cs_spv[] = {
	0x07230203u, 0x00010000u, 0x0008000bu, 0x00000006u, 0x00000000u,
	0x00020011u, 0x00000001u,
	0x0003000eu, 0x00000000u, 0x00000001u,
	0x0005000fu, 0x00000005u, 0x00000004u, 0x6e69616du, 0x00000000u,
	0x00060010u, 0x00000004u, 0x00000011u, 0x00000001u, 0x00000001u, 0x00000001u,
	0x00020013u, 0x00000002u,
	0x00030021u, 0x00000003u, 0x00000002u,
	0x00050036u, 0x00000002u, 0x00000004u, 0x00000000u, 0x00000003u,
	0x000200f8u, 0x00000005u,
	0x000100fdu,
	0x00010038u
};

void CTIL_N(main)(void)
{
	int32_t open_rc;
	uint64_t dev_u64, cpipe, iv_u64;
	VkDevice dev;
	VkShaderModuleCreateInfo smi;
	VkShaderModule cs = VK_NULL_HANDLE;
	VkSamplerCreateInfo sci;
	VkSampler smp = VK_NULL_HANDLE;
	VkDescriptorImageInfo dii;
	VkWriteDescriptorSet w;
	uint32_t img, i;

	open_rc = CTIL_N(host_vkp_open)(64, 64, 2);
	if (open_rc != 0) {
		printf("SKIP: no Vulkan device (rc=%d)\n", (int)open_rc);
		return;
	}

	dev_u64 = CTIL_N(host_vkp_device)();
	CHECK(dev_u64 != 0);
	dev = (VkDevice)(uintptr_t)dev_u64;

	memset(&smi, 0, sizeof smi);
	smi.sType = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO;
	smi.codeSize = sizeof min_cs_spv;
	smi.pCode = min_cs_spv;
	CHECK(CTIL_N(host_vk_create_shader_module)(dev_u64, (uint64_t)(uintptr_t)&smi, 0,
		(uint64_t)(uintptr_t)&cs) == VK_SUCCESS);

	cpipe = CTIL_N(host_vkp_compute_pipeline)((uint64_t)(uintptr_t)cs);
	CHECK(cpipe != 0);

	img = CTIL_N(host_vkp_image_layers)(1, 1, (uint32_t)VK_FORMAT_R8G8B8A8_UNORM, 1);
	CHECK(img != 0);
	iv_u64 = CTIL_N(host_vkp_image_view)(img);
	CHECK(iv_u64 != 0);

	memset(&sci, 0, sizeof sci);
	sci.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
	sci.magFilter = VK_FILTER_NEAREST;
	sci.minFilter = VK_FILTER_NEAREST;
	sci.mipmapMode = VK_SAMPLER_MIPMAP_MODE_NEAREST;
	sci.addressModeU = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
	sci.addressModeV = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
	sci.addressModeW = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
	CHECK(vkCreateSampler(dev, &sci, NULL, &smp) == VK_SUCCESS);

	memset(&dii, 0, sizeof dii);
	dii.sampler = smp;
	dii.imageView = (VkImageView)(uintptr_t)iv_u64;
	dii.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;

	memset(&w, 0, sizeof w);
	w.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
	w.dstBinding = 0;
	w.descriptorCount = 1;
	w.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
	w.pImageInfo = &dii;

	/* 1. 5,000 n == 0 dispatches reuse comp_empty_set with zero per-frame pool allocations. */
	for (i = 0; i < 5000u; i++)
		CHECK(CTIL_N(host_vkp_compute_dispatch)(cpipe, 0, 0, 0, 1, 1, 1) == 1);

	/* 2. 5,000 n == 1 dispatches exceed 4,096 and grow cleanly into pool #2. */
	for (i = 0; i < 5000u; i++)
		CHECK(CTIL_N(host_vkp_compute_dispatch)(cpipe, 0, 1, (uint64_t)(uintptr_t)&w, 1, 1, 1) == 1);

	CHECK(CTIL_N(host_vkp_frame_end)(0) == 0);

	/* 3. Second frame resets all allocated pools and dispatches 5,000 n == 1 sets again. */
	for (i = 0; i < 5000u; i++)
		CHECK(CTIL_N(host_vkp_compute_dispatch)(cpipe, 0, 1, (uint64_t)(uintptr_t)&w, 1, 1, 1) == 1);

	CHECK(CTIL_N(host_vkp_frame_end)(0) == 0);

	vkDeviceWaitIdle(dev);
	vkDestroyPipeline(dev, (VkPipeline)(uintptr_t)cpipe, NULL);
	vkDestroySampler(dev, smp, NULL);
	vkDestroyShaderModule(dev, cs, NULL);
	CTIL_N(host_vkp_image_free)(img);
	CTIL_N(host_vkp_close)();

	printf("vk_compute_pool ok\n");
}
