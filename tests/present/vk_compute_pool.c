/* vk_compute_pool.c - live Vulkan compute descriptor empty-set reuse and dynamic pool growth test.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "present.c"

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
	uint32_t img, sets, max_sets, target, i, frame;

	open_rc = CTIL_N(host_vkp_open)(64, 64, 2);
	if (open_rc != 0) {
		printf("SKIP: no Vulkan device (rc=%d)\n", (int)open_rc);
		return;
	}

	dev_u64 = CTIL_N(host_vkp_device)();
	CHECK(dev_u64 != 0);
	dev = (VkDevice)(uintptr_t)dev_u64;
	sets = P.cap.sets;
	max_sets = P.cap.comp_sets_max;
	CHECK(sets > 0u && max_sets >= sets * 2u);

	memset(&smi, 0, sizeof smi);
	smi.sType = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO;
	smi.codeSize = sizeof min_cs_spv;
	smi.pCode = min_cs_spv;
	CHECK(CTIL_N(host_vk_create_shader_module)(dev_u64, (uint64_t)(uintptr_t)&smi, 0,
		(uint64_t)(uintptr_t)&cs) == VK_SUCCESS);

	cpipe = CTIL_N(host_vkp_compute_pipeline)((uint64_t)(uintptr_t)cs);
	CHECK(cpipe != 0);
	CHECK(P.comp_empty_set != VK_NULL_HANDLE);
	CHECK(P.comp_pool_n[0] == 1u && P.comp_pool_n[1] == 1u);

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
	CHECK(P.comp_sets[P.slot] == 0u && P.comp_pool_n[P.slot] == 1u);

	/* 2. Across 3 frames, exceed P.cap.sets with n == 1 dispatches so both slots grow dynamically
	 *    into pool #2 and frame 2 resets and reuses slot 0's two pools without leaking a 3rd. */
	target = sets + 64u;
	for (frame = 0; frame < 3u; frame++) {
		uint32_t slot = P.slot;
		for (i = 0; i < target; i++)
			CHECK(CTIL_N(host_vkp_compute_dispatch)(cpipe, 0, 1, (uint64_t)(uintptr_t)&w, 1, 1, 1) == 1);
		CHECK(P.comp_sets[slot] == target);
		CHECK(P.comp_pool_n[slot] == 2u);
		CHECK(P.comp_pool_cur[slot] == 1u);
		CHECK(CTIL_N(host_vkp_frame_end)(0) >= 0);
	}

	/* 3. SRV+UAV snapshot: host_vkp_image_geom + host_vkp_copy_image_all (all mips/layers + exact layouts). */
	{
		uint32_t geom[7];
		uint32_t src_uav = CTIL_N(host_vkp_texture)(16u, 16u, 1u, 2u, 2u, (uint32_t)VK_FORMAT_R8G8B8A8_UNORM, 0u);
		uint32_t dst_snap;
		CHECK(src_uav != 0u);
		CHECK(CTIL_N(host_vkp_image_geom)(src_uav, geom) == 1u);
		CHECK(geom[0] == 16u && geom[1] == 16u && geom[2] == 1u &&
		      geom[3] == 2u && geom[4] == 2u && geom[5] == (uint32_t)VK_FORMAT_R8G8B8A8_UNORM);
		dst_snap = CTIL_N(host_vkp_texture)(geom[0], geom[1], geom[2], geom[3], geom[4], geom[5], geom[6]);
		CHECK(dst_snap != 0u);
		CTIL_N(host_vkp_image_use)(src_uav, 1u);
		CHECK(CTIL_N(host_vkp_copy_image_all)(dst_snap, src_uav) == 1u);
		CHECK(P.img[dst_snap - 1u].layout == VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL);
		CHECK(P.img[src_uav - 1u].layout == VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL);
		CTIL_N(host_vkp_image_use)(src_uav, 4u);
		CHECK(CTIL_N(host_vkp_copy_image_all)(dst_snap, src_uav) == 1u);
		CHECK(P.img[dst_snap - 1u].layout == VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL);
		CHECK(P.img[src_uav - 1u].layout == VK_IMAGE_LAYOUT_GENERAL);
		CHECK(CTIL_N(host_vkp_frame_end)(0) >= 0);
		CTIL_N(host_vkp_image_free)(dst_snap);
		CTIL_N(host_vkp_image_free)(src_uav);
	}

	/* 4. Live GPU SSBO->texture copy: host_vkp_copy_ssbo_to_tex pixel readback + negative gates (0 VUIDs). */
	{
		uint32_t cwb_tex = CTIL_N(host_vkp_texture)(64u, 64u, 1u, 1u, 1u, (uint32_t)VK_FORMAT_R8G8B8A8_UNORM, 0u);
		uint32_t x, y, px;
		CHECK(cwb_tex != 0u);
		CHECK(P.ssbo_buf != VK_NULL_HANDLE && P.ssbo_size >= 1024u + 64u * 64u * 4u);
		CHECK(CTIL_N(host_vkp_frame_begin)() != 0u);
		for (y = 0u; y < 64u; y++) {
			for (x = 0u; x < 64u; x++) {
				uint32_t v = 0xFF000000u | ((y & 0xFFu) << 16) | ((x & 0xFFu) << 8) | 0xA5u;
				CTIL_N(host_vkp_put32)((y * 64u + x) * 4u, v);
			}
		}
		CHECK(CTIL_N(host_vkp_copy_up_to_ssbo)(1024u, 0u, 64u * 64u * 4u) == 1);
		/* Negative gates: out-of-range level, 3-byte alignment at sloc=4, unaligned 4-byte offset. */
		CHECK(CTIL_N(host_vkp_copy_ssbo_to_tex)(cwb_tex, 32u, 0u, 64u, 64u, 1u, 0x80000000u | 1024u, 64u, 4u) == 0);
		CHECK(CTIL_N(host_vkp_copy_ssbo_to_tex)(cwb_tex, 0u, 0u, 4u, 4u, 1u, 0x80000000u | 4u, 4u, 3u) == 0);
		CHECK(CTIL_N(host_vkp_copy_ssbo_to_tex)(cwb_tex, 0u, 0u, 64u, 64u, 1u, 0x80000000u | 1026u, 64u, 4u) == 0);
		/* Positive GPU-to-GPU copy from persistent SSBO into 64x64 RGBA8 texture. */
		CHECK(CTIL_N(host_vkp_copy_ssbo_to_tex)(cwb_tex, 0u, 0u, 64u, 64u, 1u, 0x80000000u | 1024u, 64u, 4u) == 1);
		CHECK(CTIL_N(host_vkp_frame_end)(cwb_tex) >= 0);
		px = CTIL_N(host_vkp_pixel)(0u, 0u);
		CHECK(px == 0xA50000FFu);
		px = CTIL_N(host_vkp_pixel)(13u, 27u);
		CHECK(px == (0xA50000FFu | (13u << 16) | (27u << 8)));
		px = CTIL_N(host_vkp_pixel)(63u, 63u);
		CHECK(px == (0xA50000FFu | (63u << 16) | (63u << 8)));
		CTIL_N(host_vkp_image_free)(cwb_tex);
	}

	/* 5. Live uncompressed 2D-RT -> 3D Z-slice overlay: vkp_uncomp_bpp + host_vkp_copy_image_mip (4B RGBA8, 0 VUIDs). */
	{
		uint32_t src_rt, src_8b, dst_3d, dst_3d_srgb;
		CHECK(vkp_uncomp_bpp((uint32_t)VK_FORMAT_R8_UNORM) == 1u);
		CHECK(vkp_uncomp_bpp((uint32_t)VK_FORMAT_R4G4B4A4_UNORM_PACK16) == 2u);
		CHECK(vkp_uncomp_bpp((uint32_t)VK_FORMAT_B4G4R4A4_UNORM_PACK16) == 2u);
		CHECK(vkp_uncomp_bpp((uint32_t)VK_FORMAT_R16_SFLOAT) == 2u);
		CHECK(vkp_uncomp_bpp((uint32_t)VK_FORMAT_R8G8B8A8_UNORM) == 4u);
		CHECK(vkp_uncomp_bpp((uint32_t)VK_FORMAT_R8G8B8A8_SRGB) == 4u);
		CHECK(vkp_uncomp_bpp((uint32_t)VK_FORMAT_B8G8R8A8_UNORM) == 4u);
		CHECK(vkp_uncomp_bpp((uint32_t)VK_FORMAT_R32_SFLOAT) == 4u);
		CHECK(vkp_uncomp_bpp((uint32_t)VK_FORMAT_A2B10G10R10_UNORM_PACK32) == 4u);
		CHECK(vkp_uncomp_bpp((uint32_t)VK_FORMAT_R16G16B16A16_SFLOAT) == 8u);
		CHECK(vkp_uncomp_bpp((uint32_t)VK_FORMAT_R32G32B32A32_SFLOAT) == 16u);
		CHECK(vkp_uncomp_bpp((uint32_t)VK_FORMAT_D24_UNORM_S8_UINT) == 0u);
		CHECK(vkp_uncomp_bpp((uint32_t)VK_FORMAT_BC1_RGBA_UNORM_BLOCK) == 0u);

		src_rt = CTIL_N(host_vkp_image_layers)(16u, 16u, (uint32_t)VK_FORMAT_R8G8B8A8_UNORM, 1u);
		src_8b = CTIL_N(host_vkp_image_layers)(16u, 16u, (uint32_t)VK_FORMAT_R16G16B16A16_SFLOAT, 1u);
		dst_3d = CTIL_N(host_vkp_texture)(16u, 16u, 4u, 1u, 1u, (uint32_t)VK_FORMAT_R8G8B8A8_UNORM, 2u);
		dst_3d_srgb = CTIL_N(host_vkp_texture)(16u, 16u, 4u, 1u, 1u, (uint32_t)VK_FORMAT_R8G8B8A8_SRGB, 2u);
		CHECK(src_rt != 0u && src_8b != 0u && dst_3d != 0u && dst_3d_srgb != 0u);
		CHECK(CTIL_N(host_vkp_frame_begin)() != 0u);
		CTIL_N(host_vkp_image_use)(src_rt, 1u);
		CTIL_N(host_vkp_image_use)(src_8b, 1u);
		/* Positive: 4B RGBA8_UNORM 2D RT -> Z-slice 2 of 3D RGBA8_UNORM and Z-slice 1 of 3D RGBA8_SRGB. */
		CHECK(CTIL_N(host_vkp_copy_image_mip)(dst_3d, (2u << 8) | 0u, src_rt, 16u, 16u) == 1u);
		CHECK(CTIL_N(host_vkp_copy_image_mip)(dst_3d_srgb, (1u << 8) | 0u, src_rt, 16u, 16u) == 1u);
		/* Negative gates: out-of-range Z slice and mismatched bpp (8B -> 4B). */
		CHECK(CTIL_N(host_vkp_copy_image_mip)(dst_3d, (4u << 8) | 0u, src_rt, 16u, 16u) == 0u);
		CHECK(CTIL_N(host_vkp_copy_image_mip)(dst_3d, (0u << 8) | 0u, src_8b, 16u, 16u) == 0u);
		CHECK(CTIL_N(host_vkp_frame_end)(0) >= 0);
		CTIL_N(host_vkp_image_free)(dst_3d_srgb);
		CTIL_N(host_vkp_image_free)(dst_3d);
		CTIL_N(host_vkp_image_free)(src_8b);
		CTIL_N(host_vkp_image_free)(src_rt);
	}

	vkp_wait_slot_submit(0);
	vkp_wait_slot_submit(1);
	device_wait_idle();
	vkDestroyPipeline(dev, (VkPipeline)(uintptr_t)cpipe, NULL);
	vkDestroySampler(dev, smp, NULL);
	vkDestroyShaderModule(dev, cs, NULL);
	CTIL_N(host_vkp_image_free)(img);
	CTIL_N(host_vkp_close)();
	CHECK(P.comp_pools[0] == NULL && P.comp_pools[1] == NULL);
	CHECK(P.comp_pool_n[0] == 0u && P.comp_pool_n[1] == 0u);

	printf("vk_compute_pool ok (sets=%u target=%u max=%u)\n",
		(unsigned)sets, (unsigned)target, (unsigned)max_sets);
}
