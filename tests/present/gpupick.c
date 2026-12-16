/* SPDX-License-Identifier: GPL-3.0-or-later */
/* The GPU a run opens (tools/ctil/resolute/vulkan/gpupick.h) among stand-in devices: the build's device
 * by identity wherever the loader puts it, KIT_VK_DEVICE over it, a refusal when it is absent, and a build
 * with no device taking the first discrete GPU. Prints "ok ..." per check; exits 1 on a failure. */
#include <stdio.h>
#include "gpupick.h"

static int failed;

static void check(const char *what, int got, int want)
{
	printf("%s %s: %d\n", got == want ? "ok" : "FAIL", what, got);
	if (got != want) {
		printf("  wanted %d\n", want);
		failed = 1;
	}
}

static VkGpuId gpu(uint32_t vendor, uint32_t device, uint32_t driver, int discrete, const char *uuid)
{
	VkGpuId g;
	memset(&g, 0, sizeof g);
	g.vendor = vendor;
	g.device = device;
	g.driver = driver;
	g.discrete = discrete;
	g.has_uuid = vkgpu_parse_uuid(uuid, g.uuid);
	return g;
}

int main(void)
{
	/* fbsd-srv's two: the desktop's iGPU (anv) first, lavapipe second; a GT 1030 for the discrete cases */
	VkGpuId intel = gpu(0x8086, 0x3e98, 6, 0, "8680983e020000000002000000000000");
	VkGpuId lvp = gpu(0x10005, 0, 13, 0, "6d657361323600000000000000000000");
	VkGpuId lvp_new = gpu(0x10005, 0, 13, 0, "6d657361323700000000000000000000"); /* another Mesa */
	VkGpuId nv = gpu(0x10de, 0x1d01, 4, 1, "00112233445566778899aabbccddeeff");
	VkGpuId nv2 = gpu(0x10de, 0x1d01, 4, 1, "ffeeddccbbaa99887766554433221100");
	VkGpuId two[2], three[3];
	VkGpuWant want;
	int why, bad;

	memset(&want, 0, sizeof want);
	want.name = "llvmpipe";
	want.vendor = 0x10005;
	want.device = 0;
	want.driver = 13;
	want.index = 1;
	want.has_uuid = vkgpu_parse_uuid("6d657361323600000000000000000000", want.uuid);

	two[0] = intel;
	two[1] = lvp;
	check("the build's lavapipe, GPU 1 of 2, opened", vkgpu_choose(two, 2, NULL, &want, &why, &bad), 1);
	check("... as the build's device", why, VKGPU_BUILD);
	two[0] = lvp;
	two[1] = intel;
	check("the order changed: lavapipe still, now GPU 0", vkgpu_choose(two, 2, NULL, &want, &why, &bad), 0);
	two[0] = intel;
	two[1] = lvp_new;
	check("lavapipe of another Mesa (another UUID): still lavapipe", vkgpu_choose(two, 2, NULL, &want, &why, &bad), 1);
	check("the iGPU alone: refused, never the iGPU", vkgpu_choose(&intel, 1, NULL, &want, &why, &bad), -1);
	check("... said absent", why, VKGPU_ABSENT);
	two[0] = intel;
	two[1] = lvp;
	check("KIT_VK_DEVICE=0 over the build's device", vkgpu_choose(two, 2, "0", &want, &why, &bad), 0);
	check("... said", why, VKGPU_ENV);
	check("KIT_VK_DEVICE=7 (no such device): the build's device", vkgpu_choose(two, 2, "7", &want, &why, &bad), 1);
	check("... said not used", bad, 1);
	check("KIT_VK_DEVICE=x: the build's device", vkgpu_choose(two, 2, "x", &want, &why, &bad), 1);

	/* two equal GPUs: the UUID tells them apart, else the configure's place */
	want.name = "GT 1030";
	want.vendor = 0x10de;
	want.device = 0x1d01;
	want.driver = 4;
	want.index = 1;
	want.has_uuid = vkgpu_parse_uuid("ffeeddccbbaa99887766554433221100", want.uuid);
	three[0] = intel;
	three[1] = nv;
	three[2] = nv2;
	check("two GT 1030s: the one with the build's UUID", vkgpu_choose(three, 3, NULL, &want, &why, &bad), 2);
	want.has_uuid = 0;
	check("two GT 1030s, no UUID: the configure's place", vkgpu_choose(three, 3, NULL, &want, &why, &bad), 1);
	want.driver = 24; /* VK_DRIVER_ID_MESA_NVK: another driver of the same card */
	check("the card on another driver: refused", vkgpu_choose(three, 3, NULL, &want, &why, &bad), -1);
	want.driver = 0;
	check("driver not known at configure: any driver of the card", vkgpu_choose(three, 3, NULL, &want, &why, &bad), 1);

	/* a build with no device (spec, profile, dynamic): the first discrete GPU, else device 0 */
	check("no build device: the first discrete", vkgpu_choose(three, 3, NULL, NULL, &why, &bad), 1);
	check("... said", why, VKGPU_DISCRETE);
	two[0] = intel;
	two[1] = lvp;
	check("no build device, no discrete: device 0", vkgpu_choose(two, 2, NULL, NULL, &why, &bad), 0);
	check("no devices: none", vkgpu_choose(two, 0, NULL, NULL, &why, &bad), -1);

	/* Phase 1.5: classify native ICDs vs Mesa Dozen wrappers + software while keeping all entries */
	{
		VkGpuId d4090_dz = gpu(0x10de, 0x2684, 23, 1, "11111111111111111111111111111111");
		VkGpuId d4090_nv = gpu(0x10de, 0x2684, 4, 1, "22222222222222222222222222222222");
		VkGpuId rad_dz = gpu(0x1002, 0x13c0, 23, 0, "33333333333333333333333333333333");
		VkGpuId rad_amd = gpu(0x1002, 0x13c0, 1, 0, "44444444444444444444444444444444");
		VkGpuId sw = gpu(0x10005, 0, 13, 0, "55555555555555555555555555555555");
		VkGpuId five[5];
		const char *names[5] = {
			"Microsoft Direct3D12 (NVIDIA GeForce RTX 4090)",
			"NVIDIA GeForce RTX 4090",
			"Microsoft Direct3D12 (AMD Radeon(TM) Graphics)",
			"AMD Radeon(TM) Graphics",
			"llvmpipe",
		};
		uint8_t tiers[5], shadowed[5];
		sw.cpu = 1;
		five[0] = d4090_dz;
		five[1] = d4090_nv;
		five[2] = rad_dz;
		five[3] = rad_amd;
		five[4] = sw;
		vkgpu_classify(five, names, 5, tiers, shadowed);
		check("dozen rtx 4090 tier", tiers[0], VKGPU_TIER_WRAPPER);
		check("native rtx 4090 tier", tiers[1], VKGPU_TIER_NATIVE);
		check("dozen radeon igpu tier", tiers[2], VKGPU_TIER_WRAPPER);
		check("native radeon igpu tier", tiers[3], VKGPU_TIER_NATIVE);
		check("llvmpipe software tier", tiers[4], VKGPU_TIER_SOFTWARE);
		check("dozen rtx 4090 shadowed by native", shadowed[0], 1);
		check("native rtx 4090 unshadowed", shadowed[1], 0);
		check("dozen radeon igpu shadowed by native", shadowed[2], 1);
		check("native radeon igpu unshadowed", shadowed[3], 0);
		check("llvmpipe unshadowed", shadowed[4], 0);
		check("no build device: native discrete beats earlier wrapper",
		      vkgpu_choose(five, 5, NULL, NULL, &why, &bad), 1);
		two[0] = sw;
		two[1] = rad_amd;
		check("no build device, no discrete: native integrated beats earlier sw",
		      vkgpu_choose(two, 2, NULL, NULL, &why, &bad), 1);
	}
	return failed;
}
