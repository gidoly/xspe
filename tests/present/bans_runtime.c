/* bans_runtime.c - runtime check of configure-time driver bans (bans.h + vklimits.h) against stand-in devices.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef BANS_RUNTIME_LIVE
#include "ctilrt.h"
#include "vulkan.h"

/* the save states' table the generated C gives (unix.c's host_state_save and _load read it): none here */
const struct ctil_state_var CTIL_N(state)[] = { { NULL, NULL, 0 } };

void CTIL_N(main)(void)
{
	if (CTIL_N(host_vkp_open)(64, 64, 0) != 0) {
		fprintf(stderr, "SKIP: no Vulkan device\n");
		return;
	}
	CTIL_N(host_vkp_close)();
}
#else
#include "bans.h"
#include "vklimits.h"

static unsigned failures;

#define CHECK(c, what)                                                                                                 \
	do {                                                                                                           \
		if (!(c)) {                                                                                            \
			failures++;                                                                                    \
			printf("FAIL %s\n", what);                                                                     \
		}                                                                                                      \
	} while (0)

#define VMAKE(a, b, c) ((uint32_t)(a) << 22 | (uint32_t)(b) << 12 | (uint32_t)(c))
#define VNV(a, b, c) ((uint32_t)(a) << 22 | (uint32_t)(b) << 14 | (uint32_t)(c) << 6)

static void run_case(const char *label, const struct vk_ban_build *b, const char *drv_name, uint32_t drv_ver,
	const char *sys, uint32_t vid, uint32_t did, const char *tmp_path, unsigned want_n, const char *const *need,
	unsigned n_need)
{
	struct vk_ban_runtime rt;
	char buf[4096];
	FILE *f;
	size_t nr;
	unsigned got_n, i;

	memset(&rt, 0, sizeof rt);
	rt.dev.driver_id = vk_ban_driver_id(drv_name);
	rt.dev.driver_version = drv_ver;
	rt.dev.system = sys;
	rt.vendor_id = vid;
	rt.device_id = did;
	rt.driver_name = drv_name;

	f = fopen(tmp_path, "w");
	CHECK(f != NULL, label);
	if (!f)
		return;
	got_n = vk_bans_check(b, &rt, f);
	fclose(f);

	f = fopen(tmp_path, "r");
	CHECK(f != NULL, label);
	nr = f ? fread(buf, 1, sizeof buf - 1, f) : 0;
	if (f)
		fclose(f);
	buf[nr] = 0;

	if (got_n != want_n) {
		failures++;
		printf("FAIL %s: expected %u mismatches, got %u:\n%s\n", label, want_n, got_n, buf);
	}
	if (want_n == 0 && nr != 0) {
		failures++;
		printf("FAIL %s: expected empty output, got:\n%s\n", label, buf);
	}
	for (i = 0; i < n_need; i++) {
		if (!strstr(buf, need[i])) {
			failures++;
			printf("FAIL %s: output missing \"%s\":\n%s\n", label, need[i], buf);
		}
	}
}

int main(int argc, char **argv)
{
#if KIT_VK_BAN_CFG_COUNT > 0
	static const char *const cfg_keys[] = { KIT_VK_BAN_CFG_KEYS };
#else
	static const char *const *const cfg_keys = NULL;
#endif
#if KIT_VK_BAN_APPLIED_COUNT > 0
	static const char *const applied_keys[] = { KIT_VK_BAN_APPLIED_KEYS };
#else
	static const char *const *const applied_keys = NULL;
#endif
	struct vk_ban_build b;
	const char *tmp = argc > 1 ? argv[1] : "bans_runtime_tmp.txt";

	b.driver_id = KIT_VK_BAN_BUILD_DRIVER_ID;
	b.driver_version = KIT_VK_BAN_BUILD_DRIVER_VERSION;
	b.vendor_id = KIT_VK_BAN_BUILD_VENDOR_ID;
	b.device_id = KIT_VK_BAN_BUILD_DEVICE_ID;
	b.driver_name = KIT_VK_BAN_BUILD_DRIVER_NAME;
	b.version_text = KIT_VK_BAN_BUILD_DRIVER_VERSION_TEXT;
	b.cfg_keys = cfg_keys;
	b.n_cfg = KIT_VK_BAN_CFG_COUNT;
	b.applied_keys = applied_keys;
	b.n_applied = KIT_VK_BAN_APPLIED_COUNT;

#ifdef CASE_NVIDIA621
	{
		static const char *const old_nv[] = { "OpSRem", "nvidia 621.1.00", "nvidia 580.105.00", "10de:2684",
			"applied by build", "not needed by this driver" };
		static const char *const turnip[] = { "OpSRem", "shaderDenormPreserveFloat16", "OpConvertSToF",
			"OpConvertUToF", "nvidia 621.1.00", "turnip 26.2.99", "5143:0601", "applied by build",
			"needed by this driver" };
		static const char *const llvmpipe[] = { "OpSRem", "shaderDenormPreserveFloat16", "nvidia 621.1.00",
			"lavapipe 0.0.1" };
		run_case("nvidia621 match", &b, "nvidia", VNV(621, 1, 0), "windows", 0x10de, 0x2684, tmp, 0, NULL, 0);
		run_case("nvidia621 vs nvidia580", &b, "nvidia", VNV(580, 105, 0), "windows", 0x10de, 0x2684, tmp, 1,
			old_nv, sizeof old_nv / sizeof old_nv[0]);
		run_case("nvidia621 vs turnip", &b, "turnip", VMAKE(26, 2, 99), "android", 0x5143, 0x0601, tmp, 4,
			turnip, sizeof turnip / sizeof turnip[0]);
		run_case("nvidia621 vs lavapipe", &b, "lavapipe", VMAKE(0, 0, 1), "linux", 0x10005, 0, tmp, 2,
			llvmpipe, sizeof llvmpipe / sizeof llvmpipe[0]);
	}
#elif defined(CASE_TURNIP26)
	{
		static const char *const nv[] = { "OpConvertSToF", "OpConvertUToF", "OpSRem",
			"shaderDenormPreserveFloat16", "turnip 26.2.99", "nvidia 621.1.00", "10de:2684",
			"applied by build", "needed by this driver" };
		run_case("turnip26 match", &b, "turnip", VMAKE(26, 2, 99), "android", 0x5143, 0x0601, tmp, 0, NULL, 0);
		run_case("turnip26 vs nvidia621", &b, "nvidia", VNV(621, 1, 0), "windows", 0x10de, 0x2684, tmp, 4, nv,
			sizeof nv / sizeof nv[0]);
	}
#elif defined(CASE_SPEC)
	{
		static const char *const nv[] = { "OpSRem", "shaderDenormPreserveFloat16", "nvidia 621.1.00",
			"10de:2684", "spec", "needed by this driver", "not applied by build" };
		static const char *const turnip[] = { "OpConvertSToF", "OpConvertUToF", "turnip 26.2.99", "spec",
			"needed by this driver", "not applied by build" };
		static const char *const dev_cfg[] = { "OpConvertSToF", "OpConvertUToF", "OpSRem",
			"VK_FORMAT_EAC_R11_SNORM_BLOCK", "VK_FORMAT_EAC_R11G11_SNORM_BLOCK" };
		static const char *const dev_radv_applied[] = { "VK_FORMAT_EAC_R11_SNORM_BLOCK",
			"VK_FORMAT_EAC_R11G11_SNORM_BLOCK" };
		static const char *const dev_radv_vs_turnip[] = { "VK_FORMAT_EAC_R11_SNORM_BLOCK",
			"VK_FORMAT_EAC_R11G11_SNORM_BLOCK", "OpConvertSToF", "OpConvertUToF", "radv 26.2.6",
			"turnip 26.2.99", "applied by build", "needed by this driver" };
		static const char *const dev_nv_vs_radv[] = { "VK_FORMAT_EAC_R11_SNORM_BLOCK",
			"VK_FORMAT_EAC_R11G11_SNORM_BLOCK", "radv 26.2.6", "1002:73df", "nvidia 580.105",
			"needed by this driver", "not applied by build" };
		struct vk_ban_build dev_b;

		run_case("spec vs lavapipe", &b, "lavapipe", VMAKE(0, 0, 1), "linux", 0x10005, 0, tmp, 0, NULL, 0);
		run_case("spec vs radv", &b, "radv", VMAKE(26, 2, 6), "linux", 0x1002, 0x73df, tmp, 0, NULL, 0);
		run_case("spec vs nvidia621", &b, "nvidia", VNV(621, 1, 0), "windows", 0x10de, 0x2684, tmp, 2, nv,
			sizeof nv / sizeof nv[0]);
		run_case("spec vs turnip", &b, "turnip", VMAKE(26, 2, 99), "android", 0x5143, 0x0601, tmp, 2, turnip,
			sizeof turnip / sizeof turnip[0]);

		memset(&dev_b, 0, sizeof dev_b);
		dev_b.driver_id = vk_ban_driver_id("radv");
		dev_b.driver_version = VMAKE(26, 2, 6);
		dev_b.vendor_id = 0x1002;
		dev_b.device_id = 0x73df;
		dev_b.driver_name = "radv";
		dev_b.version_text = "26.2.6";
		dev_b.cfg_keys = dev_cfg;
		dev_b.n_cfg = sizeof dev_cfg / sizeof dev_cfg[0];
		dev_b.applied_keys = dev_radv_applied;
		dev_b.n_applied = sizeof dev_radv_applied / sizeof dev_radv_applied[0];
		run_case("device radv match", &dev_b, "radv", VMAKE(26, 2, 6), "linux", 0x1002, 0x73df, tmp, 0, NULL,
			0);
		run_case("device radv vs turnip", &dev_b, "turnip", VMAKE(26, 2, 99), "android", 0x5143, 0x0601, tmp, 4,
			dev_radv_vs_turnip, sizeof dev_radv_vs_turnip / sizeof dev_radv_vs_turnip[0]);

		dev_b.driver_id = vk_ban_driver_id("nvidia");
		dev_b.driver_version = VNV(580, 105, 0);
		dev_b.vendor_id = 0x10de;
		dev_b.device_id = 0x2684;
		dev_b.driver_name = "nvidia";
		dev_b.version_text = "580.105";
		dev_b.applied_keys = NULL;
		dev_b.n_applied = 0;
		run_case("device nvidia580 vs radv", &dev_b, "radv", VMAKE(26, 2, 6), "linux", 0x1002, 0x73df, tmp, 2,
			dev_nv_vs_radv, sizeof dev_nv_vs_radv / sizeof dev_nv_vs_radv[0]);
	}
#elif defined(CASE_DYNAMIC)
	{
		static const char *const nv[] = { "OpSRem", "nvidia 621.1.00", "10de:2684", "spec",
			"needed by this driver", "not applied by build" };
		static const char *const turnip[] = { "OpConvertSToF", "OpConvertUToF", "turnip 26.2.99", "spec",
			"needed by this driver", "not applied by build" };
		run_case("dynamic vs lavapipe", &b, "lavapipe", VMAKE(0, 0, 1), "linux", 0x10005, 0, tmp, 0, NULL, 0);
		run_case("dynamic vs radv", &b, "radv", VMAKE(26, 2, 6), "linux", 0x1002, 0x73df, tmp, 0, NULL, 0);
		run_case("dynamic vs nvidia621", &b, "nvidia", VNV(621, 1, 0), "windows", 0x10de, 0x2684, tmp, 1, nv,
			sizeof nv / sizeof nv[0]);
		run_case("dynamic vs turnip", &b, "turnip", VMAKE(26, 2, 99), "android", 0x5143, 0x0601, tmp, 2, turnip,
			sizeof turnip / sizeof turnip[0]);
	}
#else
#error define CASE_NVIDIA621, CASE_TURNIP26, CASE_SPEC, or CASE_DYNAMIC
#endif

	printf(failures ? "bans_runtime: %u failed\n" : "bans_runtime ok\n", failures);
	return failures != 0;
}
#endif
