/* bans.c - the driver table (tools/ctil/resolute/vulkan/bans.h) against stand-in devices, with no GPU: every line
 * reads; each driver's numbering of versions at the edges of the table's bounds; the systems; the lines that hold
 * for a device given by hand. As ScarletNX's tests/vk_extension_bans.c (docs/refs.md [SCARLETNX-BANS]) tests its own.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "bans.h"
#include <stdio.h>
#include <string.h>

static unsigned failures;

#define CHECK(c, what)                                                                                                 \
	do {                                                                                                           \
		if (!(c)) {                                                                                            \
			failures++;                                                                                    \
			printf("FAIL %s\n", what);                                                                     \
		}                                                                                                      \
	} while (0)

#define VMAKE(a, b, c) ((uint32_t)(a) << 22 | (uint32_t)(b) << 12 | (uint32_t)(c))

/* the table's lines that hold for driver NAME at VERSION on SYSTEM, as "key:line key:line ..." */
static const char *holding(const char *name, uint32_t version, const char *system)
{
	static char out[1024];
	struct vk_ban_device d;
	unsigned i;
	size_t n = 0;
	d.driver_id = vk_ban_driver_id(name);
	d.driver_version = version;
	d.system = system;
	out[0] = 0;
	for (i = 0; i < sizeof vk_bans / sizeof vk_bans[0]; i++)
		if (vk_ban_holds(&vk_bans[i], &d) == 1)
			n += (size_t)snprintf(out + n, sizeof out - n, "%s%s:%u", n ? " " : "", vk_bans[i].key,
				vk_bans[i].line);
	return out;
}

int main(void)
{
	unsigned i;
	uint32_t v;
	/* every line reads, for a device of its own driver */
	for (i = 0; i < sizeof vk_bans / sizeof vk_bans[0]; i++) {
		struct vk_ban_device d;
		char what[128];
		d.driver_id = vk_ban_driver_id(vk_bans[i].driver);
		d.driver_version = 0;
		d.system = "linux";
		snprintf(what, sizeof what, "line %u (%s) reads", vk_bans[i].line, vk_bans[i].key);
		CHECK(d.driver_id != 0 && vk_ban_holds(&vk_bans[i], &d) >= 0, what);
		CHECK(!strcmp(vk_bans[i].action, "off") || !strcmp(vk_bans[i].action, "warn") ||
		      !strcmp(vk_bans[i].action, "prefer"), what);
	}
	/* the numberings */
	CHECK(vk_ban_version(4, "535.104.5", 9, &v) && v == (535u << 22 | 104u << 14 | 5u << 6), "nvidia 535.104.5");
	CHECK(vk_ban_version(5, "31.0.101.4382", 13, &v) && v == (101u << 14 | 4382u), "intel-windows 31.0.101.4382");
	CHECK(vk_ban_version(5, "101.4096", 8, &v) && v == (101u << 14 | 4096u), "intel-windows 101.4096");
	CHECK(vk_ban_version(14, "1.2.10", 6, &v) && v == 10210u, "moltenvk 1.2.10");
	CHECK(vk_ban_version(9, "44.1.0", 6, &v) && v == VMAKE(44, 1, 0), "mali 44.1.0");
	CHECK(!vk_ban_version(9, "44.x", 4, &v), "a version that does not read");
	CHECK(!vk_ban_version(9, "1.2.3.4", 7, &v), "VK_MAKE_VERSION has three numbers");
	/* the bounds at their edges: mali's < 44.1.0, >= 46.0.0 < 51.0.0, < 52.0.0 */
	CHECK(!strcmp(holding("mali", VMAKE(44, 0, 4095), "android"),
		      "extendedDynamicState:190 VK_DYNAMIC_STATE_CULL_MODE:192 primitiveRestartEnable:195 "
		      "VK_MEMORY_PROPERTY_HOST_CACHED_BIT:217"),
	      "mali 44.0.4095");
	CHECK(!strcmp(holding("mali", VMAKE(44, 1, 0), "android"),
		      "VK_DYNAMIC_STATE_CULL_MODE:192 primitiveRestartEnable:195 VK_MEMORY_PROPERTY_HOST_CACHED_BIT:217"),
	      "mali 44.1.0");
	CHECK(!strcmp(holding("mali", VMAKE(46, 0, 0), "android"),
		      "extendedDynamicState:191 VK_DYNAMIC_STATE_CULL_MODE:192 primitiveRestartEnable:195 "
		      "VK_MEMORY_PROPERTY_HOST_CACHED_BIT:217"),
	      "mali 46.0.0");
	CHECK(!strcmp(holding("mali", VMAKE(51, 0, 0), "android"),
		      "VK_DYNAMIC_STATE_CULL_MODE:192 primitiveRestartEnable:195 VK_MEMORY_PROPERTY_HOST_CACHED_BIT:217"),
	      "mali 51.0.0");
	CHECK(!strcmp(holding("mali", VMAKE(52, 0, 0), "android"),
		      "primitiveRestartEnable:195 VK_MEMORY_PROPERTY_HOST_CACHED_BIT:217"),
	      "mali 52.0.0");
	/* qualcomm's < 512.762.12 (512 << 22 needs all 32 bits) */
	CHECK(strstr(holding("qualcomm", VMAKE(512, 762, 11), "android"), "vkCmdClearAttachments:203") != NULL,
	      "qualcomm 512.762.11");
	CHECK(strstr(holding("qualcomm", VMAKE(512, 762, 12), "android"), "vkCmdClearAttachments:203") == NULL,
	      "qualcomm 512.762.12");
	/* the systems: amd-proprietary's primitive restart on windows only */
	CHECK(!strcmp(holding("amd-proprietary", VMAKE(2, 0, 300), "windows"),
		      "primitiveRestartEnable:197 VK_IMAGE_CREATE_CUBE_COMPATIBLE_BIT:208"),
	      "amd-proprietary on windows");
	CHECK(!strcmp(holding("amd-proprietary", VMAKE(2, 0, 300), "linux"),
		      "VK_IMAGE_CREATE_CUBE_COMPATIBLE_BIT:208 VK_EXTERNAL_MEMORY_HANDLE_TYPE_HOST_ALLOCATION_BIT_EXT:178"),
	      "amd-proprietary on linux");
	CHECK(!strcmp(holding("amdvlk", VMAKE(2026, 1, 0), "linux"),
		      "VK_EXTERNAL_MEMORY_HANDLE_TYPE_HOST_ALLOCATION_BIT_EXT:177"),
	      "amdvlk host allocation ban");
	/* the off lines of turnip; the drivers of this machine's tests: none on lavapipe, one said on nvidia */
	CHECK(!strncmp(holding("turnip", VMAKE(26, 2, 99), "android"), "OpConvertSToF:85 OpConvertUToF:86 ", 34),
	      "turnip 26.2.99");
	CHECK(!strcmp(holding("lavapipe", VMAKE(0, 0, 1), "freebsd"), ""), "lavapipe");
	CHECK(!strcmp(holding("nvidia", 580u << 22 | 105u << 14, "freebsd"),
		      "vkCmdClearAttachments:202 VK_EXT_vertex_input_dynamic_state:60 shaderDenormPreserveFloat16:77 "
		      "Location:82 VK_KHR_present_id2:100 "
		      "VK_EXT_fragment_shader_interlock.fragmentShaderPixelInterlock:119 VK_EXT_descriptor_heap:127 "
		      "VK_EXT_depth_clamp_control:166"),
	      "nvidia 580.105");
	CHECK(!strcmp(holding("nvidia", 621u << 22 | 1u << 14, "windows"),
		      "vkCmdClearAttachments:202 OpSRem:0 shaderDenormPreserveFloat16:77 Location:82 "
		      "VK_EXT_fragment_shader_interlock.fragmentShaderPixelInterlock:119 "
		      "VK_EXT_depth_clamp_control:166"),
	      "nvidia 621.01");
	/* NVIDIA version boundaries: vertex_input_dynamic_state < 580.119.02, present_id2 < 595.0.0,
	 * descriptor_heap < 595.84.0 */
	CHECK(strstr(holding("nvidia", 580u << 22 | 119u << 14 | 1u << 6, "linux"),
		     "VK_EXT_vertex_input_dynamic_state:60") != NULL,
	      "nvidia 580.119.01 bans vertex_input_dynamic_state");
	CHECK(strstr(holding("nvidia", 580u << 22 | 119u << 14 | 2u << 6, "linux"),
		     "VK_EXT_vertex_input_dynamic_state:60") == NULL,
	      "nvidia 580.119.02 allows vertex_input_dynamic_state");
	CHECK(strstr(holding("nvidia", 594u << 22 | 99u << 14, "windows"), "VK_KHR_present_id2:100") != NULL,
	      "nvidia 594.99 bans present_id2");
	CHECK(strstr(holding("nvidia", 595u << 22, "windows"), "VK_KHR_present_id2:100") == NULL,
	      "nvidia 595.0 allows present_id2");
	CHECK(strstr(holding("nvidia", 595u << 22 | 83u << 14, "windows"), "VK_EXT_descriptor_heap:127") != NULL,
	      "nvidia 595.83 bans descriptor_heap");
	CHECK(strstr(holding("nvidia", 595u << 22 | 84u << 14, "windows"), "VK_EXT_descriptor_heap:127") == NULL,
	      "nvidia 595.84 allows descriptor_heap");
	CHECK(!strcmp(holding("radv", VMAKE(26, 2, 6), "linux"),
		      "VK_FORMAT_EAC_R11_SNORM_BLOCK:0 VK_FORMAT_EAC_R11G11_SNORM_BLOCK:0 "
		      "VK_EXTERNAL_MEMORY_HANDLE_TYPE_HOST_ALLOCATION_BIT_EXT:176"),
	      "radv 26.2.6 eac snorm + host allocation");
	CHECK(strstr(holding("turnip", VMAKE(26, 2, 99), "android"), "VK_FORMAT_EAC_R11_SNORM_BLOCK") == NULL,
	      "turnip keeps native eac snorm");
	CHECK(vk_ban_driver_id("no-such-driver") == 0, "an unknown driver");
	/* among SPIR-V instructions, only OpSRem has an alternate covering; OpConvertSToF/OpConvertUToF do not yet */
	for (i = 0; i < sizeof vk_ban_avoidable / sizeof vk_ban_avoidable[0]; i++)
		if (!strncmp(vk_ban_avoidable[i], "Op", 2))
			CHECK(!strcmp(vk_ban_avoidable[i], "OpSRem"), "only OpSRem has an alternate covering");
	printf(failures ? "bans: %u failed\n" : "bans ok\n", failures);
	return failures != 0;
}
