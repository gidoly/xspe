/* bans.h - the drivers known to break what the presenter uses: the driver table.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * A line names a key (an extension, a feature, a command, a dynamic state, a format, a flag, a SPIR-V
 * instruction: what the description uses), an action, the driver (a VkDriverId, by the names below), its
 * versions in the driver's own numbering, the systems, what breaks and where that is known from.
 *
 *   off   the key is turned off on that driver: an extension is not enabled, a feature not asked for,
 *         and host_vk_on answers 0 for the key, so that the description's planner takes another plan
 *         (src/isa/vk/cost.lisp, VK-OP-CASE). A key that no plan can do without is said, with "xspe has
 *         no other way yet".
 *   warn    the line is said in the log; nothing changes.
 *   prefer  the key is preferred on that driver: recorded in *DRIVER-BANS* (driver-preferred) so the
 *           planner can prefer it without turning anything off.
 *
 * Every line that holds for the device is said one time when the device is made (vk_bans_apply).
 * --vk-off <key>,<key>... turns keys off as an "off" line does (a test of the other plans).
 *
 * The lines are ScarletNX's (extension_bans.txt at 9ef32632d; docs/refs.md [SCARLETNX-BANS]): the ones
 * whose key the presenter or the translated programs use, with ScarletNX's line number. The versions use
 * ScarletNX's numbering of each driver: NVIDIA's A.B.C[.D] (10, 8, 8, 6 bits), Intel's Windows driver
 * the last two of its four numbers (18 and 14 bits), MoltenVK's A.B.C (A x 10000 + B x 100 + C), every
 * other driver VK_MAKE_VERSION's A.B.C (10, 10, 12 bits).
 */
#ifndef XSPE_VK_BANS_H
#define XSPE_VK_BANS_H
#include <stdint.h>
#include <stdio.h>
#include <string.h>

struct vk_ban {
	const char *key, *action, *driver, *versions, *system, *breaks, *source;
	unsigned line; /* ScarletNX's extension_bans.txt line, or 0 for xspe's own */
};

static const struct vk_ban vk_bans[] = {
	{ "OpConvertSToF", "off", "turnip", "*", "any",
	  "truncates a 32-bit signed integer it converts to a float, where the console rounds to nearest even "
	  "(seen on an Adreno 610)", "Amberlith's intmath suite on an Adreno 610 phone (2026-11-11)", 85 },
	{ "OpConvertUToF", "off", "turnip", "*", "any",
	  "truncates a 32-bit unsigned integer it converts to a float, where the console rounds to nearest even "
	  "(seen on an Adreno 610)", "Amberlith's intmath suite on an Adreno 610 phone (2026-11-11)", 86 },
	{ "Fma", "warn", "qualcomm", "*", "any",
	  "rounds an Fma's product before the add, as OpFMul then OpFAdd (seen on an Adreno 830)", "ScarletNX #1654", 87 },
	{ "Fma", "warn", "turnip", "*", "any",
	  "rounds an Fma's product before the add, as OpFMul then OpFAdd (seen on an Adreno 610)", "ScarletNX #1654", 88 },
	{ "OpImageSampleExplicitLod", "warn", "qualcomm", "*", "any",
	  "picks a Grad sample's level of detail once for each 2x2 quad (seen on an Adreno 830)", "ScarletNX #1916",
	  89 },
	{ "OpImageSampleExplicitLod", "warn", "turnip", "*", "any",
	  "picks a Grad sample's level of detail once for each 2x2 quad (seen on an Adreno 610)", "ScarletNX #1916",
	  90 },
	{ "VK_EXT_custom_border_color", "warn", "qualcomm", "*", "any",
	  "crashed creating samplers with custom border colours in a game (2023); Eden lifted the ban",
	  "yuzu b2aeb50229 (2023-04-01); lifted in Eden PR 3042 (f7f6a4cde4, 2025-11-21)", 163 },
	{ "VK_EXT_custom_border_color", "warn", "turnip", "*", "any",
	  "crashed creating samplers with custom border colours in a game (2023); Eden lifted the ban",
	  "yuzu b2aeb50229 (2023-04-01); lifted in Eden PR 3042 (f7f6a4cde4, 2025-11-21)", 164 },
	{ "extendedDynamicState", "warn", "mali", "< 44.1.0", "any",
	  "has several dynamic state bugs, fixed in r44p1 (r44p0 on Pixels)",
	  "ANGLE vk_renderer.cpp:6612 (issuetracker.google.com 285124778, 285196249, 286224923, 287318431)", 190 },
	{ "extendedDynamicState", "warn", "mali", ">= 46.0.0 < 51.0.0", "any",
	  "has dynamic state regressions on job manager GPUs (Midgard and Bifrost), fixed in r51",
	  "ANGLE vk_renderer.cpp:6612 (issuetracker.google.com 336411904)", 191 },
	{ "VK_DYNAMIC_STATE_CULL_MODE", "warn", "mali", "< 52.0.0", "any",
	  "culls points and lines with the cull mode set by vkCmdSetCullMode (Arm errata SDEN-3735689)",
	  "ANGLE vk_renderer.cpp:6663", 192 },
	{ "primitiveRestartEnable", "warn", "mali", "*", "any", "breaks primitive restart",
	  "Dolphin DriverDetails.cpp:110", 195 },
	{ "primitiveRestartEnable", "warn", "qualcomm", "*", "any", "breaks primitive restart",
	  "Dolphin DriverDetails.cpp:152", 196 },
	{ "primitiveRestartEnable", "warn", "amd-proprietary", "*", "windows",
	  "resets the GPU with primitive restart on GCN 4", "Dolphin DriverDetails.cpp:108, VulkanContext.cpp:514", 197 },
	{ "VkViewport.minDepth", "warn", "qualcomm", "*", "any", "breaks a viewport whose minDepth is above its maxDepth",
	  "Dolphin DriverDetails.cpp:125; Eden's driver bug list:55", 198 },
	{ "VkViewport.minDepth", "warn", "anv", "*", "any", "breaks a viewport whose minDepth is above its maxDepth",
	  "Dolphin DriverDetails.cpp:122; Eden's driver bug list:55", 199 },
	{ "VkViewport.minDepth", "warn", "moltenvk", "*", "any", "breaks a viewport whose minDepth is above its maxDepth",
	  "Dolphin DriverDetails.cpp:127; Eden's driver bug list:55", 200 },
	{ "VK_FORMAT_D32_SFLOAT", "warn", "qualcomm", "*", "any", "leaves 32-bit float depth uncleared by a clear",
	  "Dolphin DriverDetails.cpp:120; Eden's driver bug list:37", 201 },
	{ "vkCmdClearAttachments", "warn", "nvidia", "*", "any",
	  "can lock the GPU up clearing part of a multisampled target, several clears in one command buffer",
	  "Dolphin DriverDetails.cpp:116; Eden's driver bug list:23", 202 },
	{ "vkCmdClearAttachments", "warn", "qualcomm", "< 512.762.12", "any",
	  "races clears inside a pass with the draws around them",
	  "ANGLE vk_renderer.cpp:6380, issuetracker.google.com 166809097", 203 },
	{ "VK_IMAGE_CREATE_CUBE_COMPATIBLE_BIT", "warn", "amd-proprietary", "*", "any",
	  "breaks cube compatible images on GCN 4 and older GPUs",
	  "Eden's driver bug list:11; Eden vulkan_device.cpp:615 (4dc69c06f7)", 208 },
	{ "vkCmdCopyImageToBuffer", "warn", "qualcomm", "*", "any",
	  "allocates a staging image for each copy from an optimally tiled image, which slows readbacks",
	  "Dolphin 81c817c54d (2022-09-23), DriverDetails.cpp:163; Eden's driver bug list:36", 216 },
	{ "VK_MEMORY_PROPERTY_HOST_CACHED_BIT", "warn", "mali", "*", "any",
	  "reads back through cached memory much slower than through coherent memory",
	  "Dolphin DriverDetails.cpp:130; Eden's driver bug list:43", 217 },
	{ "OpSRem", "off", "nvidia", ">= 620.85.2", "any",
	  "miscompiles 64-bit signed OpSRem as unsigned OpURem (RTX 4090, 621.01, Windows; RTX 3060 Ti, 620.85.02, Linux)",
	  "xspe #769", 0 },
	{ "VK_FORMAT_EAC_R11_SNORM_BLOCK", "off", "radv", "*", "any",
	  "emulates ETC2/EAC without the ES 3.0 C.1.7 base codeword -128 -> -127 clamp (Mesa vk_texcompress_etc2.c)",
	  "xspe #2236 (RADV with vk_require_etc2=true on Mesa 26.2.6)", 0 },
	{ "VK_FORMAT_EAC_R11G11_SNORM_BLOCK", "off", "radv", "*", "any",
	  "emulates ETC2/EAC without the ES 3.0 C.1.7 base codeword -128 -> -127 clamp (Mesa vk_texcompress_etc2.c)",
	  "xspe #2236 (RADV with vk_require_etc2=true on Mesa 26.2.6)", 0 },
	{ "VK_EXTERNAL_MEMORY_HANDLE_TYPE_HOST_ALLOCATION_BIT_EXT", "off", "radv", "*", "any",
	  "lists every buffer the device holds in each submission, and amdgpu looks up the pages of every user-pointer "
	  "buffer again at 6.4 us/MiB per submit",
	  "ScarletNX extension_bans.txt (seen 2026-11-14)", 176 },
	{ "VK_EXTERNAL_MEMORY_HANDLE_TYPE_HOST_ALLOCATION_BIT_EXT", "off", "amdvlk", "*", "any",
	  "runs on amdgpu, which looks up the pages of every user-pointer buffer in each submission again",
	  "ScarletNX extension_bans.txt (untested)", 177 },
	{ "VK_EXTERNAL_MEMORY_HANDLE_TYPE_HOST_ALLOCATION_BIT_EXT", "off", "amd-proprietary", "*", "linux",
	  "runs on amdgpu on Linux, which looks up the pages of every user-pointer buffer in each submission again",
	  "ScarletNX extension_bans.txt (untested)", 178 },
	{ "VK_EXT_vertex_input_dynamic_state", "off", "nvidia", "< 580.119.02", "any",
	  "breaks dynamic vertex input",
	  "Eden PR 3379 (9b1f6801a5, 2026-02-05)", 60 },
	{ "shaderDenormPreserveFloat16", "off", "nvidia", "*", "any",
	  "lets 16-bit DenormPreserve keep 32-bit denormals too, over 32-bit DenormFlushToZero",
	  "vkd3d-proton device.c:10180", 77 },
	{ "Location", "prefer", "nvidia", "*", "any",
	  "interpolates clipped-primitive fragment inputs with position precision, needing no varying pass",
	  "Eden PR 4575; ScarletNX 153da38c63 (2026-11-10)", 82 },
	{ "VK_KHR_present_id2", "off", "nvidia", "< 595.0.0", "any",
	  "hangs at first frames with present_id2 and present_wait2 (590.48, Smooth Motion)",
	  "DXVK dxvk_device_info.cpp:610, issue 5507", 100 },
	{ "VK_EXT_fragment_shader_interlock.fragmentShaderPixelInterlock", "prefer", "nvidia", "*", "any",
	  "runs a feedback draw's capture in an interlock faster than drawing twice (RTX 4090)",
	  "ScarletNX 242c613fe7 (2026-11-13)", 119 },
	{ "VK_EXT_descriptor_heap", "off", "nvidia", "< 595.84.0", "any",
	  "runs descriptor heaps slower than its later drivers do",
	  "DXVK dxvk_device_info.cpp:506 (b5fadf8e5a, 2026-06-18)", 127 },
	{ "VK_EXT_depth_clamp_control", "off", "nvidia", "*", "any",
	  "lists depthClampControl but gives no vkCmdSetDepthClampRangeEXT (620.70.06, 621.01)",
	  "ScarletNX #2280 (621.01 Windows, 620.70.06 Linux)", 166 },
};

/* the keys an "off" line can turn off with another plan left: the rest are said with "xspe has no
   other way yet" */
static const char *const vk_ban_avoidable[] = {
	"VK_KHR_push_descriptor", "VK_KHR_dynamic_rendering_local_read", "VK_EXT_depth_clip_control",
	"VK_EXT_custom_border_color", "VK_EXT_depth_clip_enable", "VK_EXT_provoking_vertex",
	"VK_EXT_color_write_enable", "VK_KHR_line_rasterization", "VK_EXT_line_rasterization",
	"vkCmdPushDescriptorSet", "OpSRem", "textureCompressionBC", "textureCompressionASTC_LDR",
	"textureCompressionETC2", "VK_FORMAT_EAC_R11_SNORM_BLOCK", "VK_FORMAT_EAC_R11G11_SNORM_BLOCK",
	"VK_EXTERNAL_MEMORY_HANDLE_TYPE_HOST_ALLOCATION_BIT_EXT",
	"VK_EXT_vertex_input_dynamic_state", "shaderDenormPreserveFloat16",
	"VK_KHR_present_id2", "VK_EXT_descriptor_heap", "VK_EXT_depth_clamp_control",
};

/* the table's driver names, by VkDriverId (ScarletNX's names) */
static const struct { uint32_t id; const char *name; } vk_ban_drivers[] = {
	{ 1, "amd-proprietary" }, { 2, "amdvlk" }, { 3, "radv" }, { 4, "nvidia" }, { 5, "intel-windows" },
	{ 6, "anv" }, { 7, "powervr" }, { 8, "qualcomm" }, { 9, "mali" }, { 10, "swiftshader" }, { 11, "ggp" },
	{ 12, "broadcom" }, { 13, "lavapipe" }, { 14, "moltenvk" }, { 15, "coreavi" }, { 16, "juice" },
	{ 17, "verisilicon" }, { 18, "turnip" }, { 19, "v3dv" }, { 20, "panvk" }, { 21, "samsung" },
	{ 22, "venus" }, { 23, "dozen" }, { 24, "nvk" }, { 25, "powervr-mesa" }, { 26, "honeykrisp" },
	{ 27, "vulkansc" }, { 28, "kosmickrisp" }, { 29, "gfxstream" }, { 30, "apesoft" },
};

/* a device as the table reads it */
struct vk_ban_device {
	uint32_t driver_id, driver_version;
	const char *system; /* linux, freebsd, windows, ... */
};

/* runtime device identity for comparing configure-time bans against the live driver */
struct vk_ban_runtime {
	struct vk_ban_device dev;
	uint32_t vendor_id, device_id;
	const char *driver_name; /* Vulkan VkPhysicalDeviceDriverProperties::driverName, or NULL */
};

/* configure-time driver identity and baked ban sets (generated in vklimits.h) */
struct vk_ban_build {
	uint32_t driver_id, driver_version, vendor_id, device_id;
	const char *driver_name, *version_text;
	const char *const *cfg_keys;
	unsigned n_cfg;
	const char *const *applied_keys;
	unsigned n_applied;
};

/* text (n bytes) as a version of driver id's numbering: 1 and *v, or 0 */
static int vk_ban_version(uint32_t id, const char *text, unsigned n, uint32_t *v)
{
	uint32_t part[4] = { 0, 0, 0, 0 }, parts = 0;
	unsigned at = 0;
	while (at < n && parts < 4) {
		uint32_t x = 0, digits = 0;
		while (at < n && text[at] >= '0' && text[at] <= '9' && digits < 10)
			x = x * 10 + (uint32_t)(text[at++] - '0'), digits++;
		if (!digits)
			return 0;
		part[parts++] = x;
		if (at < n && text[at] != '.')
			return 0;
		at++;
	}
	if (id == 4) { /* NVIDIA */
		if (parts < 2 || part[0] > 1023 || part[1] > 255 || part[2] > 255 || part[3] > 63)
			return 0;
		*v = part[0] << 22 | part[1] << 14 | part[2] << 6 | part[3];
	} else if (id == 5) { /* Intel's Windows driver: the last two of four */
		if (parts != 2 && parts != 4)
			return 0;
		*v = part[parts - 2] << 14 | (part[parts - 1] & 0x3fffu);
	} else if (id == 14) { /* MoltenVK */
		if (parts < 2 || parts > 3)
			return 0;
		*v = part[0] * 10000u + part[1] * 100u + part[2];
	} else {
		if (parts < 2 || parts > 3 || part[0] > 1023 || part[1] > 1023 || part[2] > 4095)
			return 0;
		*v = part[0] << 22 | part[1] << 12 | part[2];
	}
	return 1;
}

static uint32_t vk_ban_driver_id(const char *name)
{
	unsigned i;
	for (i = 0; i < sizeof vk_ban_drivers / sizeof vk_ban_drivers[0]; i++) {
		const char *a = vk_ban_drivers[i].name, *b = name;
		while (*a && *a == *b)
			a++, b++;
		if (!*a && !*b)
			return vk_ban_drivers[i].id;
	}
	return 0;
}

static inline const char *vk_ban_driver_name(uint32_t id)
{
	unsigned i;
	for (i = 0; i < sizeof vk_ban_drivers / sizeof vk_ban_drivers[0]; i++)
		if (vk_ban_drivers[i].id == id)
			return vk_ban_drivers[i].name;
	return NULL;
}

static inline void vk_ban_version_text(uint32_t id, uint32_t v, char *out, size_t cap)
{
	if (id == 4)
		snprintf(out, cap, "%u.%u.%02u", (unsigned)(v >> 22), (unsigned)(v >> 14 & 255u),
			(unsigned)(v >> 6 & 255u));
	else if (id == 5)
		snprintf(out, cap, "%u.%u", (unsigned)(v >> 14), (unsigned)(v & 0x3fffu));
	else if (id == 14)
		snprintf(out, cap, "%u.%u.%u", (unsigned)(v / 10000u), (unsigned)(v / 100u % 100u),
			(unsigned)(v % 100u));
	else
		snprintf(out, cap, "%u.%u.%u", (unsigned)(v >> 22), (unsigned)(v >> 12 & 1023u),
			(unsigned)(v & 4095u));
}

static inline void vk_ban_format_driver(char *out, size_t cap, uint32_t driver_id, uint32_t driver_version,
	uint32_t vendor_id, uint32_t device_id, const char *driver_name, const char *version_text)
{
	const char *name = vk_ban_driver_name(driver_id);
	char vbuf[32];
	size_t n;
	if (!name || !*name)
		name = (driver_name && *driver_name) ? driver_name : (driver_id ? "unknown" : "spec");
	if (!version_text || !*version_text) {
		if (driver_id || driver_version) {
			vk_ban_version_text(driver_id, driver_version, vbuf, sizeof vbuf);
			version_text = vbuf;
		} else {
			version_text = "";
		}
	}
	if (*version_text)
		n = (size_t)snprintf(out, cap, "%s %s", name, version_text);
	else
		n = (size_t)snprintf(out, cap, "%s", name);
	if ((vendor_id || device_id) && n < cap)
		snprintf(out + n, cap - n, " (%04x:%04x)", (unsigned)vendor_id, (unsigned)device_id);
}

/* 1 when the versions of line b (*, or bounds: < V, <= V, >= V, > V, one or two) hold for version v of
   driver id; -1 when they do not read */
static int vk_ban_versions_hold(uint32_t id, const char *text, uint32_t v)
{
	unsigned at = 0;
	if (text[0] == '*' && !text[1])
		return 1;
	while (text[at]) {
		int lt = 0, eq = 0;
		unsigned start;
		uint32_t bound;
		while (text[at] == ' ')
			at++;
		if (text[at] == '<')
			lt = 1, at++;
		else if (text[at] == '>')
			at++;
		else
			return -1;
		if (text[at] == '=')
			eq = 1, at++;
		while (text[at] == ' ')
			at++;
		start = at;
		while (text[at] && text[at] != ' ')
			at++;
		if (!vk_ban_version(id, text + start, at - start, &bound))
			return -1;
		if (lt ? (eq ? v > bound : v >= bound) : (eq ? v < bound : v <= bound))
			return 0;
	}
	return 1;
}

/* 1 when the systems of a line (any, or a list) name the system s */
static int vk_ban_system_holds(const char *text, const char *s)
{
	unsigned at = 0, n = 0;
	if (text[0] == 'a' && text[1] == 'n' && text[2] == 'y' && !text[3])
		return 1;
	while (s[n])
		n++;
	while (text[at]) {
		unsigned start;
		while (text[at] == ' ' || text[at] == ',')
			at++;
		start = at;
		while (text[at] && text[at] != ',' && text[at] != ' ')
			at++;
		if (at - start == n) {
			unsigned i = 0;
			while (i < n && text[start + i] == s[i])
				i++;
			if (i == n)
				return 1;
		}
	}
	return 0;
}

/* 1 when line b holds for device d, 0 when not, -1 when the line does not read */
static int vk_ban_holds(const struct vk_ban *b, const struct vk_ban_device *d)
{
	uint32_t id = vk_ban_driver_id(b->driver);
	if (!id)
		return -1;
	if (id != d->driver_id || !vk_ban_system_holds(b->system, d->system))
		return 0;
	return vk_ban_versions_hold(id, b->versions, d->driver_version);
}

/* Check configure-time bans applied at build time against the live device's driver; report each mismatch on out. */
static inline unsigned vk_bans_check(const struct vk_ban_build *b, const struct vk_ban_runtime *rt, FILE *out)
{
	char build_str[128], rt_str[128];
	unsigned ci, mismatches = 0;
	if (!b->n_cfg)
		return 0;
	vk_ban_format_driver(build_str, sizeof build_str, b->driver_id, b->driver_version, b->vendor_id, b->device_id,
		b->driver_name, b->version_text);
	vk_ban_format_driver(rt_str, sizeof rt_str, rt->dev.driver_id, rt->dev.driver_version, rt->vendor_id,
		rt->device_id, rt->driver_name, NULL);
	for (ci = 0; ci < b->n_cfg; ci++) {
		const char *key = b->cfg_keys[ci];
		unsigned i;
		int build_applied = 0, rt_needs = 0;
		for (i = 0; i < b->n_applied; i++) {
			if (strcmp(b->applied_keys[i], key) == 0) {
				build_applied = 1;
				break;
			}
		}
		for (i = 0; i < sizeof vk_bans / sizeof vk_bans[0]; i++) {
			if (strcmp(vk_bans[i].key, key) == 0 && strcmp(vk_bans[i].action, "off") == 0 &&
			    vk_ban_holds(&vk_bans[i], &rt->dev) == 1) {
				rt_needs = 1;
				break;
			}
		}
		if (build_applied && !rt_needs) {
			mismatches++;
			if (out)
				fprintf(out,
					"present: driver ban mismatch: %s was applied by build (%s), not needed by this driver (%s)\n",
					key, build_str, rt_str);
		} else if (!build_applied && rt_needs) {
			mismatches++;
			if (out)
				fprintf(out,
					"present: driver ban mismatch: %s is needed by this driver (%s), not applied by build (%s)\n",
					key, rt_str, build_str);
		}
	}
	return mismatches;
}

#endif
