/* pipeline_records.c - pipeline recording and standalone replay test ([SCARLETNX] tests/vulkan_pipeline_records.inc).
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Copyright 2026 the ScarletNX contributors
 */
#if !defined(_WIN32) && !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <vulkan/vulkan.h>

#include "vulkan.h"
#include "pipeline_record.h"
#include "pipeline_record_fs.h"

/* Stubs for generated-C symbols referenced by present.c (unused in this test). */
uint8_t *CTIL_N(mem) = NULL;
void CTIL_N(trap)(const char *what, const char *where)
{
	fprintf(stderr, "trap: %s at %s\n", what, where);
	abort();
}
const uint8_t *CTIL_N(mem_span)(uint32_t ea, uint32_t bytes) { (void)ea; (void)bytes; return NULL; }
void CTIL_N(mem_copy_from)(void *dst, uint32_t ea, uint32_t bytes) { (void)dst; (void)ea; (void)bytes; }
void CTIL_N(mem_copy_to)(uint32_t ea, const void *src, uint32_t bytes) { (void)ea; (void)src; (void)bytes; }
uint16_t CTIL_N(host_mem_read16)(uint32_t ea) { (void)ea; return 0; }
uint32_t CTIL_N(host_mem_read32)(uint32_t ea) { (void)ea; return 0; }

#define CHECK(cond) do { \
	if (!(cond)) { \
		fprintf(stderr, "FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond); \
		return 1; \
	} \
} while (0)

static void set_env_var(const char *name, const char *val)
{
#ifdef _WIN32
	SetEnvironmentVariableA(name, val);
	if (val) {
		char *s = (char *)malloc(strlen(name) + strlen(val) + 2);
		sprintf(s, "%s=%s", name, val);
		_putenv(s);
		free(s);
	} else {
		char *s = (char *)malloc(strlen(name) + 2);
		sprintf(s, "%s=", name);
		_putenv(s);
		free(s);
	}
#else
	if (val)
		setenv(name, val, 1);
	else
		unsetenv(name);
#endif
}

/* Valid SPIR-V 1.0 vertex shader (gl_Position = vec4(0, 0, 0, 1)). */
static const uint32_t min_vs_spv[] = {
	0x07230203u, 0x00010000u, 0x0008000bu, 0x00000015u, 0x00000000u, 0x00020011u, 0x00000001u, 0x0006000bu,
	0x00000001u, 0x4c534c47u, 0x6474732eu, 0x3035342eu, 0x00000000u, 0x0003000eu, 0x00000000u, 0x00000001u,
	0x0006000fu, 0x00000000u, 0x00000004u, 0x6e69616du, 0x00000000u, 0x0000000du, 0x00030003u, 0x00000002u,
	0x000001c2u, 0x00040005u, 0x00000004u, 0x6e69616du, 0x00000000u, 0x00060005u, 0x0000000bu, 0x505f6c67u,
	0x65567265u, 0x78657472u, 0x00000000u, 0x00060006u, 0x0000000bu, 0x00000000u, 0x505f6c67u, 0x7469736fu,
	0x006e6f69u, 0x00070006u, 0x0000000bu, 0x00000001u, 0x505f6c67u, 0x746e696fu, 0x657a6953u, 0x00000000u,
	0x00070006u, 0x0000000bu, 0x00000002u, 0x435f6c67u, 0x4470696cu, 0x61747369u, 0x0065636eu, 0x00070006u,
	0x0000000bu, 0x00000003u, 0x435f6c67u, 0x446c6c75u, 0x61747369u, 0x0065636eu, 0x00030005u, 0x0000000du,
	0x00000000u, 0x00030047u, 0x0000000bu, 0x00000002u, 0x00050048u, 0x0000000bu, 0x00000000u, 0x0000000bu,
	0x00000000u, 0x00050048u, 0x0000000bu, 0x00000001u, 0x0000000bu, 0x00000001u, 0x00050048u, 0x0000000bu,
	0x00000002u, 0x0000000bu, 0x00000003u, 0x00050048u, 0x0000000bu, 0x00000003u, 0x0000000bu, 0x00000004u,
	0x00020013u, 0x00000002u, 0x00030021u, 0x00000003u, 0x00000002u, 0x00030016u, 0x00000006u, 0x00000020u,
	0x00040017u, 0x00000007u, 0x00000006u, 0x00000004u, 0x00040015u, 0x00000008u, 0x00000020u, 0x00000000u,
	0x0004002bu, 0x00000008u, 0x00000009u, 0x00000001u, 0x0004001cu, 0x0000000au, 0x00000006u, 0x00000009u,
	0x0006001eu, 0x0000000bu, 0x00000007u, 0x00000006u, 0x0000000au, 0x0000000au, 0x00040020u, 0x0000000cu,
	0x00000003u, 0x0000000bu, 0x0004003bu, 0x0000000cu, 0x0000000du, 0x00000003u, 0x00040015u, 0x0000000eu,
	0x00000020u, 0x00000001u, 0x0004002bu, 0x0000000eu, 0x0000000fu, 0x00000000u, 0x0004002bu, 0x00000006u,
	0x00000010u, 0x00000000u, 0x0004002bu, 0x00000006u, 0x00000011u, 0x3f800000u, 0x0007002cu, 0x00000007u,
	0x00000012u, 0x00000010u, 0x00000010u, 0x00000010u, 0x00000011u, 0x00040020u, 0x00000013u, 0x00000003u,
	0x00000007u, 0x00050036u, 0x00000002u, 0x00000004u, 0x00000000u, 0x00000003u, 0x000200f8u, 0x00000005u,
	0x00050041u, 0x00000013u, 0x00000014u, 0x0000000du, 0x0000000fu, 0x0003003eu, 0x00000014u, 0x00000012u,
	0x000100fdu, 0x00010038u
};

/* Valid SPIR-V 1.0 fragment shader (location 0 out vec4 = vec4(1, 0, 0, 1)). */
static const uint32_t min_fs_spv[] = {
	0x07230203u, 0x00010000u, 0x0008000bu, 0x0000000du, 0x00000000u, 0x00020011u, 0x00000001u, 0x0006000bu,
	0x00000001u, 0x4c534c47u, 0x6474732eu, 0x3035342eu, 0x00000000u, 0x0003000eu, 0x00000000u, 0x00000001u,
	0x0006000fu, 0x00000004u, 0x00000004u, 0x6e69616du, 0x00000000u, 0x00000009u, 0x00030010u, 0x00000004u,
	0x00000007u, 0x00030003u, 0x00000002u, 0x000001c2u, 0x00040005u, 0x00000004u, 0x6e69616du, 0x00000000u,
	0x00030005u, 0x00000009u, 0x00000063u, 0x00040047u, 0x00000009u, 0x0000001eu, 0x00000000u, 0x00020013u,
	0x00000002u, 0x00030021u, 0x00000003u, 0x00000002u, 0x00030016u, 0x00000006u, 0x00000020u, 0x00040017u,
	0x00000007u, 0x00000006u, 0x00000004u, 0x00040020u, 0x00000008u, 0x00000003u, 0x00000007u, 0x0004003bu,
	0x00000008u, 0x00000009u, 0x00000003u, 0x0004002bu, 0x00000006u, 0x0000000au, 0x3f800000u, 0x0004002bu,
	0x00000006u, 0x0000000bu, 0x00000000u, 0x0007002cu, 0x00000007u, 0x0000000cu, 0x0000000au, 0x0000000bu,
	0x0000000bu, 0x0000000au, 0x00050036u, 0x00000002u, 0x00000004u, 0x00000000u, 0x00000003u, 0x000200f8u,
	0x00000005u, 0x0003003eu, 0x00000009u, 0x0000000cu, 0x000100fdu, 0x00010038u
};

static struct {
	int calls;
	int saw_pipeline_txt;
	char folder[1200];
} g_fail_hook;

static VkResult VKAPI_CALL failing_make(VkDevice dev, VkPipelineCache cache, uint32_t count,
	const VkGraphicsPipelineCreateInfo *infos, const VkAllocationCallbacks *alloc, VkPipeline *out)
{
	uint32_t i;
	const char *folder;
	char *txt;
	(void)dev;
	(void)cache;
	(void)infos;
	(void)alloc;
	g_fail_hook.calls++;
	folder = CTIL_N(vk_record_last_folder)();
	snprintf(g_fail_hook.folder, sizeof g_fail_hook.folder, "%s", folder ? folder : "");
	txt = g_fail_hook.folder[0] ? rec_path_join(g_fail_hook.folder, "pipeline.txt") : NULL;
	g_fail_hook.saw_pipeline_txt = txt && rec_is_file(txt);
	free(txt);
	for (i = 0; i < count; i++)
		out[i] = VK_NULL_HANDLE;
	return VK_ERROR_OUT_OF_DEVICE_MEMORY;
}

/* a successful driver that puts a link to OUTSIDE in the pipeline's record folder first: the folder's removal
 * must take the link and leave what it points at */
static char g_outside[1200];
static VkResult VKAPI_CALL linking_make(VkDevice dev, VkPipelineCache cache, uint32_t count,
	const VkGraphicsPipelineCreateInfo *infos, const VkAllocationCallbacks *alloc, VkPipeline *out)
{
	uint32_t i;
	(void)dev;
	(void)cache;
	(void)infos;
	(void)alloc;
#ifndef _WIN32
	{
		char *link = rec_path_join(CTIL_N(vk_record_last_folder)(), "outside");
		if (!link || symlink(g_outside, link) != 0)
			fprintf(stderr, "linking_make: no link in %s\n", CTIL_N(vk_record_last_folder)());
		free(link);
	}
#endif
	for (i = 0; i < count; i++)
		out[i] = VK_NULL_HANDLE;
	return VK_SUCCESS;
}

/* a successful driver that makes nothing, for the records that cannot be written */
static VkResult VKAPI_CALL ok_make(VkDevice dev, VkPipelineCache cache, uint32_t count,
	const VkGraphicsPipelineCreateInfo *infos, const VkAllocationCallbacks *alloc, VkPipeline *out)
{
	uint32_t i;
	(void)dev;
	(void)cache;
	(void)infos;
	(void)alloc;
	for (i = 0; i < count; i++)
		out[i] = VK_NULL_HANDLE;
	return VK_SUCCESS;
}

static int has_file(const char *dir, const char *name)
{
	char *p = rec_path_join(dir, name);
	int ok = p && rec_is_file(p);
	free(p);
	return ok;
}

int main(int argc, char **argv)
{
	const char *rec_dir;
	char *off_dir, *dev_txt, *bad_dir, *bad_dev, *bad_pipe;
	uint64_t dev_u64, layout_u64;
	VkShaderModule vs = VK_NULL_HANDLE, fs = VK_NULL_HANDLE;
	VkSampler sampler = VK_NULL_HANDLE;
	VkShaderModuleCreateInfo smi;
	VkSamplerCreateInfo sci;
	VkPipelineShaderStageCreateInfo stages[2];
	VkPipelineVertexInputStateCreateInfo vi;
	VkPipelineInputAssemblyStateCreateInfo ia;
	VkPipelineViewportStateCreateInfo vp;
	VkPipelineRasterizationStateCreateInfo rs;
	VkPipelineMultisampleStateCreateInfo ms;
	VkPipelineDepthStencilStateCreateInfo ds;
	VkPipelineColorBlendAttachmentState att;
	VkPipelineColorBlendStateCreateInfo cb;
	VkDynamicState dyn[2];
	VkPipelineDynamicStateCreateInfo dy;
	VkFormat color_fmt = VK_FORMAT_R8G8B8A8_UNORM;
	VkPipelineRenderingCreateInfo ri;
	VkGraphicsPipelineCreateInfo gi;
	VkSampleMask sample_mask = 0xffffffffu;
	VkPipeline pipe = VK_NULL_HANDLE, pipe2 = VK_NULL_HANDLE;
	int32_t r;
	VkResult made = VK_ERROR_UNKNOWN;
	char why[1024];
	char vs_spv[40], fs_spv[40];
	char made_folder[1200];
	const char *bad_text;
	char warn_dir[1200], keep[1240];
	char *too_long;
	int k;

	if (argc < 2) {
		fprintf(stderr, "usage: pipeline_records OUT_DIR\n");
		return 2;
	}
	rec_dir = argv[1];
	rec_remove_tree(rec_dir);
	snprintf(warn_dir, sizeof warn_dir, "%s-warn", rec_dir);
	snprintf(g_outside, sizeof g_outside, "%s-outside", rec_dir);
	snprintf(keep, sizeof keep, "%s/keep.txt", g_outside);
	remove(warn_dir);
	rec_remove_tree(g_outside);

	/* 0. A folder name past what the recorder keeps is refused, never cut: short parts, so that the
	 *    system would make every one of them and only the recorder's size stands in the way. */
	too_long = (char *)malloc(1400);
	CHECK(too_long != NULL);
	k = snprintf(too_long, 1400, "%s/deep", rec_dir);
	while (k > 0 && k < 1100)
		k += snprintf(too_long + k, (size_t)(1400 - k), "/d123456");
	CHECK(CTIL_N(vk_record_start)(too_long) == -1);
	free(too_long);

	/* 1. Off mode: unset env var produces zero files. */
	off_dir = rec_path_join(rec_dir, "off_check");
	CHECK(off_dir != NULL);
	set_env_var(CTIL_ENV("VK_PIPELINE_RECORDS"), NULL);
	r = CTIL_N(host_vkp_open)(64, 64, 2);
	if (r < 0) {
		printf("SKIP: no Vulkan device (open=%d)\n", (int)r);
		free(off_dir);
		return 0;
	}
	dev_txt = rec_path_join(off_dir, "device.txt");
	CHECK(dev_txt && !rec_is_file(dev_txt));
	free(dev_txt);
	free(off_dir);
	CHECK(!rec_is_dir(rec_dir));
	CTIL_N(host_vkp_close)();

	/* 2. On mode: KIT_VK_PIPELINE_RECORDS=rec_dir writes device.txt, spirv spv, and records pipelines. */
	set_env_var(CTIL_ENV("VK_PIPELINE_RECORDS"), rec_dir);
	r = CTIL_N(host_vkp_open)(64, 64, 2);
	CHECK(r == 0);
	CHECK(has_file(rec_dir, "device.txt"));

	dev_u64 = CTIL_N(host_vkp_device)();
	layout_u64 = CTIL_N(host_vkp_pipeline_layout)();
	CHECK(dev_u64 != 0 && layout_u64 != 0);

	memset(&smi, 0, sizeof smi);
	smi.sType = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO;
	smi.codeSize = sizeof min_vs_spv;
	smi.pCode = min_vs_spv;
	CHECK(CTIL_N(host_vk_create_shader_module)(dev_u64, (uint64_t)(uintptr_t)&smi, 0,
		(uint64_t)(uintptr_t)&vs) == VK_SUCCESS);

	smi.codeSize = sizeof min_fs_spv;
	smi.pCode = min_fs_spv;
	CHECK(CTIL_N(host_vk_create_shader_module)(dev_u64, (uint64_t)(uintptr_t)&smi, 0,
		(uint64_t)(uintptr_t)&fs) == VK_SUCCESS);

	memset(&sci, 0, sizeof sci);
	sci.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
	sci.magFilter = VK_FILTER_LINEAR;
	sci.minFilter = VK_FILTER_LINEAR;
	sci.maxLod = 1.0f;
	CHECK(CTIL_N(host_vk_create_sampler)(dev_u64, (uint64_t)(uintptr_t)&sci, 0,
		(uint64_t)(uintptr_t)&sampler) == VK_SUCCESS);

	memset(stages, 0, sizeof stages);
	stages[0].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
	stages[0].stage = VK_SHADER_STAGE_VERTEX_BIT;
	stages[0].module = vs;
	stages[0].pName = "main";
	stages[1].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
	stages[1].stage = VK_SHADER_STAGE_FRAGMENT_BIT;
	stages[1].module = fs;
	stages[1].pName = "main";

	memset(&vi, 0, sizeof vi);
	vi.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;
	memset(&ia, 0, sizeof ia);
	ia.sType = VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO;
	ia.topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;
	memset(&vp, 0, sizeof vp);
	vp.sType = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO;
	vp.viewportCount = 1;
	vp.scissorCount = 1;
	memset(&rs, 0, sizeof rs);
	rs.sType = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO;
	rs.polygonMode = VK_POLYGON_MODE_FILL;
	rs.lineWidth = 1.0f;
	memset(&ms, 0, sizeof ms);
	ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
	ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;
	ms.pSampleMask = &sample_mask;
	memset(&ds, 0, sizeof ds);
	ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
	memset(&att, 0, sizeof att);
	att.colorWriteMask = 0xf;
	memset(&cb, 0, sizeof cb);
	cb.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
	cb.attachmentCount = 1;
	cb.pAttachments = &att;
	cb.blendConstants[0] = 0.5f;
	cb.blendConstants[3] = 1.0f;
	dyn[0] = VK_DYNAMIC_STATE_VIEWPORT;
	dyn[1] = VK_DYNAMIC_STATE_SCISSOR;
	memset(&dy, 0, sizeof dy);
	dy.sType = VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO;
	dy.dynamicStateCount = 2;
	dy.pDynamicStates = dyn;
	memset(&ri, 0, sizeof ri);
	ri.sType = VK_STRUCTURE_TYPE_PIPELINE_RENDERING_CREATE_INFO;
	ri.colorAttachmentCount = 1;
	ri.pColorAttachmentFormats = &color_fmt;

	memset(&gi, 0, sizeof gi);
	gi.sType = VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO;
	gi.pNext = &ri;
	gi.stageCount = 2;
	gi.pStages = stages;
	gi.pVertexInputState = &vi;
	gi.pInputAssemblyState = &ia;
	gi.pViewportState = &vp;
	gi.pRasterizationState = &rs;
	gi.pMultisampleState = &ms;
	gi.pDepthStencilState = &ds;
	gi.pColorBlendState = &cb;
	gi.pDynamicState = &dy;
	gi.layout = (VkPipelineLayout)(uintptr_t)layout_u64;
	gi.basePipelineIndex = -1;

	/* 3. Failing driver: pipeline.txt written BEFORE driver call, kept whole with device.txt + .spv on error. */
	CTIL_N(vk_record_inner)(failing_make);
	r = CTIL_N(host_vk_create_graphics_pipelines)(dev_u64, 0, 1, (uint64_t)(uintptr_t)&gi, 0,
		(uint64_t)(uintptr_t)&pipe);
	CTIL_N(vk_record_inner)(NULL);
	CHECK(r == VK_ERROR_OUT_OF_DEVICE_MEMORY);
	CHECK(g_fail_hook.calls == 1 && pipe == VK_NULL_HANDLE);
	CHECK(g_fail_hook.saw_pipeline_txt);

	snprintf(vs_spv, sizeof vs_spv, "%016llx.spv",
		(unsigned long long)rec_fnv1a(REC_FNV_BASIS, min_vs_spv, sizeof min_vs_spv));
	snprintf(fs_spv, sizeof fs_spv, "%016llx.spv",
		(unsigned long long)rec_fnv1a(REC_FNV_BASIS, min_fs_spv, sizeof min_fs_spv));
	CHECK(has_file(g_fail_hook.folder, "pipeline.txt"));
	CHECK(has_file(g_fail_hook.folder, "device.txt"));
	CHECK(has_file(g_fail_hook.folder, vs_spv));
	CHECK(has_file(g_fail_hook.folder, fs_spv));

	/* 4. Standalone replay of the kept failure record succeeds on the live GPU. */
	CHECK(vk_pipeline_replay(VK_NULL_HANDLE, g_fail_hook.folder, &made, why, sizeof why) == 0);
	CHECK(made == VK_SUCCESS);

	/* 5. Unrecorded pNext refusal check in replay. */
	bad_dir = rec_path_join(rec_dir, "bad_unrecorded");
	CHECK(bad_dir && rec_mkdirs(bad_dir) == 0);
	bad_dev = rec_path_join(bad_dir, "device.txt");
	bad_pipe = rec_path_join(bad_dir, "pipeline.txt");
	dev_txt = rec_path_join(rec_dir, "device.txt");
	CHECK(bad_dev && bad_pipe && dev_txt);
	CHECK(rec_copy_file(dev_txt, bad_dev) == 0);
	free(dev_txt);
	bad_text = "pipelines 1\nVkGraphicsPipelineCreateInfo {\n next unrecorded 999999\n}\n";
	CHECK(rec_write_replace(bad_pipe, bad_text, strlen(bad_text), why, sizeof why) == 0);
	CHECK(vk_pipeline_replay(VK_NULL_HANDLE, bad_dir, &made, why, sizeof why) == -1);
	CHECK(strstr(why, "unrecorded") != NULL || strstr(why, "does not know") != NULL);
	free(bad_dev);
	free(bad_pipe);
	free(bad_dir);

	/* 6. Real driver success deletes the temporary record folder cleanly. */
	r = CTIL_N(host_vk_create_graphics_pipelines)(dev_u64, 0, 1, (uint64_t)(uintptr_t)&gi, 0,
		(uint64_t)(uintptr_t)&pipe);
	CHECK(r == VK_SUCCESS && pipe != VK_NULL_HANDLE);
	snprintf(made_folder, sizeof made_folder, "%s", CTIL_N(vk_record_last_folder)());
	CHECK(made_folder[0] != '\0' && !rec_is_dir(made_folder));

	/* 7. A link in a record folder is removed with it, and what it points at stays. */
#ifndef _WIN32
	CHECK(rec_mkdirs(g_outside) == 0 && rec_write_replace(keep, "keep\n", 5, why, sizeof why) == 0);
	CTIL_N(vk_record_inner)(linking_make);
	r = CTIL_N(host_vk_create_graphics_pipelines)(dev_u64, 0, 1, (uint64_t)(uintptr_t)&gi, 0,
		(uint64_t)(uintptr_t)&pipe2);
	CTIL_N(vk_record_inner)(NULL);
	CHECK(r == VK_SUCCESS);
	CHECK(!rec_is_dir(CTIL_N(vk_record_last_folder)()));
	CHECK(rec_is_file(keep));
	rec_remove_tree(g_outside);
#endif

	/* 8. Records that cannot be written: the first 16 are said one by one, the rest counted at the stop
	 *    (pipeline_records.cmake counts the lines). The folder is a file once the recorder has started. */
	CTIL_N(vk_record_stop)();
	CHECK(CTIL_N(vk_record_start)(warn_dir) == 0);
	rec_remove_tree(warn_dir);
	CHECK(rec_write_replace(warn_dir, "x", 1, why, sizeof why) == 0);
	CTIL_N(vk_record_inner)(ok_make);
	for (k = 0; k < 20; k++)
		CHECK(CTIL_N(host_vk_create_graphics_pipelines)(dev_u64, 0, 1, (uint64_t)(uintptr_t)&gi, 0,
			(uint64_t)(uintptr_t)&pipe2) == VK_SUCCESS);
	CTIL_N(vk_record_inner)(NULL);
	CTIL_N(vk_record_stop)();
	remove(warn_dir);

	CTIL_N(host_vk_destroy_pipeline)(dev_u64, (uint64_t)(uintptr_t)pipe, 0);
	CTIL_N(host_vk_destroy_sampler)(dev_u64, (uint64_t)(uintptr_t)sampler, 0);
	CTIL_N(host_vk_destroy_shader_module)(dev_u64, (uint64_t)(uintptr_t)vs, 0);
	CTIL_N(host_vk_destroy_shader_module)(dev_u64, (uint64_t)(uintptr_t)fs, 0);
	CTIL_N(host_vkp_close)();
	set_env_var(CTIL_ENV("VK_PIPELINE_RECORDS"), NULL);

	printf("pipeline_records ok\n");
	return 0;
}
