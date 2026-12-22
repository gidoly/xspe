/* pipeline_record_format.inc - field/struct tables shared by recorder and replay ([SCARLETNX] src/nx/gpu/vk/pipeline_record_format.inc).
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Copyright 2026 the ScarletNX contributors
 */
#include <stddef.h>
#include <stdint.h>
#include <string.h>

enum {
	RK_U16,        /* uint16_t (e.g. lineStipplePattern) */
	RK_U32,        /* uint32_t, enum, flags, VkBool32 */
	RK_I32,        /* int32_t */
	RK_F32,        /* float, "%.9g" round-trip */
	RK_U64,        /* uint64_t (VkPipelineCreateFlags2) */
	RK_SIZE,       /* size_t */
	RK_STR,        /* const char *, rest of line; "-" for NULL */
	RK_F32N,       /* float[n] */
	RK_U32N,       /* uint32_t[n] */
	RK_SUB,        /* inline sub-struct, desc */
	RK_NEXT,       /* pNext chain */
	RK_PTR,        /* pointer to one desc, "-" for NULL */
	RK_ARR,        /* count (uint32_t at off2) desc structs */
	RK_U32S,       /* count (uint32_t at off2) uint32_t values */
	RK_F32S,       /* count (uint32_t at off2) float values */
	RK_BYTES,      /* count (size_t at off2) bytes in hex */
	RK_STRS,       /* count (uint32_t at off2) strings, one per line */
	RK_MODULE,     /* VkShaderModule by SPIR-V hash; "-" for none */
	RK_CODE,       /* SPIR-V of size_t bytes at off2, by hash */
	RK_LAYOUT,     /* VkPipelineLayout create info block */
	RK_SETLAYOUTS, /* count (uint32_t at off2) VkDescriptorSetLayouts */
	RK_SAMPLERS,   /* count (uint32_t at off2) immutable samplers; "-" for NULL */
	RK_LIBS,       /* count (uint32_t at off2) pipeline libraries */
	RK_NULLH,      /* handle kept only as none ("-"), else unrecorded */
	RK_FEATS,      /* VkBool32s from off to struct end */
	RK_MASK,       /* pSampleMask words for samples at off2 */
	RK_FEEDBACK1,  /* output-only VkPipelineCreationFeedback pointer */
	RK_FEEDBACKN   /* output-only VkPipelineCreationFeedback array */
};

typedef struct RecDesc RecDesc;
typedef struct {
	const char *name;
	unsigned char kind;
	unsigned char n;
	unsigned short off;
	unsigned short off2;
	const RecDesc *desc;
} RecField;

struct RecDesc {
	const char *name;
	VkStructureType stype;
	unsigned short size;
	unsigned char count;
	const RecField *fields;
};

#define RF(T, m, k)       {#m, k, 0, (unsigned short)offsetof(T, m), 0, NULL}
#define RFN(T, m, k, len) {#m, k, len, (unsigned short)offsetof(T, m), 0, NULL}
#define RFC(T, m, c, k)   {#m, k, 0, (unsigned short)offsetof(T, m), (unsigned short)offsetof(T, c), NULL}
#define RFD(T, m, k, d)   {#m, k, 0, (unsigned short)offsetof(T, m), 0, &d}
#define RFCD(T, m, c, d)  {#m, RK_ARR, 0, (unsigned short)offsetof(T, m), (unsigned short)offsetof(T, c), &d}
#define RNEXT(T)          {"next", RK_NEXT, 0, (unsigned short)offsetof(T, pNext), 0, NULL}
#define RDESC(T, st, f)   {#T, st, (unsigned short)sizeof(T), (unsigned char)(sizeof f / sizeof *f), f}

/* ---- structures without sType ---- */
static const RecField f_spec_entry[] = {
	RF(VkSpecializationMapEntry, constantID, RK_U32),
	RF(VkSpecializationMapEntry, offset, RK_U32),
	RF(VkSpecializationMapEntry, size, RK_SIZE)
};
static const RecDesc d_spec_entry = RDESC(VkSpecializationMapEntry, 0, f_spec_entry);

static const RecField f_spec[] = {
	RFCD(VkSpecializationInfo, pMapEntries, mapEntryCount, d_spec_entry),
	RFC(VkSpecializationInfo, pData, dataSize, RK_BYTES)
};
static const RecDesc d_spec = RDESC(VkSpecializationInfo, 0, f_spec);

static const RecField f_vbinding[] = {
	RF(VkVertexInputBindingDescription, binding, RK_U32),
	RF(VkVertexInputBindingDescription, stride, RK_U32),
	RF(VkVertexInputBindingDescription, inputRate, RK_U32)
};
static const RecDesc d_vbinding = RDESC(VkVertexInputBindingDescription, 0, f_vbinding);

static const RecField f_vattr[] = {
	RF(VkVertexInputAttributeDescription, location, RK_U32),
	RF(VkVertexInputAttributeDescription, binding, RK_U32),
	RF(VkVertexInputAttributeDescription, format, RK_U32),
	RF(VkVertexInputAttributeDescription, offset, RK_U32)
};
static const RecDesc d_vattr = RDESC(VkVertexInputAttributeDescription, 0, f_vattr);

static const RecField f_viewport[] = {
	RF(VkViewport, x, RK_F32),
	RF(VkViewport, y, RK_F32),
	RF(VkViewport, width, RK_F32),
	RF(VkViewport, height, RK_F32),
	RF(VkViewport, minDepth, RK_F32),
	RF(VkViewport, maxDepth, RK_F32)
};
static const RecDesc d_viewport = RDESC(VkViewport, 0, f_viewport);

static const RecField f_rect[] = {
	RF(VkRect2D, offset.x, RK_I32),
	RF(VkRect2D, offset.y, RK_I32),
	RF(VkRect2D, extent.width, RK_U32),
	RF(VkRect2D, extent.height, RK_U32)
};
static const RecDesc d_rect = RDESC(VkRect2D, 0, f_rect);

static const RecField f_stencil[] = {
	RF(VkStencilOpState, failOp, RK_U32),
	RF(VkStencilOpState, passOp, RK_U32),
	RF(VkStencilOpState, depthFailOp, RK_U32),
	RF(VkStencilOpState, compareOp, RK_U32),
	RF(VkStencilOpState, compareMask, RK_U32),
	RF(VkStencilOpState, writeMask, RK_U32),
	RF(VkStencilOpState, reference, RK_U32)
};
static const RecDesc d_stencil = RDESC(VkStencilOpState, 0, f_stencil);

static const RecField f_blend[] = {
	RF(VkPipelineColorBlendAttachmentState, blendEnable, RK_U32),
	RF(VkPipelineColorBlendAttachmentState, srcColorBlendFactor, RK_U32),
	RF(VkPipelineColorBlendAttachmentState, dstColorBlendFactor, RK_U32),
	RF(VkPipelineColorBlendAttachmentState, colorBlendOp, RK_U32),
	RF(VkPipelineColorBlendAttachmentState, srcAlphaBlendFactor, RK_U32),
	RF(VkPipelineColorBlendAttachmentState, dstAlphaBlendFactor, RK_U32),
	RF(VkPipelineColorBlendAttachmentState, alphaBlendOp, RK_U32),
	RF(VkPipelineColorBlendAttachmentState, colorWriteMask, RK_U32)
};
static const RecDesc d_blend = RDESC(VkPipelineColorBlendAttachmentState, 0, f_blend);

static const RecField f_push[] = {
	RF(VkPushConstantRange, stageFlags, RK_U32),
	RF(VkPushConstantRange, offset, RK_U32),
	RF(VkPushConstantRange, size, RK_U32)
};
static const RecDesc d_push = RDESC(VkPushConstantRange, 0, f_push);

static const RecField f_set_binding[] = {
	RF(VkDescriptorSetLayoutBinding, binding, RK_U32),
	RF(VkDescriptorSetLayoutBinding, descriptorType, RK_U32),
	RF(VkDescriptorSetLayoutBinding, descriptorCount, RK_U32),
	RF(VkDescriptorSetLayoutBinding, stageFlags, RK_U32),
	RFC(VkDescriptorSetLayoutBinding, pImmutableSamplers, descriptorCount, RK_SAMPLERS)
};
static const RecDesc d_set_binding = RDESC(VkDescriptorSetLayoutBinding, 0, f_set_binding);

#ifdef VK_EXT_sample_locations
static const RecField f_location[] = {
	RF(VkSampleLocationEXT, x, RK_F32),
	RF(VkSampleLocationEXT, y, RK_F32)
};
static const RecDesc d_location = RDESC(VkSampleLocationEXT, 0, f_location);
#endif

#ifdef VK_EXT_vertex_attribute_divisor
static const RecField f_divisor[] = {
	RF(VkVertexInputBindingDivisorDescriptionEXT, binding, RK_U32),
	RF(VkVertexInputBindingDivisorDescriptionEXT, divisor, RK_U32)
};
static const RecDesc d_divisor = RDESC(VkVertexInputBindingDivisorDescriptionEXT, 0, f_divisor);
#endif

#ifdef VK_EXT_mutable_descriptor_type
static const RecField f_mutable_list[] = {
	RFC(VkMutableDescriptorTypeListEXT, pDescriptorTypes, descriptorTypeCount, RK_U32S)
};
static const RecDesc d_mutable_list = RDESC(VkMutableDescriptorTypeListEXT, 0, f_mutable_list);
#endif

static const RecField f_features10[] = {{"features", RK_FEATS, 0, 0, 0, NULL}};
static const RecDesc d_features10 = RDESC(VkPhysicalDeviceFeatures, 0, f_features10);

/* ---- pipeline states ---- */
static const RecField f_stage[] = {
	RNEXT(VkPipelineShaderStageCreateInfo),
	RF(VkPipelineShaderStageCreateInfo, flags, RK_U32),
	RF(VkPipelineShaderStageCreateInfo, stage, RK_U32),
	RF(VkPipelineShaderStageCreateInfo, module, RK_MODULE),
	RF(VkPipelineShaderStageCreateInfo, pName, RK_STR),
	RFD(VkPipelineShaderStageCreateInfo, pSpecializationInfo, RK_PTR, d_spec)
};
static const RecDesc d_stage =
	RDESC(VkPipelineShaderStageCreateInfo, VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO, f_stage);

static const RecField f_vertex[] = {
	RNEXT(VkPipelineVertexInputStateCreateInfo),
	RF(VkPipelineVertexInputStateCreateInfo, flags, RK_U32),
	RFCD(VkPipelineVertexInputStateCreateInfo, pVertexBindingDescriptions, vertexBindingDescriptionCount, d_vbinding),
	RFCD(VkPipelineVertexInputStateCreateInfo, pVertexAttributeDescriptions, vertexAttributeDescriptionCount, d_vattr)
};
static const RecDesc d_vertex =
	RDESC(VkPipelineVertexInputStateCreateInfo, VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO, f_vertex);

static const RecField f_assembly[] = {
	RNEXT(VkPipelineInputAssemblyStateCreateInfo),
	RF(VkPipelineInputAssemblyStateCreateInfo, flags, RK_U32),
	RF(VkPipelineInputAssemblyStateCreateInfo, topology, RK_U32),
	RF(VkPipelineInputAssemblyStateCreateInfo, primitiveRestartEnable, RK_U32)
};
static const RecDesc d_assembly =
	RDESC(VkPipelineInputAssemblyStateCreateInfo, VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO, f_assembly);

static const RecField f_tess[] = {
	RNEXT(VkPipelineTessellationStateCreateInfo),
	RF(VkPipelineTessellationStateCreateInfo, flags, RK_U32),
	RF(VkPipelineTessellationStateCreateInfo, patchControlPoints, RK_U32)
};
static const RecDesc d_tess =
	RDESC(VkPipelineTessellationStateCreateInfo, VK_STRUCTURE_TYPE_PIPELINE_TESSELLATION_STATE_CREATE_INFO, f_tess);

static const RecField f_view[] = {
	RNEXT(VkPipelineViewportStateCreateInfo),
	RF(VkPipelineViewportStateCreateInfo, flags, RK_U32),
	RFCD(VkPipelineViewportStateCreateInfo, pViewports, viewportCount, d_viewport),
	RFCD(VkPipelineViewportStateCreateInfo, pScissors, scissorCount, d_rect)
};
static const RecDesc d_view =
	RDESC(VkPipelineViewportStateCreateInfo, VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO, f_view);

static const RecField f_raster[] = {
	RNEXT(VkPipelineRasterizationStateCreateInfo),
	RF(VkPipelineRasterizationStateCreateInfo, flags, RK_U32),
	RF(VkPipelineRasterizationStateCreateInfo, depthClampEnable, RK_U32),
	RF(VkPipelineRasterizationStateCreateInfo, rasterizerDiscardEnable, RK_U32),
	RF(VkPipelineRasterizationStateCreateInfo, polygonMode, RK_U32),
	RF(VkPipelineRasterizationStateCreateInfo, cullMode, RK_U32),
	RF(VkPipelineRasterizationStateCreateInfo, frontFace, RK_U32),
	RF(VkPipelineRasterizationStateCreateInfo, depthBiasEnable, RK_U32),
	RF(VkPipelineRasterizationStateCreateInfo, depthBiasConstantFactor, RK_F32),
	RF(VkPipelineRasterizationStateCreateInfo, depthBiasClamp, RK_F32),
	RF(VkPipelineRasterizationStateCreateInfo, depthBiasSlopeFactor, RK_F32),
	RF(VkPipelineRasterizationStateCreateInfo, lineWidth, RK_F32)
};
static const RecDesc d_raster =
	RDESC(VkPipelineRasterizationStateCreateInfo, VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO, f_raster);

static const RecField f_multisample[] = {
	RNEXT(VkPipelineMultisampleStateCreateInfo),
	RF(VkPipelineMultisampleStateCreateInfo, flags, RK_U32),
	RF(VkPipelineMultisampleStateCreateInfo, rasterizationSamples, RK_U32),
	RF(VkPipelineMultisampleStateCreateInfo, sampleShadingEnable, RK_U32),
	RF(VkPipelineMultisampleStateCreateInfo, minSampleShading, RK_F32),
	RFC(VkPipelineMultisampleStateCreateInfo, pSampleMask, rasterizationSamples, RK_MASK),
	RF(VkPipelineMultisampleStateCreateInfo, alphaToCoverageEnable, RK_U32),
	RF(VkPipelineMultisampleStateCreateInfo, alphaToOneEnable, RK_U32)
};
static const RecDesc d_multisample =
	RDESC(VkPipelineMultisampleStateCreateInfo, VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO, f_multisample);

static const RecField f_depth[] = {
	RNEXT(VkPipelineDepthStencilStateCreateInfo),
	RF(VkPipelineDepthStencilStateCreateInfo, flags, RK_U32),
	RF(VkPipelineDepthStencilStateCreateInfo, depthTestEnable, RK_U32),
	RF(VkPipelineDepthStencilStateCreateInfo, depthWriteEnable, RK_U32),
	RF(VkPipelineDepthStencilStateCreateInfo, depthCompareOp, RK_U32),
	RF(VkPipelineDepthStencilStateCreateInfo, depthBoundsTestEnable, RK_U32),
	RF(VkPipelineDepthStencilStateCreateInfo, stencilTestEnable, RK_U32),
	RFD(VkPipelineDepthStencilStateCreateInfo, front, RK_SUB, d_stencil),
	RFD(VkPipelineDepthStencilStateCreateInfo, back, RK_SUB, d_stencil),
	RF(VkPipelineDepthStencilStateCreateInfo, minDepthBounds, RK_F32),
	RF(VkPipelineDepthStencilStateCreateInfo, maxDepthBounds, RK_F32)
};
static const RecDesc d_depth =
	RDESC(VkPipelineDepthStencilStateCreateInfo, VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO, f_depth);

static const RecField f_colorblend[] = {
	RNEXT(VkPipelineColorBlendStateCreateInfo),
	RF(VkPipelineColorBlendStateCreateInfo, flags, RK_U32),
	RF(VkPipelineColorBlendStateCreateInfo, logicOpEnable, RK_U32),
	RF(VkPipelineColorBlendStateCreateInfo, logicOp, RK_U32),
	RFCD(VkPipelineColorBlendStateCreateInfo, pAttachments, attachmentCount, d_blend),
	RFN(VkPipelineColorBlendStateCreateInfo, blendConstants, RK_F32N, 4)
};
static const RecDesc d_colorblend =
	RDESC(VkPipelineColorBlendStateCreateInfo, VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO, f_colorblend);

static const RecField f_dynamic[] = {
	RNEXT(VkPipelineDynamicStateCreateInfo),
	RF(VkPipelineDynamicStateCreateInfo, flags, RK_U32),
	RFC(VkPipelineDynamicStateCreateInfo, pDynamicStates, dynamicStateCount, RK_U32S)
};
static const RecDesc d_dynamic =
	RDESC(VkPipelineDynamicStateCreateInfo, VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO, f_dynamic);

static const RecField f_graphics[] = {
	RNEXT(VkGraphicsPipelineCreateInfo),
	RF(VkGraphicsPipelineCreateInfo, flags, RK_U32),
	RFCD(VkGraphicsPipelineCreateInfo, pStages, stageCount, d_stage),
	RFD(VkGraphicsPipelineCreateInfo, pVertexInputState, RK_PTR, d_vertex),
	RFD(VkGraphicsPipelineCreateInfo, pInputAssemblyState, RK_PTR, d_assembly),
	RFD(VkGraphicsPipelineCreateInfo, pTessellationState, RK_PTR, d_tess),
	RFD(VkGraphicsPipelineCreateInfo, pViewportState, RK_PTR, d_view),
	RFD(VkGraphicsPipelineCreateInfo, pRasterizationState, RK_PTR, d_raster),
	RFD(VkGraphicsPipelineCreateInfo, pMultisampleState, RK_PTR, d_multisample),
	RFD(VkGraphicsPipelineCreateInfo, pDepthStencilState, RK_PTR, d_depth),
	RFD(VkGraphicsPipelineCreateInfo, pColorBlendState, RK_PTR, d_colorblend),
	RFD(VkGraphicsPipelineCreateInfo, pDynamicState, RK_PTR, d_dynamic),
	RF(VkGraphicsPipelineCreateInfo, layout, RK_LAYOUT),
	RF(VkGraphicsPipelineCreateInfo, renderPass, RK_NULLH),
	RF(VkGraphicsPipelineCreateInfo, subpass, RK_U32),
	RF(VkGraphicsPipelineCreateInfo, basePipelineHandle, RK_NULLH),
	RF(VkGraphicsPipelineCreateInfo, basePipelineIndex, RK_I32)
};
static const RecDesc d_graphics =
	RDESC(VkGraphicsPipelineCreateInfo, VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO, f_graphics);

/* ---- objects a pipeline references ---- */
static const RecField f_sampler[] = {
	RNEXT(VkSamplerCreateInfo),
	RF(VkSamplerCreateInfo, flags, RK_U32),
	RF(VkSamplerCreateInfo, magFilter, RK_U32),
	RF(VkSamplerCreateInfo, minFilter, RK_U32),
	RF(VkSamplerCreateInfo, mipmapMode, RK_U32),
	RF(VkSamplerCreateInfo, addressModeU, RK_U32),
	RF(VkSamplerCreateInfo, addressModeV, RK_U32),
	RF(VkSamplerCreateInfo, addressModeW, RK_U32),
	RF(VkSamplerCreateInfo, mipLodBias, RK_F32),
	RF(VkSamplerCreateInfo, anisotropyEnable, RK_U32),
	RF(VkSamplerCreateInfo, maxAnisotropy, RK_F32),
	RF(VkSamplerCreateInfo, compareEnable, RK_U32),
	RF(VkSamplerCreateInfo, compareOp, RK_U32),
	RF(VkSamplerCreateInfo, minLod, RK_F32),
	RF(VkSamplerCreateInfo, maxLod, RK_F32),
	RF(VkSamplerCreateInfo, borderColor, RK_U32),
	RF(VkSamplerCreateInfo, unnormalizedCoordinates, RK_U32)
};
static const RecDesc d_sampler = RDESC(VkSamplerCreateInfo, VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO, f_sampler);

static const RecField f_set_layout[] = {
	RNEXT(VkDescriptorSetLayoutCreateInfo),
	RF(VkDescriptorSetLayoutCreateInfo, flags, RK_U32),
	RFCD(VkDescriptorSetLayoutCreateInfo, pBindings, bindingCount, d_set_binding)
};
static const RecDesc d_set_layout =
	RDESC(VkDescriptorSetLayoutCreateInfo, VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO, f_set_layout);

static const RecField f_layout[] = {
	RNEXT(VkPipelineLayoutCreateInfo),
	RF(VkPipelineLayoutCreateInfo, flags, RK_U32),
	RFC(VkPipelineLayoutCreateInfo, pSetLayouts, setLayoutCount, RK_SETLAYOUTS),
	RFCD(VkPipelineLayoutCreateInfo, pPushConstantRanges, pushConstantRangeCount, d_push)
};
static const RecDesc d_layout =
	RDESC(VkPipelineLayoutCreateInfo, VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO, f_layout);

static const RecField f_queue[] = {
	RNEXT(VkDeviceQueueCreateInfo),
	RF(VkDeviceQueueCreateInfo, flags, RK_U32),
	RF(VkDeviceQueueCreateInfo, queueFamilyIndex, RK_U32),
	RFC(VkDeviceQueueCreateInfo, pQueuePriorities, queueCount, RK_F32S)
};
static const RecDesc d_queue = RDESC(VkDeviceQueueCreateInfo, VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO, f_queue);

static const RecField f_device[] = {
	RNEXT(VkDeviceCreateInfo),
	RF(VkDeviceCreateInfo, flags, RK_U32),
	RFCD(VkDeviceCreateInfo, pQueueCreateInfos, queueCreateInfoCount, d_queue),
	RFC(VkDeviceCreateInfo, ppEnabledLayerNames, enabledLayerCount, RK_STRS),
	RFC(VkDeviceCreateInfo, ppEnabledExtensionNames, enabledExtensionCount, RK_STRS),
	RFD(VkDeviceCreateInfo, pEnabledFeatures, RK_PTR, d_features10)
};
static const RecDesc d_device = RDESC(VkDeviceCreateInfo, VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO, f_device);

/* ---- pNext chain descriptors ---- */
#define RNEXT_DESC(T, st, ...) \
	static const RecField f_##T[] = {__VA_ARGS__}; \
	static const RecDesc d_##T = RDESC(T, st, f_##T)

RNEXT_DESC(VkPipelineRenderingCreateInfo, VK_STRUCTURE_TYPE_PIPELINE_RENDERING_CREATE_INFO,
	RF(VkPipelineRenderingCreateInfo, viewMask, RK_U32),
	RFC(VkPipelineRenderingCreateInfo, pColorAttachmentFormats, colorAttachmentCount, RK_U32S),
	RF(VkPipelineRenderingCreateInfo, depthAttachmentFormat, RK_U32),
	RF(VkPipelineRenderingCreateInfo, stencilAttachmentFormat, RK_U32));

#ifdef VK_EXT_depth_clip_control
RNEXT_DESC(VkPipelineViewportDepthClipControlCreateInfoEXT,
	VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_DEPTH_CLIP_CONTROL_CREATE_INFO_EXT,
	RF(VkPipelineViewportDepthClipControlCreateInfoEXT, negativeOneToOne, RK_U32));
#endif

#ifdef VK_EXT_line_rasterization
RNEXT_DESC(VkPipelineRasterizationLineStateCreateInfoEXT,
	VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_LINE_STATE_CREATE_INFO_EXT,
	RF(VkPipelineRasterizationLineStateCreateInfoEXT, lineRasterizationMode, RK_U32),
	RF(VkPipelineRasterizationLineStateCreateInfoEXT, stippledLineEnable, RK_U32),
	RF(VkPipelineRasterizationLineStateCreateInfoEXT, lineStippleFactor, RK_U32),
	RF(VkPipelineRasterizationLineStateCreateInfoEXT, lineStipplePattern, RK_U16));
#endif

#ifdef VK_EXT_color_write_enable
RNEXT_DESC(VkPipelineColorWriteCreateInfoEXT,
	VK_STRUCTURE_TYPE_PIPELINE_COLOR_WRITE_CREATE_INFO_EXT,
	RFC(VkPipelineColorWriteCreateInfoEXT, pColorWriteEnables, attachmentCount, RK_U32S));
#endif

#ifdef VK_EXT_pipeline_robustness
RNEXT_DESC(VkPipelineRobustnessCreateInfoEXT, VK_STRUCTURE_TYPE_PIPELINE_ROBUSTNESS_CREATE_INFO_EXT,
	RF(VkPipelineRobustnessCreateInfoEXT, storageBuffers, RK_U32),
	RF(VkPipelineRobustnessCreateInfoEXT, uniformBuffers, RK_U32),
	RF(VkPipelineRobustnessCreateInfoEXT, vertexInputs, RK_U32),
	RF(VkPipelineRobustnessCreateInfoEXT, images, RK_U32));
#endif

#ifdef VK_AMD_mixed_attachment_samples
RNEXT_DESC(VkAttachmentSampleCountInfoAMD, VK_STRUCTURE_TYPE_ATTACHMENT_SAMPLE_COUNT_INFO_AMD,
	RFC(VkAttachmentSampleCountInfoAMD, pColorAttachmentSamples, colorAttachmentCount, RK_U32S),
	RF(VkAttachmentSampleCountInfoAMD, depthStencilAttachmentSamples, RK_U32));
#endif

#ifdef VK_EXT_graphics_pipeline_library
RNEXT_DESC(VkGraphicsPipelineLibraryCreateInfoEXT,
	VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_LIBRARY_CREATE_INFO_EXT,
	RF(VkGraphicsPipelineLibraryCreateInfoEXT, flags, RK_U32));
#endif

#ifdef VK_KHR_pipeline_library
RNEXT_DESC(VkPipelineLibraryCreateInfoKHR, VK_STRUCTURE_TYPE_PIPELINE_LIBRARY_CREATE_INFO_KHR,
	RFC(VkPipelineLibraryCreateInfoKHR, pLibraries, libraryCount, RK_LIBS));
#endif

#ifdef VK_NV_framebuffer_mixed_samples
RNEXT_DESC(VkPipelineCoverageModulationStateCreateInfoNV,
	VK_STRUCTURE_TYPE_PIPELINE_COVERAGE_MODULATION_STATE_CREATE_INFO_NV,
	RF(VkPipelineCoverageModulationStateCreateInfoNV, flags, RK_U32),
	RF(VkPipelineCoverageModulationStateCreateInfoNV, coverageModulationMode, RK_U32),
	RF(VkPipelineCoverageModulationStateCreateInfoNV, coverageModulationTableEnable, RK_U32),
	RFC(VkPipelineCoverageModulationStateCreateInfoNV, pCoverageModulationTable, coverageModulationTableCount, RK_F32S));
#endif

#ifdef VK_NV_fragment_coverage_to_color
RNEXT_DESC(VkPipelineCoverageToColorStateCreateInfoNV,
	VK_STRUCTURE_TYPE_PIPELINE_COVERAGE_TO_COLOR_STATE_CREATE_INFO_NV,
	RF(VkPipelineCoverageToColorStateCreateInfoNV, flags, RK_U32),
	RF(VkPipelineCoverageToColorStateCreateInfoNV, coverageToColorEnable, RK_U32),
	RF(VkPipelineCoverageToColorStateCreateInfoNV, coverageToColorLocation, RK_U32));
#endif

#ifdef VK_EXT_sample_locations
RNEXT_DESC(VkSampleLocationsInfoEXT, VK_STRUCTURE_TYPE_SAMPLE_LOCATIONS_INFO_EXT,
	RNEXT(VkSampleLocationsInfoEXT),
	RF(VkSampleLocationsInfoEXT, sampleLocationsPerPixel, RK_U32),
	RF(VkSampleLocationsInfoEXT, sampleLocationGridSize.width, RK_U32),
	RF(VkSampleLocationsInfoEXT, sampleLocationGridSize.height, RK_U32),
	RFCD(VkSampleLocationsInfoEXT, pSampleLocations, sampleLocationsCount, d_location));
RNEXT_DESC(VkPipelineSampleLocationsStateCreateInfoEXT,
	VK_STRUCTURE_TYPE_PIPELINE_SAMPLE_LOCATIONS_STATE_CREATE_INFO_EXT,
	RF(VkPipelineSampleLocationsStateCreateInfoEXT, sampleLocationsEnable, RK_U32),
	RFD(VkPipelineSampleLocationsStateCreateInfoEXT, sampleLocationsInfo, RK_SUB, d_VkSampleLocationsInfoEXT));
#endif

#ifdef VK_EXT_blend_operation_advanced
RNEXT_DESC(VkPipelineColorBlendAdvancedStateCreateInfoEXT,
	VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_ADVANCED_STATE_CREATE_INFO_EXT,
	RF(VkPipelineColorBlendAdvancedStateCreateInfoEXT, srcPremultiplied, RK_U32),
	RF(VkPipelineColorBlendAdvancedStateCreateInfoEXT, dstPremultiplied, RK_U32),
	RF(VkPipelineColorBlendAdvancedStateCreateInfoEXT, blendOverlap, RK_U32));
#endif

#ifdef VK_EXT_provoking_vertex
RNEXT_DESC(VkPipelineRasterizationProvokingVertexStateCreateInfoEXT,
	VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_PROVOKING_VERTEX_STATE_CREATE_INFO_EXT,
	RF(VkPipelineRasterizationProvokingVertexStateCreateInfoEXT, provokingVertexMode, RK_U32));
#endif

#ifdef VK_EXT_depth_clip_enable
RNEXT_DESC(VkPipelineRasterizationDepthClipStateCreateInfoEXT,
	VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_DEPTH_CLIP_STATE_CREATE_INFO_EXT,
	RF(VkPipelineRasterizationDepthClipStateCreateInfoEXT, flags, RK_U32),
	RF(VkPipelineRasterizationDepthClipStateCreateInfoEXT, depthClipEnable, RK_U32));
#endif

#ifdef VK_EXT_conservative_rasterization
RNEXT_DESC(VkPipelineRasterizationConservativeStateCreateInfoEXT,
	VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_CONSERVATIVE_STATE_CREATE_INFO_EXT,
	RF(VkPipelineRasterizationConservativeStateCreateInfoEXT, flags, RK_U32),
	RF(VkPipelineRasterizationConservativeStateCreateInfoEXT, conservativeRasterizationMode, RK_U32),
	RF(VkPipelineRasterizationConservativeStateCreateInfoEXT, extraPrimitiveOverestimationSize, RK_F32));
#endif

#ifdef VK_EXT_vertex_attribute_divisor
RNEXT_DESC(VkPipelineVertexInputDivisorStateCreateInfoEXT,
	VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_DIVISOR_STATE_CREATE_INFO_EXT,
	RFCD(VkPipelineVertexInputDivisorStateCreateInfoEXT, pVertexBindingDivisors, vertexBindingDivisorCount, d_divisor));
#endif

RNEXT_DESC(VkPipelineShaderStageRequiredSubgroupSizeCreateInfo,
	VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_REQUIRED_SUBGROUP_SIZE_CREATE_INFO,
	RF(VkPipelineShaderStageRequiredSubgroupSizeCreateInfo, requiredSubgroupSize, RK_U32));

#ifdef VK_KHR_maintenance5
RNEXT_DESC(VkPipelineCreateFlags2CreateInfoKHR, VK_STRUCTURE_TYPE_PIPELINE_CREATE_FLAGS_2_CREATE_INFO_KHR,
	RF(VkPipelineCreateFlags2CreateInfoKHR, flags, RK_U64));
#endif

RNEXT_DESC(VkPipelineCreationFeedbackCreateInfo, VK_STRUCTURE_TYPE_PIPELINE_CREATION_FEEDBACK_CREATE_INFO,
	RF(VkPipelineCreationFeedbackCreateInfo, pPipelineCreationFeedback, RK_FEEDBACK1),
	RF(VkPipelineCreationFeedbackCreateInfo, pipelineStageCreationFeedbackCount, RK_U32),
	RFC(VkPipelineCreationFeedbackCreateInfo, pPipelineStageCreationFeedbacks, pipelineStageCreationFeedbackCount, RK_FEEDBACKN));

RNEXT_DESC(VkShaderModuleCreateInfo, VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO,
	RF(VkShaderModuleCreateInfo, flags, RK_U32),
	RFC(VkShaderModuleCreateInfo, pCode, codeSize, RK_CODE));

RNEXT_DESC(VkDescriptorSetLayoutBindingFlagsCreateInfo,
	VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_BINDING_FLAGS_CREATE_INFO,
	RFC(VkDescriptorSetLayoutBindingFlagsCreateInfo, pBindingFlags, bindingCount, RK_U32S));

#ifdef VK_EXT_mutable_descriptor_type
RNEXT_DESC(VkMutableDescriptorTypeCreateInfoEXT, VK_STRUCTURE_TYPE_MUTABLE_DESCRIPTOR_TYPE_CREATE_INFO_EXT,
	RFCD(VkMutableDescriptorTypeCreateInfoEXT, pMutableDescriptorTypeLists, mutableDescriptorTypeListCount, d_mutable_list));
#endif

RNEXT_DESC(VkSamplerReductionModeCreateInfo, VK_STRUCTURE_TYPE_SAMPLER_REDUCTION_MODE_CREATE_INFO,
	RF(VkSamplerReductionModeCreateInfo, reductionMode, RK_U32));

#ifdef VK_EXT_custom_border_color
RNEXT_DESC(VkSamplerCustomBorderColorCreateInfoEXT,
	VK_STRUCTURE_TYPE_SAMPLER_CUSTOM_BORDER_COLOR_CREATE_INFO_EXT,
	RFN(VkSamplerCustomBorderColorCreateInfoEXT, customBorderColor.uint32, RK_U32N, 4),
	RF(VkSamplerCustomBorderColorCreateInfoEXT, format, RK_U32));
#endif

#ifdef VK_NV_device_diagnostics_config
RNEXT_DESC(VkDeviceDiagnosticsConfigCreateInfoNV, VK_STRUCTURE_TYPE_DEVICE_DIAGNOSTICS_CONFIG_CREATE_INFO_NV,
	RF(VkDeviceDiagnosticsConfigCreateInfoNV, flags, RK_U32));
#endif

RNEXT_DESC(VkDeviceQueueGlobalPriorityCreateInfoKHR, VK_STRUCTURE_TYPE_DEVICE_QUEUE_GLOBAL_PRIORITY_CREATE_INFO_KHR,
	RF(VkDeviceQueueGlobalPriorityCreateInfoKHR, globalPriority, RK_U32));

/* ---- device feature structures ---- */
static const RecField f_features[] = {{"features", RK_FEATS, 0, (unsigned short)sizeof(VkBaseOutStructure), 0, NULL}};
#define FEAT(st, T) {#T, VK_STRUCTURE_TYPE_##st, (unsigned short)sizeof(T), 1, f_features}

static const RecDesc d_features[] = {
	FEAT(PHYSICAL_DEVICE_FEATURES_2, VkPhysicalDeviceFeatures2),
	FEAT(PHYSICAL_DEVICE_VULKAN_1_1_FEATURES, VkPhysicalDeviceVulkan11Features),
	FEAT(PHYSICAL_DEVICE_VULKAN_1_2_FEATURES, VkPhysicalDeviceVulkan12Features),
	FEAT(PHYSICAL_DEVICE_VULKAN_1_3_FEATURES, VkPhysicalDeviceVulkan13Features),
	FEAT(PHYSICAL_DEVICE_DYNAMIC_RENDERING_FEATURES, VkPhysicalDeviceDynamicRenderingFeatures),
	FEAT(PHYSICAL_DEVICE_SYNCHRONIZATION_2_FEATURES, VkPhysicalDeviceSynchronization2Features),
	FEAT(PHYSICAL_DEVICE_MAINTENANCE_4_FEATURES, VkPhysicalDeviceMaintenance4Features),
	FEAT(PHYSICAL_DEVICE_SUBGROUP_SIZE_CONTROL_FEATURES, VkPhysicalDeviceSubgroupSizeControlFeatures),
	FEAT(PHYSICAL_DEVICE_SHADER_DEMOTE_TO_HELPER_INVOCATION_FEATURES,
		VkPhysicalDeviceShaderDemoteToHelperInvocationFeatures),
#ifdef VK_EXT_depth_clip_enable
	FEAT(PHYSICAL_DEVICE_DEPTH_CLIP_ENABLE_FEATURES_EXT, VkPhysicalDeviceDepthClipEnableFeaturesEXT),
#endif
#ifdef VK_EXT_depth_clip_control
	FEAT(PHYSICAL_DEVICE_DEPTH_CLIP_CONTROL_FEATURES_EXT, VkPhysicalDeviceDepthClipControlFeaturesEXT),
#endif
#ifdef VK_EXT_color_write_enable
	FEAT(PHYSICAL_DEVICE_COLOR_WRITE_ENABLE_FEATURES_EXT, VkPhysicalDeviceColorWriteEnableFeaturesEXT),
#endif
#ifdef VK_EXT_custom_border_color
	FEAT(PHYSICAL_DEVICE_CUSTOM_BORDER_COLOR_FEATURES_EXT, VkPhysicalDeviceCustomBorderColorFeaturesEXT),
#endif
#ifdef VK_KHR_dynamic_rendering_local_read
	FEAT(PHYSICAL_DEVICE_DYNAMIC_RENDERING_LOCAL_READ_FEATURES_KHR,
		VkPhysicalDeviceDynamicRenderingLocalReadFeaturesKHR),
#endif
#ifdef VK_KHR_shader_fma
	FEAT(PHYSICAL_DEVICE_SHADER_FMA_FEATURES_KHR, VkPhysicalDeviceShaderFmaFeaturesKHR),
#endif
#ifdef VK_EXT_line_rasterization
	FEAT(PHYSICAL_DEVICE_LINE_RASTERIZATION_FEATURES_EXT, VkPhysicalDeviceLineRasterizationFeaturesEXT),
#endif
#ifdef VK_EXT_provoking_vertex
	FEAT(PHYSICAL_DEVICE_PROVOKING_VERTEX_FEATURES_EXT, VkPhysicalDeviceProvokingVertexFeaturesEXT),
#endif
#ifdef VK_EXT_primitive_topology_list_restart
	FEAT(PHYSICAL_DEVICE_PRIMITIVE_TOPOLOGY_LIST_RESTART_FEATURES_EXT,
		VkPhysicalDevicePrimitiveTopologyListRestartFeaturesEXT),
#endif
#ifdef VK_EXT_extended_dynamic_state
	FEAT(PHYSICAL_DEVICE_EXTENDED_DYNAMIC_STATE_FEATURES_EXT, VkPhysicalDeviceExtendedDynamicStateFeaturesEXT),
#endif
#ifdef VK_EXT_extended_dynamic_state2
	FEAT(PHYSICAL_DEVICE_EXTENDED_DYNAMIC_STATE_2_FEATURES_EXT, VkPhysicalDeviceExtendedDynamicState2FeaturesEXT),
#endif
#ifdef VK_EXT_extended_dynamic_state3
	FEAT(PHYSICAL_DEVICE_EXTENDED_DYNAMIC_STATE_3_FEATURES_EXT, VkPhysicalDeviceExtendedDynamicState3FeaturesEXT),
#endif
#ifdef VK_EXT_vertex_input_dynamic_state
	FEAT(PHYSICAL_DEVICE_VERTEX_INPUT_DYNAMIC_STATE_FEATURES_EXT, VkPhysicalDeviceVertexInputDynamicStateFeaturesEXT),
#endif
#ifdef VK_EXT_vertex_attribute_divisor
	FEAT(PHYSICAL_DEVICE_VERTEX_ATTRIBUTE_DIVISOR_FEATURES_EXT, VkPhysicalDeviceVertexAttributeDivisorFeaturesEXT),
#endif
#ifdef VK_EXT_pipeline_robustness
	FEAT(PHYSICAL_DEVICE_PIPELINE_ROBUSTNESS_FEATURES_EXT, VkPhysicalDevicePipelineRobustnessFeaturesEXT),
#endif
#ifdef VK_KHR_maintenance5
	FEAT(PHYSICAL_DEVICE_MAINTENANCE_5_FEATURES_KHR, VkPhysicalDeviceMaintenance5FeaturesKHR),
#endif
#ifdef VK_EXT_index_type_uint8
	FEAT(PHYSICAL_DEVICE_INDEX_TYPE_UINT8_FEATURES_EXT, VkPhysicalDeviceIndexTypeUint8FeaturesEXT),
#endif
#ifdef VK_EXT_robustness2
	FEAT(PHYSICAL_DEVICE_ROBUSTNESS_2_FEATURES_EXT, VkPhysicalDeviceRobustness2FeaturesEXT),
#endif
#ifdef VK_EXT_graphics_pipeline_library
	FEAT(PHYSICAL_DEVICE_GRAPHICS_PIPELINE_LIBRARY_FEATURES_EXT, VkPhysicalDeviceGraphicsPipelineLibraryFeaturesEXT),
#endif
#ifdef VK_EXT_transform_feedback
	FEAT(PHYSICAL_DEVICE_TRANSFORM_FEEDBACK_FEATURES_EXT, VkPhysicalDeviceTransformFeedbackFeaturesEXT),
#endif
#ifdef VK_EXT_blend_operation_advanced
	FEAT(PHYSICAL_DEVICE_BLEND_OPERATION_ADVANCED_FEATURES_EXT, VkPhysicalDeviceBlendOperationAdvancedFeaturesEXT),
#endif
#ifdef VK_EXT_conditional_rendering
	FEAT(PHYSICAL_DEVICE_CONDITIONAL_RENDERING_FEATURES_EXT, VkPhysicalDeviceConditionalRenderingFeaturesEXT),
#endif
#ifdef VK_EXT_mutable_descriptor_type
	FEAT(PHYSICAL_DEVICE_MUTABLE_DESCRIPTOR_TYPE_FEATURES_EXT, VkPhysicalDeviceMutableDescriptorTypeFeaturesEXT),
#endif
#ifdef VK_KHR_pipeline_executable_properties
	FEAT(PHYSICAL_DEVICE_PIPELINE_EXECUTABLE_PROPERTIES_FEATURES_KHR,
		VkPhysicalDevicePipelineExecutablePropertiesFeaturesKHR),
#endif
#ifdef VK_EXT_shader_object
	FEAT(PHYSICAL_DEVICE_SHADER_OBJECT_FEATURES_EXT, VkPhysicalDeviceShaderObjectFeaturesEXT),
#endif
#ifdef VK_KHR_present_id
	FEAT(PHYSICAL_DEVICE_PRESENT_ID_FEATURES_KHR, VkPhysicalDevicePresentIdFeaturesKHR),
#endif
#ifdef VK_KHR_present_wait
	FEAT(PHYSICAL_DEVICE_PRESENT_WAIT_FEATURES_KHR, VkPhysicalDevicePresentWaitFeaturesKHR)
#endif
};
#undef FEAT

static const RecDesc *const rec_next_list[] = {
	&d_VkPipelineRenderingCreateInfo,
#ifdef VK_EXT_depth_clip_control
	&d_VkPipelineViewportDepthClipControlCreateInfoEXT,
#endif
#ifdef VK_EXT_line_rasterization
	&d_VkPipelineRasterizationLineStateCreateInfoEXT,
#endif
#ifdef VK_EXT_color_write_enable
	&d_VkPipelineColorWriteCreateInfoEXT,
#endif
#ifdef VK_EXT_pipeline_robustness
	&d_VkPipelineRobustnessCreateInfoEXT,
#endif
#ifdef VK_AMD_mixed_attachment_samples
	&d_VkAttachmentSampleCountInfoAMD,
#endif
#ifdef VK_EXT_graphics_pipeline_library
	&d_VkGraphicsPipelineLibraryCreateInfoEXT,
#endif
#ifdef VK_KHR_pipeline_library
	&d_VkPipelineLibraryCreateInfoKHR,
#endif
#ifdef VK_NV_fragment_coverage_to_color
	&d_VkPipelineCoverageToColorStateCreateInfoNV,
#endif
#ifdef VK_NV_framebuffer_mixed_samples
	&d_VkPipelineCoverageModulationStateCreateInfoNV,
#endif
#ifdef VK_EXT_sample_locations
	&d_VkPipelineSampleLocationsStateCreateInfoEXT,
#endif
#ifdef VK_EXT_blend_operation_advanced
	&d_VkPipelineColorBlendAdvancedStateCreateInfoEXT,
#endif
#ifdef VK_EXT_provoking_vertex
	&d_VkPipelineRasterizationProvokingVertexStateCreateInfoEXT,
#endif
#ifdef VK_EXT_depth_clip_enable
	&d_VkPipelineRasterizationDepthClipStateCreateInfoEXT,
#endif
#ifdef VK_EXT_conservative_rasterization
	&d_VkPipelineRasterizationConservativeStateCreateInfoEXT,
#endif
#ifdef VK_EXT_vertex_attribute_divisor
	&d_VkPipelineVertexInputDivisorStateCreateInfoEXT,
#endif
	&d_VkPipelineShaderStageRequiredSubgroupSizeCreateInfo,
#ifdef VK_KHR_maintenance5
	&d_VkPipelineCreateFlags2CreateInfoKHR,
#endif
	&d_VkPipelineCreationFeedbackCreateInfo,
	&d_VkShaderModuleCreateInfo,
	&d_VkDescriptorSetLayoutBindingFlagsCreateInfo,
#ifdef VK_EXT_mutable_descriptor_type
	&d_VkMutableDescriptorTypeCreateInfoEXT,
#endif
	&d_VkSamplerReductionModeCreateInfo,
#ifdef VK_EXT_custom_border_color
	&d_VkSamplerCustomBorderColorCreateInfoEXT,
#endif
#ifdef VK_NV_device_diagnostics_config
	&d_VkDeviceDiagnosticsConfigCreateInfoNV,
#endif
	&d_VkDeviceQueueGlobalPriorityCreateInfoKHR
};

static const RecDesc *rec_next_desc(VkStructureType stype)
{
	size_t i;
	for (i = 0; i < sizeof rec_next_list / sizeof *rec_next_list; i++)
		if (rec_next_list[i]->stype == stype)
			return rec_next_list[i];
	for (i = 0; i < sizeof d_features / sizeof *d_features; i++)
		if (d_features[i].stype == stype)
			return &d_features[i];
	return NULL;
}

#ifdef CTIL_VK_REPLAY
static const RecDesc *rec_next_named(const char *name)
{
	size_t i;
	for (i = 0; i < sizeof rec_next_list / sizeof *rec_next_list; i++)
		if (!strcmp(rec_next_list[i]->name, name))
			return rec_next_list[i];
	for (i = 0; i < sizeof d_features / sizeof *d_features; i++)
		if (!strcmp(d_features[i].name, name))
			return &d_features[i];
	return NULL;
}
#endif
