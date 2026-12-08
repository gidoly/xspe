/* pipeline_record.h - graphics pipeline records for replay ([SCARLETNX] src/nx/gpu/vk/pipeline_record.h).
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Copyright 2026 the ScarletNX contributors
 *
 * When KIT_VK_PIPELINE_RECORDS=DIR is set, each graphics pipeline is written
 * to DIR/<run>-<n>/pipeline.txt (its create info, layout, descriptor set
 * layouts, samplers, pipeline libraries, and shader module SPIR-V hashes)
 * before the driver creates it. On VK_SUCCESS the temporary folder is removed;
 * on driver error or crash inside vkCreateGraphicsPipelines it stays on disk
 * with device.txt and the referenced .spv blobs so vk_pipeline_replay can
 * recreate the pipeline standalone.
 *
 * When KIT_VK_PIPELINE_RECORDS is unset or empty, recording is off with a
 * single branch check and zero allocations.
 */
#ifndef CTIL_VULKAN_PIPELINE_RECORD_H
#define CTIL_VULKAN_PIPELINE_RECORD_H

#include <stddef.h>
#include <stdint.h>
#include <vulkan/vulkan.h>

#ifdef CTIL_N
/* Before vkCreateDevice when KIT_VK_PIPELINE_RECORDS is set: creates DIR/spirv
 * and enables recording. NULL or "" keeps recording off. Returns 0 on success
 * or -1 if DIR cannot be created. */
int CTIL_N(vk_record_start)(const char *dir);
/* Resets recorder state and frees handle maps when the device closes. */
void CTIL_N(vk_record_stop)(void);
/* Records physical device properties and VkDeviceCreateInfo to DIR/device.txt. */
void CTIL_N(vk_record_device)(VkPhysicalDevice phys, const VkDeviceCreateInfo *info);
/* Records descriptor set layout / pipeline layout create infos and drops on destroy. */
void CTIL_N(vk_record_set_layout)(VkDescriptorSetLayout layout, const VkDescriptorSetLayoutCreateInfo *info);
void CTIL_N(vk_record_drop_set_layout)(VkDescriptorSetLayout layout);
void CTIL_N(vk_record_pipeline_layout)(VkPipelineLayout layout, const VkPipelineLayoutCreateInfo *info);
void CTIL_N(vk_record_drop_pipeline_layout)(VkPipelineLayout layout);
/* Test hook: overrides the inner vkCreateGraphicsPipelines function (NULL restores
 * the Vulkan loader's vkCreateGraphicsPipelines) and returns the previous one. */
PFN_vkCreateGraphicsPipelines CTIL_N(vk_record_inner)(PFN_vkCreateGraphicsPipelines make);
/* Returns the last pipeline record folder path written (or "" if none). */
const char *CTIL_N(vk_record_last_folder)(void);
#endif

/* Replays the pipeline record in folder DIR on a device created from device.txt
 * using INSTANCE (or a temporary Vulkan 1.3 instance when VK_NULL_HANDLE).
 * Returns 0 once the driver call has been executed (its VkResult stored in *made),
 * or -1 on parse/setup failure with a diagnostic in WHY. */
int vk_pipeline_replay(VkInstance instance, const char *dir, VkResult *made, char *why, size_t n);

#endif
