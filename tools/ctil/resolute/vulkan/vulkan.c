/* vulkan.c - the vulkan resolute on the Vulkan loader.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Each host function converts its integer arguments back to Vulkan's types
 * and calls the command. The structs behind the pointers were laid out by
 * the description with the host ABI's layout (src/isa/vk/layout.lisp,
 * checked by the vk_layout test), so they are passed as they are.
 * Extension commands go through vkGetDeviceProcAddr on CTIL_N(vk_device) (the
 * device layer's device, present.c); core ones through the loader.
 * TODO: per-device dispatch tables for all of them.
 */
#if !defined(_WIN32) && !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif
#include <stdint.h>

#include <vulkan/vulkan.h>

#include "vulkan.h"
#include "pipeline_record.h"
#include "pipeline_record.inc"

/* the device extension commands are looked up through (present.c sets it) */
VkDevice CTIL_N(vk_device);

uint64_t CTIL_N(host_vk_arena_base)(uint8_t *bytes)
{
	return (uint64_t)(uintptr_t)bytes;
}

void CTIL_N(host_vk_cmd_set_viewport)(uint64_t command_buffer, uint32_t first_viewport,
	uint32_t viewport_count, uint64_t p_viewports)
{
	vkCmdSetViewport((VkCommandBuffer)(uintptr_t)command_buffer, first_viewport, viewport_count,
		(const VkViewport *)(uintptr_t)p_viewports);
}

void CTIL_N(host_vk_cmd_set_scissor)(uint64_t command_buffer, uint32_t first_scissor,
	uint32_t scissor_count, uint64_t p_scissors)
{
	vkCmdSetScissor((VkCommandBuffer)(uintptr_t)command_buffer, first_scissor, scissor_count,
		(const VkRect2D *)(uintptr_t)p_scissors);
}

void CTIL_N(host_vk_cmd_set_depth_test_enable)(uint64_t command_buffer, uint32_t depth_test_enable)
{
	vkCmdSetDepthTestEnable((VkCommandBuffer)(uintptr_t)command_buffer, depth_test_enable);
}

void CTIL_N(host_vk_cmd_set_depth_write_enable)(uint64_t command_buffer, uint32_t depth_write_enable)
{
	vkCmdSetDepthWriteEnable((VkCommandBuffer)(uintptr_t)command_buffer, depth_write_enable);
}

void CTIL_N(host_vk_cmd_set_depth_compare_op)(uint64_t command_buffer, uint32_t depth_compare_op)
{
	vkCmdSetDepthCompareOp((VkCommandBuffer)(uintptr_t)command_buffer, (VkCompareOp)depth_compare_op);
}

void CTIL_N(host_vk_cmd_set_cull_mode)(uint64_t command_buffer, uint32_t cull_mode)
{
	vkCmdSetCullMode((VkCommandBuffer)(uintptr_t)command_buffer, cull_mode);
}

void CTIL_N(host_vk_cmd_set_front_face)(uint64_t command_buffer, uint32_t front_face)
{
	vkCmdSetFrontFace((VkCommandBuffer)(uintptr_t)command_buffer, (VkFrontFace)front_face);
}

void CTIL_N(host_vk_cmd_set_stencil_reference)(uint64_t command_buffer, uint32_t face_mask,
	uint32_t reference)
{
	vkCmdSetStencilReference((VkCommandBuffer)(uintptr_t)command_buffer, face_mask, reference);
}

void CTIL_N(host_vk_cmd_set_blend_constants)(uint64_t command_buffer, uint64_t blend_constants)
{
	vkCmdSetBlendConstants((VkCommandBuffer)(uintptr_t)command_buffer,
		(const float *)(uintptr_t)blend_constants);
}

void CTIL_N(host_vk_cmd_set_color_blend_equation_ext)(uint64_t command_buffer,
	uint32_t first_attachment, uint32_t attachment_count, uint64_t p_color_blend_equations)
{
	static PFN_vkCmdSetColorBlendEquationEXT fn;
	if (!fn && CTIL_N(vk_device))
		fn = (PFN_vkCmdSetColorBlendEquationEXT)vkGetDeviceProcAddr(CTIL_N(vk_device),
			"vkCmdSetColorBlendEquationEXT");
	if (fn)
		fn((VkCommandBuffer)(uintptr_t)command_buffer, first_attachment, attachment_count,
			(const VkColorBlendEquationEXT *)(uintptr_t)p_color_blend_equations);
}

void CTIL_N(host_vk_cmd_bind_pipeline)(uint64_t command_buffer, uint32_t pipeline_bind_point,
	uint64_t pipeline)
{
	vkCmdBindPipeline((VkCommandBuffer)(uintptr_t)command_buffer,
		(VkPipelineBindPoint)pipeline_bind_point, (VkPipeline)(uintptr_t)pipeline);
}

void CTIL_N(host_vk_cmd_bind_vertex_buffers)(uint64_t command_buffer, uint32_t first_binding,
	uint32_t binding_count, uint64_t p_buffers, uint64_t p_offsets)
{
	vkCmdBindVertexBuffers((VkCommandBuffer)(uintptr_t)command_buffer, first_binding, binding_count,
		(const VkBuffer *)(uintptr_t)p_buffers, (const VkDeviceSize *)(uintptr_t)p_offsets);
}

void CTIL_N(host_vk_cmd_bind_index_buffer)(uint64_t command_buffer, uint64_t buffer, uint64_t offset,
	uint32_t index_type)
{
	vkCmdBindIndexBuffer((VkCommandBuffer)(uintptr_t)command_buffer, (VkBuffer)(uintptr_t)buffer,
		offset, (VkIndexType)index_type);
}

void CTIL_N(host_vk_cmd_begin_rendering)(uint64_t command_buffer, uint64_t p_rendering_info)
{
	vkCmdBeginRendering((VkCommandBuffer)(uintptr_t)command_buffer,
		(const VkRenderingInfo *)(uintptr_t)p_rendering_info);
}

void CTIL_N(host_vk_cmd_end_rendering)(uint64_t command_buffer)
{
	vkCmdEndRendering((VkCommandBuffer)(uintptr_t)command_buffer);
}

void CTIL_N(host_vk_cmd_draw)(uint64_t command_buffer, uint32_t vertex_count, uint32_t instance_count,
	uint32_t first_vertex, uint32_t first_instance)
{
	vkCmdDraw((VkCommandBuffer)(uintptr_t)command_buffer, vertex_count, instance_count, first_vertex,
		first_instance);
}

void CTIL_N(host_vk_cmd_draw_indexed)(uint64_t command_buffer, uint32_t index_count,
	uint32_t instance_count, uint32_t first_index, int32_t vertex_offset, uint32_t first_instance)
{
	vkCmdDrawIndexed((VkCommandBuffer)(uintptr_t)command_buffer, index_count, instance_count,
		first_index, vertex_offset, first_instance);
}

int32_t CTIL_N(host_vk_create_graphics_pipelines)(uint64_t device, uint64_t pipeline_cache,
	uint32_t create_info_count, uint64_t p_create_infos, uint64_t p_allocator, uint64_t p_pipelines)
{
	if (!g_pipeline_record.on && !g_pipeline_record.inner)
		return (int32_t)vkCreateGraphicsPipelines((VkDevice)(uintptr_t)device,
			(VkPipelineCache)(uintptr_t)pipeline_cache, create_info_count,
			(const VkGraphicsPipelineCreateInfo *)(uintptr_t)p_create_infos,
			(const VkAllocationCallbacks *)(uintptr_t)p_allocator, (VkPipeline *)(uintptr_t)p_pipelines);
	return (int32_t)vk_record_graphics_pipelines((VkDevice)(uintptr_t)device,
		(VkPipelineCache)(uintptr_t)pipeline_cache, create_info_count,
		(const VkGraphicsPipelineCreateInfo *)(uintptr_t)p_create_infos,
		(const VkAllocationCallbacks *)(uintptr_t)p_allocator, (VkPipeline *)(uintptr_t)p_pipelines);
}

void CTIL_N(host_vk_cmd_clear_attachments)(uint64_t command_buffer, uint32_t attachment_count,
	uint64_t p_attachments, uint32_t rect_count, uint64_t p_rects)
{
	vkCmdClearAttachments((VkCommandBuffer)(uintptr_t)command_buffer, attachment_count,
		(const VkClearAttachment *)(uintptr_t)p_attachments, rect_count,
		(const VkClearRect *)(uintptr_t)p_rects);
}

int32_t CTIL_N(host_vk_create_shader_module)(uint64_t device, uint64_t p_create_info, uint64_t p_allocator,
	uint64_t p_shader_module)
{
	const VkShaderModuleCreateInfo *info = (const VkShaderModuleCreateInfo *)(uintptr_t)p_create_info;
	VkShaderModule *out = (VkShaderModule *)(uintptr_t)p_shader_module;
	VkResult r = vkCreateShaderModule((VkDevice)(uintptr_t)device, info,
		(const VkAllocationCallbacks *)(uintptr_t)p_allocator, out);
	if (r == VK_SUCCESS && g_pipeline_record.on)
		vk_record_module_add(*out, info);
	return (int32_t)r;
}

void CTIL_N(host_vk_destroy_shader_module)(uint64_t device, uint64_t shader_module, uint64_t p_allocator)
{
	VkShaderModule m = (VkShaderModule)(uintptr_t)shader_module;
	if (g_pipeline_record.on)
		vk_record_module_drop(m);
	vkDestroyShaderModule((VkDevice)(uintptr_t)device, m, (const VkAllocationCallbacks *)(uintptr_t)p_allocator);
}

void CTIL_N(host_vk_destroy_pipeline)(uint64_t device, uint64_t pipeline, uint64_t p_allocator)
{
	VkPipeline p = (VkPipeline)(uintptr_t)pipeline;
	if (g_pipeline_record.on)
		vk_record_library_drop(p);
	vkDestroyPipeline((VkDevice)(uintptr_t)device, p, (const VkAllocationCallbacks *)(uintptr_t)p_allocator);
}

int32_t CTIL_N(host_vk_create_sampler)(uint64_t device, uint64_t p_create_info, uint64_t p_allocator,
	uint64_t p_sampler)
{
	const VkSamplerCreateInfo *info = (const VkSamplerCreateInfo *)(uintptr_t)p_create_info;
	VkSampler *out = (VkSampler *)(uintptr_t)p_sampler;
	VkResult r = vkCreateSampler((VkDevice)(uintptr_t)device, info,
		(const VkAllocationCallbacks *)(uintptr_t)p_allocator, out);
	if (r == VK_SUCCESS && g_pipeline_record.on)
		vk_record_sampler_add(*out, info);
	return (int32_t)r;
}

void CTIL_N(host_vk_destroy_sampler)(uint64_t device, uint64_t sampler, uint64_t p_allocator)
{
	VkSampler s = (VkSampler)(uintptr_t)sampler;
	if (g_pipeline_record.on)
		vk_record_sampler_drop(s);
	vkDestroySampler((VkDevice)(uintptr_t)device, s, (const VkAllocationCallbacks *)(uintptr_t)p_allocator);
}

int32_t CTIL_N(host_vk_create_image_view)(uint64_t device, uint64_t p_create_info, uint64_t p_allocator,
	uint64_t p_view)
{
	return vkCreateImageView((VkDevice)(uintptr_t)device,
		(const VkImageViewCreateInfo *)(uintptr_t)p_create_info,
		(const VkAllocationCallbacks *)(uintptr_t)p_allocator, (VkImageView *)(uintptr_t)p_view);
}

void CTIL_N(host_vk_destroy_image_view)(uint64_t device, uint64_t image_view, uint64_t p_allocator)
{
	vkDestroyImageView((VkDevice)(uintptr_t)device, (VkImageView)(uintptr_t)image_view,
		(const VkAllocationCallbacks *)(uintptr_t)p_allocator);
}

void CTIL_N(host_vk_cmd_push_descriptor_set)(uint64_t command_buffer, uint32_t pipeline_bind_point,
	uint64_t layout, uint32_t set, uint32_t descriptor_write_count, uint64_t p_descriptor_writes)
{
	static PFN_vkCmdPushDescriptorSetKHR fn;
	if (!fn && CTIL_N(vk_device))
		fn = (PFN_vkCmdPushDescriptorSetKHR)vkGetDeviceProcAddr(CTIL_N(vk_device), "vkCmdPushDescriptorSetKHR");
	if (fn)
		fn((VkCommandBuffer)(uintptr_t)command_buffer, (VkPipelineBindPoint)pipeline_bind_point,
			(VkPipelineLayout)(uintptr_t)layout, set, descriptor_write_count,
			(const VkWriteDescriptorSet *)(uintptr_t)p_descriptor_writes);
}

int32_t CTIL_N(host_vk_allocate_descriptor_sets)(uint64_t device, uint64_t p_allocate_info, uint64_t p_descriptor_sets)
{
	return vkAllocateDescriptorSets((VkDevice)(uintptr_t)device,
		(const VkDescriptorSetAllocateInfo *)(uintptr_t)p_allocate_info,
		(VkDescriptorSet *)(uintptr_t)p_descriptor_sets);
}

void CTIL_N(host_vk_update_descriptor_sets)(uint64_t device, uint32_t descriptor_write_count,
	uint64_t p_descriptor_writes, uint32_t descriptor_copy_count, uint64_t p_descriptor_copies)
{
	vkUpdateDescriptorSets((VkDevice)(uintptr_t)device, descriptor_write_count,
		(const VkWriteDescriptorSet *)(uintptr_t)p_descriptor_writes, descriptor_copy_count,
		(const VkCopyDescriptorSet *)(uintptr_t)p_descriptor_copies);
}

void CTIL_N(host_vk_cmd_bind_descriptor_sets)(uint64_t command_buffer, uint32_t pipeline_bind_point,
	uint64_t layout, uint32_t first_set, uint32_t descriptor_set_count, uint64_t p_descriptor_sets,
	uint32_t dynamic_offset_count, uint64_t p_dynamic_offsets)
{
	vkCmdBindDescriptorSets((VkCommandBuffer)(uintptr_t)command_buffer, (VkPipelineBindPoint)pipeline_bind_point,
		(VkPipelineLayout)(uintptr_t)layout, first_set, descriptor_set_count,
		(const VkDescriptorSet *)(uintptr_t)p_descriptor_sets, dynamic_offset_count,
		(const uint32_t *)(uintptr_t)p_dynamic_offsets);
}
