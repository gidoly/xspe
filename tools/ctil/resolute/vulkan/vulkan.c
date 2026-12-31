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
#include "vulkan_priv.h"
#include "../common/async_pso.h"
#include "vkexts.h" /* the extensions this build's Vulkan headers declare (<build>/gen, cmake/vkexts.cmake) */
#include "pipeline_record.h"
#include "pipeline_record.inc"

/* the device extension commands are looked up through (present.c sets it) */
VkDevice CTIL_N(vk_device);
/* persistent pipeline cache owned by present.c (used when pipeline_cache == 0 on vk_device) */
VkPipelineCache CTIL_N(vk_pipeline_cache);
uint32_t CTIL_N(vk_pipeline_cache_used);
/* off-thread cold PSO compiler owned by present.c */
struct async_pso *CTIL_N(vk_pso_q);
/* off-thread command recorder owned by present.c */
struct async_rec *CTIL_N(vk_rec_q);
VkCommandBuffer CTIL_N(vk_rec_cb);
/* optional retirement hooks registered by present.c while a frame is recording or in flight */
void (*CTIL_N(vk_retire_sampler_fn))(VkDevice dev, VkSampler s, const VkAllocationCallbacks *alloc);
void (*CTIL_N(vk_retire_image_view_fn))(VkDevice dev, VkImageView v, const VkAllocationCallbacks *alloc);
/* optional barrier-batch flush hook registered by present.c while a frame is recording */
void (*CTIL_N(vk_flush_barriers_fn))(VkCommandBuffer cb);

static void flush_pending_barriers(VkCommandBuffer cb)
{
	if (CTIL_N(vk_flush_barriers_fn) && cb)
		CTIL_N(vk_flush_barriers_fn)(cb);
}

uint64_t CTIL_N(host_vk_arena_base)(uint8_t *bytes)
{
	return (uint64_t)(uintptr_t)bytes;
}

/* ---- Per-command-buffer state-bind dedup cache ------------------------------------------------ */

#define VK_STATE_MAX_VP 16u
#define VK_STATE_MAX_SC 16u

struct vk_cmd_state {
	uint64_t cb;
	uint64_t gfx_pipeline;
	uint64_t comp_pipeline;
	VkViewport vp[VK_STATE_MAX_VP];
	uint32_t vp_count;
	VkRect2D sc[VK_STATE_MAX_SC];
	uint32_t sc_count;
	float blend[4];
	int blend_valid;
	uint32_t stencil_face;
	uint32_t stencil_ref;
	int stencil_valid;
	uint64_t idx_buf;
	uint64_t idx_off;
	uint32_t idx_type;
	int idx_valid;
};

static struct vk_cmd_state g_vk_state;

void CTIL_N(vk_cmd_state_reset)(uint64_t command_buffer)
{
	if (!command_buffer || g_vk_state.cb == command_buffer) {
		memset(&g_vk_state, 0, sizeof g_vk_state);
		g_vk_state.cb = command_buffer;
	}
}

static struct vk_cmd_state *vk_state_for(uint64_t command_buffer)
{
	if (g_vk_state.cb != command_buffer) {
		memset(&g_vk_state, 0, sizeof g_vk_state);
		g_vk_state.cb = command_buffer;
	}
	return &g_vk_state;
}

void CTIL_N(host_vk_cmd_set_viewport)(uint64_t command_buffer, uint32_t first_viewport,
	uint32_t viewport_count, uint64_t p_viewports)
{
	const VkViewport *vps = (const VkViewport *)(uintptr_t)p_viewports;
	struct vk_cmd_state *st;
	if (!command_buffer || viewport_count == 0 || !vps)
		return;
	st = vk_state_for(command_buffer);
	if (first_viewport == 0 && viewport_count <= VK_STATE_MAX_VP) {
		size_t bytes = (size_t)viewport_count * sizeof *vps;
		if (st->vp_count == viewport_count && memcmp(st->vp, vps, bytes) == 0)
			return;
		memcpy(st->vp, vps, bytes);
		st->vp_count = viewport_count;
	} else {
		st->vp_count = 0;
	}
	vkr_cmd_set_viewport((VkCommandBuffer)(uintptr_t)command_buffer, first_viewport, viewport_count, vps);
}

void CTIL_N(host_vk_cmd_set_scissor)(uint64_t command_buffer, uint32_t first_scissor,
	uint32_t scissor_count, uint64_t p_scissors)
{
	const VkRect2D *scs = (const VkRect2D *)(uintptr_t)p_scissors;
	struct vk_cmd_state *st;
	if (!command_buffer || scissor_count == 0 || !scs)
		return;
	st = vk_state_for(command_buffer);
	if (first_scissor == 0 && scissor_count <= VK_STATE_MAX_SC) {
		size_t bytes = (size_t)scissor_count * sizeof *scs;
		if (st->sc_count == scissor_count && memcmp(st->sc, scs, bytes) == 0)
			return;
		memcpy(st->sc, scs, bytes);
		st->sc_count = scissor_count;
	} else {
		st->sc_count = 0;
	}
	vkr_cmd_set_scissor((VkCommandBuffer)(uintptr_t)command_buffer, first_scissor, scissor_count, scs);
}

void CTIL_N(host_vk_cmd_set_depth_test_enable)(uint64_t command_buffer, uint32_t depth_test_enable)
{
	if (!command_buffer)
		return;
	vkr_cmd_set_dyn_u32((VkCommandBuffer)(uintptr_t)command_buffer, VKR_DYN_DEPTH_TEST_ENABLE, depth_test_enable);
}

void CTIL_N(host_vk_cmd_set_depth_write_enable)(uint64_t command_buffer, uint32_t depth_write_enable)
{
	if (!command_buffer)
		return;
	vkr_cmd_set_dyn_u32((VkCommandBuffer)(uintptr_t)command_buffer, VKR_DYN_DEPTH_WRITE_ENABLE, depth_write_enable);
}

void CTIL_N(host_vk_cmd_set_depth_compare_op)(uint64_t command_buffer, uint32_t depth_compare_op)
{
	if (!command_buffer)
		return;
	vkr_cmd_set_dyn_u32((VkCommandBuffer)(uintptr_t)command_buffer, VKR_DYN_DEPTH_COMPARE_OP, depth_compare_op);
}

void CTIL_N(host_vk_cmd_set_cull_mode)(uint64_t command_buffer, uint32_t cull_mode)
{
	if (!command_buffer)
		return;
	vkr_cmd_set_dyn_u32((VkCommandBuffer)(uintptr_t)command_buffer, VKR_DYN_CULL_MODE, cull_mode);
}

void CTIL_N(host_vk_cmd_set_front_face)(uint64_t command_buffer, uint32_t front_face)
{
	if (!command_buffer)
		return;
	vkr_cmd_set_dyn_u32((VkCommandBuffer)(uintptr_t)command_buffer, VKR_DYN_FRONT_FACE, front_face);
}

void CTIL_N(host_vk_cmd_set_stencil_reference)(uint64_t command_buffer, uint32_t face_mask,
	uint32_t reference)
{
	struct vk_cmd_state *st;
	if (!command_buffer)
		return;
	st = vk_state_for(command_buffer);
	if (st->stencil_valid && st->stencil_face == face_mask && st->stencil_ref == reference)
		return;
	st->stencil_face = face_mask;
	st->stencil_ref = reference;
	st->stencil_valid = 1;
	vkr_cmd_set_stencil_reference((VkCommandBuffer)(uintptr_t)command_buffer, face_mask, reference);
}

void CTIL_N(host_vk_cmd_set_blend_constants)(uint64_t command_buffer, uint64_t blend_constants)
{
	const float *bc = (const float *)(uintptr_t)blend_constants;
	struct vk_cmd_state *st;
	if (!command_buffer || !bc)
		return;
	st = vk_state_for(command_buffer);
	if (st->blend_valid && memcmp(st->blend, bc, sizeof st->blend) == 0)
		return;
	memcpy(st->blend, bc, sizeof st->blend);
	st->blend_valid = 1;
	vkr_cmd_set_blend_constants((VkCommandBuffer)(uintptr_t)command_buffer, bc);
}

/* VK_EXT_extended_dynamic_state3's (vkexts.h: headers without it compile it out, a call then sets nothing) */
void CTIL_N(host_vk_cmd_set_color_blend_equation_ext)(uint64_t command_buffer,
	uint32_t first_attachment, uint32_t attachment_count, uint64_t p_color_blend_equations)
{
#if XSPE_VK_HAS_EXT_EXTENDED_DYNAMIC_STATE3
	static VkDevice fn_dev;
	static PFN_vkCmdSetColorBlendEquationEXT fn;
	if (!command_buffer || attachment_count == 0 || !p_color_blend_equations)
		return;
	if (fn_dev != CTIL_N(vk_device)) {
		fn_dev = CTIL_N(vk_device);
		fn = fn_dev ? (PFN_vkCmdSetColorBlendEquationEXT)vkGetDeviceProcAddr(fn_dev,
			"vkCmdSetColorBlendEquationEXT") : NULL;
	}
	if (fn)
		vkr_cmd_set_color_blend_eq_ext((VkCommandBuffer)(uintptr_t)command_buffer, fn,
			first_attachment, attachment_count,
			(const VkColorBlendEquationEXT *)(uintptr_t)p_color_blend_equations);
#else
	(void)command_buffer, (void)first_attachment, (void)attachment_count, (void)p_color_blend_equations;
#endif
}

void CTIL_N(host_vk_cmd_bind_pipeline)(uint64_t command_buffer, uint32_t pipeline_bind_point,
	uint64_t pipeline)
{
	struct vk_cmd_state *st;
	if (!command_buffer || !pipeline)
		return;
	st = vk_state_for(command_buffer);
	if (pipeline_bind_point == VK_PIPELINE_BIND_POINT_GRAPHICS) {
		if (st->gfx_pipeline == pipeline)
			return;
		st->gfx_pipeline = pipeline;
	} else if (pipeline_bind_point == VK_PIPELINE_BIND_POINT_COMPUTE) {
		if (st->comp_pipeline == pipeline)
			return;
		st->comp_pipeline = pipeline;
	}
	vkr_cmd_bind_pipeline((VkCommandBuffer)(uintptr_t)command_buffer,
		(VkPipelineBindPoint)pipeline_bind_point, (VkPipeline)(uintptr_t)pipeline);
}

void CTIL_N(host_vk_cmd_bind_vertex_buffers)(uint64_t command_buffer, uint32_t first_binding,
	uint32_t binding_count, uint64_t p_buffers, uint64_t p_offsets)
{
	if (!command_buffer || binding_count == 0 || !p_buffers || !p_offsets)
		return;
	vkr_cmd_bind_vertex_buffers((VkCommandBuffer)(uintptr_t)command_buffer, first_binding, binding_count,
		(const VkBuffer *)(uintptr_t)p_buffers, (const VkDeviceSize *)(uintptr_t)p_offsets);
}

void CTIL_N(host_vk_cmd_bind_index_buffer)(uint64_t command_buffer, uint64_t buffer, uint64_t offset,
	uint32_t index_type)
{
	struct vk_cmd_state *st;
	if (!command_buffer || !buffer)
		return;
	st = vk_state_for(command_buffer);
	if (st->idx_valid && st->idx_buf == buffer && st->idx_off == offset && st->idx_type == index_type)
		return;
	st->idx_buf = buffer;
	st->idx_off = offset;
	st->idx_type = index_type;
	st->idx_valid = 1;
	vkr_cmd_bind_index_buffer((VkCommandBuffer)(uintptr_t)command_buffer, (VkBuffer)(uintptr_t)buffer,
		offset, (VkIndexType)index_type);
}

void CTIL_N(host_vk_cmd_begin_rendering)(uint64_t command_buffer, uint64_t p_rendering_info)
{
	if (!command_buffer || !p_rendering_info)
		return;
	flush_pending_barriers((VkCommandBuffer)(uintptr_t)command_buffer);
	vkr_cmd_begin_rendering((VkCommandBuffer)(uintptr_t)command_buffer,
		(const VkRenderingInfo *)(uintptr_t)p_rendering_info);
}

void CTIL_N(host_vk_cmd_end_rendering)(uint64_t command_buffer)
{
	if (!command_buffer)
		return;
	flush_pending_barriers((VkCommandBuffer)(uintptr_t)command_buffer);
	vkr_cmd_end_rendering((VkCommandBuffer)(uintptr_t)command_buffer);
}

void CTIL_N(host_vk_cmd_draw)(uint64_t command_buffer, uint32_t vertex_count, uint32_t instance_count,
	uint32_t first_vertex, uint32_t first_instance)
{
	if (!command_buffer || vertex_count == 0 || instance_count == 0)
		return;
	flush_pending_barriers((VkCommandBuffer)(uintptr_t)command_buffer);
	vkr_cmd_draw((VkCommandBuffer)(uintptr_t)command_buffer, vertex_count, instance_count, first_vertex,
		first_instance);
}

void CTIL_N(host_vk_cmd_draw_indexed)(uint64_t command_buffer, uint32_t index_count,
	uint32_t instance_count, uint32_t first_index, int32_t vertex_offset, uint32_t first_instance)
{
	if (!command_buffer || index_count == 0 || instance_count == 0)
		return;
	flush_pending_barriers((VkCommandBuffer)(uintptr_t)command_buffer);
	vkr_cmd_draw_indexed((VkCommandBuffer)(uintptr_t)command_buffer, index_count, instance_count,
		first_index, vertex_offset, first_instance);
}

void CTIL_N(host_vk_cmd_draw_indirect)(uint64_t command_buffer, uint64_t buffer, uint64_t offset,
	uint32_t draw_count, uint32_t stride)
{
	if (!command_buffer || !buffer || draw_count == 0 || (offset & 3u) != 0 ||
	    (draw_count > 1 && (stride < 16u || (stride & 3u) != 0)))
		return;
	flush_pending_barriers((VkCommandBuffer)(uintptr_t)command_buffer);
	vkr_cmd_draw_indirect((VkCommandBuffer)(uintptr_t)command_buffer, (VkBuffer)(uintptr_t)buffer,
		(VkDeviceSize)offset, draw_count, stride, 0u);
}

void CTIL_N(host_vk_cmd_draw_indexed_indirect)(uint64_t command_buffer, uint64_t buffer, uint64_t offset,
	uint32_t draw_count, uint32_t stride)
{
	if (!command_buffer || !buffer || draw_count == 0 || (offset & 3u) != 0 ||
	    (draw_count > 1 && (stride < 20u || (stride & 3u) != 0)))
		return;
	flush_pending_barriers((VkCommandBuffer)(uintptr_t)command_buffer);
	vkr_cmd_draw_indirect((VkCommandBuffer)(uintptr_t)command_buffer, (VkBuffer)(uintptr_t)buffer,
		(VkDeviceSize)offset, draw_count, stride, 1u);
}


struct vk_gfx_pso_job {
	VkDevice dev;
	VkPipelineCache cache;
	uint32_t count;
	const VkGraphicsPipelineCreateInfo *infos;
	const VkAllocationCallbacks *alloc;
	VkPipeline *out;
	VkResult r;
};

static int vk_gfx_pso_compile_fn(void *arg, uint64_t *out_handle)
{
	struct vk_gfx_pso_job *j = (struct vk_gfx_pso_job *)arg;
	j->r = vkCreateGraphicsPipelines(j->dev, j->cache, j->count, j->infos, j->alloc, j->out);
	if (out_handle)
		*out_handle = (j->r == VK_SUCCESS && j->count > 0 && j->out)
			? (uint64_t)(uintptr_t)j->out[0]
			: 0;
	return j->r == VK_SUCCESS ? 0 : -1;
}

int32_t CTIL_N(host_vk_create_graphics_pipelines)(uint64_t device, uint64_t pipeline_cache,
	uint32_t create_info_count, uint64_t p_create_infos, uint64_t p_allocator, uint64_t p_pipelines)
{
	VkDevice dev = (VkDevice)(uintptr_t)device;
	VkPipelineCache cache = (VkPipelineCache)(uintptr_t)pipeline_cache;
	VkResult r;
	if (!dev || create_info_count == 0 || !p_create_infos || !p_pipelines)
		return (int32_t)VK_ERROR_INITIALIZATION_FAILED;
	if (cache == VK_NULL_HANDLE && dev == CTIL_N(vk_device) && CTIL_N(vk_pipeline_cache) != VK_NULL_HANDLE)
		cache = CTIL_N(vk_pipeline_cache);
	if (!g_pipeline_record.on && !g_pipeline_record.inner) {
		struct vk_gfx_pso_job job;
		uint64_t handle = 0;
		job.dev = dev;
		job.cache = cache;
		job.count = create_info_count;
		job.infos = (const VkGraphicsPipelineCreateInfo *)(uintptr_t)p_create_infos;
		job.alloc = (const VkAllocationCallbacks *)(uintptr_t)p_allocator;
		job.out = (VkPipeline *)(uintptr_t)p_pipelines;
		job.r = VK_ERROR_INITIALIZATION_FAILED;
		if (dev == CTIL_N(vk_device) && CTIL_N(vk_pso_q))
			(void)async_pso_compile(CTIL_N(vk_pso_q), vk_gfx_pso_compile_fn, &job, &handle);
		else
			(void)vk_gfx_pso_compile_fn(&job, &handle);
		r = job.r;
	} else {
		r = vk_record_graphics_pipelines(dev, cache, create_info_count,
			(const VkGraphicsPipelineCreateInfo *)(uintptr_t)p_create_infos,
			(const VkAllocationCallbacks *)(uintptr_t)p_allocator, (VkPipeline *)(uintptr_t)p_pipelines);
	}
	if (r == VK_SUCCESS && cache != VK_NULL_HANDLE && cache == CTIL_N(vk_pipeline_cache))
		CTIL_N(vk_pipeline_cache_used) = 1u;
	return (int32_t)r;
}

void CTIL_N(host_vk_cmd_clear_attachments)(uint64_t command_buffer, uint32_t attachment_count,
	uint64_t p_attachments, uint32_t rect_count, uint64_t p_rects)
{
	if (!command_buffer || attachment_count == 0 || !p_attachments || rect_count == 0 || !p_rects)
		return;
	flush_pending_barriers((VkCommandBuffer)(uintptr_t)command_buffer);
	vkr_cmd_clear_attachments((VkCommandBuffer)(uintptr_t)command_buffer, attachment_count,
		(const VkClearAttachment *)(uintptr_t)p_attachments, rect_count,
		(const VkClearRect *)(uintptr_t)p_rects);
}

int32_t CTIL_N(host_vk_create_shader_module)(uint64_t device, uint64_t p_create_info, uint64_t p_allocator,
	uint64_t p_shader_module)
{
	const VkShaderModuleCreateInfo *info = (const VkShaderModuleCreateInfo *)(uintptr_t)p_create_info;
	VkShaderModule *out = (VkShaderModule *)(uintptr_t)p_shader_module;
	VkResult r;
	if (!device || !info || !out || info->codeSize == 0 || (info->codeSize & 3u) != 0 || !info->pCode)
		return (int32_t)VK_ERROR_INITIALIZATION_FAILED;
	r = vkCreateShaderModule((VkDevice)(uintptr_t)device, info,
		(const VkAllocationCallbacks *)(uintptr_t)p_allocator, out);
	if (r == VK_SUCCESS && g_pipeline_record.on)
		vk_record_module_add(*out, info);
	return (int32_t)r;
}

void CTIL_N(host_vk_destroy_shader_module)(uint64_t device, uint64_t shader_module, uint64_t p_allocator)
{
	VkShaderModule m = (VkShaderModule)(uintptr_t)shader_module;
	if (!device || !m)
		return;
	if (g_pipeline_record.on)
		vk_record_module_drop(m);
	vkDestroyShaderModule((VkDevice)(uintptr_t)device, m, (const VkAllocationCallbacks *)(uintptr_t)p_allocator);
}

void CTIL_N(host_vk_destroy_pipeline)(uint64_t device, uint64_t pipeline, uint64_t p_allocator)
{
	VkPipeline p = (VkPipeline)(uintptr_t)pipeline;
	if (!device || !p)
		return;
	if (g_pipeline_record.on)
		vk_record_library_drop(p);
	vkr_drain_before_destroy();
	vkDestroyPipeline((VkDevice)(uintptr_t)device, p, (const VkAllocationCallbacks *)(uintptr_t)p_allocator);
}

int32_t CTIL_N(host_vk_create_sampler)(uint64_t device, uint64_t p_create_info, uint64_t p_allocator,
	uint64_t p_sampler)
{
	const VkSamplerCreateInfo *info = (const VkSamplerCreateInfo *)(uintptr_t)p_create_info;
	VkSampler *out = (VkSampler *)(uintptr_t)p_sampler;
	VkResult r;
	if (!device || !info || !out)
		return (int32_t)VK_ERROR_INITIALIZATION_FAILED;
	r = vkCreateSampler((VkDevice)(uintptr_t)device, info,
		(const VkAllocationCallbacks *)(uintptr_t)p_allocator, out);
	if (r == VK_SUCCESS && g_pipeline_record.on)
		vk_record_sampler_add(*out, info);
	return (int32_t)r;
}

void CTIL_N(host_vk_destroy_sampler)(uint64_t device, uint64_t sampler, uint64_t p_allocator)
{
	VkDevice dev = (VkDevice)(uintptr_t)device;
	VkSampler s = (VkSampler)(uintptr_t)sampler;
	const VkAllocationCallbacks *alloc = (const VkAllocationCallbacks *)(uintptr_t)p_allocator;
	if (g_pipeline_record.on)
		vk_record_sampler_drop(s);
	if (!dev || !s)
		return;
	if (!alloc && CTIL_N(vk_retire_sampler_fn)) {
		CTIL_N(vk_retire_sampler_fn)(dev, s, alloc);
		return;
	}
	vkr_drain_before_destroy();
	vkDestroySampler(dev, s, alloc);
}

int32_t CTIL_N(host_vk_create_image_view)(uint64_t device, uint64_t p_create_info, uint64_t p_allocator,
	uint64_t p_view)
{
	if (!device || !p_create_info || !p_view)
		return (int32_t)VK_ERROR_INITIALIZATION_FAILED;
	return vkCreateImageView((VkDevice)(uintptr_t)device,
		(const VkImageViewCreateInfo *)(uintptr_t)p_create_info,
		(const VkAllocationCallbacks *)(uintptr_t)p_allocator, (VkImageView *)(uintptr_t)p_view);
}

void CTIL_N(host_vk_destroy_image_view)(uint64_t device, uint64_t image_view, uint64_t p_allocator)
{
	VkDevice dev = (VkDevice)(uintptr_t)device;
	VkImageView v = (VkImageView)(uintptr_t)image_view;
	const VkAllocationCallbacks *alloc = (const VkAllocationCallbacks *)(uintptr_t)p_allocator;
	if (!dev || !v)
		return;
	if (!alloc && CTIL_N(vk_retire_image_view_fn)) {
		CTIL_N(vk_retire_image_view_fn)(dev, v, alloc);
		return;
	}
	vkr_drain_before_destroy();
	vkDestroyImageView(dev, v, alloc);
}

void CTIL_N(host_vk_cmd_push_descriptor_set)(uint64_t command_buffer, uint32_t pipeline_bind_point,
	uint64_t layout, uint32_t set, uint32_t descriptor_write_count, uint64_t p_descriptor_writes)
{
	static VkDevice fn_dev;
	static PFN_vkCmdPushDescriptorSetKHR fn;
	if (!command_buffer || !layout || descriptor_write_count == 0 || !p_descriptor_writes)
		return;
	if (fn_dev != CTIL_N(vk_device)) {
		fn_dev = CTIL_N(vk_device);
		fn = fn_dev ? (PFN_vkCmdPushDescriptorSetKHR)vkGetDeviceProcAddr(fn_dev,
			"vkCmdPushDescriptorSetKHR") : NULL;
	}
	if (fn)
		vkr_cmd_push_descriptor_set((VkCommandBuffer)(uintptr_t)command_buffer, fn,
			(VkPipelineBindPoint)pipeline_bind_point, (VkPipelineLayout)(uintptr_t)layout, set,
			descriptor_write_count, (const VkWriteDescriptorSet *)(uintptr_t)p_descriptor_writes);
}

int32_t CTIL_N(host_vk_allocate_descriptor_sets)(uint64_t device, uint64_t p_allocate_info, uint64_t p_descriptor_sets)
{
	if (!device || !p_allocate_info || !p_descriptor_sets)
		return (int32_t)VK_ERROR_INITIALIZATION_FAILED;
	return vkAllocateDescriptorSets((VkDevice)(uintptr_t)device,
		(const VkDescriptorSetAllocateInfo *)(uintptr_t)p_allocate_info,
		(VkDescriptorSet *)(uintptr_t)p_descriptor_sets);
}

void CTIL_N(host_vk_update_descriptor_sets)(uint64_t device, uint32_t descriptor_write_count,
	uint64_t p_descriptor_writes, uint32_t descriptor_copy_count, uint64_t p_descriptor_copies)
{
	if (!device || (descriptor_write_count && !p_descriptor_writes) || (descriptor_copy_count && !p_descriptor_copies))
		return;
	if (descriptor_write_count == 0 && descriptor_copy_count == 0)
		return;
	vkUpdateDescriptorSets((VkDevice)(uintptr_t)device, descriptor_write_count,
		(const VkWriteDescriptorSet *)(uintptr_t)p_descriptor_writes, descriptor_copy_count,
		(const VkCopyDescriptorSet *)(uintptr_t)p_descriptor_copies);
}

void CTIL_N(host_vk_cmd_bind_descriptor_sets)(uint64_t command_buffer, uint32_t pipeline_bind_point,
	uint64_t layout, uint32_t first_set, uint32_t descriptor_set_count, uint64_t p_descriptor_sets,
	uint32_t dynamic_offset_count, uint64_t p_dynamic_offsets)
{
	if (!command_buffer || !layout || descriptor_set_count == 0 || !p_descriptor_sets ||
	    (dynamic_offset_count && !p_dynamic_offsets))
		return;
	vkr_cmd_bind_descriptor_sets((VkCommandBuffer)(uintptr_t)command_buffer, (VkPipelineBindPoint)pipeline_bind_point,
		(VkPipelineLayout)(uintptr_t)layout, first_set, descriptor_set_count,
		(const VkDescriptorSet *)(uintptr_t)p_descriptor_sets, dynamic_offset_count,
		(const uint32_t *)(uintptr_t)p_dynamic_offsets);
}
