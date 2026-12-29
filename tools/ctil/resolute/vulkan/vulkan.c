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
	vkCmdSetViewport((VkCommandBuffer)(uintptr_t)command_buffer, first_viewport, viewport_count, vps);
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
	vkCmdSetScissor((VkCommandBuffer)(uintptr_t)command_buffer, first_scissor, scissor_count, scs);
}

void CTIL_N(host_vk_cmd_set_depth_test_enable)(uint64_t command_buffer, uint32_t depth_test_enable)
{
	if (!command_buffer)
		return;
	vkCmdSetDepthTestEnable((VkCommandBuffer)(uintptr_t)command_buffer, depth_test_enable);
}

void CTIL_N(host_vk_cmd_set_depth_write_enable)(uint64_t command_buffer, uint32_t depth_write_enable)
{
	if (!command_buffer)
		return;
	vkCmdSetDepthWriteEnable((VkCommandBuffer)(uintptr_t)command_buffer, depth_write_enable);
}

void CTIL_N(host_vk_cmd_set_depth_compare_op)(uint64_t command_buffer, uint32_t depth_compare_op)
{
	if (!command_buffer)
		return;
	vkCmdSetDepthCompareOp((VkCommandBuffer)(uintptr_t)command_buffer, (VkCompareOp)depth_compare_op);
}

void CTIL_N(host_vk_cmd_set_cull_mode)(uint64_t command_buffer, uint32_t cull_mode)
{
	if (!command_buffer)
		return;
	vkCmdSetCullMode((VkCommandBuffer)(uintptr_t)command_buffer, cull_mode);
}

void CTIL_N(host_vk_cmd_set_front_face)(uint64_t command_buffer, uint32_t front_face)
{
	if (!command_buffer)
		return;
	vkCmdSetFrontFace((VkCommandBuffer)(uintptr_t)command_buffer, (VkFrontFace)front_face);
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
	vkCmdSetStencilReference((VkCommandBuffer)(uintptr_t)command_buffer, face_mask, reference);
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
	vkCmdSetBlendConstants((VkCommandBuffer)(uintptr_t)command_buffer, bc);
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
		fn((VkCommandBuffer)(uintptr_t)command_buffer, first_attachment, attachment_count,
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
	vkCmdBindPipeline((VkCommandBuffer)(uintptr_t)command_buffer,
		(VkPipelineBindPoint)pipeline_bind_point, (VkPipeline)(uintptr_t)pipeline);
}

void CTIL_N(host_vk_cmd_bind_vertex_buffers)(uint64_t command_buffer, uint32_t first_binding,
	uint32_t binding_count, uint64_t p_buffers, uint64_t p_offsets)
{
	if (!command_buffer || binding_count == 0 || !p_buffers || !p_offsets)
		return;
	vkCmdBindVertexBuffers((VkCommandBuffer)(uintptr_t)command_buffer, first_binding, binding_count,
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
	vkCmdBindIndexBuffer((VkCommandBuffer)(uintptr_t)command_buffer, (VkBuffer)(uintptr_t)buffer,
		offset, (VkIndexType)index_type);
}

void CTIL_N(host_vk_cmd_begin_rendering)(uint64_t command_buffer, uint64_t p_rendering_info)
{
	if (!command_buffer || !p_rendering_info)
		return;
	flush_pending_barriers((VkCommandBuffer)(uintptr_t)command_buffer);
	vkCmdBeginRendering((VkCommandBuffer)(uintptr_t)command_buffer,
		(const VkRenderingInfo *)(uintptr_t)p_rendering_info);
}

void CTIL_N(host_vk_cmd_end_rendering)(uint64_t command_buffer)
{
	if (!command_buffer)
		return;
	flush_pending_barriers((VkCommandBuffer)(uintptr_t)command_buffer);
	vkCmdEndRendering((VkCommandBuffer)(uintptr_t)command_buffer);
}

void CTIL_N(host_vk_cmd_draw)(uint64_t command_buffer, uint32_t vertex_count, uint32_t instance_count,
	uint32_t first_vertex, uint32_t first_instance)
{
	if (!command_buffer || vertex_count == 0 || instance_count == 0)
		return;
	flush_pending_barriers((VkCommandBuffer)(uintptr_t)command_buffer);
	vkCmdDraw((VkCommandBuffer)(uintptr_t)command_buffer, vertex_count, instance_count, first_vertex,
		first_instance);
}

void CTIL_N(host_vk_cmd_draw_indexed)(uint64_t command_buffer, uint32_t index_count,
	uint32_t instance_count, uint32_t first_index, int32_t vertex_offset, uint32_t first_instance)
{
	if (!command_buffer || index_count == 0 || instance_count == 0)
		return;
	flush_pending_barriers((VkCommandBuffer)(uintptr_t)command_buffer);
	vkCmdDrawIndexed((VkCommandBuffer)(uintptr_t)command_buffer, index_count, instance_count,
		first_index, vertex_offset, first_instance);
}

void CTIL_N(host_vk_cmd_draw_indirect)(uint64_t command_buffer, uint64_t buffer, uint64_t offset,
	uint32_t draw_count, uint32_t stride)
{
	if (!command_buffer || !buffer || draw_count == 0 || (offset & 3u) != 0 ||
	    (draw_count > 1 && (stride < 16u || (stride & 3u) != 0)))
		return;
	flush_pending_barriers((VkCommandBuffer)(uintptr_t)command_buffer);
	vkCmdDrawIndirect((VkCommandBuffer)(uintptr_t)command_buffer, (VkBuffer)(uintptr_t)buffer,
		(VkDeviceSize)offset, draw_count, stride);
}

void CTIL_N(host_vk_cmd_draw_indexed_indirect)(uint64_t command_buffer, uint64_t buffer, uint64_t offset,
	uint32_t draw_count, uint32_t stride)
{
	if (!command_buffer || !buffer || draw_count == 0 || (offset & 3u) != 0 ||
	    (draw_count > 1 && (stride < 20u || (stride & 3u) != 0)))
		return;
	flush_pending_barriers((VkCommandBuffer)(uintptr_t)command_buffer);
	vkCmdDrawIndexedIndirect((VkCommandBuffer)(uintptr_t)command_buffer, (VkBuffer)(uintptr_t)buffer,
		(VkDeviceSize)offset, draw_count, stride);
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

static uint64_t vk_fnv1a(uint64_t h, const void *data, size_t n)
{
	const uint8_t *p = (const uint8_t *)data;
	size_t i;
	for (i = 0; i < n; i++) {
		h ^= (uint64_t)p[i];
		h *= 1099511628211ull;
	}
	return h;
}

static void *vk_dup_bytes(const void *src, size_t n)
{
	void *p;
	if (!src || n == 0)
		return NULL;
	p = malloc(n);
	if (p)
		memcpy(p, src, n);
	return p;
}

/* Deep-copy known pNext chains for VkGraphicsPipelineCreateInfo and sub-structs.
 * Returns 0 on success, -1 on OOM or unrecognized sType (caller falls back to sync). */
static int vk_clone_pnext_chain(const void *head, void **out_head, void ***ptrs, uint32_t *nptrs, uint32_t cap,
	uint64_t *hash)
{
	const VkBaseInStructure *cur = (const VkBaseInStructure *)head;
	void **tail = out_head;
	*out_head = NULL;
	while (cur) {
		void *copy = NULL;
		if (*nptrs + 2u > cap)
			return -1;
		*hash = vk_fnv1a(*hash, &cur->sType, sizeof cur->sType);
		switch (cur->sType) {
		case VK_STRUCTURE_TYPE_PIPELINE_RENDERING_CREATE_INFO: {
			const VkPipelineRenderingCreateInfo *s = (const VkPipelineRenderingCreateInfo *)cur;
			VkPipelineRenderingCreateInfo *d = (VkPipelineRenderingCreateInfo *)vk_dup_bytes(s, sizeof *s);
			if (!d)
				return -1;
			d->pNext = NULL;
			d->pColorAttachmentFormats = NULL;
			(*ptrs)[(*nptrs)++] = d;
			if (s->colorAttachmentCount > 0 && s->pColorAttachmentFormats) {
				size_t sz = (size_t)s->colorAttachmentCount * sizeof(VkFormat);
				VkFormat *fmts = (VkFormat *)vk_dup_bytes(s->pColorAttachmentFormats, sz);
				if (!fmts)
					return -1;
				(*ptrs)[(*nptrs)++] = fmts;
				d->pColorAttachmentFormats = fmts;
				*hash = vk_fnv1a(*hash, fmts, sz);
			}
			*hash = vk_fnv1a(*hash, &s->viewMask, sizeof s->viewMask);
			*hash = vk_fnv1a(*hash, &s->colorAttachmentCount, sizeof s->colorAttachmentCount);
			*hash = vk_fnv1a(*hash, &s->depthAttachmentFormat, sizeof s->depthAttachmentFormat);
			*hash = vk_fnv1a(*hash, &s->stencilAttachmentFormat, sizeof s->stencilAttachmentFormat);
			copy = d;
			break;
		}
		case VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_DEPTH_CLIP_CONTROL_CREATE_INFO_EXT: {
			const VkPipelineViewportDepthClipControlCreateInfoEXT *s =
				(const VkPipelineViewportDepthClipControlCreateInfoEXT *)cur;
			VkPipelineViewportDepthClipControlCreateInfoEXT *d =
				(VkPipelineViewportDepthClipControlCreateInfoEXT *)vk_dup_bytes(s, sizeof *s);
			if (!d)
				return -1;
			d->pNext = NULL;
			(*ptrs)[(*nptrs)++] = d;
			*hash = vk_fnv1a(*hash, &s->negativeOneToOne, sizeof s->negativeOneToOne);
			copy = d;
			break;
		}
		case VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_DEPTH_CLIP_STATE_CREATE_INFO_EXT: {
			const VkPipelineRasterizationDepthClipStateCreateInfoEXT *s =
				(const VkPipelineRasterizationDepthClipStateCreateInfoEXT *)cur;
			VkPipelineRasterizationDepthClipStateCreateInfoEXT *d =
				(VkPipelineRasterizationDepthClipStateCreateInfoEXT *)vk_dup_bytes(s, sizeof *s);
			if (!d)
				return -1;
			d->pNext = NULL;
			(*ptrs)[(*nptrs)++] = d;
			*hash = vk_fnv1a(*hash, &s->flags, sizeof s->flags);
			*hash = vk_fnv1a(*hash, &s->depthClipEnable, sizeof s->depthClipEnable);
			copy = d;
			break;
		}
		case VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_PROVOKING_VERTEX_STATE_CREATE_INFO_EXT: {
			const VkPipelineRasterizationProvokingVertexStateCreateInfoEXT *s =
				(const VkPipelineRasterizationProvokingVertexStateCreateInfoEXT *)cur;
			VkPipelineRasterizationProvokingVertexStateCreateInfoEXT *d =
				(VkPipelineRasterizationProvokingVertexStateCreateInfoEXT *)vk_dup_bytes(s, sizeof *s);
			if (!d)
				return -1;
			d->pNext = NULL;
			(*ptrs)[(*nptrs)++] = d;
			*hash = vk_fnv1a(*hash, &s->provokingVertexMode, sizeof s->provokingVertexMode);
			copy = d;
			break;
		}
		case VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_LINE_STATE_CREATE_INFO: {
			const VkPipelineRasterizationLineStateCreateInfo *s =
				(const VkPipelineRasterizationLineStateCreateInfo *)cur;
			VkPipelineRasterizationLineStateCreateInfo *d =
				(VkPipelineRasterizationLineStateCreateInfo *)vk_dup_bytes(s, sizeof *s);
			if (!d)
				return -1;
			d->pNext = NULL;
			(*ptrs)[(*nptrs)++] = d;
			*hash = vk_fnv1a(*hash, &s->lineRasterizationMode, sizeof s->lineRasterizationMode);
			*hash = vk_fnv1a(*hash, &s->stippledLineEnable, sizeof s->stippledLineEnable);
			*hash = vk_fnv1a(*hash, &s->lineStippleFactor, sizeof s->lineStippleFactor);
			*hash = vk_fnv1a(*hash, &s->lineStipplePattern, sizeof s->lineStipplePattern);
			copy = d;
			break;
		}
		case VK_STRUCTURE_TYPE_PIPELINE_COLOR_WRITE_CREATE_INFO_EXT: {
			const VkPipelineColorWriteCreateInfoEXT *s = (const VkPipelineColorWriteCreateInfoEXT *)cur;
			VkPipelineColorWriteCreateInfoEXT *d =
				(VkPipelineColorWriteCreateInfoEXT *)vk_dup_bytes(s, sizeof *s);
			if (!d)
				return -1;
			d->pNext = NULL;
			d->pColorWriteEnables = NULL;
			(*ptrs)[(*nptrs)++] = d;
			if (s->attachmentCount > 0 && s->pColorWriteEnables) {
				size_t sz = (size_t)s->attachmentCount * sizeof(VkBool32);
				VkBool32 *en = (VkBool32 *)vk_dup_bytes(s->pColorWriteEnables, sz);
				if (!en)
					return -1;
				(*ptrs)[(*nptrs)++] = en;
				d->pColorWriteEnables = en;
				*hash = vk_fnv1a(*hash, en, sz);
			}
			*hash = vk_fnv1a(*hash, &s->attachmentCount, sizeof s->attachmentCount);
			copy = d;
			break;
		}
		default:
			return -1;
		}
		*tail = copy;
		tail = (void **)&((VkBaseOutStructure *)copy)->pNext;
		cur = cur->pNext;
	}
	return 0;
}

#define VK_PSO_CLONE_MAX_PTRS 64u

struct vk_gfx_pso_async_job {
	VkDevice dev;
	VkPipelineCache cache;
	VkGraphicsPipelineCreateInfo info;
	void *owned[VK_PSO_CLONE_MAX_PTRS];
	uint32_t owned_n;
	int use_cache_flag;
};

static void vk_gfx_pso_async_cleanup(void *arg)
{
	struct vk_gfx_pso_async_job *j = (struct vk_gfx_pso_async_job *)arg;
	uint32_t i;
	if (!j)
		return;
	for (i = 0u; i < j->owned_n; i++)
		free(j->owned[i]);
	free(j);
}

static void vk_gfx_pso_drop_handle(void *ctx, uint64_t handle)
{
	VkDevice dev = (VkDevice)ctx;
	VkPipeline pipe = (VkPipeline)(uintptr_t)handle;
	if (dev && pipe != VK_NULL_HANDLE)
		vkDestroyPipeline(dev, pipe, NULL);
}

static int vk_gfx_pso_async_compile_fn(void *arg, uint64_t *out_handle)
{
	struct vk_gfx_pso_async_job *j = (struct vk_gfx_pso_async_job *)arg;
	VkPipeline pipe = VK_NULL_HANDLE;
	VkResult r = vkCreateGraphicsPipelines(j->dev, j->cache, 1u, &j->info, NULL, &pipe);
	if (r == VK_SUCCESS && pipe != VK_NULL_HANDLE && j->use_cache_flag) {
#if defined(_MSC_VER)
		InterlockedExchange((volatile LONG *)&CTIL_N(vk_pipeline_cache_used), 1);
#else
		__atomic_store_n(&CTIL_N(vk_pipeline_cache_used), 1u, __ATOMIC_RELEASE);
#endif
	}
	if (out_handle)
		*out_handle = (r == VK_SUCCESS) ? (uint64_t)(uintptr_t)pipe : 0u;
	return r == VK_SUCCESS ? 0 : (int)r;
}

static struct vk_gfx_pso_async_job *vk_gfx_pso_clone_job(VkDevice dev, VkPipelineCache cache,
	const VkGraphicsPipelineCreateInfo *src, uint64_t *out_key)
{
	struct vk_gfx_pso_async_job *j = (struct vk_gfx_pso_async_job *)calloc(1, sizeof *j);
	void **ptrs;
	uint64_t h = 0xCBF29CE484222325ull;
	void *pnext_copy = NULL;
	uint32_t i;
	if (!j)
		return NULL;
	ptrs = j->owned;
	j->dev = dev;
	j->cache = cache;
	j->info = *src;
	j->info.pNext = NULL;
	j->info.pStages = NULL;
	j->info.pVertexInputState = NULL;
	j->info.pInputAssemblyState = NULL;
	j->info.pTessellationState = NULL;
	j->info.pViewportState = NULL;
	j->info.pRasterizationState = NULL;
	j->info.pMultisampleState = NULL;
	j->info.pDepthStencilState = NULL;
	j->info.pColorBlendState = NULL;
	j->info.pDynamicState = NULL;
	j->use_cache_flag = (cache != VK_NULL_HANDLE && cache == CTIL_N(vk_pipeline_cache)) ? 1 : 0;

	h = vk_fnv1a(h, &src->flags, sizeof src->flags);
	h = vk_fnv1a(h, &src->layout, sizeof src->layout);
	h = vk_fnv1a(h, &src->renderPass, sizeof src->renderPass);
	h = vk_fnv1a(h, &src->subpass, sizeof src->subpass);
	if (vk_clone_pnext_chain(src->pNext, &pnext_copy, &ptrs, &j->owned_n, VK_PSO_CLONE_MAX_PTRS, &h) != 0)
		goto fail;
	j->info.pNext = pnext_copy;

	if (src->stageCount > 0 && src->pStages) {
		size_t sz = (size_t)src->stageCount * sizeof(VkPipelineShaderStageCreateInfo);
		VkPipelineShaderStageCreateInfo *stages = (VkPipelineShaderStageCreateInfo *)vk_dup_bytes(src->pStages, sz);
		if (!stages || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
			free(stages);
			goto fail;
		}
		j->owned[j->owned_n++] = stages;
		j->info.pStages = stages;
		for (i = 0u; i < src->stageCount; i++) {
			stages[i].pNext = NULL;
			stages[i].pName = NULL;
			stages[i].pSpecializationInfo = NULL;
			if (src->pStages[i].pNext)
				goto fail;
			h = vk_fnv1a(h, &src->pStages[i].flags, sizeof src->pStages[i].flags);
			h = vk_fnv1a(h, &src->pStages[i].stage, sizeof src->pStages[i].stage);
			h = vk_fnv1a(h, &src->pStages[i].module, sizeof src->pStages[i].module);
			if (src->pStages[i].pName) {
				size_t nlen = strlen(src->pStages[i].pName) + 1u;
				char *nm = (char *)vk_dup_bytes(src->pStages[i].pName, nlen);
				if (!nm || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
					free(nm);
					goto fail;
				}
				j->owned[j->owned_n++] = nm;
				stages[i].pName = nm;
				h = vk_fnv1a(h, nm, nlen);
			}
			if (src->pStages[i].pSpecializationInfo) {
				const VkSpecializationInfo *si = src->pStages[i].pSpecializationInfo;
				VkSpecializationInfo *dsi = (VkSpecializationInfo *)vk_dup_bytes(si, sizeof *si);
				if (!dsi || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
					free(dsi);
					goto fail;
				}
				dsi->pMapEntries = NULL;
				dsi->pData = NULL;
				j->owned[j->owned_n++] = dsi;
				stages[i].pSpecializationInfo = dsi;
				if (si->mapEntryCount > 0 && si->pMapEntries) {
					size_t msz = (size_t)si->mapEntryCount * sizeof(VkSpecializationMapEntry);
					VkSpecializationMapEntry *me =
						(VkSpecializationMapEntry *)vk_dup_bytes(si->pMapEntries, msz);
					if (!me || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
						free(me);
						goto fail;
					}
					j->owned[j->owned_n++] = me;
					dsi->pMapEntries = me;
					h = vk_fnv1a(h, me, msz);
				}
				if (si->dataSize > 0 && si->pData) {
					void *sd = vk_dup_bytes(si->pData, si->dataSize);
					if (!sd || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
						free(sd);
						goto fail;
					}
					j->owned[j->owned_n++] = sd;
					dsi->pData = sd;
					h = vk_fnv1a(h, sd, si->dataSize);
				}
			}
		}
	}

	if (src->pVertexInputState) {
		const VkPipelineVertexInputStateCreateInfo *s = src->pVertexInputState;
		VkPipelineVertexInputStateCreateInfo *d =
			(VkPipelineVertexInputStateCreateInfo *)vk_dup_bytes(s, sizeof *s);
		if (!d || s->pNext || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
			free(d);
			goto fail;
		}
		d->pNext = NULL;
		d->pVertexBindingDescriptions = NULL;
		d->pVertexAttributeDescriptions = NULL;
		j->owned[j->owned_n++] = d;
		j->info.pVertexInputState = d;
		h = vk_fnv1a(h, &s->vertexBindingDescriptionCount, sizeof s->vertexBindingDescriptionCount);
		h = vk_fnv1a(h, &s->vertexAttributeDescriptionCount, sizeof s->vertexAttributeDescriptionCount);
		if (s->vertexBindingDescriptionCount > 0 && s->pVertexBindingDescriptions) {
			size_t sz = (size_t)s->vertexBindingDescriptionCount * sizeof(VkVertexInputBindingDescription);
			VkVertexInputBindingDescription *b =
				(VkVertexInputBindingDescription *)vk_dup_bytes(s->pVertexBindingDescriptions, sz);
			if (!b || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
				free(b);
				goto fail;
			}
			j->owned[j->owned_n++] = b;
			d->pVertexBindingDescriptions = b;
			h = vk_fnv1a(h, b, sz);
		}
		if (s->vertexAttributeDescriptionCount > 0 && s->pVertexAttributeDescriptions) {
			size_t sz = (size_t)s->vertexAttributeDescriptionCount * sizeof(VkVertexInputAttributeDescription);
			VkVertexInputAttributeDescription *a =
				(VkVertexInputAttributeDescription *)vk_dup_bytes(s->pVertexAttributeDescriptions, sz);
			if (!a || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
				free(a);
				goto fail;
			}
			j->owned[j->owned_n++] = a;
			d->pVertexAttributeDescriptions = a;
			h = vk_fnv1a(h, a, sz);
		}
	}

	if (src->pInputAssemblyState) {
		const VkPipelineInputAssemblyStateCreateInfo *s = src->pInputAssemblyState;
		VkPipelineInputAssemblyStateCreateInfo *d =
			(VkPipelineInputAssemblyStateCreateInfo *)vk_dup_bytes(s, sizeof *s);
		if (!d || s->pNext || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
			free(d);
			goto fail;
		}
		d->pNext = NULL;
		j->owned[j->owned_n++] = d;
		j->info.pInputAssemblyState = d;
		h = vk_fnv1a(h, &s->topology, sizeof s->topology);
		h = vk_fnv1a(h, &s->primitiveRestartEnable, sizeof s->primitiveRestartEnable);
	}

	if (src->pTessellationState) {
		const VkPipelineTessellationStateCreateInfo *s = src->pTessellationState;
		VkPipelineTessellationStateCreateInfo *d =
			(VkPipelineTessellationStateCreateInfo *)vk_dup_bytes(s, sizeof *s);
		if (!d || s->pNext || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
			free(d);
			goto fail;
		}
		d->pNext = NULL;
		j->owned[j->owned_n++] = d;
		j->info.pTessellationState = d;
		h = vk_fnv1a(h, &s->patchControlPoints, sizeof s->patchControlPoints);
	}

	if (src->pViewportState) {
		const VkPipelineViewportStateCreateInfo *s = src->pViewportState;
		VkPipelineViewportStateCreateInfo *d = (VkPipelineViewportStateCreateInfo *)vk_dup_bytes(s, sizeof *s);
		if (!d || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
			free(d);
			goto fail;
		}
		d->pNext = NULL;
		d->pViewports = NULL;
		d->pScissors = NULL;
		j->owned[j->owned_n++] = d;
		j->info.pViewportState = d;
		if (vk_clone_pnext_chain(s->pNext, &pnext_copy, &ptrs, &j->owned_n, VK_PSO_CLONE_MAX_PTRS, &h) != 0)
			goto fail;
		d->pNext = pnext_copy;
		h = vk_fnv1a(h, &s->viewportCount, sizeof s->viewportCount);
		h = vk_fnv1a(h, &s->scissorCount, sizeof s->scissorCount);
		if (s->viewportCount > 0 && s->pViewports) {
			size_t sz = (size_t)s->viewportCount * sizeof(VkViewport);
			VkViewport *vp = (VkViewport *)vk_dup_bytes(s->pViewports, sz);
			if (!vp || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
				free(vp);
				goto fail;
			}
			j->owned[j->owned_n++] = vp;
			d->pViewports = vp;
			h = vk_fnv1a(h, vp, sz);
		}
		if (s->scissorCount > 0 && s->pScissors) {
			size_t sz = (size_t)s->scissorCount * sizeof(VkRect2D);
			VkRect2D *sc = (VkRect2D *)vk_dup_bytes(s->pScissors, sz);
			if (!sc || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
				free(sc);
				goto fail;
			}
			j->owned[j->owned_n++] = sc;
			d->pScissors = sc;
			h = vk_fnv1a(h, sc, sz);
		}
	}

	if (src->pRasterizationState) {
		const VkPipelineRasterizationStateCreateInfo *s = src->pRasterizationState;
		VkPipelineRasterizationStateCreateInfo *d =
			(VkPipelineRasterizationStateCreateInfo *)vk_dup_bytes(s, sizeof *s);
		if (!d || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
			free(d);
			goto fail;
		}
		d->pNext = NULL;
		j->owned[j->owned_n++] = d;
		j->info.pRasterizationState = d;
		if (vk_clone_pnext_chain(s->pNext, &pnext_copy, &ptrs, &j->owned_n, VK_PSO_CLONE_MAX_PTRS, &h) != 0)
			goto fail;
		d->pNext = pnext_copy;
		h = vk_fnv1a(h, &s->depthClampEnable, sizeof s->depthClampEnable);
		h = vk_fnv1a(h, &s->rasterizerDiscardEnable, sizeof s->rasterizerDiscardEnable);
		h = vk_fnv1a(h, &s->polygonMode, sizeof s->polygonMode);
		h = vk_fnv1a(h, &s->cullMode, sizeof s->cullMode);
		h = vk_fnv1a(h, &s->frontFace, sizeof s->frontFace);
		h = vk_fnv1a(h, &s->depthBiasEnable, sizeof s->depthBiasEnable);
		h = vk_fnv1a(h, &s->depthBiasConstantFactor, sizeof s->depthBiasConstantFactor);
		h = vk_fnv1a(h, &s->depthBiasClamp, sizeof s->depthBiasClamp);
		h = vk_fnv1a(h, &s->depthBiasSlopeFactor, sizeof s->depthBiasSlopeFactor);
		h = vk_fnv1a(h, &s->lineWidth, sizeof s->lineWidth);
	}

	if (src->pMultisampleState) {
		const VkPipelineMultisampleStateCreateInfo *s = src->pMultisampleState;
		VkPipelineMultisampleStateCreateInfo *d =
			(VkPipelineMultisampleStateCreateInfo *)vk_dup_bytes(s, sizeof *s);
		if (!d || s->pNext || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
			free(d);
			goto fail;
		}
		d->pNext = NULL;
		d->pSampleMask = NULL;
		j->owned[j->owned_n++] = d;
		j->info.pMultisampleState = d;
		h = vk_fnv1a(h, &s->rasterizationSamples, sizeof s->rasterizationSamples);
		h = vk_fnv1a(h, &s->sampleShadingEnable, sizeof s->sampleShadingEnable);
		h = vk_fnv1a(h, &s->minSampleShading, sizeof s->minSampleShading);
		h = vk_fnv1a(h, &s->alphaToCoverageEnable, sizeof s->alphaToCoverageEnable);
		h = vk_fnv1a(h, &s->alphaToOneEnable, sizeof s->alphaToOneEnable);
		if (s->pSampleMask) {
			uint32_t words = ((uint32_t)s->rasterizationSamples + 31u) / 32u;
			size_t sz;
			VkSampleMask *sm;
			if (words == 0u)
				words = 1u;
			sz = (size_t)words * sizeof(VkSampleMask);
			sm = (VkSampleMask *)vk_dup_bytes(s->pSampleMask, sz);
			if (!sm || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
				free(sm);
				goto fail;
			}
			j->owned[j->owned_n++] = sm;
			d->pSampleMask = sm;
			h = vk_fnv1a(h, sm, sz);
		}
	}

	if (src->pDepthStencilState) {
		const VkPipelineDepthStencilStateCreateInfo *s = src->pDepthStencilState;
		VkPipelineDepthStencilStateCreateInfo *d =
			(VkPipelineDepthStencilStateCreateInfo *)vk_dup_bytes(s, sizeof *s);
		if (!d || s->pNext || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
			free(d);
			goto fail;
		}
		d->pNext = NULL;
		j->owned[j->owned_n++] = d;
		j->info.pDepthStencilState = d;
		h = vk_fnv1a(h, &s->depthTestEnable, sizeof s->depthTestEnable);
		h = vk_fnv1a(h, &s->depthWriteEnable, sizeof s->depthWriteEnable);
		h = vk_fnv1a(h, &s->depthCompareOp, sizeof s->depthCompareOp);
		h = vk_fnv1a(h, &s->depthBoundsTestEnable, sizeof s->depthBoundsTestEnable);
		h = vk_fnv1a(h, &s->stencilTestEnable, sizeof s->stencilTestEnable);
		h = vk_fnv1a(h, &s->front, sizeof s->front);
		h = vk_fnv1a(h, &s->back, sizeof s->back);
		h = vk_fnv1a(h, &s->minDepthBounds, sizeof s->minDepthBounds);
		h = vk_fnv1a(h, &s->maxDepthBounds, sizeof s->maxDepthBounds);
	}

	if (src->pColorBlendState) {
		const VkPipelineColorBlendStateCreateInfo *s = src->pColorBlendState;
		VkPipelineColorBlendStateCreateInfo *d =
			(VkPipelineColorBlendStateCreateInfo *)vk_dup_bytes(s, sizeof *s);
		if (!d || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
			free(d);
			goto fail;
		}
		d->pNext = NULL;
		d->pAttachments = NULL;
		j->owned[j->owned_n++] = d;
		j->info.pColorBlendState = d;
		if (vk_clone_pnext_chain(s->pNext, &pnext_copy, &ptrs, &j->owned_n, VK_PSO_CLONE_MAX_PTRS, &h) != 0)
			goto fail;
		d->pNext = pnext_copy;
		h = vk_fnv1a(h, &s->logicOpEnable, sizeof s->logicOpEnable);
		h = vk_fnv1a(h, &s->logicOp, sizeof s->logicOp);
		h = vk_fnv1a(h, &s->attachmentCount, sizeof s->attachmentCount);
		h = vk_fnv1a(h, s->blendConstants, sizeof s->blendConstants);
		if (s->attachmentCount > 0 && s->pAttachments) {
			size_t sz = (size_t)s->attachmentCount * sizeof(VkPipelineColorBlendAttachmentState);
			VkPipelineColorBlendAttachmentState *atts =
				(VkPipelineColorBlendAttachmentState *)vk_dup_bytes(s->pAttachments, sz);
			if (!atts || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
				free(atts);
				goto fail;
			}
			j->owned[j->owned_n++] = atts;
			d->pAttachments = atts;
			h = vk_fnv1a(h, atts, sz);
		}
	}

	if (src->pDynamicState) {
		const VkPipelineDynamicStateCreateInfo *s = src->pDynamicState;
		VkPipelineDynamicStateCreateInfo *d = (VkPipelineDynamicStateCreateInfo *)vk_dup_bytes(s, sizeof *s);
		if (!d || s->pNext || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
			free(d);
			goto fail;
		}
		d->pNext = NULL;
		d->pDynamicStates = NULL;
		j->owned[j->owned_n++] = d;
		j->info.pDynamicState = d;
		h = vk_fnv1a(h, &s->dynamicStateCount, sizeof s->dynamicStateCount);
		if (s->dynamicStateCount > 0 && s->pDynamicStates) {
			size_t sz = (size_t)s->dynamicStateCount * sizeof(VkDynamicState);
			VkDynamicState *ds = (VkDynamicState *)vk_dup_bytes(s->pDynamicStates, sz);
			if (!ds || j->owned_n >= VK_PSO_CLONE_MAX_PTRS) {
				free(ds);
				goto fail;
			}
			j->owned[j->owned_n++] = ds;
			d->pDynamicStates = ds;
			h = vk_fnv1a(h, ds, sz);
		}
	}

	*out_key = h ? h : 1ull;
	return j;

fail:
	vk_gfx_pso_async_cleanup(j);
	return NULL;
}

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
		const VkGraphicsPipelineCreateInfo *infos = (const VkGraphicsPipelineCreateInfo *)(uintptr_t)p_create_infos;
		VkPipeline *out = (VkPipeline *)(uintptr_t)p_pipelines;
		if (create_info_count == 1u && p_allocator == 0u && dev == CTIL_N(vk_device) &&
		    async_pso_can_offload(CTIL_N(vk_pso_q))) {
			uint64_t key = 0u;
			struct vk_gfx_pso_async_job *aj = vk_gfx_pso_clone_job(dev, cache, &infos[0], &key);
			if (aj) {
				uint64_t handle = 0u;
				int err = 0;
				int st = async_pso_submit_keyed(CTIL_N(vk_pso_q), key,
					vk_gfx_pso_async_compile_fn, vk_gfx_pso_async_cleanup,
					vk_gfx_pso_drop_handle, (void *)dev, aj, &handle, &err);
				if (st == ASYNC_PSO_READY) {
					out[0] = (VkPipeline)(uintptr_t)handle;
					return (int32_t)(err == 0 && handle != 0u ? VK_SUCCESS : VK_ERROR_INITIALIZATION_FAILED);
				}
				out[0] = VK_NULL_HANDLE;
				return (int32_t)VK_NOT_READY;
			}
		}
		{
			struct vk_gfx_pso_job job;
			uint64_t handle = 0;
			job.dev = dev;
			job.cache = cache;
			job.count = create_info_count;
			job.infos = infos;
			job.alloc = (const VkAllocationCallbacks *)(uintptr_t)p_allocator;
			job.out = out;
			job.r = VK_ERROR_INITIALIZATION_FAILED;
			if (dev == CTIL_N(vk_device) && CTIL_N(vk_pso_q))
				(void)async_pso_compile(CTIL_N(vk_pso_q), vk_gfx_pso_compile_fn, &job, &handle);
			else
				(void)vk_gfx_pso_compile_fn(&job, &handle);
			r = job.r;
		}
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
	vkCmdClearAttachments((VkCommandBuffer)(uintptr_t)command_buffer, attachment_count,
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
	VkDevice dev = (VkDevice)(uintptr_t)device;
	VkShaderModule m = (VkShaderModule)(uintptr_t)shader_module;
	if (!dev || !m)
		return;
	if (dev == CTIL_N(vk_device) && CTIL_N(vk_pso_q) && !async_pso_idle(CTIL_N(vk_pso_q)))
		(void)async_pso_drain(CTIL_N(vk_pso_q));
	if (g_pipeline_record.on)
		vk_record_module_drop(m);
	vkDestroyShaderModule(dev, m, (const VkAllocationCallbacks *)(uintptr_t)p_allocator);
}

void CTIL_N(host_vk_destroy_pipeline)(uint64_t device, uint64_t pipeline, uint64_t p_allocator)
{
	VkPipeline p = (VkPipeline)(uintptr_t)pipeline;
	if (!device || !p)
		return;
	if (g_pipeline_record.on)
		vk_record_library_drop(p);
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
		fn((VkCommandBuffer)(uintptr_t)command_buffer, (VkPipelineBindPoint)pipeline_bind_point,
			(VkPipelineLayout)(uintptr_t)layout, set, descriptor_write_count,
			(const VkWriteDescriptorSet *)(uintptr_t)p_descriptor_writes);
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
	vkCmdBindDescriptorSets((VkCommandBuffer)(uintptr_t)command_buffer, (VkPipelineBindPoint)pipeline_bind_point,
		(VkPipelineLayout)(uintptr_t)layout, first_set, descriptor_set_count,
		(const VkDescriptorSet *)(uintptr_t)p_descriptor_sets, dynamic_offset_count,
		(const uint32_t *)(uintptr_t)p_dynamic_offsets);
}
