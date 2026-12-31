/* vulkan_priv.h - internal C99 Vulkan definitions and async_rec packets shared by vulkan.c and present.c.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Pure C99, OS-neutral (Windows, Linux, macOS; 32-bit and 64-bit safe).
 * All async_rec packet payloads are strictly by-value: zero stack, arena, or
 * guest pointers escape into the SPSC ring.
 */
#ifndef CTIL_VULKAN_PRIV_H
#define CTIL_VULKAN_PRIV_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>

#include <vulkan/vulkan.h>

#include "vulkan.h"
#include "../common/async_rec.h"
#include "vkexts.h"

extern struct async_rec *CTIL_N(vk_rec_q);
extern VkCommandBuffer CTIL_N(vk_rec_cb);

/* ---- Off-thread command recording packets (all payloads strictly by-value) -------------------- */

enum {
	VKR_OP_BEGIN_CB = 1u,
	VKR_OP_END_SUBMIT,
	VKR_OP_SET_VIEWPORT,
	VKR_OP_SET_SCISSOR,
	VKR_OP_SET_DYN_U32,
	VKR_OP_SET_STENCIL_REF,
	VKR_OP_SET_BLEND_CONSTS,
	VKR_OP_SET_COLOR_BLEND_EQ_EXT,
	VKR_OP_BIND_PIPELINE,
	VKR_OP_BIND_VERTEX_BUFFERS,
	VKR_OP_BIND_VERTEX_BUFFERS2,
	VKR_OP_BIND_INDEX_BUFFER,
	VKR_OP_BEGIN_RENDERING,
	VKR_OP_END_RENDERING,
	VKR_OP_DRAW,
	VKR_OP_DRAW_INDEXED,
	VKR_OP_DRAW_INDIRECT,
	VKR_OP_DRAW_INDIRECT_COUNT,
	VKR_OP_DRAW_MESH_TASKS,
	VKR_OP_CLEAR_ATTACHMENTS,
	VKR_OP_BIND_DESC_SETS,
	VKR_OP_PUSH_DESC_SET,
	VKR_OP_PIPELINE_BARRIER,
	VKR_OP_COPY_BUFFER,
	VKR_OP_COPY_IMAGE,
	VKR_OP_COPY_BUF_TO_IMG,
	VKR_OP_COPY_IMG_TO_BUF,
	VKR_OP_BLIT_IMAGE,
	VKR_OP_FILL_BUFFER,
	VKR_OP_CLEAR_COLOR_IMAGE,
	VKR_OP_CLEAR_DS_IMAGE,
	VKR_OP_DISPATCH,
	VKR_OP_DISPATCH_INDIRECT,
	VKR_OP_QUERY_OP,
	VKR_OP_COPY_QUERY_RESULTS,
	VKR_OP_COND_RENDER
};

enum {
	VKR_DYN_DEPTH_TEST_ENABLE = 0u,
	VKR_DYN_DEPTH_WRITE_ENABLE = 1u,
	VKR_DYN_DEPTH_COMPARE_OP = 2u,
	VKR_DYN_CULL_MODE = 3u,
	VKR_DYN_FRONT_FACE = 4u
};

enum {
	VKR_QUERY_RESET = 0u,
	VKR_QUERY_BEGIN = 1u,
	VKR_QUERY_END = 2u
};

#if defined(VK_USE_64_BIT_PTR_DEFINES) && (VK_USE_64_BIT_PTR_DEFINES == 1)
#define vkr_pack_handle(h) ((uint64_t)(uintptr_t)(h))
#define vkr_unpack_handle(T, u) ((T)(uintptr_t)(u))
#else
#define vkr_pack_handle(h) ((uint64_t)(h))
#define vkr_unpack_handle(T, u) ((T)(u))
#endif

static inline uint64_t vkr_align8_u64(uint64_t n)
{
	return (n + 7u) & ~(uint64_t)7u;
}

struct vkr_begin_cb {
	uint64_t cb;
	uint32_t reset_flags;
	uint32_t begin_flags;
};

struct vkr_end_submit {
	uint64_t cb;
	uint64_t t_end;
	uint64_t ticket;
	uint32_t slot;
	uint32_t notify_shower;
};

struct vkr_cb_only {
	uint64_t cb;
};

struct vkr_first_count {
	uint64_t cb;
	uint32_t first;
	uint32_t count;
};
typedef char vkr_first_count_align_check[(sizeof(struct vkr_first_count) % 8u == 0u) ? 1 : -1];

struct vkr_dyn_u32 {
	uint64_t cb;
	uint32_t kind;
	uint32_t val;
};

struct vkr_stencil_ref {
	uint64_t cb;
	uint32_t face_mask;
	uint32_t ref;
};

struct vkr_blend_consts {
	uint64_t cb;
	float bc[4];
};

#if XSPE_VK_HAS_EXT_EXTENDED_DYNAMIC_STATE3
struct vkr_color_blend_eq_ext {
	uint64_t cb;
	PFN_vkCmdSetColorBlendEquationEXT fn;
#if UINTPTR_MAX <= 0xffffffffu
	uint32_t fn_pad;
#endif
	uint32_t first;
	uint32_t count;
};
typedef char vkr_color_blend_eq_ext_align_check[(sizeof(struct vkr_color_blend_eq_ext) % 8u == 0u) ? 1 : -1];
#endif

struct vkr_bind_pipeline {
	uint64_t cb;
	uint64_t pipeline;
	uint32_t bind_point;
	uint32_t pad;
};

struct vkr_bind_vb2 {
	uint64_t cb;
	PFN_vkCmdBindVertexBuffers2 fn;
#if UINTPTR_MAX <= 0xffffffffu
	uint32_t fn_pad;
#endif
	uint64_t buffer;
	uint64_t offset;
	uint64_t size;
	uint64_t stride;
	uint32_t first;
	uint32_t has_size;
	uint32_t has_stride;
	uint32_t pad;
};

struct vkr_bind_ib {
	uint64_t cb;
	uint64_t buffer;
	uint64_t offset;
	uint32_t index_type;
	uint32_t pad;
};

struct vkr_begin_rendering {
	uint64_t cb;
	VkRenderingInfo info;
	uint32_t has_depth;
	uint32_t has_stencil;
#if UINTPTR_MAX <= 0xffffffffu
	uint32_t pad32;
#endif
};
typedef char vkr_begin_rendering_align_check[(sizeof(struct vkr_begin_rendering) % 8u == 0u) ? 1 : -1];

struct vkr_draw {
	uint64_t cb;
	uint32_t vcount;
	uint32_t icount;
	uint32_t first_v;
	uint32_t first_i;
};

struct vkr_draw_indexed {
	uint64_t cb;
	uint32_t icount;
	uint32_t inst_count;
	uint32_t first_idx;
	int32_t voff;
	uint32_t first_inst;
	uint32_t pad;
};

struct vkr_draw_indirect {
	uint64_t cb;
	uint64_t buffer;
	uint64_t offset;
	uint32_t draw_count;
	uint32_t stride;
	uint32_t indexed;
	uint32_t pad;
};

struct vkr_draw_indirect_count {
	uint64_t cb;
	PFN_vkCmdDrawIndirectCount fn;
#if UINTPTR_MAX <= 0xffffffffu
	uint32_t fn_pad;
#endif
	uint64_t buffer;
	uint64_t offset;
	uint64_t count_buf;
	uint64_t count_off;
	uint32_t max_draws;
	uint32_t stride;
};

#ifdef VK_EXT_mesh_shader
struct vkr_draw_mesh_tasks {
	uint64_t cb;
	PFN_vkCmdDrawMeshTasksEXT fn;
#if UINTPTR_MAX <= 0xffffffffu
	uint32_t fn_pad;
#endif
	uint32_t gx;
	uint32_t gy;
	uint32_t gz;
	uint32_t pad;
};
#endif

struct vkr_clear_attachments {
	uint64_t cb;
	uint32_t att_count;
	uint32_t rect_count;
};
typedef char vkr_clear_attachments_align_check[(sizeof(struct vkr_clear_attachments) % 8u == 0u) ? 1 : -1];

struct vkr_bind_desc_sets {
	uint64_t cb;
	uint64_t layout;
	uint32_t bind_point;
	uint32_t first_set;
	uint32_t set_count;
	uint32_t dyn_count;
};
typedef char vkr_bind_desc_sets_align_check[(sizeof(struct vkr_bind_desc_sets) % 8u == 0u) ? 1 : -1];

struct vkr_push_desc_set {
	uint64_t cb;
	PFN_vkCmdPushDescriptorSetKHR fn;
#if UINTPTR_MAX <= 0xffffffffu
	uint32_t fn_pad;
#endif
	uint64_t layout;
	uint32_t bind_point;
	uint32_t set;
	uint32_t write_count;
	uint32_t img_count;
	uint32_t buf_count;
	uint32_t tbv_count;
};
typedef char vkr_push_desc_set_align_check[(sizeof(struct vkr_push_desc_set) % 8u == 0u) ? 1 : -1];

struct vkr_pipeline_barrier {
	uint64_t cb;
	uint32_t src_stage;
	uint32_t dst_stage;
	uint32_t dep_flags;
	uint32_t mb_count;
	uint32_t bmb_count;
	uint32_t imb_count;
};
typedef char vkr_pipeline_barrier_align_check[(sizeof(struct vkr_pipeline_barrier) % 8u == 0u) ? 1 : -1];

struct vkr_copy_buffer {
	uint64_t cb;
	uint64_t src;
	uint64_t dst;
	uint32_t count;
	uint32_t pad;
};
typedef char vkr_copy_buffer_align_check[(sizeof(struct vkr_copy_buffer) % 8u == 0u) ? 1 : -1];

struct vkr_copy_image {
	uint64_t cb;
	uint64_t src;
	uint64_t dst;
	uint32_t src_layout;
	uint32_t dst_layout;
	uint32_t count;
	uint32_t pad;
};
typedef char vkr_copy_image_align_check[(sizeof(struct vkr_copy_image) % 8u == 0u) ? 1 : -1];

struct vkr_copy_buf_img {
	uint64_t cb;
	uint64_t src;
	uint64_t dst;
	uint32_t layout;
	uint32_t count;
};
typedef char vkr_copy_buf_img_align_check[(sizeof(struct vkr_copy_buf_img) % 8u == 0u) ? 1 : -1];

struct vkr_blit_image {
	uint64_t cb;
	uint64_t src;
	uint64_t dst;
	uint32_t src_layout;
	uint32_t dst_layout;
	uint32_t count;
	uint32_t filter;
};
typedef char vkr_blit_image_align_check[(sizeof(struct vkr_blit_image) % 8u == 0u) ? 1 : -1];

struct vkr_fill_buffer {
	uint64_t cb;
	uint64_t dst;
	uint64_t offset;
	uint64_t size;
	uint32_t data;
	uint32_t pad;
};

struct vkr_clear_color_image {
	uint64_t cb;
	uint64_t img;
	uint32_t layout;
	uint32_t count;
	VkClearColorValue color;
};
typedef char vkr_clear_color_image_align_check[(sizeof(struct vkr_clear_color_image) % 8u == 0u) ? 1 : -1];

struct vkr_clear_ds_image {
	uint64_t cb;
	uint64_t img;
	uint32_t layout;
	uint32_t count;
	VkClearDepthStencilValue ds;
};
typedef char vkr_clear_ds_image_align_check[(sizeof(struct vkr_clear_ds_image) % 8u == 0u) ? 1 : -1];

struct vkr_dispatch {
	uint64_t cb;
	uint32_t gx;
	uint32_t gy;
	uint32_t gz;
	uint32_t pad;
};

struct vkr_dispatch_indirect {
	uint64_t cb;
	uint64_t buf;
	uint64_t offset;
};

struct vkr_query_op {
	uint64_t cb;
	uint64_t pool;
	uint32_t kind;
	uint32_t query;
	uint32_t count;
	uint32_t flags;
};

struct vkr_copy_query_results {
	uint64_t cb;
	uint64_t pool;
	uint64_t dst_buf;
	uint64_t dst_off;
	uint64_t stride;
	uint32_t first;
	uint32_t count;
	uint32_t flags;
	uint32_t pad;
};

#if defined(VK_EXT_conditional_rendering)
struct vkr_cond_render {
	uint64_t cb;
	PFN_vkCmdBeginConditionalRenderingEXT fn_begin;
#if UINTPTR_MAX <= 0xffffffffu
	uint32_t fn_begin_pad;
#endif
	PFN_vkCmdEndConditionalRenderingEXT fn_end;
#if UINTPTR_MAX <= 0xffffffffu
	uint32_t fn_end_pad;
#endif
	uint64_t buf;
	uint64_t offset;
	uint32_t begin;
	uint32_t flags;
};
#endif

/* ---- Producer helpers (transparently enqueue when rec_q is active for cb, else direct) -------- */

static inline int vkr_active_for(VkCommandBuffer cb)
{
	struct async_rec *q = CTIL_N(vk_rec_q);
	return q != NULL && q->running != 0 && cb != VK_NULL_HANDLE && cb == CTIL_N(vk_rec_cb);
}

static inline void vkr_drain_if_active(VkCommandBuffer cb)
{
	if (vkr_active_for(cb))
		(void)async_rec_drain(CTIL_N(vk_rec_q));
}

static inline void vkr_drain_before_destroy(void)
{
	struct async_rec *q = CTIL_N(vk_rec_q);
	if (q != NULL && q->running != 0)
		(void)async_rec_drain(q);
}

static inline int vkr_size_ok(const struct async_rec *q, uint64_t total)
{
	return total <= (uint64_t)0x7FFFFFF0u && total <= (uint64_t)(q->cap / 2u);
}

static inline void vkr_cmd_set_viewport(VkCommandBuffer cb, uint32_t first, uint32_t count,
	const VkViewport *vps)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		uint64_t arr = (uint64_t)count * (uint64_t)sizeof(VkViewport);
		uint64_t total = (uint64_t)sizeof(struct vkr_first_count) + arr;
		if (vkr_size_ok(q, total)) {
			uint8_t *raw = (uint8_t *)async_rec_reserve(q, VKR_OP_SET_VIEWPORT, (uint32_t)total);
			if (raw) {
				struct vkr_first_count *p = (struct vkr_first_count *)raw;
				p->cb = (uint64_t)(uintptr_t)cb;
				p->first = first;
				p->count = count;
				memcpy(raw + sizeof *p, vps, (size_t)arr);
				async_rec_commit(q);
				return;
			}
		}
		(void)async_rec_drain(q);
	}
	vkCmdSetViewport(cb, first, count, vps);
}

static inline void vkr_cmd_set_scissor(VkCommandBuffer cb, uint32_t first, uint32_t count,
	const VkRect2D *scs)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		uint64_t arr = (uint64_t)count * (uint64_t)sizeof(VkRect2D);
		uint64_t total = (uint64_t)sizeof(struct vkr_first_count) + arr;
		if (vkr_size_ok(q, total)) {
			uint8_t *raw = (uint8_t *)async_rec_reserve(q, VKR_OP_SET_SCISSOR, (uint32_t)total);
			if (raw) {
				struct vkr_first_count *p = (struct vkr_first_count *)raw;
				p->cb = (uint64_t)(uintptr_t)cb;
				p->first = first;
				p->count = count;
				memcpy(raw + sizeof *p, scs, (size_t)arr);
				async_rec_commit(q);
				return;
			}
		}
		(void)async_rec_drain(q);
	}
	vkCmdSetScissor(cb, first, count, scs);
}

static inline void vkr_cmd_set_dyn_u32(VkCommandBuffer cb, uint32_t kind, uint32_t val)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_dyn_u32 *p = (struct vkr_dyn_u32 *)async_rec_reserve(
			q, VKR_OP_SET_DYN_U32, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)cb;
			p->kind = kind;
			p->val = val;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	switch (kind) {
	case VKR_DYN_DEPTH_TEST_ENABLE:
		vkCmdSetDepthTestEnable(cb, val);
		break;
	case VKR_DYN_DEPTH_WRITE_ENABLE:
		vkCmdSetDepthWriteEnable(cb, val);
		break;
	case VKR_DYN_DEPTH_COMPARE_OP:
		vkCmdSetDepthCompareOp(cb, (VkCompareOp)val);
		break;
	case VKR_DYN_CULL_MODE:
		vkCmdSetCullMode(cb, val);
		break;
	case VKR_DYN_FRONT_FACE:
		vkCmdSetFrontFace(cb, (VkFrontFace)val);
		break;
	default:
		break;
	}
}

static inline void vkr_cmd_set_stencil_reference(VkCommandBuffer cb, uint32_t face_mask, uint32_t ref)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_stencil_ref *p = (struct vkr_stencil_ref *)async_rec_reserve(
			q, VKR_OP_SET_STENCIL_REF, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)cb;
			p->face_mask = face_mask;
			p->ref = ref;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	vkCmdSetStencilReference(cb, face_mask, ref);
}

static inline void vkr_cmd_set_blend_constants(VkCommandBuffer cb, const float bc[4])
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_blend_consts *p = (struct vkr_blend_consts *)async_rec_reserve(
			q, VKR_OP_SET_BLEND_CONSTS, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)cb;
			memcpy(p->bc, bc, sizeof p->bc);
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	vkCmdSetBlendConstants(cb, bc);
}

#if XSPE_VK_HAS_EXT_EXTENDED_DYNAMIC_STATE3
static inline void vkr_cmd_set_color_blend_eq_ext(VkCommandBuffer cb, PFN_vkCmdSetColorBlendEquationEXT fn,
	uint32_t first, uint32_t count, const VkColorBlendEquationEXT *eqs)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		uint64_t arr = (uint64_t)count * (uint64_t)sizeof(VkColorBlendEquationEXT);
		uint64_t total = (uint64_t)sizeof(struct vkr_color_blend_eq_ext) + arr;
		if (vkr_size_ok(q, total)) {
			uint8_t *raw = (uint8_t *)async_rec_reserve(q, VKR_OP_SET_COLOR_BLEND_EQ_EXT, (uint32_t)total);
			if (raw) {
				struct vkr_color_blend_eq_ext *p = (struct vkr_color_blend_eq_ext *)raw;
				memset(p, 0, sizeof *p);
				p->cb = (uint64_t)(uintptr_t)cb;
				p->fn = fn;
				p->first = first;
				p->count = count;
				memcpy(raw + sizeof *p, eqs, (size_t)arr);
				async_rec_commit(q);
				return;
			}
		}
		(void)async_rec_drain(q);
	}
	fn(cb, first, count, eqs);
}
#endif

static inline void vkr_cmd_bind_pipeline(VkCommandBuffer cb, VkPipelineBindPoint bind_point, VkPipeline pipeline)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_bind_pipeline *p = (struct vkr_bind_pipeline *)async_rec_reserve(
			q, VKR_OP_BIND_PIPELINE, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)cb;
			p->pipeline = vkr_pack_handle(pipeline);
			p->bind_point = (uint32_t)bind_point;
			p->pad = 0u;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	vkCmdBindPipeline(cb, bind_point, pipeline);
}

static inline void vkr_cmd_bind_vertex_buffers(VkCommandBuffer cb, uint32_t first, uint32_t count,
	const VkBuffer *buffers, const VkDeviceSize *offsets)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		uint64_t b_bytes = (uint64_t)count * (uint64_t)sizeof(VkBuffer);
		uint64_t o_off = vkr_align8_u64((uint64_t)sizeof(struct vkr_first_count) + b_bytes);
		uint64_t o_bytes = (uint64_t)count * (uint64_t)sizeof(VkDeviceSize);
		uint64_t total = o_off + o_bytes;
		if (total >= o_off && vkr_size_ok(q, total)) {
			uint8_t *raw = (uint8_t *)async_rec_reserve(q, VKR_OP_BIND_VERTEX_BUFFERS, (uint32_t)total);
			if (raw) {
				struct vkr_first_count *p = (struct vkr_first_count *)raw;
				p->cb = (uint64_t)(uintptr_t)cb;
				p->first = first;
				p->count = count;
				memcpy(raw + sizeof *p, buffers, (size_t)b_bytes);
				memcpy(raw + (size_t)o_off, offsets, (size_t)o_bytes);
				async_rec_commit(q);
				return;
			}
		}
		(void)async_rec_drain(q);
	}
	vkCmdBindVertexBuffers(cb, first, count, buffers, offsets);
}

static inline void vkr_cmd_bind_vertex_buffers2_one(VkCommandBuffer cb, PFN_vkCmdBindVertexBuffers2 fn,
	uint32_t first, VkBuffer buffer, VkDeviceSize offset, const VkDeviceSize *p_size,
	const VkDeviceSize *p_stride)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_bind_vb2 *p = (struct vkr_bind_vb2 *)async_rec_reserve(
			q, VKR_OP_BIND_VERTEX_BUFFERS2, (uint32_t)sizeof *p);
		if (p) {
			memset(p, 0, sizeof *p);
			p->cb = (uint64_t)(uintptr_t)cb;
			p->fn = fn;
			p->buffer = vkr_pack_handle(buffer);
			p->offset = (uint64_t)offset;
			p->size = p_size ? (uint64_t)*p_size : 0u;
			p->stride = p_stride ? (uint64_t)*p_stride : 0u;
			p->first = first;
			p->has_size = p_size ? 1u : 0u;
			p->has_stride = p_stride ? 1u : 0u;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	fn(cb, first, 1u, &buffer, &offset, p_size, p_stride);
}

static inline void vkr_cmd_bind_index_buffer(VkCommandBuffer cb, VkBuffer buffer, VkDeviceSize offset,
	VkIndexType index_type)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_bind_ib *p = (struct vkr_bind_ib *)async_rec_reserve(
			q, VKR_OP_BIND_INDEX_BUFFER, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)cb;
			p->buffer = vkr_pack_handle(buffer);
			p->offset = (uint64_t)offset;
			p->index_type = (uint32_t)index_type;
			p->pad = 0u;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	vkCmdBindIndexBuffer(cb, buffer, offset, index_type);
}

static inline void vkr_cmd_begin_rendering(VkCommandBuffer cb, const VkRenderingInfo *info)
{
	if (vkr_active_for(cb) && info->pNext == NULL) {
		int pnext_ok = 1;
		uint32_t i;
		uint64_t natt = (uint64_t)info->colorAttachmentCount;
		uint32_t has_depth = info->pDepthAttachment != NULL ? 1u : 0u;
		uint32_t has_stencil = info->pStencilAttachment != NULL ? 1u : 0u;
		for (i = 0u; i < info->colorAttachmentCount; i++) {
			if (!info->pColorAttachments || info->pColorAttachments[i].pNext != NULL) {
				pnext_ok = 0;
				break;
			}
		}
		if (has_depth && info->pDepthAttachment->pNext != NULL)
			pnext_ok = 0;
		if (has_stencil && info->pStencilAttachment->pNext != NULL)
			pnext_ok = 0;
		if (pnext_ok) {
			struct async_rec *q = CTIL_N(vk_rec_q);
			uint64_t total_att = natt + (uint64_t)has_depth + (uint64_t)has_stencil;
			uint64_t att_bytes = total_att * (uint64_t)sizeof(VkRenderingAttachmentInfo);
			uint64_t total = (uint64_t)sizeof(struct vkr_begin_rendering) + att_bytes;
			if (total >= (uint64_t)sizeof(struct vkr_begin_rendering) && vkr_size_ok(q, total)) {
				uint8_t *raw = (uint8_t *)async_rec_reserve(
					q, VKR_OP_BEGIN_RENDERING, (uint32_t)total);
				if (raw) {
					struct vkr_begin_rendering *p = (struct vkr_begin_rendering *)raw;
					VkRenderingAttachmentInfo *dst =
						(VkRenderingAttachmentInfo *)(raw + sizeof *p);
					p->cb = (uint64_t)(uintptr_t)cb;
					p->info = *info;
					p->info.pNext = NULL;
					p->info.pColorAttachments = NULL;
					p->info.pDepthAttachment = NULL;
					p->info.pStencilAttachment = NULL;
					p->has_depth = has_depth;
					p->has_stencil = has_stencil;
					if (info->colorAttachmentCount > 0u) {
						memcpy(dst, info->pColorAttachments,
							(size_t)info->colorAttachmentCount * sizeof *dst);
						dst += info->colorAttachmentCount;
					}
					if (has_depth)
						*dst++ = *info->pDepthAttachment;
					if (has_stencil)
						*dst++ = *info->pStencilAttachment;
					async_rec_commit(q);
					return;
				}
			}
		}
		(void)async_rec_drain(CTIL_N(vk_rec_q));
	} else {
		vkr_drain_if_active(cb);
	}
	vkCmdBeginRendering(cb, info);
}

static inline void vkr_cmd_end_rendering(VkCommandBuffer cb)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_cb_only *p = (struct vkr_cb_only *)async_rec_reserve(
			q, VKR_OP_END_RENDERING, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)cb;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	vkCmdEndRendering(cb);
}

static inline void vkr_cmd_draw(VkCommandBuffer cb, uint32_t vcount, uint32_t icount,
	uint32_t first_v, uint32_t first_i)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_draw *p = (struct vkr_draw *)async_rec_reserve(
			q, VKR_OP_DRAW, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)cb;
			p->vcount = vcount;
			p->icount = icount;
			p->first_v = first_v;
			p->first_i = first_i;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	vkCmdDraw(cb, vcount, icount, first_v, first_i);
}

static inline void vkr_cmd_draw_indexed(VkCommandBuffer cb, uint32_t icount, uint32_t inst_count,
	uint32_t first_idx, int32_t voff, uint32_t first_inst)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_draw_indexed *p = (struct vkr_draw_indexed *)async_rec_reserve(
			q, VKR_OP_DRAW_INDEXED, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)cb;
			p->icount = icount;
			p->inst_count = inst_count;
			p->first_idx = first_idx;
			p->voff = voff;
			p->first_inst = first_inst;
			p->pad = 0u;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	vkCmdDrawIndexed(cb, icount, inst_count, first_idx, voff, first_inst);
}

static inline void vkr_cmd_draw_indirect(VkCommandBuffer cb, VkBuffer buffer, VkDeviceSize offset,
	uint32_t draw_count, uint32_t stride, uint32_t indexed)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_draw_indirect *p = (struct vkr_draw_indirect *)async_rec_reserve(
			q, VKR_OP_DRAW_INDIRECT, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)cb;
			p->buffer = vkr_pack_handle(buffer);
			p->offset = (uint64_t)offset;
			p->draw_count = draw_count;
			p->stride = stride;
			p->indexed = indexed;
			p->pad = 0u;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	if (indexed)
		vkCmdDrawIndexedIndirect(cb, buffer, offset, draw_count, stride);
	else
		vkCmdDrawIndirect(cb, buffer, offset, draw_count, stride);
}

static inline void vkr_cmd_draw_indirect_count(VkCommandBuffer cb, PFN_vkCmdDrawIndirectCount fn,
	VkBuffer buffer, VkDeviceSize offset, VkBuffer count_buf, VkDeviceSize count_off,
	uint32_t max_draws, uint32_t stride)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_draw_indirect_count *p = (struct vkr_draw_indirect_count *)async_rec_reserve(
			q, VKR_OP_DRAW_INDIRECT_COUNT, (uint32_t)sizeof *p);
		if (p) {
			memset(p, 0, sizeof *p);
			p->cb = (uint64_t)(uintptr_t)cb;
			p->fn = fn;
			p->buffer = vkr_pack_handle(buffer);
			p->offset = (uint64_t)offset;
			p->count_buf = vkr_pack_handle(count_buf);
			p->count_off = (uint64_t)count_off;
			p->max_draws = max_draws;
			p->stride = stride;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	fn(cb, buffer, offset, count_buf, count_off, max_draws, stride);
}

#ifdef VK_EXT_mesh_shader
static inline void vkr_cmd_draw_mesh_tasks(VkCommandBuffer cb, PFN_vkCmdDrawMeshTasksEXT fn,
	uint32_t gx, uint32_t gy, uint32_t gz)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_draw_mesh_tasks *p = (struct vkr_draw_mesh_tasks *)async_rec_reserve(
			q, VKR_OP_DRAW_MESH_TASKS, (uint32_t)sizeof *p);
		if (p) {
			memset(p, 0, sizeof *p);
			p->cb = (uint64_t)(uintptr_t)cb;
			p->fn = fn;
			p->gx = gx;
			p->gy = gy;
			p->gz = gz;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	fn(cb, gx, gy, gz);
}
#endif

static inline void vkr_cmd_clear_attachments(VkCommandBuffer cb, uint32_t att_count,
	const VkClearAttachment *atts, uint32_t rect_count, const VkClearRect *rects)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		uint64_t a_bytes = (uint64_t)att_count * (uint64_t)sizeof(VkClearAttachment);
		uint64_t r_off = vkr_align8_u64((uint64_t)sizeof(struct vkr_clear_attachments) + a_bytes);
		uint64_t r_bytes = (uint64_t)rect_count * (uint64_t)sizeof(VkClearRect);
		uint64_t total = r_off + r_bytes;
		if (total >= r_off && vkr_size_ok(q, total)) {
			uint8_t *raw = (uint8_t *)async_rec_reserve(
				q, VKR_OP_CLEAR_ATTACHMENTS, (uint32_t)total);
			if (raw) {
				struct vkr_clear_attachments *p = (struct vkr_clear_attachments *)raw;
				p->cb = (uint64_t)(uintptr_t)cb;
				p->att_count = att_count;
				p->rect_count = rect_count;
				memcpy(raw + sizeof *p, atts, (size_t)a_bytes);
				memcpy(raw + (size_t)r_off, rects, (size_t)r_bytes);
				async_rec_commit(q);
				return;
			}
		}
		(void)async_rec_drain(q);
	}
	vkCmdClearAttachments(cb, att_count, atts, rect_count, rects);
}

static inline void vkr_cmd_bind_descriptor_sets(VkCommandBuffer cb, VkPipelineBindPoint bind_point,
	VkPipelineLayout layout, uint32_t first_set, uint32_t set_count, const VkDescriptorSet *sets,
	uint32_t dyn_count, const uint32_t *dyn_offsets)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		uint64_t s_bytes = (uint64_t)set_count * (uint64_t)sizeof(VkDescriptorSet);
		uint64_t d_off = vkr_align8_u64((uint64_t)sizeof(struct vkr_bind_desc_sets) + s_bytes);
		uint64_t d_bytes = (uint64_t)dyn_count * (uint64_t)sizeof(uint32_t);
		uint64_t total = d_off + d_bytes;
		if (total >= d_off && vkr_size_ok(q, total)) {
			uint8_t *raw = (uint8_t *)async_rec_reserve(q, VKR_OP_BIND_DESC_SETS, (uint32_t)total);
			if (raw) {
				struct vkr_bind_desc_sets *p = (struct vkr_bind_desc_sets *)raw;
				p->cb = (uint64_t)(uintptr_t)cb;
				p->layout = vkr_pack_handle(layout);
				p->bind_point = (uint32_t)bind_point;
				p->first_set = first_set;
				p->set_count = set_count;
				p->dyn_count = dyn_count;
				if (set_count > 0u)
					memcpy(raw + sizeof *p, sets, (size_t)s_bytes);
				if (dyn_count > 0u)
					memcpy(raw + (size_t)d_off, dyn_offsets, (size_t)d_bytes);
				async_rec_commit(q);
				return;
			}
		}
		(void)async_rec_drain(q);
	}
	vkCmdBindDescriptorSets(cb, bind_point, layout, first_set, set_count, sets, dyn_count, dyn_offsets);
}

static inline int vkr_desc_write_kind(VkDescriptorType t)
{
	switch (t) {
	case VK_DESCRIPTOR_TYPE_SAMPLER:
	case VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER:
	case VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE:
	case VK_DESCRIPTOR_TYPE_STORAGE_IMAGE:
	case VK_DESCRIPTOR_TYPE_INPUT_ATTACHMENT:
		return 1; /* pImageInfo */
	case VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER:
	case VK_DESCRIPTOR_TYPE_STORAGE_BUFFER:
	case VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC:
	case VK_DESCRIPTOR_TYPE_STORAGE_BUFFER_DYNAMIC:
		return 2; /* pBufferInfo */
	case VK_DESCRIPTOR_TYPE_UNIFORM_TEXEL_BUFFER:
	case VK_DESCRIPTOR_TYPE_STORAGE_TEXEL_BUFFER:
		return 3; /* pTexelBufferView */
	default:
		return 0; /* unsupported/extension -> inline fallback */
	}
}

static inline void vkr_cmd_push_descriptor_set(VkCommandBuffer cb, PFN_vkCmdPushDescriptorSetKHR fn,
	VkPipelineBindPoint bind_point, VkPipelineLayout layout, uint32_t set,
	uint32_t write_count, const VkWriteDescriptorSet *writes)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		uint64_t img_n = 0u, buf_n = 0u, tbv_n = 0u;
		uint32_t i;
		int ok = 1;
		for (i = 0u; i < write_count; i++) {
			int k = vkr_desc_write_kind(writes[i].descriptorType);
			if (writes[i].pNext != NULL || k == 0) {
				ok = 0;
				break;
			}
			if (writes[i].descriptorCount == 0u)
				continue;
			if (k == 1) {
				if (!writes[i].pImageInfo) { ok = 0; break; }
				img_n += writes[i].descriptorCount;
			} else if (k == 2) {
				if (!writes[i].pBufferInfo) { ok = 0; break; }
				buf_n += writes[i].descriptorCount;
			} else {
				if (!writes[i].pTexelBufferView) { ok = 0; break; }
				tbv_n += writes[i].descriptorCount;
			}
		}
		if (ok && img_n <= (uint64_t)UINT32_MAX && buf_n <= (uint64_t)UINT32_MAX &&
		    tbv_n <= (uint64_t)UINT32_MAX) {
			uint64_t w_bytes = (uint64_t)write_count * (uint64_t)sizeof(VkWriteDescriptorSet);
			uint64_t i_off = vkr_align8_u64((uint64_t)sizeof(struct vkr_push_desc_set) + w_bytes);
			uint64_t i_bytes = img_n * (uint64_t)sizeof(VkDescriptorImageInfo);
			uint64_t b_off = vkr_align8_u64(i_off + i_bytes);
			uint64_t b_bytes = buf_n * (uint64_t)sizeof(VkDescriptorBufferInfo);
			uint64_t t_off = vkr_align8_u64(b_off + b_bytes);
			uint64_t t_bytes = tbv_n * (uint64_t)sizeof(VkBufferView);
			uint64_t total = t_off + t_bytes;
			if (total >= t_off && vkr_size_ok(q, total)) {
				uint8_t *raw = (uint8_t *)async_rec_reserve(
					q, VKR_OP_PUSH_DESC_SET, (uint32_t)total);
				if (raw) {
					struct vkr_push_desc_set *p = (struct vkr_push_desc_set *)raw;
					VkWriteDescriptorSet *wd = (VkWriteDescriptorSet *)(raw + sizeof *p);
					VkDescriptorImageInfo *id = (VkDescriptorImageInfo *)(raw + (size_t)i_off);
					VkDescriptorBufferInfo *bd = (VkDescriptorBufferInfo *)(raw + (size_t)b_off);
					VkBufferView *td = (VkBufferView *)(raw + (size_t)t_off);
					uint32_t ic = 0u, bc = 0u, tc = 0u;
					memset(p, 0, sizeof *p);
					p->cb = (uint64_t)(uintptr_t)cb;
					p->fn = fn;
					p->layout = vkr_pack_handle(layout);
					p->bind_point = (uint32_t)bind_point;
					p->set = set;
					p->write_count = write_count;
					p->img_count = (uint32_t)img_n;
					p->buf_count = (uint32_t)buf_n;
					p->tbv_count = (uint32_t)tbv_n;
					for (i = 0u; i < write_count; i++) {
						int k = vkr_desc_write_kind(writes[i].descriptorType);
						uint32_t dc = writes[i].descriptorCount;
						wd[i] = writes[i];
						wd[i].pNext = NULL;
						wd[i].pImageInfo = NULL;
						wd[i].pBufferInfo = NULL;
						wd[i].pTexelBufferView = NULL;
						if (dc == 0u)
							continue;
						if (k == 1) {
							memcpy(id + ic, writes[i].pImageInfo, (size_t)dc * sizeof *id);
							ic += dc;
						} else if (k == 2) {
							memcpy(bd + bc, writes[i].pBufferInfo, (size_t)dc * sizeof *bd);
							bc += dc;
						} else {
							memcpy(td + tc, writes[i].pTexelBufferView, (size_t)dc * sizeof *td);
							tc += dc;
						}
					}
					async_rec_commit(q);
					return;
				}
			}
		}
		(void)async_rec_drain(q);
	}
	fn(cb, bind_point, layout, set, write_count, writes);
}

static inline void vkr_cmd_pipeline_barrier(VkCommandBuffer cb,
	VkPipelineStageFlags src_stage, VkPipelineStageFlags dst_stage, VkDependencyFlags dep_flags,
	uint32_t mb_count, const VkMemoryBarrier *mbs,
	uint32_t bmb_count, const VkBufferMemoryBarrier *bmbs,
	uint32_t imb_count, const VkImageMemoryBarrier *imbs)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		int pnext_ok = 1;
		uint32_t i;
		for (i = 0u; i < mb_count; i++)
			if (mbs[i].pNext != NULL) { pnext_ok = 0; break; }
		for (i = 0u; pnext_ok && i < bmb_count; i++)
			if (bmbs[i].pNext != NULL) { pnext_ok = 0; break; }
		for (i = 0u; pnext_ok && i < imb_count; i++)
			if (imbs[i].pNext != NULL) { pnext_ok = 0; break; }
		if (pnext_ok) {
			uint64_t m_bytes = (uint64_t)mb_count * (uint64_t)sizeof(VkMemoryBarrier);
			uint64_t b_off = vkr_align8_u64((uint64_t)sizeof(struct vkr_pipeline_barrier) + m_bytes);
			uint64_t b_bytes = (uint64_t)bmb_count * (uint64_t)sizeof(VkBufferMemoryBarrier);
			uint64_t i_off = vkr_align8_u64(b_off + b_bytes);
			uint64_t i_bytes = (uint64_t)imb_count * (uint64_t)sizeof(VkImageMemoryBarrier);
			uint64_t total = i_off + i_bytes;
			if (total >= i_off && vkr_size_ok(q, total)) {
				uint8_t *raw = (uint8_t *)async_rec_reserve(
					q, VKR_OP_PIPELINE_BARRIER, (uint32_t)total);
				if (raw) {
					struct vkr_pipeline_barrier *p = (struct vkr_pipeline_barrier *)raw;
					p->cb = (uint64_t)(uintptr_t)cb;
					p->src_stage = (uint32_t)src_stage;
					p->dst_stage = (uint32_t)dst_stage;
					p->dep_flags = (uint32_t)dep_flags;
					p->mb_count = mb_count;
					p->bmb_count = bmb_count;
					p->imb_count = imb_count;
					if (mb_count > 0u)
						memcpy(raw + sizeof *p, mbs, (size_t)m_bytes);
					if (bmb_count > 0u)
						memcpy(raw + (size_t)b_off, bmbs, (size_t)b_bytes);
					if (imb_count > 0u)
						memcpy(raw + (size_t)i_off, imbs, (size_t)i_bytes);
					async_rec_commit(q);
					return;
				}
			}
		}
		(void)async_rec_drain(q);
	}
	vkCmdPipelineBarrier(cb, src_stage, dst_stage, dep_flags, mb_count, mbs, bmb_count, bmbs, imb_count, imbs);
}

static inline void vkr_cmd_copy_buffer(VkCommandBuffer cb, VkBuffer src, VkBuffer dst,
	uint32_t count, const VkBufferCopy *regions)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		uint64_t arr = (uint64_t)count * (uint64_t)sizeof(VkBufferCopy);
		uint64_t total = (uint64_t)sizeof(struct vkr_copy_buffer) + arr;
		if (total >= (uint64_t)sizeof(struct vkr_copy_buffer) && vkr_size_ok(q, total)) {
			uint8_t *raw = (uint8_t *)async_rec_reserve(q, VKR_OP_COPY_BUFFER, (uint32_t)total);
			if (raw) {
				struct vkr_copy_buffer *p = (struct vkr_copy_buffer *)raw;
				p->cb = (uint64_t)(uintptr_t)cb;
				p->src = vkr_pack_handle(src);
				p->dst = vkr_pack_handle(dst);
				p->count = count;
				p->pad = 0u;
				if (count > 0u)
					memcpy(raw + sizeof *p, regions, (size_t)arr);
				async_rec_commit(q);
				return;
			}
		}
		(void)async_rec_drain(q);
	}
	vkCmdCopyBuffer(cb, src, dst, count, regions);
}

static inline void vkr_cmd_copy_image(VkCommandBuffer cb, VkImage src, VkImageLayout src_layout,
	VkImage dst, VkImageLayout dst_layout, uint32_t count, const VkImageCopy *regions)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		uint64_t arr = (uint64_t)count * (uint64_t)sizeof(VkImageCopy);
		uint64_t total = (uint64_t)sizeof(struct vkr_copy_image) + arr;
		if (total >= (uint64_t)sizeof(struct vkr_copy_image) && vkr_size_ok(q, total)) {
			uint8_t *raw = (uint8_t *)async_rec_reserve(q, VKR_OP_COPY_IMAGE, (uint32_t)total);
			if (raw) {
				struct vkr_copy_image *p = (struct vkr_copy_image *)raw;
				p->cb = (uint64_t)(uintptr_t)cb;
				p->src = vkr_pack_handle(src);
				p->dst = vkr_pack_handle(dst);
				p->src_layout = (uint32_t)src_layout;
				p->dst_layout = (uint32_t)dst_layout;
				p->count = count;
				p->pad = 0u;
				if (count > 0u)
					memcpy(raw + sizeof *p, regions, (size_t)arr);
				async_rec_commit(q);
				return;
			}
		}
		(void)async_rec_drain(q);
	}
	vkCmdCopyImage(cb, src, src_layout, dst, dst_layout, count, regions);
}

static inline void vkr_cmd_copy_buffer_to_image(VkCommandBuffer cb, VkBuffer src, VkImage dst,
	VkImageLayout dst_layout, uint32_t count, const VkBufferImageCopy *regions)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		uint64_t arr = (uint64_t)count * (uint64_t)sizeof(VkBufferImageCopy);
		uint64_t total = (uint64_t)sizeof(struct vkr_copy_buf_img) + arr;
		if (total >= (uint64_t)sizeof(struct vkr_copy_buf_img) && vkr_size_ok(q, total)) {
			uint8_t *raw = (uint8_t *)async_rec_reserve(q, VKR_OP_COPY_BUF_TO_IMG, (uint32_t)total);
			if (raw) {
				struct vkr_copy_buf_img *p = (struct vkr_copy_buf_img *)raw;
				p->cb = (uint64_t)(uintptr_t)cb;
				p->src = vkr_pack_handle(src);
				p->dst = vkr_pack_handle(dst);
				p->layout = (uint32_t)dst_layout;
				p->count = count;
				if (count > 0u)
					memcpy(raw + sizeof *p, regions, (size_t)arr);
				async_rec_commit(q);
				return;
			}
		}
		(void)async_rec_drain(q);
	}
	vkCmdCopyBufferToImage(cb, src, dst, dst_layout, count, regions);
}

static inline void vkr_cmd_copy_image_to_buffer(VkCommandBuffer cb, VkImage src, VkImageLayout src_layout,
	VkBuffer dst, uint32_t count, const VkBufferImageCopy *regions)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		uint64_t arr = (uint64_t)count * (uint64_t)sizeof(VkBufferImageCopy);
		uint64_t total = (uint64_t)sizeof(struct vkr_copy_buf_img) + arr;
		if (total >= (uint64_t)sizeof(struct vkr_copy_buf_img) && vkr_size_ok(q, total)) {
			uint8_t *raw = (uint8_t *)async_rec_reserve(q, VKR_OP_COPY_IMG_TO_BUF, (uint32_t)total);
			if (raw) {
				struct vkr_copy_buf_img *p = (struct vkr_copy_buf_img *)raw;
				p->cb = (uint64_t)(uintptr_t)cb;
				p->src = vkr_pack_handle(src);
				p->dst = vkr_pack_handle(dst);
				p->layout = (uint32_t)src_layout;
				p->count = count;
				if (count > 0u)
					memcpy(raw + sizeof *p, regions, (size_t)arr);
				async_rec_commit(q);
				return;
			}
		}
		(void)async_rec_drain(q);
	}
	vkCmdCopyImageToBuffer(cb, src, src_layout, dst, count, regions);
}

static inline void vkr_cmd_blit_image(VkCommandBuffer cb, VkImage src, VkImageLayout src_layout,
	VkImage dst, VkImageLayout dst_layout, uint32_t count, const VkImageBlit *regions, VkFilter filter)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		uint64_t arr = (uint64_t)count * (uint64_t)sizeof(VkImageBlit);
		uint64_t total = (uint64_t)sizeof(struct vkr_blit_image) + arr;
		if (total >= (uint64_t)sizeof(struct vkr_blit_image) && vkr_size_ok(q, total)) {
			uint8_t *raw = (uint8_t *)async_rec_reserve(q, VKR_OP_BLIT_IMAGE, (uint32_t)total);
			if (raw) {
				struct vkr_blit_image *p = (struct vkr_blit_image *)raw;
				p->cb = (uint64_t)(uintptr_t)cb;
				p->src = vkr_pack_handle(src);
				p->dst = vkr_pack_handle(dst);
				p->src_layout = (uint32_t)src_layout;
				p->dst_layout = (uint32_t)dst_layout;
				p->count = count;
				p->filter = (uint32_t)filter;
				if (count > 0u)
					memcpy(raw + sizeof *p, regions, (size_t)arr);
				async_rec_commit(q);
				return;
			}
		}
		(void)async_rec_drain(q);
	}
	vkCmdBlitImage(cb, src, src_layout, dst, dst_layout, count, regions, filter);
}

static inline void vkr_cmd_fill_buffer(VkCommandBuffer cb, VkBuffer dst, VkDeviceSize offset,
	VkDeviceSize size, uint32_t data)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_fill_buffer *p = (struct vkr_fill_buffer *)async_rec_reserve(
			q, VKR_OP_FILL_BUFFER, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)cb;
			p->dst = vkr_pack_handle(dst);
			p->offset = (uint64_t)offset;
			p->size = (uint64_t)size;
			p->data = data;
			p->pad = 0u;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	vkCmdFillBuffer(cb, dst, offset, size, data);
}

static inline void vkr_cmd_clear_color_image(VkCommandBuffer cb, VkImage img, VkImageLayout layout,
	const VkClearColorValue *color, uint32_t count, const VkImageSubresourceRange *ranges)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		uint64_t arr = (uint64_t)count * (uint64_t)sizeof(VkImageSubresourceRange);
		uint64_t total = (uint64_t)sizeof(struct vkr_clear_color_image) + arr;
		if (total >= (uint64_t)sizeof(struct vkr_clear_color_image) && vkr_size_ok(q, total)) {
			uint8_t *raw = (uint8_t *)async_rec_reserve(q, VKR_OP_CLEAR_COLOR_IMAGE, (uint32_t)total);
			if (raw) {
				struct vkr_clear_color_image *p = (struct vkr_clear_color_image *)raw;
				p->cb = (uint64_t)(uintptr_t)cb;
				p->img = vkr_pack_handle(img);
				p->layout = (uint32_t)layout;
				p->count = count;
				p->color = *color;
				if (count > 0u)
					memcpy(raw + sizeof *p, ranges, (size_t)arr);
				async_rec_commit(q);
				return;
			}
		}
		(void)async_rec_drain(q);
	}
	vkCmdClearColorImage(cb, img, layout, color, count, ranges);
}

static inline void vkr_cmd_clear_depth_stencil_image(VkCommandBuffer cb, VkImage img, VkImageLayout layout,
	const VkClearDepthStencilValue *ds, uint32_t count, const VkImageSubresourceRange *ranges)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		uint64_t arr = (uint64_t)count * (uint64_t)sizeof(VkImageSubresourceRange);
		uint64_t total = (uint64_t)sizeof(struct vkr_clear_ds_image) + arr;
		if (total >= (uint64_t)sizeof(struct vkr_clear_ds_image) && vkr_size_ok(q, total)) {
			uint8_t *raw = (uint8_t *)async_rec_reserve(q, VKR_OP_CLEAR_DS_IMAGE, (uint32_t)total);
			if (raw) {
				struct vkr_clear_ds_image *p = (struct vkr_clear_ds_image *)raw;
				p->cb = (uint64_t)(uintptr_t)cb;
				p->img = vkr_pack_handle(img);
				p->layout = (uint32_t)layout;
				p->count = count;
				p->ds = *ds;
				if (count > 0u)
					memcpy(raw + sizeof *p, ranges, (size_t)arr);
				async_rec_commit(q);
				return;
			}
		}
		(void)async_rec_drain(q);
	}
	vkCmdClearDepthStencilImage(cb, img, layout, ds, count, ranges);
}

static inline void vkr_cmd_dispatch(VkCommandBuffer cb, uint32_t gx, uint32_t gy, uint32_t gz)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_dispatch *p = (struct vkr_dispatch *)async_rec_reserve(
			q, VKR_OP_DISPATCH, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)cb;
			p->gx = gx;
			p->gy = gy;
			p->gz = gz;
			p->pad = 0u;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	vkCmdDispatch(cb, gx, gy, gz);
}

static inline void vkr_cmd_dispatch_indirect(VkCommandBuffer cb, VkBuffer buf, VkDeviceSize offset)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_dispatch_indirect *p = (struct vkr_dispatch_indirect *)async_rec_reserve(
			q, VKR_OP_DISPATCH_INDIRECT, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)cb;
			p->buf = vkr_pack_handle(buf);
			p->offset = (uint64_t)offset;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	vkCmdDispatchIndirect(cb, buf, offset);
}

static inline void vkr_cmd_query_op(VkCommandBuffer cb, VkQueryPool pool, uint32_t kind,
	uint32_t query, uint32_t count, uint32_t flags)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_query_op *p = (struct vkr_query_op *)async_rec_reserve(
			q, VKR_OP_QUERY_OP, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)cb;
			p->pool = vkr_pack_handle(pool);
			p->kind = kind;
			p->query = query;
			p->count = count;
			p->flags = flags;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	if (kind == VKR_QUERY_RESET)
		vkCmdResetQueryPool(cb, pool, query, count);
	else if (kind == VKR_QUERY_BEGIN)
		vkCmdBeginQuery(cb, pool, query, (VkQueryControlFlags)flags);
	else
		vkCmdEndQuery(cb, pool, query);
}

static inline void vkr_cmd_copy_query_pool_results(VkCommandBuffer cb, VkQueryPool pool,
	uint32_t first, uint32_t count, VkBuffer dst_buf, VkDeviceSize dst_off, VkDeviceSize stride,
	VkQueryResultFlags flags)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_copy_query_results *p = (struct vkr_copy_query_results *)async_rec_reserve(
			q, VKR_OP_COPY_QUERY_RESULTS, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)cb;
			p->pool = vkr_pack_handle(pool);
			p->dst_buf = vkr_pack_handle(dst_buf);
			p->dst_off = (uint64_t)dst_off;
			p->stride = (uint64_t)stride;
			p->first = first;
			p->count = count;
			p->flags = (uint32_t)flags;
			p->pad = 0u;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	vkCmdCopyQueryPoolResults(cb, pool, first, count, dst_buf, dst_off, stride, flags);
}

#if defined(VK_EXT_conditional_rendering)
static inline void vkr_cmd_begin_cond_render(VkCommandBuffer cb, PFN_vkCmdBeginConditionalRenderingEXT fn,
	const VkConditionalRenderingBeginInfoEXT *bi)
{
	if (vkr_active_for(cb) && bi->pNext == NULL) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_cond_render *p = (struct vkr_cond_render *)async_rec_reserve(
			q, VKR_OP_COND_RENDER, (uint32_t)sizeof *p);
		if (p) {
			memset(p, 0, sizeof *p);
			p->cb = (uint64_t)(uintptr_t)cb;
			p->fn_begin = fn;
			p->buf = vkr_pack_handle(bi->buffer);
			p->offset = (uint64_t)bi->offset;
			p->begin = 1u;
			p->flags = (uint32_t)bi->flags;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	} else {
		vkr_drain_if_active(cb);
	}
	fn(cb, bi);
}

static inline void vkr_cmd_end_cond_render(VkCommandBuffer cb, PFN_vkCmdEndConditionalRenderingEXT fn)
{
	if (vkr_active_for(cb)) {
		struct async_rec *q = CTIL_N(vk_rec_q);
		struct vkr_cond_render *p = (struct vkr_cond_render *)async_rec_reserve(
			q, VKR_OP_COND_RENDER, (uint32_t)sizeof *p);
		if (p) {
			memset(p, 0, sizeof *p);
			p->cb = (uint64_t)(uintptr_t)cb;
			p->fn_end = fn;
			p->begin = 0u;
			async_rec_commit(q);
			return;
		}
		(void)async_rec_drain(q);
	}
	fn(cb);
}
#endif

#endif /* CTIL_VULKAN_PRIV_H */
