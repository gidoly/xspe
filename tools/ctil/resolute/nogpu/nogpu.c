/* nogpu.c - the vulkan resolute's host interfaces with no GPU: a build whose
 * binary runs only with --no-gpu (a host with no Vulkan loader, such as an
 * i386 build: XSPE_WITH_VULKAN=OFF, cmake/kit.cmake). Opening the presenter
 * fails (host_vkp_open is -1), every other call does nothing and answers 0
 * or -1. One function for each prototype of ../vulkan/vulkan.h, written
 * from it (a missing one fails the binary's link).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdint.h>

#include "vulkan.h"

uint64_t CTIL_N(host_vk_arena_base)(uint8_t *bytes)
{
	(void)bytes;
	return 0;
}

void CTIL_N(host_vk_cmd_set_viewport)(uint64_t command_buffer, uint32_t first_viewport, uint32_t viewport_count, uint64_t p_viewports)
{
	(void)command_buffer;
	(void)first_viewport;
	(void)viewport_count;
	(void)p_viewports;
}

void CTIL_N(host_vk_cmd_set_scissor)(uint64_t command_buffer, uint32_t first_scissor, uint32_t scissor_count, uint64_t p_scissors)
{
	(void)command_buffer;
	(void)first_scissor;
	(void)scissor_count;
	(void)p_scissors;
}

void CTIL_N(host_vk_cmd_set_depth_test_enable)(uint64_t command_buffer, uint32_t depth_test_enable)
{
	(void)command_buffer;
	(void)depth_test_enable;
}

void CTIL_N(host_vk_cmd_set_depth_write_enable)(uint64_t command_buffer, uint32_t depth_write_enable)
{
	(void)command_buffer;
	(void)depth_write_enable;
}

void CTIL_N(host_vk_cmd_set_depth_compare_op)(uint64_t command_buffer, uint32_t depth_compare_op)
{
	(void)command_buffer;
	(void)depth_compare_op;
}

void CTIL_N(host_vk_cmd_set_cull_mode)(uint64_t command_buffer, uint32_t cull_mode)
{
	(void)command_buffer;
	(void)cull_mode;
}

void CTIL_N(host_vk_cmd_set_front_face)(uint64_t command_buffer, uint32_t front_face)
{
	(void)command_buffer;
	(void)front_face;
}

void CTIL_N(host_vk_cmd_set_stencil_reference)(uint64_t command_buffer, uint32_t face_mask, uint32_t reference)
{
	(void)command_buffer;
	(void)face_mask;
	(void)reference;
}

void CTIL_N(host_vk_cmd_set_blend_constants)(uint64_t command_buffer, uint64_t blend_constants)
{
	(void)command_buffer;
	(void)blend_constants;
}

void CTIL_N(host_vk_cmd_set_color_blend_equation_ext)(uint64_t command_buffer, uint32_t first_attachment, uint32_t attachment_count, uint64_t p_color_blend_equations)
{
	(void)command_buffer;
	(void)first_attachment;
	(void)attachment_count;
	(void)p_color_blend_equations;
}

void CTIL_N(host_vk_cmd_bind_pipeline)(uint64_t command_buffer, uint32_t pipeline_bind_point, uint64_t pipeline)
{
	(void)command_buffer;
	(void)pipeline_bind_point;
	(void)pipeline;
}

void CTIL_N(host_vk_cmd_bind_vertex_buffers)(uint64_t command_buffer, uint32_t first_binding, uint32_t binding_count, uint64_t p_buffers, uint64_t p_offsets)
{
	(void)command_buffer;
	(void)first_binding;
	(void)binding_count;
	(void)p_buffers;
	(void)p_offsets;
}

void CTIL_N(host_vk_cmd_bind_index_buffer)(uint64_t command_buffer, uint64_t buffer, uint64_t offset, uint32_t index_type)
{
	(void)command_buffer;
	(void)buffer;
	(void)offset;
	(void)index_type;
}

void CTIL_N(host_vk_cmd_begin_rendering)(uint64_t command_buffer, uint64_t p_rendering_info)
{
	(void)command_buffer;
	(void)p_rendering_info;
}

void CTIL_N(host_vk_cmd_end_rendering)(uint64_t command_buffer)
{
	(void)command_buffer;
}

void CTIL_N(host_vk_cmd_draw)(uint64_t command_buffer, uint32_t vertex_count, uint32_t instance_count, uint32_t first_vertex, uint32_t first_instance)
{
	(void)command_buffer;
	(void)vertex_count;
	(void)instance_count;
	(void)first_vertex;
	(void)first_instance;
}

void CTIL_N(host_vk_cmd_draw_indexed)(uint64_t command_buffer, uint32_t index_count, uint32_t instance_count, uint32_t first_index, int32_t vertex_offset, uint32_t first_instance)
{
	(void)command_buffer;
	(void)index_count;
	(void)instance_count;
	(void)first_index;
	(void)vertex_offset;
	(void)first_instance;
}

void CTIL_N(host_vk_cmd_clear_attachments)(uint64_t command_buffer, uint32_t attachment_count, uint64_t p_attachments, uint32_t rect_count, uint64_t p_rects)
{
	(void)command_buffer;
	(void)attachment_count;
	(void)p_attachments;
	(void)rect_count;
	(void)p_rects;
}

int32_t CTIL_N(host_vk_create_shader_module)(uint64_t device, uint64_t p_create_info, uint64_t p_allocator, uint64_t p_shader_module)
{
	(void)device;
	(void)p_create_info;
	(void)p_allocator;
	(void)p_shader_module;
	return -1;
}

void CTIL_N(host_vk_destroy_shader_module)(uint64_t device, uint64_t shader_module, uint64_t p_allocator)
{
	(void)device;
	(void)shader_module;
	(void)p_allocator;
}

void CTIL_N(host_vk_destroy_pipeline)(uint64_t device, uint64_t pipeline, uint64_t p_allocator)
{
	(void)device;
	(void)pipeline;
	(void)p_allocator;
}

int32_t CTIL_N(host_vk_create_graphics_pipelines)(uint64_t device, uint64_t pipeline_cache, uint32_t create_info_count, uint64_t p_create_infos, uint64_t p_allocator, uint64_t p_pipelines)
{
	(void)device;
	(void)pipeline_cache;
	(void)create_info_count;
	(void)p_create_infos;
	(void)p_allocator;
	(void)p_pipelines;
	return -1;
}

int32_t CTIL_N(host_vk_create_sampler)(uint64_t device, uint64_t p_create_info, uint64_t p_allocator, uint64_t p_sampler)
{
	(void)device;
	(void)p_create_info;
	(void)p_allocator;
	(void)p_sampler;
	return -1;
}

void CTIL_N(host_vk_destroy_sampler)(uint64_t device, uint64_t sampler, uint64_t p_allocator)
{
	(void)device;
	(void)sampler;
	(void)p_allocator;
}

int32_t CTIL_N(host_vk_create_image_view)(uint64_t device, uint64_t p_create_info, uint64_t p_allocator, uint64_t p_view)
{
	(void)device;
	(void)p_create_info;
	(void)p_allocator;
	(void)p_view;
	return -1;
}

void CTIL_N(host_vk_destroy_image_view)(uint64_t device, uint64_t image_view, uint64_t p_allocator)
{
	(void)device;
	(void)image_view;
	(void)p_allocator;
}

void CTIL_N(host_vk_cmd_push_descriptor_set)(uint64_t command_buffer, uint32_t pipeline_bind_point, uint64_t layout, uint32_t set, uint32_t descriptor_write_count, uint64_t p_descriptor_writes)
{
	(void)command_buffer;
	(void)pipeline_bind_point;
	(void)layout;
	(void)set;
	(void)descriptor_write_count;
	(void)p_descriptor_writes;
}

int32_t CTIL_N(host_vkp_open)(uint32_t width, uint32_t height, uint32_t mode)
{
	(void)width;
	(void)height;
	(void)mode;
	return -1; /* no GPU */
}

void CTIL_N(host_vkp_close)(void)
{
}

uint64_t CTIL_N(host_vkp_device)(void)
{
	return 0;
}

uint64_t CTIL_N(host_vkp_pipeline_layout)(void)
{
	return 0;
}

int32_t CTIL_N(host_vk_allocate_descriptor_sets)(uint64_t device, uint64_t p_allocate_info,
	uint64_t p_descriptor_sets)
{
	(void)device;
	(void)p_allocate_info;
	(void)p_descriptor_sets;
	return -1;
}

void CTIL_N(host_vk_update_descriptor_sets)(uint64_t device, uint32_t descriptor_write_count,
	uint64_t p_descriptor_writes, uint32_t descriptor_copy_count, uint64_t p_descriptor_copies)
{
	(void)device;
	(void)descriptor_write_count;
	(void)p_descriptor_writes;
	(void)descriptor_copy_count;
	(void)p_descriptor_copies;
}

void CTIL_N(host_vk_cmd_bind_descriptor_sets)(uint64_t command_buffer, uint32_t pipeline_bind_point,
	uint64_t layout, uint32_t first_set, uint32_t descriptor_set_count, uint64_t p_descriptor_sets,
	uint32_t dynamic_offset_count, uint64_t p_dynamic_offsets)
{
	(void)command_buffer;
	(void)pipeline_bind_point;
	(void)layout;
	(void)first_set;
	(void)descriptor_set_count;
	(void)p_descriptor_sets;
	(void)dynamic_offset_count;
	(void)p_dynamic_offsets;
}

uint32_t CTIL_N(host_vk_on)(uint32_t key)
{
	(void)key;
	return 0;
}

uint64_t CTIL_N(host_vkp_texture_pool)(void)
{
	return 0;
}

uint64_t CTIL_N(host_vkp_texture_set_layout)(void)
{
	return 0;
}

uint32_t CTIL_N(host_vkp_upload_chunk)(void)
{
	return 0;
}

void CTIL_N(host_vkp_read_barrier)(uint64_t command_buffer)
{
	(void)command_buffer;
}

int32_t CTIL_N(host_vkp_poll)(void)
{
	return -1;
}

void CTIL_N(host_vkp_title)(uint32_t c)
{
	(void)c;
}

void CTIL_N(host_vkp_title_fact)(uint32_t which)
{
	(void)which;
}

void CTIL_N(host_vkp_video_mode)(uint32_t width, uint32_t height)
{
	(void)width;
	(void)height;
}

uint32_t CTIL_N(host_vkp_surface_size)(void)
{
	return 0;
}

void CTIL_N(host_vkp_show_rect)(uint32_t x, uint32_t y, uint32_t w, uint32_t h)
{
	(void)x;
	(void)y;
	(void)w;
	(void)h;
}

uint32_t CTIL_N(host_vkp_image)(uint32_t width, uint32_t height, uint32_t format)
{
	(void)width;
	(void)height;
	(void)format;
	return 0;
}

uint32_t CTIL_N(host_vkp_image_layers)(uint32_t width, uint32_t height, uint32_t format, uint32_t layers)
{
	(void)width;
	(void)height;
	(void)format;
	(void)layers;
	return 0;
}

uint64_t CTIL_N(host_vkp_image_view)(uint32_t image)
{
	(void)image;
	return 0;
}

uint64_t CTIL_N(host_vkp_image_layer_view)(uint32_t image, uint32_t layer)
{
	(void)image;
	(void)layer;
	return 0;
}

uint64_t CTIL_N(host_vkp_upload_buffer)(uint32_t k)
{
	(void)k;
	return 0;
}

uint32_t CTIL_N(host_vkp_upload_size)(void)
{
	return 0;
}

uint32_t CTIL_N(host_vkp_upload_cached)(void)
{
	return 0;
}

uint32_t CTIL_N(host_vkp_host_mem_import_align)(void)
{
	return 0;
}

uint64_t CTIL_N(host_vkp_import_host_buffer)(uint64_t ptr, uint64_t size)
{
	(void)ptr;
	(void)size;
	return 0;
}

void CTIL_N(host_vkp_free_imported_buffer)(uint64_t handle)
{
	(void)handle;
}

uint32_t CTIL_N(host_vkp_in_flight)(void)
{
	return 1u;
}

uint32_t CTIL_N(host_vkp_format_features)(uint32_t format)
{
	(void)format;
	return 0;
}

void CTIL_N(host_vkp_say_depth_formats)(void)
{
}

void CTIL_N(host_vkp_say)(const char *s)
{
	(void)s;
}

void CTIL_N(host_vkp_put8)(uint32_t offset, uint32_t value)
{
	(void)offset;
	(void)value;
}

void CTIL_N(host_vkp_put16)(uint32_t offset, uint32_t value)
{
	(void)offset;
	(void)value;
}

void CTIL_N(host_vkp_put32)(uint32_t offset, uint32_t value)
{
	(void)offset;
	(void)value;
}

void CTIL_N(host_vkp_put_words)(uint32_t offset, const uint32_t *words, uint32_t from, uint32_t count)
{
	(void)offset;
	(void)words;
	(void)from;
	(void)count;
}

void CTIL_N(host_vkp_put_span)(uint32_t offset, const uint32_t *words, uint32_t from, uint32_t count)
{
	(void)offset;
	(void)words;
	(void)from;
	(void)count;
}

void CTIL_N(host_vkp_put_pages)(uint32_t offset, const uint32_t *words, uint32_t from, uint32_t count)
{
	(void)offset;
	(void)words;
	(void)from;
	(void)count;
}

void CTIL_N(host_vkp_put_span64)(uint32_t offset, const uint64_t *words, uint32_t from, uint32_t count)
{
	(void)offset;
	(void)words;
	(void)from;
	(void)count;
}

uint64_t CTIL_N(host_vkp_frame_begin)(void)
{
	return 0;
}

void CTIL_N(host_vkp_pass_barrier)(void)
{
}

void CTIL_N(host_vkp_pass_barrier_domains)(uint32_t domains)
{
	(void)domains;
}

void CTIL_N(host_vkp_bind_programs)(uint32_t vp_offset, uint32_t fp_offset)
{
	(void)vp_offset;
	(void)fp_offset;
}

void CTIL_N(host_vkp_bind_gcn)(uint32_t offset)
{
	(void)offset;
}

uint32_t CTIL_N(host_vkp_shade_debug)(void)
{
	return 0;
}

int32_t CTIL_N(host_vkp_frame_end)(uint32_t image)
{
	(void)image;
	return -1;
}

uint32_t CTIL_N(host_vkp_pixel)(uint32_t x, uint32_t y)
{
	(void)x;
	(void)y;
	return 0;
}

int32_t CTIL_N(host_vkp_dump)(const char *path)
{
	(void)path;
	return -1;
}

uint32_t CTIL_N(host_vkp_texture)(uint32_t width, uint32_t height, uint32_t depth, uint32_t layers, uint32_t levels, uint32_t format, uint32_t flags)
{
	(void)width;
	(void)height;
	(void)depth;
	(void)layers;
	(void)levels;
	(void)format;
	(void)flags;
	return 0;
}

void CTIL_N(host_vkp_image_free)(uint32_t image)
{
	(void)image;
}

uint64_t CTIL_N(host_vkp_image_handle)(uint32_t image)
{
	(void)image;
	return 0;
}

void CTIL_N(host_vkp_image_use)(uint32_t image, uint32_t use)
{
	(void)image;
	(void)use;
}

void CTIL_N(host_vkp_texture_copy)(uint32_t image, uint32_t level, uint32_t layer, uint32_t width, uint32_t height, uint32_t depth, uint32_t offset)
{
	(void)image;
	(void)level;
	(void)layer;
	(void)width;
	(void)height;
	(void)depth;
	(void)offset;
}

void CTIL_N(host_vkp_put_guest)(uint32_t offset, uint32_t ea, uint32_t bytes, uint32_t swap)
{
	(void)offset;
	(void)ea;
	(void)bytes;
	(void)swap;
}

void CTIL_N(host_vkp_put_wmem)(uint32_t offset, uint64_t ea, uint32_t bytes)
{
	(void)offset;
	(void)ea;
	(void)bytes;
}

void CTIL_N(host_vkp_zero)(uint32_t offset, uint32_t bytes)
{
	(void)offset;
	(void)bytes;
}

uint32_t CTIL_N(host_vkp_put_indices)(uint32_t offset, uint32_t ea, uint32_t count, uint32_t wide, uint32_t restart,
	uint32_t restart_index)
{
	(void)offset;
	(void)ea;
	(void)count;
	(void)wide;
	(void)restart;
	(void)restart_index;
	return 0;
}

int32_t CTIL_N(host_vkp_put_quad_indices)(uint32_t offset, uint32_t quad_count, uint32_t first)
{
	(void)offset;
	(void)quad_count;
	(void)first;
	return -1;
}

void CTIL_N(host_vkp_put_constants)(uint32_t offset, const uint32_t *words, uint32_t bytes)
{
	(void)offset;
	(void)words;
	(void)bytes;
}

void CTIL_N(host_vkp_put_guest_strided)(uint32_t offset, uint32_t ea, uint32_t count, uint32_t stride, uint32_t bytes,
	uint32_t step, uint32_t swap)
{
	(void)offset;
	(void)ea;
	(void)count;
	(void)stride;
	(void)bytes;
	(void)step;
	(void)swap;
}

int32_t CTIL_N(host_vkp_read_image)(uint32_t image, uint32_t width, uint32_t height, uint32_t offset, uint32_t texel_bytes)
{
	(void)image;
	(void)width;
	(void)height;
	(void)offset;
	(void)texel_bytes;
	return -1;
}

void CTIL_N(host_vkp_wait)(void)
{
}

void CTIL_N(host_vkp_wait_last)(void)
{
}

uint32_t CTIL_N(host_vkp_sync_writeback)(void)
{
	return 0;
}

void CTIL_N(host_vkp_get_guest)(uint32_t ea, uint32_t offset, uint32_t bytes, uint32_t swap)
{
	(void)ea;
	(void)offset;
	(void)bytes;
	(void)swap;
}

void CTIL_N(host_vkp_get_guest_rect)(uint32_t ea, uint32_t offset, uint32_t row_bytes, uint32_t height,
	uint32_t dst_pitch, uint32_t swap)
{
	(void)ea;
	(void)offset;
	(void)row_bytes;
	(void)height;
	(void)dst_pitch;
	(void)swap;
}

int32_t CTIL_N(host_vkp_defer_writeback)(uint32_t image, uint32_t width, uint32_t height, uint32_t texel_bytes,
	uint32_t ea, uint32_t dst_pitch, uint32_t swap)
{
	(void)image;
	(void)width;
	(void)height;
	(void)texel_bytes;
	(void)ea;
	(void)dst_pitch;
	(void)swap;
	return -1;
}

uint32_t CTIL_N(host_vkp_get)(uint32_t offset, uint32_t bytes)
{
	(void)offset;
	(void)bytes;
	return 0;
}

void CTIL_N(host_vkp_get_span)(uint32_t offset, uint32_t *words, uint32_t from, uint32_t count)
{
	(void)offset;
	(void)words;
	(void)from;
	(void)count;
}

uint64_t CTIL_N(host_vkp_hash_rgb)(uint32_t offset, uint32_t pixels)
{
	(void)offset;
	(void)pixels;
	return 0;
}

int32_t CTIL_N(host_vkp_hash_later)(uint32_t image, uint32_t width, uint32_t height)
{
	(void)image;
	(void)width;
	(void)height;
	return -1;
}

uint32_t CTIL_N(host_vkp_hashes)(void)
{
	return 0;
}

uint64_t CTIL_N(host_vkp_hash_take)(void)
{
	return 0;
}

void CTIL_N(host_vkp_flush)(void)
{
}

uint32_t CTIL_N(host_vkp_query_begin)(void)
{
	return 0;
}

void CTIL_N(host_vkp_query_end)(void)
{
}

uint32_t CTIL_N(host_vkp_query_room)(void)
{
	return 0;
}

void CTIL_N(host_vkp_query_clear)(void)
{
}

uint64_t CTIL_N(host_vkp_query_read)(void)
{
	return 0;
}

int32_t CTIL_N(host_vkp_raster_open)(uint32_t width, uint32_t height, uint32_t bits)
{
	(void)width;
	(void)height;
	(void)bits;
	return -1;
}

uint32_t CTIL_N(host_vkp_shader_int64)(void)
{
	return 0;
}

uint32_t CTIL_N(host_vkp_shader_float64)(void)
{
	return 0;
}

uint32_t CTIL_N(host_vkp_raster_data_range)(void)
{
	return 0;
}

uint64_t CTIL_N(host_vkp_raster_pipeline)(uint64_t module)
{
	(void)module;
	return 0;
}

void CTIL_N(host_vkp_raster_dispatch)(uint64_t pipeline, uint32_t offset, uint32_t gx, uint32_t gy)
{
	(void)pipeline;
	(void)offset;
	(void)gx;
	(void)gy;
}

void CTIL_N(host_vkp_raster_upload)(uint32_t x, uint32_t y, uint32_t w, uint32_t h, uint32_t offset)
{
	(void)x;
	(void)y;
	(void)w;
	(void)h;
	(void)offset;
}

int32_t CTIL_N(host_vkp_raster_read)(uint32_t x, uint32_t y, uint32_t w, uint32_t h, uint32_t offset)
{
	(void)x;
	(void)y;
	(void)w;
	(void)h;
	(void)offset;
	return -1;
}

uint32_t CTIL_N(host_vkp_raster_output)(uint32_t w, uint32_t h)
{
	(void)w;
	(void)h;
	return 0;
}

uint64_t CTIL_N(host_vkp_compute_pipeline)(uint64_t module)
{
	(void)module;
	return 0;
}

void CTIL_N(host_vkp_compute_dispatch)(uint64_t pipeline, uint32_t offset, uint32_t n, uint64_t writes, uint32_t gx, uint32_t gy, uint32_t gz)
{
	(void)pipeline;
	(void)offset;
	(void)n;
	(void)writes;
	(void)gx;
	(void)gy;
	(void)gz;
}

void CTIL_N(host_vkp_upload_to_guest)(uint32_t ea, uint32_t offset, uint32_t bytes)
{
	(void)ea;
	(void)offset;
	(void)bytes;
}
