/* metal.m - Objective-C MRC implementation of the Metal 4 host ISA resolute.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled with -fno-objc-arc -Wall -Wextra -Werror on Apple platforms.
 * Implements Metal 4 command wrappers (src/isa/mtl/host.lisp), flat :desc
 * bridge translation (src/isa/mtl/layout.lisp), device selection,
 * MTLBinaryArchive disk caching, and validation diagnostics [MTLSDK]
 * [MTLTBDR] [MTLVAL] [APPLEM5].
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#import "metal_priv.h"
#include "../common/setting.h" /* --mtl-device, --mtl-off, --mtl-archive: the platform's store */

_Static_assert(sizeof(MTLResourceID) == sizeof(uint64_t), "MTLResourceID must be 64 bits");

id<MTLBinaryArchive> CTIL_N(mtl_active_archive) = nil;
id<MTLDevice> CTIL_N(mtl_active_device) = nil;
struct async_pso *CTIL_N(mtl_pso_q) = NULL;
int CTIL_N(mtl_validation_active) = 0;

/* FNV-1a 32-bit hash matching mtl-key-hash in src/isa/mtl/cost.lisp */
static uint32_t mtl_key_hash(const char *s, size_t len)
{
	uint32_t h = 0x811C9DC5u;
	size_t i;
	for (i = 0; i < len; i++) {
		h ^= (uint8_t)s[i];
		h *= 0x01000193u;
	}
	return h;
}

/* V, the value of one of Metal's own variables, says it is on */
static int mtl_truthy(const char *v)
{
	if (!v || !v[0])
		return 0;
	return strcmp(v, "0") != 0 && strcmp(v, "false") != 0 && strcmp(v, "ignore") != 0;
}

uint64_t CTIL_N(host_mtl_arena_base)(uint8_t *bytes)
{
	return (uint64_t)(uintptr_t)bytes;
}

#define MTL_ON_CACHE_CAP  128u
#define MTL_ON_CACHE_MASK (MTL_ON_CACHE_CAP - 1u)
static uint32_t g_mtl_on_key[MTL_ON_CACHE_CAP];
static uint8_t  g_mtl_on_val[MTL_ON_CACHE_CAP];
static uint8_t  g_mtl_on_off_set = 0u;
static char     g_mtl_on_off_buf[256];

static uint32_t mtl_on_eval(uint32_t key, const char *off)
{
	const char *p = off;
	while (p && *p) {
		const char *sep = strchr(p, ',');
		size_t len = sep ? (size_t)(sep - p) : strlen(p);
		if (len > 0) {
			if (len > 2 && p[0] == '0' && (p[1] == 'x' || p[1] == 'X')) {
				char buf[32];
				size_t copy = len < sizeof buf - 1 ? len : sizeof buf - 1;
				memcpy(buf, p, copy);
				buf[copy] = '\0';
				if ((uint32_t)strtoul(buf, NULL, 16) == key)
					return 0u;
			} else if (mtl_key_hash(p, len) == key) {
				return 0u;
			}
		}
		p = sep ? sep + 1 : NULL;
	}
	return 1u;
}

uint32_t CTIL_N(host_mtl_on)(uint32_t key)
{
	const char *off = CTIL_N(setting)("MTL_OFF");
	uint8_t off_now = (off && *off) ? 1u : 0u;
	size_t off_len = off_now ? strlen(off) : 0u;
	uint32_t slot, step;
	if (off_len >= sizeof g_mtl_on_off_buf)
		return mtl_on_eval(key, off);
	if (off_now != g_mtl_on_off_set ||
	    (off_now && strcmp(off, g_mtl_on_off_buf) != 0)) {
		memset(g_mtl_on_val, 0, sizeof g_mtl_on_val);
		g_mtl_on_off_set = off_now;
		if (off_now) {
			memcpy(g_mtl_on_off_buf, off, off_len + 1u);
		} else {
			g_mtl_on_off_buf[0] = '\0';
		}
	}
	slot = (key ^ (key >> 8) ^ (key >> 16)) & MTL_ON_CACHE_MASK;
	for (step = 0u; step < MTL_ON_CACHE_CAP; step++) {
		uint32_t idx = (slot + step) & MTL_ON_CACHE_MASK;
		uint8_t v = g_mtl_on_val[idx];
		if (v == 0u) {
			uint32_t res = mtl_on_eval(key, off);
			g_mtl_on_key[idx] = key;
			g_mtl_on_val[idx] = res ? 2u : 1u;
			return res;
		}
		if (g_mtl_on_key[idx] == key)
			return (v == 2u) ? 1u : 0u;
	}
	return mtl_on_eval(key, off);
}

void CTIL_N(mtl_log_validation_status)(id<MTLDevice> dev)
{
	const char *dbg = getenv("MTL_DEBUG_LAYER");
	const char *err_mode = getenv("MTL_DEBUG_LAYER_ERROR_MODE");
	const char *warn_mode = getenv("MTL_DEBUG_LAYER_WARNING_MODE");
	const char *unret = getenv("MTL_DEBUG_LAYER_VALIDATE_UNRETAINED_RESOURCES");
	const char *sval = getenv("MTL_SHADER_VALIDATION");
	const char *cap = getenv("MTL_CAPTURE_ENABLED");
	int dbg_on = mtl_truthy(dbg);
	int sval_on = mtl_truthy(sval);
	CTIL_N(mtl_validation_active) = (dbg_on || sval_on) ? 1 : 0;
	/* [MTLVAL]: Metal's own validation variables, read by Metal at the device's creation: said here as they were */
	fprintf(stderr,
		CTIL_NAME ": Metal 4 device \"%s\" (MTL_DEBUG_LAYER=%s, error=%s, warning=%s, unretained=%s, "
		"MTL_SHADER_VALIDATION=%s, MTL_CAPTURE_ENABLED=%s, encoderExecutionStatus=%s)\n",
		dev ? [[dev name] UTF8String] : "none",
		dbg ? dbg : "unset",
		err_mode ? err_mode : "default",
		warn_mode ? warn_mode : "default",
		unret ? unret : "unset",
		sval ? sval : "unset",
		cap ? cap : "unset",
		CTIL_N(mtl_validation_active) ? "enabled" : "off");
}

id<MTLDevice> CTIL_N(mtl_select_device)(void)
{
	NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
	unsigned long idx = 0;
	const char *env_dev = CTIL_N(setting)("MTL_DEVICE");
	if (env_dev && env_dev[0]) {
		char *end = NULL;
		idx = strtoul(env_dev, &end, 10);
		if (end && *end) {
			fprintf(stderr, CTIL_NAME ": %s %s is not a device's index (0, 1, ...)\n", CTIL_N(setting_said)("MTL_DEVICE"),
				env_dev);
			[pool drain];
			return nil;
		}
	}
	id<MTLDevice> dev = nil;
#if TARGET_OS_IPHONE
	if (idx == 0)
		dev = MTLCreateSystemDefaultDevice();
#else
	NSArray<id<MTLDevice>> *devices = MTLCopyAllDevices();
	if (devices && idx < [devices count])
		dev = [[devices objectAtIndex:(NSUInteger)idx] retain];
	else if ((!devices || [devices count] == 0) && idx == 0)
		dev = MTLCreateSystemDefaultDevice();
	if (devices)
		[devices release];
#endif
	if (!dev) {
		fprintf(stderr, CTIL_NAME ": no Metal device at index %lu\n", idx);
		[pool drain];
		return nil;
	}
	BOOL ok_apple7 = [dev supportsFamily:MTLGPUFamilyApple7];
	BOOL ok_mtl4 = NO;
	if (@available(macOS 26.0, iOS 26.0, *))
		ok_mtl4 = [dev supportsFamily:MTLGPUFamilyMetal4];
	if (!ok_apple7 || !ok_mtl4) {
		fprintf(stderr,
			CTIL_NAME ": Metal device \"%s\" lacks Metal 4 / Apple7+ baseline (Apple7=%d, Metal4=%d)\n",
			[[dev name] UTF8String], (int)ok_apple7, (int)ok_mtl4);
		[dev release];
		[pool drain];
		return nil;
	}
	[pool drain];
	return dev;
}

id<MTLBinaryArchive> CTIL_N(mtl_open_binary_archive)(id<MTLDevice> dev, char *out_path, size_t path_cap)
{
	NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
	const char *path = CTIL_N(setting)("MTL_ARCHIVE");
	if (out_path && path_cap > 0)
		out_path[0] = '\0';
	if (!dev || !path || !path[0]) {
		[pool drain];
		return nil;
	}
	if (out_path && path_cap > 0)
		snprintf(out_path, path_cap, "%s", path);
	MTLBinaryArchiveDescriptor *desc = [[MTLBinaryArchiveDescriptor alloc] init];
	NSString *ns_path = [NSString stringWithUTF8String:path];
	NSError *err = nil;
	id<MTLBinaryArchive> archive = nil;
	if ([[NSFileManager defaultManager] fileExistsAtPath:ns_path]) {
		desc.url = [NSURL fileURLWithPath:ns_path];
		archive = [dev newBinaryArchiveWithDescriptor:desc error:&err];
		if (!archive) {
			fprintf(stderr, CTIL_NAME ": MTLBinaryArchive load \"%s\" failed (%s), creating fresh archive\n",
				path, err ? [[err localizedDescription] UTF8String] : "unknown error");
			desc.url = nil;
		}
	}
	if (!archive) {
		err = nil;
		archive = [dev newBinaryArchiveWithDescriptor:desc error:&err];
		if (!archive && err)
			fprintf(stderr, CTIL_NAME ": MTLBinaryArchive create failed: %s\n",
				[[err localizedDescription] UTF8String]);
	}
	[desc release];
	[pool drain];
	return archive;
}

void CTIL_N(mtl_save_binary_archive)(id<MTLBinaryArchive> archive, const char *path)
{
	if (!archive || !path || !path[0])
		return;
	NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
	NSURL *url = [NSURL fileURLWithPath:[NSString stringWithUTF8String:path]];
	NSError *err = nil;
	if (![archive serializeToURL:url error:&err])
		fprintf(stderr, CTIL_NAME ": MTLBinaryArchive serialize \"%s\" failed: %s\n", path,
			err ? [[err localizedDescription] UTF8String] : "unknown error");
	[pool drain];
}

/* ---- MTL4RenderCommandEncoder -------------------------------------------------------------------- */

void CTIL_N(host_mtl_4_render_command_encoder_set_viewports_count)(uint64_t enc, uint64_t viewports, uint64_t count)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e && viewports && count > 0)
		[e setViewports:(const MTLViewport *)(uintptr_t)viewports count:(NSUInteger)count];
}

void CTIL_N(host_mtl_4_render_command_encoder_set_scissor_rects_count)(uint64_t enc, uint64_t scissor_rects,
	uint64_t count)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e && scissor_rects && count > 0)
		[e setScissorRects:(const MTLScissorRect *)(uintptr_t)scissor_rects count:(NSUInteger)count];
}

void CTIL_N(host_mtl_4_render_command_encoder_set_cull_mode)(uint64_t enc, uint64_t cull_mode)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e)
		[e setCullMode:(MTLCullMode)cull_mode];
}

void CTIL_N(host_mtl_4_render_command_encoder_set_front_facing_winding)(uint64_t enc, uint64_t front_facing_winding)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e)
		[e setFrontFacingWinding:(MTLWinding)front_facing_winding];
}

void CTIL_N(host_mtl_4_render_command_encoder_set_triangle_fill_mode)(uint64_t enc, uint64_t fill_mode)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e)
		[e setTriangleFillMode:(MTLTriangleFillMode)fill_mode];
}

void CTIL_N(host_mtl_4_render_command_encoder_set_depth_clip_mode)(uint64_t enc, uint64_t depth_clip_mode)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e)
		[e setDepthClipMode:(MTLDepthClipMode)depth_clip_mode];
}

void CTIL_N(host_mtl_4_render_command_encoder_set_depth_bias_slope_scale_clamp)(uint64_t enc, float depth_bias,
	float slope_scale, float clamp)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e)
		[e setDepthBias:depth_bias slopeScale:slope_scale clamp:clamp];
}

void CTIL_N(host_mtl_4_render_command_encoder_set_depth_test_min_bound_max_bound)(uint64_t enc, float min_bound,
	float max_bound)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e)
		[e setDepthTestMinBound:min_bound maxBound:max_bound];
}

void CTIL_N(host_mtl_4_render_command_encoder_set_blend_color_red_green_blue_alpha)(uint64_t enc, float red, float green,
	float blue, float alpha)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e)
		[e setBlendColorRed:red green:green blue:blue alpha:alpha];
}

void CTIL_N(host_mtl_4_render_command_encoder_set_stencil_reference_value)(uint64_t enc, uint32_t reference_value)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e)
		[e setStencilReferenceValue:reference_value];
}

void CTIL_N(host_mtl_4_render_command_encoder_set_stencil_front_reference_value_back_reference_value)(uint64_t enc,
	uint32_t front_reference_value, uint32_t back_reference_value)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e)
		[e setStencilFrontReferenceValue:front_reference_value backReferenceValue:back_reference_value];
}

void CTIL_N(host_mtl_4_render_command_encoder_set_render_pipeline_state)(uint64_t enc, uint64_t pipeline_state)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	id<MTLRenderPipelineState> pso = (id<MTLRenderPipelineState>)(uintptr_t)pipeline_state;
	if (e && pso)
		[e setRenderPipelineState:pso];
}

void CTIL_N(host_mtl_4_render_command_encoder_set_depth_stencil_state)(uint64_t enc, uint64_t depth_stencil_state)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	id<MTLDepthStencilState> ds = (id<MTLDepthStencilState>)(uintptr_t)depth_stencil_state;
	if (e && ds)
		[e setDepthStencilState:ds];
}

void CTIL_N(host_mtl_4_render_command_encoder_set_argument_table_at_stages)(uint64_t enc, uint64_t argument_table,
	uint64_t stages)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	id<MTL4ArgumentTable> tbl = (id<MTL4ArgumentTable>)(uintptr_t)argument_table;
	if (e)
		[e setArgumentTable:tbl atStages:(MTLRenderStages)stages];
}

void CTIL_N(host_mtl_4_render_command_encoder_draw_primitives_vertex_start_vertex_count_instance_count_base_instance)(
	uint64_t enc, uint64_t primitive_type, uint64_t vertex_start, uint64_t vertex_count, uint64_t instance_count,
	uint64_t base_instance)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e)
		[e drawPrimitives:(MTLPrimitiveType)primitive_type
			  vertexStart:(NSUInteger)vertex_start
			  vertexCount:(NSUInteger)vertex_count
			instanceCount:(NSUInteger)instance_count
			 baseInstance:(NSUInteger)base_instance];
}

void CTIL_N(host_mtl_4_render_command_encoder_draw_indexed_primitives_index_count_index_type_index_buffer_index_buffer_length_instance_count_base_vertex_base_instance)(
	uint64_t enc, uint64_t primitive_type, uint64_t index_count, uint64_t index_type, uint64_t index_buffer,
	uint64_t index_buffer_length, uint64_t instance_count, int64_t base_vertex, uint64_t base_instance)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e)
		[e drawIndexedPrimitives:(MTLPrimitiveType)primitive_type
				  indexCount:(NSUInteger)index_count
				   indexType:(MTLIndexType)index_type
				 indexBuffer:(MTLGPUAddress)index_buffer
			   indexBufferLength:(NSUInteger)index_buffer_length
			       instanceCount:(NSUInteger)instance_count
				  baseVertex:(NSInteger)base_vertex
				baseInstance:(NSUInteger)base_instance];
}

void CTIL_N(host_mtl_4_render_command_encoder_draw_primitives_indirect)(
	uint64_t enc, uint64_t primitive_type, uint64_t indirect_buffer_addr)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e && indirect_buffer_addr)
		[e drawPrimitives:(MTLPrimitiveType)primitive_type
		   indirectBuffer:(MTLGPUAddress)indirect_buffer_addr];
}

void CTIL_N(host_mtl_4_render_command_encoder_draw_indexed_primitives_indirect)(
	uint64_t enc, uint64_t primitive_type, uint64_t index_type, uint64_t index_buffer,
	uint64_t index_buffer_length, uint64_t indirect_buffer_addr)
{
	id<MTL4RenderCommandEncoder> e = (id<MTL4RenderCommandEncoder>)(uintptr_t)enc;
	if (e && indirect_buffer_addr)
		[e drawIndexedPrimitives:(MTLPrimitiveType)primitive_type
				   indexType:(MTLIndexType)index_type
				 indexBuffer:(MTLGPUAddress)index_buffer
			   indexBufferLength:(NSUInteger)index_buffer_length
			      indirectBuffer:(MTLGPUAddress)indirect_buffer_addr];
}

/* ---- MTL4CommandBuffer / MTL4CommandEncoder ------------------------------------------------------ */

uint64_t CTIL_N(host_mtl_4_command_buffer_render_command_encoder_with_descriptor)(uint64_t command_buffer,
	uint64_t descriptor)
{
	id<MTL4CommandBuffer> cb = (id<MTL4CommandBuffer>)(uintptr_t)command_buffer;
	const MtlRenderPassDesc *d = (const MtlRenderPassDesc *)(uintptr_t)descriptor;
	if (!cb || !d)
		return 0;
	NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
	MTL4RenderPassDescriptor *rp = [[MTL4RenderPassDescriptor alloc] init];
	rp.renderTargetWidth = d->renderTargetWidth;
	rp.renderTargetHeight = d->renderTargetHeight;
	rp.renderTargetArrayLength = d->renderTargetArrayLength ? d->renderTargetArrayLength : 1;
	rp.defaultRasterSampleCount = d->defaultRasterSampleCount ? d->defaultRasterSampleCount : 1;
	const MtlRenderPassColorDesc *colors = (const MtlRenderPassColorDesc *)(uintptr_t)d->colorAttachments;
	uint32_t i;
	for (i = 0; colors && i < d->colorAttachmentCount && i < 8; i++) {
		MTLRenderPassColorAttachmentDescriptor *ca = rp.colorAttachments[i];
		ca.texture = (id<MTLTexture>)(uintptr_t)colors[i].texture;
		ca.level = colors[i].level;
		ca.slice = colors[i].slice;
		ca.loadAction = colors[i].loadAction;
		ca.storeAction = colors[i].storeAction;
		ca.clearColor = colors[i].clearColor;
	}
	if (d->depthAttachment) {
		const MtlRenderPassDepthDesc *dd = (const MtlRenderPassDepthDesc *)(uintptr_t)d->depthAttachment;
		rp.depthAttachment.texture = (id<MTLTexture>)(uintptr_t)dd->texture;
		rp.depthAttachment.level = dd->level;
		rp.depthAttachment.slice = dd->slice;
		rp.depthAttachment.loadAction = dd->loadAction;
		rp.depthAttachment.storeAction = dd->storeAction;
		rp.depthAttachment.clearDepth = dd->clearDepth;
	}
	if (d->stencilAttachment) {
		const MtlRenderPassStencilDesc *sd = (const MtlRenderPassStencilDesc *)(uintptr_t)d->stencilAttachment;
		rp.stencilAttachment.texture = (id<MTLTexture>)(uintptr_t)sd->texture;
		rp.stencilAttachment.level = sd->level;
		rp.stencilAttachment.slice = sd->slice;
		rp.stencilAttachment.loadAction = sd->loadAction;
		rp.stencilAttachment.storeAction = sd->storeAction;
		rp.stencilAttachment.clearStencil = sd->clearStencil;
	}
	id<MTL4RenderCommandEncoder> enc = [[cb renderCommandEncoderWithDescriptor:rp] retain];
	[rp release];
	[pool drain];
	return (uint64_t)(uintptr_t)enc;
}

void CTIL_N(host_mtl_4_command_buffer_use_residency_set)(uint64_t command_buffer, uint64_t residency_set)
{
	id<MTL4CommandBuffer> cb = (id<MTL4CommandBuffer>)(uintptr_t)command_buffer;
	id<MTLResidencySet> rset = (id<MTLResidencySet>)(uintptr_t)residency_set;
	if (cb && rset)
		[cb useResidencySet:rset];
}

void CTIL_N(host_mtl_4_command_encoder_end_encoding)(uint64_t enc)
{
	id<MTL4CommandEncoder> e = (id<MTL4CommandEncoder>)(uintptr_t)enc;
	if (e) {
		[e endEncoding];
		[e release];
	}
}

/* ---- MTL4ArgumentTable --------------------------------------------------------------------------- */

void CTIL_N(host_mtl_4_argument_table_set_address_at_index)(uint64_t table, uint64_t gpu_address,
	uint64_t binding_index)
{
	id<MTL4ArgumentTable> tbl = (id<MTL4ArgumentTable>)(uintptr_t)table;
	if (tbl)
		[tbl setAddress:(MTLGPUAddress)gpu_address atIndex:(NSUInteger)binding_index];
}

void CTIL_N(host_mtl_4_argument_table_set_address_attribute_stride_at_index)(uint64_t table, uint64_t gpu_address,
	uint64_t stride, uint64_t binding_index)
{
	id<MTL4ArgumentTable> tbl = (id<MTL4ArgumentTable>)(uintptr_t)table;
	if (tbl)
		[tbl setAddress:(MTLGPUAddress)gpu_address
		attributeStride:(NSUInteger)stride
			atIndex:(NSUInteger)binding_index];
}

/* An MTL4 argument table binds a resource id, which an object yields ([MTLSDK]). */
uint64_t CTIL_N(host_mtl_resource_gpu_id)(uint64_t object)
{
	if (!object)
		return 0;
	id r = (id)(uintptr_t)object;
	MTLResourceID rid = [r gpuResourceID];
	uint64_t v = 0;
	memcpy(&v, &rid, sizeof rid);
	return v;
}

void CTIL_N(host_mtl_4_argument_table_set_texture_at_index)(uint64_t table, uint64_t resource_id,
	uint64_t binding_index)
{
	id<MTL4ArgumentTable> tbl = (id<MTL4ArgumentTable>)(uintptr_t)table;
	if (tbl) {
		MTLResourceID rid;
		memcpy(&rid, &resource_id, sizeof rid);
		[tbl setTexture:rid atIndex:(NSUInteger)binding_index];
	}
}

void CTIL_N(host_mtl_4_argument_table_set_sampler_state_at_index)(uint64_t table, uint64_t resource_id,
	uint64_t binding_index)
{
	id<MTL4ArgumentTable> tbl = (id<MTL4ArgumentTable>)(uintptr_t)table;
	if (tbl) {
		MTLResourceID rid;
		memcpy(&rid, &resource_id, sizeof rid);
		[tbl setSamplerState:rid atIndex:(NSUInteger)binding_index];
	}
}

/* ---- MTLResidencySet ----------------------------------------------------------------------------- */

void CTIL_N(host_mtl_residency_set_add_allocation)(uint64_t residency_set, uint64_t allocation)
{
	id<MTLResidencySet> rset = (id<MTLResidencySet>)(uintptr_t)residency_set;
	id<MTLAllocation> alloc = (id<MTLAllocation>)(uintptr_t)allocation;
	if (rset && alloc)
		[rset addAllocation:alloc];
}

void CTIL_N(host_mtl_residency_set_commit)(uint64_t residency_set)
{
	id<MTLResidencySet> rset = (id<MTLResidencySet>)(uintptr_t)residency_set;
	if (rset)
		[rset commit];
}

/* ---- MTLDevice object creation ------------------------------------------------------------------- */

static uint64_t mtl_fnv1a(uint64_t h, const void *data, size_t n)
{
	const uint8_t *p = (const uint8_t *)data;
	size_t i;
	for (i = 0u; i < n; i++) {
		h ^= (uint64_t)p[i];
		h *= 1099511628211ull;
	}
	return h;
}

static uint64_t mtl_render_pso_key(const MtlRenderPipelineDesc *d)
{
	uint64_t h = 0xCBF29CE484222325ull;
	h = mtl_fnv1a(h, &d->vertexFunction, sizeof d->vertexFunction);
	h = mtl_fnv1a(h, &d->fragmentFunction, sizeof d->fragmentFunction);
	h = mtl_fnv1a(h, &d->vertexLayoutCount, sizeof d->vertexLayoutCount);
	if (d->vertexLayoutCount > 0u && d->vertexLayouts)
		h = mtl_fnv1a(h, (const void *)(uintptr_t)d->vertexLayouts,
			(size_t)d->vertexLayoutCount * sizeof(MtlVertexLayoutDesc));
	h = mtl_fnv1a(h, &d->vertexAttrCount, sizeof d->vertexAttrCount);
	if (d->vertexAttrCount > 0u && d->vertexAttrs)
		h = mtl_fnv1a(h, (const void *)(uintptr_t)d->vertexAttrs,
			(size_t)d->vertexAttrCount * sizeof(MtlVertexAttrDesc));
	h = mtl_fnv1a(h, &d->inputPrimitiveTopology, sizeof d->inputPrimitiveTopology);
	h = mtl_fnv1a(h, &d->rasterSampleCount, sizeof d->rasterSampleCount);
	h = mtl_fnv1a(h, &d->alphaToCoverageEnabled, sizeof d->alphaToCoverageEnabled);
	h = mtl_fnv1a(h, &d->alphaToOneEnabled, sizeof d->alphaToOneEnabled);
	h = mtl_fnv1a(h, &d->rasterizationEnabled, sizeof d->rasterizationEnabled);
	h = mtl_fnv1a(h, &d->colorAttachmentCount, sizeof d->colorAttachmentCount);
	if (d->colorAttachmentCount > 0u && d->colorAttachments) {
		uint32_t n = d->colorAttachmentCount < 8u ? d->colorAttachmentCount : 8u;
		h = mtl_fnv1a(h, (const void *)(uintptr_t)d->colorAttachments,
			(size_t)n * sizeof(MtlColorAttachmentPipelineDesc));
	}
	h = mtl_fnv1a(h, &d->depthAttachmentPixelFormat, sizeof d->depthAttachmentPixelFormat);
	h = mtl_fnv1a(h, &d->stencilAttachmentPixelFormat, sizeof d->stencilAttachmentPixelFormat);
	return h ? h : 1ull;
}

struct mtl_render_pso_job {
	id<MTLDevice> dev;
	MTLRenderPipelineDescriptor *rp;
	id<MTLBinaryArchive> archive;
};

static int mtl_render_pso_compile_fn(void *arg, uint64_t *out_handle)
{
	struct mtl_render_pso_job *j = (struct mtl_render_pso_job *)arg;
	NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
	NSError *err = nil;
	if (j->archive) {
		NSError *arch_err = nil;
		[j->archive addRenderPipelineFunctionsWithDescriptor:j->rp error:&arch_err];
	}
	id<MTLRenderPipelineState> pso = [j->dev newRenderPipelineStateWithDescriptor:j->rp error:&err];
	if (!pso && err)
		fprintf(stderr, CTIL_NAME ": newRenderPipelineStateWithDescriptor failed: %s (%s) %s\n",
			[[err localizedDescription] UTF8String],
			[[err localizedFailureReason] UTF8String] ?: "",
			[[[err userInfo] description] UTF8String]);
	if (out_handle)
		*out_handle = (uint64_t)(uintptr_t)pso;
	[pool drain];
	return pso ? 0 : -1;
}

static void mtl_render_pso_cleanup(void *arg)
{
	struct mtl_render_pso_job *j = (struct mtl_render_pso_job *)arg;
	if (!j)
		return;
	[j->rp release];
	[j->archive release];
	[j->dev release];
	free(j);
}

static void mtl_render_pso_drop_handle(void *ctx, uint64_t handle)
{
	(void)ctx;
	if (handle)
		[(id<MTLRenderPipelineState>)(uintptr_t)handle release];
}

uint64_t CTIL_N(host_mtl_device_new_render_pipeline_state_with_descriptor_error)(uint64_t device, uint64_t descriptor,
	uint64_t error_out)
{
	id<MTLDevice> dev = (id<MTLDevice>)(uintptr_t)device;
	const MtlRenderPipelineDesc *d = (const MtlRenderPipelineDesc *)(uintptr_t)descriptor;
	if (!dev || !d)
		return 0;
	if (!error_out && dev == CTIL_N(mtl_active_device) && async_pso_can_offload(CTIL_N(mtl_pso_q))) {
		uint64_t key = mtl_render_pso_key(d);
		uint64_t handle = 0u;
		int err_code = 0;
		int st = async_pso_poll_key(CTIL_N(mtl_pso_q), key, &handle, &err_code);
		if (st == ASYNC_PSO_READY)
			return err_code == 0 ? handle : 0u;
		if (st == ASYNC_PSO_PENDING)
			return 0u;
	}
	NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
	MTLRenderPipelineDescriptor *rp = [[MTLRenderPipelineDescriptor alloc] init];
	rp.vertexFunction = (id<MTLFunction>)(uintptr_t)d->vertexFunction;
	rp.fragmentFunction = (id<MTLFunction>)(uintptr_t)d->fragmentFunction;
	if (d->vertexLayoutCount > 0 || d->vertexAttrCount > 0) {
		MTLVertexDescriptor *vd = [[MTLVertexDescriptor alloc] init];
		const MtlVertexLayoutDesc *lays = (const MtlVertexLayoutDesc *)(uintptr_t)d->vertexLayouts;
		const MtlVertexAttrDesc *attrs = (const MtlVertexAttrDesc *)(uintptr_t)d->vertexAttrs;
		uint32_t i;
		for (i = 0; lays && i < d->vertexLayoutCount; i++) {
			uint32_t b = lays[i].binding;
			if (b < 31) {
				vd.layouts[b].stride = lays[i].stride;
				vd.layouts[b].stepFunction = lays[i].stepFunction;
				vd.layouts[b].stepRate = lays[i].stepRate;
			}
		}
		for (i = 0; attrs && i < d->vertexAttrCount; i++) {
			uint32_t loc = attrs[i].location;
			if (loc < 31) {
				vd.attributes[loc].format = (MTLVertexFormat)attrs[i].format;
				vd.attributes[loc].offset = attrs[i].offset;
				vd.attributes[loc].bufferIndex = attrs[i].bufferIndex;
			}
		}
		rp.vertexDescriptor = vd;
		[vd release];
	}
	rp.inputPrimitiveTopology = d->inputPrimitiveTopology;
	rp.rasterSampleCount = d->rasterSampleCount ? d->rasterSampleCount : 1;
	rp.alphaToCoverageEnabled = d->alphaToCoverageEnabled != 0;
	rp.alphaToOneEnabled = d->alphaToOneEnabled != 0;
	rp.rasterizationEnabled = d->rasterizationEnabled != 0;
	const MtlColorAttachmentPipelineDesc *atts =
		(const MtlColorAttachmentPipelineDesc *)(uintptr_t)d->colorAttachments;
	uint32_t i;
	for (i = 0; atts && i < d->colorAttachmentCount && i < 8; i++) {
		MTLRenderPipelineColorAttachmentDescriptor *ca = rp.colorAttachments[i];
		ca.pixelFormat = atts[i].pixelFormat;
		ca.blendingEnabled = atts[i].blendingEnabled != 0;
		ca.sourceRGBBlendFactor = atts[i].sourceRGBBlendFactor;
		ca.destinationRGBBlendFactor = atts[i].destinationRGBBlendFactor;
		ca.rgbBlendOperation = atts[i].rgbBlendOperation;
		ca.sourceAlphaBlendFactor = atts[i].sourceAlphaBlendFactor;
		ca.destinationAlphaBlendFactor = atts[i].destinationAlphaBlendFactor;
		ca.alphaBlendOperation = atts[i].alphaBlendOperation;
		ca.writeMask = atts[i].writeEnabled ? atts[i].writeMask : MTLColorWriteMaskNone;
	}
	rp.depthAttachmentPixelFormat = d->depthAttachmentPixelFormat;
	rp.stencilAttachmentPixelFormat = d->stencilAttachmentPixelFormat;
	if (CTIL_N(mtl_active_archive))
		rp.binaryArchives = @[ CTIL_N(mtl_active_archive) ];
	if (!error_out && dev == CTIL_N(mtl_active_device) && async_pso_can_offload(CTIL_N(mtl_pso_q))) {
		struct mtl_render_pso_job *job = (struct mtl_render_pso_job *)calloc(1, sizeof *job);
		if (job) {
			uint64_t key = mtl_render_pso_key(d);
			uint64_t handle = 0u;
			int err_code = 0;
			int st;
			job->dev = [dev retain];
			job->rp = rp; /* ownership transferred to job */
			job->archive = CTIL_N(mtl_active_archive) ? [CTIL_N(mtl_active_archive) retain] : nil;
			st = async_pso_submit_keyed(CTIL_N(mtl_pso_q), key,
				mtl_render_pso_compile_fn, mtl_render_pso_cleanup,
				mtl_render_pso_drop_handle, NULL, job, &handle, &err_code);
			[pool drain];
			return (st == ASYNC_PSO_READY && err_code == 0) ? handle : 0u;
		}
	}
	if (CTIL_N(mtl_active_archive)) {
		NSError *arch_err = nil;
		[CTIL_N(mtl_active_archive) addRenderPipelineFunctionsWithDescriptor:rp error:&arch_err];
	}
	NSError *err = nil;
	id<MTLRenderPipelineState> pso = [dev newRenderPipelineStateWithDescriptor:rp error:&err];
	if (!pso && err)
		fprintf(stderr, CTIL_NAME ": newRenderPipelineStateWithDescriptor failed: %s (%s) %s\n",
			[[err localizedDescription] UTF8String],
			[[err localizedFailureReason] UTF8String] ?: "",
			[[[err userInfo] description] UTF8String]);
	if (error_out) {
		uint64_t *out = (uint64_t *)(uintptr_t)error_out;
		*out = err ? (uint64_t)(uintptr_t)[err retain] : 0;
	}
	[rp release];
	[pool drain];
	return (uint64_t)(uintptr_t)pso;
}

uint64_t CTIL_N(host_mtl_device_new_depth_stencil_state_with_descriptor)(uint64_t device, uint64_t descriptor)
{
	id<MTLDevice> dev = (id<MTLDevice>)(uintptr_t)device;
	const MtlDepthStencilDesc *d = (const MtlDepthStencilDesc *)(uintptr_t)descriptor;
	if (!dev || !d)
		return 0;
	NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
	MTLDepthStencilDescriptor *ds = [[MTLDepthStencilDescriptor alloc] init];
	ds.depthCompareFunction = d->depthTestEnabled ? d->depthCompareFunction : MTLCompareFunctionAlways;
	ds.depthWriteEnabled = d->depthWriteEnabled != 0;
	if (d->stencilTestEnabled) {
		MTLStencilDescriptor *front = [[MTLStencilDescriptor alloc] init];
		front.stencilCompareFunction = d->frontFaceStencil.stencilCompareFunction;
		front.stencilFailureOperation = d->frontFaceStencil.stencilFailureOperation;
		front.depthFailureOperation = d->frontFaceStencil.depthFailureOperation;
		front.depthStencilPassOperation = d->frontFaceStencil.depthStencilPassOperation;
		front.readMask = d->frontFaceStencil.readMask;
		front.writeMask = d->frontFaceStencil.writeMask;
		ds.frontFaceStencil = front;
		[front release];

		MTLStencilDescriptor *back = [[MTLStencilDescriptor alloc] init];
		back.stencilCompareFunction = d->backFaceStencil.stencilCompareFunction;
		back.stencilFailureOperation = d->backFaceStencil.stencilFailureOperation;
		back.depthFailureOperation = d->backFaceStencil.depthFailureOperation;
		back.depthStencilPassOperation = d->backFaceStencil.depthStencilPassOperation;
		back.readMask = d->backFaceStencil.readMask;
		back.writeMask = d->backFaceStencil.writeMask;
		ds.backFaceStencil = back;
		[back release];
	}
	id<MTLDepthStencilState> state = [dev newDepthStencilStateWithDescriptor:ds];
	[ds release];
	[pool drain];
	return (uint64_t)(uintptr_t)state;
}

uint64_t CTIL_N(host_mtl_device_new_sampler_state_with_descriptor)(uint64_t device, uint64_t descriptor)
{
	id<MTLDevice> dev = (id<MTLDevice>)(uintptr_t)device;
	const MtlSamplerDesc *d = (const MtlSamplerDesc *)(uintptr_t)descriptor;
	if (!dev || !d)
		return 0;
	NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
	MTLSamplerDescriptor *sd = [[MTLSamplerDescriptor alloc] init];
	sd.minFilter = d->minFilter;
	sd.magFilter = d->magFilter;
	sd.mipFilter = d->mipFilter;
	sd.maxAnisotropy = d->maxAnisotropy ? d->maxAnisotropy : 1;
	sd.sAddressMode = d->sAddressMode;
	sd.tAddressMode = d->tAddressMode;
	sd.rAddressMode = d->rAddressMode;
	sd.borderColor = d->borderColor;
	sd.normalizedCoordinates = d->normalizedCoordinates != 0;
	sd.lodMinClamp = d->lodMinClamp;
	sd.lodMaxClamp = d->lodMaxClamp;
	if (@available(macOS 26.0, iOS 26.0, *))
		sd.lodBias = d->lodBias;
	sd.compareFunction = d->compareEnabled ? d->compareFunction : MTLCompareFunctionNever;
	sd.supportArgumentBuffers = d->supportArgumentBuffers != 0;
	id<MTLSamplerState> samp = [dev newSamplerStateWithDescriptor:sd];
	[sd release];
	[pool drain];
	return (uint64_t)(uintptr_t)samp;
}

uint64_t CTIL_N(host_mtl_device_new_texture_with_descriptor)(uint64_t device, uint64_t descriptor)
{
	id<MTLDevice> dev = (id<MTLDevice>)(uintptr_t)device;
	const MtlTextureViewDesc *d = (const MtlTextureViewDesc *)(uintptr_t)descriptor;
	if (!dev || !d)
		return 0;
	NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
	id<MTLTexture> tex = nil;
	if (d->texture != 0) {
		id<MTLTexture> base = (id<MTLTexture>)(uintptr_t)d->texture;
		NSUInteger levels = d->levelCount ? d->levelCount : 1;
		NSUInteger layers = d->layerCount ? d->layerCount : 1;
		tex = [base newTextureViewWithPixelFormat:d->pixelFormat
					      textureType:d->textureType
						   levels:NSMakeRange(d->baseMipLevel, levels)
						   slices:NSMakeRange(d->baseArrayLayer, layers)
						  swizzle:d->swizzle];
	} else {
		MTLTextureDescriptor *td = [[MTLTextureDescriptor alloc] init];
		td.pixelFormat = d->pixelFormat;
		td.textureType = d->textureType;
		td.width = 1;
		td.height = 1;
		td.depth = 1;
		td.mipmapLevelCount = d->levelCount ? d->levelCount : 1;
		td.arrayLength = d->layerCount ? d->layerCount : 1;
		td.storageMode = d->storageMode;
		td.usage = (d->storageMode == MTLStorageModeMemoryless)
				   ? MTLTextureUsageRenderTarget
				   : (MTLTextureUsageShaderRead | MTLTextureUsageRenderTarget);
		tex = [dev newTextureWithDescriptor:td];
		[td release];
	}
	[pool drain];
	return (uint64_t)(uintptr_t)tex;
}

uint64_t CTIL_N(host_mtl_device_new_argument_table_with_descriptor_error)(uint64_t device, uint64_t descriptor,
	uint64_t error_out)
{
	id<MTLDevice> dev = (id<MTLDevice>)(uintptr_t)device;
	if (!dev)
		return 0;
	NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
	MTL4ArgumentTableDescriptor *desc = nil;
	BOOL owned = NO;
	if (descriptor != 0) {
		desc = (MTL4ArgumentTableDescriptor *)(uintptr_t)descriptor;
	} else {
		desc = [[MTL4ArgumentTableDescriptor alloc] init];
		desc.maxBufferBindCount = 31;
		desc.maxTextureBindCount = 32;
		desc.maxSamplerStateBindCount = 16;
		desc.initializeBindings = YES;
		desc.supportAttributeStrides = YES;
		owned = YES;
	}
	NSError *err = nil;
	id<MTL4ArgumentTable> tbl = [dev newArgumentTableWithDescriptor:desc error:&err];
	if (!tbl && err)
		fprintf(stderr, CTIL_NAME ": newArgumentTableWithDescriptor failed: %s\n",
			[[err localizedDescription] UTF8String]);
	if (error_out) {
		uint64_t *out = (uint64_t *)(uintptr_t)error_out;
		*out = err ? (uint64_t)(uintptr_t)[err retain] : 0;
	}
	if (owned)
		[desc release];
	[pool drain];
	return (uint64_t)(uintptr_t)tbl;
}

uint64_t CTIL_N(host_mtl_device_new_library_with_data_error)(uint64_t device, uint64_t descriptor, uint64_t error_out)
{
	id<MTLDevice> dev = (id<MTLDevice>)(uintptr_t)device;
	const MtlLibraryDataDesc *d = (const MtlLibraryDataDesc *)(uintptr_t)descriptor;
	if (!dev || !d || !d->data || d->size == 0)
		return 0;
	NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
	dispatch_data_t dd = dispatch_data_create((const void *)(uintptr_t)d->data, (size_t)d->size, NULL,
						  DISPATCH_DATA_DESTRUCTOR_DEFAULT);
	NSError *err = nil;
	id<MTLLibrary> lib = [dev newLibraryWithData:dd error:&err];
	if (!lib && err)
		fprintf(stderr, CTIL_NAME ": newLibraryWithData failed: %s\n",
			[[err localizedDescription] UTF8String]);
	if (error_out) {
		uint64_t *out = (uint64_t *)(uintptr_t)error_out;
		*out = err ? (uint64_t)(uintptr_t)[err retain] : 0;
	}
	dispatch_release(dd);
	[pool drain];
	return (uint64_t)(uintptr_t)lib;
}
