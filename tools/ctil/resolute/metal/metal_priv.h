/* metal_priv.h - internal Objective-C MRC definitions shared by metal.m and present.m.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Mirrors the flat LP64 :desc bridge structs in src/isa/mtl/layout.lisp
 * [MTLSDK] and exposes device, binary archive, and validation helpers
 * between metal.m and present.m.
 */
#ifndef CTIL_METAL_PRIV_H
#define CTIL_METAL_PRIV_H

#import <Foundation/Foundation.h>
#import <Metal/Metal.h>
/* the Metal 4 compiler and its pipeline descriptors: a compute pipeline is made through them */
#import <Metal/MTL4Compiler.h>
#import <Metal/MTL4ComputePipeline.h>
#import <Metal/MTL4LibraryFunctionDescriptor.h>
#import <QuartzCore/QuartzCore.h>
#include <dispatch/dispatch.h>
#include <stddef.h>

#include "metal.h"

/* Flat LP64 bridge structs matching src/isa/mtl/layout.lisp */
typedef struct MtlRenderPassColorDesc {
	uint64_t texture;
	uint32_t level;
	uint32_t slice;
	MTLLoadAction loadAction;
	MTLStoreAction storeAction;
	MTLStorageMode storageMode;
	uint8_t readInPlace;
	MTLClearColor clearColor;
} MtlRenderPassColorDesc;

typedef struct MtlRenderPassDepthDesc {
	uint64_t texture;
	uint32_t level;
	uint32_t slice;
	MTLLoadAction loadAction;
	MTLStoreAction storeAction;
	MTLStorageMode storageMode;
	double clearDepth;
} MtlRenderPassDepthDesc;

typedef struct MtlRenderPassStencilDesc {
	uint64_t texture;
	uint32_t level;
	uint32_t slice;
	MTLLoadAction loadAction;
	MTLStoreAction storeAction;
	MTLStorageMode storageMode;
	uint32_t clearStencil;
} MtlRenderPassStencilDesc;

typedef struct MtlRenderPassDesc {
	NSUInteger renderTargetWidth;
	NSUInteger renderTargetHeight;
	NSUInteger renderTargetArrayLength;
	NSUInteger defaultRasterSampleCount;
	uint32_t colorAttachmentCount;
	uint64_t colorAttachments;
	uint64_t depthAttachment;
	uint64_t stencilAttachment;
} MtlRenderPassDesc;

typedef struct MtlVertexLayoutDesc {
	uint32_t binding;
	NSUInteger stride;
	MTLVertexStepFunction stepFunction;
	NSUInteger stepRate;
} MtlVertexLayoutDesc;

typedef struct MtlVertexAttrDesc {
	uint32_t location;
	NSUInteger bufferIndex;
	uint32_t format;
	NSUInteger offset;
} MtlVertexAttrDesc;

typedef struct MtlColorAttachmentPipelineDesc {
	MTLPixelFormat pixelFormat;
	uint8_t blendingEnabled;
	MTLBlendFactor sourceRGBBlendFactor;
	MTLBlendFactor destinationRGBBlendFactor;
	MTLBlendOperation rgbBlendOperation;
	MTLBlendFactor sourceAlphaBlendFactor;
	MTLBlendFactor destinationAlphaBlendFactor;
	MTLBlendOperation alphaBlendOperation;
	MTLColorWriteMask writeMask;
	uint8_t writeEnabled;
	uint8_t programmableBlending;
} MtlColorAttachmentPipelineDesc;

typedef struct MtlRenderPipelineDesc {
	uint64_t vertexFunction;
	uint64_t fragmentFunction;
	uint32_t vertexLayoutCount;
	uint64_t vertexLayouts;
	uint32_t vertexAttrCount;
	uint64_t vertexAttrs;
	MTLPrimitiveTopologyClass inputPrimitiveTopology;
	NSUInteger rasterSampleCount;
	uint8_t alphaToCoverageEnabled;
	uint8_t alphaToOneEnabled;
	uint8_t rasterizationEnabled;
	uint32_t colorAttachmentCount;
	uint64_t colorAttachments;
	MTLPixelFormat depthAttachmentPixelFormat;
	MTLPixelFormat stencilAttachmentPixelFormat;
} MtlRenderPipelineDesc;

typedef struct MtlStencilDesc {
	MTLCompareFunction stencilCompareFunction;
	MTLStencilOperation stencilFailureOperation;
	MTLStencilOperation depthFailureOperation;
	MTLStencilOperation depthStencilPassOperation;
	uint32_t readMask;
	uint32_t writeMask;
} MtlStencilDesc;

typedef struct MtlDepthStencilDesc {
	uint8_t depthTestEnabled;
	uint8_t depthWriteEnabled;
	MTLCompareFunction depthCompareFunction;
	uint8_t stencilTestEnabled;
	MtlStencilDesc frontFaceStencil;
	MtlStencilDesc backFaceStencil;
} MtlDepthStencilDesc;

typedef struct MtlSamplerDesc {
	MTLSamplerMinMagFilter minFilter;
	MTLSamplerMinMagFilter magFilter;
	MTLSamplerMipFilter mipFilter;
	NSUInteger maxAnisotropy;
	MTLSamplerAddressMode sAddressMode;
	MTLSamplerAddressMode tAddressMode;
	MTLSamplerAddressMode rAddressMode;
	MTLSamplerBorderColor borderColor;
	uint8_t normalizedCoordinates;
	float lodMinClamp;
	float lodMaxClamp;
	float lodBias;
	MTLCompareFunction compareFunction;
	uint8_t compareEnabled;
	uint8_t supportArgumentBuffers;
} MtlSamplerDesc;

typedef struct MtlTextureViewDesc {
	uint64_t texture;
	MTLPixelFormat pixelFormat;
	MTLTextureType textureType;
	uint32_t baseMipLevel;
	uint32_t levelCount;
	uint32_t baseArrayLayer;
	uint32_t layerCount;
	MTLTextureSwizzleChannels swizzle;
	MTLStorageMode storageMode;
} MtlTextureViewDesc;

typedef struct MtlLibraryDataDesc {
	uint64_t data;
	uint64_t size;
} MtlLibraryDataDesc;

#include "../common/async_pso.h"

/* Shared device, archive, async PSO pool, and validation state (metal.m) */
extern id<MTLBinaryArchive> CTIL_N(mtl_active_archive);
extern id<MTLDevice> CTIL_N(mtl_active_device);
extern struct async_pso *CTIL_N(mtl_pso_q);
extern int CTIL_N(mtl_validation_active);

id<MTLDevice> CTIL_N(mtl_select_device)(void);
id<MTLBinaryArchive> CTIL_N(mtl_open_binary_archive)(id<MTLDevice> dev, char *out_path, size_t path_cap);
void CTIL_N(mtl_save_binary_archive)(id<MTLBinaryArchive> archive, const char *path);
void CTIL_N(mtl_log_validation_status)(id<MTLDevice> dev);

#endif
