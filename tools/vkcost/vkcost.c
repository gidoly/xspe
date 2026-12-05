/* SPDX-License-Identifier: GPL-3.0-or-later
 * vkcost.c - the GPU and CPU price of Vulkan commands on one device, for xspe's cost models.
 *
 * Method. A case records N copies of a body between two vkCmdWriteTimestamp2 (ALL_COMMANDS)
 * in one command buffer. An empty timestamp pair recorded just before it, in the same command
 * buffer and state, is the baseline. GPU time per command = ((t3 - t2) - (t1 - t0)) / N, in ns
 * (timestampPeriod). N sweeps 1, 4, 16 ... 4096; each N runs RUNS times after one warm-up run;
 * a row gives the median, p5 and p95 over the runs. The CPU time of recording the N bodies is
 * the metric cpu_record. gpu_slope is the marginal cost from the two largest N.
 * CPU-only cases (submits, fences, semaphores) are the metric cpu.
 *
 * Build and run: README.md (CMake with -DXSPE_BUILD_VKCOST=ON, or this folder on its own).
 * Run:   vkcost --out DIR [--only SUBSTRING] [--quick] [--runs N] [--validate]
 * fit.py fits cost = A + B1*C1 + ... to the rows; summarize.py makes the tables.
 */
#ifndef _WIN32
#define _POSIX_C_SOURCE 200809L
#endif
#include <vulkan/vulkan.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef _WIN32
#include <windows.h>
#else
#include <time.h>
#endif

#define CK(x)                                                                                      \
    do {                                                                                           \
        VkResult r_ = (x);                                                                         \
        if (r_ != VK_SUCCESS) {                                                                    \
            fprintf(stderr, "%s:%d: %s -> %d\n", __FILE__, __LINE__, #x, (int)r_);                 \
            exit(1);                                                                               \
        }                                                                                          \
    } while (0)
#define COUNT(a) (sizeof(a) / sizeof((a)[0]))

/* ---- shaders (glslc -mfmt=c) ---- */
static const uint32_t spv_tri_vert[] =
#include "tri.vert.inc"
    ;
static const uint32_t spv_trivial_frag[] =
#include "trivial.frag.inc"
    ;
static const uint32_t spv_medium_frag[] =
#include "medium.frag.inc"
    ;
static const uint32_t spv_heavy_frag[] =
#include "heavy.frag.inc"
    ;
static const uint32_t spv_trivial_comp[] =
#include "trivial.comp.inc"
    ;
static const uint32_t spv_medium_comp[] =
#include "medium.comp.inc"
    ;
static const uint32_t spv_heavy_comp[] =
#include "heavy.comp.inc"
    ;

/* ---- device functions, loaded with vkGetDeviceProcAddr (no loader trampoline) ---- */
#define DEVFNS(X)                                                                                  \
    X(vkCmdPipelineBarrier2) X(vkCmdPipelineBarrier) X(vkCmdWriteTimestamp2) X(vkCmdResetQueryPool) \
    X(vkCmdSetEvent2) X(vkCmdWaitEvents2) X(vkCmdResetEvent2) X(vkCmdSetEvent) X(vkCmdWaitEvents)  \
    X(vkCmdResetEvent) X(vkCmdCopyBuffer) X(vkCmdCopyBufferToImage) X(vkCmdClearColorImage)        \
    X(vkCmdClearDepthStencilImage) X(vkCmdClearAttachments) X(vkCmdBlitImage) X(vkCmdBindPipeline) \
    X(vkCmdBindDescriptorSets) X(vkCmdPushConstants) X(vkCmdBeginRendering) X(vkCmdEndRendering)   \
    X(vkCmdBeginRenderPass) X(vkCmdEndRenderPass) X(vkCmdDraw) X(vkCmdDrawIndexed)                 \
    X(vkCmdDrawIndirect) X(vkCmdDrawIndexedIndirect) X(vkCmdDispatch) X(vkCmdDispatchIndirect)     \
    X(vkCmdBindVertexBuffers) X(vkCmdBindIndexBuffer) X(vkCmdSetViewport) X(vkCmdSetScissor)       \
    X(vkCmdSetDepthTestEnable) X(vkCmdSetDepthWriteEnable) X(vkCmdSetDepthCompareOp)               \
    X(vkCmdSetCullMode) X(vkCmdSetFrontFace) X(vkCmdSetStencilReference) X(vkCmdSetBlendConstants) \
    X(vkCmdSetDepthBias) X(vkCmdSetDepthBiasEnable) X(vkCmdFillBuffer) X(vkQueueSubmit)            \
    X(vkQueueSubmit2) X(vkBeginCommandBuffer) X(vkEndCommandBuffer) X(vkResetCommandBuffer)        \
    X(vkWaitForFences) X(vkResetFences) X(vkGetFenceStatus) X(vkWaitSemaphores)                    \
    X(vkSignalSemaphore) X(vkGetSemaphoreCounterValue) X(vkQueueWaitIdle)                          \
    X(vkGetQueryPoolResults) X(vkGetBufferDeviceAddress)
#define OPTFNS(X)                                                                                  \
    X(vkCmdSetColorBlendEnableEXT) X(vkCmdSetColorWriteMaskEXT) X(vkCmdPushDescriptorSetKHR)       \
    X(vkCmdBindDescriptorBuffersEXT) X(vkCmdSetDescriptorBufferOffsetsEXT) X(vkGetDescriptorEXT)   \
    X(vkGetDescriptorSetLayoutSizeEXT) X(vkGetDescriptorSetLayoutBindingOffsetEXT)
#define DECL(n) static PFN_##n p_##n;
DEVFNS(DECL)
OPTFNS(DECL)

/* ---- the device ---- */
static VkInstance inst;
static VkPhysicalDevice pd;
static VkDevice dev;
static VkQueue queue;
static uint32_t qfam;
static VkPhysicalDeviceProperties props;
static VkPhysicalDeviceMemoryProperties memp;
static VkCommandPool pool;
static VkCommandBuffer cb;
static VkFence fence;
static VkQueryPool qp;
static double ts_period;
static int has_eds3_blend, has_eds3_mask, has_pushdesc, has_descbuf;
static VkPhysicalDeviceDescriptorBufferPropertiesEXT dbprops = {
    VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DESCRIPTOR_BUFFER_PROPERTIES_EXT};

static int RUNS = 30;
static uint32_t NMAX = 4096;
static const char *only;
static unsigned seed; /* 0: the cases in their order; else a shuffle, so that no case always follows the same one */
static FILE *csv;

static double now_ns(void)
{
#ifdef _WIN32
    static LARGE_INTEGER f;
    if (!f.QuadPart)
        QueryPerformanceFrequency(&f);
    LARGE_INTEGER c;
    QueryPerformanceCounter(&c);
    return (double)c.QuadPart * 1e9 / (double)f.QuadPart;
#else
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return t.tv_sec * 1e9 + t.tv_nsec;
#endif
}

/* ---- resources ---- */
typedef struct {
    VkBuffer b;
    VkDeviceMemory m;
    void *map;
    VkDeviceAddress addr;
    VkDeviceSize size;
} Buf;
typedef struct {
    VkImage i;
    VkDeviceMemory m;
    VkImageView v;
    VkFormat f;
    uint32_t w, h;
    VkImageAspectFlags asp;
} Img;

static uint32_t memtype(uint32_t bits, VkMemoryPropertyFlags want)
{
    for (uint32_t i = 0; i < memp.memoryTypeCount; i++)
        if ((bits & (1u << i)) && (memp.memoryTypes[i].propertyFlags & want) == want)
            return i;
    fprintf(stderr, "no memory type %x\n", want);
    exit(1);
}

static Buf mkbuf(VkDeviceSize size, VkBufferUsageFlags usage, int host)
{
    Buf b = {0};
    b.size = size;
    VkBufferCreateInfo bi = {VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO, .size = size, .usage = usage};
    CK(vkCreateBuffer(dev, &bi, NULL, &b.b));
    VkMemoryRequirements r;
    vkGetBufferMemoryRequirements(dev, b.b, &r);
    VkMemoryAllocateFlagsInfo fi = {VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_FLAGS_INFO,
                                    .flags = VK_MEMORY_ALLOCATE_DEVICE_ADDRESS_BIT};
    VkMemoryAllocateInfo ai = {VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO,
                               .pNext = (usage & VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT) ? &fi : NULL,
                               .allocationSize = r.size,
                               .memoryTypeIndex = memtype(r.memoryTypeBits,
                                                          host ? VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
                                                                     VK_MEMORY_PROPERTY_HOST_COHERENT_BIT
                                                               : VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT)};
    CK(vkAllocateMemory(dev, &ai, NULL, &b.m));
    CK(vkBindBufferMemory(dev, b.b, b.m, 0));
    if (host)
        CK(vkMapMemory(dev, b.m, 0, VK_WHOLE_SIZE, 0, &b.map));
    if (usage & VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT) {
        VkBufferDeviceAddressInfo di = {VK_STRUCTURE_TYPE_BUFFER_DEVICE_ADDRESS_INFO, .buffer = b.b};
        b.addr = p_vkGetBufferDeviceAddress(dev, &di);
    }
    return b;
}

static Img mkimg(VkFormat f, uint32_t w, uint32_t h, VkImageUsageFlags usage, VkImageAspectFlags asp)
{
    Img im = {0};
    im.f = f;
    im.w = w;
    im.h = h;
    im.asp = asp;
    VkImageCreateInfo ii = {VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO, .imageType = VK_IMAGE_TYPE_2D, .format = f,
                            .extent = {w, h, 1}, .mipLevels = 1, .arrayLayers = 1,
                            .samples = VK_SAMPLE_COUNT_1_BIT, .tiling = VK_IMAGE_TILING_OPTIMAL,
                            .usage = usage, .initialLayout = VK_IMAGE_LAYOUT_UNDEFINED};
    CK(vkCreateImage(dev, &ii, NULL, &im.i));
    VkMemoryRequirements r;
    vkGetImageMemoryRequirements(dev, im.i, &r);
    VkMemoryAllocateInfo ai = {VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO, .allocationSize = r.size,
                               .memoryTypeIndex =
                                   memtype(r.memoryTypeBits, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT)};
    CK(vkAllocateMemory(dev, &ai, NULL, &im.m));
    CK(vkBindImageMemory(dev, im.i, im.m, 0));
    VkImageViewCreateInfo vi = {VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO, .image = im.i,
                                .viewType = VK_IMAGE_VIEW_TYPE_2D, .format = f,
                                .subresourceRange = {asp, 0, 1, 0, 1}};
    if (usage & (VK_IMAGE_USAGE_SAMPLED_BIT | VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT |
                 VK_IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT))
        CK(vkCreateImageView(dev, &vi, NULL, &im.v));
    return im;
}

#define RGBA8 VK_FORMAT_R8G8B8A8_UNORM
#define RGBA16F VK_FORMAT_R16G16B16A16_SFLOAT
#define RGBA32F VK_FORMAT_R32G32B32A32_SFLOAT
#define D32 VK_FORMAT_D32_SFLOAT
#define MiB (1024u * 1024u)

static Buf bsrc, bdst, bhost, bidx, bindirect, bubo, bcomp, bdesc;
static Img rt[4], ds, tex, big, small, bsi[3], bdi[3], dsclr;
static VkSampler samp;
static VkDescriptorSetLayout L0, LD, LP, LB;
static VkPipelineLayout PL, PLD, PLP, PLB;
static VkDescriptorPool dpool;
static VkDescriptorSet setA[4], setB[4], setD;
static VkPipeline G[3][2][2], Gdyn, GD, GP, GB, Cp[3];
static VkShaderModule vs, fs[3], csm[3];
static VkEvent ev;
static VkRenderPass rpass[3][2][2]; /* [load][store][natt 1 or 4] */
static VkFramebuffer fb[2];
static VkDeviceSize db_stride, db_bindoff;
static const char *fsname[3] = {"trivial", "medium", "heavy"};

/* ---- cases ---- */
typedef struct Case Case;
typedef void (*SetupFn)(VkCommandBuffer, const Case *);
typedef void (*BodyFn)(VkCommandBuffer, const Case *, uint32_t);
typedef void (*TeardownFn)(VkCommandBuffer, const Case *, uint32_t);
struct Case {
    char cmd[64], var[112], pipe[48];
    uint64_t size;
    SetupFn setup;
    BodyFn body;
    TeardownFn teardown;
    int k[8];
    VkPipeline pl[2];
    VkPipelineLayout lay;
    VkPipelineBindPoint bp;
    Img *img[2];
    Buf *buf[2];
    VkMemoryBarrier2 mb[2];
    VkBufferMemoryBarrier2 bb[1];
    VkImageMemoryBarrier2 ib[2];
    int nmb, nbb, nib, alt, legacy;
    const Case *sub[4];
    int nsub;
    uint32_t pc[4]; /* the grid of tri.vert: per_row, cell (float bits), z (float bits) */
    int dynstate;   /* setup sets every dynamic state of Gdyn */
    int hidden;     /* a part of a sequence, not measured alone */
    int then;       /* after the body: 0 nothing, 1 draw of then_n vertices, 2 dispatch of then_n groups */
    uint32_t then_n;
};
static Case cases[1200];
static int ncases;

static Case *add(const char *cmd, const char *var, const char *pipe, uint64_t size)
{
    if (ncases == (int)COUNT(cases)) {
        fprintf(stderr, "too many cases\n");
        exit(1);
    }
    Case *c = &cases[ncases++];
    memset(c, 0, sizeof *c);
    snprintf(c->cmd, sizeof c->cmd, "%s", cmd);
    snprintf(c->var, sizeof c->var, "%s", var);
    snprintf(c->pipe, sizeof c->pipe, "%s", pipe ? pipe : "");
    c->size = size;
    c->lay = PL;
    c->bp = VK_PIPELINE_BIND_POINT_GRAPHICS;
    return c;
}

static uint32_t fbits(float f)
{
    uint32_t u;
    memcpy(&u, &f, 4);
    return u;
}

/* the grid for V vertices: "half" covers half the 1024x1024 target, "point" fits in one pixel */
static void grid(Case *c, uint32_t verts, int point)
{
    uint32_t t = verts / 3 ? verts / 3 : 1;
    uint32_t r = (uint32_t)ceil(sqrt((double)t));
    c->pc[0] = r;
    c->pc[1] = fbits(point ? (float)(2.0 / 1024.0 / r) : (float)(2.0 / r));
    c->pc[2] = fbits(0.5f);
}

/* ---- recording helpers ---- */
static void begin_rendering(VkCommandBuffer c, int natt, VkAttachmentLoadOp load, VkAttachmentStoreOp store,
                            int depth, VkAttachmentLoadOp dload, VkAttachmentStoreOp dstore)
{
    VkRenderingAttachmentInfo ca[4], da;
    for (int i = 0; i < natt; i++)
        ca[i] = (VkRenderingAttachmentInfo){VK_STRUCTURE_TYPE_RENDERING_ATTACHMENT_INFO, .imageView = rt[i].v,
                                            .imageLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
                                            .loadOp = load, .storeOp = store,
                                            .clearValue.color = {{0.1f, 0.2f, 0.3f, 1.0f}}};
    da = (VkRenderingAttachmentInfo){VK_STRUCTURE_TYPE_RENDERING_ATTACHMENT_INFO, .imageView = ds.v,
                                     .imageLayout = VK_IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL, .loadOp = dload,
                                     .storeOp = dstore, .clearValue.depthStencil = {1.0f, 0}};
    VkRenderingInfo ri = {VK_STRUCTURE_TYPE_RENDERING_INFO, .renderArea = {{0, 0}, {1024, 1024}}, .layerCount = 1,
                          .colorAttachmentCount = (uint32_t)natt, .pColorAttachments = ca,
                          .pDepthAttachment = depth ? &da : NULL};
    p_vkCmdBeginRendering(c, &ri);
}

static void set_vp(VkCommandBuffer c)
{
    VkViewport v = {0, 0, 1024, 1024, 0, 1};
    VkRect2D s = {{0, 0}, {1024, 1024}};
    p_vkCmdSetViewport(c, 0, 1, &v);
    p_vkCmdSetScissor(c, 0, 1, &s);
}

static void push_grid(VkCommandBuffer c, const Case *k, VkPipelineLayout lay)
{
    p_vkCmdPushConstants(c, lay, VK_SHADER_STAGE_ALL, 0, 16, k->pc);
}

static void set_dynamic_all(VkCommandBuffer c)
{
    p_vkCmdSetDepthTestEnable(c, VK_FALSE);
    p_vkCmdSetDepthWriteEnable(c, VK_FALSE);
    p_vkCmdSetDepthCompareOp(c, VK_COMPARE_OP_LESS_OR_EQUAL);
    p_vkCmdSetCullMode(c, VK_CULL_MODE_NONE);
    p_vkCmdSetFrontFace(c, VK_FRONT_FACE_COUNTER_CLOCKWISE);
    p_vkCmdSetStencilReference(c, VK_STENCIL_FACE_FRONT_AND_BACK, 0);
    float bc[4] = {0, 0, 0, 0};
    p_vkCmdSetBlendConstants(c, bc);
    p_vkCmdSetDepthBias(c, 0, 0, 0);
    p_vkCmdSetDepthBiasEnable(c, VK_FALSE);
    if (has_eds3_blend) {
        VkBool32 e = VK_FALSE;
        p_vkCmdSetColorBlendEnableEXT(c, 0, 1, &e);
    }
    if (has_eds3_mask) {
        VkColorComponentFlags m = 0xf;
        p_vkCmdSetColorWriteMaskEXT(c, 0, 1, &m);
    }
}

static void then(VkCommandBuffer c, const Case *k)
{
    if (k->then == 1)
        p_vkCmdDraw(c, k->then_n, 1, 0, 0);
    else if (k->then == 2)
        p_vkCmdDispatch(c, k->then_n, 1, 1);
}

/* ---- setups and teardowns ---- */
static void s_none(VkCommandBuffer c, const Case *k)
{
    (void)c;
    (void)k;
}
static void t_none(VkCommandBuffer c, const Case *k, uint32_t n)
{
    (void)c;
    (void)k;
    (void)n;
}

/* inside a rendering instance: rt[0] and ds, the pipeline pl[0] bound */
static void s_pass(VkCommandBuffer c, const Case *k)
{
    begin_rendering(c, 1, VK_ATTACHMENT_LOAD_OP_LOAD, VK_ATTACHMENT_STORE_OP_STORE, 1, VK_ATTACHMENT_LOAD_OP_LOAD,
                    VK_ATTACHMENT_STORE_OP_STORE);
    set_vp(c);
    if (k->lay == PL)
        p_vkCmdBindDescriptorSets(c, VK_PIPELINE_BIND_POINT_GRAPHICS, PL, 0, 1, &setA[0], 0, NULL);
    if (k->lay == PLB) {
        VkDescriptorBufferBindingInfoEXT bi = {VK_STRUCTURE_TYPE_DESCRIPTOR_BUFFER_BINDING_INFO_EXT,
                                               .address = bdesc.addr,
                                               .usage = VK_BUFFER_USAGE_RESOURCE_DESCRIPTOR_BUFFER_BIT_EXT};
        p_vkCmdBindDescriptorBuffersEXT(c, 1, &bi);
        uint32_t idx = 0;
        VkDeviceSize off = 0;
        p_vkCmdSetDescriptorBufferOffsetsEXT(c, VK_PIPELINE_BIND_POINT_GRAPHICS, PLB, 0, 1, &idx, &off);
    }
    if (k->lay == PLP) {
        VkDescriptorBufferInfo bi = {bubo.b, 0, 256};
        VkWriteDescriptorSet w = {VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET, .dstBinding = 0, .descriptorCount = 1,
                                  .descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, .pBufferInfo = &bi};
        p_vkCmdPushDescriptorSetKHR(c, VK_PIPELINE_BIND_POINT_GRAPHICS, PLP, 0, 1, &w);
    }
    if (k->lay == PLD) {
        uint32_t o = 0;
        p_vkCmdBindDescriptorSets(c, VK_PIPELINE_BIND_POINT_GRAPHICS, PLD, 0, 1, &setD, 1, &o);
    }
    push_grid(c, k, k->lay);
    p_vkCmdBindIndexBuffer(c, bidx.b, 0, VK_INDEX_TYPE_UINT32);
    if (k->pl[0])
        p_vkCmdBindPipeline(c, VK_PIPELINE_BIND_POINT_GRAPHICS, k->pl[0]);
    if (k->dynstate)
        set_dynamic_all(c);
}
static void t_pass(VkCommandBuffer c, const Case *k, uint32_t n)
{
    (void)k;
    (void)n;
    p_vkCmdEndRendering(c);
}

/* outside a pass, a graphics pipeline and the grid set for passes that the body begins */
static void s_gfx_out(VkCommandBuffer c, const Case *k)
{
    set_vp(c);
    p_vkCmdBindDescriptorSets(c, VK_PIPELINE_BIND_POINT_GRAPHICS, PL, 0, 1, &setA[0], 0, NULL);
    push_grid(c, k, PL);
    if (k->pl[0])
        p_vkCmdBindPipeline(c, VK_PIPELINE_BIND_POINT_GRAPHICS, k->pl[0]);
}

static void s_comp(VkCommandBuffer c, const Case *k)
{
    p_vkCmdBindDescriptorSets(c, VK_PIPELINE_BIND_POINT_COMPUTE, PL, 0, 1, &setA[0], 0, NULL);
    push_grid(c, k, PL);
    if (k->pl[0])
        p_vkCmdBindPipeline(c, VK_PIPELINE_BIND_POINT_COMPUTE, k->pl[0]);
}

/* ---- bodies ---- */
static void rec_dep(VkCommandBuffer c, const Case *k, uint32_t i, int which)
{
    /* which: -1 every barrier of the case in one call, else memory barrier `which` alone */
    const VkMemoryBarrier2 *mb = which < 0 ? k->mb : &k->mb[which];
    uint32_t nmb = which < 0 ? (uint32_t)k->nmb : 1;
    const VkImageMemoryBarrier2 *ib = &k->ib[k->alt ? (i & 1) : 0];
    uint32_t nbb = which < 0 ? (uint32_t)k->nbb : 0, nib = which < 0 ? (uint32_t)k->nib : 0;
    if (!k->legacy) {
        VkDependencyInfo d = {VK_STRUCTURE_TYPE_DEPENDENCY_INFO, .memoryBarrierCount = nmb, .pMemoryBarriers = mb,
                              .bufferMemoryBarrierCount = nbb, .pBufferMemoryBarriers = k->bb,
                              .imageMemoryBarrierCount = nib, .pImageMemoryBarriers = ib};
        p_vkCmdPipelineBarrier2(c, &d);
        return;
    }
    VkPipelineStageFlags ss = 0, dsm = 0;
    VkMemoryBarrier m1[2];
    VkBufferMemoryBarrier b1;
    VkImageMemoryBarrier i1;
    for (uint32_t j = 0; j < nmb; j++) {
        ss |= (VkPipelineStageFlags)mb[j].srcStageMask;
        dsm |= (VkPipelineStageFlags)mb[j].dstStageMask;
        m1[j] = (VkMemoryBarrier){VK_STRUCTURE_TYPE_MEMORY_BARRIER, .srcAccessMask = (VkAccessFlags)mb[j].srcAccessMask,
                                  .dstAccessMask = (VkAccessFlags)mb[j].dstAccessMask};
    }
    if (nbb) {
        ss |= (VkPipelineStageFlags)k->bb[0].srcStageMask;
        dsm |= (VkPipelineStageFlags)k->bb[0].dstStageMask;
        b1 = (VkBufferMemoryBarrier){VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER,
                                     .srcAccessMask = (VkAccessFlags)k->bb[0].srcAccessMask,
                                     .dstAccessMask = (VkAccessFlags)k->bb[0].dstAccessMask,
                                     .srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED,
                                     .dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED, .buffer = k->bb[0].buffer,
                                     .offset = k->bb[0].offset, .size = k->bb[0].size};
    }
    if (nib) {
        ss |= (VkPipelineStageFlags)ib->srcStageMask;
        dsm |= (VkPipelineStageFlags)ib->dstStageMask;
        i1 = (VkImageMemoryBarrier){VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER,
                                    .srcAccessMask = (VkAccessFlags)ib->srcAccessMask,
                                    .dstAccessMask = (VkAccessFlags)ib->dstAccessMask, .oldLayout = ib->oldLayout,
                                    .newLayout = ib->newLayout, .srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED,
                                    .dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED, .image = ib->image,
                                    .subresourceRange = ib->subresourceRange};
    }
    if (!ss)
        ss = VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT;
    if (!dsm)
        dsm = VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT;
    p_vkCmdPipelineBarrier(c, ss, dsm, 0, nmb, m1, nbb, nbb ? &b1 : NULL, nib, nib ? &i1 : NULL);
}

static void b_barrier(VkCommandBuffer c, const Case *k, uint32_t i)
{
    if (k->k[0] == 1) { /* two barriers, one call each */
        rec_dep(c, k, i, 0);
        rec_dep(c, k, i, 1);
    } else
        rec_dep(c, k, i, -1);
}
static void t_barrier(VkCommandBuffer c, const Case *k, uint32_t n)
{
    if (k->alt && (n & 1)) {
        VkDependencyInfo d = {VK_STRUCTURE_TYPE_DEPENDENCY_INFO, .imageMemoryBarrierCount = 1,
                              .pImageMemoryBarriers = &k->ib[1]};
        p_vkCmdPipelineBarrier2(c, &d);
    }
}

static void b_event(VkCommandBuffer c, const Case *k, uint32_t i)
{
    (void)i;
    int mode = k->k[0];
    if (!k->legacy) {
        VkDependencyInfo d = {VK_STRUCTURE_TYPE_DEPENDENCY_INFO, .memoryBarrierCount = 1, .pMemoryBarriers = k->mb};
        if (mode != 2)
            p_vkCmdSetEvent2(c, ev, &d);
        if (mode == 1 || mode == 3)
            p_vkCmdWaitEvents2(c, 1, &ev, &d);
        if (mode >= 2)
            p_vkCmdResetEvent2(c, ev, VK_PIPELINE_STAGE_2_TRANSFER_BIT);
    } else {
        VkMemoryBarrier m = {VK_STRUCTURE_TYPE_MEMORY_BARRIER, .srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT,
                             .dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT};
        if (mode != 2)
            p_vkCmdSetEvent(c, ev, VK_PIPELINE_STAGE_TRANSFER_BIT);
        if (mode == 1 || mode == 3)
            p_vkCmdWaitEvents(c, 1, &ev, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, 1, &m, 0,
                              NULL, 0, NULL);
        if (mode >= 2)
            p_vkCmdResetEvent(c, ev, VK_PIPELINE_STAGE_TRANSFER_BIT);
    }
}

/* k[0] size, k[1] dst offset, k[2]: 0 one region, 1 two calls, 2 one call with two regions; buf[0] the source */
static void b_copy(VkCommandBuffer c, const Case *k, uint32_t i)
{
    (void)i;
    VkDeviceSize s = (VkDeviceSize)k->k[0], o = (VkDeviceSize)k->k[1];
    VkBufferCopy r[2] = {{0, o, s}, {s, o + s, s}};
    if (k->k[2] == 0)
        p_vkCmdCopyBuffer(c, k->buf[0]->b, bdst.b, 1, r);
    else if (k->k[2] == 1) {
        p_vkCmdCopyBuffer(c, k->buf[0]->b, bdst.b, 1, &r[0]);
        p_vkCmdCopyBuffer(c, k->buf[0]->b, bdst.b, 1, &r[1]);
    } else
        p_vkCmdCopyBuffer(c, k->buf[0]->b, bdst.b, 2, r);
}

static void b_copyimg(VkCommandBuffer c, const Case *k, uint32_t i)
{
    (void)i;
    VkBufferImageCopy r = {0, 0, 0, {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1}, {0, 0, 0},
                           {(uint32_t)k->k[0], (uint32_t)k->k[1], 1}};
    p_vkCmdCopyBufferToImage(c, k->buf[0]->b, big.i, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &r);
}

static void b_clearcol(VkCommandBuffer c, const Case *k, uint32_t i)
{
    VkClearColorValue v = {{(float)(i & 1), 0.5f, 0.25f, 1.0f}};
    VkImageSubresourceRange r = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};
    p_vkCmdClearColorImage(c, k->img[0]->i, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, &v, 1, &r);
}
static void b_cleardepth(VkCommandBuffer c, const Case *k, uint32_t i)
{
    VkClearDepthStencilValue v = {(i & 1) ? 1.0f : 0.5f, 0};
    VkImageSubresourceRange r = {VK_IMAGE_ASPECT_DEPTH_BIT, 0, 1, 0, 1};
    p_vkCmdClearDepthStencilImage(c, k->img[0]->i, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, &v, 1, &r);
}
/* k[0]: 0 color, 1 depth; k[1] the rectangle's side */
static void b_clearatt(VkCommandBuffer c, const Case *k, uint32_t i)
{
    VkClearAttachment a = {k->k[0] ? VK_IMAGE_ASPECT_DEPTH_BIT : VK_IMAGE_ASPECT_COLOR_BIT, 0, {{{0}}}};
    if (k->k[0])
        a.clearValue.depthStencil.depth = (i & 1) ? 1.0f : 0.75f;
    else
        a.clearValue.color = (VkClearColorValue){{(float)(i & 1), 0.5f, 0.25f, 1.0f}};
    VkClearRect r = {{{0, 0}, {(uint32_t)k->k[1], (uint32_t)k->k[1]}}, 0, 1};
    p_vkCmdClearAttachments(c, 1, &a, 1, &r);
}

/* k[0], k[1]: the destination's size; k[2]: filter */
static void b_blit(VkCommandBuffer c, const Case *k, uint32_t i)
{
    (void)i;
    VkImageBlit b = {{VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1},
                     {{0, 0, 0}, {(int32_t)k->img[0]->w, (int32_t)k->img[0]->h, 1}},
                     {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1},
                     {{0, 0, 0}, {k->k[0], k->k[1], 1}}};
    p_vkCmdBlitImage(c, k->img[0]->i, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, k->img[1]->i,
                     VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &b, (VkFilter)k->k[2]);
}

static void b_bindpipe(VkCommandBuffer c, const Case *k, uint32_t i)
{
    p_vkCmdBindPipeline(c, k->bp, k->pl[1] && (i & 1) ? k->pl[1] : k->pl[0]);
    then(c, k);
}

/* k[0] sets, k[1] dynamic offsets */
static void b_sets(VkCommandBuffer c, const Case *k, uint32_t i)
{
    if (k->k[1]) {
        uint32_t o = (i & 1) * 256;
        p_vkCmdBindDescriptorSets(c, k->bp, PLD, 0, 1, &setD, 1, &o);
    } else
        p_vkCmdBindDescriptorSets(c, k->bp, PL, 0, (uint32_t)k->k[0], (i & 1) ? setB : setA, 0, NULL);
    then(c, k);
}

static void b_push(VkCommandBuffer c, const Case *k, uint32_t i)
{
    uint32_t data[32];
    memset(data, 0, sizeof data);
    memcpy(data, k->pc, 16);
    data[31] = i;
    p_vkCmdPushConstants(c, k->lay, VK_SHADER_STAGE_ALL, 0, (uint32_t)k->k[0], data);
    then(c, k);
}

static void b_pushdesc(VkCommandBuffer c, const Case *k, uint32_t i)
{
    VkDescriptorBufferInfo bi = {bubo.b, (i & 1) * 256, 256};
    VkWriteDescriptorSet w = {VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET, .dstBinding = 0, .descriptorCount = 1,
                              .descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, .pBufferInfo = &bi};
    p_vkCmdPushDescriptorSetKHR(c, VK_PIPELINE_BIND_POINT_GRAPHICS, PLP, 0, 1, &w);
    then(c, k);
}

/* k[0]: also bind the descriptor buffer each time */
static void b_descbuf(VkCommandBuffer c, const Case *k, uint32_t i)
{
    if (k->k[0]) {
        VkDescriptorBufferBindingInfoEXT bi = {VK_STRUCTURE_TYPE_DESCRIPTOR_BUFFER_BINDING_INFO_EXT,
                                               .address = bdesc.addr,
                                               .usage = VK_BUFFER_USAGE_RESOURCE_DESCRIPTOR_BUFFER_BIT_EXT};
        p_vkCmdBindDescriptorBuffersEXT(c, 1, &bi);
    }
    uint32_t idx = 0;
    VkDeviceSize off = (i & 1) * db_stride;
    p_vkCmdSetDescriptorBufferOffsetsEXT(c, VK_PIPELINE_BIND_POINT_GRAPHICS, PLB, 0, 1, &idx, &off);
    then(c, k);
}

static void b_vb(VkCommandBuffer c, const Case *k, uint32_t i)
{
    VkDeviceSize o = 0;
    p_vkCmdBindVertexBuffers(c, 0, 1, (i & 1) ? &bsrc.b : &bdst.b, &o);
    then(c, k);
}
static void b_ib(VkCommandBuffer c, const Case *k, uint32_t i)
{
    p_vkCmdBindIndexBuffer(c, bidx.b, (i & 1) * 256, VK_INDEX_TYPE_UINT32);
    then(c, k);
}

enum { DS_VIEWPORT, DS_SCISSOR, DS_DEPTHTEST, DS_DEPTHWRITE, DS_COMPARE, DS_CULL, DS_FRONT, DS_STENCILREF,
       DS_BLENDCONST, DS_DEPTHBIAS, DS_BLENDENABLE, DS_WRITEMASK, DS_COUNT };
static const char *dsname[DS_COUNT] = {"vkCmdSetViewport", "vkCmdSetScissor", "vkCmdSetDepthTestEnable",
                                       "vkCmdSetDepthWriteEnable", "vkCmdSetDepthCompareOp", "vkCmdSetCullMode",
                                       "vkCmdSetFrontFace", "vkCmdSetStencilReference", "vkCmdSetBlendConstants",
                                       "vkCmdSetDepthBias", "vkCmdSetColorBlendEnableEXT",
                                       "vkCmdSetColorWriteMaskEXT"};
static void b_dyn(VkCommandBuffer c, const Case *k, uint32_t i)
{
    uint32_t a = i & 1;
    switch (k->k[0]) {
    case DS_VIEWPORT: {
        VkViewport v = {0, 0, 1024.0f - (float)a, 1024, 0, 1};
        p_vkCmdSetViewport(c, 0, 1, &v);
        break;
    }
    case DS_SCISSOR: {
        VkRect2D s = {{0, 0}, {1024 - a, 1024}};
        p_vkCmdSetScissor(c, 0, 1, &s);
        break;
    }
    case DS_DEPTHTEST: p_vkCmdSetDepthTestEnable(c, a); break;
    case DS_DEPTHWRITE: p_vkCmdSetDepthWriteEnable(c, a); break;
    case DS_COMPARE: p_vkCmdSetDepthCompareOp(c, a ? VK_COMPARE_OP_ALWAYS : VK_COMPARE_OP_LESS_OR_EQUAL); break;
    case DS_CULL: p_vkCmdSetCullMode(c, a ? VK_CULL_MODE_FRONT_BIT : VK_CULL_MODE_NONE); break;
    case DS_FRONT: p_vkCmdSetFrontFace(c, a ? VK_FRONT_FACE_CLOCKWISE : VK_FRONT_FACE_COUNTER_CLOCKWISE); break;
    case DS_STENCILREF: p_vkCmdSetStencilReference(c, VK_STENCIL_FACE_FRONT_AND_BACK, a); break;
    case DS_BLENDCONST: {
        float bc[4] = {(float)a, 0, 0, 0};
        p_vkCmdSetBlendConstants(c, bc);
        break;
    }
    case DS_DEPTHBIAS: p_vkCmdSetDepthBias(c, (float)a, 0, 0); break;
    case DS_BLENDENABLE: {
        VkBool32 e = a;
        p_vkCmdSetColorBlendEnableEXT(c, 0, 1, &e);
        break;
    }
    case DS_WRITEMASK: {
        VkColorComponentFlags m = a ? 0x7 : 0xf;
        p_vkCmdSetColorWriteMaskEXT(c, 0, 1, &m);
        break;
    }
    }
    then(c, k);
}

/* k[0] color attachments, k[1] load op, k[2] store op, k[3] depth attachment, k[4] render pass object */
static void b_render(VkCommandBuffer c, const Case *k, uint32_t i)
{
    (void)i;
    if (k->k[4]) {
        VkClearValue cv[5];
        for (int j = 0; j < 5; j++)
            cv[j].color = (VkClearColorValue){{0.1f, 0.2f, 0.3f, 1.0f}};
        int natt = k->k[0];
        VkRenderPassBeginInfo bi = {VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO,
                                    .renderPass = rpass[k->k[1]][k->k[2]][natt == 4],
                                    .framebuffer = fb[natt == 4], .renderArea = {{0, 0}, {1024, 1024}},
                                    .clearValueCount = (uint32_t)natt, .pClearValues = cv};
        p_vkCmdBeginRenderPass(c, &bi, VK_SUBPASS_CONTENTS_INLINE);
        p_vkCmdEndRenderPass(c);
        return;
    }
    static const VkAttachmentLoadOp lo[3] = {VK_ATTACHMENT_LOAD_OP_LOAD, VK_ATTACHMENT_LOAD_OP_CLEAR,
                                             VK_ATTACHMENT_LOAD_OP_DONT_CARE};
    static const VkAttachmentStoreOp so[2] = {VK_ATTACHMENT_STORE_OP_STORE, VK_ATTACHMENT_STORE_OP_DONT_CARE};
    begin_rendering(c, k->k[0], lo[k->k[1]], so[k->k[2]], k->k[3], lo[k->k[1]], so[k->k[2]]);
    then(c, k);
    p_vkCmdEndRendering(c);
}

/* k[0] vertices, k[1]: 0 direct, 1 indexed, 2 indirect, 3 indexed indirect; k[2] draw count (indirect) */
static void b_draw(VkCommandBuffer c, const Case *k, uint32_t i)
{
    (void)i;
    uint32_t v = (uint32_t)k->k[0];
    switch (k->k[1]) {
    case 0: p_vkCmdDraw(c, v, 1, 0, 0); break;
    case 1: p_vkCmdDrawIndexed(c, v, 1, 0, 0, 0); break;
    case 2: p_vkCmdDrawIndirect(c, bindirect.b, 0, (uint32_t)k->k[2], sizeof(VkDrawIndirectCommand)); break;
    case 3:
        p_vkCmdDrawIndexedIndirect(c, bindirect.b, 4096, (uint32_t)k->k[2], sizeof(VkDrawIndexedIndirectCommand));
        break;
    }
}

static void b_dispatch(VkCommandBuffer c, const Case *k, uint32_t i)
{
    (void)i;
    if (k->k[1])
        p_vkCmdDispatchIndirect(c, bindirect.b, 8192);
    else
        p_vkCmdDispatch(c, (uint32_t)k->k[0], 1, 1);
}

static void b_seq(VkCommandBuffer c, const Case *k, uint32_t i)
{
    for (int j = 0; j < k->nsub; j++)
        k->sub[j]->body(c, k->sub[j], i);
}

/* clear then draw on rt[0], outside any pass. k[0]: 0 clear image + load, 1 load op clear, 2 clear attachments,
 * 3 load, 4 don't care, 5 load op clear with no draw */
static void b_cleardraw(VkCommandBuffer c, const Case *k, uint32_t i)
{
    int mode = k->k[0];
    if (mode == 0) {
        VkImageMemoryBarrier2 b = {VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER_2,
                                   .srcStageMask = VK_PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT,
                                   .srcAccessMask = VK_ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT,
                                   .dstStageMask = VK_PIPELINE_STAGE_2_TRANSFER_BIT,
                                   .dstAccessMask = VK_ACCESS_2_TRANSFER_WRITE_BIT,
                                   .oldLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
                                   .newLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
                                   .srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED,
                                   .dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED, .image = rt[0].i,
                                   .subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1}};
        VkDependencyInfo d = {VK_STRUCTURE_TYPE_DEPENDENCY_INFO, .imageMemoryBarrierCount = 1,
                              .pImageMemoryBarriers = &b};
        p_vkCmdPipelineBarrier2(c, &d);
        VkClearColorValue v = {{(float)(i & 1), 0.2f, 0.3f, 1.0f}};
        VkImageSubresourceRange r = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};
        p_vkCmdClearColorImage(c, rt[0].i, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, &v, 1, &r);
        b.srcStageMask = VK_PIPELINE_STAGE_2_TRANSFER_BIT;
        b.srcAccessMask = VK_ACCESS_2_TRANSFER_WRITE_BIT;
        b.dstStageMask = VK_PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT;
        b.dstAccessMask = VK_ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT | VK_ACCESS_2_COLOR_ATTACHMENT_READ_BIT;
        b.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
        b.newLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
        p_vkCmdPipelineBarrier2(c, &d);
    }
    VkAttachmentLoadOp lo = mode == 1 || mode == 5 ? VK_ATTACHMENT_LOAD_OP_CLEAR
                            : mode == 4            ? VK_ATTACHMENT_LOAD_OP_DONT_CARE
                                                   : VK_ATTACHMENT_LOAD_OP_LOAD;
    begin_rendering(c, 1, lo, VK_ATTACHMENT_STORE_OP_STORE, 1, VK_ATTACHMENT_LOAD_OP_LOAD,
                    VK_ATTACHMENT_STORE_OP_STORE);
    if (mode == 2) {
        VkClearAttachment a = {VK_IMAGE_ASPECT_COLOR_BIT, 0, {.color = {{(float)(i & 1), 0.2f, 0.3f, 1.0f}}}};
        VkClearRect r = {{{0, 0}, {1024, 1024}}, 0, 1};
        p_vkCmdClearAttachments(c, 1, &a, 1, &r);
    }
    if (mode != 5)
        p_vkCmdDraw(c, 3, 1, 0, 0);
    p_vkCmdEndRendering(c);
}

/* k[1] barriers in one call: k[2] 0 buffer barriers on disjoint 256 B ranges, 1 image layout changes on rt[0..] */
static VkBufferMemoryBarrier2 g_bb[16];
static VkImageMemoryBarrier2 g_ib[2][4];
static void b_multibar(VkCommandBuffer c, const Case *k, uint32_t i)
{
    VkDependencyInfo d = {VK_STRUCTURE_TYPE_DEPENDENCY_INFO};
    if (k->k[2] == 0) {
        d.bufferMemoryBarrierCount = (uint32_t)k->k[1];
        d.pBufferMemoryBarriers = g_bb;
    } else {
        d.imageMemoryBarrierCount = (uint32_t)k->k[1];
        d.pImageMemoryBarriers = g_ib[i & 1];
    }
    p_vkCmdPipelineBarrier2(c, &d);
}
static void t_multibar(VkCommandBuffer c, const Case *k, uint32_t n)
{
    if (k->k[2] == 1 && (n & 1)) {
        VkDependencyInfo d = {VK_STRUCTURE_TYPE_DEPENDENCY_INFO, .imageMemoryBarrierCount = (uint32_t)k->k[1],
                              .pImageMemoryBarriers = g_ib[1]};
        p_vkCmdPipelineBarrier2(c, &d);
    }
}

/* ---- measurement ---- */
static int cmpd(const void *a, const void *b)
{
    double x = *(const double *)a, y = *(const double *)b;
    return x < y ? -1 : x > y;
}
static double pct(const double *s, int n, double p)
{
    double x = p * (n - 1);
    int i = (int)x;
    if (i >= n - 1)
        return s[n - 1];
    return s[i] + (s[i + 1] - s[i]) * (x - i);
}
static void row(const Case *c, const char *metric, uint32_t n, double *v, int nv)
{
    qsort(v, (size_t)nv, sizeof *v, cmpd);
    fprintf(csv, "\"%s\",\"%s\",%llu,\"%s\",%s,%u,%.2f,%.2f,%.2f,%d\n", c->cmd, c->var, (unsigned long long)c->size, c->pipe,
            metric, n, pct(v, nv, 0.5), pct(v, nv, 0.05), pct(v, nv, 0.95), nv);
    fflush(csv);
}

static void submit_wait(VkCommandBuffer c)
{
    VkSubmitInfo si = {VK_STRUCTURE_TYPE_SUBMIT_INFO, .commandBufferCount = 1, .pCommandBuffers = &c};
    CK(p_vkQueueSubmit(queue, 1, &si, fence));
    CK(p_vkWaitForFences(dev, 1, &fence, VK_TRUE, UINT64_MAX));
    CK(p_vkResetFences(dev, 1, &fence));
}

static void begin_cb(void)
{
    CK(p_vkResetCommandBuffer(cb, 0));
    VkCommandBufferBeginInfo bi = {VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO,
                                   .flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT};
    CK(p_vkBeginCommandBuffer(cb, &bi));
}

static void measure(const Case *c)
{
    static const uint32_t ns[] = {1, 4, 16, 64, 256, 1024, 4096};
    double gpu[64], cpu[64], tot[64], prev_tot = -1;
    uint32_t prev_n = 0;
    fprintf(stderr, "%-34s %-48s %s\n", c->cmd, c->var, c->pipe);
    for (size_t ni = 0; ni < COUNT(ns) && ns[ni] <= NMAX; ni++) {
        uint32_t n = ns[ni];
        int k = 0;
        for (int r = 0; r <= RUNS; r++) {
            begin_cb();
            p_vkCmdResetQueryPool(cb, qp, 0, 4);
            c->setup(cb, c);
            p_vkCmdWriteTimestamp2(cb, VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT, qp, 0);
            p_vkCmdWriteTimestamp2(cb, VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT, qp, 1);
            p_vkCmdWriteTimestamp2(cb, VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT, qp, 2);
            double t0 = now_ns();
            for (uint32_t i = 0; i < n; i++)
                c->body(cb, c, i);
            double t1 = now_ns();
            p_vkCmdWriteTimestamp2(cb, VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT, qp, 3);
            c->teardown(cb, c, n);
            CK(p_vkEndCommandBuffer(cb));
            submit_wait(cb);
            uint64_t t[4];
            CK(p_vkGetQueryPoolResults(dev, qp, 0, 4, sizeof t, t, 8,
                                       VK_QUERY_RESULT_64_BIT | VK_QUERY_RESULT_WAIT_BIT));
            if (r == 0)
                continue; /* warm-up */
            double g = ((double)(t[3] - t[2]) - (double)(t[1] - t[0])) * ts_period;
            tot[k] = g;
            gpu[k] = g / n;
            cpu[k] = (t1 - t0) / n;
            k++;
        }
        row(c, "gpu", n, gpu, k);
        row(c, "cpu_record", n, cpu, k);
        qsort(tot, (size_t)k, sizeof *tot, cmpd);
        double med = pct(tot, k, 0.5);
        if (prev_tot >= 0) {
            double s[1] = {(med - prev_tot) / (double)(n - prev_n)};
            fprintf(csv, "\"%s\",\"%s\",%llu,\"%s\",gpu_slope,%u,%.2f,,,%d\n", c->cmd, c->var, (unsigned long long)c->size,
                    c->pipe, n, s[0], k);
        }
        prev_tot = med;
        prev_n = n;
        /* keep one submit under 300 ms (the Windows TDR is 2 s) */
        if (ni + 1 < COUNT(ns) && med * ((double)ns[ni + 1] / n) > 300e6)
            break;
    }
}

/* ---- CPU-only cases ---- */
static VkCommandBuffer cbs_empty[64], cbs_fill[64];
static VkSemaphore tsem;
static uint64_t tval;

static void cpu_row(const char *cmd, const char *var, uint32_t n, double *v, int nv)
{
    Case c = {0};
    snprintf(c.cmd, sizeof c.cmd, "%s", cmd);
    snprintf(c.var, sizeof c.var, "%s", var);
    row(&c, "cpu", n, v, nv);
}
static int want(const char *cmd, const char *var)
{
    return !only || strstr(cmd, only) || strstr(var, only);
}

static void cpu_cases(void)
{
    double v[64];
    const int ITER = 16;
    static const uint32_t ks[] = {1, 2, 4, 8, 16, 32, 64};
    for (int sub2 = 0; sub2 < 2; sub2++)
        for (int fill = 0; fill < 2; fill++)
            for (size_t ki = 0; ki < COUNT(ks); ki++) {
                const char *cmd = sub2 ? "vkQueueSubmit2" : "vkQueueSubmit";
                char var[64];
                snprintf(var, sizeof var, "%u command buffers %s", ks[ki], fill ? "fill64" : "empty");
                if (!want(cmd, var))
                    continue;
                fprintf(stderr, "%-34s %s\n", cmd, var);
                for (int r = 0; r <= RUNS; r++) {
                    double sum = 0;
                    for (int it = 0; it < ITER; it++) {
                        VkCommandBufferSubmitInfo ci[64];
                        for (uint32_t j = 0; j < ks[ki]; j++)
                            ci[j] = (VkCommandBufferSubmitInfo){VK_STRUCTURE_TYPE_COMMAND_BUFFER_SUBMIT_INFO,
                                                                .commandBuffer =
                                                                    fill ? cbs_fill[j] : cbs_empty[j]};
                        VkSubmitInfo si = {VK_STRUCTURE_TYPE_SUBMIT_INFO, .commandBufferCount = ks[ki],
                                           .pCommandBuffers = fill ? cbs_fill : cbs_empty};
                        VkSubmitInfo2 s2 = {VK_STRUCTURE_TYPE_SUBMIT_INFO_2, .commandBufferInfoCount = ks[ki],
                                            .pCommandBufferInfos = ci};
                        double t0 = now_ns();
                        if (sub2)
                            CK(p_vkQueueSubmit2(queue, 1, &s2, fence));
                        else
                            CK(p_vkQueueSubmit(queue, 1, &si, fence));
                        double t1 = now_ns();
                        sum += t1 - t0;
                        CK(p_vkWaitForFences(dev, 1, &fence, VK_TRUE, UINT64_MAX));
                        CK(p_vkResetFences(dev, 1, &fence));
                    }
                    if (r)
                        v[r - 1] = sum / ITER;
                }
                cpu_row(cmd, var, ks[ki], v, RUNS);
            }

    /* a submit that signals a timeline semaphore */
    if (want("vkQueueSubmit2", "1 command buffer empty, timeline signal")) {
        for (int r = 0; r <= RUNS; r++) {
            double sum = 0;
            for (int it = 0; it < ITER; it++) {
                VkCommandBufferSubmitInfo ci = {VK_STRUCTURE_TYPE_COMMAND_BUFFER_SUBMIT_INFO,
                                                .commandBuffer = cbs_empty[0]};
                VkSemaphoreSubmitInfo ss = {VK_STRUCTURE_TYPE_SEMAPHORE_SUBMIT_INFO, .semaphore = tsem,
                                            .value = ++tval, .stageMask = VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT};
                VkSubmitInfo2 s2 = {VK_STRUCTURE_TYPE_SUBMIT_INFO_2, .commandBufferInfoCount = 1,
                                    .pCommandBufferInfos = &ci, .signalSemaphoreInfoCount = 1,
                                    .pSignalSemaphoreInfos = &ss};
                double t0 = now_ns();
                CK(p_vkQueueSubmit2(queue, 1, &s2, VK_NULL_HANDLE));
                sum += now_ns() - t0;
                VkSemaphoreWaitInfo wi = {VK_STRUCTURE_TYPE_SEMAPHORE_WAIT_INFO, .semaphoreCount = 1,
                                          .pSemaphores = &tsem, .pValues = &tval};
                CK(p_vkWaitSemaphores(dev, &wi, UINT64_MAX));
            }
            if (r)
                v[r - 1] = sum / ITER;
        }
        cpu_row("vkQueueSubmit2", "1 command buffer empty, timeline signal", 1, v, RUNS);
    }

    /* fences and semaphores: calls that do not block, timed in batches of 1000 */
    const int B = 1000;
#define BATCH(cmd, var, call)                                                                                  \
    if (want(cmd, var)) {                                                                                      \
        for (int r = 0; r <= RUNS; r++) {                                                                      \
            double t0 = now_ns();                                                                              \
            for (int it = 0; it < B; it++) {                                                                   \
                call;                                                                                          \
            }                                                                                                  \
            if (r)                                                                                             \
                v[r - 1] = (now_ns() - t0) / B;                                                                \
        }                                                                                                      \
        cpu_row(cmd, var, 1, v, RUNS);                                                                         \
    }
    VkFenceCreateInfo fi = {VK_STRUCTURE_TYPE_FENCE_CREATE_INFO, .flags = VK_FENCE_CREATE_SIGNALED_BIT};
    VkFence sf;
    CK(vkCreateFence(dev, &fi, NULL, &sf));
    BATCH("vkWaitForFences", "signaled fence", p_vkWaitForFences(dev, 1, &sf, VK_TRUE, UINT64_MAX));
    BATCH("vkGetFenceStatus", "signaled fence", p_vkGetFenceStatus(dev, sf));
    BATCH("vkResetFences", "unsignaled fence", p_vkResetFences(dev, 1, &fence));
    {
        uint64_t cur;
        BATCH("vkGetSemaphoreCounterValue", "timeline", p_vkGetSemaphoreCounterValue(dev, tsem, &cur));
        VkSemaphoreWaitInfo wi = {VK_STRUCTURE_TYPE_SEMAPHORE_WAIT_INFO, .semaphoreCount = 1, .pSemaphores = &tsem,
                                  .pValues = &tval};
        BATCH("vkWaitSemaphores", "value reached", p_vkWaitSemaphores(dev, &wi, UINT64_MAX));
        VkSemaphoreSignalInfo si = {VK_STRUCTURE_TYPE_SEMAPHORE_SIGNAL_INFO, .semaphore = tsem};
        BATCH("vkSignalSemaphore", "host signal", (si.value = ++tval, p_vkSignalSemaphore(dev, &si)));
    }
    vkDestroyFence(dev, sf, NULL);

    /* round trips: submit an empty command buffer, then wait for it on the CPU */
    for (int mode = 0; mode < 3; mode++) {
        static const char *cmd[3] = {"vkWaitForFences", "vkWaitSemaphores", "vkQueueWaitIdle"};
        if (!want(cmd[mode], "submit+wait round trip"))
            continue;
        for (int r = 0; r <= RUNS; r++) {
            double sum = 0, wsum = 0;
            for (int it = 0; it < ITER; it++) {
                VkCommandBufferSubmitInfo ci = {VK_STRUCTURE_TYPE_COMMAND_BUFFER_SUBMIT_INFO,
                                                .commandBuffer = cbs_empty[0]};
                VkSemaphoreSubmitInfo ss = {VK_STRUCTURE_TYPE_SEMAPHORE_SUBMIT_INFO, .semaphore = tsem,
                                            .value = ++tval, .stageMask = VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT};
                VkSubmitInfo2 s2 = {VK_STRUCTURE_TYPE_SUBMIT_INFO_2, .commandBufferInfoCount = 1,
                                    .pCommandBufferInfos = &ci, .signalSemaphoreInfoCount = 1,
                                    .pSignalSemaphoreInfos = &ss};
                double t0 = now_ns();
                CK(p_vkQueueSubmit2(queue, 1, &s2, mode == 0 ? fence : VK_NULL_HANDLE));
                double t1 = now_ns();
                if (mode == 0) {
                    CK(p_vkWaitForFences(dev, 1, &fence, VK_TRUE, UINT64_MAX));
                } else if (mode == 1) {
                    VkSemaphoreWaitInfo wi = {VK_STRUCTURE_TYPE_SEMAPHORE_WAIT_INFO, .semaphoreCount = 1,
                                              .pSemaphores = &tsem, .pValues = &tval};
                    CK(p_vkWaitSemaphores(dev, &wi, UINT64_MAX));
                } else
                    CK(p_vkQueueWaitIdle(queue));
                double t2 = now_ns();
                if (mode == 0)
                    CK(p_vkResetFences(dev, 1, &fence));
                sum += t2 - t0;
                wsum += t2 - t1;
            }
            if (r)
                v[r - 1] = sum / ITER;
            (void)wsum;
        }
        cpu_row(cmd[mode], "submit+wait round trip", 1, v, RUNS);
    }
}

/* ---- setup of the device ---- */
static int has_ext(const VkExtensionProperties *e, uint32_t n, const char *name)
{
    for (uint32_t i = 0; i < n; i++)
        if (!strcmp(e[i].extensionName, name))
            return 1;
    return 0;
}

static VkShaderModule mkshader(const uint32_t *code, size_t bytes)
{
    VkShaderModuleCreateInfo ci = {VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO, .codeSize = bytes, .pCode = code};
    VkShaderModule m;
    CK(vkCreateShaderModule(dev, &ci, NULL, &m));
    return m;
}

static VkPipeline mk_gfx(VkShaderModule f, int blend, int depth, int dyn, VkPipelineLayout lay,
                         VkPipelineCreateFlags flags)
{
    VkPipelineShaderStageCreateInfo st[2] = {
        {VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO, .stage = VK_SHADER_STAGE_VERTEX_BIT, .module = vs,
         .pName = "main"},
        {VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO, .stage = VK_SHADER_STAGE_FRAGMENT_BIT, .module = f,
         .pName = "main"}};
    VkPipelineVertexInputStateCreateInfo vi = {VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO};
    VkPipelineInputAssemblyStateCreateInfo ia = {VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO,
                                                 .topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST};
    VkPipelineViewportStateCreateInfo vp = {VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO,
                                            .viewportCount = 1, .scissorCount = 1};
    VkPipelineRasterizationStateCreateInfo rs = {VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO,
                                                 .polygonMode = VK_POLYGON_MODE_FILL,
                                                 .cullMode = VK_CULL_MODE_NONE,
                                                 .frontFace = VK_FRONT_FACE_COUNTER_CLOCKWISE, .lineWidth = 1};
    VkPipelineMultisampleStateCreateInfo ms = {VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO,
                                               .rasterizationSamples = VK_SAMPLE_COUNT_1_BIT};
    VkPipelineDepthStencilStateCreateInfo dss = {VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO,
                                                 .depthTestEnable = (VkBool32)depth,
                                                 .depthWriteEnable = (VkBool32)depth,
                                                 .depthCompareOp = VK_COMPARE_OP_LESS_OR_EQUAL};
    VkPipelineColorBlendAttachmentState ba = {(VkBool32)blend,
                                              VK_BLEND_FACTOR_SRC_ALPHA,
                                              VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA,
                                              VK_BLEND_OP_ADD,
                                              VK_BLEND_FACTOR_ONE,
                                              VK_BLEND_FACTOR_ZERO,
                                              VK_BLEND_OP_ADD,
                                              0xf};
    VkPipelineColorBlendStateCreateInfo cbs = {VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO,
                                               .attachmentCount = 1, .pAttachments = &ba};
    VkDynamicState dy[16];
    uint32_t nd = 0;
    dy[nd++] = VK_DYNAMIC_STATE_VIEWPORT;
    dy[nd++] = VK_DYNAMIC_STATE_SCISSOR;
    if (dyn) {
        dy[nd++] = VK_DYNAMIC_STATE_DEPTH_TEST_ENABLE;
        dy[nd++] = VK_DYNAMIC_STATE_DEPTH_WRITE_ENABLE;
        dy[nd++] = VK_DYNAMIC_STATE_DEPTH_COMPARE_OP;
        dy[nd++] = VK_DYNAMIC_STATE_CULL_MODE;
        dy[nd++] = VK_DYNAMIC_STATE_FRONT_FACE;
        dy[nd++] = VK_DYNAMIC_STATE_STENCIL_REFERENCE;
        dy[nd++] = VK_DYNAMIC_STATE_BLEND_CONSTANTS;
        dy[nd++] = VK_DYNAMIC_STATE_DEPTH_BIAS;
        dy[nd++] = VK_DYNAMIC_STATE_DEPTH_BIAS_ENABLE;
        if (has_eds3_blend)
            dy[nd++] = VK_DYNAMIC_STATE_COLOR_BLEND_ENABLE_EXT;
        if (has_eds3_mask)
            dy[nd++] = VK_DYNAMIC_STATE_COLOR_WRITE_MASK_EXT;
    }
    VkPipelineDynamicStateCreateInfo dsi = {VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO,
                                            .dynamicStateCount = nd, .pDynamicStates = dy};
    VkFormat cf = RGBA8;
    VkPipelineRenderingCreateInfo ri = {VK_STRUCTURE_TYPE_PIPELINE_RENDERING_CREATE_INFO,
                                        .colorAttachmentCount = 1, .pColorAttachmentFormats = &cf,
                                        .depthAttachmentFormat = D32};
    VkGraphicsPipelineCreateInfo gi = {VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO, .pNext = &ri,
                                       .flags = flags, .stageCount = 2, .pStages = st, .pVertexInputState = &vi,
                                       .pInputAssemblyState = &ia, .pViewportState = &vp,
                                       .pRasterizationState = &rs, .pMultisampleState = &ms,
                                       .pDepthStencilState = &dss, .pColorBlendState = &cbs,
                                       .pDynamicState = &dsi, .layout = lay};
    VkPipeline p;
    CK(vkCreateGraphicsPipelines(dev, VK_NULL_HANDLE, 1, &gi, NULL, &p));
    return p;
}

static VkPipeline mk_comp(VkShaderModule m)
{
    VkComputePipelineCreateInfo ci = {VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO,
                                      .stage = {VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,
                                                .stage = VK_SHADER_STAGE_COMPUTE_BIT, .module = m, .pName = "main"},
                                      .layout = PL};
    VkPipeline p;
    CK(vkCreateComputePipelines(dev, VK_NULL_HANDLE, 1, &ci, NULL, &p));
    return p;
}

static VkDescriptorSetLayout mk_dsl(const VkDescriptorSetLayoutBinding *b, uint32_t n,
                                    VkDescriptorSetLayoutCreateFlags flags)
{
    VkDescriptorSetLayoutCreateInfo ci = {VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO, .flags = flags,
                                          .bindingCount = n, .pBindings = b};
    VkDescriptorSetLayout l;
    CK(vkCreateDescriptorSetLayout(dev, &ci, NULL, &l));
    return l;
}
static VkPipelineLayout mk_pl(const VkDescriptorSetLayout *s, uint32_t n)
{
    VkPushConstantRange pr = {VK_SHADER_STAGE_ALL, 0, 128};
    VkPipelineLayoutCreateInfo ci = {VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO, .setLayoutCount = n,
                                     .pSetLayouts = s, .pushConstantRangeCount = 1, .pPushConstantRanges = &pr};
    VkPipelineLayout l;
    CK(vkCreatePipelineLayout(dev, &ci, NULL, &l));
    return l;
}

static void img_layout(VkCommandBuffer c, Img *im, VkImageLayout to)
{
    VkImageMemoryBarrier2 b = {VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER_2,
                               .srcStageMask = VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
                               .srcAccessMask = VK_ACCESS_2_MEMORY_WRITE_BIT,
                               .dstStageMask = VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
                               .dstAccessMask = VK_ACCESS_2_MEMORY_READ_BIT | VK_ACCESS_2_MEMORY_WRITE_BIT,
                               .oldLayout = VK_IMAGE_LAYOUT_UNDEFINED, .newLayout = to,
                               .srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED,
                               .dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED, .image = im->i,
                               .subresourceRange = {im->asp, 0, 1, 0, 1}};
    VkDependencyInfo d = {VK_STRUCTURE_TYPE_DEPENDENCY_INFO, .imageMemoryBarrierCount = 1,
                          .pImageMemoryBarriers = &b};
    p_vkCmdPipelineBarrier2(c, &d);
}

static void write_sets(VkDescriptorSet s)
{
    VkDescriptorBufferInfo ub = {bubo.b, 0, 256}, sb = {bcomp.b, 0, VK_WHOLE_SIZE};
    VkDescriptorImageInfo ii = {samp, tex.v, VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL};
    VkWriteDescriptorSet w[3] = {
        {VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET, .dstSet = s, .dstBinding = 0, .descriptorCount = 1,
         .descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, .pBufferInfo = &ub},
        {VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET, .dstSet = s, .dstBinding = 1, .descriptorCount = 1,
         .descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, .pBufferInfo = &sb},
        {VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET, .dstSet = s, .dstBinding = 2, .descriptorCount = 1,
         .descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, .pImageInfo = &ii}};
    vkUpdateDescriptorSets(dev, 3, w, 0, NULL);
}

static FILE *devinfo;

static void init(int validate)
{
    VkApplicationInfo app = {VK_STRUCTURE_TYPE_APPLICATION_INFO, .pApplicationName = "vkcost",
                             .apiVersion = VK_API_VERSION_1_3};
    const char *layer = "VK_LAYER_KHRONOS_validation";
    VkInstanceCreateInfo ici = {VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO, .pApplicationInfo = &app,
                                .enabledLayerCount = validate ? 1u : 0u, .ppEnabledLayerNames = &layer};
    CK(vkCreateInstance(&ici, NULL, &inst));
    uint32_t n = 0;
    CK(vkEnumeratePhysicalDevices(inst, &n, NULL));
    VkPhysicalDevice pds[8];
    if (n > 8)
        n = 8;
    CK(vkEnumeratePhysicalDevices(inst, &n, pds));
    pd = pds[0];
    for (uint32_t i = 0; i < n; i++) {
        vkGetPhysicalDeviceProperties(pds[i], &props);
        if (props.deviceType == VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU) {
            pd = pds[i];
            break;
        }
    }
    uint32_t ne = 0;
    vkEnumerateDeviceExtensionProperties(pd, NULL, &ne, NULL);
    VkExtensionProperties *ext = calloc(ne, sizeof *ext);
    vkEnumerateDeviceExtensionProperties(pd, NULL, &ne, ext);
    int e_eds3 = has_ext(ext, ne, VK_EXT_EXTENDED_DYNAMIC_STATE_3_EXTENSION_NAME);
    int e_eds2 = has_ext(ext, ne, VK_EXT_EXTENDED_DYNAMIC_STATE_2_EXTENSION_NAME);
    int e_db = has_ext(ext, ne, VK_EXT_DESCRIPTOR_BUFFER_EXTENSION_NAME);

    VkPhysicalDeviceDriverProperties drv = {VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DRIVER_PROPERTIES};
    VkPhysicalDeviceProperties2 p2 = {VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2, .pNext = &drv};
    if (e_db)
        drv.pNext = &dbprops;
    vkGetPhysicalDeviceProperties2(pd, &p2);
    props = p2.properties;
    vkGetPhysicalDeviceMemoryProperties(pd, &memp);
    ts_period = props.limits.timestampPeriod;

    VkPhysicalDeviceExtendedDynamicState3FeaturesEXT eds3 = {
        VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_EXTENDED_DYNAMIC_STATE_3_FEATURES_EXT};
    VkPhysicalDeviceDescriptorBufferFeaturesEXT dbf = {VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DESCRIPTOR_BUFFER_FEATURES_EXT};
    VkPhysicalDeviceExtendedDynamicState2FeaturesEXT eds2 = {
        VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_EXTENDED_DYNAMIC_STATE_2_FEATURES_EXT};
    VkPhysicalDeviceVulkan13Features f13 = {VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_3_FEATURES};
    VkPhysicalDeviceVulkan12Features f12 = {VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_2_FEATURES, .pNext = &f13};
    VkPhysicalDeviceFeatures2 f2 = {VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2, .pNext = &f12};
    void **ftail = &f13.pNext;
    if (e_eds3) {
        *ftail = &eds3;
        ftail = &eds3.pNext;
    }
    if (e_eds2) {
        *ftail = &eds2;
        ftail = &eds2.pNext;
    }
    if (e_db) {
        *ftail = &dbf;
        ftail = &dbf.pNext;
    }
    vkGetPhysicalDeviceFeatures2(pd, &f2);
    has_pushdesc = has_ext(ext, ne, VK_KHR_PUSH_DESCRIPTOR_EXTENSION_NAME);
    has_eds3_blend = e_eds3 && eds3.extendedDynamicState3ColorBlendEnable;
    has_eds3_mask = e_eds3 && eds3.extendedDynamicState3ColorWriteMask;
    has_descbuf = e_db && dbf.descriptorBuffer;

    fprintf(devinfo, "device: %s\n", props.deviceName);
    fprintf(devinfo, "driver: %s %s (driverVersion 0x%08x)\n", drv.driverName, drv.driverInfo, props.driverVersion);
    fprintf(devinfo, "api: %u.%u.%u\n", VK_API_VERSION_MAJOR(props.apiVersion),
            VK_API_VERSION_MINOR(props.apiVersion), VK_API_VERSION_PATCH(props.apiVersion));
    fprintf(devinfo, "timestampPeriod: %g ns, timestampComputeAndGraphics %u\n", ts_period,
            props.limits.timestampComputeAndGraphics);
    fprintf(devinfo, "features: synchronization2 %u, dynamicRendering %u, extendedDynamicState (core 1.3) 1, "
                     "extendedDynamicState2 %u, timelineSemaphore %u, bufferDeviceAddress %u\n",
            f13.synchronization2, f13.dynamicRendering, eds2.extendedDynamicState2, f12.timelineSemaphore,
            f12.bufferDeviceAddress);
    fprintf(devinfo, "VK_EXT_extended_dynamic_state3: %d (colorBlendEnable %u, colorWriteMask %u, "
                     "colorBlendEquation %u, polygonMode %u, rasterizationSamples %u, depthClampEnable %u)\n",
            e_eds3, eds3.extendedDynamicState3ColorBlendEnable, eds3.extendedDynamicState3ColorWriteMask,
            eds3.extendedDynamicState3ColorBlendEquation, eds3.extendedDynamicState3PolygonMode,
            eds3.extendedDynamicState3RasterizationSamples, eds3.extendedDynamicState3DepthClampEnable);
    fprintf(devinfo, "VK_EXT_descriptor_buffer: %d (descriptorBuffer %u, uniformBufferDescriptorSize %zu, "
                     "descriptorBufferOffsetAlignment %llu)\n",
            e_db, dbf.descriptorBuffer, dbprops.uniformBufferDescriptorSize,
            (unsigned long long)dbprops.descriptorBufferOffsetAlignment);
    fprintf(devinfo, "VK_KHR_push_descriptor: %d\n", has_pushdesc);
    fprintf(devinfo, "extensions (%u):\n", ne);
    for (uint32_t i = 0; i < ne; i++)
        fprintf(devinfo, "  %s %u\n", ext[i].extensionName, ext[i].specVersion);

    uint32_t nq = 0;
    vkGetPhysicalDeviceQueueFamilyProperties(pd, &nq, NULL);
    VkQueueFamilyProperties qfp[16];
    if (nq > 16)
        nq = 16;
    vkGetPhysicalDeviceQueueFamilyProperties(pd, &nq, qfp);
    for (qfam = 0; qfam < nq; qfam++)
        if ((qfp[qfam].queueFlags & (VK_QUEUE_GRAPHICS_BIT | VK_QUEUE_COMPUTE_BIT)) ==
            (VK_QUEUE_GRAPHICS_BIT | VK_QUEUE_COMPUTE_BIT))
            break;
    fprintf(devinfo, "queue family %u, timestampValidBits %u\n", qfam, qfp[qfam].timestampValidBits);

    float prio = 1;
    VkDeviceQueueCreateInfo qci = {VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO, .queueFamilyIndex = qfam,
                                   .queueCount = 1, .pQueuePriorities = &prio};
    const char *exts[4];
    uint32_t nx = 0;
    if (has_pushdesc)
        exts[nx++] = VK_KHR_PUSH_DESCRIPTOR_EXTENSION_NAME;
    if (has_eds3_blend || has_eds3_mask)
        exts[nx++] = VK_EXT_EXTENDED_DYNAMIC_STATE_3_EXTENSION_NAME;
    if (has_descbuf)
        exts[nx++] = VK_EXT_DESCRIPTOR_BUFFER_EXTENSION_NAME;
    VkPhysicalDeviceExtendedDynamicState3FeaturesEXT eds3e = {
        VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_EXTENDED_DYNAMIC_STATE_3_FEATURES_EXT,
        .extendedDynamicState3ColorBlendEnable = (VkBool32)has_eds3_blend,
        .extendedDynamicState3ColorWriteMask = (VkBool32)has_eds3_mask};
    VkPhysicalDeviceDescriptorBufferFeaturesEXT dbe = {VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DESCRIPTOR_BUFFER_FEATURES_EXT,
                                                       .descriptorBuffer = VK_TRUE};
    VkPhysicalDeviceVulkan13Features e13 = {VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_3_FEATURES,
                                            .synchronization2 = VK_TRUE, .dynamicRendering = VK_TRUE};
    VkPhysicalDeviceVulkan12Features e12 = {VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_2_FEATURES, .pNext = &e13,
                                            .timelineSemaphore = VK_TRUE, .bufferDeviceAddress = VK_TRUE};
    void **tail = &e13.pNext;
    if (has_eds3_blend || has_eds3_mask) {
        *tail = &eds3e;
        tail = &eds3e.pNext;
    }
    if (has_descbuf) {
        *tail = &dbe;
        tail = &dbe.pNext;
    }
    VkPhysicalDeviceFeatures2 e10 = {VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2, .pNext = &e12};
    e10.features.multiDrawIndirect = f2.features.multiDrawIndirect;
    VkDeviceCreateInfo dci = {VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO, .pNext = &e10, .queueCreateInfoCount = 1,
                              .pQueueCreateInfos = &qci, .enabledExtensionCount = nx, .ppEnabledExtensionNames = exts};
    CK(vkCreateDevice(pd, &dci, NULL, &dev));
#define LOAD(n)                                                                                                \
    p_##n = (PFN_##n)vkGetDeviceProcAddr(dev, #n);                                                             \
    if (!p_##n) {                                                                                              \
        fprintf(stderr, "no %s\n", #n);                                                                        \
        exit(1);                                                                                               \
    }
#define LOADOPT(n) p_##n = (PFN_##n)vkGetDeviceProcAddr(dev, #n);
    DEVFNS(LOAD)
    OPTFNS(LOADOPT)
    free(ext);
    vkGetDeviceQueue(dev, qfam, 0, &queue);

    VkCommandPoolCreateInfo pci = {VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO,
                                   .flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT,
                                   .queueFamilyIndex = qfam};
    CK(vkCreateCommandPool(dev, &pci, NULL, &pool));
    VkCommandBufferAllocateInfo cai = {VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO, .commandPool = pool,
                                       .level = VK_COMMAND_BUFFER_LEVEL_PRIMARY, .commandBufferCount = 1};
    CK(vkAllocateCommandBuffers(dev, &cai, &cb));
    cai.commandBufferCount = 64;
    CK(vkAllocateCommandBuffers(dev, &cai, cbs_empty));
    CK(vkAllocateCommandBuffers(dev, &cai, cbs_fill));
    VkFenceCreateInfo fci = {VK_STRUCTURE_TYPE_FENCE_CREATE_INFO};
    CK(vkCreateFence(dev, &fci, NULL, &fence));
    VkQueryPoolCreateInfo qpi = {VK_STRUCTURE_TYPE_QUERY_POOL_CREATE_INFO, .queryType = VK_QUERY_TYPE_TIMESTAMP,
                                 .queryCount = 4};
    CK(vkCreateQueryPool(dev, &qpi, NULL, &qp));
    VkEventCreateInfo eci = {VK_STRUCTURE_TYPE_EVENT_CREATE_INFO};
    CK(vkCreateEvent(dev, &eci, NULL, &ev));
    VkSemaphoreTypeCreateInfo sti = {VK_STRUCTURE_TYPE_SEMAPHORE_TYPE_CREATE_INFO,
                                     .semaphoreType = VK_SEMAPHORE_TYPE_TIMELINE};
    VkSemaphoreCreateInfo sci = {VK_STRUCTURE_TYPE_SEMAPHORE_CREATE_INFO, .pNext = &sti};
    CK(vkCreateSemaphore(dev, &sci, NULL, &tsem));

    /* buffers */
    VkBufferUsageFlags all = VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT |
                             VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT |
                             VK_BUFFER_USAGE_VERTEX_BUFFER_BIT | VK_BUFFER_USAGE_INDEX_BUFFER_BIT |
                             VK_BUFFER_USAGE_INDIRECT_BUFFER_BIT;
    bsrc = mkbuf(64 * MiB, all, 0);
    bdst = mkbuf(64 * MiB, all, 0);
    bhost = mkbuf(64 * MiB, all, 1);
    bidx = mkbuf(4 * MiB + 4096, all, 0);
    bindirect = mkbuf(16384, all, 0);
    bubo = mkbuf(65536, all | VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT, 0);
    bcomp = mkbuf(8 * MiB, all, 0);

    /* images */
    VkImageUsageFlags cu = VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT |
                           VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_SAMPLED_BIT;
    for (int i = 0; i < 4; i++)
        rt[i] = mkimg(RGBA8, 1024, 1024, cu, VK_IMAGE_ASPECT_COLOR_BIT);
    ds = mkimg(D32, 1024, 1024,
               VK_IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT |
                   VK_IMAGE_USAGE_SAMPLED_BIT,
               VK_IMAGE_ASPECT_DEPTH_BIT);
    dsclr = mkimg(D32, 1024, 1024, VK_IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT,
                  VK_IMAGE_ASPECT_DEPTH_BIT);
    tex = mkimg(RGBA8, 1024, 1024, VK_IMAGE_USAGE_SAMPLED_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT,
                VK_IMAGE_ASPECT_COLOR_BIT);
    big = mkimg(RGBA8, 4096, 4096, VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT,
                VK_IMAGE_ASPECT_COLOR_BIT);
    small = mkimg(RGBA8, 256, 256, VK_IMAGE_USAGE_TRANSFER_DST_BIT, VK_IMAGE_ASPECT_COLOR_BIT);
    VkFormat bf[3] = {RGBA8, RGBA16F, RGBA32F};
    for (int i = 0; i < 3; i++) {
        bsi[i] = mkimg(bf[i], 1024, 1024, VK_IMAGE_USAGE_TRANSFER_SRC_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT,
                       VK_IMAGE_ASPECT_COLOR_BIT);
        bdi[i] = mkimg(bf[i], 1024, 1024, VK_IMAGE_USAGE_TRANSFER_SRC_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT,
                       VK_IMAGE_ASPECT_COLOR_BIT);
    }
    VkSamplerCreateInfo sai = {VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO, .magFilter = VK_FILTER_LINEAR,
                               .minFilter = VK_FILTER_LINEAR, .addressModeU = VK_SAMPLER_ADDRESS_MODE_REPEAT,
                               .addressModeV = VK_SAMPLER_ADDRESS_MODE_REPEAT,
                               .addressModeW = VK_SAMPLER_ADDRESS_MODE_REPEAT, .maxLod = 0};
    CK(vkCreateSampler(dev, &sai, NULL, &samp));

    /* data: indices 0.., indirect commands, a pattern */
    uint32_t *h = bhost.map;
    for (uint32_t i = 0; i < (4 * MiB + 4096) / 4; i++)
        h[i] = i;
    uint8_t *ind = (uint8_t *)bhost.map + 32 * MiB;
    memset(ind, 0, 16384);
    for (int i = 0; i < 64; i++) {
        VkDrawIndirectCommand d = {3, 1, 0, 0};
        memcpy(ind + i * sizeof d, &d, sizeof d);
        VkDrawIndexedIndirectCommand x = {3, 1, 0, 0, 0};
        memcpy(ind + 4096 + i * sizeof x, &x, sizeof x);
    }
    VkDispatchIndirectCommand dc = {64, 1, 1};
    memcpy(ind + 8192, &dc, sizeof dc);

    begin_cb();
    VkBufferCopy c1 = {0, 0, 4 * MiB + 4096}, c2 = {32 * MiB, 0, 16384};
    p_vkCmdCopyBuffer(cb, bhost.b, bidx.b, 1, &c1);
    p_vkCmdCopyBuffer(cb, bhost.b, bindirect.b, 1, &c2);
    p_vkCmdFillBuffer(cb, bsrc.b, 0, VK_WHOLE_SIZE, 0x3f003f00u);
    p_vkCmdFillBuffer(cb, bubo.b, 0, VK_WHOLE_SIZE, 0);
    for (int i = 0; i < 4; i++)
        img_layout(cb, &rt[i], VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL);
    img_layout(cb, &ds, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
    VkClearDepthStencilValue one = {1.0f, 0};
    VkImageSubresourceRange dr = {VK_IMAGE_ASPECT_DEPTH_BIT, 0, 1, 0, 1};
    VkMemoryBarrier2 mb = {VK_STRUCTURE_TYPE_MEMORY_BARRIER_2, .srcStageMask = VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
                           .srcAccessMask = VK_ACCESS_2_MEMORY_WRITE_BIT,
                           .dstStageMask = VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
                           .dstAccessMask = VK_ACCESS_2_MEMORY_READ_BIT | VK_ACCESS_2_MEMORY_WRITE_BIT};
    VkDependencyInfo md = {VK_STRUCTURE_TYPE_DEPENDENCY_INFO, .memoryBarrierCount = 1, .pMemoryBarriers = &mb};
    p_vkCmdPipelineBarrier2(cb, &md);
    p_vkCmdClearDepthStencilImage(cb, ds.i, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, &one, 1, &dr);
    VkImageMemoryBarrier2 b = {VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER_2,
                               .srcStageMask = VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
                               .srcAccessMask = VK_ACCESS_2_MEMORY_WRITE_BIT,
                               .dstStageMask = VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
                               .dstAccessMask = VK_ACCESS_2_MEMORY_READ_BIT | VK_ACCESS_2_MEMORY_WRITE_BIT,
                               .oldLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
                               .newLayout = VK_IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL,
                               .srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED,
                               .dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED, .image = ds.i,
                               .subresourceRange = dr};
    VkDependencyInfo bd = {VK_STRUCTURE_TYPE_DEPENDENCY_INFO, .imageMemoryBarrierCount = 1,
                           .pImageMemoryBarriers = &b};
    p_vkCmdPipelineBarrier2(cb, &bd);
    img_layout(cb, &dsclr, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
    img_layout(cb, &tex, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
    VkBufferImageCopy tc = {0, 0, 0, {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1}, {0, 0, 0}, {1024, 1024, 1}};
    p_vkCmdCopyBufferToImage(cb, bhost.b, tex.i, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &tc);
    b.image = tex.i;
    b.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
    b.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    b.subresourceRange = (VkImageSubresourceRange){VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};
    p_vkCmdPipelineBarrier2(cb, &bd);
    img_layout(cb, &big, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
    img_layout(cb, &small, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
    for (int i = 0; i < 3; i++) {
        img_layout(cb, &bsi[i], VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
        img_layout(cb, &bdi[i], VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
    }
    CK(p_vkEndCommandBuffer(cb));
    submit_wait(cb);

    /* the command buffers of the submit tests */
    for (int i = 0; i < 64; i++) {
        VkCommandBufferBeginInfo bi = {VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO};
        CK(p_vkBeginCommandBuffer(cbs_empty[i], &bi));
        CK(p_vkEndCommandBuffer(cbs_empty[i]));
        CK(p_vkBeginCommandBuffer(cbs_fill[i], &bi));
        p_vkCmdFillBuffer(cbs_fill[i], bdst.b, (VkDeviceSize)i * 64, 64, (uint32_t)i);
        CK(p_vkEndCommandBuffer(cbs_fill[i]));
    }

    /* descriptors */
    VkDescriptorSetLayoutBinding b0[3] = {
        {0, VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, 1, VK_SHADER_STAGE_ALL, NULL},
        {1, VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, 1, VK_SHADER_STAGE_ALL, NULL},
        {2, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, 1, VK_SHADER_STAGE_ALL, NULL}};
    L0 = mk_dsl(b0, 3, 0);
    VkDescriptorSetLayoutBinding bdyn = {0, VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC, 1, VK_SHADER_STAGE_ALL, NULL};
    LD = mk_dsl(&bdyn, 1, 0);
    VkDescriptorSetLayout l4[4] = {L0, L0, L0, L0};
    PL = mk_pl(l4, 4);
    PLD = mk_pl(&LD, 1);
    if (has_pushdesc) {
        LP = mk_dsl(b0, 1, VK_DESCRIPTOR_SET_LAYOUT_CREATE_PUSH_DESCRIPTOR_BIT_KHR);
        PLP = mk_pl(&LP, 1);
    }
    if (has_descbuf) {
        LB = mk_dsl(b0, 1, VK_DESCRIPTOR_SET_LAYOUT_CREATE_DESCRIPTOR_BUFFER_BIT_EXT);
        PLB = mk_pl(&LB, 1);
        VkDeviceSize sz;
        p_vkGetDescriptorSetLayoutSizeEXT(dev, LB, &sz);
        p_vkGetDescriptorSetLayoutBindingOffsetEXT(dev, LB, 0, &db_bindoff);
        VkDeviceSize al = dbprops.descriptorBufferOffsetAlignment;
        db_stride = (sz + al - 1) / al * al;
        bdesc = mkbuf(65536,
                      VK_BUFFER_USAGE_RESOURCE_DESCRIPTOR_BUFFER_BIT_EXT | VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT,
                      1);
        for (int s = 0; s < 2; s++) {
            VkDescriptorAddressInfoEXT ai = {VK_STRUCTURE_TYPE_DESCRIPTOR_ADDRESS_INFO_EXT,
                                             .address = bubo.addr + (VkDeviceAddress)s * 256, .range = 256};
            VkDescriptorGetInfoEXT gi = {VK_STRUCTURE_TYPE_DESCRIPTOR_GET_INFO_EXT,
                                         .type = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, .data.pUniformBuffer = &ai};
            p_vkGetDescriptorEXT(dev, &gi, dbprops.uniformBufferDescriptorSize,
                                 (uint8_t *)bdesc.map + s * db_stride + db_bindoff);
        }
    }
    VkDescriptorPoolSize ps[4] = {{VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, 16},
                                  {VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, 16},
                                  {VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, 16},
                                  {VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC, 4}};
    VkDescriptorPoolCreateInfo dpi = {VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO, .maxSets = 16,
                                      .poolSizeCount = 4, .pPoolSizes = ps};
    CK(vkCreateDescriptorPool(dev, &dpi, NULL, &dpool));
    VkDescriptorSetAllocateInfo dai = {VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO, .descriptorPool = dpool,
                                       .descriptorSetCount = 4, .pSetLayouts = l4};
    CK(vkAllocateDescriptorSets(dev, &dai, setA));
    CK(vkAllocateDescriptorSets(dev, &dai, setB));
    dai.descriptorSetCount = 1;
    dai.pSetLayouts = &LD;
    CK(vkAllocateDescriptorSets(dev, &dai, &setD));
    for (int i = 0; i < 4; i++) {
        write_sets(setA[i]);
        write_sets(setB[i]);
    }
    VkDescriptorBufferInfo dbi = {bubo.b, 0, 256};
    VkWriteDescriptorSet dw = {VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET, .dstSet = setD, .dstBinding = 0,
                               .descriptorCount = 1, .descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC,
                               .pBufferInfo = &dbi};
    vkUpdateDescriptorSets(dev, 1, &dw, 0, NULL);

    /* pipelines */
    vs = mkshader(spv_tri_vert, sizeof spv_tri_vert);
    fs[0] = mkshader(spv_trivial_frag, sizeof spv_trivial_frag);
    fs[1] = mkshader(spv_medium_frag, sizeof spv_medium_frag);
    fs[2] = mkshader(spv_heavy_frag, sizeof spv_heavy_frag);
    csm[0] = mkshader(spv_trivial_comp, sizeof spv_trivial_comp);
    csm[1] = mkshader(spv_medium_comp, sizeof spv_medium_comp);
    csm[2] = mkshader(spv_heavy_comp, sizeof spv_heavy_comp);
    for (int f = 0; f < 3; f++) {
        for (int bl = 0; bl < 2; bl++)
            for (int d = 0; d < 2; d++)
                G[f][bl][d] = mk_gfx(fs[f], bl, d, 0, PL, 0);
        Cp[f] = mk_comp(csm[f]);
    }
    Gdyn = mk_gfx(fs[0], 0, 0, 1, PL, 0);
    GD = mk_gfx(fs[0], 0, 0, 0, PLD, 0);
    if (has_pushdesc)
        GP = mk_gfx(fs[0], 0, 0, 0, PLP, 0);
    if (has_descbuf)
        GB = mk_gfx(fs[0], 0, 0, 0, PLB, VK_PIPELINE_CREATE_DESCRIPTOR_BUFFER_BIT_EXT);

    /* render pass objects: color attachments in COLOR_ATTACHMENT_OPTIMAL before and after */
    static const VkAttachmentLoadOp lo[3] = {VK_ATTACHMENT_LOAD_OP_LOAD, VK_ATTACHMENT_LOAD_OP_CLEAR,
                                             VK_ATTACHMENT_LOAD_OP_DONT_CARE};
    static const VkAttachmentStoreOp so[2] = {VK_ATTACHMENT_STORE_OP_STORE, VK_ATTACHMENT_STORE_OP_DONT_CARE};
    for (int l = 0; l < 3; l++)
        for (int s = 0; s < 2; s++)
            for (int m = 0; m < 2; m++) {
                int natt = m ? 4 : 1;
                VkAttachmentDescription ad[4];
                VkAttachmentReference ar[4];
                for (int i = 0; i < natt; i++) {
                    ad[i] = (VkAttachmentDescription){0,
                                                      RGBA8,
                                                      VK_SAMPLE_COUNT_1_BIT,
                                                      lo[l],
                                                      so[s],
                                                      VK_ATTACHMENT_LOAD_OP_DONT_CARE,
                                                      VK_ATTACHMENT_STORE_OP_DONT_CARE,
                                                      VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
                                                      VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL};
                    ar[i] = (VkAttachmentReference){(uint32_t)i, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL};
                }
                VkSubpassDescription sd = {0, VK_PIPELINE_BIND_POINT_GRAPHICS, .colorAttachmentCount = (uint32_t)natt,
                                           .pColorAttachments = ar};
                VkRenderPassCreateInfo rpi = {VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO,
                                              .attachmentCount = (uint32_t)natt, .pAttachments = ad,
                                              .subpassCount = 1, .pSubpasses = &sd};
                CK(vkCreateRenderPass(dev, &rpi, NULL, &rpass[l][s][m]));
            }
    for (int m = 0; m < 2; m++) {
        VkImageView v[4] = {rt[0].v, rt[1].v, rt[2].v, rt[3].v};
        VkFramebufferCreateInfo fbi = {VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO, .renderPass = rpass[0][0][m],
                                       .attachmentCount = m ? 4u : 1u, .pAttachments = v, .width = 1024,
                                       .height = 1024, .layers = 1};
        CK(vkCreateFramebuffer(dev, &fbi, NULL, &fb[m]));
    }
}

/* ---- the list of cases ---- */
static VkMemoryBarrier2 membar(VkPipelineStageFlags2 ss, VkAccessFlags2 sa, VkPipelineStageFlags2 dsm,
                               VkAccessFlags2 da)
{
    return (VkMemoryBarrier2){VK_STRUCTURE_TYPE_MEMORY_BARRIER_2, .srcStageMask = ss, .srcAccessMask = sa,
                              .dstStageMask = dsm, .dstAccessMask = da};
}
static VkImageMemoryBarrier2 imgbar(Img *im, VkImageLayout from, VkImageLayout to, VkPipelineStageFlags2 ss,
                                    VkAccessFlags2 sa, VkPipelineStageFlags2 dsm, VkAccessFlags2 da)
{
    return (VkImageMemoryBarrier2){VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER_2,
                                   .srcStageMask = ss,
                                   .srcAccessMask = sa,
                                   .dstStageMask = dsm,
                                   .dstAccessMask = da,
                                   .oldLayout = from,
                                   .newLayout = to,
                                   .srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED,
                                   .dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED,
                                   .image = im->i,
                                   .subresourceRange = {im->asp, 0, 1, 0, 1}};
}

#define ST(x) VK_PIPELINE_STAGE_2_##x##_BIT
#define AC(x) VK_ACCESS_2_##x##_BIT

static Case *copy_case(const char *var, uint64_t size, int host, int mode, uint64_t dstoff, int hidden)
{
    Case *c = add("vkCmdCopyBuffer", var, "", size);
    c->setup = s_none;
    c->body = b_copy;
    c->teardown = t_none;
    c->k[0] = (int)size;
    c->k[1] = (int)dstoff;
    c->k[2] = mode;
    c->buf[0] = host ? &bhost : &bsrc;
    c->hidden = hidden;
    return c;
}
static Case *barrier_case(const char *var, VkMemoryBarrier2 m, int legacy, int hidden)
{
    Case *c = add("vkCmdPipelineBarrier2", var, "", 0);
    if (legacy)
        snprintf(c->cmd, sizeof c->cmd, "vkCmdPipelineBarrier");
    c->setup = s_none;
    c->body = b_barrier;
    c->teardown = t_none;
    c->mb[0] = m;
    c->nmb = 1;
    c->legacy = legacy;
    c->hidden = hidden;
    return c;
}
static Case *seq(const char *cmd, const char *var, const Case *a, const Case *b, const Case *c3, const Case *d)
{
    Case *c = add(cmd, var, "", 0);
    c->setup = s_none;
    c->body = b_seq;
    c->teardown = t_none;
    const Case *s[4] = {a, b, c3, d};
    for (int i = 0; i < 4; i++)
        if (s[i])
            c->sub[c->nsub++] = s[i];
    return c;
}
static const char *szname(uint64_t s, char *buf, size_t n)
{
    if (s >= MiB)
        snprintf(buf, n, "%lluMiB", (unsigned long long)(s / MiB));
    else if (s >= 1024)
        snprintf(buf, n, "%lluKiB", (unsigned long long)(s / 1024));
    else
        snprintf(buf, n, "%lluB", (unsigned long long)s);
    return buf;
}

static void build_cases(void)
{
    char v[112], sz[32];
    const VkMemoryBarrier2 m_tt = membar(ST(TRANSFER), AC(TRANSFER_WRITE), ST(TRANSFER),
                                         AC(TRANSFER_READ) | AC(TRANSFER_WRITE));
    const VkMemoryBarrier2 m_cf = membar(ST(COLOR_ATTACHMENT_OUTPUT), AC(COLOR_ATTACHMENT_WRITE),
                                         ST(FRAGMENT_SHADER), AC(SHADER_READ));

    /* --- sync: barriers --- */
    struct {
        const char *name;
        VkMemoryBarrier2 m;
    } mbs[] = {
        {"memory transfer->transfer (same stage)", m_tt},
        {"memory transfer->fragment", membar(ST(TRANSFER), AC(TRANSFER_WRITE), ST(FRAGMENT_SHADER), AC(SHADER_READ))},
        {"memory color-attachment->fragment", m_cf},
        {"memory compute->compute (same stage)",
         membar(ST(COMPUTE_SHADER), AC(SHADER_WRITE), ST(COMPUTE_SHADER), AC(SHADER_READ))},
        {"memory compute->indirect+vertex-input",
         membar(ST(COMPUTE_SHADER), AC(SHADER_WRITE), ST(DRAW_INDIRECT) | ST(VERTEX_INPUT),
                AC(INDIRECT_COMMAND_READ) | AC(VERTEX_ATTRIBUTE_READ))},
        {"execution only all->all", membar(ST(ALL_COMMANDS), 0, ST(ALL_COMMANDS), 0)},
        {"memory all->all", membar(ST(ALL_COMMANDS), AC(MEMORY_WRITE), ST(ALL_COMMANDS),
                                   AC(MEMORY_READ) | AC(MEMORY_WRITE))},
    };
    for (int lg = 0; lg < 2; lg++) {
        for (size_t i = 0; i < COUNT(mbs); i++) {
            snprintf(v, sizeof v, "%s, %s", mbs[i].name, lg ? "sync1" : "sync2");
            barrier_case(v, mbs[i].m, lg, 0);
        }
        struct {
            const char *name;
            VkDeviceSize off, size;
            VkPipelineStageFlags2 d;
        } bbs[] = {{"buffer 64MiB transfer->transfer", 0, VK_WHOLE_SIZE, ST(TRANSFER)},
                   {"buffer 64MiB transfer->compute", 0, VK_WHOLE_SIZE, ST(COMPUTE_SHADER)},
                   {"buffer 256B transfer->transfer", 0, 256, ST(TRANSFER)}};
        for (size_t i = 0; i < COUNT(bbs); i++) {
            snprintf(v, sizeof v, "%s, %s", bbs[i].name, lg ? "sync1" : "sync2");
            Case *c = barrier_case(v, m_tt, lg, 0);
            c->nmb = 0;
            c->nbb = 1;
            c->bb[0] = (VkBufferMemoryBarrier2){VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER_2,
                                                .srcStageMask = ST(TRANSFER),
                                                .srcAccessMask = AC(TRANSFER_WRITE),
                                                .dstStageMask = bbs[i].d,
                                                .dstAccessMask = bbs[i].d == ST(TRANSFER)
                                                                     ? AC(TRANSFER_READ) | AC(TRANSFER_WRITE)
                                                                     : AC(SHADER_READ),
                                                .srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED,
                                                .dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED,
                                                .buffer = bdst.b,
                                                .offset = bbs[i].off,
                                                .size = bbs[i].size};
        }
        struct {
            const char *name;
            Img *im;
            VkImageLayout a, b;
            VkPipelineStageFlags2 sa;
            VkAccessFlags2 aa;
            VkPipelineStageFlags2 sb;
            VkAccessFlags2 ab;
            int alt;
        } ibs[] = {
            {"image 1024 rgba8 color-attachment<->shader-read", &rt[0], VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
             VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL, ST(COLOR_ATTACHMENT_OUTPUT), AC(COLOR_ATTACHMENT_WRITE),
             ST(FRAGMENT_SHADER), AC(SHADER_READ), 1},
            {"image 1024 rgba8 undefined->color-attachment (discard)", &rt[0], VK_IMAGE_LAYOUT_UNDEFINED,
             VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL, ST(COLOR_ATTACHMENT_OUTPUT), AC(COLOR_ATTACHMENT_WRITE),
             ST(COLOR_ATTACHMENT_OUTPUT), AC(COLOR_ATTACHMENT_WRITE) | AC(COLOR_ATTACHMENT_READ), 0},
            {"image 1024 d32 depth-attachment<->shader-read", &ds, VK_IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL,
             VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL, ST(LATE_FRAGMENT_TESTS), AC(DEPTH_STENCIL_ATTACHMENT_WRITE),
             ST(FRAGMENT_SHADER), AC(SHADER_READ), 1},
            {"image 4096 rgba8 transfer-dst<->general", &big, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
             VK_IMAGE_LAYOUT_GENERAL, ST(TRANSFER), AC(TRANSFER_WRITE), ST(COMPUTE_SHADER), AC(SHADER_READ), 1},
            {"image 4096 rgba8 transfer-dst<->transfer-src", &big, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
             VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, ST(TRANSFER), AC(TRANSFER_WRITE), ST(TRANSFER),
             AC(TRANSFER_READ), 1},
        };
        for (size_t i = 0; i < COUNT(ibs); i++) {
            snprintf(v, sizeof v, "%s, %s", ibs[i].name, lg ? "sync1" : "sync2");
            Case *c = barrier_case(v, m_tt, lg, 0);
            c->nmb = 0;
            c->nib = 1;
            c->alt = ibs[i].alt;
            c->teardown = t_barrier;
            c->ib[0] = imgbar(ibs[i].im, ibs[i].a, ibs[i].b, ibs[i].sa, ibs[i].aa, ibs[i].sb, ibs[i].ab);
            c->ib[1] = imgbar(ibs[i].im, ibs[i].b, ibs[i].a, ibs[i].sb, ibs[i].ab, ibs[i].sa, ibs[i].aa);
            if (!ibs[i].alt) /* the discard ends where it started */
                c->ib[1] = c->ib[0];
        }
    }

    /* --- sync: several barriers in one call --- */
    for (int j = 0; j < 16; j++)
        g_bb[j] = (VkBufferMemoryBarrier2){VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER_2,
                                           .srcStageMask = ST(TRANSFER),
                                           .srcAccessMask = AC(TRANSFER_WRITE),
                                           .dstStageMask = ST(TRANSFER),
                                           .dstAccessMask = AC(TRANSFER_READ) | AC(TRANSFER_WRITE),
                                           .srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED,
                                           .dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED,
                                           .buffer = bdst.b,
                                           .offset = (VkDeviceSize)j * 256,
                                           .size = 256};
    for (int j = 0; j < 4; j++) {
        g_ib[0][j] = imgbar(&rt[j], VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL, VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
                            ST(COLOR_ATTACHMENT_OUTPUT), AC(COLOR_ATTACHMENT_WRITE), ST(FRAGMENT_SHADER),
                            AC(SHADER_READ));
        g_ib[1][j] = imgbar(&rt[j], VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
                            ST(FRAGMENT_SHADER), AC(SHADER_READ), ST(COLOR_ATTACHMENT_OUTPUT),
                            AC(COLOR_ATTACHMENT_WRITE));
    }
    for (int kind = 0; kind < 2; kind++)
        for (int cnt = 1; cnt <= (kind ? 4 : 16); cnt *= 2) {
            snprintf(v, sizeof v, "%d %s in one call, sync2", cnt,
                     kind ? "image barriers 1024 rgba8 color-attachment<->shader-read"
                          : "buffer barriers 256B transfer->transfer");
            Case *c = add("vkCmdPipelineBarrier2", v, "", (uint64_t)cnt);
            c->setup = s_none;
            c->body = b_multibar;
            c->teardown = t_multibar;
            c->k[1] = cnt;
            c->k[2] = kind;
        }

    /* --- sync: events --- */
    static const char *evname[4] = {"set", "set+wait", "reset", "set+wait+reset"};
    for (int lg = 0; lg < 2; lg++)
        for (int m = 0; m < 4; m++) {
            snprintf(v, sizeof v, "%s, transfer->transfer, %s", evname[m], lg ? "sync1" : "sync2");
            Case *c = add(lg ? "vkCmdSetEvent/vkCmdWaitEvents" : "vkCmdSetEvent2/vkCmdWaitEvents2", v, "", 0);
            c->setup = s_none;
            c->body = b_event;
            c->teardown = t_none;
            c->k[0] = m;
            c->legacy = lg;
            c->mb[0] = m_tt;
        }

    /* --- copies --- */
    static const uint64_t sizes[] = {64, 1024, 16384, 262144, 4 * MiB, 64 * MiB};
    static const uint32_t imgside[] = {4, 16, 64, 256, 1024, 4096};
    for (int host = 0; host < 2; host++)
        for (size_t i = 0; i < COUNT(sizes); i++) {
            snprintf(v, sizeof v, "buffer->buffer %s, src %s", szname(sizes[i], sz, sizeof sz),
                     host ? "host-visible" : "device-local");
            copy_case(v, sizes[i], host, 0, 0, 0);
            snprintf(v, sizeof v, "buffer->image rgba8 %ux%u (%s), src %s", imgside[i], imgside[i],
                     szname(sizes[i], sz, sizeof sz), host ? "host-visible" : "device-local");
            Case *c = add("vkCmdCopyBufferToImage", v, "", sizes[i]);
            c->setup = s_none;
            c->body = b_copyimg;
            c->teardown = t_none;
            c->k[0] = c->k[1] = (int)imgside[i];
            c->buf[0] = host ? &bhost : &bsrc;
        }

    /* --- clears --- */
    {
        struct {
            const char *name;
            Img *im;
            int depth;
        } cl[] = {{"color rgba8 256x256", &small, 0},     {"color rgba8 1024x1024", &bdi[0], 0},
                  {"color rgba8 4096x4096", &big, 0},     {"color rgba16f 1024x1024", &bdi[1], 0},
                  {"color rgba32f 1024x1024", &bdi[2], 0}, {"depth d32 1024x1024", &dsclr, 1}};
        for (size_t i = 0; i < COUNT(cl); i++) {
            Case *c = add(cl[i].depth ? "vkCmdClearDepthStencilImage" : "vkCmdClearColorImage", cl[i].name, "",
                          (uint64_t)cl[i].im->w * cl[i].im->h);
            c->setup = s_none;
            c->body = cl[i].depth ? b_cleardepth : b_clearcol;
            c->teardown = t_none;
            c->img[0] = cl[i].im;
        }
        struct {
            const char *name;
            int depth, side;
        } ca[] = {{"color rgba8, full 1024x1024, in pass", 0, 1024},
                  {"color rgba8, 64x64 rect, in pass", 0, 64},
                  {"depth d32, full 1024x1024, in pass", 1, 1024}};
        for (size_t i = 0; i < COUNT(ca); i++) {
            Case *c = add("vkCmdClearAttachments", ca[i].name, "", (uint64_t)ca[i].side * ca[i].side);
            c->setup = s_pass;
            c->body = b_clearatt;
            c->teardown = t_pass;
            c->k[0] = ca[i].depth;
            c->k[1] = ca[i].side;
        }
    }

    /* --- blits --- */
    {
        static const char *fn[3] = {"rgba8", "rgba16f", "rgba32f"};
        for (int f = 0; f < 3; f++)
            for (int sc = 0; sc < 2; sc++) {
                snprintf(v, sizeof v, "%s 1024->%s, linear", fn[f], sc ? "512 (scaled)" : "1024 (unscaled)");
                Case *c = add("vkCmdBlitImage", v, "", 1024 * 1024);
                c->setup = s_none;
                c->body = b_blit;
                c->teardown = t_none;
                c->img[0] = &bsi[f];
                c->img[1] = &bdi[f];
                c->k[0] = c->k[1] = sc ? 512 : 1024;
                c->k[2] = VK_FILTER_LINEAR;
            }
        Case *c = add("vkCmdBlitImage", "rgba8 1024->512 (scaled), nearest", "", 1024 * 1024);
        c->setup = s_none;
        c->body = b_blit;
        c->teardown = t_none;
        c->img[0] = &bsi[0];
        c->img[1] = &bdi[0];
        c->k[0] = c->k[1] = 512;
        c->k[2] = VK_FILTER_NEAREST;
        c = add("vkCmdBlitImage", "rgba8->rgba16f 1024->1024 (format conversion), linear", "", 1024 * 1024);
        c->setup = s_none;
        c->body = b_blit;
        c->teardown = t_none;
        c->img[0] = &bsi[0];
        c->img[1] = &bdi[1];
        c->k[0] = c->k[1] = 1024;
        c->k[2] = VK_FILTER_LINEAR;
    }

    /* --- binds, alone and with a draw of 3 vertices in one pixel --- */
    for (int withdraw = 0; withdraw < 2; withdraw++) {
        const char *wd = withdraw ? ", +draw(3, 1px)" : "";
#define BIND(c_, pl_)                                                                                          \
    do {                                                                                                       \
        (c_)->setup = s_pass;                                                                                  \
        (c_)->teardown = t_pass;                                                                               \
        (c_)->pl[0] = (pl_);                                                                                   \
        grid((c_), 3, 1);                                                                                      \
        (c_)->then = withdraw;                                                                                 \
        (c_)->then_n = 3;                                                                                      \
    } while (0)
        Case *c;
        snprintf(v, sizeof v, "graphics, same pipeline again%s", wd);
        c = add("vkCmdBindPipeline", v, "trivial", 0);
        BIND(c, G[0][0][0]);
        c->body = b_bindpipe;
        snprintf(v, sizeof v, "graphics, switch shaders trivial<->medium%s", wd);
        c = add("vkCmdBindPipeline", v, "trivial|medium", 0);
        BIND(c, G[0][0][0]);
        c->pl[1] = G[1][0][0];
        c->body = b_bindpipe;
        snprintf(v, sizeof v, "graphics, switch state blend off<->on%s", wd);
        c = add("vkCmdBindPipeline", v, "trivial", 0);
        BIND(c, G[0][0][0]);
        c->pl[1] = G[0][1][0];
        c->body = b_bindpipe;
        snprintf(v, sizeof v, "graphics, switch state depth off<->on%s", wd);
        c = add("vkCmdBindPipeline", v, "trivial", 0);
        BIND(c, G[0][0][0]);
        c->pl[1] = G[0][0][1];
        c->body = b_bindpipe;
        for (int ns = 1; ns <= 4; ns++) {
            snprintf(v, sizeof v, "%d set(s), alternate two groups%s", ns, wd);
            c = add("vkCmdBindDescriptorSets", v, "trivial", 0);
            BIND(c, G[0][0][0]);
            c->body = b_sets;
            c->k[0] = ns;
        }
        snprintf(v, sizeof v, "1 set, one dynamic UBO offset, alternate offsets%s", wd);
        c = add("vkCmdBindDescriptorSets", v, "trivial", 0);
        BIND(c, GD);
        c->lay = PLD;
        c->body = b_sets;
        c->k[0] = 1;
        c->k[1] = 1;
        for (int s = 4; s <= 128; s *= 2) {
            if (s == 8 || s == 32 || (s < 16 && withdraw)) /* the draw reads the first 16 bytes */
                continue;
            snprintf(v, sizeof v, "%d B%s", s, wd);
            c = add("vkCmdPushConstants", v, "trivial", (uint64_t)s);
            BIND(c, G[0][0][0]);
            c->body = b_push;
            c->k[0] = s;
        }
        if (has_pushdesc) {
            snprintf(v, sizeof v, "1 UBO, alternate offsets%s", wd);
            c = add("vkCmdPushDescriptorSetKHR", v, "trivial", 0);
            BIND(c, GP);
            c->lay = PLP;
            c->body = b_pushdesc;
        }
        if (has_descbuf) {
            snprintf(v, sizeof v, "offsets only, alternate%s", wd);
            c = add("vkCmdSetDescriptorBufferOffsetsEXT", v, "trivial", 0);
            BIND(c, GB);
            c->lay = PLB;
            c->body = b_descbuf;
            snprintf(v, sizeof v, "bind buffers + set offsets%s", wd);
            c = add("vkCmdBindDescriptorBuffersEXT+Offsets", v, "trivial", 0);
            BIND(c, GB);
            c->lay = PLB;
            c->body = b_descbuf;
            c->k[0] = 1;
        }
        snprintf(v, sizeof v, "1 binding, alternate buffers%s", wd);
        c = add("vkCmdBindVertexBuffers", v, "trivial", 0);
        BIND(c, G[0][0][0]);
        c->body = b_vb;
        snprintf(v, sizeof v, "uint32, alternate offsets%s", wd);
        c = add("vkCmdBindIndexBuffer", v, "trivial", 0);
        BIND(c, G[0][0][0]);
        c->body = b_ib;
        for (int s = 0; s < DS_COUNT; s++) {
            if ((s == DS_BLENDENABLE && !has_eds3_blend) || (s == DS_WRITEMASK && !has_eds3_mask))
                continue;
            snprintf(v, sizeof v, "alternate values%s", wd);
            c = add(dsname[s], v, "trivial dynamic", 0);
            BIND(c, Gdyn);
            c->dynstate = 1;
            c->body = b_dyn;
            c->k[0] = s;
        }
        /* compute */
        snprintf(v, sizeof v, "compute, same pipeline again%s", withdraw ? ", +dispatch(1)" : "");
        c = add("vkCmdBindPipeline", v, "trivial", 0);
        c->setup = s_comp;
        c->teardown = t_none;
        c->pl[0] = Cp[0];
        c->bp = VK_PIPELINE_BIND_POINT_COMPUTE;
        c->body = b_bindpipe;
        c->then = withdraw ? 2 : 0;
        c->then_n = 1;
        snprintf(v, sizeof v, "compute, switch trivial<->medium%s", withdraw ? ", +dispatch(1)" : "");
        c = add("vkCmdBindPipeline", v, "trivial|medium", 0);
        c->setup = s_comp;
        c->teardown = t_none;
        c->pl[0] = Cp[0];
        c->pl[1] = Cp[1];
        c->bp = VK_PIPELINE_BIND_POINT_COMPUTE;
        c->body = b_bindpipe;
        c->then = withdraw ? 2 : 0;
        c->then_n = 1;
        snprintf(v, sizeof v, "compute, 1 set, alternate%s", withdraw ? ", +dispatch(1)" : "");
        c = add("vkCmdBindDescriptorSets", v, "trivial", 0);
        c->setup = s_comp;
        c->teardown = t_none;
        c->pl[0] = Cp[0];
        c->bp = VK_PIPELINE_BIND_POINT_COMPUTE;
        c->body = b_sets;
        c->k[0] = 1;
        c->then = withdraw ? 2 : 0;
        c->then_n = 1;
#undef BIND
    }
    /* the draw that the "+draw" rows add, alone */
    {
        Case *c = add("vkCmdDraw", "3 vertices, 1px, alone (the +draw baseline)", "trivial", 3);
        c->setup = s_pass;
        c->teardown = t_pass;
        c->pl[0] = G[0][0][0];
        grid(c, 3, 1);
        c->body = b_draw;
        c->k[0] = 3;
        c = add("vkCmdDraw", "3 vertices, 1px, alone (the +draw baseline)", "trivial dynamic", 3);
        c->setup = s_pass;
        c->teardown = t_pass;
        c->pl[0] = Gdyn;
        c->dynstate = 1;
        grid(c, 3, 1);
        c->body = b_draw;
        c->k[0] = 3;
        c = add("vkCmdDispatch", "1 group, alone (the +dispatch baseline)", "trivial", 1);
        c->setup = s_comp;
        c->teardown = t_none;
        c->pl[0] = Cp[0];
        c->body = b_dispatch;
        c->k[0] = 1;
    }

    /* --- dynamic rendering begin and end --- */
    {
        static const char *ln[3] = {"load", "clear", "dontcare"}, *sn[2] = {"store", "dontcare"};
        for (int na = 1; na <= 4; na++)
            for (int l = 0; l < 3; l++)
                for (int s = 0; s < 2; s++) {
                    snprintf(v, sizeof v, "%d color rgba8 1024, %s/%s", na, ln[l], sn[s]);
                    Case *c = add("vkCmdBeginRendering+End", v, "", (uint64_t)na);
                    c->setup = s_none;
                    c->teardown = t_none;
                    c->body = b_render;
                    c->k[0] = na;
                    c->k[1] = l;
                    c->k[2] = s;
                    if (na == 1 || na == 4) {
                        snprintf(v, sizeof v, "%d color rgba8 1024, %s/%s, render pass object", na, ln[l], sn[s]);
                        c = add("vkCmdBeginRenderPass+End", v, "", (uint64_t)na);
                        c->setup = s_none;
                        c->teardown = t_none;
                        c->body = b_render;
                        c->k[0] = na;
                        c->k[1] = l;
                        c->k[2] = s;
                        c->k[4] = 1;
                    }
                }
        for (int l = 0; l < 2; l++)
            for (int na = 0; na <= 1; na++) {
                snprintf(v, sizeof v, "%s depth d32 1024, %s/store", na ? "1 color rgba8 +" : "only", ln[l]);
                Case *c = add("vkCmdBeginRendering+End", v, "", (uint64_t)na);
                c->setup = s_none;
                c->teardown = t_none;
                c->body = b_render;
                c->k[0] = na;
                c->k[1] = l;
                c->k[2] = 0;
                c->k[3] = 1;
            }
        for (int l = 0; l < 3; l++) {
            snprintf(v, sizeof v, "1 color rgba8 + depth, %s/store, +draw(3, half the target)", ln[l]);
            Case *c = add("vkCmdBeginRendering+End", v, "trivial", 1);
            c->setup = s_gfx_out;
            c->teardown = t_none;
            c->pl[0] = G[0][0][0];
            grid(c, 3, 0);
            c->body = b_render;
            c->k[0] = 1;
            c->k[1] = l;
            c->k[3] = 1;
            c->then = 1;
            c->then_n = 3;
        }
    }

    /* --- compound: draws with the pipeline they run --- */
    {
        static const uint32_t verts[] = {3, 3072, 98304, 1048575};
        for (int f = 0; f < 3; f++)
            for (int bl = 0; bl < 2; bl++)
                for (int d = 0; d < 2; d++)
                    for (size_t vi = 0; vi < COUNT(verts); vi++)
                        for (int pt = 0; pt < 2; pt++) {
                            char pn[48];
                            snprintf(pn, sizeof pn, "%s, blend %s, depth %s", fsname[f], bl ? "on" : "off",
                                     d ? "on" : "off");
                            snprintf(v, sizeof v, "%u vertices, %s", verts[vi],
                                     pt ? "1px (vertex-bound)" : "half the 1024x1024 target");
                            Case *c = add("vkCmdDraw", v, pn, verts[vi]);
                            c->setup = s_pass;
                            c->teardown = t_pass;
                            c->pl[0] = G[f][bl][d];
                            grid(c, verts[vi], pt);
                            c->body = b_draw;
                            c->k[0] = (int)verts[vi];
                        }
        /* the other draw commands, trivial pipeline */
        static const char *dn[4] = {"vkCmdDraw", "vkCmdDrawIndexed", "vkCmdDrawIndirect", "vkCmdDrawIndexedIndirect"};
        for (int m = 1; m < 4; m++)
            for (int pt = 0; pt < 2; pt++) {
                uint32_t vv = m >= 2 ? 3 : (pt ? 3 : 98304);
                for (int cnt = 1; cnt <= (m >= 2 ? 64 : 1); cnt *= 4) {
                    if (m >= 2)
                        snprintf(v, sizeof v, "drawCount %d, 3 vertices each, %s", cnt,
                                 pt ? "1px" : "half the target");
                    else
                        snprintf(v, sizeof v, "%u vertices, %s", vv, pt ? "1px" : "half the target");
                    Case *c = add(dn[m], v, "trivial, blend off, depth off", vv);
                    c->setup = s_pass;
                    c->teardown = t_pass;
                    c->pl[0] = G[0][0][0];
                    grid(c, vv, pt);
                    c->body = b_draw;
                    c->k[0] = (int)vv;
                    c->k[1] = m;
                    c->k[2] = cnt;
                }
            }
        /* dispatches */
        static const uint32_t groups[] = {1, 64, 1024, 16384};
        for (int f = 0; f < 3; f++)
            for (size_t gi = 0; gi < COUNT(groups); gi++) {
                snprintf(v, sizeof v, "%u groups of 64", groups[gi]);
                Case *c = add("vkCmdDispatch", v, fsname[f], groups[gi]);
                c->setup = s_comp;
                c->teardown = t_none;
                c->pl[0] = Cp[f];
                c->body = b_dispatch;
                c->k[0] = (int)groups[gi];
            }
        Case *c = add("vkCmdDispatchIndirect", "64 groups of 64", "trivial", 64);
        c->setup = s_comp;
        c->teardown = t_none;
        c->pl[0] = Cp[0];
        c->body = b_dispatch;
        c->k[1] = 1;
    }

    /* --- pairs and fused forms --- */
    {
        /* barrier + copy, and a reorder: copy A; barrier; copy B; barrier against copy A; copy B; barrier */
        static const uint64_t ps[] = {64, 4096, 262144, 4 * MiB};
        for (size_t i = 0; i < COUNT(ps); i++) {
            szname(ps[i], sz, sizeof sz);
            snprintf(v, sizeof v, "copy %s (part)", sz);
            const Case *ca = copy_case(v, ps[i], 0, 0, 0, 1);
            const Case *cbb = copy_case(v, ps[i], 0, 0, ps[i], 1);
            const Case *bt = barrier_case("transfer->transfer (part)", m_tt, 0, 1);
            snprintf(v, sizeof v, "copy %s; barrier transfer->transfer", sz);
            seq("pair barrier+copy", v, ca, bt, NULL, NULL)->size = ps[i];
            snprintf(v, sizeof v, "copy %s; copy %s (two calls, disjoint)", sz, sz);
            snprintf(copy_case(v, ps[i], 0, 1, 0, 0)->cmd, 64, "pair copy+copy");
            snprintf(v, sizeof v, "copy %s; copy %s (one call, two regions)", sz, sz);
            snprintf(copy_case(v, ps[i], 0, 2, 0, 0)->cmd, 64, "pair copy+copy");
            snprintf(v, sizeof v, "copy A %s; barrier; copy B %s; barrier", sz, sz);
            seq("reorder copies", v, ca, bt, cbb, bt)->size = ps[i];
            snprintf(v, sizeof v, "copy A %s; copy B %s; barrier", sz, sz);
            seq("reorder copies", v, ca, cbb, bt, NULL)->size = ps[i];
            snprintf(v, sizeof v, "copy %s; barrier t->t; barrier color->fragment (two calls)", sz);
            Case *two = barrier_case("two (part)", m_tt, 0, 1);
            two->mb[1] = m_cf;
            two->nmb = 2;
            two->k[0] = 1;
            Case *one = barrier_case("merged (part)", m_tt, 0, 1);
            one->mb[1] = m_cf;
            one->nmb = 2;
            seq("pair barrier+barrier", v, ca, two, NULL, NULL)->size = ps[i];
            snprintf(v, sizeof v, "copy %s; one barrier with both (merged)", sz);
            seq("pair barrier+barrier", v, ca, one, NULL, NULL)->size = ps[i];
        }
        Case *two = barrier_case("idle: barrier t->t; barrier color->fragment (two calls)", m_tt, 0, 0);
        snprintf(two->cmd, sizeof two->cmd, "pair barrier+barrier");
        two->mb[1] = m_cf;
        two->nmb = 2;
        two->k[0] = 1;
        Case *one = barrier_case("idle: one barrier with both (merged)", m_tt, 0, 0);
        snprintf(one->cmd, sizeof one->cmd, "pair barrier+barrier");
        one->mb[1] = m_cf;
        one->nmb = 2;

        /* clear + draw on rt[0], a trivial triangle over half the target */
        static const char *cn[6] = {"clear-image + barriers + pass(load) + draw", "pass(load op clear) + draw",
                                    "pass(load) + vkCmdClearAttachments + draw", "pass(load) + draw",
                                    "pass(dontcare) + draw", "pass(load op clear), no draw"};
        for (int m = 0; m < 6; m++) {
            Case *c = add("pair clear+draw", cn[m], "trivial", 1024 * 1024);
            c->setup = s_gfx_out;
            c->teardown = t_none;
            c->pl[0] = G[0][0][0];
            grid(c, 3, 0);
            c->body = b_cleardraw;
            c->k[0] = m;
        }
    }
}

int main(int argc, char **argv)
{
    const char *out = "results";
    int validate = 0;
    for (int i = 1; i < argc; i++) {
        if (!strcmp(argv[i], "--out") && i + 1 < argc)
            out = argv[++i];
        else if (!strcmp(argv[i], "--only") && i + 1 < argc)
            only = argv[++i];
        else if (!strcmp(argv[i], "--quick")) {
            RUNS = 3;
            NMAX = 16;
        } else if (!strcmp(argv[i], "--runs") && i + 1 < argc)
            RUNS = atoi(argv[++i]);
        else if (!strcmp(argv[i], "--seed") && i + 1 < argc)
            seed = (unsigned)strtoul(argv[++i], NULL, 10);
        else if (!strcmp(argv[i], "--validate"))
            validate = 1;
        else {
            fprintf(stderr,
                    "usage: vkcost [--out DIR] [--only SUBSTRING] [--quick] [--runs N] [--seed N] [--validate]\n");
            return 2;
        }
    }
    if (RUNS > 63)
        RUNS = 63;
    char path[512];
    snprintf(path, sizeof path, "%s/device.txt", out);
    devinfo = fopen(path, "w");
    snprintf(path, sizeof path, "%s/vkcost.csv", out);
    csv = fopen(path, "w");
    if (!devinfo || !csv) {
        fprintf(stderr, "cannot write to %s\n", out);
        return 1;
    }
    fprintf(csv, "command,variant,size,pipeline,metric,n,median_ns,p5_ns,p95_ns,runs\n");
    init(validate);
    fclose(devinfo);
    build_cases();

    /* warm the clocks: 2 s of heavy dispatches */
    double t0 = now_ns();
    while (now_ns() - t0 < 2e9) {
        begin_cb();
        p_vkCmdBindDescriptorSets(cb, VK_PIPELINE_BIND_POINT_COMPUTE, PL, 0, 1, &setA[0], 0, NULL);
        p_vkCmdBindPipeline(cb, VK_PIPELINE_BIND_POINT_COMPUTE, Cp[2]);
        for (int i = 0; i < 64; i++)
            p_vkCmdDispatch(cb, 16384, 1, 1);
        CK(p_vkEndCommandBuffer(cb));
        submit_wait(cb);
    }

    static int order[COUNT(cases)];
    for (int i = 0; i < ncases; i++)
        order[i] = i;
    uint32_t r = seed;
    for (int i = ncases - 1; seed && i > 0; i--) { /* Fisher-Yates with a 32-bit LCG (Numerical Recipes) */
        r = r * 1664525u + 1013904223u;
        int j = (int)(((uint64_t)r * (uint64_t)(i + 1)) >> 32), t = order[i];
        order[i] = order[j];
        order[j] = t;
    }
    int done = 0;
    for (int oi = 0; oi < ncases; oi++) {
        const Case *c = &cases[order[oi]];
        if (c->hidden)
            continue;
        if (only && !strstr(c->cmd, only) && !strstr(c->var, only) && !strstr(c->pipe, only))
            continue;
        measure(c);
        done++;
    }
    cpu_cases();
    fprintf(stderr, "%d GPU cases\n", done);
    fclose(csv);
    vkDeviceWaitIdle(dev);
    return 0;
}
