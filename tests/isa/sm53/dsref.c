/* SPDX-License-Identifier: GPL-3.0-or-later
   Copyright 2026 the ScarletNX contributors
   The draw state of ScarletNX ([SCARLETNX]) for the register words of tests/isa/sm53/draw3d.lisp's first draw,
   for the test maxwell_draw3d_scarletnx. ScarletNX's src/nx/gpu/maxwell/draw_state.c is built in; dsref.cmake takes
   its reset_3d and gpu_color_bpp from the checkout's src/nx/gpu/gpu.c (which does not build alone) into
   reset_3d.inc and color_bpp.inc, and the words of draw3d.lisp's *CASE1* and *CASE2* into words.inc. main applies the
   words over reset_3d, as the test does over xspe's reset, and prints the lines of the test's first "state {" block
   that are not "x" lines: each field of ScarletNX's state as the abstract state's (src/core/gfx.lisp) code.

   ScarletNX keeps the viewports as the registers' scale and offset (the Vulkan renderer makes the viewport): they
   are printed as draw.lisp makes them, x = offset - scale and width = 2 scale, so this line checks the registers
   read and the depth range, not the formula. The depth target's row bytes: 4 a texel, as ScarletNX's renderer takes
   every depth format in guest memory (src/nx/gpu/vk/format.c). */
#include <inttypes.h>
#include <stdio.h>
#include <string.h>
#include "nx/gpu/maxwell/draw_state.c"
#include "color_bpp.inc"
#include "reset_3d.inc"
u64 ds_generation_next(void) { return 0; }

static const u32 words[][2] = {
#include "words.inc"
};

static u32 fbits(float f) {
    u32 u;
    memcpy(&u, &f, 4);
    return u;
}
/* the abstract state's enums (src/core/gfx.lisp): COMPARE-OP, STENCIL-OP, BLEND-OP, BLEND-FACTOR, CULL-MODE and
   POLYGON-MODE are in DS_*'s order; these differ */
static u32 index_type(u32 f) { return f == 0 ? 2 : f == 1 ? 0 : 1; } /* uint16 uint32 uint8 */
static u32 tile(u32 mem) { return ((mem >> 4) & 15) | ((mem >> 8) & 15) << 4; }

int main(void) {
    static u32 r[0x1000];
    reset_3d(r);
    for (size_t i = 0; i < sizeof words / sizeof words[0]; i++) r[words[i][0]] = words[i][1];
    DsTargets t;
    DsDynamic d;
    DsViewports v;
    DsRasterKey k;
    DsBlend b;
    DsVertexFormat f;
    DsVertexBuffers vb;
    DsIndex x;
    DsPrograms p;
    mx_draw_targets(r, &t);
    mx_draw_dynamic(r, &d);
    mx_draw_viewports(r, &v);
    mx_draw_raster_key(r, &k);
    mx_draw_blend(r, &b);
    mx_draw_vertex_format(r, &f);
    mx_draw_vertex_buffers(r, &vb);
    mx_draw_index(r, &x);
    mx_draw_programs(r, &p);

    printf("state {\nrt %" PRIu32 "\n", t.count);
    for (u32 i = 0; i < t.count; i++) {
        const DsSurf* s = &t.color[i];
        u32 linear = (s->mem >> 12) & 1;
        printf("rt %" PRIu32 " fmt %" PRIX32 " addr %" PRIX64 " pitch %" PRIu32 " layout %u tile %" PRIX32 "\n", i,
               s->format, s->gva, linear ? s->width : s->width * gpu_color_bpp(s->format), linear ? 0 : 10,
               linear ? 0 : tile(s->mem));
    }
    printf("zt fmt %" PRIX32 " addr %" PRIX64 " pitch %" PRIu32 " tile %" PRIX32 "\n",
           t.depth.gva ? t.depth.format : 0, t.depth.gva, t.depth.gva ? t.depth.width * 4 : 0,
           t.depth.gva ? tile(t.depth.mem) : 0);
    for (u32 j = 0; j < 2; j++) {
        float vx, vy, vw, vh, zn, zf;
        if (v.transform_on) {
            float sx = v.scale[j][0], sy = v.scale[j][1], sz = v.scale[j][2];
            float tx = v.translate[j][0], ty = v.translate[j][1], tz = v.translate[j][2];
            vx = tx - sx, vw = 2.0f * sx, vy = ty - sy, vh = 2.0f * sy;
            zn = d.depth_mode ? tz : tz - sz, zf = tz + sz;
            if ((v.swizzle[j] & DS_SWIZZLE_MASK) == DS_SWIZZLE_NEGATIVE_Y) vy = vy + vh, vh = 0.0f - vh;
        } else {
            vx = (float)d.clip_x, vy = (float)d.clip_y, vw = (float)d.clip_width, vh = (float)d.clip_height;
            zn = 0.0f, zf = 1.0f;
        }
        printf("vp %" PRIu32 " %" PRIX32 " %" PRIX32 " %" PRIX32 " %" PRIX32 " %" PRIX32 " %" PRIX32 "\n", j, fbits(vx),
               fbits(vy), fbits(vw), fbits(vh), fbits(zn), fbits(zf));
        u32 x0 = v.scissor_x[j] & 0xFFFF, x1 = v.scissor_x[j] >> 16, y0 = v.scissor_y[j] & 0xFFFF,
            y1 = v.scissor_y[j] >> 16;
        if (v.scissor_on >> j & 1)
            printf("sc %" PRIu32 " %" PRIu32 " %" PRIu32 " %" PRIu32 " %" PRIu32 "\n", j, x0, y0, x1 > x0 ? x1 - x0 : 0,
                   y1 > y0 ? y1 - y0 : 0);
        else
            printf("sc %" PRIu32 " 0 0 65536 65536\n", j);
    }
    u32 flip = (d.window_origin & DS_ORIGIN_FLIP_Y) != 0;
    printf("rs discard %u clamp %u clip %u cull %u front %u poly %u line %" PRIX32 " prov %u neg1 %u origin %u %" PRIu32
           "\n",
           d.discard, k.depth_clamp, !k.depth_no_clip, d.cull, d.front_cw ^ flip, k.polygon, fbits(d.line_width),
           k.provoking_last, !d.depth_mode, d.window_origin & DS_ORIGIN_LOWER_LEFT, d.clip_height);
    /* the bias of the front faces' polygon mode: bit 0 points, 1 lines, 2 filled */
    u32 bias = k.polygon == DS_POLYGON_POINT ? d.bias_on & 1 : k.polygon == DS_POLYGON_LINE ? d.bias_on >> 1 & 1
                                                                                             : d.bias_on >> 2 & 1;
    printf("rs bias %" PRIu32 " %" PRIX32 " %" PRIX32 " %" PRIX32 " samples %" PRIu32 " mask %" PRIX32
           " a2c %u a2o %u\n",
           bias, fbits(d.bias_units), fbits(d.bias_slope), fbits(d.bias_clamp), ds_msaa_samples(t.msaa), k.sample_mask,
           k.alpha_to_coverage, k.alpha_to_one);
    printf("ds test %u write %u cmp %u alpha %u %u %" PRIX32 "\n", d.depth_test, d.depth_write, d.depth_cmp,
           d.alpha_test, d.alpha_func, fbits(d.alpha_ref));
    printf("st %u", d.stencil_test);
    for (int i = 0; i < 2; i++)
        printf(" | %u %u %u %u %" PRIX32 " %" PRIX32 " %" PRIX32, d.face[i].fail, d.face[i].zfail, d.face[i].pass,
               d.face[i].cmp, d.face[i].ref, d.face[i].cmask, d.face[i].wmask);
    printf("\n");
    for (u32 i = 0; i < 3; i++)
        printf("bl %" PRIu32 " %u %u %u %u %u %u %u mask %X\n", i, b.en[i], b.cop[i], b.sc[i], b.dc[i], b.aop[i],
               b.sa[i], b.da[i], b.mask[i]);
    printf("bl const %" PRIX32 " %" PRIX32 " %" PRIX32 " %" PRIX32 " logic %u %u\n", fbits(d.blend_const[0]),
           fbits(d.blend_const[1]), fbits(d.blend_const[2]), fbits(d.blend_const[3]), b.logic_op != 0,
           b.logic_op ? b.logic_op - 1 : 0);
    u32 top = 0;
    for (u32 s = 0; s < DS_STREAMS; s++)
        if (f.stream_on >> s & 1) top = s + 1;
    printf("vx %" PRIu32, top);
    for (u32 s = 0; s < 2; s++) {
        u32 on = f.stream_on >> s & 1;
        printf(" | %u %" PRIu32 " %" PRIu32 " %" PRIX64 " %" PRIu64, on ? f.stride[s] : 0, f.instanced >> s & 1,
               f.divisor[s], on ? vb.addr[s] : 0, on ? vb.size[s] : 0);
    }
    for (u32 i = 0; i < 3; i++)
        printf(" | %" PRIu32 " %u %" PRIX32 " %u", (f.constant >> i & 1) ^ 1, f.stream[i],
               f.size[i] + (f.type[i] << 6) + ((f.bgra >> i & 1) << 9), f.offset[i]);
    printf("\n");
    printf("ix %" PRIX64 " %" PRIu64 " %" PRIu32 " restart %" PRIu32 " %" PRIX32 " patch %" PRIu32 "\n", x.addr,
           x.end >= x.addr ? x.end - x.addr + 1 : 0, index_type(x.format), x.restart, x.restart_index,
           k.patch_vertices);
    printf("pg %" PRIX64 " %" PRIX64 "\n}\n", p.on >> 1 & 1 ? p.code[1] : 0, p.on >> 5 & 1 ? p.code[5] : 0);
    return 0;
}
