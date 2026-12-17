/* SPDX-License-Identifier: GPL-3.0-or-later
   Copyright 2026 the ScarletNX contributors
   The 2D blits of tests/isa/sm53/blit2d.lisp through ScarletNX ([SCARLETNX]), for the test
   maxwell_blit2d_scarletnx. f2ref.cmake takes ScarletNX's src/nx/gpu/maxwell/fermi2d.c without its includes into
   fermi2d.inc (its engines_int.h needs a build's generated settings; its gpu_packed_va is taken alone), bl_x, bl_yz,
   bl_offset and gpu_color_bpp from src/nx/gpu/gpu.c (which does not build alone) into gpu_part.inc, and the cases of
   blit2d.lisp into cases.inc.
   The renderer's blit from memory is ScarletNX's CPU reference, tests/support/fermi2d_ref.c's blit_mem_ref, on a
   flat guest memory of 1 MiB at GPU address 0. main writes the sources that blit2d.lisp writes, runs each case's
   words through fermi2d_method and prints the words that the Lisp test prints before its "kit:" line. */
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "nx/gpu/gpu.h"
#include "nx/gpu/maxwell/fermi2d_regs.h"
#include "nx/gpu/maxwell/gob.h"
#include "nx/gpu/renderer.h"
#include "nx/gpu/texture/blocklinear.h"

#define SNX_ZONE(z, name)        (void)0
#define SNX_ZONE_VALUE(z, v)     (void)0
#define WARN_LIMIT(n, ...)       (void)0
#define LOG_LIMIT(n, ...)        (void)0

int g_gob_native;
static u8 mem[1u << 20];
void gmem_read_raw(u64 gva, void* dst, u64 size) {
    if (gva + size <= sizeof mem) memcpy(dst, mem + gva, size);
}
void gmem_write_raw(u64 gva, const void* src, u64 size) {
    if (gva + size <= sizeof mem) memcpy(mem + gva, src, size);
}
#include "gpu_part.inc"

/* the renderer: its blit from memory is the CPU reference; no image blit takes a blit */
void blit_mem_ref(const GpuBlit* b);
static int blit_mem(const GpuBlit* b) {
    blit_mem_ref(b);
    return 1;
}
static Renderer renderer = {.blit_mem = blit_mem};
const Renderer* g_renderer = &renderer;
int g_renderer_up = 1;
const Renderer* gpu_renderer_now_at(const char* file, int line) {
    (void)file, (void)line;
    return &renderer;
}
int r3d_blit(const Surf2D* s, const Surf2D* d, int dx, int dy, int dw, int dh, double sx, double sy, double sdx,
             double sdy) {
    (void)s, (void)d, (void)dx, (void)dy, (void)dw, (void)dh, (void)sx, (void)sy, (void)sdx, (void)sdy;
    return 0;
}

#include "fermi2d.inc"

/* each case: its dump's address and words, then its (method, value) pairs to the end mark */
#define END 0xFFFFFFFFu
static const u32 cases[] = {
#include "cases.inc"
};
static const u32 floats[16] = {0x3F800000, 0xBF000000, 0x3EAAAAAB, 0x477FE000, 0x47800000, 0x33800000,
                               0x33000000, 0x387FC000, 0x7F800000, 0xC2F6E979, 0x3DCCCCCD, 0x40490FDB,
                               0x00000001, 0x80000000, 0x3F7FF000, 0x3F801000};

int main(void) {
    static GpuChannel ch;
    for (u32 i = 0; i < 16384; i++) mem[0x10000 + i] = (u8)(i * 37 + 11);
    for (u32 k = 0; k < 256; k++) memcpy(mem + 0x20000 + 4 * k, &floats[k % 16], 4);
    size_t at = 0, n = sizeof cases / sizeof cases[0];
    for (u32 c = 1; at < n; c++) {
        u32 addr = cases[at], words = cases[at + 1];
        for (at += 2; cases[at] != END; at += 2) fermi2d_method(&ch, cases[at], cases[at + 1]);
        at++;
        printf("case %" PRIu32 ":", c);
        for (u32 k = 0; k < words; k++) {
            u32 v;
            memcpy(&v, mem + addr + 4 * k, 4);
            printf("%s %08" PRIX32, k % 8 ? "" : "\n", v);
        }
        printf("\n");
    }
    return 0;
}
