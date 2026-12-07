/* SPDX-License-Identifier: GPL-3.0-or-later
   Copyright 2026 the ScarletNX contributors
   The block linear offsets of ScarletNX ([SCARLETNX]), for the test maxwell_blocklinear_scarletnx: the GOB's offsets
   and block sizes from its src/nx/gpu/texture/blocklinear.h, included from the checkout, and bl_x, bl_yz and
   bl_offset as its src/nx/gpu/gpu.c composes them (copied: gpu.c does not build alone; dma_ref.c and fermi2d_ref.c
   in its tests/support call them). Ported from Eden (src/video_core/textures/decoders.h, decoders.cpp):
   SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
   SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project
   It prints the lines tests/isa/maxwell/blocklin.lisp prints, for the same cases. */
#include <inttypes.h>
#include <stdio.h>
#include "nx/gpu/texture/blocklinear.h"

#ifndef GOB_NATIVE
#define GOB_NATIVE 0
#endif
int g_gob_native = GOB_NATIVE;

static u64 bl_x(u32 x, u32 bh, u32 bd) {
    return ((u64)(x >> GOB_SIZE_X_SHIFT) << (GOB_SIZE_SHIFT + bh + bd)) + gob_x_offset(x);
}
static u64 bl_yz(u32 y, u32 z, u32 wb, u32 h, u32 bh, u32 bd) {
    u64 gobs_x = bl_gobs_x(wb), gy = y >> GOB_SIZE_Y_SHIFT;
    u64 rows = bl_block_rows(h, bh);
    u64 block = bl_block_size(bh, bd);
    u64 in_block = ((((u64)z & ((1u << bd) - 1)) << bh) + (gy & ((1u << bh) - 1))) << GOB_SIZE_SHIFT;
    return (((u64)(z >> bd) * rows + (gy >> bh)) * gobs_x) * block + in_block + gob_y_offset(y);
}
static u64 bl_offset(u32 x_bytes, u32 y, u32 z, u32 width_bytes, u32 height, u32 bh_log2, u32 bd_log2) {
    return bl_x(x_bytes, bh_log2, bd_log2) + bl_yz(y, z, width_bytes, height, bh_log2, bd_log2);
}

/* the cases: a 32-bit LCG (Numerical Recipes' constants), the same in the Lisp test */
static u32 seed = 12345;
static u32 rnd(u32 n) {
    seed = seed * 1664525u + 1013904223u;
    return (seed >> 8) % n;
}

int main(void) {
    u32 i, x, y;
    printf("gob x:");
    for (x = 0; x < 64; x++) printf(" %" PRIu32, gob_x_offset(x));
    printf("\ngob y:");
    for (y = 0; y < 8; y++) printf(" %" PRIu32, gob_y_offset(y));
    printf("\n");
    for (i = 0; i < 400; i++) {
        u32 big = i >= 300; /* the last 100: surfaces past 4 GiB */
        u32 wb = 1 + rnd(big ? 1u << 20 : 4096), h = 1 + rnd(big ? 1u << 14 : 2048), d = 1 + rnd(big ? 64 : 16);
        u32 bh = rnd(6), bd = rnd(6);
        u32 px = rnd(wb), py = rnd(h), pz = rnd(d);
        u64 slabs = ((u64)d + (1u << bd) - 1) >> bd;
        printf("%" PRIu32 " %" PRIu32 " %" PRIu32 " %" PRIu32 " %" PRIu32 " at %" PRIu32 " %" PRIu32 " %" PRIu32
               ": %" PRIu64 " of %" PRIu64 "\n",
               wb, h, d, bh, bd, px, py, pz, bl_offset(px, py, pz, wb, h, bh, bd),
               bl_gobs_x(wb) * bl_block_rows(h, bh) * bl_block_size(bh, bd) * slabs);
    }
    return 0;
}
