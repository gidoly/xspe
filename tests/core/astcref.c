/* SPDX-License-Identifier: GPL-3.0-or-later
   Copyright 2026 the ScarletNX contributors
   Reference ASTC LDR decoder output from ScarletNX (tests/support/astc.c), for core_astc_scarletnx:
   prints the exact same blocks and lines as tests/core/astc.lisp. */
#include <inttypes.h>
#include <stdio.h>
#include <string.h>
#include "astc.h"

static u32 seed = 67890;
static u32 rnd(void) {
    seed = seed * 1664525u + 1013904223u;
    return seed;
}

static void put_le32(u8* p, u32 v) {
    p[0] = (u8)v;
    p[1] = (u8)(v >> 8);
    p[2] = (u8)(v >> 16);
    p[3] = (u8)(v >> 24);
}

static u32 px_at(const u8* dst, u32 bw, u32 x, u32 y) {
    const u8* px = dst + (y * bw + x) * 4;
    return (u32)px[0] | ((u32)px[1] << 8) | ((u32)px[2] << 16) | ((u32)px[3] << 24);
}

static void print_astc_samples(const char* tag, u32 w0, u32 w1, u32 w2, u32 w3, u32 bw, u32 bh, int srgb, int full) {
    u8 src[16], dst[12 * 12 * 4];
    put_le32(src + 0, w0);
    put_le32(src + 4, w1);
    put_le32(src + 8, w2);
    put_le32(src + 12, w3);
    memset(dst, 0, sizeof dst);
    astc_decode_image(src, bw, bh, bw, bh, dst, srgb);
    printf("%s:", tag);
    if (full) {
        for (u32 y = 0; y < bh; y++)
            for (u32 x = 0; x < bw; x++) printf(" %08" PRIX32, px_at(dst, bw, x, y));
    } else {
        u32 pts[4][2] = {{0, 0}, {bw - 1, 0}, {bw / 2, bh / 2}, {bw - 1, bh - 1}};
        for (int i = 0; i < 4; i++) printf(" %08" PRIX32, px_at(dst, bw, pts[i][0], pts[i][1]));
    }
    printf("\n");
}

int main(void) {
    static const u32 footprints[14][2] = {
        {4, 4}, {5, 4}, {5, 5}, {6, 5}, {6, 6}, {8, 5}, {8, 6},
        {8, 8}, {10, 5}, {10, 6}, {10, 8}, {10, 10}, {12, 10}, {12, 12},
    };
    char tag[64];

    /* 1. Void extent and non-void block infill across all 14 footprints */
    {
        u32 ve_w0 = 0xFFFFFDFCu, ve_w1 = 0xFFFFFFFFu;
        u32 ve_w2 = 0x00FFu | (0x4080u << 16), ve_w3 = 0xFFFFu | (0x8000u << 16);
        u32 cem0_w0 = 0x42u | (0x20u << 17) | (0xE0u << 25);
        u32 cem0_w1 = 0xE0u >> 7;
        for (int i = 0; i < 14; i++) {
            u32 bw = footprints[i][0], bh = footprints[i][1];
            snprintf(tag, sizeof tag, "ve-%" PRIu32 "x%" PRIu32 "-unorm", bw, bh);
            print_astc_samples(tag, ve_w0, ve_w1, ve_w2, ve_w3, bw, bh, 0, 0);
            snprintf(tag, sizeof tag, "ve-%" PRIu32 "x%" PRIu32 "-srgb", bw, bh);
            print_astc_samples(tag, ve_w0, ve_w1, ve_w2, ve_w3, bw, bh, 1, 0);
            snprintf(tag, sizeof tag, "fill-%" PRIu32 "x%" PRIu32, bw, bh);
            print_astc_samples(tag, cem0_w0, cem0_w1, 0x55AA33CCu, 0xF0F00F0Fu, bw, bh, 0, 0);
        }
    }

    /* 2. Error cases */
    print_astc_samples("err-hdr-ve", 0xFFFFFFFCu, 0xFFFFFFFFu, 0, 0, 4, 4, 0, 1);
    print_astc_samples("err-bad-ve", 0x00000DFCu, 0, 0, 0, 4, 4, 0, 1);
    print_astc_samples("err-bad-mode", 0, 0, 0, 0, 4, 4, 0, 1);
    print_astc_samples("err-hdr-cem", 0x42u | (2u << 13), 0, 0, 0, 4, 4, 0, 1);

    /* 3. CEM 0, 8, 12, 2-partition, dual-plane */
    {
        u32 c0_w0 = 0x42u | (0x20u << 17) | (0xE0u << 25), c0_w1 = 0xE0u >> 7;
        print_astc_samples("cem0-w0", c0_w0, c0_w1, 0, 0, 4, 4, 0, 1);
        print_astc_samples("cem0-w64", c0_w0, c0_w1, 0, 0xFFFFFFFFu, 4, 4, 0, 1);
        print_astc_samples("cem0-srgb", c0_w0, c0_w1, 0x12345678u, 0x9ABCDEF0u, 4, 4, 1, 1);
    }
    {
        u32 w0 = 0x42u | (8u << 13) | (10u << 17) | (200u << 25);
        u32 w1 = (200u >> 7) | (20u << 1) | (180u << 9) | (30u << 17) | (160u << 25);
        u32 w2 = 160u >> 7;
        print_astc_samples("cem8", w0, w1, w2, 0xA55A3C3Cu, 4, 4, 0, 1);
    }
    {
        u32 w0 = 0x42u | (12u << 13) | (16u << 17) | (240u << 25);
        u32 w1 = (240u >> 7) | (32u << 1) | (224u << 9) | (48u << 17) | (208u << 25);
        u32 w2 = (208u >> 7) | (64u << 1) | (192u << 9);
        print_astc_samples("cem12", w0, w1, w2, 0x11223344u, 4, 4, 0, 1);
    }
    print_astc_samples("part2", 0x42u | (1u << 11) | (42u << 13), 0xE0C04020u, 0x109030B0u, 0x78563412u, 4, 4, 0, 1);
    print_astc_samples("dual", 0x402u | (8u << 13) | (0x55u << 17), 0x8844CC22u, 0x0F0F0F0Fu, 0xCAFEBABEu, 4, 4, 0, 1);

    /* 4. PRNG blocks */
    {
        static const u32 fps[4][2] = {{4, 4}, {6, 5}, {8, 8}, {12, 12}};
        for (int i = 0; i < 4; i++) {
            u32 bw = fps[i][0], bh = fps[i][1];
            for (int k = 0; k < 2; k++) {
                u32 w0 = (rnd() & 0xFFFFF800u) | 0x42u, w1 = rnd(), w2 = rnd(), w3 = rnd();
                snprintf(tag, sizeof tag, "rnd-%" PRIu32 "x%" PRIu32 "-%d", bw, bh, k);
                print_astc_samples(tag, w0, w1, w2, w3, bw, bh, k % 2, bw == 4);
            }
        }
    }
    return 0;
}
