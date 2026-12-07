/* SPDX-License-Identifier: GPL-3.0-or-later
   Copyright 2026 the ScarletNX contributors
   Reference BC4..BC7 decoder output from ScarletNX (tests/support/bcn.c), for core_bcn_scarletnx:
   prints the exact same blocks and lines as tests/core/bcn.lisp. */
#include <inttypes.h>
#include <stdio.h>
#include <string.h>
#include "bcn.h"

static u32 seed = 12345;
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

static void print_blk(const char* tag, int kind, u32 w0, u32 w1, u32 w2, u32 w3, int bits) {
    u8 src[16], dst[16 * 8];
    put_le32(src + 0, w0);
    put_le32(src + 4, w1);
    put_le32(src + 8, w2);
    put_le32(src + 12, w3);
    memset(dst, 0, sizeof dst);
    bcn_decode_image_spec(src, 4, 4, kind, dst);
    printf("%s:", tag);
    for (int i = 0; i < 16; i++) {
        const u8* px = dst + i * (bits / 8);
        if (bits == 16) {
            u16 v = (u16)px[0] | ((u16)px[1] << 8);
            printf(" %04X", v);
        } else if (bits == 32) {
            u32 v = (u32)px[0] | ((u32)px[1] << 8) | ((u32)px[2] << 16) | ((u32)px[3] << 24);
            printf(" %08" PRIX32, v);
        } else {
            u64 v = 0;
            for (int b = 7; b >= 0; b--) v = (v << 8) | px[b];
            printf(" %016" PRIX64, v);
        }
    }
    printf("\n");
}

int main(void) {
    char tag[64];
    u64 idx = 0;
    for (int i = 0; i < 16; i++) idx += (u64)(i % 8) << (3 * i);

    /* BC4 UNORM */
    {
        u64 a = 200ull | (100ull << 8) | (idx << 16);
        print_blk("bc4u-8val", BCN_BC4, (u32)a, (u32)(a >> 32), 0, 0, 16);
        a = 50ull | (150ull << 8) | (idx << 16);
        print_blk("bc4u-6val", BCN_BC4, (u32)a, (u32)(a >> 32), 0, 0, 16);
        for (int k = 0; k < 4; k++) {
            snprintf(tag, sizeof tag, "bc4u-rnd-%d", k);
            u32 w0 = rnd(), w1 = rnd();
            print_blk(tag, BCN_BC4, w0, w1, 0, 0, 16);
        }
    }

    /* BC4 SNORM */
    {
        u64 a = 0x80ull | (0x7Full << 8) | (idx << 16);
        print_blk("bc4s-6val", BCN_BC4_SNORM, (u32)a, (u32)(a >> 32), 0, 0, 16);
        a = 0x7Full | (idx << 16);
        print_blk("bc4s-8val", BCN_BC4_SNORM, (u32)a, (u32)(a >> 32), 0, 0, 16);
        for (int k = 0; k < 4; k++) {
            snprintf(tag, sizeof tag, "bc4s-rnd-%d", k);
            u32 w0 = rnd(), w1 = rnd();
            print_blk(tag, BCN_BC4_SNORM, w0, w1, 0, 0, 16);
        }
    }

    /* BC5 UNORM & SNORM */
    print_blk("bc5u-edge", BCN_BC5, 0x000000FFu, 0, 0x0000FF00u, 0, 32);
    for (int k = 0; k < 4; k++) {
        snprintf(tag, sizeof tag, "bc5u-rnd-%d", k);
        u32 w0 = rnd(), w1 = rnd(), w2 = rnd(), w3 = rnd();
        print_blk(tag, BCN_BC5, w0, w1, w2, w3, 32);
    }
    print_blk("bc5s-edge", BCN_BC5_SNORM, 0x00000080u, 0, 0x0000007Fu, 0, 32);
    for (int k = 0; k < 4; k++) {
        snprintf(tag, sizeof tag, "bc5s-rnd-%d", k);
        u32 w0 = rnd(), w1 = rnd(), w2 = rnd(), w3 = rnd();
        print_blk(tag, BCN_BC5_SNORM, w0, w1, w2, w3, 32);
    }

    /* BC6H UF16 & SF16 */
    {
        u32 m11_w0 = 3u, m11_w1 = (0x3FFu << 3) | (0x200u << 13), m11_w2 = 15u << 4, m11_w3 = 0u;
        u32 m11s_w0 = 3u | (0x201u << 5);
        print_blk("bc6u-m11", BCN_BC6H_UF, m11_w0, m11_w1, m11_w2, m11_w3, 64);
        print_blk("bc6s-m11", BCN_BC6H_SF, m11s_w0, 0, 0, 0, 64);
        print_blk("bc6u-res", BCN_BC6H_UF, 0x1Fu, 0, 0, 0, 64);
        static const u32 modes[14] = {0, 1, 2, 6, 10, 14, 18, 22, 26, 30, 3, 7, 11, 15};
        for (int i = 0; i < 14; i++) {
            u32 m = modes[i];
            u32 mask = m < 2 ? 3u : 31u;
            u32 w0 = (rnd() & ~mask) | m, w1 = rnd(), w2 = rnd(), w3 = rnd();
            snprintf(tag, sizeof tag, "bc6u-mode-%" PRIu32, m);
            print_blk(tag, BCN_BC6H_UF, w0, w1, w2, w3, 64);
            snprintf(tag, sizeof tag, "bc6s-mode-%" PRIu32, m);
            print_blk(tag, BCN_BC6H_SF, w0, w1, w2, w3, 64);
        }
    }

    /* BC7 */
    {
        u32 m6_w0 = 0x40u | (127u << 7) | (127u << 28);
        u32 m6_w1 = (127u >> 4) | (127u << 10) | (127u << 17) | (127u << 24) | (1u << 31);
        u32 m6_w2 = 15u << 4;
        print_blk("bc7-m6", BCN_BC7, m6_w0, m6_w1, m6_w2, 0, 32);
        print_blk("bc7-invalid", BCN_BC7, 0, 0xFFFFFFFFu, 0xFFFFFFFFu, 0xFFFFFFFFu, 32);
        for (int m = 0; m < 8; m++) {
            for (int k = 0; k < 2; k++) {
                u32 w0 = (rnd() & ~0xFFu) | (1u << m), w1 = rnd(), w2 = rnd(), w3 = rnd();
                snprintf(tag, sizeof tag, "bc7-m%d-%d", m, k);
                print_blk(tag, BCN_BC7, w0, w1, w2, w3, 32);
            }
        }
    }
    return 0;
}
