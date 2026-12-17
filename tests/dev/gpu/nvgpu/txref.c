/* SPDX-License-Identifier: GPL-3.0-or-later
   Copyright 2026 the ScarletNX contributors
   The texture headers and samplers of tests/isa/sm53/tic.lisp through ScarletNX ([SCARLETNX]), for the test
   maxwell_tex_scarletnx: its src/nx/gpu/texture/descriptor.h is included, and txref.cmake writes tic.lisp's
   *DESCRIPTORS* (16 words an entry: a header, then a sampler) into case.inc. main prints tic_decode's and
   tsc_decode's fields as the Lisp test prints them before "kit:". */
#include <inttypes.h>
#include <stdio.h>
#include "nx/gpu/texture/descriptor.h"

static const u32 words[] = {
#include "case.inc"
};

int main(void) {
    for (size_t at = 0; at + 16 <= sizeof words / sizeof words[0]; at += 16) {
        TicFields t;
        TscFields s;
        tic_decode(words + at, &t);
        tsc_decode(words + at + 8, &s);
        printf("tic address %" PRIX64 " header %" PRIu32 " width %" PRIu32 " height %" PRIu32 " depth %" PRIu32
               " type %" PRIu32 " srgb %" PRIu32 " levels %" PRIu32 " bh %" PRIu32 " bd %" PRIu32 " pitch %" PRIu32
               " msaa %" PRIu32 " view %" PRIu32 " %" PRIu32 "\n",
               t.address, t.header, t.width, t.height, t.depth, t.type, t.srgb, t.levels, t.block_h, t.block_d,
               t.pitch, t.msaa, t.base_level, t.max_level);
        printf("tsc wrap %" PRIu32 " %" PRIu32 " %" PRIu32 " compare %" PRIu32 " %" PRIu32 " aniso %" PRIu32
               " mag %" PRIu32 " min %" PRIu32 " mip %" PRIu32 " red %" PRIu32 " bias %" PRId32 " lod %" PRIu32
               " %" PRIu32 " border %" PRIX32 " %" PRIX32 " %" PRIX32 " %" PRIX32 "\n",
               s.wrap_u, s.wrap_v, s.wrap_p, s.compare, s.compare_op, s.anisotropy, s.mag, s.min, s.mip, s.reduction,
               s.lod_bias, s.min_lod, s.max_lod, s.border[0], s.border[1], s.border[2], s.border[3]);
    }
    return 0;
}
