/* SPDX-License-Identifier: GPL-3.0-or-later
   Copyright 2026 the ScarletNX contributors
   The compute launch of tests/isa/sm53/launch.lisp through ScarletNX ([SCARLETNX]), for the test
   maxwell_launch_scarletnx: its src/nx/gpu/maxwell/draw_state.c is built in, and cxref.cmake writes launch.lisp's
   *QMD* (word, value) and *REGS* (method, value) into case.inc. main takes the code's address from the registers as
   compute.c's launch does, calls mx_dispatch_state and prints the lines that the Lisp test prints before "kit:". */
#include <inttypes.h>
#include <stdio.h>
#include "nx/gpu/maxwell/draw_state.c"
u64 ds_generation_next(void) { return 0; }

#define END 0xFFFFFFFFu
static const u32 words[] = {
#include "case.inc"
};

int main(void) {
    static u32 q[KEPLER_COMPUTE_QMD_WORDS], r[0x1000];
    size_t at = 0;
    for (; words[at] != END; at += 2) q[words[at]] = words[at + 1];
    for (at++; words[at] != END; at += 2) r[words[at]] = words[at + 1];
    u64 code = ((u64)(r[KEPLER_COMPUTE_CODE_LOC_HIGH] & KEPLER_COMPUTE_CODE_LOC_HIGH_MASK) << 32) |
               r[KEPLER_COMPUTE_CODE_LOC_LOW];
    static DispatchState d;
    mx_dispatch_state(q, r, code, &d);
    printf("launch ch 24 code %" PRIX64 " grid %" PRIu32 " %" PRIu32 " %" PRIu32 " block %" PRIu32 " %" PRIu32
           " %" PRIu32 " shared %" PRIu32 " cbs %" PRIX32 "\n",
           d.code, d.grid[0], d.grid[1], d.grid[2], d.block[0], d.block[1], d.block[2], d.shared, d.cb_on);
    for (u32 i = 0; i < DX_CBUFS; i++)
        if (d.cb_on >> i & 1) printf("cb %" PRIu32 " %" PRIX64 " %" PRIu32 "\n", i, d.cb_addr[i], d.cb_size[i]);
    printf("pools tex %" PRIX64 " smp %" PRIX64 " max %" PRIu32 " %" PRIu32 " mode %" PRIu32 " bank %" PRIu32 "\n",
           d.tex_pool, d.smp_pool, d.tex_max, d.smp_max, d.smp_mode, d.tex_bank);
    return 0;
}
