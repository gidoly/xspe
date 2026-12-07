/* SPDX-License-Identifier: GPL-3.0-or-later
   Copyright 2026 the ScarletNX contributors
   The block linear uploads and copies of tests/isa/sm53/blcopy.lisp through ScarletNX ([SCARLETNX]), for the
   test maxwell_blcopy_scarletnx. bxref.cmake takes from the checkout's src/nx/gpu/gpu.c bl_x, bl_yz, bl_offset and
   the inline-to-memory engine (i2m_launch, upload_linear, i2m_block_span, upload_block_linear, gpu_i2m_block_now,
   i2m_data) into gpu_part.inc, from src/nx/gpu/maxwell/dma.c the decode of a launch (dma_operand, dma_remap,
   dma_kind_sides, dma_decode_launch) into dma_part.inc, and the cases of blcopy.lisp into cases.inc.
   The renderer's copy is ScarletNX's CPU reference, tests/support/dma_ref.c's dma_copy_ref, built beside this file,
   on a flat guest memory of 1 MiB at GPU address 0, with the PTE kinds that blcopy.lisp maps. main writes the
   source that blcopy.lisp writes, sends each case's methods and prints the words that the Lisp test prints before
   its "kit:" line. */
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "common/utilities/endian.h"
#include "nx/gpu/gpu.h"
#include "nx/gpu/gpu_queue.h"
#include "nx/gpu/maxwell/gob.h"
#include "nx/gpu/maxwell/inline_to_memory_regs.h"
#include "nx/gpu/maxwell/maxwell_dma_regs.h"
#include "nx/gpu/texture/blocklinear.h"
#include "nx/hle/services/nvdrv.h"
#include "support/dma_ref.h"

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
int gmem_write(u64 gva, const void* src, u64 size) {
    gmem_write_raw(gva, src, size);
    return 1;
}
void gmem_before_write(u64 gva, u64 size, int whole) { (void)gva, (void)size, (void)whole; }
void gpu_mem_written(u64 gva, u64 size) { (void)gva, (void)size; }
void gpu_mem_written_by(u64 gva, u64 size, int kind, u32 format, u64 surface) {
    (void)gva, (void)size, (void)kind, (void)format, (void)surface;
}
int gq_queues(void) { return 0; }
void gq_i2m_block(const GpuI2m* t, u64 gva, u64 size) { (void)t, (void)gva, (void)size; }
/* the PTE kinds of blcopy.lisp's map: a block linear kind from 0x60000 to 0x6FFFF, the pitch kind elsewhere */
u32 gmmu_kind(u64 gva) { return gva >= 0x60000 && gva < 0x70000 ? 0xFEu : GMMU_KIND_PITCH; }
GpuInlineMark gpu_inline_begin(void) { return (GpuInlineMark){0}; }
void gpu_inline_end(int kind, u64 bytes, GpuInlineMark m) { (void)kind, (void)bytes, (void)m; }

#include "gpu_part.inc"
#include "dma_part.inc"

/* each case: its dump's address and words, then (subchannel, method, value) to the end mark */
#define END 0xFFFFFFFFu
static const u32 cases[] = {
#include "cases.inc"
};

int main(void) {
    static GpuChannel ch;
    static u32 ri2m[0x100], rdma[0x800];
    for (u32 i = 0; i < 16384; i++) mem[0x10000 + i] = (u8)(i * 29 + 7);
    size_t at = 0, n = sizeof cases / sizeof cases[0];
    for (u32 c = 1; at < n; c++) {
        u32 addr = cases[at], words = cases[at + 1];
        for (at += 2; cases[at] != END; at += 3) {
            u32 sub = cases[at], m = cases[at + 1], v = cases[at + 2];
            if (sub == 2) {
                if (m == 0x6D) {
                    i2m_data(&ch, v);
                    continue;
                }
                ri2m[m] = v;
                if (m == 0x6C) i2m_launch(&ch, ri2m, I2M_UPLOAD_REGS);
            } else {
                rdma[m] = v;
                if (m == 0xC0) {
                    DmaOp o;
                    dma_decode_launch(rdma, v, &o, 0);
                    if (o.width && o.lines) dma_copy_ref(&o);
                }
            }
        }
        at++;
        printf("case %" PRIu32 ":", c);
        for (u32 k = 0; k < words; k++) {
            u32 w;
            memcpy(&w, mem + addr + 4 * k, 4);
            printf("%s %08" PRIX32, k % 8 ? "" : "\n", w);
        }
        printf("\n");
    }
    free(ch.i2m.inner_buffer);
    return 0;
}
