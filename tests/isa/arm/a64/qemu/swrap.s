// SPDX-License-Identifier: GPL-3.0-or-later
// A static program around simd.s for qemu-aarch64 (simd.cmake): it calls
// simd with x0 the record buffer, which returns the bytes it wrote in x0,
// writes those bytes to stdout and exits 0. SYS_WRITE and SYS_EXIT come
// from simd.cmake (--defsym), as wrap.s's do.
        .text
        .global _start
_start: adrp    x0, records
        add     x0, x0, :lo12:records
        bl      simd
        mov     x2, x0
        adrp    x1, records
        add     x1, x1, :lo12:records
        mov     x0, #1
        mov     x8, #SYS_WRITE
        svc     #0
        mov     x0, #0
        mov     x8, #SYS_EXIT
        svc     #0
        .bss
        .balign 16
records: .zero  1048576
