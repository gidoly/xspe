// SPDX-License-Identifier: GPL-3.0-or-later
// A static program around body.s for qemu-aarch64: it calls body,
// writes x0-x28 to stdout as 29 little-endian doublewords and exits 0.
// SYS_WRITE and SYS_EXIT come from qemu.cmake (--defsym): qemu's user mode
// takes the host's system calls (linux-user 64 and 93, bsd-user 4 and 1).
        .text
        .global _start
_start: bl      body
        sub     sp, sp, #240
        stp     x0, x1, [sp]
        stp     x2, x3, [sp, #16]
        stp     x4, x5, [sp, #32]
        stp     x6, x7, [sp, #48]
        stp     x8, x9, [sp, #64]
        stp     x10, x11, [sp, #80]
        stp     x12, x13, [sp, #96]
        stp     x14, x15, [sp, #112]
        stp     x16, x17, [sp, #128]
        stp     x18, x19, [sp, #144]
        stp     x20, x21, [sp, #160]
        stp     x22, x23, [sp, #176]
        stp     x24, x25, [sp, #192]
        stp     x26, x27, [sp, #208]
        str     x28, [sp, #224]
        mov     x0, #1
        mov     x1, sp
        mov     x2, #232
        mov     x8, #SYS_WRITE
        svc     #0
        mov     x0, #0
        mov     x8, #SYS_EXIT
        svc     #0
