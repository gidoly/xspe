@ sharedfont.s - ctr_shared_font's program: APT's GetSharedFont finds ctr/shared_font.romfs beside the binary.
@ SPDX-License-Identifier: GPL-3.0-or-later
@
@ Calls APT:U Initialize + ReceiveParameter + GetSharedFont (src/sys/ctr/service/apt.lisp, font.lisp) and
@ reports R0, the font block address and non-zero handle flag through OutputDebugString.
        .syntax unified
        .arm
        .text
        .include "ctrtest.inc"
        ctr_3dsx_header

        .macro  word i, value
        ldr     r0, =\value
        str     r0, [r10, #(0x80+4*\i)]
        .endm

code:   mrc     p15, 0, r10, c13, c0, 3
        addr    r3, aptname
        ldr     r1, [r3]
        ldr     r2, [r3, #4]
        mov     r3, #5
        mov     lr, pc
        b       service
        mov     r11, r0

        word    0, 0x00020080           @ Initialize(300h, 0)
        word    1, 0x300
        word    2, 0
        mov     r0, r11
        svc     0x32

        word    0, 0x000D0080           @ ReceiveParameter(300h, 0)
        word    1, 0x300
        word    2, 0
        mov     r0, #2
        str     r0, [r10, #0x180]
        mov     r0, #0
        str     r0, [r10, #0x184]
        mov     r0, r11
        svc     0x32

        word    0, 0x00440000           @ GetSharedFont()
        mov     r0, r11
        svc     0x32
        ldr     r0, [r10, #0x84]        @ result (0)
        ldr     r1, [r10, #0x88]        @ address
        ldr     r2, [r10, #0x90]        @ handle
        cmp     r2, #0
        movne   r2, #1
        report  "GetSharedFont"
        svc     0x03

        .balign 4
aptname: .ascii "APT:U\0\0\0"
        ctr_service_routines
        ctr_report_routines sharedfont
        .ltorg
code_end:
        .long   0
ro_end:
