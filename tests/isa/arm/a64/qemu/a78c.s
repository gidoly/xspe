// SPDX-License-Identifier: GPL-3.0-or-later
// The Cortex-A78C's features after ARMv8.0 that qemu-aarch64 runs as the console does (qemu.cmake,
// a64_qemu_a78c): FEAT_RDM (SQRDMLAH, SQRDMLSH; vint.lisp, vlong.lisp), FEAT_DotProd (SDOT, UDOT) and FEAT_FlagM
// (CFINV, RMIF, SETF8, SETF16; cond.lisp). As body.s, `body` runs the same words in qemu-aarch64 and in xspe's
// interpreter (the a78c model) and returns its results in x0-x28: each vector result's two halves and FPSR
// after it (QC), each flag result as NZCV. PAuth is not here: Linux runs a user program with its keys
// enabled, and xspe's a78c model has them disabled (src/isa/a64/pauth.lisp).
        .arch_extension rdm
        .arch_extension dotprod
        .arch_extension flagm
        .text
        .global body
body:   adr     x9, vecs
        ldp     q0, q1, [x9]            // halfwords: the accumulator, the first operand
        ldp     q2, q3, [x9, #32]       // halfwords: the second operand; words: the accumulator
        ldp     q4, q5, [x9, #64]       // words: the operands
        ldp     q6, q7, [x9, #96]       // bytes: the operands of the dot products
        ldr     q16, [x9, #128]         // words: their accumulator
        // SQRDMLAH, SQRDMLSH: each size, the vector, scalar and by-element forms, saturating lanes
        msr     fpsr, xzr
        mov     v20.16b, v0.16b
        sqrdmlah v20.8h, v1.8h, v2.8h
        mov     x0, v20.d[0]
        mov     x1, v20.d[1]
        mrs     x2, fpsr
        msr     fpsr, xzr
        mov     v21.16b, v3.16b
        sqrdmlsh v21.4s, v4.4s, v5.s[3]
        mov     x3, v21.d[0]
        mov     x4, v21.d[1]
        mrs     x5, fpsr
        msr     fpsr, xzr
        mov     v22.16b, v0.16b
        sqrdmlah h22, h1, v2.h[7]
        mov     x6, v22.d[0]
        mov     x7, v22.d[1]
        mrs     x8, fpsr
        msr     fpsr, xzr
        mov     v23.16b, v3.16b
        sqrdmlsh v23.2s, v4.2s, v5.2s
        mov     x10, v23.d[0]
        mov     x11, v23.d[1]
        mrs     x12, fpsr
        // SDOT, UDOT: the vector and by-element forms, 64 and 128 bits
        mov     v24.16b, v16.16b
        sdot    v24.4s, v6.16b, v7.16b
        mov     x13, v24.d[0]
        mov     x14, v24.d[1]
        mov     v25.16b, v16.16b
        udot    v25.2s, v6.8b, v7.4b[3]
        mov     x15, v25.d[0]
        mov     x16, v25.d[1]
        mov     v26.16b, v16.16b
        sdot    v26.4s, v6.16b, v7.4b[1]
        mov     x17, v26.d[0]
        mov     x19, v26.d[1]
        // CFINV, RMIF, SETF8, SETF16
        movz    x20, #0x6000, lsl #16   // Z C
        msr     nzcv, x20
        cfinv
        mrs     x20, nzcv
        movz    x21, #0x8000, lsl #48
        orr     x21, x21, #4
        msr     nzcv, xzr
        rmif    x21, #63, #15
        mrs     x21, nzcv
        movz    x22, #0x8000, lsl #16   // N
        msr     nzcv, x22
        movz    x23, #0xf0
        rmif    x23, #4, #6
        mrs     x22, nzcv
        movz    x24, #0x2000, lsl #16   // C
        msr     nzcv, x24
        movz    x23, #0x180
        setf8   w23
        mrs     x23, nzcv
        msr     nzcv, xzr
        movz    x24, #1, lsl #16
        setf16  w24
        mrs     x24, nzcv
        movz    x25, #0x7f80
        setf8   w25
        mrs     x25, nzcv
        movz    x26, #0x8000
        setf16  w26
        mrs     x26, nzcv
        mov     x9, #0
        mov     x18, #0
        mov     x27, #0
        mov     x28, #0
        ret
        .p2align 4
vecs:   .hword  0x7fff, 0x0000, 0x0100, 0x0000, 0x8000, 0xfedc, 0x0001, 0x7fff     // q0
        .hword  0x7fff, 0x8000, 0x4000, 0x0001, 0xffff, 0x1234, 0x8000, 0x7fff     // q1
        .hword  0x7fff, 0x8000, 0x2000, 0xffff, 0xffff, 0x5678, 0x7fff, 0x8000     // q2
        .word   0x80000000, 0x7fffffff, 0x00000000, 0x00000000                     // q3
        .word   0x80000000, 0x80000000, 0x00000001, 0x40000000                     // q4
        .word   0x80000000, 0x80000000, 0xffffffff, 0xc0000000                     // q5
        .byte   0x80, 0x80, 0x80, 0x80, 0xff, 0x01, 0x7f, 0x00, 1, 2, 3, 4, 0xff, 0xff, 0xff, 0xff // q6
        .byte   0x80, 0x80, 0x80, 0x80, 0xff, 0xff, 0x7f, 0x05, 5, 6, 7, 8, 0xff, 0xff, 0xff, 0xff // q7
        .word   0x7fffffff, 0x00000010, 0xffffffff, 0x00000000                     // q16
