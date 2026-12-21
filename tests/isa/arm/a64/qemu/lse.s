// SPDX-License-Identifier: GPL-3.0-or-later
// A64's atomics (FEAT_LSE, src/isa/a64/lse.lisp) against qemu-aarch64 (qemu.cmake, a64_qemu_a78c): as body.s,
// `body` runs the same words in qemu-aarch64, with a CPU that has FEAT_LSE, and in xspe's interpreter, and
// returns its results in x0-x28. Each group works on its own doublewords of its own stack: every size, an
// operand at the edges of the signed and unsigned order, a compare that succeeds and one that fails, and the
// stores (ST<op>, Rt XZR). The results are the old words and then the words in memory.
        .arch_extension lse
        .text
        .global body
body:   sub     sp, sp, #256
        mov     x9, sp
        movz    x0, #0xbeef
        movk    x0, #0x8000, lsl #48    // 0x800000000000beef
        movn    x1, #0x1234             // 0xffffffffffffedcb
        stp     x0, x1, [x9]
        stp     x1, x0, [x9, #16]
        stp     x0, x0, [x9, #32]
        stp     x1, x1, [x9, #48]
        // LD<op> of each size and order
        ldaddal x1, x2, [x9]            // [0] = x0 + x1
        add     x10, x9, #8
        ldclrl  w0, w3, [x10]           // [8] low word &= ~w0
        add     x10, x9, #16
        ldeorab w1, w4, [x10]           // byte ^= w1's
        add     x10, x9, #18
        ldseth  w0, w5, [x10]           // halfword |= w0's
        add     x10, x9, #24
        ldsmax  x1, x6, [x10]           // signed: x0 (negative) against x1 (negative)
        add     x10, x9, #32
        ldsminb w1, w7, [x10]           // signed bytes 0xef and 0xcb
        add     x10, x9, #40
        ldumaxh w1, w8, [x10]           // unsigned halfwords 0xbeef and 0xedcb
        add     x10, x9, #48
        lduminl w0, w11, [x10]          // unsigned words 0x0000beef and 0xffffedcb
        add     x10, x9, #56
        stadd   x0, [x10]               // no register written
        stsmaxl w0, [x9]
        // SWP of each size
        add     x10, x9, #64
        str     x0, [x10]
        swp     x1, x12, [x10]
        swpab   w0, w13, [x10]
        swplh   w0, w14, [x10]
        swpal   w1, w15, [x10]
        ldr     x16, [x10]
        // CAS: one that stores, one that does not, of each size
        add     x10, x9, #72
        str     x1, [x10]
        mov     x17, x1
        casal   x17, x0, [x10]          // equal: [72] = x0, x17 the old word
        mov     w18, w1
        cas     w18, w0, [x10]          // not equal: w18 the low word of [72]
        mov     w19, #0xef
        casb    w19, w1, [x10]          // the byte 0xef: stores 0xcb
        mov     w20, #0x1234
        caslh   w20, w1, [x10]          // not equal
        // CASP: doublewords, one that stores and one that does not, then words
        add     x10, x9, #80
        stp     x0, x1, [x10]
        mov     x22, x0
        mov     x23, x1
        mov     x26, x1
        mov     x27, x0
        caspal  x22, x23, x26, x27, [x10] // equal: [80] = x1, [88] = x0
        mov     x24, x0
        mov     x25, x1
        casp    x24, x25, x22, x23, [x10] // not equal: x24, x25 = x1, x0
        mov     w26, w1
        lsr     x27, x1, #32
        caspa   w26, w27, w22, w23, [x10] // the words of x1 equal: [80] = w22, w23
        ldp     x28, x21, [x10]
        // the memory the groups left, folded into their old words
        ldr     x10, [x9, #0]
        eor     x2, x2, x10
        ldr     x10, [x9, #8]
        eor     x3, x3, x10
        ldr     x10, [x9, #16]
        eor     x4, x4, x10
        ldr     x10, [x9, #24]
        eor     x5, x5, x10
        ldr     x10, [x9, #32]
        eor     x6, x6, x10
        ldr     x10, [x9, #40]
        eor     x7, x7, x10
        ldr     x10, [x9, #48]
        eor     x8, x8, x10
        ldr     x10, [x9, #56]
        eor     x11, x11, x10
        ldr     x10, [x9, #72]
        eor     x17, x17, x10
        mov     x9, #0
        mov     x10, #0
        add     sp, sp, #256
        ret
