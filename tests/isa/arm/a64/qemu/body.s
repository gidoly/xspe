// SPDX-License-Identifier: GPL-3.0-or-later
// The A64 groups against qemu-aarch64 (qemu.cmake): `body` runs the same
// words in qemu-aarch64 -cpu cortex-a57 (wrap.s calls it in a static Linux
// program) and in xspe's interpreter (qemu.lisp), from the same registers
// (it sets them itself) on its own stack. It returns with its results in
// x0-x28; both sides print them, and the two prints must be the same.
// Every value is position independent: no address of the code or the
// stack is left in a result register.
        .text
        .global body
body:   sub     sp, sp, #256
        mov     x9, sp
        // the integer groups
        movz    x0, #0xbeef
        movk    x0, #0xdead, lsl #48
        movn    x1, #0x1234
        eor     x2, x0, x1, ror #7
        adds    w3, w0, w1, lsl #3
        csinc   x4, x0, x1, mi
        ubfx    x5, x0, #4, #13
        sbfiz   x6, x1, #3, #9
        extr    x7, x0, x1, #19
        mul     x8, x0, x1
        umulh   x10, x0, x1
        sdiv    x11, x0, x1
        // stores of each size and form, on the stack
        stp     x0, x1, [x9]
        str     w2, [x9, #16]
        strh    w3, [x9, #20]
        strb    w4, [x9, #22]
        stur    x5, [x9, #23]
        mov     x12, #40
        str     x6, [x9, x12]
        stp     w7, w8, [x9, #48]!
        sub     x9, x9, #48
        // loads of each size, sign and form
        ldr     x13, [x9, #8]
        ldrsw   x14, [x9, #16]
        ldrsh   w15, [x9, #20]
        ldrsb   x16, [x9, #22]
        ldur    x17, [x9, #23]
        ldp     w18, w19, [x9, #48]
        ldpsw   x20, x21, [x9, #48]
        mov     w12, #-2
        ldr     x22, [x9, w12, sxtw #3]
        ldr     x22, [x9], #8
        sub     x9, x9, #8
        // the exclusives: a store that succeeds, one after CLREX, a halfword pair. Not a
        // narrow store into a wide load's value: whether it succeeds is CONSTRAINED
        // UNPREDICTABLE ([ARMARM-A], "Load-Exclusive and Store-Exclusive instruction
        // usage restrictions"); qemu stores and gives 1, ScarletNX's cpu.h stores and gives 0
        ldxr    x23, [x9]
        stxr    w24, x1, [x9]
        ldxr    x25, [x9]
        clrex
        stxr    w26, x0, [x9]
        ldaxrh  w27, [x9]
        stlxrh  w28, w0, [x9]
        ldr     x25, [x9]
        // the ordered accesses
        add     x12, x9, #64
        stlr    w3, [x12]
        ldar    w12, [x12]
        add     x23, x23, x12
        // DC ZVA on an aligned block of the stack
        add     x12, x9, #128
        and     x12, x12, #~63
        str     x0, [x12]
        dc      zva, x12
        ldr     x12, [x12]
        add     x24, x24, x12
        // the EL0 registers that both have
        msr     tpidr_el0, x0
        mrs     x12, tpidr_el0
        add     x26, x26, x12
        mrs     x12, dczid_el0
        add     x27, x27, x12
        mrs     x12, nzcv
        add     x28, x28, x12
        mov     x9, #0
        mov     x12, #0
        add     sp, sp, #256
        ret
