// SPDX-License-Identifier: GPL-3.0-or-later
// The a57 model against qemu-system-aarch64 -M virt,secure=on -cpu cortex-a57
// (qsys.cmake): this program starts at EL3 at address 0 and stores what it
// sees, each a 64-bit word, from RES up: system registers after reset, the
// syndromes of SVC, SMC, an undefined instruction, the aborts of a 4 KiB
// table at EL0 and EL1, AT, DC ZVA and TLBI under translation. At dump
// (0x40001800) it writes them to the PL011 at 0x09000000 and ends by
// semihosting; xspe stops there and reads them from memory.
//
// The exception handlers store ESR, ELR, SPSR (and FAR for the aborts) of
// their EL, then return to x27 with SPSR x26.

        .equ RES, 0x40080000            // the results
        .equ TBL, 0x40100000            // the translation tables: L1, L2, L3
        .equ DATA, 0x40300000           // the pages L3 maps

        .text
        .globl _start
_start:
        // the program copied to Non-secure RAM at 0x40000000 (the flash at 0 is
        // Secure on virt,secure=on) and run from there
        mov     x0, #0
        ldr     x1, =0x40000000
        mov     x2, #0x2000
1:      ldr     x3, [x0], #8
        str     x3, [x1], #8
        subs    x2, x2, #8
        b.ne    1b
        adr     x0, 1f
        orr     x0, x0, #0x40000000
        br      x0
1:      ldr     x28, =RES
        mrs     x0, mpidr_el1
        str     x0, [x28], #8
        mrs     x0, CurrentEL
        str     x0, [x28], #8
        mrs     x0, sctlr_el3
        str     x0, [x28], #8
        mrs     x0, id_aa64pfr0_el1
        str     x0, [x28], #8
        mrs     x0, id_aa64mmfr0_el1
        str     x0, [x28], #8
        mrs     x0, ctr_el0
        str     x0, [x28], #8
        mrs     x0, dczid_el0
        str     x0, [x28], #8
        mrs     x0, clidr_el1
        str     x0, [x28], #8

        adr     x0, vec3
        msr     vbar_el3, x0
        // Non-secure EL0 and EL1 in AArch64, EL2 there but not used
        mov     x0, #0x401
        msr     scr_el3, x0
        mov     x0, #(1 << 31)
        msr     hcr_el2, x0
        mov     x0, #0x3c5
        msr     spsr_el3, x0
        adr     x0, el1
        msr     elr_el3, x0
        eret

el1:
        mrs     x0, CurrentEL
        str     x0, [x28], #8
        adr     x0, vec1
        msr     vbar_el1, x0
        msr     spsr_el1, xzr
        adr     x0, el0
        msr     elr_el1, x0
        eret

el0:
        // SVC from EL0 to EL1, back to EL0
        mov     x26, #0
        adr     x27, 1f
        svc     #0x12
1:      // an EL1 register at EL0: UNDEFINED, to EL1
        adr     x27, 1f
        mrs     x0, sctlr_el1
1:      // back to EL1
        mov     x26, #0x3c5
        adr     x27, el1b
        svc     #0

el1b:
        // MSR of an EL3 register at EL1: UNDEFINED, to EL1 itself
        mov     x26, #0x3c5
        adr     x27, 1f
        msr     scr_el3, x0
1:      // SMC to EL3, back
        adr     x27, 1f
        smc     #0x34
1:      // HVC with SCR_EL3.HCE 0: UNDEFINED
        adr     x27, 1f
        hvc     #0x56
1:      // an unaligned load from Device memory (the MMU off): Alignment fault
        adr     x27, 1f
        ldr     x1, =RES + 1
        ldr     x0, [x1]
1:
        // the tables: L1[0] a 1 GiB block of Normal memory at 0 (the code), EL1 only;
        // L1[1] -> L2; L2[0] a 2 MiB block of Normal memory at 0x40000000, EL1 only;
        // L2[1] -> L3: pages at DATA: 0 EL0 RW, 1 EL1 only, 2 AF 0, 3 invalid,
        // 4 EL0 RW with UXN, 5 (later) EL0 RW
        ldr     x1, =TBL
        mov     x0, #0x705              // AF, SH 11, AttrIndx 1, block
        str     x0, [x1]
        ldr     x0, =TBL + 0x1003       // table
        str     x0, [x1, #8]
        ldr     x2, =TBL + 0x1000
        ldr     x0, =0x40000705
        str     x0, [x2]
        ldr     x0, =TBL + 0x2003
        str     x0, [x2, #8]
        ldr     x3, =TBL + 0x2000
        ldr     x0, =DATA + 0x747       // AP 01
        str     x0, [x3]
        ldr     x0, =DATA + 0x1707      // AP 00
        str     x0, [x3, #8]
        ldr     x0, =DATA + 0x2347      // AF 0
        str     x0, [x3, #16]
        str     xzr, [x3, #24]
        ldr     x0, =DATA + 0x4747 + (1 << 54)
        str     x0, [x3, #32]
        // the data the pages hold
        ldr     x1, =DATA
        ldr     x0, =0x1111111111111111
        str     x0, [x1]
        ldr     x0, =0x2222222222222222
        str     x0, [x1, #0x1000]
        ldr     x0, =0x5555555555555555
        str     x0, [x1, #0x5000]
        ldr     x0, =0xd65f03c0d65f03c0  // ret, ret: code in the UXN page
        str     x0, [x1, #0x4000]
        str     x0, [x1, #0x4008]
        ldr     x0, =0xff04             // Attr0 Device-nGnRE, Attr1 Normal WB
        msr     mair_el1, x0
        ldr     x0, =(25 | (1 << 23) | (3 << 8) | (3 << 10) | (3 << 12) | (2 << 32))
        msr     tcr_el1, x0
        ldr     x0, =TBL
        msr     ttbr0_el1, x0
        isb
        mrs     x0, sctlr_el1
        orr     x0, x0, #1
        msr     sctlr_el1, x0
        isb
        mrs     x0, CurrentEL           // still running, translated
        str     x0, [x28], #8
        // AT: an EL1 read of page 0; an EL0 read of page 1 (a fault); page 3 (a fault)
        ldr     x1, =0x40200000
        at      s1e1r, x1
        isb
        mrs     x0, par_el1
        str     x0, [x28], #8
        ldr     x1, =0x40201000
        at      s1e0r, x1
        isb
        mrs     x0, par_el1
        str     x0, [x28], #8
        ldr     x1, =0x40203000
        at      s1e1r, x1
        isb
        mrs     x0, par_el1
        str     x0, [x28], #8
        // DC ZVA through page 0: its block at 0x40 zero
        ldr     x1, =0x40200040
        ldr     x0, =0x7777777777777777
        str     x0, [x1]
        str     x0, [x1, #0x38]
        str     x0, [x1, #0x40]
        dc      zva, x1
        ldr     x0, [x1]
        str     x0, [x28], #8
        ldr     x0, [x1, #0x38]
        str     x0, [x28], #8
        ldr     x0, [x1, #0x40]
        str     x0, [x28], #8
        // an EL1 write to the AF 0 page: Access flag fault
        adr     x27, 1f
        ldr     x1, =0x40202008
        str     x0, [x1]
1:      // to EL0
        mov     x26, #0
        adr     x27, el0b
        msr     spsr_el1, xzr
        msr     elr_el1, x27
        eret

el0b:
        // no literals here: the pool is in EL1's memory
        mov     x1, #0x40200000
        ldr     x0, [x1]                // page 0 from EL0
        stp     x0, x0, [x1, #0x100]
        mov     x26, #0
        adr     x27, 1f
        movk    x1, #0x1000
        ldr     x0, [x1]                // page 1: Permission fault
1:      adr     x27, 1f
        mov     x1, #0x40200000
        movk    x1, #0x3010
        ldr     x0, [x1]                // page 3: Translation fault
1:      adr     x27, 1f
        mov     x1, #0x40200000
        movk    x1, #0x4000
        blr     x1                      // page 4, UXN: Instruction Abort
1:      adr     x27, 1f
        mov     x1, #0x80000000
        ldr     x0, [x1]                // L1[2]: Translation fault, level 1
1:      adr     x27, 1f
        mov     x1, #0x40000000
        ldr     x0, [x1]                // L2[0], EL1 only: Permission fault, level 2
1:      mov     x26, #0x3c5
        adr     x27, el1c
        svc     #1

el1c:
        // page 0 from EL0, stored at EL0
        ldr     x1, =0x40200100
        ldr     x0, [x1]
        str     x0, [x28], #8
        // page 0 remapped to page 5's PA: seen after TLBI
        ldr     x3, =TBL + 0x2000
        ldr     x0, =DATA + 0x5747
        str     x0, [x3]
        dsb     ishst
        tlbi    vmalle1
        dsb     ish
        isb
        ldr     x1, =0x40200000
        ldr     x0, [x1]
        str     x0, [x28], #8
        // to EL3, then DUMP
        mov     x26, #0x3cd
        adr     x27, dump
        smc     #0x99

        .ltorg

        // EL3's vectors: synchronous from the current EL (SPx) and from a lower EL
        .org    0x800
vec3:
        .org    0xa00
        b       hand3
        .org    0xc00
hand3:
        mrs     x0, esr_el3
        str     x0, [x28], #8
        mrs     x0, elr_el3
        str     x0, [x28], #8
        mrs     x0, spsr_el3
        str     x0, [x28], #8
        msr     spsr_el3, x26
        msr     elr_el3, x27
        eret

        // EL1's vectors
        .org    0x1000
vec1:
        .org    0x1200
        b       hand1
        .org    0x1400
hand1:
        mrs     x0, esr_el1
        str     x0, [x28], #8
        mrs     x0, elr_el1
        str     x0, [x28], #8
        mrs     x0, spsr_el1
        str     x0, [x28], #8
        mrs     x1, esr_el1
        lsr     x1, x1, #26
        sub     x1, x1, #0x20
        cmp     x1, #5
        b.hi    1f
        mrs     x0, far_el1
        str     x0, [x28], #8
1:      msr     spsr_el1, x26
        msr     elr_el1, x27
        eret

        // the results to the UART, then semihosting's SYS_EXIT
        .org    0x1800
dump:
        ldr     x1, =RES
        mov     x2, #0x09000000
1:      cmp     x1, x28
        b.hs    2f
        ldrb    w0, [x1], #1
        str     w0, [x2]
        b       1b
2:      mov     x0, #0x18               // SYS_EXIT, x1 its block: ApplicationExit, 0
        ldr     x1, =RES - 16
        ldr     x2, =0x20026
        stp     x2, xzr, [x1]
        hlt     #0xf000
        b       .
        .ltorg
