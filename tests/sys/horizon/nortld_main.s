// SPDX-License-Identifier: GPL-3.0-or-later
// Main module of the no-rtld ExeFS test: starts with UDF #1 (0x00000001) at +0,
// exports main_check, defines DT_INIT (main_init) calling sdk_log_step(2) and
// DT_FINI (main_fini) calling sdk_log_step(3), and uses BSS and RELATIVE data.
        .section .text.crt0, "ax"
        .global _start
_start: .word   1
        .word   __mod0 - _start

        .text
        .global main_init
        .type   main_init, %function
main_init:
        stp     x29, x30, [sp, #-16]!
        mov     w0, #2
        bl      sdk_log_step
        adrp    x9, main_bss_flag
        ldr     w10, [x9, :lo12:main_bss_flag]
        cbnz    w10, 1f
        mov     w10, #1
        str     w10, [x9, :lo12:main_bss_flag]
1:      ldp     x29, x30, [sp], #16
        ret

        .global main_fini
        .type   main_fini, %function
main_fini:
        stp     x29, x30, [sp, #-16]!
        mov     w0, #3
        bl      sdk_log_step
        ldp     x29, x30, [sp], #16
        ret

        .global main_check
        .type   main_check, %function
main_check:
        adrp    x9, main_bss_flag
        ldr     w10, [x9, :lo12:main_bss_flag]
        adrp    x11, own_ptr
        ldr     x11, [x11, :lo12:own_ptr]
        ldr     w11, [x11]
        orr     w0, w11, w10
        ret

        .section .rodata
        .p2align 2
        .hidden __bss_start
        .hidden _end
__mod0: .ascii  "MOD0"
        .word   _DYNAMIC - __mod0
        .word   __bss_start - __mod0
        .word   _end - __mod0
        .word   0, 0, 0

        .data
        .p2align 3
own_val:
        .word   0x11223300
        .word   0
own_ptr:
        .quad   own_val

        .bss
        .p2align 2
main_bss_flag:
        .word   0
