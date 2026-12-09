// SPDX-License-Identifier: GPL-3.0-or-later
// SDK module of the no-rtld ExeFS test: exports nn::init::Start and
// sdk_log_step, records DT_INIT (1) and DT_FINI (4), invokes ready/init/fini
// callbacks, calls main_check, and ends with svc #0x7 (ExitProcess).
        .section .text.crt0, "ax"
        .global _start
_start: .word   1
        .word   __mod0 - _start

        .text
        .global sdk_log_step
        .type   sdk_log_step, %function
sdk_log_step:
        adrp    x9, trace_idx
        ldr     w10, [x9, :lo12:trace_idx]
        cmp     w10, #4
        b.hs    1f
        adrp    x11, trace_buf
        add     x11, x11, :lo12:trace_buf
        strb    w0, [x11, x10]
        add     w10, w10, #1
        str     w10, [x9, :lo12:trace_idx]
1:      ret

        .global sdk_init
        .type   sdk_init, %function
sdk_init:
        stp     x29, x30, [sp, #-16]!
        mov     w0, #1
        bl      sdk_log_step
        ldp     x29, x30, [sp], #16
        ret

        .global sdk_fini
        .type   sdk_fini, %function
sdk_fini:
        stp     x29, x30, [sp, #-16]!
        mov     w0, #4
        bl      sdk_log_step
        ldp     x29, x30, [sp], #16
        ret

        .global _ZN2nn4init5StartEmmPFvvES2_S2_
        .type   _ZN2nn4init5StartEmmPFvvES2_S2_, %function
_ZN2nn4init5StartEmmPFvvES2_S2_:
        stp     x29, x30, [sp, #-48]!
        stp     x19, x20, [sp, #16]
        stp     x21, x22, [sp, #32]
        mov     x19, x0                 // main_thread_handle
        mov     x20, x1                 // main_base
        mov     x21, x3                 // call_initial_initializers
        mov     x22, x4                 // call_finalizers
        blr     x2                      // notify_exception_handler_ready
        blr     x21                     // init (sdk_init then main_init)
        blr     x22                     // fini (main_fini then sdk_fini)
        bl      main_check
        mov     x3, x0
        adrp    x9, trace_buf
        ldr     w2, [x9, :lo12:trace_buf]
        mov     x0, x19
        mov     x1, x20
        ldp     x21, x22, [sp, #32]
        ldp     x19, x20, [sp, #16]
        ldp     x29, x30, [sp], #48
        svc     #0x7

        .section .rodata
        .p2align 2
        .hidden __bss_start
        .hidden _end
__mod0: .ascii  "MOD0"
        .word   _DYNAMIC - __mod0
        .word   __bss_start - __mod0
        .word   _end - __mod0
        .word   0, 0, 0

        .bss
        .p2align 2
trace_idx:
        .word   0
trace_buf:
        .word   0
