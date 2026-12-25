// SPDX-License-Identifier: GPL-3.0-or-later
// Dual-view CodeMemory + IC IVAU test (#4571): keeps both MapOwner (RW) and
// MapSlave (RX) mapped, overwrites the same slave address three times (41, 15,
// 99) through the owner view followed by DC CVAU / DSB ISH / IC IVAU / DSB ISH
// / ISB, and calls the slave address each time. Passes both recompiled and
// interpreted (--interp).

        .section .text.crt0, "ax"
        .global _start
_start: b       start
        .word   __mod0 - _start         // MOD0's offset
        .space  0x78                    // room for the NRO header

start:
        // SetHeapSize(2 MiB) -> x0 = rc, x1 = heap_base
        mov     x0, #0
        mov     x1, #0x200000
        svc     #0x1
        cbnz    w0, fail
        mov     x19, x1                 // x19 = heap_base

        // CreateCodeMemory(heap_base, 0x1000) -> x0 = rc, w1 = handle
        mov     x0, #0
        mov     x1, x19
        mov     x2, #0x1000
        svc     #0x4b
        cbnz    w0, fail
        mov     w22, w1                 // w22 = cm_handle

        // owner = 0x20000000, slave = 0x20100000 (both in ASLR region)
        movz    x20, #0x2000, lsl #16   // x20 = owner (RW)
        movz    x21, #0x2010, lsl #16   // x21 = slave (RX)

        // ControlCodeMemory(handle, MapOwner=0, owner, 0x1000, PERM_RW=3)
        mov     w0, w22
        mov     w1, #0
        mov     x2, x20
        mov     x3, #0x1000
        mov     w4, #3
        svc     #0x4c
        cbnz    w0, fail

        // ControlCodeMemory(handle, MapSlave=1, slave, 0x1000, PERM_RX=5)
        mov     w0, w22
        mov     w1, #1
        mov     x2, x21
        mov     x3, #0x1000
        mov     w4, #5
        svc     #0x4c
        cbnz    w0, fail

        // Both views stay mapped across all three rounds at the same address.
        // Round 1: mov w0, #41; ret
        ldr     w9, insn_41
        ldr     w10, insn_ret
        stp     w9, w10, [x20]
        dc      cvau, x21
        dsb     ish
        ic      ivau, x21
        dsb     ish
        isb
        blr     x21
        cmp     w0, #41
        b.ne    fail

        // Round 2: mov w0, #15; ret
        ldr     w9, insn_15
        ldr     w10, insn_ret
        stp     w9, w10, [x20]
        dc      cvau, x21
        dsb     ish
        ic      ivau, x21
        dsb     ish
        isb
        blr     x21
        cmp     w0, #15
        b.ne    fail

        // Round 3: mov w0, #99; ret
        ldr     w9, insn_99
        ldr     w10, insn_ret
        stp     w9, w10, [x20]
        dc      cvau, x21
        dsb     ish
        ic      ivau, x21
        dsb     ish
        isb
        blr     x21
        cmp     w0, #99
        b.ne    fail

        adr     x0, msg_ok
        mov     x1, #(msg_fail - msg_ok)
        svc     #0x27                   // OutputDebugString
        mov     x0, #0
        svc     #0x7                    // ExitProcess

fail:
        adr     x0, msg_fail
        mov     x1, #(msg_end - msg_fail)
        svc     #0x27
        mov     x0, #1
        svc     #0x7

        .p2align 2
insn_41:  .word 0x52800520              // mov w0, #41
insn_15:  .word 0x528001e0              // mov w0, #15
insn_99:  .word 0x52800c60              // mov w0, #99
insn_ret: .word 0xd65f03c0              // ret

msg_ok:   .ascii "codeivau: 41 15 99 ok"
msg_fail: .ascii "codeivau: fail"
msg_end:

        .section .rodata
        .p2align 2
        .hidden __bss_start
        .hidden _end
__mod0: .ascii  "MOD0"
        .word   _DYNAMIC - __mod0
        .word   __bss_start - __mod0
        .word   _end - __mod0
        .word   0, 0, 0
