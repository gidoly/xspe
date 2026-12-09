// SPDX-License-Identifier: GPL-3.0-or-later
// A service the kit does not serve, and a run with no end of its own (the
// kit_nx_nothere test): the main thread opens sm through
// svcConnectToNamedPort and asks for "hid:dbg" with GetServiceHandle, laid
// out in its TLS (TPIDRRO_EL0) as ipc.s lays out its ask for "set". sm
// answers with a stand-in, and the thread counts on and never exits: the run
// ends at the kit's --insns limit, not at ExitProcess or a stop.
        .section .text.crt0, "ax"
        .global _start
_start: b       start
        .word   __mod0 - _start         // MOD0's offset
        .space  0x78                    // room for the NRO header
start:  mrs     x21, tpidrro_el0        // the message buffer

        adr     x1, sm_name             // ConnectToNamedPort("sm:")
        svc     #0x1f
        mov     w19, w1

        adr     x1, m_get_svc           // sm GetServiceHandle("hid:dbg")
        mov     x3, x21
        mov     x2, #5
1:      ldr     x4, [x1], #8
        str     x4, [x3], #8
        subs    x2, x2, #1
        b.ne    1b
        mov     w0, w19
        svc     #0x21

2:      add     x5, x5, #1              // no end: the kit's limit ends the run
        b       2b

        .p2align 3
sm_name: .asciz "sm:"
        .p2align 3
// type 4; 10 data words from 8, the CmifInHeader at 0x10: command 1, the
// name "hid:dbg", 8 bytes
m_get_svc:
        .word   4, 10, 0, 0, 0x49434653, 0, 1, 0
        .ascii  "hid:dbg\0"

        .section .rodata
        .p2align 2
        .hidden __bss_start
        .hidden _end
__mod0: .ascii  "MOD0"
        .word   _DYNAMIC - __mod0
        .word   __bss_start - __mod0
        .word   _end - __mod0
        .word   0, 0, 0
