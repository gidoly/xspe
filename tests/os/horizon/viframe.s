// SPDX-License-Identifier: GPL-3.0-or-later
// vi's frames from A64 code, as a game's present loop gives them (the
// kit_nx_vi_frames test): the main thread gets vi:m from sm, its display
// service (GetDisplayService, 2), the binder driver (GetRelayService, 100)
// and a stray layer (CreateStrayLayer, 2030), the shown layer. Through
// TransactParcel (0) on the layer's binder it gives the buffer queue one
// buffer (SET_PREALLOCATED_BUFFER, 14), then three times dequeues it
// (DEQUEUE_BUFFER, 3) and queues it (QUEUE_BUFFER, 7) with one fence:
// syncpoint 5 at value 0, which the GPU reached at reset. Each queued frame
// is shown when its fence is reached, so the run's summary counts 3 frames.
// It ends with svc #0x7 (ExitProcess). Each request is in the TLS
// (TPIDRRO_EL0) as libnx's cmifMakeRequest lays it out; each parcel is an
// Android parcel with an interface token of length 0 (vi does not read it).
        .section .text.crt0, "ax"
        .global _start
_start: b       start
        .word   __mod0 - _start         // MOD0's offset
        .space  0x78                    // room for the NRO header
start:  mrs     x21, tpidrro_el0        // the message buffer

        adr     x1, sm_name             // ConnectToNamedPort("sm:")
        svc     #0x1f
        mov     w19, w1

        mov     w0, w19                 // sm GetServiceHandle("vi:m")
        adr     x1, m_get_vi
        mov     x2, #5
        bl      send
        ldr     w22, [x21, #12]

        mov     w0, w22                 // IManagerRootService GetDisplayService, policy 0
        adr     x1, m_disp
        mov     x2, #5
        bl      send
        ldr     w23, [x21, #12]         // the special header moves one handle

        mov     w0, w23                 // IApplicationDisplayService GetRelayService
        adr     x1, m_relay
        mov     x2, #4
        bl      send
        ldr     w24, [x21, #12]

        adr     x1, m_stray             // CreateStrayLayer: its native window into `window`
        mov     x2, #8
        bl      copy
        adrp    x27, window             // in a register that an SVC keeps: x0 to x7 come back cleared
        add     x27, x27, :lo12:window
        str     w27, [x21, #12]         // the B descriptor's address (below 4 GiB)
        mov     w0, w23
        svc     #0x21
        ldr     w25, [x27, #0x18]       // the native window's binder id

        mov     w1, #14                 // SET_PREALLOCATED_BUFFER slot 0
        adrp    x2, p_prealloc
        add     x2, x2, :lo12:p_prealloc
        mov     w3, #(p_prealloc_end - p_prealloc)
        bl      transact

        mov     w26, #3                 // three frames
frame:  mov     w1, #3                  // DEQUEUE_BUFFER
        adrp    x2, p_dequeue
        add     x2, x2, :lo12:p_dequeue
        mov     w3, #(p_dequeue_end - p_dequeue)
        bl      transact
        mov     w1, #7                  // QUEUE_BUFFER slot 0, with its fence
        adrp    x2, p_queue
        add     x2, x2, :lo12:p_queue
        mov     w3, #(p_queue_end - p_queue)
        bl      transact
        subs    w26, w26, #1
        b.ne    frame
        svc     #0x7

// TransactParcel on the relay W24, the binder W25: code W1, the parcel at X2
// of W3 bytes (below 4 GiB), the reply into `reply`
transact:
        mov     w9, #0x0004             // type 4, one A and one B descriptor
        movk    w9, #0x0110, lsl #16
        str     w9, [x21]
        mov     w9, #11                 // 11 data words
        str     w9, [x21, #4]
        str     w3, [x21, #8]           // A: the size, the address, mode 0
        str     w2, [x21, #12]
        str     wzr, [x21, #16]
        mov     w9, #0x400              // B: the size, the address, mode 0
        str     w9, [x21, #20]
        adrp    x10, reply
        add     x10, x10, :lo12:reply
        str     w10, [x21, #24]
        str     wzr, [x21, #28]
        mov     w9, #0x4653             // the CmifInHeader at 0x20: "SFCI", command 0
        movk    w9, #0x4943, lsl #16
        str     w9, [x21, #32]
        str     wzr, [x21, #36]
        str     wzr, [x21, #40]
        str     wzr, [x21, #44]
        str     w25, [x21, #48]         // the binder id, the code, the flags 0
        str     w1, [x21, #52]
        str     wzr, [x21, #56]
        mov     w0, w24
        svc     #0x21
        ret
// copy X2 doublewords from X1 to the message buffer and send it on W0
send:   mov     x29, x30
        mov     w9, w0
        bl      copy
        mov     w0, w9
        svc     #0x21
        ret     x29
// copy X2 doublewords from X1 to the message buffer
copy:   mov     x3, x21
1:      ldr     x4, [x1]
        str     x4, [x3]
        add     x1, x1, #8
        add     x3, x3, #8
        subs    x2, x2, #1
        b.ne    1b
        ret

        .p2align 3
sm_name: .asciz "sm:"
        .p2align 3
// type 4; 10 data words from 8, the CmifInHeader at 0x10: command 1, the name
m_get_vi:
        .word   4, 10, 0, 0, 0x49434653, 0, 1, 0
        .ascii  "vi:m\0\0\0\0"
        .word   0, 0
// type 4; 9 data words; command 2, the policy 0
m_disp: .word   4, 9, 0, 0, 0x49434653, 0, 2, 0, 0, 0
// type 4; 8 data words; command 100
m_relay:
        .word   4, 8, 0, 0, 0x49434653, 0, 100, 0
// type 4, one B descriptor (0x100 bytes; its address patched); 12 data
// words; the CmifInHeader at 0x20: command 2030, the flags 0, the display 0
m_stray:
        .word   0x01000004, 12, 0x100, 0, 0, 0, 0, 0
        .word   0x49434653, 0, 2030, 0, 0, 0, 0, 0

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
        .p2align 4
// a parcel: its header (the data's size and offset 16, no objects), then the
// strict mode policy, the token's length 0, its NUL padded to 4 bytes
// SET_PREALLOCATED_BUFFER: slot 0, a buffer, flattened: its size 0x16C and no
// fd, then the NvGraphicBuffer: 1280x720, format 1 (RGBA8888)
p_prealloc:
        .word   12 + 16 + 0x16c, 16, 0, 16 + 12 + 16 + 0x16c
        .word   0x100, 0, 0
        .word   0, 1, 0x16c, 0
        .word   0, 1280, 720, 0, 1
        .space  0x16c - 20
p_prealloc_end:
        .p2align 4
// DEQUEUE_BUFFER: not async, 1280x720, format 1, usage 0
p_dequeue:
        .word   12 + 20, 16, 0, 16 + 12 + 20
        .word   0x100, 0, 0
        .word   0, 1280, 720, 1, 0
p_dequeue_end:
        .p2align 4
// QUEUE_BUFFER: slot 0, the QueueBufferInput flattened (84 bytes, no fd):
// the timestamp, crop, scaling mode, transforms and async flag 0; the swap
// interval 1; one fence, syncpoint 5 at value 0; three of id -1
p_queue:
        .word   12 + 12 + 84, 16, 0, 16 + 12 + 12 + 84
        .word   0x100, 0, 0
        .word   0, 84, 0
        .space  44
        .word   1, 1, 5, 0
        .word   0xffffffff, 0, 0xffffffff, 0, 0xffffffff, 0
p_queue_end:
        .p2align 4
window: .space  0x100                   // the native window
reply:  .space  0x400                   // the reply parcel
