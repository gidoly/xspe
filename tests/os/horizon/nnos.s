// SPDX-License-Identifier: GPL-3.0-or-later
// nn::os's locks and waits from A64 code (nnosrun.lisp): two threads use
// the SDK's critical section, condition variables, SdkMutexType, light
// semaphore, light message queue and light event, each a function the
// module exports with a body that does nothing (it answers 0x77), so that
// a hook that does not run leaves a wrong word or result. Both
// constructors of the critical section are one function (an alias). The
// SDK middleware label is version 9.3.0 (the light event's first layout).
//
//   main: init the section and the event (automatic); enter the section;
//         start B; sleep 1 ms (B waits for the section); the section's word
//         to res+0; wait on cv (B is handed the section); the word to
//         res+0xC; leave; release the semaphore; receive from the queue
//         (it waits for B) into res+0x20; wait on the event; its word to
//         res+0x28; ExitProcess.
//   B:    enter the section (it waits); 1 to res+4; signal cv; leave (the
//         section goes to main); acquire the semaphore (it waits); 2 to
//         res+0x10; lock the SdkMutex; TimedWait 1 us on cv2 (it times out:
//         0) to res+0x14; the mutex's word to res+0x18; unlock; try to send
//         0x5A5A (1) to res+0x1C; signal the event; ExitThread.
        .section .text.crt0, "ax"
        .global _start
_start: b       start
        .word   __mod0 - _start         // MOD0's offset
        .space  0x78                    // room for the NRO header
start:
        adrp    x9, qbuf                // the queue's buffer, set here: an NRO
        add     x9, x9, :lo12:qbuf      // relocates itself, and this one has
        adrp    x10, queue              // no code to do it
        str     x9, [x10, :lo12:queue]
        adrp    x20, res
        add     x20, x20, :lo12:res
        adrp    x0, cs
        add     x0, x0, :lo12:cs
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizonC1Ev
        adrp    x0, ev
        add     x0, x0, :lo12:ev
        mov     w1, #0
        mov     w2, #1
        bl      _ZN2nn2os20InitializeLightEventEPNS0_14LightEventTypeEbNS0_14EventClearModeE
        adrp    x0, cs
        add     x0, x0, :lo12:cs
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv
        adr     x1, thread_b
        mov     x2, #0
        adrp    x3, stack_top
        add     x3, x3, :lo12:stack_top
        mov     w4, #44
        mov     w5, #0
        svc     #0x8
        str     w0, [x20, #0x30]
        mov     w0, w1
        svc     #0x9
        str     w0, [x20, #0x34]
        mov     x0, #0x4240
        movk    x0, #0xf, lsl #16       // 1000000 ns
        bl      _ZN2nn2os11SleepThreadENS_8TimeSpanE
        adrp    x9, cs
        add     x9, x9, :lo12:cs
        ldr     w9, [x9]
        str     w9, [x20, #0]
        adrp    x0, cv
        add     x0, x0, :lo12:cv
        adrp    x1, cs
        add     x1, x1, :lo12:cs
        bl      _ZN2nn2os6detail38InternalConditionVariableImplByHorizon4WaitEPNS1_23InternalCriticalSectionE
        adrp    x9, cs
        add     x9, x9, :lo12:cs
        ldr     w9, [x9]
        str     w9, [x20, #0xc]
        adrp    x0, cs
        add     x0, x0, :lo12:cs
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv
        adrp    x0, sem
        add     x0, x0, :lo12:sem
        bl      _ZN2nn2os21ReleaseLightSemaphoreEPNS0_18LightSemaphoreTypeE
        add     x0, x20, #0x20
        adrp    x1, queue
        add     x1, x1, :lo12:queue
        bl      _ZN2nn2os24ReceiveLightMessageQueueEPmPNS0_21LightMessageQueueTypeE
        adrp    x0, ev
        add     x0, x0, :lo12:ev
        bl      _ZN2nn2os14WaitLightEventEPNS0_14LightEventTypeE
        adrp    x9, ev
        add     x9, x9, :lo12:ev
        ldr     w9, [x9]
        str     w9, [x20, #0x28]
        svc     #0x7
        b       .

thread_b:
        adrp    x20, res
        add     x20, x20, :lo12:res
        adrp    x0, cs
        add     x0, x0, :lo12:cs
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv
        mov     w9, #1
        str     w9, [x20, #4]
        adrp    x0, cv
        add     x0, x0, :lo12:cv
        bl      _ZN2nn2os6detail38InternalConditionVariableImplByHorizon6SignalEv
        adrp    x0, cs
        add     x0, x0, :lo12:cs
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv
        adrp    x0, sem
        add     x0, x0, :lo12:sem
        bl      _ZN2nn2os21AcquireLightSemaphoreEPNS0_18LightSemaphoreTypeE
        mov     w9, #2
        str     w9, [x20, #0x10]
        adrp    x0, mtx
        add     x0, x0, :lo12:mtx
        bl      _ZN2nn2os12SdkMutexType4LockEv
        adrp    x0, cv2
        add     x0, x0, :lo12:cv2
        adrp    x1, mtx
        add     x1, x1, :lo12:mtx
        mov     x2, #1000
        bl      _ZN2nn2os24SdkConditionVariableType9TimedWaitERNS0_12SdkMutexTypeENS_8TimeSpanE
        str     w0, [x20, #0x14]
        adrp    x9, mtx
        add     x9, x9, :lo12:mtx
        ldr     w9, [x9]
        str     w9, [x20, #0x18]
        adrp    x0, mtx
        add     x0, x0, :lo12:mtx
        bl      _ZN2nn2os12SdkMutexType6UnlockEv
        adrp    x0, queue
        add     x0, x0, :lo12:queue
        mov     x1, #0x5a5a
        bl      _ZN2nn2os24TrySendLightMessageQueueEPNS0_21LightMessageQueueTypeEm
        str     w0, [x20, #0x1c]
        adrp    x0, ev
        add     x0, x0, :lo12:ev
        bl      _ZN2nn2os16SignalLightEventEPNS0_14LightEventTypeE
        svc     #0xa
        b       .

        .text
// the SDK's functions, each a body that does nothing
        .global _ZN2nn2os6detail36InternalCriticalSectionImplByHorizonC1Ev
        .type   _ZN2nn2os6detail36InternalCriticalSectionImplByHorizonC1Ev, %function
        .global _ZN2nn2os6detail36InternalCriticalSectionImplByHorizonC2Ev
        .type   _ZN2nn2os6detail36InternalCriticalSectionImplByHorizonC2Ev, %function
_ZN2nn2os6detail36InternalCriticalSectionImplByHorizonC2Ev:
_ZN2nn2os6detail36InternalCriticalSectionImplByHorizonC1Ev:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv
        .type   _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv, %function
_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv
        .type   _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv, %function
_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon8TryEnterEv
        .type   _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon8TryEnterEv, %function
_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon8TryEnterEv:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os6detail38InternalConditionVariableImplByHorizon4WaitEPNS1_23InternalCriticalSectionE
        .type   _ZN2nn2os6detail38InternalConditionVariableImplByHorizon4WaitEPNS1_23InternalCriticalSectionE, %function
_ZN2nn2os6detail38InternalConditionVariableImplByHorizon4WaitEPNS1_23InternalCriticalSectionE:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os6detail38InternalConditionVariableImplByHorizon9TimedWaitEPNS1_23InternalCriticalSectionERKNS1_13TimeoutHelperE
        .type   _ZN2nn2os6detail38InternalConditionVariableImplByHorizon9TimedWaitEPNS1_23InternalCriticalSectionERKNS1_13TimeoutHelperE, %function
_ZN2nn2os6detail38InternalConditionVariableImplByHorizon9TimedWaitEPNS1_23InternalCriticalSectionERKNS1_13TimeoutHelperE:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os6detail38InternalConditionVariableImplByHorizon6SignalEv
        .type   _ZN2nn2os6detail38InternalConditionVariableImplByHorizon6SignalEv, %function
_ZN2nn2os6detail38InternalConditionVariableImplByHorizon6SignalEv:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os6detail38InternalConditionVariableImplByHorizon9BroadcastEv
        .type   _ZN2nn2os6detail38InternalConditionVariableImplByHorizon9BroadcastEv, %function
_ZN2nn2os6detail38InternalConditionVariableImplByHorizon9BroadcastEv:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os11SleepThreadENS_8TimeSpanE
        .type   _ZN2nn2os11SleepThreadENS_8TimeSpanE, %function
_ZN2nn2os11SleepThreadENS_8TimeSpanE:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os21AcquireLightSemaphoreEPNS0_18LightSemaphoreTypeE
        .type   _ZN2nn2os21AcquireLightSemaphoreEPNS0_18LightSemaphoreTypeE, %function
_ZN2nn2os21AcquireLightSemaphoreEPNS0_18LightSemaphoreTypeE:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os21ReleaseLightSemaphoreEPNS0_18LightSemaphoreTypeE
        .type   _ZN2nn2os21ReleaseLightSemaphoreEPNS0_18LightSemaphoreTypeE, %function
_ZN2nn2os21ReleaseLightSemaphoreEPNS0_18LightSemaphoreTypeE:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os12SdkMutexType4LockEv
        .type   _ZN2nn2os12SdkMutexType4LockEv, %function
_ZN2nn2os12SdkMutexType4LockEv:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os12SdkMutexType6UnlockEv
        .type   _ZN2nn2os12SdkMutexType6UnlockEv, %function
_ZN2nn2os12SdkMutexType6UnlockEv:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os24SdkConditionVariableType9TimedWaitERNS0_12SdkMutexTypeENS_8TimeSpanE
        .type   _ZN2nn2os24SdkConditionVariableType9TimedWaitERNS0_12SdkMutexTypeENS_8TimeSpanE, %function
_ZN2nn2os24SdkConditionVariableType9TimedWaitERNS0_12SdkMutexTypeENS_8TimeSpanE:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os24ReceiveLightMessageQueueEPmPNS0_21LightMessageQueueTypeE
        .type   _ZN2nn2os24ReceiveLightMessageQueueEPmPNS0_21LightMessageQueueTypeE, %function
_ZN2nn2os24ReceiveLightMessageQueueEPmPNS0_21LightMessageQueueTypeE:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os24TrySendLightMessageQueueEPNS0_21LightMessageQueueTypeEm
        .type   _ZN2nn2os24TrySendLightMessageQueueEPNS0_21LightMessageQueueTypeEm, %function
_ZN2nn2os24TrySendLightMessageQueueEPNS0_21LightMessageQueueTypeEm:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os20InitializeLightEventEPNS0_14LightEventTypeEbNS0_14EventClearModeE
        .type   _ZN2nn2os20InitializeLightEventEPNS0_14LightEventTypeEbNS0_14EventClearModeE, %function
_ZN2nn2os20InitializeLightEventEPNS0_14LightEventTypeEbNS0_14EventClearModeE:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os16SignalLightEventEPNS0_14LightEventTypeE
        .type   _ZN2nn2os16SignalLightEventEPNS0_14LightEventTypeE, %function
_ZN2nn2os16SignalLightEventEPNS0_14LightEventTypeE:
        mov     w0, #0x77
        ret
        .global _ZN2nn2os14WaitLightEventEPNS0_14LightEventTypeE
        .type   _ZN2nn2os14WaitLightEventEPNS0_14LightEventTypeE, %function
_ZN2nn2os14WaitLightEventEPNS0_14LightEventTypeE:
        mov     w0, #0x77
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
label:  .asciz  "SDK MW+Vendor+VendorSdk_nnSdk-9_3_0"

        .data
        .p2align 4
res:    .space  0x40                    // the results
cs:     .word   0                       // the critical section
cv:     .word   0                       // its condition variable
cv2:    .word   0                       // the SdkConditionVariable
mtx:    .word   0                       // the SdkMutex
ev:     .space  0x10                    // the light event
sem:    .space  0x20                    // the light semaphore: its count 0
        .p2align 3
queue:  .quad   0                       // the light message queue: its buffer (set at start), room for 4
        .word   4, 0, 0, 0
        .space  0x18
qbuf:   .space  0x20

        .bss
        .p2align 4
stack:  .space  0x4000
stack_top:
