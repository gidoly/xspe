// SPDX-License-Identifier: GPL-3.0-or-later
// Host-mode weak nn hooks test (nnweak.lisp): exercises all 10 weakened
// boot-frozen nn hooks (InternalCriticalSection Initialize/Enter/TryEnter/
// Leave/IsLockedByCurrentThread, SdkMutexType Initialize/Lock/TryLock/Unlock,
// std::chrono::steady_clock::now, nn::os::GetCurrentCoreNumber) across
// concurrent host threads, contended fallback + handoff, SdkMutexType
// self-reentry/non-owner hook-original fallback, and hook-restore invalidation.
        .section .text.crt0, "ax"
        .global _start
_start: b       start
        .word   __mod0 - _start
        .space  0x78
start:
        adrp    x20, res
        add     x20, x20, :lo12:res
        cmp     x0, #1
        b.eq    part1
        cmp     x0, #2
        b.eq    part2
        cmp     x0, #3
        b.eq    part3
        cmp     x0, #4
        b.eq    part4
        svc     #0x7
        b       .

// ---- Part 1: 3 concurrent threads x 300 iterations x 14 weak nn hook calls ----
part1:
        // create worker 1 (arg 1, core 1)
        adr     x1, p1_worker
        mov     x2, #1
        adrp    x3, stack1_top
        add     x3, x3, :lo12:stack1_top
        mov     w4, #44
        mov     w5, #1
        svc     #0x8
        mov     w21, w1
        mov     w0, w21
        svc     #0x9
        // create worker 2 (arg 2, core 2)
        adr     x1, p1_worker
        mov     x2, #2
        adrp    x3, stack2_top
        add     x3, x3, :lo12:stack2_top
        mov     w4, #44
        mov     w5, #2
        svc     #0x8
        mov     w22, w1
        mov     w0, w22
        svc     #0x9
        // main runs worker loop as tid 0 on core 0
        mov     x0, #0
        bl      p1_run_loop
        str     w0, [x20, #0]
        // verify steady_clock::now strictly advances across a 2 ms sleep
        bl      _ZNSt3__16chrono12steady_clock3nowEv
        mov     x23, x0
        mov     x0, #0x8480
        movk    x0, #0x1e, lsl #16      // 2000000 ns
        svc     #0xB
        bl      _ZNSt3__16chrono12steady_clock3nowEv
        cmp     x0, x23
        cset    w9, hi
        str     w9, [x20, #0x0C]
        // join worker 1 and worker 2
        str     w21, [x20, #0x40]
        add     x1, x20, #0x40
        mov     w2, #1
        mov     x3, #-1
        svc     #0x18
        str     w22, [x20, #0x44]
        add     x1, x20, #0x44
        mov     w2, #1
        mov     x3, #-1
        svc     #0x18
        svc     #0x7
        b       .

p1_worker:
        adrp    x20, res
        add     x20, x20, :lo12:res
        mov     x19, x0                 // tid 1 or 2
        bl      p1_run_loop
        str     w0, [x20, x19, lsl #2]
        svc     #0xA
        b       .

// p1_run_loop(x0 = idx 0..2) -> w0 = 1 if all 300 iterations passed, else 0
p1_run_loop:
        stp     x29, x30, [sp, #-64]!
        stp     x19, x20, [sp, #16]
        stp     x21, x22, [sp, #32]
        stp     x23, x24, [sp, #48]
        mov     x19, x0                 // expected core = idx (0, 1, 2)
        adrp    x21, p1_cs
        add     x21, x21, :lo12:p1_cs
        add     x21, x21, x19, lsl #6   // private 64B-spaced cs
        adrp    x22, p1_mtx
        add     x22, x22, :lo12:p1_mtx
        add     x22, x22, x19, lsl #6   // private 64B-spaced mtx
        mov     x23, #0                 // last steady_clock::now
        mov     w24, #300               // iterations
        mov     w20, #1                 // ok flag
p1_iter:
        // 1. InternalCriticalSection::Initialize
        mov     x0, x21
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon10InitializeEv
        // 2. InternalCriticalSection::Enter
        mov     x0, x21
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv
        // 3. InternalCriticalSection::IsLockedByCurrentThread -> 1
        mov     x0, x21
        bl      _ZNK2nn2os6detail36InternalCriticalSectionImplByHorizon23IsLockedByCurrentThreadEv
        cmp     w0, #1
        b.eq    1f
        mov     w20, #0
1:      // 4. InternalCriticalSection::Leave
        mov     x0, x21
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv
        // 5. InternalCriticalSection::IsLockedByCurrentThread -> 0
        mov     x0, x21
        bl      _ZNK2nn2os6detail36InternalCriticalSectionImplByHorizon23IsLockedByCurrentThreadEv
        cmp     w0, #0
        b.eq    2f
        mov     w20, #0
2:      // 6. InternalCriticalSection::TryEnter -> 1
        mov     x0, x21
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon8TryEnterEv
        cmp     w0, #1
        b.eq    3f
        mov     w20, #0
3:      // 7. InternalCriticalSection::Leave
        mov     x0, x21
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv
        // 8. SdkMutexType::Initialize
        mov     x0, x22
        bl      _ZN2nn2os12SdkMutexType10InitializeEv
        // 9. SdkMutexType::Lock
        mov     x0, x22
        bl      _ZN2nn2os12SdkMutexType4LockEv
        // 10. SdkMutexType::Unlock
        mov     x0, x22
        bl      _ZN2nn2os12SdkMutexType6UnlockEv
        // 11. SdkMutexType::TryLock -> 1
        mov     x0, x22
        bl      _ZN2nn2os12SdkMutexType7TryLockEv
        cmp     w0, #1
        b.eq    4f
        mov     w20, #0
4:      // 12. SdkMutexType::Unlock
        mov     x0, x22
        bl      _ZN2nn2os12SdkMutexType6UnlockEv
        // 13. std::chrono::steady_clock::now -> monotonic
        bl      _ZNSt3__16chrono12steady_clock3nowEv
        cmp     x0, x23
        b.hs    5f
        mov     w20, #0
5:      mov     x23, x0
        // 14. nn::os::GetCurrentCoreNumber -> matches core 0..2
        bl      _ZN2nn2os20GetCurrentCoreNumberEv
        cmp     w0, w19
        b.eq    6f
        mov     w20, #0
6:      subs    w24, w24, #1
        b.ne    p1_iter
        mov     w0, w20
        ldp     x23, x24, [sp, #48]
        ldp     x21, x22, [sp, #32]
        ldp     x19, x20, [sp, #16]
        ldp     x29, x30, [sp], #64
        ret

// ---- Part 2: Contended mutual exclusion + TryEnter/TryLock false + handoff ----
part2:
        adrp    x21, p2_cs
        add     x21, x21, :lo12:p2_cs
        adrp    x22, p2_mtx
        add     x22, x22, :lo12:p2_mtx
        adrp    x23, p2_hand_cs
        add     x23, x23, :lo12:p2_hand_cs
        adrp    x24, p2_hand_mtx
        add     x24, x24, :lo12:p2_hand_mtx
        adrp    x27, p2_other_cs
        add     x27, x27, :lo12:p2_other_cs
        mov     x0, x21
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon10InitializeEv
        mov     x0, x22
        bl      _ZN2nn2os12SdkMutexType10InitializeEv
        mov     x0, x23
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon10InitializeEv
        mov     x0, x24
        bl      _ZN2nn2os12SdkMutexType10InitializeEv
        mov     x0, x27
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon10InitializeEv
        // Main holds hand_cs, hand_mtx, and other_cs before starting B
        mov     x0, x23
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv
        mov     x0, x24
        bl      _ZN2nn2os12SdkMutexType4LockEv
        mov     x0, x27
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv
        // Start worker B on core 1
        adr     x1, p2_worker
        mov     x2, #0
        adrp    x3, stack1_top
        add     x3, x3, :lo12:stack1_top
        mov     w4, #44
        mov     w5, #1
        svc     #0x8
        mov     w25, w1
        mov     w0, w25
        svc     #0x9
        // Phase A: 200 contended increments on p2_cs and p2_mtx
        mov     w26, #200
p2_main_loop:
        mov     x0, x21
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv
        ldr     w9, [x20, #0x00]
        add     w9, w9, #1
        str     w9, [x20, #0x00]
        mov     x0, x21
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv
        mov     x0, x22
        bl      _ZN2nn2os12SdkMutexType4LockEv
        ldr     w9, [x20, #0x04]
        add     w9, w9, #1
        str     w9, [x20, #0x04]
        mov     x0, x22
        bl      _ZN2nn2os12SdkMutexType6UnlockEv
        subs    w26, w26, #1
        b.ne    p2_main_loop
        // Phase B: wait until B has finished TryEnter/TryLock and is about to block on hand_cs
p2_wait_try:
        add     x10, x20, #0x18
        ldar    w9, [x10]
        cbnz    w9, p2_try_done
        mov     x0, #0
        svc     #0xB
        b       p2_wait_try
p2_try_done:
        // wait until B is blocked on hand_cs (+handle-wait+ bit 30 set)
p2_wait_bit:
        ldar    w9, [x23]
        tbnz    w9, #30, p2_has_waiter
        mov     x0, #0
        svc     #0xB
        b       p2_wait_bit
p2_has_waiter:
        // owner calls IsLockedByCurrentThread while +handle-wait+ is set -> must be 1
        mov     x0, x23
        bl      _ZNK2nn2os6detail36InternalCriticalSectionImplByHorizon23IsLockedByCurrentThreadEv
        str     w0, [x20, #0x24]
        mov     x0, x23
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv
        // wait until B got hand_cs and is about to block on hand_mtx
p2_wait_cs:
        add     x10, x20, #0x10
        ldar    w9, [x10]
        cbnz    w9, p2_got_cs
        mov     x0, #0
        svc     #0xB
        b       p2_wait_cs
p2_got_cs:
        mov     x0, #0x8480
        movk    x0, #0x1e, lsl #16      // 2000000 ns
        svc     #0xB
        mov     x0, x24
        bl      _ZN2nn2os12SdkMutexType6UnlockEv
        // join B
        str     w25, [x20, #0x40]
        add     x1, x20, #0x40
        mov     w2, #1
        mov     x3, #-1
        svc     #0x18
        ldr     w9, [x23]
        str     w9, [x20, #0x1C]
        ldr     w9, [x24]
        str     w9, [x20, #0x20]
        ldr     w9, [x27]
        str     w9, [x20, #0x28]
        svc     #0x7
        b       .

p2_worker:
        adrp    x20, res
        add     x20, x20, :lo12:res
        adrp    x21, p2_cs
        add     x21, x21, :lo12:p2_cs
        adrp    x22, p2_mtx
        add     x22, x22, :lo12:p2_mtx
        adrp    x23, p2_hand_cs
        add     x23, x23, :lo12:p2_hand_cs
        adrp    x24, p2_hand_mtx
        add     x24, x24, :lo12:p2_hand_mtx
        mov     w26, #200
p2_b_loop:
        mov     x0, x21
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv
        ldr     w9, [x20, #0x00]
        add     w9, w9, #1
        str     w9, [x20, #0x00]
        mov     x0, x21
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv
        mov     x0, x22
        bl      _ZN2nn2os12SdkMutexType4LockEv
        ldr     w9, [x20, #0x04]
        add     w9, w9, #1
        str     w9, [x20, #0x04]
        mov     x0, x22
        bl      _ZN2nn2os12SdkMutexType6UnlockEv
        subs    w26, w26, #1
        b.ne    p2_b_loop
        // Phase B: TryEnter and TryLock while main holds hand_cs and hand_mtx (must return 0, not 0x77!)
        mov     x0, x23
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon8TryEnterEv
        str     w0, [x20, #0x08]
        mov     x0, x24
        bl      _ZN2nn2os12SdkMutexType7TryLockEv
        str     w0, [x20, #0x0C]
        // Non-owner InternalCriticalSection::Leave on other_cs held by main -> must fall back and free it
        adrp    x0, p2_other_cs
        add     x0, x0, :lo12:p2_other_cs
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv
        mov     w9, #1
        add     x10, x20, #0x18
        stlr    w9, [x10]
        // Block on hand_cs until main hands it over
        mov     x0, x23
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv
        mov     x0, x23
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv
        mov     w9, #1
        add     x10, x20, #0x10
        stlr    w9, [x10]
        // Block on hand_mtx until main hands it over
        mov     x0, x24
        bl      _ZN2nn2os12SdkMutexType4LockEv
        mov     x0, x24
        bl      _ZN2nn2os12SdkMutexType6UnlockEv
        mov     w9, #1
        add     x10, x20, #0x14
        stlr    w9, [x10]
        svc     #0xA
        b       .

// ---- Part 3: SdkMutexType self-reentry & non-owner fallback -> hook-original ----
part3:
        adrp    x21, p3_mtx
        add     x21, x21, :lo12:p3_mtx
        mov     x0, x21
        bl      _ZN2nn2os12SdkMutexType10InitializeEv
        mov     x0, x21
        bl      _ZN2nn2os12SdkMutexType4LockEv
        // Self-reentry TryLock: must fall back to hook-original (stub returns 0x77)
        mov     x0, x21
        bl      _ZN2nn2os12SdkMutexType7TryLockEv
        str     w0, [x20, #0x00]
        // Self-reentry Lock: must fall back to hook-original (stub stores 0x66 at res+0x08)
        mov     x0, x21
        bl      _ZN2nn2os12SdkMutexType4LockEv
        // Normal unlock (weak)
        mov     x0, x21
        bl      _ZN2nn2os12SdkMutexType6UnlockEv
        // Non-owner Unlock: must fall back to hook-original (stub stores 0x88 at res+0x04)
        mov     x0, x21
        bl      _ZN2nn2os12SdkMutexType6UnlockEv
        svc     #0x7
        b       .

// ---- Part 4: after hook-restore overwrites steady_clock::now -> detour runs, 0 weak calls ----
part4:
        bl      _ZNSt3__16chrono12steady_clock3nowEv
        str     w0, [x20, #0x00]
        adrp    x21, p3_mtx
        add     x21, x21, :lo12:p3_mtx
        mov     x0, x21
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon10InitializeEv
        mov     x0, x21
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv
        mov     x0, x21
        bl      _ZNK2nn2os6detail36InternalCriticalSectionImplByHorizon23IsLockedByCurrentThreadEv
        str     w0, [x20, #0x04]
        mov     x0, x21
        bl      _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv
        svc     #0x7
        b       .

// ---- Exported nn stubs (nop first so hook-original trampoline is always valid) ----
        .global _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon10InitializeEv
        .type   _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon10InitializeEv, %function
_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon10InitializeEv:
        nop
        mov     w0, #0x77
        ret
        .global _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv
        .type   _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv, %function
_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv:
        nop
        mov     w0, #0x77
        ret
        .global _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon8TryEnterEv
        .type   _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon8TryEnterEv, %function
_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon8TryEnterEv:
        nop
        mov     w0, #0x77
        ret
        .global _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv
        .type   _ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv, %function
_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv:
        nop
        mov     w0, #0x77
        ret
        .global _ZNK2nn2os6detail36InternalCriticalSectionImplByHorizon23IsLockedByCurrentThreadEv
        .type   _ZNK2nn2os6detail36InternalCriticalSectionImplByHorizon23IsLockedByCurrentThreadEv, %function
_ZNK2nn2os6detail36InternalCriticalSectionImplByHorizon23IsLockedByCurrentThreadEv:
        nop
        mov     w0, #0x77
        ret
        .global _ZN2nn2os6detail38InternalConditionVariableImplByHorizon6SignalEv
        .type   _ZN2nn2os6detail38InternalConditionVariableImplByHorizon6SignalEv, %function
_ZN2nn2os6detail38InternalConditionVariableImplByHorizon6SignalEv:
        nop
        mov     w0, #0x77
        ret
        .global _ZN2nn2os6detail38InternalConditionVariableImplByHorizon9BroadcastEv
        .type   _ZN2nn2os6detail38InternalConditionVariableImplByHorizon9BroadcastEv, %function
_ZN2nn2os6detail38InternalConditionVariableImplByHorizon9BroadcastEv:
        nop
        mov     w0, #0x77
        ret
        .global _ZN2nn2os6detail38InternalConditionVariableImplByHorizon4WaitEPNS1_23InternalCriticalSectionE
        .type   _ZN2nn2os6detail38InternalConditionVariableImplByHorizon4WaitEPNS1_23InternalCriticalSectionE, %function
_ZN2nn2os6detail38InternalConditionVariableImplByHorizon4WaitEPNS1_23InternalCriticalSectionE:
        nop
        mov     w0, #0x77
        ret
        .global _ZN2nn2os6detail38InternalConditionVariableImplByHorizon9TimedWaitEPNS1_23InternalCriticalSectionERKNS1_13TimeoutHelperE
        .type   _ZN2nn2os6detail38InternalConditionVariableImplByHorizon9TimedWaitEPNS1_23InternalCriticalSectionERKNS1_13TimeoutHelperE, %function
_ZN2nn2os6detail38InternalConditionVariableImplByHorizon9TimedWaitEPNS1_23InternalCriticalSectionERKNS1_13TimeoutHelperE:
        nop
        mov     w0, #0x77
        ret
        .global _ZN2nn2os12SdkMutexType10InitializeEv
        .type   _ZN2nn2os12SdkMutexType10InitializeEv, %function
_ZN2nn2os12SdkMutexType10InitializeEv:
        nop
        mov     w0, #0x77
        ret
        .global _ZN2nn2os12SdkMutexType4LockEv
        .type   _ZN2nn2os12SdkMutexType4LockEv, %function
_ZN2nn2os12SdkMutexType4LockEv:
        nop
        adrp    x9, res
        add     x9, x9, :lo12:res
        mov     w10, #0x66
        str     w10, [x9, #0x08]
        ret
        .global _ZN2nn2os12SdkMutexType7TryLockEv
        .type   _ZN2nn2os12SdkMutexType7TryLockEv, %function
_ZN2nn2os12SdkMutexType7TryLockEv:
        nop
        mov     w0, #0x77
        ret
        .global _ZN2nn2os12SdkMutexType6UnlockEv
        .type   _ZN2nn2os12SdkMutexType6UnlockEv, %function
_ZN2nn2os12SdkMutexType6UnlockEv:
        nop
        adrp    x9, res
        add     x9, x9, :lo12:res
        mov     w10, #0x88
        str     w10, [x9, #0x04]
        ret
        .global _ZNSt3__16chrono12steady_clock3nowEv
        .type   _ZNSt3__16chrono12steady_clock3nowEv, %function
_ZNSt3__16chrono12steady_clock3nowEv:
        nop
        mov     w0, #0x77
        ret
        .global _ZN2nn2os20GetCurrentCoreNumberEv
        .type   _ZN2nn2os20GetCurrentCoreNumberEv, %function
_ZN2nn2os20GetCurrentCoreNumberEv:
        nop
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
        .p2align 6
res:    .space  0x80
        .p2align 6
p1_cs:  .space  0x100
        .p2align 6
p1_mtx: .space  0x100
        .p2align 6
p2_cs:  .word   0
        .p2align 6
p2_mtx: .word   0
        .p2align 6
p2_hand_cs:  .word 0
        .p2align 6
p2_hand_mtx: .word 0
        .p2align 6
p2_other_cs: .word 0
        .p2align 6
p3_mtx: .word   0

        .bss
        .p2align 4
stack1: .space  0x4000
stack1_top:
stack2: .space  0x4000
stack2_top:
