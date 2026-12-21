;; The arm7di model (src/isa/a32/model/arm7di.lisp): ARMv3 with every
;; processor mode and no coprocessor. Words from llvm-mc (LLVM 23.1.6),
;; run by the step; values worked out by hand from [ARMARM5].
(in-package :isa.a32)

(defun mode () (arm-mode *cpu*))
(defun tbit () (ldb (byte 1 5) (arm-cpsr *cpu*)))

;;; ---- reset
(arm-reset *cpu*)
(want "reset: Supervisor, A32, I and F set" (logand (arm-cpsr *cpu*) #xFF) #xD3)
(want "  the pc at the vector base 0" (arm-pc *cpu*) 0)

;;; ---- ARMv3M, ARMv4, ARMv4T, ARMv5 and CP15 are UNDEFINED
;; ARMv3M long multiplies
(run #xE0810392 nil)
(want "umull r0, r1, r2, r3: undefined" (exc) +exc-illegal+)
(run #xE0A10392 nil)
(want "umlal r0, r1, r2, r3: undefined" (exc) +exc-illegal+)
(run #xE0C10392 nil)
(want "smull r0, r1, r2, r3: undefined" (exc) +exc-illegal+)
(run #xE0E10392 nil)
(want "smlal r0, r1, r2, r3: undefined" (exc) +exc-illegal+)
;; ARMv4 halfword and signed-byte loads and stores
(run #xE1D100B0 nil)
(want "ldrh r0, [r1]: undefined" (exc) +exc-illegal+)
(run #xE19100B2 nil)
(want "ldrh r0, [r1, r2]: undefined" (exc) +exc-illegal+)
(run #xE1D100D0 nil)
(want "ldrsb r0, [r1]: undefined" (exc) +exc-illegal+)
(run #xE19100D2 nil)
(want "ldrsb r0, [r1, r2]: undefined" (exc) +exc-illegal+)
(run #xE1D100F0 nil)
(want "ldrsh r0, [r1]: undefined" (exc) +exc-illegal+)
(run #xE19100F2 nil)
(want "ldrsh r0, [r1, r2]: undefined" (exc) +exc-illegal+)
(run #xE1C100B0 nil)
(want "strh r0, [r1]: undefined" (exc) +exc-illegal+)
(run #xE18100B2 nil)
(want "strh r0, [r1, r2]: undefined" (exc) +exc-illegal+)
;; ARMv4T BX and Thumb
(run #xE12FFF11 nil)
(want "bx r1: undefined" (exc) +exc-illegal+)
(run-t '(#x2001) nil)
(want "Thumb movs r0, #1: undefined" (exc) +exc-illegal+)
;; ARMv5T / ARMv5TE / ARMv5TEJ
(run #xE16F0F11 nil)
(want "clz r0, r1: undefined" (exc) +exc-illegal+)
(run #xE12FFF31 nil)
(want "blx r1: undefined" (exc) +exc-illegal+)
(run #xFA000440 nil)
(want "blx #0x1100 (cond 1111): undefined" (exc) +exc-illegal+)
(run #xE1020051 nil)
(want "qadd r0, r1, r2: undefined" (exc) +exc-illegal+)
(run #xE1C200D0 nil)
(want "ldrd r0, r1, [r2]: undefined" (exc) +exc-illegal+)
(run #xE12FFF21 nil)
(want "bxj r1: undefined" (exc) +exc-illegal+)
;; no CP15
(run #xEE110F10 'mrc-a1)
(want "mrc p15, 0, r0, c1, c0, 0: no CP15, undefined" (exc) +exc-illegal+)
(run #xEE010F10 'mcr-a1)
(want "mcr p15, 0, r0, c1, c0, 0: no CP15, undefined" (exc) +exc-illegal+)

;;; ---- ARMv3 ALU, MUL, MLA, loads, stores, SWP, PC writes
(setr 1 13) (setr 2 7) (setr 3 5)
(run #xE0000291 'mul-a1)
(want "mul r0, r1, r2" (rr 0) 91)
(run #xE0203291 'mla-a1)
(want "mla r0, r1, r2, r3" (rr 0) 96)
;; mov pc, r1 with bit 0 set: ARMv3 has no Thumb, aligns to 4 and keeps T clear
(setr 1 #x3001)
(run #xE1A0F001 'mov-r-a1)
(want "mov pc, r1 (0x3001): pc aligned" (arm-pc *cpu*) #x3000)
(want "  T stays 0 (no Thumb)" (tbit) 0)
;; ldr pc, [r1] with bit 0 set: aligns to 4 and keeps T clear
(wmem #x2000 #x3003) (setr 1 #x2000)
(run #xE591F000 'ldr-i-a1)
(want "ldr pc, [r1] (0x3003): pc aligned" (arm-pc *cpu*) #x3000)
(want "  T stays 0" (tbit) 0)
;; unaligned word LDR rotates
(wmem #x2000 #x11223344) (setr 1 #x2001)
(run #xE5910000 'ldr-i-a1)
(want "ldr r0, [r1] (0x2001): rotated" (rr 0) #x44112233)
;; str pc, [r1]: instruction address + 12
(setr 1 #x2010)
(run #xE581F000 'str-i-a1)
(want "str pc, [r1]: 0x1000 + 12" (rmem #x2010) #x100C)
;; ldmia r1!, {r0, r1, r2}: loaded value kept
(wmem #x2000 1) (wmem #x2004 2) (wmem #x2008 3) (setr 1 #x2000)
(run #xE8B10007 'ldm-a1)
(want "ldmia r1!, {r0-r2}: r1 loaded value" (rr 1) 2)
;; swp / swpb
(wmem #x2030 #xAABBCCDD) (setr 1 #x2030) (setr 2 #x55)
(run #xE1010092 'swp-a1)
(want "swp r0, r2, [r1]: r0" (rr 0) #xAABBCCDD)
(want "  the word" (rmem #x2030) #x55)
(setr 1 #x2031) (setr 2 #x1234)
(run #xE1410092 'swp-a1)
(want "swpb r0, r2, [r1] (0x2031): r0" (rr 0) 0)
(want "  the word" (rmem #x2030) #x3455)

;;; ---- MRS, MSR, modes, exceptions, interrupts
(run #xE10F0000 'mrs-a1)
(want "mrs r0, cpsr" (logand (rr 0) #xFF) #xD3)
;; switch to User mode, then SVC -> Supervisor
(run #xE321F010 'msr-i-a1)
(want "msr cpsr_c, #0x10: User" (mode) +mode-usr+)
(run #xEF000000 'svc-a1)
(want "svc #0: raised" (exc) +exc-syscall+)
(want "  taken" (arm-take-exception *cpu*) 1)
(want "  Supervisor" (mode) +mode-svc+)
(want "  lr_svc" (rr 14) #x1004)
(want "  pc vector 0x08" (arm-pc *cpu*) 8)
;; movs pc, lr back to User
(run #xE1B0F00E 'mov-r-a1)
(want "movs pc, lr: User" (mode) +mode-usr+)
(want "  pc" (arm-pc *cpu*) #x1004)
;; IRQ taken when I clear
(setf (arm-irq-line *cpu*) 1)
(wmem #x1000 #xE1A00000)
(setf (arm-pc *cpu*) #x1000 (arm-exc *cpu*) 0)
(arm-step *cpu*)
(want "irq: IRQ mode" (mode) +mode-irq+)
(want "  pc vector 0x18" (arm-pc *cpu*) #x18)
(setf (arm-irq-line *cpu*) 0)
;; cmp(p) pc, r0 (:psr-tests) restores CPSR from SPSR
(arm-set-spsr-of *cpu* #x13)
(run #xE15FF000 'testp-r-a1)
(want "cmp(p) pc, r0: Supervisor" (mode) +mode-svc+)
(finish)
