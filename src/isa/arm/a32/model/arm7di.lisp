;;;; arm7di.lisp - the AArch32 model of the ARM7DI and ARM60 (Dreamcast AICA, 3DO): ARMv3.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARMv3 [ARMARM5] (32-bit configuration, PROG32/DATA32; 26-bit modes not
;;;; described) as the ARM60 and ARM7DI implement it: the A32 base alone,
;;;; with none of arch.lisp's ARMv3M, ARMv4, ARMv4T or later features. No
;;;; Thumb (every T16 and T32 encoding is UNDEFINED, BX is UNDEFINED, and an
;;;; ALU or load write to R15 never sets CPSR.T), no 64-bit long multiplies
;;;; (UMULL, UMLAL, SMULL, SMLAL: ARMv3M), no halfword or signed-byte loads
;;;; and stores (LDRH, LDRSB, LDRSH, STRH: ARMv4), no CLZ, BLX, BKPT, DSP,
;;;; media, exclusives, VFP or Advanced SIMD. No CP15: MRC and MCR to p14
;;;; and p15 are UNDEFINED. Its features:
;;;;
;;;;   :privileged  the processor modes, the banked registers, the SPSRs,
;;;;                exception entry and return, the IRQ and FIQ lines
;;;;                (mode.lisp, priv.lisp)
;;;;   :swp         SWP, SWPB
;;;;   :psr-tests   TST, TEQ, CMP and CMN with Rd 15 restore the CPSR from the
;;;;                SPSR (priv.lisp), ARMv3's P forms
;;;;   :wback-rt    a single load or store whose write-back is to the register
;;;;                it transfers runs in its order (ldst.lisp)
;;;;   :empty-list  an empty register list transfers the pc, Rn moving by 40h
;;;;                (ldm.lisp)
;;;;
;;;; and the 3-stage pipeline offsets of the ARM6/ARM7 cores: a store of R15
;;;; gives the instruction's address + 12 (:pc-store-offset), and a
;;;; register-shifted register form reads R15 as Rn or Rm as + 12
;;;; (:pc-shift-offset, int.lisp), as arm7tdmi.lisp.

(in-package :isa.a32)

(defmodel arm7di :family a32 :isa (a32 t32 t16)
  :doc "ARM7DI / ARM60: ARMv3, A32 only (no Thumb, no MULL, no halfword loads/stores), no coprocessor"
  :features (:privileged :swp :psr-tests :wback-rt :empty-list)
  :pc-store-offset 12
  :pc-shift-offset 12)
