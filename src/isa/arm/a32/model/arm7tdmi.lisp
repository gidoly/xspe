;;;; arm7tdmi.lisp - the AArch32 model of the ARM7TDMI: ARMv4T.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARMv4T [ARMARM5] as the ARM7TDMI implements it [ARM7TDMITRM]: the A32
;;;; (ARM) and T16 (Thumb) instruction sets and nothing after them. None of
;;;; arch.lisp's architecture features: CLZ, BLX, BKPT, the DSP additions,
;;;; LDRD, STRD, PLD, the media instructions, the exclusives, the hints,
;;;; Thumb-2, the VFP and Advanced SIMD are UNDEFINED. No CP15: MRC and MCR
;;;; to p14 and p15 are UNDEFINED [ARM7TDMITRM]. Its features:
;;;;
;;;;   :privileged  every processor mode, the banked registers, the SPSRs,
;;;;                exception entry and return, the IRQ and FIQ lines
;;;;                (mode.lisp, priv.lisp); the vector base (ARM-VBASE)
;;;;                is the machine's: 0, or #xFFFF0000 where its HIVECS
;;;;                input is high
;;;;   :swp         SWP, SWPB
;;;;   :bl-halves   Thumb's BL as two 16-bit instructions (thumb-branch.lisp);
;;;;                no Thumb instruction is 32 bits long
;;;;   :psr-tests   TST, TEQ, CMP and CMN with Rd 15 restore the CPSR from the
;;;;                SPSR (priv.lisp), the ARMv2 and ARMv3 P forms
;;;;   :wback-rt    a single load or store whose write-back is to the register
;;;;                it transfers runs in its order (ldst.lisp)
;;;;   :half-rotate LDRH from an odd address rotates the aligned halfword,
;;;;                LDRSH from one loads the byte (ldst.lisp)
;;;;   :empty-list  an empty register list transfers the pc, Rn moving by 40h
;;;;                (ldm.lisp)
;;;;
;;;; and ARMv4's behaviours (the models without :armv5t, :armv7): an
;;;; unaligned LDR rotates the aligned word, a load of the pc does not
;;;; interwork, LDM's write-back of a base it loads keeps the loaded value,
;;;; a store of R15 gives the instruction's address + 12
;;;; (:pc-store-offset), and a register-shifted register form reads R15 as
;;;; Rn or Rm as that address + 12 (:pc-shift-offset, int.lisp), where later
;;;; models are UNPREDICTABLE. The differences are tabled in
;;;; docs/a32-from-sail.md ("The models").

(in-package :isa.a32)

(defmodel arm7tdmi :family a32 :isa (a32 t32 t16)
  :doc "ARM7TDMI: ARMv4T, ARM and Thumb-1, every mode, no coprocessor"
  :features (:armv3m :armv4 :armv4t :privileged :swp :bl-halves :psr-tests :wback-rt :half-rotate :empty-list)
  :pc-store-offset 12
  :pc-shift-offset 12)
