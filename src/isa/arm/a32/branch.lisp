;;;; branch.lisp - AArch32 branches: the Sail's execute functions, and A32's encodings of them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As int.lisp. A branch writes the next pc through BRANCH-TO
;;;; (DEFCONTROL); one that changes the instruction set writes CPSR.T as
;;;; well. LINK-ADDRESS is the next instruction's address (the step sets it
;;;; for a 2-byte or a 4-byte instruction): LR is it in A32, with bit 0 set
;;;; in Thumb (the Sail's PC - 4 and PC<31:1>:'1', PC - 2 for T16's BLX).

(in-package :isa.a32)

;; the return address an instruction of the set in scope writes to LR
(defmacro return-address (&environment env)
  (if (thumb-in-scope-p env) `(logior (link-address) 1) `(link-address)))

;;; ---- the execute functions ---------------------------------------------------------

;; B ([instrs32] B_Op_A): BranchWritePC(PC + imm32)
(defmacro b-op (imm32) `(branch-write-pc (wrap 32 (+ (pc-value) ,imm32))))

;; BL, BLX (immediate) ([instrs32] BL_i_Op_A): LR, then to Align(PC, 4) +
;; imm32 in A32 or PC + imm32 in Thumb, the target's set selected first,
;; so BranchWritePC aligns the target as that set does
(defmacro bl-op (imm32 target-thumb)
  (let ((g (gensym "T")))
    `(let ((,g (wrap 32 (+ ,(if target-thumb '(pc-value) '(pc-align4)) ,imm32))))
       (set-r 14 (return-address))
       (set-reg-field cpsr thumb ,(if target-thumb 1 0))
       (branch-to (logand ,g ,(if target-thumb #xFFFFFFFE #xFFFFFFFC))))))

;; BX ([instrs32] BX_Op_A): BXWritePC(Rm)
(defmacro bx-op (m) `(bx-write-pc (r ,m)))

;; BLX (register) ([instrs32] BLX_r_Op_A): Rm read before LR is written (BLX LR)
(defmacro blx-op (m)
  (let ((g (gensym "T")))
    `(let ((,g (r ,m)))
       (set-r 14 (return-address))
       (bx-write-pc ,g))))

;;; ---- A32 ------------------------------------------------------------------------------
;; imm24:'00' sign-extended (+-32 MiB); BLX (immediate) is unconditional,
;; its H the target's bit 1
(defa32 b-a1 (b-op (sext 26 (ash imm24 2))))
(defa32 bl-i-a1 (bl-op (sext 26 (ash imm24 2)) nil))
(defa32 bl-i-a2 (bl-op (sext 26 (logior (ash imm24 2) (ash h 1))) t))
(defa32 bx-a1 (bx-op rm))
(defa32 blx-r-a1 (if (= rm 15) (raise :unpredictable) (blx-op rm)))
;; BXJ (ARMv5TEJ: [ARMARM5] A4.1.11, [ARMARM7] A8.8.29; not in the Sail):
;; with Jazelle disabled (no bytecode state described), behaves as BX Rm; Rm 15 is UNPREDICTABLE
(defa32enc bxj-a1 "cond:4 000100101111111111110010 rm:4" :set a32 :sail nil)
(defa32 bxj-a1 (:feature :jazelle) (if (= rm 15) (raise :unpredictable) (bx-op rm)))
