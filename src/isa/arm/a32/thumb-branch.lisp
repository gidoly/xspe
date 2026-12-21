;;;; thumb-branch.lisp - T32's and T16's branches and IT: their decode, on branch.lisp's execute functions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As thumb-int.lisp. A branch in an IT block is UNPREDICTABLE unless it
;;;; is the block's last instruction; B<c> (T1, T3), CBZ, CBNZ and IT are
;;;; UNPREDICTABLE in one at all. B<c>'s T1 and T3 encodings carry their own
;;;; condition (:own-cond), and so do IT and BKPT (none: they run
;;;; whatever the block's). T32's 24-bit offsets are S:I1:I2:imm10:imm11,
;;;; I1 = NOT(J1 XOR S), I2 = NOT(J2 XOR S).

(in-package :isa.a32)

;; S:I1:I2 of T32's branches, as the top three bits of an offset
(defmacro i1 () '(- 1 (logxor j1 s)))
(defmacro i2 () '(- 1 (logxor j2 s)))

;;; ---- B --------------------------------------------------------------------------------------
;; T1: cond 1110 is UDF's encoding and 1111 SVC's, taken first
(deft16 b-t1 (:own-cond t)
  (when (condition-holds cond)
    (if (in-it-block) (raise :unpredictable) (b-op (sext 9 (ash imm8 1))))))
(deft16 b-t2 (if (it-not-last) (raise :unpredictable) (b-op (sext 12 (ash imm11 1)))))
;; T3: S:J2:J1:imm6:imm11:'0'; cond 111x is another group's (the hints, MRS
;; and MSR are more specific; the barriers are not described: UNDEFINED here)
(deft32 b-t3 (:own-cond t)
  (if (= (ash cond -1) 7)
      (raise :illegal)
      (when (condition-holds cond)
        (if (in-it-block)
            (raise :unpredictable)
            (b-op (sext 21 (logior (ash s 20) (ash j2 19) (ash j1 18) (ash imm6 12) (ash imm11 1))))))))
(deft32 b-t4 (if (it-not-last) (raise :unpredictable)
                 (b-op (sext 25 (logior (ash s 24) (ash (i1) 23) (ash (i2) 22) (ash imm10 12) (ash imm11 1))))))

;;; ---- BL, BLX (immediate) ------------------------------------------------------------------
(deft32 bl-i-t1 (if (it-not-last) (raise :unpredictable)
                    (bl-op (sext 25 (logior (ash s 24) (ash (i1) 23) (ash (i2) 22) (ash imm10 12) (ash imm11 1))) t)))
;; BLX to A32: H must be 0 (UNDEFINED); the target is Align(PC, 4) + the offset
(deft32 bl-i-t2 (cond ((= h 1) (raise :illegal))
                      ((it-not-last) (raise :unpredictable))
                      (t (bl-op (sext 25 (logior (ash s 24) (ash (i1) 23) (ash (i2) 22) (ash imm10h 12) (ash imm10l 2))) nil))))

;;; ---- BL and BLX (immediate) as two halves (before ARMv6T2) ----------------------------------
;; [ARMARM5] A7.1.17: a model without :thumb2 has no 32-bit Thumb
;; instruction; BL and BLX (immediate) are two 16-bit instructions, H (bits
;; 12-11) telling which. The first (H 10) puts the high part of the offset
;; in LR, PC + SignExtend(offset << 12); the second (H 11, BL; H 01, BLX)
;; branches to LR + (offset << 1) (BLX: word-aligned, to A32) and leaves
;; the next instruction's address, bit 0 set, in LR. Each half is an
;; instruction of its own (an exception between them is taken, and a
;; second half alone runs on whatever LR holds), so the model does not
;; join them; a pair is what the assembler gives.
;; The halves are not in the Sail (ARMv8's T32 BL replaced them).
(defa32enc bl-hi-t1 "11110 offset:11" :set t16 :sail nil)
(defa32enc bl-lo-t1 "11111 offset:11" :set t16 :sail nil)
(defa32enc blx-lo-t1 "11101 offset:11" :set t16 :sail nil)
(deft16 bl-hi-t1 (:feature :bl-halves)
  (set-r 14 (wrap 32 (+ (pc-value) (sext 23 (ash offset 12))))))
(deft16 bl-lo-t1 (:feature :bl-halves)
  (let ((target (wrap 32 (+ (r 14) (ash offset 1)))))
    (set-r 14 (return-address))
    (branch-to (logand target #xFFFFFFFE))))
;; BLX's second half, ARMv5T: offset bit 0 set is UNDEFINED
(deft16 blx-lo-t1 (:feature :bl-halves :armv5t)
  (if (= (bit-at offset 0) 1)
      (raise :illegal)
      (let ((target (wrap 32 (+ (r 14) (ash offset 1)))))
        (set-r 14 (return-address))
        (set-reg-field cpsr thumb 0)
        (branch-to (logand target #xFFFFFFFC)))))

;;; ---- BX, BLX (register) --------------------------------------------------------------------
(deft16 bx-t1 (if (it-not-last) (raise :unpredictable) (bx-op rm)))
(deft16 blx-r-t1 (if (or (= rm 15) (it-not-last)) (raise :unpredictable) (blx-op rm)))

;;; ---- CBZ, CBNZ ([instrs32] CBNZ_Op_A) -------------------------------------------------------
;; forward only: to PC + i:imm5:'0' where Rn is zero (op 0, CBZ) or not (op 1, CBNZ)
(deft16 cbnz-t1 (if (in-it-block) (raise :unpredictable)
                    (when (= (b2i (/= (r rn) 0)) op)
                      (branch-write-pc (wrap 32 (+ (pc-value) (logior (ash i 6) (ash imm5 1))))))))

;;; ---- TBB, TBH ([instrs32] TBB_Op_A) ----------------------------------------------------------
;; to PC + twice the byte at Rn + Rm (TBB), or the halfword at Rn + 2 Rm (TBH)
(deft32 tbb-t1 (if (or (= rm 15) (it-not-last)) (raise :unpredictable)
                   (let ((count (if (= h 1)
                                    (mem 16 (wrap 32 (+ (r rn) (ash (r rm) 1))))
                                    (mem 8 (wrap 32 (+ (r rn) (r rm)))))))
                     (branch-write-pc (wrap 32 (+ (pc-value) (* 2 count)))))))

;;; ---- IT ---------------------------------------------------------------------------------------
;; ITSTATE := firstcond:mask (the step keeps it for the next instruction).
;; Mask 0000 is a hint's encoding, taken first; firstcond 1111, and AL with
;; more than one instruction, are UNPREDICTABLE, and so is IT in a block
(deft16 it-t1 (:own-cond t)
  (if (or (= firstcond 15) (and (= firstcond 14) (/= (popcnt 4 mask) 1)) (in-it-block))
      (raise :unpredictable)
      (set-itstate (logior (ash firstcond 4) mask))))
