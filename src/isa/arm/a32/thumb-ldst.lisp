;;;; thumb-ldst.lisp - T32's and T16's loads and stores: their decode, on ldst.lisp's and ldm.lisp's execute functions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As thumb-int.lisp. T16's offsets are scaled by the access size; T32's
;;;; 8-bit forms take P U W (P 1 U 1 W 0 is the unprivileged form's
;;;; encoding, more specific; P 0 W 0 is UNDEFINED). Rn 1111 is the literal
;;;; form's encoding for a load, taken first, and UNDEFINED for a store; Rt
;;;; 1111 is a preload's for the byte and halfword loads, more specific. The
;;;; unprivileged forms are offset forms in Thumb, with no write-back. A
;;;; load of the pc in an IT block but not as its last instruction is
;;;; UNPREDICTABLE. PUSH and POP are STMDB and LDM of the SP, MemA's.

(in-package :isa.a32)

;; T32's P U W: index, add, write-back (W)
(defmacro t32-pw-undefined () '(and (= p 0) (= w 0)))

;; a byte or halfword load with Rt 1111 that no preload's encoding takes:
;; LDRSH's are the unallocated memory hints, NOPs (Arm ARM's T32 table);
;; the others set a bit the preload's encoding must have clear,
;; UNPREDICTABLE. Rt 15 is never written by them
(defmacro unless-rt15 ((&key hint) form)
  `(if (= rt 15) ,(if hint nil '(raise :unpredictable)) ,form))

;;; ---- T16 ------------------------------------------------------------------------------------
(deft16 ldr-i-t1 (load-op 4 nil rt rn (ash imm5 2) t t nil))
(deft16 ldr-i-t2 (load-op 4 nil rt 13 (ash imm8 2) t t nil))
(deft16 ldr-l-t1 (load-literal-op 4 nil rt t (ash imm8 2)))
(deft16 ldr-r-t1 (load-op 4 nil rt rn (r rm) t t nil))
(deft16 ldrb-i-t1 (load-op 1 nil rt rn imm5 t t nil))
(deft16 ldrb-r-t1 (load-op 1 nil rt rn (r rm) t t nil))
(deft16 ldrh-i-t1 (load-op 2 nil rt rn (ash imm5 1) t t nil))
(deft16 ldrh-r-t1 (load-op 2 nil rt rn (r rm) t t nil))
(deft16 ldrsb-r-t1 (load-op 1 t rt rn (r rm) t t nil))
(deft16 ldrsh-r-t1 (load-op 2 t rt rn (r rm) t t nil))
(deft16 str-i-t1 (store-op 4 rt rn (ash imm5 2) t t nil))
(deft16 str-i-t2 (store-op 4 rt 13 (ash imm8 2) t t nil))
(deft16 str-r-t1 (store-op 4 rt rn (r rm) t t nil))
(deft16 strb-i-t1 (store-op 1 rt rn imm5 t t nil))
(deft16 strb-r-t1 (store-op 1 rt rn (r rm) t t nil))
(deft16 strh-i-t1 (store-op 2 rt rn (ash imm5 1) t t nil))
(deft16 strh-r-t1 (store-op 2 rt rn (r rm) t t nil))
;; LDM writes back where Rn is not in the list; STM always; an empty list is UNPREDICTABLE, but the
;; ARM7TDMI's (ldm.lisp, IF-EMPTY-LIST), which stores the instruction's address + 6
(deft16 ldm-t1 (if-empty-list ((empty-list-op rn t t :ia nil))
                 (ldm-op rn register-list (= (bit-at register-list rn) 0) :ia)))
(deft16 stm-t1 (if-empty-list ((empty-list-op rn nil t :ia (wrap 32 (+ (insn-pc) 6))))
                 (stm-op rn register-list t :ia)))
;; POP's P is the pc (bit 15), PUSH's M the LR (bit 14); P and M 0 with an empty list are the empty list's
(deft16 pop-t1
  (let ((list (logior (ash p 15) register-list)))
    (cond ((and (= p 1) (it-not-last)) (raise :unpredictable))
          ((= list 0) (on-empty-list (empty-list-op 13 t t :ia nil)))
          (t (ldm-op 13 list t :ia)))))
(deft16 push-t1
  (let ((list (logior (ash m 14) register-list)))
    (if (= list 0)
        (on-empty-list (empty-list-op 13 nil t :db (wrap 32 (+ (insn-pc) 6))))
        (stm-op 13 list t :db))))

;;; ---- T32: words ---------------------------------------------------------------------------
(deft32 ldr-i-t3 (unpredictable-if (and (= rt 15) (it-not-last)) (load-op 4 nil rt rn imm12 t t nil)))
(deft32 ldr-i-t4 (if (t32-pw-undefined) (raise :illegal)
                     (unpredictable-if (or (and (= w 1) (= rn rt)) (and (= rt 15) (it-not-last)))
                       (load-op 4 nil rt rn imm8 (= u 1) (= p 1) (= w 1)))))
(deft32 ldr-l-t2 (unpredictable-if (and (= rt 15) (it-not-last)) (load-literal-op 4 nil rt (= u 1) imm12)))
(deft32 ldr-r-t2 (unpredictable-if (or (= rm 15) (and (= rt 15) (it-not-last)))
                   (load-op 4 nil rt rn (wrap 32 (ash (r rm) imm2)) t t nil)))
(deft32 ldrt-t1 (unpredictable-if (= rt 15) (load-op 4 nil rt rn imm8 t t nil)))
(deft32 str-i-t3 (if (= rn 15) (raise :illegal) (unpredictable-if (= rt 15) (store-op 4 rt rn imm12 t t nil))))
(deft32 str-i-t4 (if (or (= rn 15) (t32-pw-undefined)) (raise :illegal)
                     (unpredictable-if (or (= rt 15) (and (= w 1) (= rn rt)))
                       (store-op 4 rt rn imm8 (= u 1) (= p 1) (= w 1)))))
(deft32 str-r-t2 (if (= rn 15) (raise :illegal)
                     (unpredictable-if (or (= rt 15) (= rm 15)) (store-op 4 rt rn (wrap 32 (ash (r rm) imm2)) t t nil))))
(deft32 strt-t1 (if (= rn 15) (raise :illegal) (unpredictable-if (= rt 15) (store-op 4 rt rn imm8 t t nil))))

;;; ---- T32: bytes and halfwords ---------------------------------------------------------------
;; the 12-bit offset forms (Rt 1111 is a preload's, Rn 1111 the literal's)
(deft32 ldrb-i-t2 (unless-rt15 () (load-op 1 nil rt rn imm12 t t nil)))
(deft32 ldrh-i-t2 (unless-rt15 () (load-op 2 nil rt rn imm12 t t nil)))
(deft32 ldrsb-i-t1 (unless-rt15 () (load-op 1 t rt rn imm12 t t nil)))
(deft32 ldrsh-i-t1 (unless-rt15 (:hint t) (load-op 2 t rt rn imm12 t t nil)))
;; the 8-bit offset forms: Rt 15 with write-back, and a write-back to Rt, are UNPREDICTABLE
(defmacro t32-load8 (size signed &optional hint)
  `(if (t32-pw-undefined) (raise :illegal)
       (unpredictable-if (or (and (= rt 15) (= w 1)) (and (= w 1) (= rn rt)))
         (unless-rt15 (:hint ,hint) (load-op ,size ,signed rt rn imm8 (= u 1) (= p 1) (= w 1))))))
(deft32 ldrb-i-t3 (t32-load8 1 nil))
(deft32 ldrh-i-t3 (t32-load8 2 nil))
(deft32 ldrsb-i-t2 (t32-load8 1 t))
(deft32 ldrsh-i-t2 (t32-load8 2 t t))
(deft32 ldrb-l-t1 (unless-rt15 () (load-literal-op 1 nil rt (= u 1) imm12)))
(deft32 ldrh-l-t1 (unless-rt15 () (load-literal-op 2 nil rt (= u 1) imm12)))
(deft32 ldrsb-l-t1 (unless-rt15 () (load-literal-op 1 t rt (= u 1) imm12)))
(deft32 ldrsh-l-t1 (unless-rt15 (:hint t) (load-literal-op 2 t rt (= u 1) imm12)))
(defmacro t32-load-reg (size signed &optional hint)
  `(unpredictable-if (= rm 15)
     (unless-rt15 (:hint ,hint) (load-op ,size ,signed rt rn (wrap 32 (ash (r rm) imm2)) t t nil))))
(deft32 ldrb-r-t2 (t32-load-reg 1 nil))
(deft32 ldrh-r-t2 (t32-load-reg 2 nil))
(deft32 ldrsb-r-t2 (t32-load-reg 1 t))
(deft32 ldrsh-r-t2 (t32-load-reg 2 t t))
(deft32 ldrbt-t1 (unpredictable-if (= rt 15) (load-op 1 nil rt rn imm8 t t nil)))
(deft32 ldrht-t1 (unpredictable-if (= rt 15) (load-op 2 nil rt rn imm8 t t nil)))
(deft32 ldrsbt-t1 (unpredictable-if (= rt 15) (load-op 1 t rt rn imm8 t t nil)))
(deft32 ldrsht-t1 (unpredictable-if (= rt 15) (load-op 2 t rt rn imm8 t t nil)))
(defmacro t32-store (size offset &key pw)
  `(if (or (= rn 15) ,@(when pw '((t32-pw-undefined)))) (raise :illegal)
       (unpredictable-if (or (= rt 15) ,@(when pw '((and (= w 1) (= rn rt)))))
         (store-op ,size rt rn ,offset ,@(if pw '((= u 1) (= p 1) (= w 1)) '(t t nil))))))
(deft32 strb-i-t2 (t32-store 1 imm12))
(deft32 strh-i-t2 (t32-store 2 imm12))
(deft32 strb-i-t3 (t32-store 1 imm8 :pw t))
(deft32 strh-i-t3 (t32-store 2 imm8 :pw t))
(deft32 strb-r-t2 (if (= rn 15) (raise :illegal)
                      (unpredictable-if (or (= rt 15) (= rm 15)) (store-op 1 rt rn (wrap 32 (ash (r rm) imm2)) t t nil))))
(deft32 strh-r-t2 (if (= rn 15) (raise :illegal)
                      (unpredictable-if (or (= rt 15) (= rm 15)) (store-op 2 rt rn (wrap 32 (ash (r rm) imm2)) t t nil))))
(deft32 strbt-t1 (t32-store 1 imm8))
(deft32 strht-t1 (t32-store 2 imm8))

;;; ---- T32: LDRD, STRD -----------------------------------------------------------------------
;; imm8 * 4; P 0 W 0 is another group's (the exclusives, TBB), not described: UNDEFINED here
(deft32 ldrd-i-t1 (if (t32-pw-undefined) (raise :illegal)
                      (unpredictable-if (or (and (= w 1) (or (= rn rt) (= rn rt2))) (= rt 15) (= rt2 15) (= rt rt2))
                        (loadd-op rt rt2 rn (ash imm8 2) (= u 1) (= p 1) (= w 1)))))
(deft32 ldrd-l-t1 (if (t32-pw-undefined) (raise :illegal)
                      (unpredictable-if (or (= rt 15) (= rt2 15) (= rt rt2) (= w 1))
                        (loadd-literal-op rt rt2 (= u 1) (ash imm8 2)))))
(deft32 strd-i-t1 (if (t32-pw-undefined) (raise :illegal)
                      (unpredictable-if (or (and (= w 1) (or (= rn rt) (= rn rt2))) (= rn 15) (= rt 15) (= rt2 15))
                        (stored-op rt rt2 rn (ash imm8 2) (= u 1) (= p 1) (= w 1)))))

;;; ---- T32: LDM, LDMDB, STM, STMDB ------------------------------------------------------------
;; the list is P:M:register-list (the pc, the LR, R12-R0 and a bit 13 that
;; must be 0); fewer than two registers, Rn 15, P and M both set, and the
;; write-back to a register of the list are UNPREDICTABLE; a store of the
;; pc or the SP too
(defmacro t32-ldm (mode)
  `(let ((list (logior (ash p 15) (ash m 14) register-list)))
     (if (or (= rn 15) (< (popcnt 16 list) 2) (and (= p 1) (= m 1)) (and (= w 1) (= (bit-at list rn) 1))
             (= (bit-at list 13) 1) (and (= p 1) (it-not-last)))
         (raise :unpredictable)
         (ldm-op rn list (= w 1) ,mode))))
(defmacro t32-stm (mode)
  `(let ((list (logior (ash p 15) (ash m 14) register-list)))
     (if (or (= rn 15) (< (popcnt 16 list) 2) (and (= w 1) (= (bit-at list rn) 1)) (= (bit-at list 13) 1) (= p 1))
         (raise :unpredictable)
         (stm-op rn list (= w 1) ,mode))))
(deft32 ldm-t2 (t32-ldm :ia))
(deft32 ldmdb-t1 (t32-ldm :db))
(deft32 stm-t2 (t32-stm :ia))
(deft32 stmdb-t1 (t32-stm :db))
