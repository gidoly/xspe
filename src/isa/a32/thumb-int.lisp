;;;; thumb-int.lisp - T32's and T16's data processing: their decode, on int.lisp's execute functions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each body is the Sail's decode function of the encoding (gen/stubs.lisp)
;;;; over the execute functions A32 shares (ARITH-OP, LOGIC-OP, ADR-OP):
;;;; what Thumb adds is its operands and its UNPREDICTABLE cases. DEFT16 and
;;;; DEFT32 run a body where the IT block's condition holds. A T16
;;;; instruction that can set the flags sets them outside an IT block only
;;;; (setflags = !InITBlock()). Rd 15 with S is the compare's encoding, more
;;;; specific, taken first; Rd 15 without S is UNPREDICTABLE in T32.

(in-package :isa.a32)

;; T16's setflags
(defmacro outside-it () '(not (in-it-block)))
;; an instruction that writes the pc in an IT block but not as its last one is UNPREDICTABLE
(defmacro it-not-last () '(and (in-it-block) (not (last-in-it-block))))

;; T32's operands: i:imm3:imm8 (T32ExpandImm, or a plain 12-bit value for
;; the W forms); Rm shifted by DecodeImmShift(stype, imm3:imm2)
(defmacro t32-imm12 () '(logior (ash i 11) (ash imm3 8) imm8))
(defmacro t32-imm () '(t32-expand-imm (t32-imm12)))
(defmacro t32-imm-c () '(t32-expand-imm-c (t32-imm12) (reg-field cpsr c)))
(defmacro t32-amount () '(logior (ash imm3 2) imm2))
(defmacro t32-shifted (m) `(shift-value (r ,m) (imm-shift-type stype (t32-amount)) (imm-shift-amount stype (t32-amount)) (reg-field cpsr c)))
(defmacro t32-shifted-c (m) `(shift-carry (r ,m) (imm-shift-type stype (t32-amount)) (imm-shift-amount stype (t32-amount)) (reg-field cpsr c)))
;; T16's register operand, unshifted (Shift_C by LSL 0)
(defmacro reg-c () '(reg-field cpsr c))

;;; ---- T16 ----------------------------------------------------------------------------------
;; the arithmetic of the low registers
(deft16 add-i-t1 (arith-op :add rd (r rn) imm3 (outside-it)))
(deft16 add-i-t2 (arith-op :add rdn (r rdn) imm8 (outside-it)))
(deft16 sub-i-t1 (arith-op :sub rd (r rn) imm3 (outside-it)))
(deft16 sub-i-t2 (arith-op :sub rdn (r rdn) imm8 (outside-it)))
(deft16 add-r-t1 (arith-op :add rd (r rn) (r rm) (outside-it)))
(deft16 sub-r-t1 (arith-op :sub rd (r rn) (r rm) (outside-it)))
(deft16 adc-r-t1 (arith-op :adc rdn (r rdn) (r rm) (outside-it)))
(deft16 sbc-r-t1 (arith-op :sbc rdn (r rdn) (r rm) (outside-it)))
(deft16 rsb-i-t1 (arith-op :rsb rd (r rn) 0 (outside-it)))
(deft16 cmp-i-t1 (arith-op :cmp 0 (r rn) imm8 nil))
(deft16 cmp-r-t1 (arith-op :cmp 0 (r rn) (r rm) nil))
(deft16 cmn-r-t1 (arith-op :cmn 0 (r rn) (r rm) nil))
;; ADD and CMP of the high registers: Rdn is DN:Rdn; the pc as Rd branches
;; (ALUWritePC); the SP's forms are more specific, taken first
(deft16 add-r-t2
  (let ((d (logior (ash dn 3) rdn)))
    (if (or (and (= d 15) (= rm 15)) (and (= d 15) (it-not-last)))
        (raise :unpredictable)
        (arith-op :add d (r d) (r rm) nil))))
(deft16 cmp-r-t2
  (let ((n (logior (ash n 3) rn)))
    (if (or (and (< n 8) (< rm 8)) (= n 15) (= rm 15))
        (raise :unpredictable)
        (arith-op :cmp 0 (r n) (r rm) nil))))
;; the SP's: ADD Rd, SP, #imm8 * 4; ADD and SUB SP, SP, #imm7 * 4; ADD Rdm, SP, Rdm; ADD SP, Rm
(deft16 add-sp-i-t1 (arith-op :add rd (r 13) (ash imm8 2) nil))
(deft16 add-sp-i-t2 (arith-op :add 13 (r 13) (ash imm7 2) nil))
(deft16 sub-sp-i-t1 (arith-op :sub 13 (r 13) (ash imm7 2) nil))
(deft16 add-sp-r-t1
  (let ((d (logior (ash dm 3) rdm)))
    (if (and (= d 15) (it-not-last)) (raise :unpredictable) (arith-op :add d (r 13) (r d) nil))))
(deft16 add-sp-r-t2 (arith-op :add 13 (r 13) (r rm) nil))
(deft16 adr-t1 (adr-op rd t (ash imm8 2)))
;; the logical ones, on Rdn and Rm
(deft16 and-r-t1 (logic-op :and rdn (r rdn) (r rm) (reg-c) (outside-it)))
(deft16 eor-r-t1 (logic-op :eor rdn (r rdn) (r rm) (reg-c) (outside-it)))
(deft16 orr-r-t1 (logic-op :orr rdn (r rdn) (r rm) (reg-c) (outside-it)))
(deft16 bic-r-t1 (logic-op :bic rdn (r rdn) (r rm) (reg-c) (outside-it)))
(deft16 mvn-r-t1 (logic-op :mvn rd 0 (r rm) (reg-c) (outside-it)))
(deft16 tst-r-t1 (logic-op :tst 0 (r rn) (r rm) (reg-c) nil))
(deft16 mov-i-t1 (logic-op :mov rd 0 imm8 (reg-c) (outside-it)))
;; MOV of the high registers (the pc as Rd branches); MOVS of the low ones,
;; UNPREDICTABLE in an IT block
(deft16 mov-r-t1
  (let ((d (logior (ash d 3) rd)))
    (if (and (= d 15) (it-not-last)) (raise :unpredictable) (logic-op :mov d 0 (r rm) (reg-c) nil))))
(deft16 mov-r-t2 (if (in-it-block) (raise :unpredictable) (logic-op :mov rd 0 (r rm) (reg-c) t)))
;; the shifts by an immediate (LSL by 0 is MOVS's encoding, taken first) and by Rm<7:0>
(defmacro t16-shift-imm (type)
  `(logic-op :mov rd 0 (shift-value (r rm) ,type (imm-shift-amount ,type imm5) (reg-c))
             (shift-carry (r rm) ,type (imm-shift-amount ,type imm5) (reg-c)) (outside-it)))
(deft16 lsl-i-t1 (t16-shift-imm 0))
(deft16 lsr-i-t1 (t16-shift-imm 1))
(deft16 asr-i-t1 (t16-shift-imm 2))
(defmacro t16-shift-reg (type)
  `(logic-op :mov rdn 0 (shift-value (r rdn) ,type (bit-field (r rm) 0 8) (reg-c))
             (shift-carry (r rdn) ,type (bit-field (r rm) 0 8) (reg-c)) (outside-it)))
(deft16 lsl-r-t1 (t16-shift-reg 0))
(deft16 lsr-r-t1 (t16-shift-reg 1))
(deft16 asr-r-t1 (t16-shift-reg 2))
(deft16 ror-r-t1 (t16-shift-reg 3))
;; MOV (register-shifted register): op 0010, 0011, 0100 and 0111 (the
;; others are other encodings); the type is op<2>:op<0>. LSL, LSR, ASR and
;; ROR (register) are the same words, more specific, taken first
(deft16 mov-rr-t1
  (if (not (or (= op 2) (= op 3) (= op 4) (= op 7)))
      (raise :illegal)
      (let ((type (logior (ash (bit-at op 2) 1) (bit-at op 0))))
        (logic-op :mov rdm 0 (shift-value (r rdm) type (bit-field (r rs) 0 8) (reg-c))
                  (shift-carry (r rdm) type (bit-field (r rs) 0 8) (reg-c)) (outside-it)))))

;;; ---- T32: immediate --------------------------------------------------------------------
(deft32 add-i-t3 (unpredictable-if (or (and (= rd 15) (= s 0)) (= rn 15)) (arith-op :add rd (r rn) (t32-imm) (= s 1))))
(deft32 sub-i-t3 (unpredictable-if (or (and (= rd 15) (= s 0)) (= rn 15)) (arith-op :sub rd (r rn) (t32-imm) (= s 1))))
(deft32 adc-i-t1 (unpredictable-if (or (= rd 15) (= rn 15)) (arith-op :adc rd (r rn) (t32-imm) (= s 1))))
(deft32 sbc-i-t1 (unpredictable-if (or (= rd 15) (= rn 15)) (arith-op :sbc rd (r rn) (t32-imm) (= s 1))))
(deft32 rsb-i-t2 (unpredictable-if (or (= rd 15) (= rn 15)) (arith-op :rsb rd (r rn) (t32-imm) (= s 1))))
(deft32 cmp-i-t2 (unpredictable-if (= rn 15) (arith-op :cmp 0 (r rn) (t32-imm) nil)))
(deft32 cmn-i-t1 (unpredictable-if (= rn 15) (arith-op :cmn 0 (r rn) (t32-imm) nil)))
;; ADDW and SUBW: a plain 12-bit immediate (Rn 1111 is ADR's encoding)
(deft32 add-i-t4 (unpredictable-if (= rd 15) (arith-op :add rd (r rn) (t32-imm12) nil)))
(deft32 sub-i-t4 (unpredictable-if (= rd 15) (arith-op :sub rd (r rn) (t32-imm12) nil)))
(deft32 add-sp-i-t3 (unpredictable-if (and (= rd 15) (= s 0)) (arith-op :add rd (r 13) (t32-imm) (= s 1))))
(deft32 sub-sp-i-t2 (unpredictable-if (and (= rd 15) (= s 0)) (arith-op :sub rd (r 13) (t32-imm) (= s 1))))
(deft32 add-sp-i-t4 (unpredictable-if (= rd 15) (arith-op :add rd (r 13) (t32-imm12) nil)))
(deft32 sub-sp-i-t3 (unpredictable-if (= rd 15) (arith-op :sub rd (r 13) (t32-imm12) nil)))
(deft32 adr-t2 (unpredictable-if (= rd 15) (adr-op rd nil (t32-imm12))))
(deft32 adr-t3 (unpredictable-if (= rd 15) (adr-op rd t (t32-imm12))))
;; SUBS PC, LR, #imm8: an exception return, UNPREDICTABLE at EL0 (with imm8
;; 0 it is ERET's encoding, UNDEFINED at EL0); on :privileged models,
;; restores CPSR from SPSR and branches to LR - imm8 (UNPREDICTABLE in User
;; and System modes, or ILLEGAL for imm8 = 0 in User mode)
(defmacro sub-i-t5-body (&environment env)
  (if (a32-has-in env :privileged)
      `(if (= (logand (reg cpsr) 31) +mode-usr+)
           (if (= imm8 0) (raise :illegal) (raise :unpredictable))
           (exception-return-to (wrap 32 (- (r 14) imm8))))
      '(if (= imm8 0) (raise :illegal) (raise :unpredictable))))
(deft32 sub-i-t5 (sub-i-t5-body))
(deft32 and-i-t1 (unpredictable-if (or (and (= rd 15) (= s 0)) (= rn 15)) (logic-op :and rd (r rn) (t32-imm) (t32-imm-c) (= s 1))))
(deft32 eor-i-t1 (unpredictable-if (or (and (= rd 15) (= s 0)) (= rn 15)) (logic-op :eor rd (r rn) (t32-imm) (t32-imm-c) (= s 1))))
(deft32 bic-i-t1 (unpredictable-if (or (= rd 15) (= rn 15)) (logic-op :bic rd (r rn) (t32-imm) (t32-imm-c) (= s 1))))
;; ORR and ORN with Rn 1111 are MOV's and MVN's encodings, taken first
(deft32 orr-i-t1 (unpredictable-if (= rd 15) (logic-op :orr rd (r rn) (t32-imm) (t32-imm-c) (= s 1))))
(deft32 orn-i-t1 (unpredictable-if (= rd 15) (logic-op :orn rd (r rn) (t32-imm) (t32-imm-c) (= s 1))))
(deft32 mov-i-t2 (unpredictable-if (= rd 15) (logic-op :mov rd 0 (t32-imm) (t32-imm-c) (= s 1))))
(deft32 mvn-i-t1 (unpredictable-if (= rd 15) (logic-op :mvn rd 0 (t32-imm) (t32-imm-c) (= s 1))))
(deft32 tst-i-t1 (unpredictable-if (= rn 15) (logic-op :tst 0 (r rn) (t32-imm) (t32-imm-c) nil)))
(deft32 teq-i-t1 (unpredictable-if (= rn 15) (logic-op :teq 0 (r rn) (t32-imm) (t32-imm-c) nil)))
;; MOVW (imm4:i:imm3:imm8) and MOVT
(defmacro t32-imm16 () '(logior (ash imm4 12) (ash i 11) (ash imm3 8) imm8))
(deft32 mov-i-t3 (unpredictable-if (= rd 15) (set-r rd (t32-imm16))))
(deft32 movt-t1 (unpredictable-if (= rd 15) (set-r rd (logior (ash (t32-imm16) 16) (logand (r rd) #xFFFF)))))

;;; ---- T32: register ---------------------------------------------------------------------
(deft32 add-r-t3 (unpredictable-if (or (and (= rd 15) (= s 0)) (= rn 15) (= rm 15))
                   (arith-op :add rd (r rn) (t32-shifted rm) (= s 1))))
(deft32 sub-r-t2 (unpredictable-if (or (and (= rd 15) (= s 0)) (= rn 15) (= rm 15))
                   (arith-op :sub rd (r rn) (t32-shifted rm) (= s 1))))
(deft32 adc-r-t2 (unpredictable-if (or (= rd 15) (= rn 15) (= rm 15)) (arith-op :adc rd (r rn) (t32-shifted rm) (= s 1))))
(deft32 sbc-r-t2 (unpredictable-if (or (= rd 15) (= rn 15) (= rm 15)) (arith-op :sbc rd (r rn) (t32-shifted rm) (= s 1))))
(deft32 rsb-r-t1 (unpredictable-if (or (= rd 15) (= rn 15) (= rm 15)) (arith-op :rsb rd (r rn) (t32-shifted rm) (= s 1))))
(deft32 cmp-r-t3 (unpredictable-if (or (= rn 15) (= rm 15)) (arith-op :cmp 0 (r rn) (t32-shifted rm) nil)))
(deft32 cmn-r-t2 (unpredictable-if (or (= rn 15) (= rm 15)) (arith-op :cmn 0 (r rn) (t32-shifted rm) nil)))
(deft32 add-sp-r-t3 (unpredictable-if (or (and (= rd 15) (= s 0)) (= rm 15)) (arith-op :add rd (r 13) (t32-shifted rm) (= s 1))))
(deft32 sub-sp-r-t1 (unpredictable-if (or (and (= rd 15) (= s 0)) (= rm 15)) (arith-op :sub rd (r 13) (t32-shifted rm) (= s 1))))
(deft32 and-r-t2 (unpredictable-if (or (and (= rd 15) (= s 0)) (= rn 15) (= rm 15))
                   (logic-op :and rd (r rn) (t32-shifted rm) (t32-shifted-c rm) (= s 1))))
(deft32 eor-r-t2 (unpredictable-if (or (and (= rd 15) (= s 0)) (= rn 15) (= rm 15))
                   (logic-op :eor rd (r rn) (t32-shifted rm) (t32-shifted-c rm) (= s 1))))
(deft32 bic-r-t2 (unpredictable-if (or (= rd 15) (= rn 15) (= rm 15))
                   (logic-op :bic rd (r rn) (t32-shifted rm) (t32-shifted-c rm) (= s 1))))
;; ORR with Rn 1111 is MOV's encoding, ORN's MVN's, taken first
(deft32 orr-r-t2 (unpredictable-if (or (= rd 15) (= rm 15))
                   (logic-op :orr rd (r rn) (t32-shifted rm) (t32-shifted-c rm) (= s 1))))
(deft32 orn-r-t1 (unpredictable-if (or (= rd 15) (= rm 15))
                   (logic-op :orn rd (r rn) (t32-shifted rm) (t32-shifted-c rm) (= s 1))))
(deft32 mov-r-t3 (unpredictable-if (or (= rd 15) (= rm 15)) (logic-op :mov rd 0 (t32-shifted rm) (t32-shifted-c rm) (= s 1))))
(deft32 mvn-r-t2 (unpredictable-if (or (= rd 15) (= rm 15)) (logic-op :mvn rd 0 (t32-shifted rm) (t32-shifted-c rm) (= s 1))))
(deft32 tst-r-t2 (unpredictable-if (or (= rn 15) (= rm 15)) (logic-op :tst 0 (r rn) (t32-shifted rm) (t32-shifted-c rm) nil)))
(deft32 teq-r-t1 (unpredictable-if (or (= rn 15) (= rm 15)) (logic-op :teq 0 (r rn) (t32-shifted rm) (t32-shifted-c rm) nil)))
;; the shifts by a register: Rn (or Rm) by Rm<7:0> (or Rs<7:0>)
(deft32 lsl-r-t2 (unpredictable-if (or (= rd 15) (= rn 15) (= rm 15))
                   (logic-op :mov rd 0 (shift-value (r rn) 0 (bit-field (r rm) 0 8) (reg-c))
                             (shift-carry (r rn) 0 (bit-field (r rm) 0 8) (reg-c)) (= s 1))))
(deft32 mov-rr-t2 (unpredictable-if (or (= rd 15) (= rm 15) (= rs 15))
                    (logic-op :mov rd 0 (shift-value (r rm) stype (bit-field (r rs) 0 8) (reg-c))
                              (shift-carry (r rm) stype (bit-field (r rs) 0 8) (reg-c)) (= s 1))))
