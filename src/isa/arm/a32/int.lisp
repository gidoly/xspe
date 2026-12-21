;;;; int.lisp - AArch32 data processing: the Sail's execute functions, and A32's encodings of them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each body is written from the Sail in gen/stubs.lisp (sail-arm's
;;;; instrs32.sail: the decode and execute functions, its translation of the
;;;; Arm ARM's pseudocode) in the normalized vocabulary (docs/norm.md). An
;;;; execute function, shared by A32, T32 and T16, is a macro here
;;;; (ARITH-OP, LOGIC-OP); an encoding's body is its decode function: the
;;;; operands, and the UNPREDICTABLE and UNDEFINED cases, which raise with
;;;; nothing else written. The Sail's Error_See cases are never reached: the
;;;; encoding they name is more specific, and the decoder tries it first.

(in-package :isa.a32)

;;; ---- the execute functions ---------------------------------------------------------

;; a result into Rd, the pc for Rd 15 (ALUWritePC), with the flags where
;; SETFLAGS; S with Rd 15 is ALUExceptionReturn, UNPREDICTABLE at EL0
;; (Arm ARM G1.13.4: an exception return from User mode)
;; (in a privileged model, CPSR := SPSR and the branch: mode.lisp)
(defmacro dp-write (d r setflags flags &environment env)
  `(if (and (= ,d 15) ,setflags)
       ,(if (a32-has-in env :privileged) `(exception-return-to ,r) '(raise :unpredictable))
       (if (= ,d 15)
           (alu-write-pc ,r)
           (progn (set-r ,d ,r) (when ,setflags ,flags)))))

;; ADD, ADC, SUB, SBC, RSB, RSC: AddWithCarry(a, b, cin) with a or b
;; inverted (execute_..._ADD_i_OpA ... RSC_rr_Op_A); CMP and CMN are SUB and
;; ADD with the flags alone (KIND :cmp, :cmn; D unused)
(defmacro arith-op (kind d a b setflags)
  (let ((x (gensym "X")) (y (gensym "Y")) (cin (gensym "CIN")) (r (gensym "R")))
    `(let* ((,x ,(if (member kind '(:rsb :rsc)) `(wrap 32 (lognot ,a)) a))
            (,y ,(if (member kind '(:sub :sbc :cmp)) `(wrap 32 (lognot ,b)) b))
            (,cin ,(ecase kind ((:add :cmn) 0) ((:sub :rsb :cmp) 1) ((:adc :sbc :rsc) '(reg-field cpsr c))))
            (,r (wrap 32 (+ ,x ,y ,cin))))
       ,(if (member kind '(:cmp :cmn))
            `(set-nzcv-add ,r ,x ,y ,cin)
            `(dp-write ,d ,r ,setflags (set-nzcv-add ,r ,x ,y ,cin))))))

;; AND, EOR, ORR, ORN, BIC, MOV, MVN: the result and the shifter's carry;
;; TST and TEQ are AND and EOR with the flags alone (KIND :tst, :teq)
(defmacro logic-op (kind d a b carry setflags)
  (let ((r (gensym "R")) (c (gensym "C")))
    `(let ((,r ,(ecase kind
                  ((:and :tst) `(logand ,a ,b))
                  ((:eor :teq) `(logxor ,a ,b))
                  (:orr `(logior ,a ,b))
                  (:orn `(logior ,a (wrap 32 (lognot ,b))))
                  (:bic `(logand ,a (wrap 32 (lognot ,b))))
                  (:mov b)
                  (:mvn `(wrap 32 (lognot ,b)))))
           (,c ,carry))
       ,(if (member kind '(:tst :teq))
            `(set-nzc ,r ,c)
            `(dp-write ,d ,r ,setflags (set-nzc ,r ,c))))))

;;; ---- the operands of A32's three forms --------------------------------------------

;; (immediate): A32ExpandImm(_C)
(defmacro imm-a32 () `(a32-expand-imm imm12))
(defmacro imm-a32-c () `(a32-expand-imm-c imm12 (reg-field cpsr c)))
;; (register): Rm shifted by DecodeImmShift(stype, imm5)
(defmacro shifted-imm (m) `(shift-value (r ,m) (imm-shift-type stype imm5) (imm-shift-amount stype imm5) (reg-field cpsr c)))
(defmacro shifted-imm-c (m) `(shift-carry (r ,m) (imm-shift-type stype imm5) (imm-shift-amount stype imm5) (reg-field cpsr c)))
;; (register-shifted register): Rm shifted by stype and Rs<7:0>
(defmacro shifted-reg (m s) `(shift-value (r-rsr ,m) stype (bit-field (r ,s) 0 8) (reg-field cpsr c)))
(defmacro shifted-reg-c (m s) `(shift-carry (r-rsr ,m) stype (bit-field (r ,s) 0 8) (reg-field cpsr c)))

;; the register-shifted register forms: a register of them 15 is UNPREDICTABLE
(defmacro unless-pc ((&rest regs) &body body)
  `(if (or ,@(mapcar (lambda (x) `(= ,x 15)) regs)) (raise :unpredictable) (progn ,@body)))

;; The ARM7TDMI (:pc-shift-offset 12) runs those forms: its shift by a register takes a cycle in which the
;; pc moves on, so Rn or Rm 15 reads the instruction's address + 12, and Rd 15 writes the pc as the other
;; forms do; Rs 15 stays UNPREDICTABLE (*(unverified)* from the ARM7TDMI's data sheet, "Using R15 as an
;; operand"; [GBATESTS] arm/data_processing.asm tests 224 and 225 check Rm and Rn). Other models keep
;; the Arm ARM's UNPREDICTABLE for every register of them 15.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pc-shift-12-p (env) (eql (getf (find-model (a32-env-model env)) :pc-shift-offset 8) 12))
  (defun rsr-unpredictable (env regs) (if (pc-shift-12-p env) (remove-if-not (lambda (x) (eq x 'rs)) regs) regs)))
;; (unless-pc-rsr (reg...) body...): UNLESS-PC of the registers a register-shifted register form may not
;; give as 15, for the model in scope (each model's body expands it again)
(defmacro unless-pc-rsr ((&rest regs) &body body &environment env)
  `(unless-pc ,(rsr-unpredictable env regs) ,@body))
(defmacro r-rsr (n &environment env)
  (if (pc-shift-12-p env)
      (let ((g (gensym "N"))) `(let ((,g ,n)) (if (= ,g 15) (wrap 32 (+ (insn-pc) 12)) (reg gpr ,g))))
      `(r ,n)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dp-name (base form) (intern (format nil "~A-~A-A1" (symbol-name base) form) :isa.a32)))

;; NAME-i-a1, NAME-r-a1, NAME-rr-a1 of an arithmetic instruction
(defmacro def-a32-arith (base kind)
  (let ((cmp (member kind '(:cmp :cmn))))
    `(progn
       (defa32 ,(dp-name base "I") (arith-op ,kind ,(if cmp 0 'rd) (r rn) (imm-a32) ,(if cmp nil '(= s 1))))
       (defa32 ,(dp-name base "R") (arith-op ,kind ,(if cmp 0 'rd) (r rn) (shifted-imm rm) ,(if cmp nil '(= s 1))))
       (defa32 ,(dp-name base "RR")
         (unless-pc-rsr (,@(if cmp nil '(rd)) rn rm rs)
           (arith-op ,kind ,(if cmp 0 'rd) (r-rsr rn) (shifted-reg rm rs) ,(if cmp nil '(= s 1))))))))

;; NAME-i-a1, NAME-r-a1, NAME-rr-a1 of a logical instruction; MOV and MVN read no Rn
(defmacro def-a32-logic (base kind)
  (let ((test (member kind '(:tst :teq))) (move (member kind '(:mov :mvn))))
    (flet ((a () (if move 0 '(r rn))) (a-rsr () (if move 0 '(r-rsr rn))))
      `(progn
         (defa32 ,(dp-name base "I") (logic-op ,kind ,(if test 0 'rd) ,(a) (imm-a32) (imm-a32-c) ,(if test nil '(= s 1))))
         (defa32 ,(dp-name base "R")
           (logic-op ,kind ,(if test 0 'rd) ,(a) (shifted-imm rm) (shifted-imm-c rm) ,(if test nil '(= s 1))))
         (defa32 ,(dp-name base "RR")
           (unless-pc-rsr (,@(if test nil '(rd)) ,@(if move nil '(rn)) rm rs)
             (logic-op ,kind ,(if test 0 'rd) ,(a-rsr) (shifted-reg rm rs) (shifted-reg-c rm rs) ,(if test nil '(= s 1)))))))))

;;; ---- A32: ADD, ADC, SUB, SBC, RSB, RSC, CMP, CMN ----------------------------------
(def-a32-arith add :add)
(def-a32-arith adc :adc)
(def-a32-arith sub :sub)
(def-a32-arith sbc :sbc)
(def-a32-arith rsb :rsb)
(def-a32-arith rsc :rsc)
(def-a32-arith cmp :cmp)
(def-a32-arith cmn :cmn)

;;; ---- A32: AND, EOR, ORR, BIC, MOV, MVN, TST, TEQ ----------------------------------
(def-a32-logic and :and)
(def-a32-logic eor :eor)
(def-a32-logic orr :orr)
(def-a32-logic bic :bic)
(def-a32-logic mov :mov)
(def-a32-logic mvn :mvn)
(def-a32-logic tst :tst)
(def-a32-logic teq :teq)

;;; ---- A32: ADD and SUB (SP plus or minus) ([instrs32] ADD_SP_i_OpA ... SUB_SP_r_Op_A) --
;; the encodings fix Rn as 13
(defa32 add-sp-i-a1 (arith-op :add rd (r 13) (imm-a32) (= s 1)))
(defa32 add-sp-r-a1 (arith-op :add rd (r 13) (shifted-imm rm) (= s 1)))
(defa32 sub-sp-i-a1 (arith-op :sub rd (r 13) (imm-a32) (= s 1)))
(defa32 sub-sp-r-a1 (arith-op :sub rd (r 13) (shifted-imm rm) (= s 1)))

;;; ---- A32: ADR ([instrs32] ADR_Op_A) ------------------------------------------------
;; Align(PC, 4) plus (A1) or minus (A2) the immediate; Rd 15 is ALUWritePC
(defmacro adr-op (d add imm32)
  (let ((r (gensym "R")))
    `(let ((,r (wrap 32 (,(if add '+ '-) (pc-align4) ,imm32))))
       (if (= ,d 15) (alu-write-pc ,r) (set-r ,d ,r)))))
(defa32 adr-a1 (adr-op rd t (imm-a32)))
(defa32 adr-a2 (adr-op rd nil (imm-a32)))

;;; ---- A32: MOV (immediate, A2: MOVW) and MOVT ([instrs32] MOV_i_Op_A, MOVT_Op_A) ----
;; imm4:imm12 into Rd, or into its high half; Rd 15 is UNPREDICTABLE
(defa32 mov-i-a2 (unless-pc (rd) (set-r rd (logior (ash imm4 12) imm12))))
(defa32 movt-a1 (unless-pc (rd) (set-r rd (logior (ash (logior (ash imm4 12) imm12) 16) (logand (r rd) #xFFFF)))))
