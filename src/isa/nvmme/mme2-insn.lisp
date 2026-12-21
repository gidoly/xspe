;;;; insn.lisp - the MME2's instruction: the parameters, the predicate, two ALUs and two outputs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The rules are those of Mesa's simulator ([MESAMME] mme_tu104_sim.c,
;;;; MIT, Copyright 2022 Collabora Ltd.: load_params, load_pred, eval_alu,
;;;; eval_out, mme_tu104_sim_core), which Mesa's hardware tests
;;;; (tests/mme_tu104_sim_hw_test.cpp) check against a Turing GPU. Facts
;;;; only, written again here; the codes come from gen/enc.lisp by name.
;;;;
;;;; One instruction has 96 bits (gen/enc.lisp): end-next, a predicate mode
;;;; and its register, two ALUs (an operation, a destination, two sources,
;;;; a 16-bit immediate each) and two outputs (a method source and a data
;;;; source each). It runs in this order:
;;;;
;;;;   1. the parameters: if any source, the predicate's register or an
;;;;      output names LOAD0, the call's next parameter goes to LOAD0; then
;;;;      the same for LOAD1. A predicate that stops a part does not stop
;;;;      its load
;;;;   2. the predicate: mode UUUU runs the four parts. Each other mode is
;;;;      four letters, for ALU 0, ALU 1, output 0 and output 1: U runs the
;;;;      part, T runs it when the predicate's register is 0, F when it is
;;;;      not 0 (Mesa's load_pred: a part runs when its letter is not the
;;;;      register's own, T for not 0 and F for 0; its pred_alu hardware test)
;;;;   3. ALU 0 and ALU 1 read their registers in parallel (ALU 0 forwards carry
;;;;      to ALU 1, and writes its register before ALU 1 writes), then output
;;;;      0, then output 1
;;;;   4. the end: if the instruction before had end-next, or a branch took
;;;;      the exit, the macro ends here. Else the last instruction of a loop
;;;;      with iterations left goes back to the first after its LOOP
;;;;
;;;; A source is a register (R0 to R23), ZERO, the ALU's own immediate (IMM),
;;;; the other ALU's (IMMPAIR), both as one word (IMM32: imm0 high), LOAD0 or
;;;; LOAD1. IMM and IMMPAIR are signed 16-bit values. A destination is a
;;;; register or ZERO (nothing is written).
;;;;
;;;; The ALU operations: ADD and SUB set the carry (ADD's carry out, SUB's
;;;; borrow); ADDC and SUBB add it or take it away; MUL and MULU set the
;;;; carry to the high word of the 64-bit product, which MULH gives; CLZ;
;;;; SLL, SRL and SRA by the low 5 bits of the second source; AND, NAND, OR,
;;;; XOR; MERGE (the immediate's bits 15:10 a destination bit, 9:5 a size,
;;;; 4:0 a source bit: that field of the second source into the first);
;;;; SLT, SLTU, SLE, SLEU, SEQ give all ones or 0; STATE reads the 3D
;;;; engine's register at the sum of the sources; LOOP; JAL; the branches
;;;; BLT, BLTU, BLE, BLEU and BEQ; DREAD and DWRITE reach the data RAM;
;;;; EXTENDED 0x1000 1 is the barrier of MME_DMA_READ_FIFOED. A branch is
;;;; taken when its test equals the immediate's bit 15, by the signed 13
;;;; bits of the immediate, in instructions; the offset -0x1000 is the
;;;; exit. LOOP runs the next IMM - 1 instructions max(1, first source)
;;;; times. JAL goes on at the instruction plus the immediate's low 15
;;;; bits. Each operation's result goes to the destination and to the ALU's
;;;; result, also for the operations that compute none (0).
;;;;
;;;; An output's method source sets the method (its value's bits 11:0) and
;;;; the increment (bits 15:12); its data source sends a value to the
;;;; method, and the method moves by the increment. A source is ALU0 or
;;;; ALU1 (the ALU's last result), LOAD0, LOAD1, IMM0, IMM1 (unsigned),
;;;; IMMHIGH0, IMMHIGH1 (the immediate's bits 15:12) or IMM32.
;;;;
;;;; What Mesa's simulator does not say, and the description chooses
;;;; (HYPOTHESIS each, as the Switch 2's other rules with no witness,
;;;; question 13 of the plan):
;;;;
;;;;   * a register code with no meaning (30, 31) reads 0; a destination
;;;;     past ZERO (25 to 31) writes nothing; an output source with no
;;;;     meaning (RESERVED, 11 to 15) does nothing. Each is counted
;;;;     (*MME2-ILLEGAL*) and said once
;;;;   * the predicate's register IMM or IMMPAIR reads ALU 0's or ALU 1's immediate
;;;;     (slot 0 operand decoding)
;;;;   * MERGE with a destination bit from 32 up leaves the first source
;;;;   * a LOOP inside a loop starts the new loop (Mesa allows none)
;;;;   * EXTENDED with other values does nothing (counted, *MME2-EXTENDED*)
;;;;   * a data RAM index past +mme2-dram-words+ reads 0 and writes nothing
;;;;     (counted, *MME2-PAST-DRAM*)
;;;;   * the registers are 0 when a macro starts (Mesa's simulator asserts
;;;;     that a macro writes a register before it reads it)

(in-package :isa.nvmme)

(declaim (type (unsigned-byte 64) *mme2-illegal* *mme2-extended* *mme2-past-dram*))
(defparameter *mme2-illegal* 0)         ; register and output codes with no meaning
(defparameter *mme2-extended* 0)        ; EXTENDED with values other than the barrier's
(defparameter *mme2-past-dram* 0)       ; data RAM indexes past its end

(defun mme2-illegal-code ()
  "a register or output code with no meaning: counted, said once"
  (setq *mme2-illegal* (+ *mme2-illegal* 1))
  (when (= *mme2-illegal* 1)
    (say 0 "mme2: a register or output code with no meaning reads 0 and writes nothing"))
  nil)

;;; ---- sources and destinations ---------------------------------------------------------------------------------

(defmacro mme2-src (slot code)
  "the value of source CODE of ALU SLOT (0 or 1, a constant), with the instruction's fields in scope"
  (let ((c (gensym "C")) (own (if (= slot 0) 'imm0 'imm1)) (other (if (= slot 0) 'imm1 'imm0)))
    `(let ((,c ,code))
       (declare (type (unsigned-byte 5) ,c))
       (cond ((< ,c 24) (reg gpr ,c))
             ((= ,c ,(mme2-code-of 'reg 'zero)) 0)
             ((= ,c ,(mme2-code-of 'reg 'imm)) (wrap 32 (sext 16 ,own)))
             ((= ,c ,(mme2-code-of 'reg 'immpair)) (wrap 32 (sext 16 ,other)))
             ((= ,c ,(mme2-code-of 'reg 'imm32)) (logior (ash imm0 16) imm1))
             ((= ,c ,(mme2-code-of 'reg 'load0)) (mme2-load0 cpu))
             ((= ,c ,(mme2-code-of 'reg 'load1)) (mme2-load1 cpu))
             (t (mme2-illegal-code) 0)))))

(defmacro mme2-dst (code v)
  "V to destination CODE: a register, or nothing for ZERO"
  (let ((c (gensym "C")))
    `(let ((,c ,code))
       (declare (type (unsigned-byte 5) ,c))
       (cond ((< ,c 24) (set-reg gpr ,c ,v))
             ((= ,c ,(mme2-code-of 'reg 'zero)) nil)
             (t (mme2-illegal-code))))))

(defmacro mme2-names (code &rest fields)
  "whether one of FIELDS is CODE"
  `(or ,@(mapcar (lambda (f) `(= ,f ,code)) fields)))

;;; ---- the predicate ---------------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mme2-pred-mask (name letters)
    "the parts (bit 0 ALU 0 to bit 3 output 1) that mode NAME runs, for a register whose test gives one of LETTERS"
    (let ((s (symbol-name name)) (m 0))
      (dotimes (i 4)
        (when (find (char s i) letters) (setq m (logior m (ash 1 i)))))
      m)))

(defmacro mme2-runs (mode value)
  "the parts that predicate mode MODE runs (bit 0 ALU 0, 1 ALU 1, 2 output 0, 3 output 1), the register VALUE"
  (let ((v (gensym "V")))
    `(let ((,v ,value))
       (declare (type (unsigned-byte 32) ,v))
       (if (= ,v 0)
           (case ,mode ,@(mapcar (lambda (e) `(,(second e) ,(mme2-pred-mask (first e) "UT"))) (mme2-enum 'pred))
                 (otherwise 15))
           (case ,mode ,@(mapcar (lambda (e) `(,(second e) ,(mme2-pred-mask (first e) "UF"))) (mme2-enum 'pred))
                 (otherwise 15))))))

;;; ---- the ALUs ----------------------------------------------------------------------------------------------------

(defmacro mme2-branch (test imm)
  "a branch: taken when TEST equals the immediate's bit 15; the offset -0x1000 ends the macro"
  `(progn
     (when (if ,test (= (bit-at ,imm 15) 1) (= (bit-at ,imm 15) 0))
       (if (= (logand ,imm #x1FFF) #x1000)
           (setf (mme2-running cpu) 0)
           (progn (setf (mme2-took cpu) 1)
                  (branch-to (pc-rel (sext 13 (logand ,imm #x1FFF)))))))
     0))

(defmacro mme2-set (test) `(if ,test #xFFFFFFFF 0))

(defmacro mme2-alu-eval (slot x y)
  "compute ALU SLOT (0 or 1) from operands X and Y -> result (stores carry, outputs/branches/DRAM side effects)"
  (let* ((p (if (= slot 0) "ALU0-" "ALU1-"))
         (op (intern (concatenate 'string p "OP")))
         (imm (if (= slot 0) 'imm0 'imm1))
         (ops
           `((add (let ((s (+ (the (unsigned-byte 33) x) y)))
                    (declare (type (unsigned-byte 33) s))
                    (set-reg carry (ash s -32))
                    (wrap 32 s)))
             (addc (let ((s (+ (the (unsigned-byte 34) x) y (reg carry))))
                     (declare (type (unsigned-byte 34) s))
                     (set-reg carry (ash s -32))
                     (wrap 32 s)))
             (sub (progn (set-reg carry (if (< x y) 1 0)) (wrap 32 (- x y))))
             (subb (let* ((c (reg carry))
                          (rhs (+ (the (unsigned-byte 33) y) c)))
                     (declare (type (unsigned-byte 32) c) (type (unsigned-byte 33) rhs))
                     (set-reg carry (if (< (the (unsigned-byte 33) x) rhs) 1 0))
                     (wrap 32 (- x y c))))
             (mul (let ((p (wrap 64 (* (sext 32 x) (sext 32 y)))))
                    (declare (type (unsigned-byte 64) p))
                    (set-reg carry (ash p -32))
                    (wrap 32 p)))
             (mulh (reg carry))
             (mulu (let ((p (* (the (unsigned-byte 64) x) y)))
                     (declare (type (unsigned-byte 64) p))
                     (set-reg carry (ash p -32))
                     (wrap 32 p)))
             (extended (progn (if (and (= x #x1000) (= y 1))
                                  (mme2-barrier)
                                  (progn (setq *mme2-extended* (+ *mme2-extended* 1))
                                         (when (= *mme2-extended* 1)
                                           (say 0 "mme2: EXTENDED 0x" (hex x 8) " 0x" (hex y 8)
                                                " is not the barrier and does nothing"))))
                              0))
             (clz (clz 32 x))
             (sll (wrap 32 (ash x (logand y 31))))
             (srl (ash x (- (logand y 31))))
             (sra (wrap 32 (ash (sext 32 x) (- (logand y 31)))))
             (and (logand x y))
             (nand (wrap 32 (lognot (logand x y))))
             (or (logior x y))
             (xor (logxor x y))
             (merge (let ((dpos (bit-field ,imm 10 6)) (size (bit-field ,imm 5 5)) (spos (bit-field ,imm 0 5)))
                      (declare (type (unsigned-byte 6) dpos) (type (unsigned-byte 5) size spos))
                      (if (>= dpos 32)
                          x
                          (wrap 32 (logior (logand x (wrap 32 (lognot (wrap 32 (ash (ones size) dpos)))))
                                           (wrap 32 (ash (logand (ash y (- spos)) (ones size)) dpos)))))))
             (slt (mme2-set (< (sext 32 x) (sext 32 y))))
             (sltu (mme2-set (< x y)))
             (sle (mme2-set (<= (sext 32 x) (sext 32 y))))
             (sleu (mme2-set (<= x y)))
             (seq (mme2-set (= x y)))
             (state (mme2-state (logand (+ x y) #x3FFF)))
             (loop (progn (setf (mme2-loop-count cpu) (- (max x 1) 1) (mme2-loop-start cpu) (mme2-ip cpu)
                                (mme2-loop-end cpu) (wrap 16 (+ (mme2-ip cpu) ,imm #xFFFF)))
                          0))
             (jal (progn (when (= (mme2-took cpu) 0) (setf (mme2-took cpu) 2))
                         (branch-to (pc-rel (sext 13 (logand ,imm #x1FFF))))
                         0))
             (blt (mme2-branch (< (sext 32 x) (sext 32 y)) ,imm))
             (bltu (mme2-branch (< x y) ,imm))
             (ble (mme2-branch (<= (sext 32 x) (sext 32 y)) ,imm))
             (bleu (mme2-branch (<= x y) ,imm))
             (beq (mme2-branch (= x y) ,imm))
             (dread (if (< x +mme2-dram-words+) (mme2-dread x) (progn (mme2-past-dram) 0)))
             (dwrite (progn (if (< x +mme2-dram-words+) (mme2-dwrite x y) (mme2-past-dram)) 0)))))
    (dolist (e (mme2-enum 'alu-op))
      (unless (assoc (first e) ops) (error "the MME2 ALU operation ~S has no body in insn.lisp" (first e))))
    `(let* ((x ,x) (y ,y)
            (r (case ,op ,@(mapcar (lambda (o) `(,(mme2-code-of 'alu-op (first o)) ,(second o))) ops)
                     (otherwise 0))))
       (declare (type (unsigned-byte 32) x y r))
       r)))

(defun mme2-past-dram ()
  "a data RAM index past its end: counted, said once"
  (setq *mme2-past-dram* (+ *mme2-past-dram* 1))
  (when (= *mme2-past-dram* 1)
    (say 0 "mme2: a data RAM index past word 0x" (hex (- +mme2-dram-words+ 1) 3) " reads 0 and writes nothing"))
  nil)

;;; ---- the outputs ----------------------------------------------------------------------------------------------

(defmacro mme2-out-value (code)
  "the value of output source CODE (MME2-OUT-KNOWN): 0 for a code with no meaning"
  (let ((c (gensym "C")))
    `(let ((,c ,code))
       (declare (type (unsigned-byte 4) ,c))
       (cond ((= ,c ,(mme2-code-of 'out-op 'alu0)) (mme2-res0 cpu))
             ((= ,c ,(mme2-code-of 'out-op 'alu1)) (mme2-res1 cpu))
             ((= ,c ,(mme2-code-of 'out-op 'load0)) (mme2-load0 cpu))
             ((= ,c ,(mme2-code-of 'out-op 'load1)) (mme2-load1 cpu))
             ((= ,c ,(mme2-code-of 'out-op 'imm0)) imm0)
             ((= ,c ,(mme2-code-of 'out-op 'imm1)) imm1)
             ((= ,c ,(mme2-code-of 'out-op 'immhigh0)) (ash imm0 -12))
             ((= ,c ,(mme2-code-of 'out-op 'immhigh1)) (ash imm1 -12))
             ((= ,c ,(mme2-code-of 'out-op 'imm32)) (logior (ash imm0 16) imm1))
             (t 0)))))

(defmacro mme2-out-known (code)
  "whether output source CODE has a meaning: not NONE, RESERVED or a code past the enumeration"
  `(and (/= ,code ,(mme2-code-of 'out-op 'none)) (/= ,code ,(mme2-code-of 'out-op 'reserved))
        (<= ,code ,(reduce #'max (mapcar #'second (mme2-enum 'out-op))))))

(defmacro mme2-out (slot)
  "output SLOT (0 or 1): its method source sets the method, its data source sends"
  (let ((m (if (= slot 0) 'out0-mthd 'out1-mthd)) (e (if (= slot 0) 'out0-emit 'out1-emit))
        (none (mme2-code-of 'out-op 'none)))
    `(progn
       (unless (= ,m ,none)
         (if (mme2-out-known ,m)
             (let ((v (mme2-out-value ,m)))
               (declare (type (unsigned-byte 32) v))
               (setf (mme2-method cpu) (logand v #xFFF) (mme2-incr cpu) (bit-field v 12 4)))
             (mme2-illegal-code)))
       (unless (= ,e ,none)
         (if (mme2-out-known ,e)
             (let ((v (mme2-out-value ,e)))
               (declare (type (unsigned-byte 32) v))
               (mme2-send (mme2-method cpu) v)
               (setf (mme2-method cpu) (wrap 14 (+ (mme2-method cpu) (mme2-incr cpu)))))
             (mme2-illegal-code))))))

;;; ---- the instruction ----------------------------------------------------------------------------------------------

(defmme2 bundle
  (:doc "One instruction: the parameters, the predicate, ALU 0, ALU 1, output 0, output 1, the end (the header)")
  (setf (mme2-took cpu) 0)
  (when (or (and (/= pred-mode (mme2-code pred uuuu)) (= pred (mme2-code reg load0)))
            (mme2-names (mme2-code reg load0) alu0-src0 alu0-src1 alu1-src0 alu1-src1)
            (mme2-names (mme2-code out-op load0) out0-mthd out0-emit out1-mthd out1-emit))
    (setf (mme2-load0 cpu) (mme2-param)))
  (when (or (and (/= pred-mode (mme2-code pred uuuu)) (= pred (mme2-code reg load1)))
            (mme2-names (mme2-code reg load1) alu0-src0 alu0-src1 alu1-src0 alu1-src1)
            (mme2-names (mme2-code out-op load1) out0-mthd out0-emit out1-mthd out1-emit))
    (setf (mme2-load1 cpu) (mme2-param)))
  (let ((runs (if (= pred-mode (mme2-code pred uuuu))
                  15
                  ;; a predicate register IMM/IMMPAIR reads via slot 0 (imm0/imm1)
                  (mme2-runs pred-mode (mme2-src 0 pred)))))
    (declare (type (unsigned-byte 4) runs))
    (let ((run0 (= (bit-at runs 0) 1))
          (run1 (= (bit-at runs 1) 1))
          (x1 0)
          (y1 0))
      (declare (type (unsigned-byte 32) x1 y1))
      ;; ALU 0 and ALU 1 read their GPR operands from the pre-instruction register file in parallel,
      ;; while ALU 0 still sets CARRY (ADDC/SUBB/MULH) and both update RES0/RES1 before outputs run.
      (when run0 (setf (mme2-res0 cpu) (mme2-alu-eval 0 (mme2-src 0 alu0-src0) (mme2-src 0 alu0-src1))))
      (when run1 (setq x1 (mme2-src 1 alu1-src0) y1 (mme2-src 1 alu1-src1)))
      (when run0 (mme2-dst alu0-dst (mme2-res0 cpu)))
      (when run1
        (let ((r1 (mme2-alu-eval 1 x1 y1)))
          (setf (mme2-res1 cpu) r1)
          (mme2-dst alu1-dst r1))))
    (when (= (bit-at runs 2) 1) (mme2-out 0))
    (when (= (bit-at runs 3) 1) (mme2-out 1)))
  (if (or (= (mme2-ending cpu) 1) (= (mme2-running cpu) 0))
      (setf (mme2-running cpu) 0)
      (if (and (= (mme2-took cpu) 0) (> (mme2-loop-count cpu) 0) (= (mme2-ip cpu) (mme2-loop-end cpu)))
          (progn
            (setf (mme2-loop-count cpu) (- (mme2-loop-count cpu) 1))
            (branch-to (wrap 16 (+ (mme2-loop-start cpu) 1))))
          (setf (mme2-ending cpu) (if (= (mme2-took cpu) 1) 0 end-next))))
  nil)
