;; An assembler of the Turing macro unit's instructions (src/isa/nvmme) for the tests: mme2_sem (sem.lisp) and the
;; GA10F's 3D engine (tests/isa/sm53/macro2.lisp). The names are those of gen/enc.lisp.

(in-package :isa.nvmme)

;;; an assembler of one instruction from the names of gen/enc.lisp: (ins :op0 'sub :d0 'r1 :a0 'load0 ...)
(defun rg (r) (mme2-code-of 'reg r))
(defun ins (&key (end 0) (pmode 'uuuu) (pred 'zero) (op0 'add) (d0 'zero) (a0 'zero) (b0 'zero) (i0 0)
                 (op1 'add) (d1 'zero) (a1 'zero) (b1 'zero) (i1 0) (m0 'none) (e0 'none) (m1 'none) (e1 'none))
  (isa-encode 'nvmme 'bundle :end-next end :pred-mode (mme2-code-of 'pred pmode) :pred (rg pred)
              :alu0-op (mme2-code-of 'alu-op op0) :alu0-dst (rg d0) :alu0-src0 (rg a0) :alu0-src1 (rg b0)
              :imm0 i0 :alu1-op (mme2-code-of 'alu-op op1) :alu1-dst (rg d1) :alu1-src0 (rg a1)
              :alu1-src1 (rg b1) :imm1 i1 :out0-mthd (mme2-code-of 'out-op m0) :out0-emit (mme2-code-of 'out-op e0)
              :out1-mthd (mme2-code-of 'out-op m1) :out1-emit (mme2-code-of 'out-op e1)))
(defun mov (d a i &optional (end 0)) (ins :d0 d :a0 a :i0 i :end end))
(defun mov2 (d a i dd aa ii &optional (end 0)) (ins :d0 d :a0 a :i0 i :d1 dd :a1 aa :i1 ii :end end))
(defun snd (m r &optional (end 0)) (ins :a0 r :i0 m :m0 'imm0 :e0 'alu0 :end end))
(defun snd2 (m r mm rr &optional (end 0))
  (ins :a0 r :i0 m :m0 'imm0 :e0 'alu0 :a1 rr :i1 mm :m1 'imm1 :e1 'alu1 :end end))
(defun nop () (ins))

(defun word-of (j) (case j (0 (mme2-word-order 0)) (1 (mme2-word-order 1)) (t (mme2-word-order 2))))
;; the words of the instructions INSNS as the code RAM holds them, from the first
(defun assemble (insns)
  (let ((ws (make-list (* 3 (length insns)) :initial-element 0)))
    (loop for x in insns for k from 0
          do (dotimes (j 3) (setf (nth (+ (* 3 k) (word-of j)) ws) (ldb (byte 32 (* 32 j)) x))))
    ws))
