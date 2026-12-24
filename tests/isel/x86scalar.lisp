;;;; x86scalar.lisp - the scalar float tiles (src/isel/x86vec.lisp), and which build CPU has the EVEX ones.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every scalar float tile under the tests' build CPU (every feature, src/isa/x86/hostall.lisp), one line each:
;;;; the form, its kind, its operands' kinds, its body. Then the same build under a CPU without AVX-512F (Zen 3's
;;;; features): its tiles have no EVEX form, so the recompiler's code for such a CPU never holds one, and every
;;;; other tile is as before.

(in-package :isel)

(defun evex-tile-p (tl)
  (= (isa.x86::x86e isa.x86::evex (aref isa.x86::*x86-enc* (isa.x86::x86f-index (isa.x86:find-x86-form (getf tl :op))))) 1))

(defun scalar-tiles-summary (label)
  (let ((tiles (x86-scalar-float-tiles)))
    (format t "~A: ~D scalar float tiles, ~D of them EVEX~%" label (length tiles) (count-if #'evex-tile-p tiles))
    tiles))

(defvar *all-tiles* (scalar-tiles-summary "every feature"))
(dolist (tl *all-tiles*)
  ;; the operands' names without their package
  (let ((*package* (find-package :isa.x86)))
    (format t "  ~(~A~) ~(~S ~S~)~:[~; finite~] ~(~S~)~%" (getf tl :op) (getf tl :rkind) (getf tl :okinds)
            (getf tl :finite) (getf tl :body))))

;; on general registers (x86-scalar-gpr-tiles): an :i64 tile per scalar one, priced with its moves; one in the
;; tiles a guest of 64-bit leaves covers with (x86-scalar-tiles)
(let* ((gpr (x86-scalar-gpr-tiles))
       (sd (find '(:xmm isa.x86::vaddsd.xmm.xmm.xmm.rz-sae) gpr :key (lambda (tl) (getf tl :op)) :test #'equal))
       (si (find '(:xmm isa.x86::vcvtsi2ss.xmm.xmm.r32.rn-sae) gpr :key (lambda (tl) (getf tl :op)) :test #'equal))
       (*package* (find-package :isa.x86)))
  (format t "on general registers: ~D tiles, ~D in the scalar tiles~%" (length gpr)
          (count-if (lambda (tl) (consp (getf tl :op))) (intersection gpr (x86-scalar-tiles))))
  (dolist (tl (list sd si))
    (format t "  ~(~S ~S~) widths ~(~S~) result ~D~:[~; finite~], ~D units (~D the form alone)~%"
            (getf tl :op) (getf tl :body) (getf tl :widths) (getf tl :rwidth) (getf tl :finite)
            (x86-cost (getf tl :op) :i64) (x86-cost (second (getf tl :op)) nil))))

;; bound as a lane tile is (vec-finite-bind): a binary64 operand only where it is known finite, a binary32 none
(let ((bind (vec-finite-bind nil))
      (add (find 'isa.x86::vaddsd.xmm.xmm.xmm.rz-sae *all-tiles* :key (lambda (tl) (getf tl :op))))
      (adds (find 'isa.x86::vaddss.xmm.xmm.xmm.rz-sae *all-tiles* :key (lambda (tl) (getf tl :op)))))
  (format t "vaddsd {rz-sae} on a guest register: ~(~S~); on 1.0: ~S; vaddss {rz-sae} on 1.0f: ~(~S~)~%"
          (funcall bind add 'isa.x86::src1 :f64 '(reg fpr 1))
          (funcall bind add 'isa.x86::src1 :f64 #x3FF0000000000000)
          (funcall bind adds 'isa.x86::src1 :f32 #x3F800000)))

;; an integer converted to a float is a function of the integer's value (prove.lisp, BLAST-INT-TO-F): the same
;; conversion of the same value is proved, the conversion of a 64-bit value and of its low 32 bits (VCVTUSI2SS's
;; r32 form) or of a signed and an unsigned reading of the same bits is not
(let ((x '(:reg 1)))
  (format t "int-to-f of the same 64 bits: ~(~S~); of 64 bits and their low 32: ~(~S~); signed and unsigned: ~(~S~)~%"
          (car (prove-same `(int-to-f :f32 :rne (wrap 64 ,x)) `(int-to-f :f32 :rne (wrap 64 ,x))))
          (car (prove-same `(int-to-f :f32 :rne (wrap 64 ,x)) `(int-to-f :f32 :rne (wrap 32 ,x))))
          (car (prove-same `(int-to-f :f64 :rne (sext 64 ,x)) `(int-to-f :f64 :rne (wrap 64 ,x))))))

;; a float truncated to an integer, by its bits: x86's conversion (its indefinite for a NaN or a value out of
;; range) with the indefinite replaced by 0 for a NaN, else by the bound on the operand's side, is the saturated
;; conversion; without the NaN's 0, or with its bounds one apart, it is not
(let* ((x '(:reg 1))
       (sat `(fcvt-to-int :f64 :rtz ,x ,(- (ash 1 63)) ,(1- (ash 1 63))))
       (v `(fcvt-to-int :f64 :rtz ,x ,(- -1 (ash 1 63)) ,(ash 1 63)))
       (x86 `(if (fnan-p :f64 ,x) ,(ash 1 63) (if (< ,v ,(- (ash 1 63))) ,(ash 1 63)
                                                  (if (> ,v ,(1- (ash 1 63))) ,(ash 1 63) (wrap 64 ,v)))))
       (side `(if (> ,x ,(1- (ash 1 63))) ,(ash 1 63) ,(1- (ash 1 63)))))
  (format t "truncated and saturated as x86's, fixed: ~(~S~); without the NaN's 0: ~(~S~); to bounds one apart: ~(~S~)~%"
          (car (prove-same `(wrap 64 ,sat)
                           `(if (= ,x86 ,(ash 1 63)) (if (> (logand ,x ,(1- (ash 1 63))) #x7FF0000000000000) 0 ,side) ,x86)))
          (car (prove-same `(wrap 64 ,sat) `(if (= ,x86 ,(ash 1 63)) ,side ,x86)))
          (car (prove-same `(wrap 64 ,sat) `(wrap 64 (fcvt-to-int :f64 :rtz ,x ,(- (ash 1 63)) ,(- (ash 1 63) 2)))))))

;; x86's divisions as tiles that trap (x86.lisp, X86-DIV-TILES): each one's body and trap conditions, written with
;; no division (checked against the form's own when the tiles are made). IDIV r/m64's conditions are not 0 wherever
;; a guest's 64-bit signed division's are (a zero divisor alone), and are once x86's -2^63 by -1 is or'ed in
;; (X86-TRAP-EXTEND): the recompiler leaves that case to the interpreter
(dolist (tl (x86-div-tiles))
  (format t "~(~S~): ~(~S~)~%  traps ~(~S~)~%" (getf tl :op) (getf tl :body) (getf tl :traps)))
(let* ((a '(:reg 1)) (b '(:reg 2))
       (idiv (find '(:div isa.x86::idiv.r/m64 :rax) (x86-div-tiles) :key (lambda (tl) (getf tl :op)) :test #'equal))
       (traps `(let ((isa.x86::rax (wrap 64 ,a)) (isa.x86::src (wrap 64 ,b))) (logior ,@(getf idiv :traps))))
       (zero `(b2i (= (wrap 64 ,b) 0)))
       (extended (x86-trap-extend zero (list (cons '(:gpr 0) `(wrap 64 (truncate (sext 64 ,a) (sext 64 ,b))))))))
  (format t "IDIV r/m64 traps where only a zero divisor is left to the interpreter: ~(~S~); with -2^63 by -1 too: ~(~S~)~%"
          (car (prove-same traps 0 :assume `(= ,zero 0)))
          (car (prove-same traps 0 :assume `(= ,extended 0)))))

;; the operand constraints of a form, from its operands and its body (x86.lisp, X86-CONSTRAINTS), and a tile as
;; the forms it runs with them (X86-TILE-STEPS): what the recompiler's one allocator places (src/rec/gen.lisp)
(flet ((name (x) (if (isa.x86::x86-form-p x) (isa.x86:x86f-name x) x)))
  (let ((*print-pretty* nil))
    (dolist (n '(isa.x86::mul.r/m64 isa.x86::div.r/m64 isa.x86::idiv.r/m64 isa.x86::setb.r/m8
                 isa.x86::cmovb.r64.r/m64 isa.x86::adc.r64.r/m64 isa.x86::shl.r/m64.cl isa.x86::cqo))
      (format t "constraints ~(~A~): ~(~S~)~%" n (x86-constraints (isa.x86:find-x86-form n))))
    (dolist (op '((:out isa.x86::mul.r/m64 isa.x86::rdx) (:div isa.x86::div.r/m64 :rdx) (:div isa.x86::idiv.r/m64 :rax)
                  (:cc isa.x86::cmp.r/m64.r64 isa.x86::setb.r/m8) (:cc isa.x86::cmp.r/m64.r64 isa.x86::cmovb.r64.r/m64)))
      (format t "steps ~(~S~):~%" op)
      (dolist (s (x86-tile-steps op (x86-tile-of op) #'isa.x86:find-x86-form))
        (format t "  ~(~S~)~%"
                (loop for (k v) on s by #'cddr
                      append (list k (cond ((eq k :form) (name v))
                                           ((eq k :setup) (mapcar (lambda (u) (cons (car u) (name (cdr u)))) v))
                                           (t v)))))))))

(defmodel host :family x86 :isa x86 :role :host :vendor "AuthenticAMD" :cpu-family 25 :cpu-model 33 :march "znver3"
  :source "tests/isel/x86scalar.lisp"
  :features (:sse :sse2 :sse3 :ssse3 :sse4-1 :sse4-2 :popcnt :pclmulqdq :aes :avx :avx2 :fma :f16c :bmi1 :bmi2 :lzcnt
             :movbe :adx :rdrand :rdseed :sha :vaes :xsave))

(let* ((tiles (scalar-tiles-summary "without AVX-512F (Zen 3's features)"))
       (kept (remove-if #'evex-tile-p *all-tiles*)))
  (format t "the forms of the EVEX tiles the build CPU runs: ~D~%"
          (count-if (lambda (tl) (isa.x86:x86-form-host-p (getf tl :op))) (remove-if-not #'evex-tile-p *all-tiles*)))
  (format t "the other tiles, the same: ~A~%" (if (equal tiles kept) "yes" "NO")))

;; x86-same-on-samples-p refuses expressions reading free symbols outside VARS (such as sysforms.lisp's CPU) or :unknown
(format t "samples pure=~(~S~) free=~(~S~) unknown=~(~S~)~%"
        (x86-same-on-samples-p '(wrap 32 (logxor isa.x86::dest isa.x86::dest)) 0 '(isa.x86::dest))
        (x86-same-on-samples-p '(if (logbitp 32 (isa.x86::x86-sys isa.x86::cpu 38 (wrap 16 isa.x86::dest) 0 0))
                                    isa.x86::dest 0) 0 '(isa.x86::dest))
        (x86-same-on-samples-p ':unknown 0 '(isa.x86::dest)))
