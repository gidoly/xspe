;;;; fnan.lisp - A64's scalar FP arithmetic on x86-64 through the NaN rule its float mode declares.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Under an hle build (the kit's: FPSR's flags left out, tests/isa/spu/hlebuild.lisp) and FPCR's fields at
;;;; their reset value (the seeds: RN, no FZ, no DN, no AHP), FADD, FSUB, FMUL, FNMUL, FDIV and FSQRT, single
;;;; and double precision, are x86's exact SSE forms (ADDSS ... SQRTSS, ADDSD ... SQRTSD) repaired by A64's
;;;; declared rule (src/isa/a64/fpmode.lisp, :nan-rule :snan-first, :default-nan :core; src/isel/fnan.lisp):
;;;; each variant checked on samples, with the NaN operands among them, and proved by SAT against the A64
;;;; semantics. The modes as declared come first.

(in-package :isel)

(format t "a64 :fpcr: nan rule ~(~S~), invalid gives ~X, tininess ~(~S~)~%"
        (float-mode-key 'isa.a64::a64 :nan-rule) (float-mode-default-nan 'isa.a64::a64 :f64)
        (float-mode-key 'isa.a64::a64 :tininess))
(format t "x86 :mxcsr: nan rule ~(~S~), invalid gives ~X, tininess ~(~S~)~%"
        (float-mode-key 'isa.x86::x86 :nan-rule) (float-mode-default-nan 'isa.x86::x86 :f64)
        (float-mode-key 'isa.x86::x86 :tininess))

(let ((seeds '((fpcr 22 2 0) (fpcr 24 1 0) (fpcr 25 1 0) (fpcr 26 1 0)))
      (names '(isa.a64::fadd-float isa.a64::fsub-float isa.a64::fmul-float isa.a64::fnmul-float
               isa.a64::fdiv-float isa.a64::fsqrt-float isa.a64::fmadd-float
               isa.a64::fmsub-float isa.a64::fnmadd-float isa.a64::fnmsub-float))
      (host (isel-host :x86)))
  (dolist (e (guest-search 'isa.a64::a64 host :names names :why t :seeds seeds))
    (if (eq (second e) :refused)
        (format t "~(~A~): ~A~%" (first e) (third e))
        (dolist (v (cdr e))
          (let ((trap (and (assoc '(:trap) (third v) :test #'equal) t)))
            (multiple-value-bind (ok n)
                (let ((*seed* (guest-sample-seed (first e)))) (verify-guest-variant 'isa.a64::a64 host (first e) v 64))
              (format t "~(~A~) ~A~A: ~D of ~D samples hold, ~(~A~)~%" (first e)
                      (cond ((member '(not (eql isa.a64::ftype '0)) (second v) :test #'equal) "double")
                            ((member '(not (eql isa.a64::ftype '1)) (second v) :test #'equal) "single")
                            (t "single and double"))
                      (if trap " (fast-trap)" "")
                      ok n (first (prove-guest-variant 'isa.a64::a64 host (first e) v)))))))))

;; DN=1 scalar FP fast-trap (including fused-only fmadd-float)
(let ((seeds '((fpcr 22 2 0) (fpcr 24 1 0) (fpcr 25 1 1) (fpcr 26 1 0)))
      (names '(isa.a64::fadd-float isa.a64::fsub-float isa.a64::fmul-float isa.a64::fmadd-float))
      (host (isel-host :x86)))
  (dolist (e (guest-search 'isa.a64::a64 host :names names :why t :seeds seeds))
    (let ((v (find-if (lambda (x) (and (consp x) (assoc '(:trap) (third x) :test #'equal))) (cdr e))))
      (if (null v)
          (format t "dn=1 ~(~A~): missing fast-trap~%" (first e))
          (multiple-value-bind (ok n)
              (let ((*seed* (guest-sample-seed (first e)))) (verify-guest-variant 'isa.a64::a64 host (first e) v 64))
            (format t "dn=1 ~(~A~) fast-trap: ~D of ~D samples hold, ~(~A~)~@[ (fused-fma=~A)~]~%"
                    (first e) ok n (first (prove-guest-variant 'isa.a64::a64 host (first e) v))
                    (and (eq (first e) 'isa.a64::fmadd-float)
                         (let ((ops (mapcan (lambda (w) (plan-ops (cdr w))) (third v))))
                           (and (some (lambda (op) (search "VFMADD" (format nil "~A" op))) ops)
                                (not (some (lambda (op) (search "MULSS" (format nil "~A" op))) ops))
                                t)))))))))

;; the rule must be the declared one: with A64's quiet-NaN-addend case left out of its mode, FMADD's exact plan
;; (the addend quieted where infinity times zero gives the default NaN) is refuted, not proved
(let ((core::*float-modes*
        (mapcar (lambda (m)
                  (if (eq (first m) 'isa.a64::a64)
                      (list* (first m) (second m)
                             (let ((keys (copy-list (cddr m)))) (setf (getf keys :fma-qnan-addend-invalid) nil) keys))
                      m))
                core::*float-modes*))
      (host (isel-host :x86)))
  (let ((e (first (guest-search 'isa.a64::a64 host :names '(isa.a64::fmadd-float) :why t
                                :seeds '((fpcr 22 2 0) (fpcr 24 1 0) (fpcr 25 1 0) (fpcr 26 1 0))))))
    (let ((exact (find-if (lambda (v) (and (consp v) (not (assoc '(:trap) (third v) :test #'equal)))) (cdr e))))
      (format t "fmadd-float without the addend case: ~(~A~)~%"
              (cond ((eq (second e) :refused) (third e))
                    ((null exact) "no exact variant")
                    (t (first (prove-guest-variant 'isa.a64::a64 host (first e) exact))))))))

;; RND 4-field stride covers every 2-bit value, UNSAT guard is refused, and satisfiable guard stays unsampled-checked
(let ((host (isel-host :x86)))
  (let ((*seed* (guest-sample-seed 'isa.a64::fsub-float))
        (seen nil))
    (dotimes (i 32)
      (pushnew (rnd 2) seen)
      (rnd 5) (rnd 5) (rnd 5))
    (format t "rnd 4-field stride 2-bit values: ~S~%" (sort seen #'<)))
  (let ((*auto-pair-samples* 8))
    (multiple-value-bind (reason unsampled)
        (auto-pair-variant 'isa.a64::a64 host 'isa.a64::fadd-float
                           '(0 ((eql isa.a64::ftype '99)) nil nil))
      (format t "unsat-guard check: reason=~S unsampled=~S~%" reason unsampled))
    (format t "satisfiable guard unsat-p: ~S~%"
            (auto-pair-guard-unsat-p 'isa.a64::a64 'isa.a64::fadd-float
                                     '((= isa.a64::rn 7) (= isa.a64::rm 11) (= isa.a64::rd 13))))))
