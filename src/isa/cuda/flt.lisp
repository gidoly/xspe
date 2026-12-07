;;;; flt.lisp - semantics of CUDA/PTX floating-point arithmetic, math, comparisons and conversions ([PTXISA]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Written with core's IEEE 754 primitives (src/core/float.lisp, docs/float.md)
;;;; and FOP (sem.lisp) under *CUDA-FENV*, matching src/isa/spirv/flt.lisp and
;;;; src/isa/spirv/ext450.lisp so that isel can match SPIR-V <-> CUDA directly.
;;;; References: [PTXISA] 9.7.3, 9.7.6, 9.7.9.

(in-package :isa.cuda)

;;; ---- floating-point arithmetic ([PTXISA] 9.7.3)

(defcuda add.f (a b)
  "IEEE 754 round-to-nearest-even float addition."
  (:float (w) (fop w (a b) (fadd (ffmt w) :rne a b))))

(defcuda sub.f (a b)
  "IEEE 754 round-to-nearest-even float subtraction."
  (:float (w) (fop w (a b) (fsub (ffmt w) :rne a b))))

(defcuda mul.f (a b)
  "IEEE 754 round-to-nearest-even float multiplication."
  (:float (w) (fop w (a b) (fmul (ffmt w) :rne a b))))

(defcuda div.rn.f (a b)
  "IEEE 754 round-to-nearest-even float division."
  (:float (w) (fop w (a b) (fdiv (ffmt w) :rne a b))))

(defcuda div.approx.f (a b)
  "Fast approximate float division (within 2 ULP for |b| in [2^-126, 2^126], [PTXISA] 9.7.3.6)."
  (:float (w) (fop w (a b) (fdiv (ffmt w) :rne a b) :ulp 20
                   :guard ((fzero-p (ffmt w) b) (fnonfinite w (fdiv (ffmt w) :rne a b))))))

(defcuda neg.f (a)
  "Negate floating-point sign bit."
  (:float (w) (fop w (a) (fneg (ffmt w) a))))

(defcuda abs.f (a)
  "Clear floating-point sign bit."
  (:float (w) (fop w (a) (fabs (ffmt w) a))))

(defcuda fma.rn.f (a b c)
  "Fused multiply-add a * b + c (round to nearest even)."
  (:float (w) (fop w (a b c) (fadd (ffmt w) :rne (fmul (ffmt w) :rne a b) c) :inexact t)))

;; PTX min.f / max.f: if one operand is NaN, returns the non-NaN operand
;; ([PTXISA] 9.7.3.10-11), matching GLSL.std.450 NMin / NMax.
(defcuda min.f (a b)
  "Minimum of a and b; if one operand is NaN, returns the other ([PTXISA] 9.7.3.10)."
  (:float (w) (fop w (a b) (cond ((fnan-p (ffmt w) a) b) ((fnan-p (ffmt w) b) a)
                                 ((= (flt (ffmt w) b a) 1) b) (t a)))))

(defcuda max.f (a b)
  "Maximum of a and b; if one operand is NaN, returns the other ([PTXISA] 9.7.3.11)."
  (:float (w) (fop w (a b) (cond ((fnan-p (ffmt w) a) b) ((fnan-p (ffmt w) b) a)
                                 ((= (flt (ffmt w) a b) 1) b) (t a)))))

(defcuda min.nan.f (a b)
  "Minimum of a and b; NaN propagates ([PTXISA] 9.7.3.10 .NaN)."
  (:float (w) (fop w (a b) (if (= (flt (ffmt w) b a) 1) b a)
                   :guard ((or (fnan-p (ffmt w) a) (fnan-p (ffmt w) b)) (fdefault-nan (ffmt w))))))

(defcuda max.nan.f (a b)
  "Maximum of a and b; NaN propagates ([PTXISA] 9.7.3.11 .NaN)."
  (:float (w) (fop w (a b) (if (= (flt (ffmt w) a b) 1) b a)
                   :guard ((or (fnan-p (ffmt w) a) (fnan-p (ffmt w) b)) (fdefault-nan (ffmt w))))))

;;; ---- math / transcendentals ([PTXISA] 9.7.3.13-21)

(defcuda sqrt.rn.f (a)
  "IEEE 754 correctly rounded square root."
  (:float (w) (fop w (a) (fsqrt (ffmt w) :rne a))))

(defcuda sqrt.approx.f (a)
  "Fast approximate square root ([PTXISA] 9.7.3.15)."
  (:float (w) (fop w (a) (fsqrt (ffmt w) :rne a) :inexact t)))

(defcuda rsqrt.approx.f (a)
  "Fast approximate reciprocal square root 1 / sqrt(a) ([PTXISA] 9.7.3.16)."
  (:float (w) (fop w (a) (fdiv (ffmt w) :rne (fconst (ffmt w) 1.0) (fsqrt (ffmt w) :rne a))
                   :ulp 20)))

(defcuda rcp.approx.f (a)
  "Fast approximate reciprocal 1 / a ([PTXISA] 9.7.3.14)."
  (:float (w) (fop w (a) (fdiv (ffmt w) :rne (fconst (ffmt w) 1.0) a) :ulp 10)))

(defcuda ex2.approx.f (a)
  "Fast approximate 2^a ([PTXISA] 9.7.3.20)."
  (:float (w) (fop w (a) (fexp2 (ffmt w) a) :inexact t)))

(defcuda lg2.approx.f (a)
  "Fast approximate log2(a) ([PTXISA] 9.7.3.19)."
  (:float (w) (fop w (a) (flog2 (ffmt w) a) :inexact t)))

(defcuda sin.approx.f (a)
  "Fast approximate sin(a) ([PTXISA] 9.7.3.17)."
  (:float (w) (fop w (a) (fsin (ffmt w) a) :inexact t)))

(defcuda cos.approx.f (a)
  "Fast approximate cos(a) ([PTXISA] 9.7.3.18)."
  (:float (w) (fop w (a) (fcos (ffmt w) a) :inexact t)))

;;; ---- floating-point rounding ([PTXISA] 9.7.9)

(defcuda cvt.rni.f (a)
  "Round to nearest integer, ties to even."
  (:float (w) (fop w (a) (fround-int (ffmt w) :rne a))))

(defcuda cvt.rmi.f (a)
  "Round toward -infinity (floor)."
  (:float (w) (fop w (a) (fround-int (ffmt w) :rdn a))))

(defcuda cvt.rpi.f (a)
  "Round toward +infinity (ceil)."
  (:float (w) (fop w (a) (fround-int (ffmt w) :rup a))))

(defcuda cvt.rzi.f (a)
  "Round toward zero (trunc)."
  (:float (w) (fop w (a) (fround-int (ffmt w) :rtz a))))

;;; ---- floating-point comparisons ([PTXISA] 9.7.6.1): result is .pred (u1)

(defcuda setp.eq.f  (a b) (:float (w) (fop w (a b) (feq (ffmt w) a b) :result :bool)))
(defcuda setp.ne.f  (a b)
  (:float (w) (fop w (a b) (- 1 (logior (funord (ffmt w) a b) (feq (ffmt w) a b))) :result :bool)))
(defcuda setp.lt.f  (a b) (:float (w) (fop w (a b) (flt (ffmt w) a b) :result :bool)))
(defcuda setp.le.f  (a b) (:float (w) (fop w (a b) (fle (ffmt w) a b) :result :bool)))
(defcuda setp.gt.f  (a b) (:float (w) (fop w (a b) (flt (ffmt w) b a) :result :bool)))
(defcuda setp.ge.f  (a b) (:float (w) (fop w (a b) (fle (ffmt w) b a) :result :bool)))

(defcuda setp.equ.f (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (feq (ffmt w) a b)) :result :bool)))
(defcuda setp.neu.f (a b) (:float (w) (fop w (a b) (- 1 (feq (ffmt w) a b)) :result :bool)))
(defcuda setp.ltu.f (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (flt (ffmt w) a b)) :result :bool)))
(defcuda setp.leu.f (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (fle (ffmt w) a b)) :result :bool)))
(defcuda setp.gtu.f (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (flt (ffmt w) b a)) :result :bool)))
(defcuda setp.geu.f (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (fle (ffmt w) b a)) :result :bool)))

(defcuda setp.num.f (a b)
  "Ordered (neither operand is NaN)."
  (:float (w) (fop w (a b) (- 1 (funord (ffmt w) a b)) :result :bool)))

(defcuda setp.nan.f (a b)
  "Unordered (either operand is NaN)."
  (:float (w) (fop w (a b) (funord (ffmt w) a b) :result :bool)))

;;; ---- float <-> integer and float <-> float conversions ([PTXISA] 9.7.9)

(defcuda cvt.rzi.u.f (a)
  "Convert float to unsigned integer, round toward zero."
  (:float (w rw)
    (fop w (a)
         (let ((i (fcvt-to-int (ffmt w) :rtz a -1 (ash 1 rw))))
           (if (<= 0 i (ones rw)) i (undefined-behavior)))
         :result :int :rw rw
         :guard ((or (finf-p (ffmt w) a) (fnan-p (ffmt w) a)) (undefined-behavior)))))

(defcuda cvt.rzi.s.f (a)
  "Convert float to signed integer, round toward zero."
  (:float (w rw)
    (fop w (a)
         (let ((i (fcvt-to-int (ffmt w) :rtz a (- -1 (ash 1 (1- rw))) (ash 1 (1- rw)))))
           (if (<= (- (ash 1 (1- rw))) i (1- (ash 1 (1- rw)))) (wrap rw i) (undefined-behavior)))
         :result :int :rw rw
         :guard ((or (finf-p (ffmt w) a) (fnan-p (ffmt w) a)) (undefined-behavior)))))

(defcuda cvt.rn.f.u (a)
  "Convert unsigned integer to float, round to nearest even."
  (:int (w rw) (int-to-f (ffmt rw) :rne a)))

(defcuda cvt.rn.f.s (a)
  "Convert signed integer to float, round to nearest even."
  (:int (w rw) (int-to-f (ffmt rw) :rne (sext w a))))

(defcuda cvt.rn.f.f (a)
  "Convert between float widths, round to nearest even."
  (:float (w rw) :require (/= w rw)
    (fop w (a) (fcvt (ffmt rw) (ffmt w) :rne a) :rw rw)))
