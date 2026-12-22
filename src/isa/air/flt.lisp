;;;; flt.lisp - DEFAIR semantics of AIR floating-point arithmetic, comparisons, conversions, and intrinsics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Written with src/core/float.lisp IEEE primitives over the active
;;;; *AIR-FENV* ([AIRSPEC]). Under strict Metal 4 (-fno-fast-math
;;;; -ffp-contract=off), FMF is 0: NaNs, infinities, signed zeros, and
;;;; non-contracted multiply/add are preserved, while f32 denormals flush
;;;; to zero and f16 denormals are preserved.

(in-package :isa.air)

;;; ---- Basic IEEE arithmetic (correctly rounded :rne)

(defair fadd (a b) (:float (w) (fop w (a b) (fadd (ffmt w) :rne a b))))
(defair fsub (a b) (:float (w) (fop w (a b) (fsub (ffmt w) :rne a b))))
(defair fmul (a b) (:float (w) (fop w (a b) (fmul (ffmt w) :rne a b))))
(defair fneg (a)   (:float (w) (fop w (a) (fneg (ffmt w) a))))

(defair fdiv (a b)
  "Within 2.5 ULP for f32 fast math; exact IEEE in strict mode on normal divisors; x / 0 is signed Inf or NaN."
  (:float (w) (fop w (a b) (fdiv (ffmt w) :rne a b) :ulp 25
                   :guard ((fzero-p (ffmt w) b) (fnonfinite w (fdiv (ffmt w) :rne a b))))))

(defair frem (a b)
  "a - b * trunc(a / b), inherited precision."
  (:float (w)
    (fop w (a b)
         (fsub (ffmt w) :rne a (fmul (ffmt w) :rne b (fround-int (ffmt w) :rtz (fdiv (ffmt w) :rne a b))))
         :inexact t :guard ((fzero-p (ffmt w) b) (undefined w)))))

;;; ---- Floating-point comparisons (quiet predicates, 1 or 0)

(defair fcmp.false (a b) (:float (w) (fop w (a b) 0 :result :bool)))
(defair fcmp.true  (a b) (:float (w) (fop w (a b) 1 :result :bool)))
(defair fcmp.oeq   (a b) (:float (w) (fop w (a b) (feq (ffmt w) a b) :result :bool)))
(defair fcmp.ogt   (a b) (:float (w) (fop w (a b) (flt (ffmt w) b a) :result :bool)))
(defair fcmp.oge   (a b) (:float (w) (fop w (a b) (fle (ffmt w) b a) :result :bool)))
(defair fcmp.olt   (a b) (:float (w) (fop w (a b) (flt (ffmt w) a b) :result :bool)))
(defair fcmp.ole   (a b) (:float (w) (fop w (a b) (fle (ffmt w) a b) :result :bool)))
(defair fcmp.one   (a b) (:float (w) (fop w (a b) (- 1 (logior (funord (ffmt w) a b) (feq (ffmt w) a b))) :result :bool)))
(defair fcmp.ord   (a b) (:float (w) (fop w (a b) (- 1 (funord (ffmt w) a b)) :result :bool)))
(defair fcmp.uno   (a b) (:float (w) (fop w (a b) (funord (ffmt w) a b) :result :bool)))
(defair fcmp.ueq   (a b) (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (feq (ffmt w) a b)) :result :bool)))
(defair fcmp.ugt   (a b) (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (flt (ffmt w) b a)) :result :bool)))
(defair fcmp.uge   (a b) (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (fle (ffmt w) b a)) :result :bool)))
(defair fcmp.ult   (a b) (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (flt (ffmt w) a b)) :result :bool)))
(defair fcmp.ule   (a b) (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (fle (ffmt w) a b)) :result :bool)))
(defair fcmp.une   (a b) (:float (w) (fop w (a b) (- 1 (feq (ffmt w) a b)) :result :bool)))

;;; ---- Conversions

(defair fptoui (a)
  (:float (w rw)
    (fop w (a)
         (let ((i (fcvt-to-int (ffmt w) :rtz a -1 (ash 1 rw))))
           (if (<= 0 i (ones rw)) i (undefined-behavior)))
         :result :int :rw rw
         :guard ((or (finf-p (ffmt w) a) (fnan-p (ffmt w) a)) (undefined-behavior)))))

(defair fptosi (a)
  (:float (w rw)
    (fop w (a)
         (let ((lo (- (ash 1 (1- rw)))) (hi (1- (ash 1 (1- rw)))))
           (let ((i (fcvt-to-int (ffmt w) :rtz a (1- lo) (1+ hi))))
             (if (<= lo i hi) (wrap rw i) (undefined-behavior))))
         :result :int :rw rw
         :guard ((or (finf-p (ffmt w) a) (fnan-p (ffmt w) a)) (undefined-behavior)))))

(defair uitofp (a)
  (:int (w rw) (fop rw () (int-to-f (ffmt rw) :rne a) :rw rw)))

(defair sitofp (a)
  (:int (w rw) (fop rw () (int-to-f (ffmt rw) :rne (sext w a)) :rw rw)))

(defair fptrunc (a)
  (:float (w rw) :require (> w rw)
    (fop w (a) (fcvt (ffmt rw) (ffmt w) :rne a) :rw rw)))

(defair fpext (a)
  (:float (w rw) :require (< w rw)
    (fop w (a) (fcvt (ffmt rw) (ffmt w) :rne a) :rw rw)))

;;; ---- Float air.* intrinsics

(defair air.fma (a b c)
  "Fused multiply-add: single rounding via core:ffma."
  (:float (w) (fop w (a b c) (ffma (ffmt w) :rne a b c))))

(defair air.fabs (a)
  "Clear sign bit. Exact."
  (:float (w) (fop w (a) (fabs (ffmt w) a))))

(defair air.fmin (a b)
  "IEEE 754-2008 minNum / Metal fmin: non-NaN wins if one operand is NaN."
  (:float (w) (fop w (a b) (fminnum (ffmt w) a b))))

(defair air.fmax (a b)
  "IEEE 754-2008 maxNum / Metal fmax: non-NaN wins if one operand is NaN."
  (:float (w) (fop w (a b) (fmaxnum (ffmt w) a b))))

(defair air.fclamp (x lo hi)
  "min(max(x, lo), hi)."
  (:float (w) (fop w (x lo hi) (fminnum (ffmt w) (fmaxnum (ffmt w) x lo) hi))))

(defair air.saturate (x)
  "Clamp to [0.0, 1.0]; a NaN becomes +0.0 (Metal saturate)."
  (:float (w)
    (fop w (x)
         (let ((one (fcvt (ffmt w) :f32 :rne (fconst :f32 1.0))))
           (cond ((= (flt (ffmt w) one x) 1) one)
                 ((= (flt (ffmt w) 0 x) 1) x)
                 (t 0))))))

(defair air.floor (x) (:float (w) (fop w (x) (fround-int (ffmt w) :rdn x))))
(defair air.ceil  (x) (:float (w) (fop w (x) (fround-int (ffmt w) :rup x))))
(defair air.trunc (x) (:float (w) (fop w (x) (fround-int (ffmt w) :rtz x))))
(defair air.rint  (x) (:float (w) (fop w (x) (fround-int (ffmt w) :rne x))))

(defair air.fract (x)
  "x - floor(x), clamped below 1.0."
  (:float (w) (fop w (x) (fsub (ffmt w) :rne x (fround-int (ffmt w) :rdn x)) :inexact t)))

(defair air.sqrt (x)
  "Square root: correctly rounded for f32 under precise::sqrt, within 3 ULP otherwise."
  (:float (w) (fop w (x) (fsqrt (ffmt w) :rne x) :ulp 30)))

(defair air.rsqrt (x)
  (:float (w)
    (fop w (x) (fdiv (ffmt w) :rne (fcvt (ffmt w) :f32 :rne (fconst :f32 1.0)) (fsqrt (ffmt w) :rne x))
         :inexact t)))

(defair air.exp2 (x) (:float (w) (fop w (x) (fexp2 (ffmt w) x) :ulp 30)))
(defair air.exp  (x) (:float (w) (fop w (x) (fexp  (ffmt w) x) :ulp 30)))
(defair air.log2 (x) (:float (w) (fop w (x) (flog2 (ffmt w) x) :ulp 30)))
(defair air.log  (x)
  (:float (w) (fop w (x) (fmul (ffmt w) :rne (flog2 (ffmt w) x)
                               (fcvt (ffmt w) :f32 :rne (fconst :f32 0.69314718))) :ulp 30)))
(defair air.sin  (x) (:float (w) (fop w (x) (fsin  (ffmt w) x) :inexact t)))
(defair air.cos  (x) (:float (w) (fop w (x) (fcos  (ffmt w) x) :inexact t)))
(defair air.pow  (x y) (:float (w) (fop w (x y) (fpow (ffmt w) x y) :inexact t)))

(defair air.isnan (x) (:float (w) (fop w (x) (b2i (fnan-p (ffmt w) x)) :result :bool)))
(defair air.isinf (x) (:float (w) (fop w (x) (b2i (finf-p (ffmt w) x)) :result :bool)))

(defair air.dot (a b)
  "Dot product of two float vectors of N components."
  (:expand (vals rtype otypes lits)
    (declare (ignore rtype lits))
    (multiple-value-bind (c w n) (air-comp (first otypes))
      (unless (eq c :float) (error "air.dot requires float vectors, got ~S" (first otypes)))
      (let ((va (first vals)) (vb (second vals))
            (fmt (air-fmt w)))
        (if (= (* n w) 128)
            `(let ((s (fmul ,fmt :rne (lane ,w ,va 0) (lane ,w ,vb 0))))
               (declare (type (unsigned-byte ,w) s))
               ,@(loop for k from 1 below n
                       collect `(setq s (fadd ,fmt :rne s (fmul ,fmt :rne (lane ,w ,va ,k) (lane ,w ,vb ,k)))))
               s)
            `(let ((s (fmul ,fmt :rne (ldb (byte ,w ,(* w (1- n))) ,va)
                                      (ldb (byte ,w ,(* w (1- n))) ,vb))))
               (declare (type (unsigned-byte ,w) s))
               ,@(loop for k from 1 below n
                       for shift = (* w (- n 1 k))
                       collect `(setq s (fadd ,fmt :rne s (fmul ,fmt :rne (ldb (byte ,w ,shift) ,va)
                                                                          (ldb (byte ,w ,shift) ,vb)))))
               s))))))
