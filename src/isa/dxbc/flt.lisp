;;;; flt.lisp - semantics of DXBC SM 5.0/5.1 float arithmetic, math, comparisons, and conversions ([DXBCSPEC]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Written with core's IEEE 754 primitives (src/core/float.lisp) and FOP
;;;; (sem.lisp) under *DXBC-FENV*, matching src/isa/spirv/flt.lisp and
;;;; src/isa/dxil/flt.lisp.

(in-package :isa.dxbc)

;;; ---- Float arithmetic ----

(defdxbc add (a b) (:float (w) (fop w (a b) (fadd (ffmt w) :rne a b))))
(defdxbc mul (a b) (:float (w) (fop w (a b) (fmul (ffmt w) :rne a b))))

(defdxbc div (a b)
  "Floating-point division (within 2.5 ULP in D3D11/12 spec)."
  (:float (w) (fop w (a b) (fdiv (ffmt w) :rne a b) :ulp 25
                   :guard ((fzero-p (ffmt w) b) (fnonfinite w (fdiv (ffmt w) :rne a b))))))

(defdxbc mad (a b c)
  "a * b + c ([DXBCSPEC])."
  (:float (w) (fop w (a b c) (fadd (ffmt w) :rne (fmul (ffmt w) :rne a b) c) :inexact t)))

(defdxbc min (a b)
  "Minimum of a and b; if one operand is NaN, returns the other ([DXBCSPEC])."
  (:float (w) (fop w (a b) (cond ((fnan-p (ffmt w) a) b) ((fnan-p (ffmt w) b) a)
                                 ((= (flt (ffmt w) b a) 1) b) (t a)))))

(defdxbc max (a b)
  "Maximum of a and b; if one operand is NaN, returns the other ([DXBCSPEC])."
  (:float (w) (fop w (a b) (cond ((fnan-p (ffmt w) a) b) ((fnan-p (ffmt w) b) a)
                                 ((= (flt (ffmt w) a b) 1) b) (t a)))))

(defdxbc dp2 (ax ay bx by)
  (:float (w) (fop w (ax ay bx by)
                   (fadd (ffmt w) :rne (fmul (ffmt w) :rne ax bx) (fmul (ffmt w) :rne ay by))
                   :inexact t)))

(defdxbc dp3 (ax ay az bx by bz)
  (:float (w) (fop w (ax ay az bx by bz)
                   (fadd (ffmt w) :rne
                         (fadd (ffmt w) :rne (fmul (ffmt w) :rne ax bx) (fmul (ffmt w) :rne ay by))
                         (fmul (ffmt w) :rne az bz))
                   :inexact t)))

(defdxbc dp4 (ax ay az aw bx by bz bw)
  (:float (w) (fop w (ax ay az aw bx by bz bw)
                   (fadd (ffmt w) :rne
                         (fadd (ffmt w) :rne
                               (fadd (ffmt w) :rne (fmul (ffmt w) :rne ax bx) (fmul (ffmt w) :rne ay by))
                               (fmul (ffmt w) :rne az bz))
                         (fmul (ffmt w) :rne aw bw))
                   :inexact t)))

;;; ---- Float math ----

(defdxbc sqrt (a)
  (:float (w) (fop w (a) (fsqrt (ffmt w) :rne a) :inexact t
                   :guard ((and (= (fsign (ffmt w) a) 1) (not (fzero-p (ffmt w) a)))
                           (fnonfinite w (fdefault-nan (ffmt w)))))))

(defdxbc rsq (a)
  (:float (w) (fop w (a) (fdiv (ffmt w) :rne (fconst (ffmt w) 1.0) (fsqrt (ffmt w) :rne a)) :ulp 20
                   :guard ((or (fzero-p (ffmt w) a) (= (fsign (ffmt w) a) 1))
                           (fnonfinite w (fdiv (ffmt w) :rne (fconst (ffmt w) 1.0) (fsqrt (ffmt w) :rne a)))))))

(defdxbc rcp (a)
  (:float (w) (fop w (a) (fdiv (ffmt w) :rne (fconst (ffmt w) 1.0) a) :ulp 20
                   :guard ((fzero-p (ffmt w) a) (fnonfinite w (fdiv (ffmt w) :rne (fconst (ffmt w) 1.0) a))))))

(defdxbc exp (a)
  (:float (w) (fop w (a) (fexp2 (ffmt w) a) :inexact t
                   :guard ((finf-p (ffmt w) a) (fnonfinite w (fexp2 (ffmt w) a))))))

(defdxbc log (a)
  (:float (w) (fop w (a) (flog2 (ffmt w) a) :inexact t
                   :guard ((or (fzero-p (ffmt w) a) (= (fsign (ffmt w) a) 1) (finf-p (ffmt w) a)
                               (= (feq (ffmt w) a (fconst (ffmt w) 1.0)) 1))
                           (if (= (feq (ffmt w) a (fconst (ffmt w) 1.0)) 1)
                               0
                               (fnonfinite w (flog2 (ffmt w) a)))))))

(defdxbc sincos.sin (a)
  (:float (w) (fop w (a) (fsin (ffmt w) a) :inexact t
                   :guard ((finf-p (ffmt w) a) (fnonfinite w (fsin (ffmt w) a))))))

(defdxbc sincos.cos (a)
  (:float (w) (fop w (a) (fcos (ffmt w) a) :inexact t
                   :guard ((finf-p (ffmt w) a) (fnonfinite w (fcos (ffmt w) a))))))

(defdxbc frc (a)
  (:float (w) (fop w (a) (fsub (ffmt w) :rne a (fround-int (ffmt w) :rdn a)) :inexact t)))

(defdxbc round_ne (a) (:float (w) (fop w (a) (fround-int (ffmt w) :rne a))))
(defdxbc round_ni (a) (:float (w) (fop w (a) (fround-int (ffmt w) :rdn a))))
(defdxbc round_pi (a) (:float (w) (fop w (a) (fround-int (ffmt w) :rup a))))
(defdxbc round_z  (a) (:float (w) (fop w (a) (fround-int (ffmt w) :rtz a))))

;;; ---- Float comparisons: #xFFFFFFFF if true, 0 if false ----

(defdxbc eq (a b) (:float (w) (fop w (a b) (if (= (feq (ffmt w) a b) 1) (ones w) 0) :result :int :rw w)))
(defdxbc ne (a b) (:float (w) (fop w (a b) (if (= (feq (ffmt w) a b) 0) (ones w) 0) :result :int :rw w)))
(defdxbc lt (a b) (:float (w) (fop w (a b) (if (= (flt (ffmt w) a b) 1) (ones w) 0) :result :int :rw w)))
(defdxbc ge (a b) (:float (w) (fop w (a b) (if (= (fle (ffmt w) b a) 1) (ones w) 0) :result :int :rw w)))

;;; ---- Float <-> integer and f16 <-> f32 conversions ----

(defdxbc ftou (a)
  "Float to unsigned int, round toward zero, clamped to [0, #xFFFFFFFF]; NaN -> 0."
  (:float (w rw)
    (fop w (a)
         (if (fnan-p (ffmt w) a)
             0
             (let ((i (fcvt-to-int (ffmt w) :rtz a -1 (ash 1 rw))))
               (satu rw i)))
         :result :int :rw rw)))

(defdxbc ftoi (a)
  "Float to signed int, round toward zero, clamped to [INT_MIN, INT_MAX]; NaN -> 0."
  (:float (w rw)
    (fop w (a)
         (if (fnan-p (ffmt w) a)
             0
             (let ((i (fcvt-to-int (ffmt w) :rtz a (- -1 (ash 1 (1- rw))) (ash 1 (1- rw)))))
               (wrap rw (sats rw i))))
         :result :int :rw rw)))

(defdxbc utof (a) (:int (w rw) (int-to-f (ffmt rw) :rne a)))
(defdxbc itof (a) (:int (w rw) (int-to-f (ffmt rw) :rne (sext w a))))

(defdxbc f32tof16 (a)
  "Convert binary32 to binary16 in low 16 bits of 32-bit integer ([DXBCSPEC])."
  (:float (w) :require (= w 32)
    (fop 32 (a) (fcvt :f16 :f32 :rne a) :result :int :rw 32)))

(defdxbc f16tof32 (a)
  "Convert binary16 in low 16 bits of 32-bit integer to binary32 ([DXBCSPEC])."
  (:int (w) :require (= w 32)
    (fcvt :f32 :f16 :rne (wrap 16 a))))
