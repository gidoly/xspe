;;;; flt.lisp - semantics of DXIL floating-point arithmetic, math, comparisons and conversions ([DXILSPEC]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Written with core's IEEE 754 primitives (src/core/float.lisp, docs/float.md)
;;;; and FOP (sem.lisp) under *DXIL-FENV*, matching src/isa/spirv/flt.lisp and
;;;; src/isa/spirv/ext450.lisp so isel matches SPIR-V <-> DXIL directly.

(in-package :isa.dxil)

;;; ---- LLVM 3.7 float arithmetic

(defdxil fadd (a b) (:float (w) (fop w (a b) (fadd (ffmt w) :rne a b))))
(defdxil fsub (a b) (:float (w) (fop w (a b) (fsub (ffmt w) :rne a b))))
(defdxil fmul (a b) (:float (w) (fop w (a b) (fmul (ffmt w) :rne a b))))

(defdxil fdiv (a b)
  "Floating-point division (within 2.5 ULP in D3D12 shader spec; x / 0 gives IEEE infinity/NaN)."
  (:float (w) (fop w (a b) (fdiv (ffmt w) :rne a b) :ulp 25
                   :guard ((fzero-p (ffmt w) b) (fnonfinite w (fdiv (ffmt w) :rne a b))))))

(defdxil frem (a b)
  "Floating-point remainder a - b * trunc(a / b)."
  (:float (w)
    (fop w (a b)
         (fsub (ffmt w) :rne a (fmul (ffmt w) :rne b (fround-int (ffmt w) :rtz (fdiv (ffmt w) :rne a b))))
         :inexact t :guard ((fzero-p (ffmt w) b) (undefined w)))))

;;; ---- DXIL float and math intrinsics ([DXILSPEC])

(defdxil fabs (a)
  "Clear floating-point sign bit (dx.op.unary, opcode 6)."
  (:float (w) (fop w (a) (fabs (ffmt w) a))))

(defdxil fmin (a b)
  "Minimum of a and b; if one operand is NaN, returns the other (dx.op.binary, opcode 36)."
  (:float (w) (fop w (a b) (cond ((fnan-p (ffmt w) a) b) ((fnan-p (ffmt w) b) a)
                                 ((= (flt (ffmt w) b a) 1) b) (t a)))))

(defdxil fmax (a b)
  "Maximum of a and b; if one operand is NaN, returns the other (dx.op.binary, opcode 35)."
  (:float (w) (fop w (a b) (cond ((fnan-p (ffmt w) a) b) ((fnan-p (ffmt w) b) a)
                                 ((= (flt (ffmt w) a b) 1) b) (t a)))))

(defdxil fmad (a b c)
  "a * b + c (dx.op.tertiary, opcode 46)."
  (:float (w) (fop w (a b c) (fadd (ffmt w) :rne (fmul (ffmt w) :rne a b) c) :inexact t)))

(defdxil fma (a b c)
  "Fused multiply-add a * b + c, single rounding (dx.op.tertiary, opcode 47)."
  (:float (w) (fop w (a b c) (ffma (ffmt w) :rne a b c))))

(defdxil sqrt (a)
  "Square root (dx.op.unary, opcode 24)."
  (:float (w) (fop w (a) (fsqrt (ffmt w) :rne a) :inexact t
                   :guard ((and (= (fsign (ffmt w) a) 1) (not (fzero-p (ffmt w) a)))
                           (fnonfinite w (fdefault-nan (ffmt w)))))))

(defdxil rsqrt (a)
  "Reciprocal square root 1 / sqrt(a) (dx.op.unary, opcode 25)."
  (:float (w) (fop w (a) (fdiv (ffmt w) :rne (fconst (ffmt w) 1.0) (fsqrt (ffmt w) :rne a)) :ulp 20
                   :guard ((or (fzero-p (ffmt w) a) (= (fsign (ffmt w) a) 1))
                           (fnonfinite w (fdiv (ffmt w) :rne (fconst (ffmt w) 1.0) (fsqrt (ffmt w) :rne a)))))))

(defdxil exp (a)
  "Base-2 exponential 2^a (dx.op.unary, opcode 21)."
  (:float (w) (fop w (a) (fexp2 (ffmt w) a) :inexact t
                   :guard ((finf-p (ffmt w) a) (fnonfinite w (fexp2 (ffmt w) a))))))

(defdxil log (a)
  "Base-2 logarithm log2(a) (dx.op.unary, opcode 23)."
  (:float (w) (fop w (a) (flog2 (ffmt w) a) :inexact t
                   :guard ((or (fzero-p (ffmt w) a) (= (fsign (ffmt w) a) 1) (finf-p (ffmt w) a)
                               (= (feq (ffmt w) a (fconst (ffmt w) 1.0)) 1))
                           (if (= (feq (ffmt w) a (fconst (ffmt w) 1.0)) 1)
                               0
                               (fnonfinite w (flog2 (ffmt w) a)))))))

(defdxil sin (a)
  "Sine sin(a) (dx.op.unary, opcode 13)."
  (:float (w) (fop w (a) (fsin (ffmt w) a) :inexact t
                   :guard ((finf-p (ffmt w) a) (fnonfinite w (fsin (ffmt w) a))))))

(defdxil cos (a)
  "Cosine cos(a) (dx.op.unary, opcode 12)."
  (:float (w) (fop w (a) (fcos (ffmt w) a) :inexact t
                   :guard ((finf-p (ffmt w) a) (fnonfinite w (fcos (ffmt w) a))))))

(defdxil frc (a)
  "Fractional part a - floor(a) (dx.op.unary, opcode 22)."
  (:float (w) (fop w (a) (fsub (ffmt w) :rne a (fround-int (ffmt w) :rdn a)) :inexact t)))

(defdxil round_ne (a)
  "Round to nearest integer, ties to even (dx.op.unary, opcode 26)."
  (:float (w) (fop w (a) (fround-int (ffmt w) :rne a))))

(defdxil round_ni (a)
  "Round toward -infinity / floor (dx.op.unary, opcode 27)."
  (:float (w) (fop w (a) (fround-int (ffmt w) :rdn a))))

(defdxil round_pi (a)
  "Round toward +infinity / ceil (dx.op.unary, opcode 28)."
  (:float (w) (fop w (a) (fround-int (ffmt w) :rup a))))

(defdxil round_z (a)
  "Round toward zero / trunc (dx.op.unary, opcode 29)."
  (:float (w) (fop w (a) (fround-int (ffmt w) :rtz a))))

(defdxil isnan (a)
  "Test for NaN (dx.op.isSpecialFloat, opcode 8)."
  (:float (w) (fop w (a) (b2i (fnan-p (ffmt w) a)) :result :bool)))

(defdxil isinf (a)
  "Test for +-Infinity (dx.op.isSpecialFloat, opcode 9)."
  (:float (w) (fop w (a) (b2i (finf-p (ffmt w) a)) :result :bool)))

(defdxil dot2 (ax ay bx by)
  (:float (w) (fop w (ax ay bx by)
                   (fadd (ffmt w) :rne (fmul (ffmt w) :rne ax bx) (fmul (ffmt w) :rne ay by))
                   :inexact t)))

(defdxil dot3 (ax ay az bx by bz)
  (:float (w) (fop w (ax ay az bx by bz)
                   (fadd (ffmt w) :rne
                         (fadd (ffmt w) :rne (fmul (ffmt w) :rne ax bx) (fmul (ffmt w) :rne ay by))
                         (fmul (ffmt w) :rne az bz))
                   :inexact t)))

(defdxil dot4 (ax ay az aw bx by bz bw)
  (:float (w) (fop w (ax ay az aw bx by bz bw)
                   (fadd (ffmt w) :rne
                         (fadd (ffmt w) :rne
                               (fadd (ffmt w) :rne (fmul (ffmt w) :rne ax bx) (fmul (ffmt w) :rne ay by))
                               (fmul (ffmt w) :rne az bz))
                         (fmul (ffmt w) :rne aw bw))
                   :inexact t)))

;;; ---- LLVM 3.7 float comparisons ([LLVM37BC]): result is i1 (u1)

(defdxil fcmp.oeq (a b) (:float (w) (fop w (a b) (feq (ffmt w) a b) :result :bool)))
(defdxil fcmp.one (a b)
  (:float (w) (fop w (a b) (- 1 (logior (funord (ffmt w) a b) (feq (ffmt w) a b))) :result :bool)))
(defdxil fcmp.olt (a b) (:float (w) (fop w (a b) (flt (ffmt w) a b) :result :bool)))
(defdxil fcmp.ole (a b) (:float (w) (fop w (a b) (fle (ffmt w) a b) :result :bool)))
(defdxil fcmp.ogt (a b) (:float (w) (fop w (a b) (flt (ffmt w) b a) :result :bool)))
(defdxil fcmp.oge (a b) (:float (w) (fop w (a b) (fle (ffmt w) b a) :result :bool)))

(defdxil fcmp.ueq (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (feq (ffmt w) a b)) :result :bool)))
(defdxil fcmp.une (a b) (:float (w) (fop w (a b) (- 1 (feq (ffmt w) a b)) :result :bool)))
(defdxil fcmp.ult (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (flt (ffmt w) a b)) :result :bool)))
(defdxil fcmp.ule (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (fle (ffmt w) a b)) :result :bool)))
(defdxil fcmp.ugt (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (flt (ffmt w) b a)) :result :bool)))
(defdxil fcmp.uge (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (fle (ffmt w) b a)) :result :bool)))

(defdxil fcmp.ord (a b) (:float (w) (fop w (a b) (- 1 (funord (ffmt w) a b)) :result :bool)))
(defdxil fcmp.uno (a b) (:float (w) (fop w (a b) (funord (ffmt w) a b) :result :bool)))

;;; ---- float <-> integer and float <-> float conversions ([LLVM37BC])

(defdxil fptoui (a)
  (:float (w rw)
    (fop w (a)
         (let ((i (fcvt-to-int (ffmt w) :rtz a -1 (ash 1 rw))))
           (if (<= 0 i (ones rw)) i (undefined-behavior)))
         :result :int :rw rw
         :guard ((or (finf-p (ffmt w) a) (fnan-p (ffmt w) a)) (undefined-behavior)))))

(defdxil fptosi (a)
  (:float (w rw)
    (fop w (a)
         (let ((i (fcvt-to-int (ffmt w) :rtz a (- -1 (ash 1 (1- rw))) (ash 1 (1- rw)))))
           (if (<= (- (ash 1 (1- rw))) i (1- (ash 1 (1- rw)))) (wrap rw i) (undefined-behavior)))
         :result :int :rw rw
         :guard ((or (finf-p (ffmt w) a) (fnan-p (ffmt w) a)) (undefined-behavior)))))

(defdxil uitofp (a) (:int (w rw) (int-to-f (ffmt rw) :rne a)))
(defdxil sitofp (a) (:int (w rw) (int-to-f (ffmt rw) :rne (sext w a))))

(defdxil fptrunc (a)
  (:float (w rw) :require (< rw w)
    (fop w (a) (fcvt (ffmt rw) (ffmt w) :rne a) :rw rw)))

(defdxil fpext (a)
  (:float (w rw) :require (> rw w)
    (fop w (a) (fcvt (ffmt rw) (ffmt w) :rne a) :rw rw)))
