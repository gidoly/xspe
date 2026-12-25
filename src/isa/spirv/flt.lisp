;;;; flt.lisp - semantics of SPIR-V's floating-point arithmetic, comparisons, conversions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What SPIR-V under Vulkan guarantees ([VKSPEC] "Precision and Operation
;;;; of SPIR-V Instructions"), written with the kit's IEEE primitives
;;;; (src/core/float.lisp, docs/float.md) on the components' bits:
;;;;
;;;; * Rounding is to nearest even (:rne); it cannot be set
;;;;   (RoundingModeRTZ is a TODO). OpFAdd, OpFSub, OpFMul, conversions,
;;;;   comparisons and the sign operations are exact: the primitive itself.
;;;; * OpFDiv is within 2.5 ULP (for |divisor| in [2^-126, 2^126] for
;;;;   single precision): (spv-ulp w 25 (fdiv f :rne a b)). x / 0 is
;;;;   exactly IEEE's: the signed infinity, a NaN for 0 / 0.
;;;; * Inherited precisions ("inherited from" a formula: OpFRem, OpFMod,
;;;;   Fma, Sqrt ...) are written (spv-inexact w formula), the formula in
;;;;   primitives.
;;;; * Denormals: any denormal input or result may be flushed to zero (FDAZ,
;;;;   FFTZ), unless the DenormPreserve or DenormFlushToZero execution mode
;;;;   is declared [FLOATCTL]. (FENV :denorm :any / :preserve / :flush)
;;;; * By default an implementation may assume operands and results are not
;;;;   NaN or infinite and may ignore the sign of zero, unless the
;;;;   SignedZeroInfNanPreserve execution mode is declared. An operation on or
;;;;   producing an infinity or NaN is then an undefined value. (FENV :nan
;;;;   :fast / :preserve)
;;;; * A NaN result is a NaN, its payload unspecified: the primitives' default
;;;;   NaN stands for it.
;;;;
;;;; The FOP template (sem.lisp) applies that environment, so a body states
;;;; only the IEEE operation. Under (:denorm :preserve :nan :preserve) OpFAdd
;;;; on f32 instantiates to (fadd :f32 :rne a b).
;;;;
;;;; How isel treats a bounded precision (spv-ulp, spv-inexact): the
;;;; reference evaluates the formula, and a guest operation matches the host
;;;; one only where the pair's policy accepts the bound. The RSX pair does
;;;; (src/isel/rsxspv.lisp: the RSX's own arithmetic is no more exact); an
;;;; exact guest (the SPU, the PowerPC) never matches an inexact host result.
;;;;
;;;; f16 (Float16) components are a TODO (the primitives have :f16).

(in-package :isa.spirv)

;;; ---- arithmetic

(defspv OpFAdd (a b) "Correctly rounded." (:float (w) (fop w (a b) (fadd (ffmt w) :rne a b))))
(defspv OpFSub (a b) "Correctly rounded." (:float (w) (fop w (a b) (fsub (ffmt w) :rne a b))))
(defspv OpFMul (a b) "Correctly rounded." (:float (w) (fop w (a b) (fmul (ffmt w) :rne a b))))
(defspv OpFmaKHR (a b c)
  "a * b + c with one rounding: correctly rounded ([SPVFMA]; capability
   FMAKHR, gated per width on shaderFmaFloat32 and shaderFmaFloat64)."
  (:float (w) (fop w (a b c) (ffma (ffmt w) :rne a b c))))

(defspv OpFDiv (a b)
  "Within 2.5 ULP. A non-zero over a zero is the signed infinity, exactly."
  (:float (w) (fop w (a b) (fdiv (ffmt w) :rne a b) :ulp 25
                   :guard ((fzero-p (ffmt w) b) (fnonfinite w (fdiv (ffmt w) :rne a b))))))

(defspv OpFRem (a b)
  "a - b * trunc(a / b), Vulkan's definition (precision inherited from
   those operations): the sign of a non-0 result comes from Operand 1. The
   result is undefined if Operand 2 is 0."
  (:float (w)
    (fop w (a b)
         (fsub (ffmt w) :rne a (fmul (ffmt w) :rne b (fround-int (ffmt w) :rtz (fdiv (ffmt w) :rne a b))))
         :inexact t :guard ((fzero-p (ffmt w) b) (undefined w)))))

(defspv OpFMod (a b)
  "a - b * floor(a / b): the sign of a non-0 result comes from Operand 2.
   Precision inherited. The result is undefined if Operand 2 is 0."
  (:float (w)
    (fop w (a b)
         (fsub (ffmt w) :rne a (fmul (ffmt w) :rne b (fround-int (ffmt w) :rdn (fdiv (ffmt w) :rne a b))))
         :inexact t :guard ((fzero-p (ffmt w) b) (undefined w)))))

(defspv OpFNegate (a)
  "Inverts the sign bit (still a float operation: denormals, NaNs)."
  (:float (w) (fop w (a) (fneg (ffmt w) a))))

;;; ---- comparisons: the quiet comparisons, 1 or 0. An ordered one is false,
;;; an unordered one true, when an operand is a NaN (meaningful only under
;;; :nan :preserve). -0 = +0.

(defspv OpFOrdEqual (a b) (:float (w) (fop w (a b) (feq (ffmt w) a b) :result :bool)))
(defspv OpFUnordEqual (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (feq (ffmt w) a b)) :result :bool)))
(defspv OpFOrdNotEqual (a b)
  (:float (w) (fop w (a b) (- 1 (logior (funord (ffmt w) a b) (feq (ffmt w) a b))) :result :bool)))
(defspv OpFUnordNotEqual (a b) (:float (w) (fop w (a b) (- 1 (feq (ffmt w) a b)) :result :bool)))
(defspv OpFOrdLessThan (a b) (:float (w) (fop w (a b) (flt (ffmt w) a b) :result :bool)))
(defspv OpFUnordLessThan (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (flt (ffmt w) a b)) :result :bool)))
(defspv OpFOrdGreaterThan (a b) (:float (w) (fop w (a b) (flt (ffmt w) b a) :result :bool)))
(defspv OpFUnordGreaterThan (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (flt (ffmt w) b a)) :result :bool)))
(defspv OpFOrdLessThanEqual (a b) (:float (w) (fop w (a b) (fle (ffmt w) a b) :result :bool)))
(defspv OpFUnordLessThanEqual (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (fle (ffmt w) a b)) :result :bool)))
(defspv OpFOrdGreaterThanEqual (a b) (:float (w) (fop w (a b) (fle (ffmt w) b a) :result :bool)))
(defspv OpFUnordGreaterThanEqual (a b)
  (:float (w) (fop w (a b) (logior (funord (ffmt w) a b) (fle (ffmt w) b a)) :result :bool)))

(defspv OpIsNan (x)
  "Under :nan :fast an implementation may assume there are no NaNs."
  (:float (w) (fop w (x) (b2i (fnan-p (ffmt w) x)) :result :bool)))

(defspv OpIsInf (x)
  (:float (w) (fop w (x) (b2i (finf-p (ffmt w) x)) :result :bool)))

;;; ---- conversions (correctly rounded, to nearest even)

(defspv OpConvertFToU (float-value)
  "Rounds toward 0. Behavior is undefined if the result type is not wide
   enough to hold the converted value (and for an infinity or NaN): the
   conversion saturated one past each end tells it."
  (:float (w rw)
    (fop w (float-value)
         (let ((i (fcvt-to-int (ffmt w) :rtz float-value -1 (ash 1 rw))))
           (if (<= 0 i (ones rw)) i (undefined-behavior)))
         :result :int :rw rw
         :guard ((or (finf-p (ffmt w) float-value) (fnan-p (ffmt w) float-value)) (undefined-behavior)))))

(defspv OpConvertFToS (float-value)
  "Rounds toward 0. Behavior is undefined if the result type is not wide
   enough to hold the converted value (and for an infinity or NaN)."
  (:float (w rw)
    (fop w (float-value)
         (let ((i (fcvt-to-int (ffmt w) :rtz float-value (- -1 (ash 1 (1- rw))) (ash 1 (1- rw)))))
           (if (<= (- (ash 1 (1- rw))) i (1- (ash 1 (1- rw)))) (wrap rw i) (undefined-behavior)))
         :result :int :rw rw
         :guard ((or (finf-p (ffmt w) float-value) (fnan-p (ffmt w) float-value)) (undefined-behavior)))))

(defspv OpConvertSToF (signed-value)
  "Correctly rounded (to nearest even)."
  (:int (w rw) (int-to-f (ffmt rw) :rne (sext w signed-value))))

(defspv OpConvertUToF (unsigned-value)
  "Correctly rounded (to nearest even)."
  (:int (w rw) (int-to-f (ffmt rw) :rne unsigned-value)))

(defspv OpFConvert (float-value)
  "To another float width: exact when widening, correctly rounded when
   narrowing."
  (:float (w rw) :require (/= w rw)
    (fop w (float-value) (fcvt (ffmt rw) (ffmt w) :rne float-value) :rw rw)))
