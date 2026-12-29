;;;; a64x86faddp.lisp - A64 FADDP (vector) and FMLA/FMUL/FMLS (by element) on x86-64 under :hle.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Checks GUEST-PLANS on x86-64 under :hle (no cumulative FPSR flag writes) for
;;;; FADDP-ADVSIMD-VEC and FMLA/FMUL/FMLS-ADVSIMD-ELT (scalar and vector):
;;;; every instruction must have SAT-proved native plans with zero refusals,
;;;; vector forms must synthesize the cold NaN-guard (:TRAP) fast path, and
;;;; exact semantic outputs must match IEEE-754 across f32/f64, 64-bit (D) and
;;;; 128-bit (Q) forms, lane indices, and NaN/FTZ cases.

(in-package :isel)

(let ((targets '(isa.a64::faddp-advsimd-vec
                 isa.a64::fmul-advsimd-elt
                 isa.a64::fmul-advsimd-elt-fp-simd
                 isa.a64::fmla-advsimd-elt
                 isa.a64::fmla-advsimd-elt-fp-simd
                 isa.a64::fmls-advsimd-elt
                 isa.a64::fmls-advsimd-elt-fp-simd))
      (vec-targets '(isa.a64::faddp-advsimd-vec
                     isa.a64::fmul-advsimd-elt-fp-simd
                     isa.a64::fmla-advsimd-elt-fp-simd
                     isa.a64::fmls-advsimd-elt-fp-simd)))
  (multiple-value-bind (plans refusals) (guest-plans 'isa.a64::a64 (isel-host :x86) :names targets)
    (print-auto-pair "a64 faddp/fmla-elt -> x86-64 (hle)" 'isa.a64::a64 plans refusals)
    (format t "with a plan:~{ ~(~A~)~}~%" (mapcar #'first plans))
    (assert (= (length plans) (length targets)))
    (assert (null refusals))
    ;; Every vector form must have a fast-path (:TRAP) cold NaN-guard variant and an exact variant.
    (dolist (name vec-targets)
      (let* ((vars (cdr (assoc name plans)))
             (traps (count-if (lambda (v) (assoc '(:trap) (third v) :test #'equal)) vars))
             (exacts (count-if-not (lambda (v) (assoc '(:trap) (third v) :test #'equal)) vars)))
        (format t "  ~(~A~): ~D fast-trap, ~D exact~%" name traps exacts)
        (assert (>= traps 1))
        (assert (>= exacts 2))))
    ;; Semantic execution checks across f32/f64, D/Q, lane indices, and FTZ/NaN.
    (let ((cpu (isa.a64::make-a64))
          (fails 0))
      (labels ((run1 (word)
                 (setf (isa.a64::a64-pc cpu) 0 (isa.a64::a64-exc cpu) 0)
                 (core:with-isa (isa.a64::a64) (core:set-mem 32 0 word))
                 (isa.a64::a64-step cpu)
                 (assert (= (isa.a64::a64-exc cpu) 0)))
               (setv (r val) (setf (aref (isa.a64::a64-v cpu) r) val))
               (getv (r) (aref (isa.a64::a64-v cpu) r))
               (pack32 (l0 l1 l2 l3)
                 (logior l0 (ash l1 32) (ash l2 64) (ash l3 96)))
               (pack64 (l0 l1)
                 (logior l0 (ash l1 64)))
               (check (label got expected)
                 (unless (= got expected)
                   (format t "FAIL ~A: got ~32,'0X want ~32,'0X~%" label got expected)
                   (incf fails))))
        ;; f32 constants: 1.0=#x3F800000, 2.0=#x40000000, 3.0=#x40400000, 4.0=#x40800000,
        ;; 5.0=#x40A00000, 6.0=#x40C00000, 7.0=#x40E00000, 8.0=#x41000000,
        ;; 11.0=#x41300000, 15.0=#x41700000, qNaN=#x7FC00001
        ;; f64 constants: 1.0=#x3FF0000000000000, 2.0=#x4000000000000000, 3.0=#x4008000000000000,
        ;; 4.0=#x4010000000000000, 7.0=#x401C000000000000, 10.0=#x4024000000000000
        (setf (isa.a64::a64-fpcr cpu) 0)
        ;; 1. FADDP V0.4S, V1.4S, V2.4S: [1+2, 3+4, 5+6, 7+8] = [3, 7, 11, 15]
        (setv 1 (pack32 #x3F800000 #x40000000 #x40400000 #x40800000))
        (setv 2 (pack32 #x40A00000 #x40C00000 #x40E00000 #x41000000))
        (run1 (core:isa-encode 'isa.a64::a64 'isa.a64::faddp-advsimd-vec :q 1 :sz 0 :rm 2 :rn 1 :rd 0))
        (check "faddp.4s" (getv 0) (pack32 #x40400000 #x40E00000 #x41300000 #x41700000))
        ;; 2. FADDP V0.2S, V1.2S, V2.2S: [1+2, 5+6, 0, 0] = [3, 11, 0, 0] (top 64 bits cleared)
        (run1 (core:isa-encode 'isa.a64::a64 'isa.a64::faddp-advsimd-vec :q 0 :sz 0 :rm 2 :rn 1 :rd 0))
        (check "faddp.2s" (getv 0) (pack32 #x40400000 #x41300000 0 0))
        ;; 3. FADDP V0.2D, V1.2D, V2.2D: [1+2, 3+4] = [3.0, 7.0]
        (setv 1 (pack64 #x3FF0000000000000 #x4000000000000000))
        (setv 2 (pack64 #x4008000000000000 #x4010000000000000))
        (run1 (core:isa-encode 'isa.a64::a64 'isa.a64::faddp-advsimd-vec :q 1 :sz 1 :rm 2 :rn 1 :rd 0))
        (check "faddp.2d" (getv 0) (pack64 #x4008000000000000 #x401C000000000000))
        ;; 4. FADDP V0.4S with qNaN propagation in lane 0
        (setv 1 (pack32 #x7FC00001 #x3F800000 #x40400000 #x40800000))
        (setv 2 (pack32 #x40A00000 #x40C00000 #x40E00000 #x41000000))
        (run1 (core:isa-encode 'isa.a64::a64 'isa.a64::faddp-advsimd-vec :q 1 :sz 0 :rm 2 :rn 1 :rd 0))
        (check "faddp.4s-qnan" (getv 0) (pack32 #x7FC00001 #x40E00000 #x41300000 #x41700000))
        ;; 5. FMLA V0.4S, V1.4S, V20.S[3] (M=1, RM=4 -> V20; H=1, L=1 -> lane 3 = 2.0):
        ;;    Vd=[1,2,3,4], Vn=[1,2,3,4], sc=2.0 -> [3, 6, 9, 12]
        (setv 0 (pack32 #x3F800000 #x40000000 #x40400000 #x40800000))
        (setv 1 (pack32 #x3F800000 #x40000000 #x40400000 #x40800000))
        (setv 20 (pack32 #x3F800000 #x40400000 #x40800000 #x40000000))
        (run1 (core:isa-encode 'isa.a64::a64 'isa.a64::fmla-advsimd-elt-fp-simd
                               :q 1 :sz 0 :l 1 :m 1 :rm 4 :h 1 :rn 1 :rd 0))
        (check "fmla.4s-elt3-v20" (getv 0) (pack32 #x40400000 #x40C00000 #x41100000 #x41400000))
        ;; 6. FMUL V0.2S, V1.2S, V20.S[1] (lane 1 = 3.0): [1*3, 2*3, 0, 0] = [3, 6, 0, 0]
        (run1 (core:isa-encode 'isa.a64::a64 'isa.a64::fmul-advsimd-elt-fp-simd
                               :q 0 :sz 0 :l 1 :m 1 :rm 4 :h 0 :rn 1 :rd 0))
        (check "fmul.2s-elt1-v20" (getv 0) (pack32 #x40400000 #x40C00000 0 0))
        ;; 7. FMLA D0, D1, V20.D[1] (scalar f64, M=1, RM=4, H=1, L=0): 2.0 + 3.0 * 4.0 = 14.0 (#x402C...)
        (setv 0 (pack64 #x4000000000000000 #xFFFFFFFFFFFFFFFF))
        (setv 1 (pack64 #x4008000000000000 0))
        (setv 20 (pack64 #x3FF0000000000000 #x4010000000000000))
        (run1 (core:isa-encode 'isa.a64::a64 'isa.a64::fmla-advsimd-elt
                               :sz 1 :l 0 :m 1 :rm 4 :h 1 :rn 1 :rd 0))
        (check "fmla.d-elt1-v20" (getv 0) (pack64 #x402C000000000000 0))
        ;; 8. FMLS S0, S1, V20.S[2] (scalar f32, M=1, RM=4, H=1, L=0): 10.0 - 2.0 * 3.0 = 4.0 (#x40800000)
        (setv 0 (pack32 #x41200000 #xDEADBEEF 0 0))
        (setv 1 (pack32 #x40000000 0 0 0))
        (setv 20 (pack32 #x3F800000 #x40000000 #x40400000 #x40800000))
        (run1 (core:isa-encode 'isa.a64::a64 'isa.a64::fmls-advsimd-elt
                               :sz 0 :l 0 :m 1 :rm 4 :h 1 :rn 1 :rd 0))
        (check "fmls.s-elt2-v20" (getv 0) (pack32 #x40800000 0 0 0))
        ;; 9. FTZ (FPCR.FZ=1, bit 24): subnormal 1.4e-45 (#x00000001) + 0.0 -> +0.0
        (setf (isa.a64::a64-fpcr cpu) (ash 1 24))
        (setv 1 (pack32 #x00000001 #x00000000 #x3F800000 #x40000000))
        (setv 2 (pack32 #x00000001 #x00000000 #x40400000 #x40800000))
        (run1 (core:isa-encode 'isa.a64::a64 'isa.a64::faddp-advsimd-vec :q 1 :sz 0 :rm 2 :rn 1 :rd 0))
        (check "faddp.4s-ftz" (getv 0) (pack32 #x00000000 #x40400000 #x00000000 #x40E00000))
        (format t "semantic checks: ~D fails~%" fails)
        (assert (zerop fails))))))
