;;;; vfp.lisp - A64 Advanced SIMD floating point: arithmetic, compares, pairwise, across lanes, by element, estimates, conversions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As vint.lisp, on fp.lisp's rules under FPCR (A64's Advanced SIMD
;;;; uses FPCR as its scalar FP does: no standard FPSCR value). sz 0 is
;;;; single precision, 1 double; a vector of doubles needs Q 1. Under
;;;; :fp16, separate half-precision encodings provide 16-bit scalar and
;;;; vector forms. Each element is computed in order, its flags raised
;;;; as it is. FMAXV, FMINV, FMAXNMV and FMINNMV reduce as the Sail's
;;;; Reduce does: op(op(e0, e1), op(e2, e3)).

(in-package :isa.a64)

;; the forms on Vn, Vm and Vd: X, Y, Z their elements, C FPCR
(defmacro fv3 (expr) `(fsized (let ((c (reg fpcr))) (a64-vmap esize ((x rn) (y rm) (z rd)) ,expr))))
(defmacro fs3 (expr) `(fsized-s (let ((c (reg fpcr))) (smap esize ((x rn) (y rm) (z rd)) ,expr))))
(defmacro fv2 (expr) `(fsized (let ((c (reg fpcr))) (a64-vmap esize ((x rn)) ,expr))))
(defmacro fs2 (expr) `(fsized-s (let ((c (reg fpcr))) (smap esize ((x rn)) ,expr))))
(defmacro deffv (sname vname expr &key (two nil))
  (let ((s (if two 'fs2 'fs3)) (v (if two 'fv2 'fv3)))
    `(progn ,@(when sname `((defa64 ,sname (:doc ,(format nil "~(~A~) (scalar)" sname)) (,s ,expr))))
            (defa64 ,vname (:doc ,(format nil "~(~A~) (vector)" vname)) (,v ,expr)))))

;;; ---- three same ---------------------------------------------------------------------------------
;; _uniform_add_fp, _sub_fp_simd, _mul_fp_product, _div, _max_min_fp_1985,
;; _max_min_fp_2008
(deffv nil fadd-advsimd (fp fp-add fmt c x y))
(deffv nil fsub-advsimd (fp fp-sub fmt c x y))
(deffv nil fmul-advsimd-vec (fp fp-mul fmt c x y))
(deffv nil fdiv-advsimd (fp fp-div fmt c x y))
(deffv nil fmax-advsimd (fp fp-maxmin fmt c x y 1))
(deffv nil fmin-advsimd (fp fp-maxmin fmt c x y 0))
(deffv nil fmaxnm-advsimd (fp fp-maxminnum fmt c x y 1))
(deffv nil fminnm-advsimd (fp fp-maxminnum fmt c x y 0))
;; _mul_fp_fused: FMLA: FPMulAdd(Vd, Vn, Vm); FMLS: Vn negated
(deffv nil fmla-advsimd-vec (fp fp-muladd fmt c z x y))
(deffv nil fmls-advsimd-vec (fp fp-muladd fmt c z (fneg fmt x) y))
;; _mul_fp_extended: FMULX; _sub_fp: FABD, FPAbs of the difference
(deffv fmulx-advsimd-vec fmulx-advsimd-vec-extended-simd (fp fp-mulx fmt c x y))
(deffv fabd-advsimd fabd-advsimd-fp-simd (fabs fmt (fp fp-sub fmt c x y)))
;; _recps, _rsqrts: FRECPS, FRSQRTS
(deffv frecps-advsimd frecps-advsimd-recps-simd (fp fp-recip-step fmt c x y))
(deffv frsqrts-advsimd frsqrts-advsimd-rsqrts-simd (fp fp-rsqrt-step fmt c x y))
;; _cmp_fp: FCMEQ (quiet), FCMGE, FCMGT; FACGE, FACGT on the absolute values
(deffv fcmeq-advsimd-reg fcmeq-advsimd-reg-fp-simd (mask-if esize (= (fp fp-cmp fmt c x y 0) 1)))
(deffv fcmge-advsimd-reg fcmge-advsimd-reg-fp-simd (mask-if esize (= (fp fp-cmp fmt c x y 1) 1)))
(deffv fcmgt-advsimd-reg fcmgt-advsimd-reg-fp-simd (mask-if esize (= (fp fp-cmp fmt c x y 2) 1)))
(deffv facge-advsimd facge-advsimd-fp-simd (mask-if esize (= (fp fp-cmp fmt c (fabs fmt x) (fabs fmt y) 1) 1)))
(deffv facgt-advsimd facgt-advsimd-fp-simd (mask-if esize (= (fp fp-cmp fmt c (fabs fmt x) (fabs fmt y) 2) 1)))

;;; ---- compares against zero ---------------------------------------------------------------------
;; _cmp_float_bulk, _lessthan: FCMLE is FCMGE(0, x), FCMLT FCMGT(0, x)
(deffv fcmeq-advsimd-zero fcmeq-advsimd-zero-bulk-simd (mask-if esize (= (fp fp-cmp fmt c x 0 0) 1)) :two t)
(deffv fcmge-advsimd-zero fcmge-advsimd-zero-bulk-simd (mask-if esize (= (fp fp-cmp fmt c x 0 1) 1)) :two t)
(deffv fcmgt-advsimd-zero fcmgt-advsimd-zero-bulk-simd (mask-if esize (= (fp fp-cmp fmt c x 0 2) 1)) :two t)
(deffv fcmle-advsimd fcmle-advsimd-bulk-simd (mask-if esize (= (fp fp-cmp fmt c 0 x 1) 1)) :two t)
(deffv fcmlt-advsimd fcmlt-advsimd-lessthan-simd (mask-if esize (= (fp fp-cmp fmt c 0 x 2) 1)) :two t)

;;; ---- one source ---------------------------------------------------------------------------------
;; _diff_neg_float, _special_sqrt, _float_round
(deffv nil fabs-advsimd (fabs fmt x) :two t)
(deffv nil fneg-advsimd (fneg fmt x) :two t)
(deffv nil fsqrt-advsimd (fp fp-sqrt fmt c x) :two t)
(deffv nil frintn-advsimd (fp fp-round-int fmt c x 0 0) :two t)
(deffv nil frinta-advsimd (fp fp-round-int fmt c x 1 0) :two t)
(deffv nil frintp-advsimd (fp fp-round-int fmt c x 3 0) :two t)
(deffv nil frintm-advsimd (fp fp-round-int fmt c x 4 0) :two t)
(deffv nil frintz-advsimd (fp fp-round-int fmt c x 2 0) :two t)
(deffv nil frintx-advsimd (fp fp-round-int fmt c x (fp-rm c) 1) :two t)
(deffv nil frinti-advsimd (fp fp-round-int fmt c x (fp-rm c) 0) :two t)
;; _special_recip_float, _sqrt_est_float, _frecpx
(deffv frecpe-advsimd frecpe-advsimd-float-simd (fp fp-recip-est fmt c x) :two t)
(deffv frsqrte-advsimd frsqrte-advsimd-float-simd (fp fp-rsqrt-est fmt c x) :two t)
(defa64 frecpx-advsimd (:doc "frecpx") (fs2 (fp fp-recpx fmt c x)))

;; _float_conv_float_bulk, _tieaway: FCVT{N,M,P,Z,A}{S,U} (vector and
;; scalar): FPToFixed with no fraction bits to esize-bit integers
(defmacro deffcvt (sname vname rm u)
  `(deffv ,sname ,vname (fp fp-to-fixed fmt c x 0 ,u ,rm esize) :two t))
(deffcvt fcvtns-advsimd fcvtns-advsimd-bulk-simd 0 0)
(deffcvt fcvtnu-advsimd fcvtnu-advsimd-bulk-simd 0 1)
(deffcvt fcvtms-advsimd fcvtms-advsimd-bulk-simd 4 0)
(deffcvt fcvtmu-advsimd fcvtmu-advsimd-bulk-simd 4 1)
(deffcvt fcvtps-advsimd fcvtps-advsimd-bulk-simd 3 0)
(deffcvt fcvtpu-advsimd fcvtpu-advsimd-bulk-simd 3 1)
(deffcvt fcvtzs-advsimd-int fcvtzs-advsimd-int-bulk-simd 2 0)
(deffcvt fcvtzu-advsimd-int fcvtzu-advsimd-int-bulk-simd 2 1)
(deffcvt fcvtas-advsimd fcvtas-advsimd-tieaway-simd 1 0)
(deffcvt fcvtau-advsimd fcvtau-advsimd-tieaway-simd 1 1)
;; _float_conv_int: SCVTF, UCVTF (vector and scalar, integer)
(deffv scvtf-advsimd-int scvtf-advsimd-int-int-simd (fp fp-from-sfixed fmt c (sext esize x) 0 (fp-rm c)) :two t)
(deffv ucvtf-advsimd-int ucvtf-advsimd-int-int-simd (fp fp-from-ufixed fmt c x 0 (fp-rm c)) :two t)

;; _shift_conv_float, _shift_conv_int: FCVTZS, FCVTZU, SCVTF, UCVTF (fixed
;; point): immh 001x half (under :fp16), 01xx single, 1xxx double (0001
;; undefined), fbits 2 esize - immh:immb
(defmacro fix-body (vector expr)
  (flet ((at (fmt) (let ((es (ecase fmt (:f16 16) (:f32 32) (:f64 64))))
                     `(,(if vector 'a64-vmap 'smap) ,es ((x rn)) ,(sublis (list (cons 'fmt fmt) (cons 'esize es)) expr)))))
    `(by-immh ,(if vector :vector :scalar) ,(if (a64-has :fp16) '(16 32 64) '(32 64))
       (let ((c (reg fpcr)) (fbits (rshift esize)))
         (case esize
           ,@(when (a64-has :fp16) `((16 ,(at :f16))))
           (32 ,(at :f32))
           (t ,(at :f64)))))))
(defmacro deffix (sname vname expr)
  `(progn (defa64 ,sname (:doc ,(format nil "~(~A~) (scalar, fixed-point)" sname)) (fix-body nil ,expr))
          (defa64 ,vname (:doc ,(format nil "~(~A~) (vector, fixed-point)" sname)) (fix-body t ,expr))))
(deffix fcvtzs-advsimd-fix fcvtzs-advsimd-fix-float-simd (fp fp-to-fixed fmt c x fbits 0 2 esize))
(deffix fcvtzu-advsimd-fix fcvtzu-advsimd-fix-float-simd (fp fp-to-fixed fmt c x fbits 1 2 esize))
(deffix scvtf-advsimd-fix scvtf-advsimd-fix-int-simd (fp fp-from-sfixed fmt c (sext esize x) fbits (fp-rm c)))
(deffix ucvtf-advsimd-fix ucvtf-advsimd-fix-int-simd (fp fp-from-ufixed fmt c x fbits (fp-rm c)))

;; _float_widen: FCVTL, FCVTL2: the half Q of Vn widened (sz 0: halves to
;; singles, 1: singles to doubles)
(defa64 fcvtl-advsimd (:doc "fcvtl")
  (let ((c (reg fpcr)))
    (if (= sz 0)
        (set-reg vreg rd (velems 32 4 ((x rn 16 (part 16))) (fp-h2s cpu c x)))
        (set-reg vreg rd (velems 64 2 ((x rn 32 (part 32))) (fp-s2d cpu c x))))))
;; _float_narrow: FCVTN, FCVTN2: Vn narrowed into the half Q of Vd (sz 0:
;; singles to halves, 1: doubles to singles), in FPCR's mode
(defa64 fcvtn-advsimd (:doc "fcvtn")
  (let ((c (reg fpcr)))
    (if (= sz 0)
        (set-narrow (velems 16 4 ((x rn 32 0)) (fp-s2h cpu c x (fp-rm c))))
        (set-narrow (velems 32 2 ((x rn 64 0)) (fp-d2s cpu c x (fp-rm c) 0))))))
;; _float_xtn: FCVTXN, FCVTXN2: doubles to singles rounded to odd; sz 0 undefined
(defa64 fcvtxn-advsimd (:doc "fcvtxn (scalar)")
  (if (= sz 0) (raise :illegal) (let ((c (reg fpcr))) (set-v rd 32 (fp-d2s cpu c (el 64 (vreg rn) 0) 2 1)))))
(defa64 fcvtxn-advsimd-xtn-simd (:doc "fcvtxn (vector)")
  (if (= sz 0) (raise :illegal)
      (let ((c (reg fpcr))) (set-narrow (velems 32 2 ((x rn 64 0)) (fp-d2s cpu c x 2 1))))))

;;; ---- pairwise -----------------------------------------------------------------------------------
;; _uniform_add_fp (FADDP), _max_min_fp_1985 and _2008 (FMAXP, FMINP,
;; FMAXNMP, FMINNMP): of the pairs of Vm:Vn
(defmacro fpair (expr) `(fsized (let ((c (reg fpcr))) (vpair esize (x y) ,expr))))
(defa64 faddp-advsimd-vec (:doc "faddp (vector)") (fpair (fp fp-add fmt c x y)))
(defa64 fmaxp-advsimd-vec (:doc "fmaxp (vector)") (fpair (fp fp-maxmin fmt c x y 1)))
(defa64 fminp-advsimd-vec (:doc "fminp (vector)") (fpair (fp fp-maxmin fmt c x y 0)))
(defa64 fmaxnmp-advsimd-vec (:doc "fmaxnmp (vector)") (fpair (fp fp-maxminnum fmt c x y 1)))
(defa64 fminnmp-advsimd-vec (:doc "fminnmp (vector)") (fpair (fp fp-maxminnum fmt c x y 0)))
;; _reduce_fp_add_sisd, _fp_max_sisd, _fp_maxnm_sisd: the scalar pairwise
;; forms, of Vn's elements 0 and 1
(defmacro fpair-s (expr)
  `(fsized-s (let* ((c (reg fpcr)) (a (vreg rn)) (x (el esize a 0)) (y (el esize a 1))) (set-v rd esize ,expr))))
(defa64 faddp-advsimd-pair (:doc "faddp (scalar)") (fpair-s (fp fp-add fmt c x y)))
(defa64 fmaxp-advsimd-pair (:doc "fmaxp (scalar)") (fpair-s (fp fp-maxmin fmt c x y 1)))
(defa64 fminp-advsimd-pair (:doc "fminp (scalar)") (fpair-s (fp fp-maxmin fmt c x y 0)))
(defa64 fmaxnmp-advsimd-pair (:doc "fmaxnmp (scalar)") (fpair-s (fp fp-maxminnum fmt c x y 1)))
(defa64 fminnmp-advsimd-pair (:doc "fminnmp (scalar)") (fpair-s (fp fp-maxminnum fmt c x y 0)))

;; _reduce_fp_max_simd, _fp_maxnm_simd: four singles (sz 0, Q 1 only)
(defmacro freduce (op max)
  `(if (or (= sz 1) (= q 0))
       (raise :illegal)
       (let* ((c (reg fpcr)) (a (vreg rn))
              (lo (fp ,op :f32 c (el 32 a 0) (el 32 a 1) ,max))
              (hi (fp ,op :f32 c (el 32 a 2) (el 32 a 3) ,max)))
         (set-v rd 32 (fp ,op :f32 c lo hi ,max)))))
(defa64 fmaxv-advsimd (:doc "fmaxv") (freduce fp-maxmin 1))
(defa64 fminv-advsimd (:doc "fminv") (freduce fp-maxmin 0))
(defa64 fmaxnmv-advsimd (:doc "fmaxnmv") (freduce fp-maxminnum 1))
(defa64 fminnmv-advsimd (:doc "fminnmv") (freduce fp-maxminnum 0))

;;; ---- by element ----------------------------------------------------------------------------------
;; _element_mul_fp, _mul_acc_fp: FMUL, FMULX, FMLA, FMLS (by element):
;; element H:L of M:Vm (singles) or H (doubles: L 1 undefined)
(defmacro with-felt (vector expr)
  `(fsized-s
     (if (or (and (= esize 64) (= l 1)) ,(if vector '(and (= esize 64) (= q 0)) nil))
         (raise :illegal)
         (let* ((c (reg fpcr))
                (sc (el esize (vreg (logior (ash m 4) rm)) (if (= esize 32) (logior (ash h 1) l) h))))
           ,(if vector
                `(a64-vmap esize ((x rn) (z rd)) ,expr)
                `(smap esize ((x rn) (z rd)) ,expr))))))
(defmacro deffelt (sname vname expr)
  `(progn (defa64 ,sname (:doc ,(format nil "~(~A~) (scalar, by element)" sname)) (with-felt nil ,expr))
          (defa64 ,vname (:doc ,(format nil "~(~A~) (vector, by element)" sname)) (with-felt t ,expr))))
(deffelt fmul-advsimd-elt fmul-advsimd-elt-fp-simd (fp fp-mul fmt c x sc))
(deffelt fmulx-advsimd-elt fmulx-advsimd-elt-fp-simd (fp fp-mulx fmt c x sc))
(deffelt fmla-advsimd-elt fmla-advsimd-elt-fp-simd (fp fp-muladd fmt c z x sc))
(deffelt fmls-advsimd-elt fmls-advsimd-elt-fp-simd (fp fp-muladd fmt c z (fneg fmt x) sc))

;;; ---- FEAT_FP16: Advanced SIMD half precision ---------------------------------------------------
(when-a64-has (:fp16)
(defmacro fv3-16 (expr) `(let ((c (reg fpcr))) (declare (ignorable c)) (a64-vmap 16 ((x rn) (y rm) (z rd)) ,expr)))
(defmacro fs3-16 (expr) `(let ((c (reg fpcr))) (declare (ignorable c)) (smap 16 ((x rn) (y rm) (z rd)) ,expr)))
(defmacro fv2-16 (expr) `(let ((c (reg fpcr))) (declare (ignorable c)) (a64-vmap 16 ((x rn)) ,expr)))
(defmacro fs2-16 (expr) `(let ((c (reg fpcr))) (declare (ignorable c)) (smap 16 ((x rn)) ,expr)))
(defmacro deffv16 (sname vname expr &key (two nil))
  (let ((s (if two 'fs2-16 'fs3-16)) (v (if two 'fv2-16 'fv3-16)))
    `(progn ,@(when sname `((defa64 ,sname (:doc ,(format nil "~(~A~) (scalar, fp16)" sname)) (,s ,expr))))
            (defa64 ,vname (:doc ,(format nil "~(~A~) (vector, fp16)" vname)) (,v ,expr)))))

;; three same
(deffv16 nil fadd-advsimd-fp16 (fp fp-add :f16 c x y))
(deffv16 nil fsub-advsimd-fp16 (fp fp-sub :f16 c x y))
(deffv16 nil fmul-advsimd-vec-fp16 (fp fp-mul :f16 c x y))
(deffv16 nil fdiv-advsimd-fp16 (fp fp-div :f16 c x y))
(deffv16 nil fmax-advsimd-fp16 (fp fp-maxmin :f16 c x y 1))
(deffv16 nil fmin-advsimd-fp16 (fp fp-maxmin :f16 c x y 0))
(deffv16 nil fmaxnm-advsimd-fp16 (fp fp-maxminnum :f16 c x y 1))
(deffv16 nil fminnm-advsimd-fp16 (fp fp-maxminnum :f16 c x y 0))
(deffv16 nil fmla-advsimd-vec-fp16 (fp fp-muladd :f16 c z x y))
(deffv16 nil fmls-advsimd-vec-fp16 (fp fp-muladd :f16 c z (fneg :f16 x) y))
(deffv16 fmulx-advsimd-vec-fp16 fmulx-advsimd-vec-fp16-extended-simd (fp fp-mulx :f16 c x y))
(deffv16 fabd-advsimd-fp16 fabd-advsimd-fp16-simd (fabs :f16 (fp fp-sub :f16 c x y)))
(deffv16 frecps-advsimd-fp16 frecps-advsimd-fp16-simd (fp fp-recip-step :f16 c x y))
(deffv16 frsqrts-advsimd-fp16 frsqrts-advsimd-fp16-simd (fp fp-rsqrt-step :f16 c x y))
(deffv16 fcmeq-advsimd-reg-fp16 fcmeq-advsimd-reg-fp16-simd (mask-if 16 (= (fp fp-cmp :f16 c x y 0) 1)))
(deffv16 fcmge-advsimd-reg-fp16 fcmge-advsimd-reg-fp16-simd (mask-if 16 (= (fp fp-cmp :f16 c x y 1) 1)))
(deffv16 fcmgt-advsimd-reg-fp16 fcmgt-advsimd-reg-fp16-simd (mask-if 16 (= (fp fp-cmp :f16 c x y 2) 1)))
(deffv16 facge-advsimd-fp16 facge-advsimd-fp16-simd (mask-if 16 (= (fp fp-cmp :f16 c (fabs :f16 x) (fabs :f16 y) 1) 1)))
(deffv16 facgt-advsimd-fp16 facgt-advsimd-fp16-simd (mask-if 16 (= (fp fp-cmp :f16 c (fabs :f16 x) (fabs :f16 y) 2) 1)))

;; compares against zero
(deffv16 fcmeq-advsimd-zero-fp16 fcmeq-advsimd-zero-fp16-bulk-simd (mask-if 16 (= (fp fp-cmp :f16 c x 0 0) 1)) :two t)
(deffv16 fcmge-advsimd-zero-fp16 fcmge-advsimd-zero-fp16-bulk-simd (mask-if 16 (= (fp fp-cmp :f16 c x 0 1) 1)) :two t)
(deffv16 fcmgt-advsimd-zero-fp16 fcmgt-advsimd-zero-fp16-bulk-simd (mask-if 16 (= (fp fp-cmp :f16 c x 0 2) 1)) :two t)
(deffv16 fcmle-advsimd-fp16 fcmle-advsimd-fp16-bulk-simd (mask-if 16 (= (fp fp-cmp :f16 c 0 x 1) 1)) :two t)
(deffv16 fcmlt-advsimd-fp16 fcmlt-advsimd-fp16-lessthan-simd (mask-if 16 (= (fp fp-cmp :f16 c 0 x 2) 1)) :two t)

;; one source
(deffv16 nil fabs-advsimd-fp16 (fabs :f16 x) :two t)
(deffv16 nil fneg-advsimd-fp16 (fneg :f16 x) :two t)
(deffv16 nil fsqrt-advsimd-fp16 (fp fp-sqrt :f16 c x) :two t)
(deffv16 nil frintn-advsimd-fp16 (fp fp-round-int :f16 c x 0 0) :two t)
(deffv16 nil frinta-advsimd-fp16 (fp fp-round-int :f16 c x 1 0) :two t)
(deffv16 nil frintp-advsimd-fp16 (fp fp-round-int :f16 c x 3 0) :two t)
(deffv16 nil frintm-advsimd-fp16 (fp fp-round-int :f16 c x 4 0) :two t)
(deffv16 nil frintz-advsimd-fp16 (fp fp-round-int :f16 c x 2 0) :two t)
(deffv16 nil frintx-advsimd-fp16 (fp fp-round-int :f16 c x (fp-rm c) 1) :two t)
(deffv16 nil frinti-advsimd-fp16 (fp fp-round-int :f16 c x (fp-rm c) 0) :two t)
(deffv16 frecpe-advsimd-fp16 frecpe-advsimd-fp16-simd (fp fp-recip-est :f16 c x) :two t)
(deffv16 frsqrte-advsimd-fp16 frsqrte-advsimd-fp16-simd (fp fp-rsqrt-est :f16 c x) :two t)
(defa64 frecpx-advsimd-fp16 (:doc "frecpx (fp16)") (fs2-16 (fp fp-recpx :f16 c x)))

;; integer conversions
(defmacro deffcvt16 (sname vname rm u)
  `(deffv16 ,sname ,vname (fp fp-to-fixed :f16 c x 0 ,u ,rm 16) :two t))
(deffcvt16 fcvtns-advsimd-fp16 fcvtns-advsimd-fp16-bulk-simd 0 0)
(deffcvt16 fcvtnu-advsimd-fp16 fcvtnu-advsimd-fp16-bulk-simd 0 1)
(deffcvt16 fcvtms-advsimd-fp16 fcvtms-advsimd-fp16-bulk-simd 4 0)
(deffcvt16 fcvtmu-advsimd-fp16 fcvtmu-advsimd-fp16-bulk-simd 4 1)
(deffcvt16 fcvtps-advsimd-fp16 fcvtps-advsimd-fp16-bulk-simd 3 0)
(deffcvt16 fcvtpu-advsimd-fp16 fcvtpu-advsimd-fp16-bulk-simd 3 1)
(deffcvt16 fcvtzs-advsimd-int-fp16 fcvtzs-advsimd-int-fp16-bulk-simd 2 0)
(deffcvt16 fcvtzu-advsimd-int-fp16 fcvtzu-advsimd-int-fp16-bulk-simd 2 1)
(deffcvt16 fcvtas-advsimd-fp16 fcvtas-advsimd-fp16-tieaway-simd 1 0)
(deffcvt16 fcvtau-advsimd-fp16 fcvtau-advsimd-fp16-tieaway-simd 1 1)
(deffv16 scvtf-advsimd-int-fp16 scvtf-advsimd-int-fp16-int-simd (fp fp-from-sfixed :f16 c (sext 16 x) 0 (fp-rm c)) :two t)
(deffv16 ucvtf-advsimd-int-fp16 ucvtf-advsimd-int-fp16-int-simd (fp fp-from-ufixed :f16 c x 0 (fp-rm c)) :two t)

;; pairwise (vector and scalar; scalar sz 1 is undefined)
(defmacro fpair-16 (expr) `(let ((c (reg fpcr))) (vpair 16 (x y) ,expr)))
(defa64 faddp-advsimd-vec-fp16 (:doc "faddp (vector, fp16)") (fpair-16 (fp fp-add :f16 c x y)))
(defa64 fmaxp-advsimd-vec-fp16 (:doc "fmaxp (vector, fp16)") (fpair-16 (fp fp-maxmin :f16 c x y 1)))
(defa64 fminp-advsimd-vec-fp16 (:doc "fminp (vector, fp16)") (fpair-16 (fp fp-maxmin :f16 c x y 0)))
(defa64 fmaxnmp-advsimd-vec-fp16 (:doc "fmaxnmp (vector, fp16)") (fpair-16 (fp fp-maxminnum :f16 c x y 1)))
(defa64 fminnmp-advsimd-vec-fp16 (:doc "fminnmp (vector, fp16)") (fpair-16 (fp fp-maxminnum :f16 c x y 0)))
(defmacro fpair-s16 (expr)
  `(if (= sz 1)
       (raise :illegal)
       (let* ((c (reg fpcr)) (a (vreg rn)) (x (el 16 a 0)) (y (el 16 a 1)))
         (set-v rd 16 ,expr))))
(defa64 faddp-advsimd-pair-fp16 (:doc "faddp (scalar, fp16)") (fpair-s16 (fp fp-add :f16 c x y)))
(defa64 fmaxp-advsimd-pair-fp16 (:doc "fmaxp (scalar, fp16)") (fpair-s16 (fp fp-maxmin :f16 c x y 1)))
(defa64 fminp-advsimd-pair-fp16 (:doc "fminp (scalar, fp16)") (fpair-s16 (fp fp-maxmin :f16 c x y 0)))
(defa64 fmaxnmp-advsimd-pair-fp16 (:doc "fmaxnmp (scalar, fp16)") (fpair-s16 (fp fp-maxminnum :f16 c x y 1)))
(defa64 fminnmp-advsimd-pair-fp16 (:doc "fminnmp (scalar, fp16)") (fpair-s16 (fp fp-maxminnum :f16 c x y 0)))

;; across lanes (4H for Q 0, 8H binary tree for Q 1)
(defmacro freduce-16 (op max)
  `(let* ((c (reg fpcr)) (a (vreg rn))
          (lo (fp ,op :f16 c
                  (fp ,op :f16 c (el 16 a 0) (el 16 a 1) ,max)
                  (fp ,op :f16 c (el 16 a 2) (el 16 a 3) ,max)
                  ,max)))
     (if (= q 0)
         (set-v rd 16 lo)
         (let ((hi (fp ,op :f16 c
                       (fp ,op :f16 c (el 16 a 4) (el 16 a 5) ,max)
                       (fp ,op :f16 c (el 16 a 6) (el 16 a 7) ,max)
                       ,max)))
           (set-v rd 16 (fp ,op :f16 c lo hi ,max))))))
(defa64 fmaxv-advsimd-fp16 (:doc "fmaxv (fp16)") (freduce-16 fp-maxmin 1))
(defa64 fminv-advsimd-fp16 (:doc "fminv (fp16)") (freduce-16 fp-maxmin 0))
(defa64 fmaxnmv-advsimd-fp16 (:doc "fmaxnmv (fp16)") (freduce-16 fp-maxminnum 1))
(defa64 fminnmv-advsimd-fp16 (:doc "fminnmv (fp16)") (freduce-16 fp-maxminnum 0))

;; by element: Rm in V0..V15 (rm:4), index H:L:M (0..7)
(defmacro with-felt16 (vector expr)
  `(let* ((c (reg fpcr))
          (sc (el 16 (vreg rm) (logior (ash h 2) (ash l 1) m))))
     ,(if vector
          `(a64-vmap 16 ((x rn) (z rd)) ,expr)
          `(smap 16 ((x rn) (z rd)) ,expr))))
(defmacro deffelt16 (sname vname expr)
  `(progn (defa64 ,sname (:doc ,(format nil "~(~A~) (scalar, by element, fp16)" sname)) (with-felt16 nil ,expr))
          (defa64 ,vname (:doc ,(format nil "~(~A~) (vector, by element, fp16)" vname)) (with-felt16 t ,expr))))
(deffelt16 fmul-advsimd-elt-fp16 fmul-advsimd-elt-fp16-simd (fp fp-mul :f16 c x sc))
(deffelt16 fmulx-advsimd-elt-fp16 fmulx-advsimd-elt-fp16-simd (fp fp-mulx :f16 c x sc))
(deffelt16 fmla-advsimd-elt-fp16 fmla-advsimd-elt-fp16-simd (fp fp-muladd :f16 c z x sc))
(deffelt16 fmls-advsimd-elt-fp16 fmls-advsimd-elt-fp16-simd (fp fp-muladd :f16 c z (fneg :f16 x) sc))

;; FMOV (vector, half-precision immediate)
(defa64 fmov-advsimd-fp16 (:doc "fmov (vector, fp16 immediate)")
  (let ((imm (replicate 64
                        (vfp-expand-imm 16 (logior (ash a 7) (ash b 6) (ash c 5) (ash d 4)
                                                   (ash e 3) (ash f 2) (ash g 1) h))
                        16)))
    (a64-vmap 64 () imm)))
) ; when-a64-has
