;;;; fpu.lisp - A64 scalar floating point: arithmetic, compares, selects, conversions, FMOV, FRINT*, on fp.lisp's rules.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As int.lisp: the Sail of gen/stubs.lisp ([SCARLETNX]'s a64.sail, from
;;;; [SAILARM]'s instrs64.sail: execute_aarch64_instrs_float_*) in the
;;;; normalized vocabulary, the FP functions of v8_base.sail as fp.lisp's
;;;; rules. ftype 00 is single precision, 01 double; 11 (half precision) is
;;;; FEAT_FP16's, which the Cortex-A57 does not have ([A57TRM]), and 10 is
;;;; unallocated: both are undefined, but in FCVT (the conversions to and
;;;; from half precision are Armv8.0's) and FMOV's top half (ftype 10). A
;;;; scalar result clears the V register above it (set-v). FRINT32X,
;;;; FRINT32Z, FRINT64X, FRINT64Z (FEAT_FRINTTS), FJCVTZS (FEAT_JSCVT) and
;;;; BFCVT (FEAT_BF16) are gated by their model features (:frintts, :jscvt,
;;;; :bf16), so they stay undefined on el0, a57 and a78c (src/isa/a64/README.md).

(in-package :isa.a64)

;; (by-ftype body...): BODY for ftype 00, 01, and (under :fp16) 11, FMT in it
;; :f32, :f64 or :f16 and FW 32, 64 or 16; other ftypes undefined
(defmacro by-ftype (&body body)
  `(case ftype
     (0 ,@(sublis '((fmt . :f32) (fw . 32)) body))
     (1 ,@(sublis '((fmt . :f64) (fw . 64)) body))
     ,@(when (a64-has :fp16)
         `((3 ,@(sublis '((fmt . :f16) (fw . 16)) body))))
     (t (raise :illegal))))

;;; ---- one source: FMOV (register), FABS, FNEG, FSQRT ---------------------------------
;; [a64.sail] execute_aarch64_instrs_float_arithmetic_unary: FABS and FNEG
;; only change the sign bit (FPAbs, FPNeg: no NaN is processed)
(defmacro fp1 (expr)
  `(by-ftype (let ((c (reg fpcr)) (x (vget rn fw))) (declare (ignorable c)) (set-v rd fw ,expr))))
(defa64 fmov-float (:doc "fmov (register)") (fp1 x))
(defa64 fabs-float (:doc "fabs (scalar)") (fp1 (fabs fmt x)))
(defa64 fneg-float (:doc "fneg (scalar)") (fp1 (fneg fmt x)))
(defa64 fsqrt-float (:doc "fsqrt (scalar)") (fp1 (fp fp-sqrt fmt c x)))

;;; ---- two sources ----------------------------------------------------------------------
;; [a64.sail] execute_..._float_arithmetic_add_sub, _div, _mul_product,
;; _max_min. FNMUL is FPNeg of the product, NaNs included
(defmacro fp2 (expr)
  `(by-ftype (let ((c (reg fpcr)) (x (vget rn fw)) (y (vget rm fw))) (set-v rd fw ,expr))))
(defa64 fadd-float (:doc "fadd (scalar)") (fp2 (fp fp-add fmt c x y)))
(defa64 fsub-float (:doc "fsub (scalar)") (fp2 (fp fp-sub fmt c x y)))
(defa64 fmul-float (:doc "fmul (scalar)") (fp2 (fp fp-mul fmt c x y)))
(defa64 fnmul-float (:doc "fnmul (scalar)") (fp2 (fneg fmt (fp fp-mul fmt c x y))))
(defa64 fdiv-float (:doc "fdiv (scalar)") (fp2 (fp fp-div fmt c x y)))
(defa64 fmax-float (:doc "fmax (scalar)") (fp2 (fp fp-maxmin fmt c x y 1)))
(defa64 fmin-float (:doc "fmin (scalar)") (fp2 (fp fp-maxmin fmt c x y 0)))
(defa64 fmaxnm-float (:doc "fmaxnm (scalar)") (fp2 (fp fp-maxminnum fmt c x y 1)))
(defa64 fminnm-float (:doc "fminnm (scalar)") (fp2 (fp fp-maxminnum fmt c x y 0)))

;;; ---- three sources: FMADD, FMSUB, FNMADD, FNMSUB --------------------------------------
;; [a64.sail] execute_..._float_arithmetic_mul_add_sub: Va + Vn * Vm with
;; Va negated (FNMADD, FNMSUB) and Vn negated (FMSUB, FNMADD) first
(defmacro fp3 (nega negn)
  `(by-ftype
     (let ((c (reg fpcr)) (a (vget ra fw)) (x (vget rn fw)) (y (vget rm fw)))
       (set-v rd fw (fp fp-muladd fmt c ,(if nega '(fneg fmt a) 'a) ,(if negn '(fneg fmt x) 'x) y)))))
(defa64 fmadd-float (:doc "fmadd") (fp3 nil nil))
(defa64 fmsub-float (:doc "fmsub") (fp3 nil t))
(defa64 fnmadd-float (:doc "fnmadd") (fp3 t t))
(defa64 fnmsub-float (:doc "fnmsub") (fp3 t nil))

;;; ---- compares: FCMP, FCMPE, FCCMP, FCCMPE, and FCSEL ----------------------------------
;; [a64.sail] execute_..._float_compare_uncond: NZCV from FPCompare of Vn and
;; Vm, or of Vn and +0 (opc<0>, bit 3: one instruction each); FCMPE
;; signals on a quiet NaN too
(defmacro fcmp-body (signal zero)
  `(by-ftype (set-reg nzcv (fp fp-compare fmt (reg fpcr) (vget rn fw) ,(if zero 0 '(vget rm fw)) ,signal))))
(defa64x fcmp-float-reg fcmp-float ((3 0)) (:doc "fcmp") (fcmp-body 0 nil))
(defa64x fcmp-float-zero fcmp-float ((3 1)) (:doc "fcmp, #0.0") (fcmp-body 0 t))
(defa64x fcmpe-float-reg fcmpe-float ((3 0)) (:doc "fcmpe") (fcmp-body 1 nil))
(defa64x fcmpe-float-zero fcmpe-float ((3 1)) (:doc "fcmpe, #0.0") (fcmp-body 1 t))

;; [a64.sail] execute_..._float_compare_cond: the compare where the
;; condition holds, else the encoding's nzcv
(defmacro fccmp-body (signal)
  `(by-ftype
     (if (= (condition-holds cond) 1)
         (set-reg nzcv (fp fp-compare fmt (reg fpcr) (vget rn fw) (vget rm fw) ,signal))
         (set-reg nzcv nzcv))))
(defa64 fccmp-float (:doc "fccmp") (fccmp-body 0))
(defa64 fccmpe-float (:doc "fccmpe") (fccmp-body 1))

;; [a64.sail] execute_..._float_move_fp_select
(defa64 fcsel-float (:doc "fcsel")
  (by-ftype (set-v rd fw (if (= (condition-holds cond) 1) (vget rn fw) (vget rm fw)))))

;;; ---- FMOV (scalar, immediate) ----------------------------------------------------------
;; VFPExpandImm(imm8): sign imm8<7>; the exponent NOT(imm8<6>), imm8<6>
;; repeated E - 3 times, imm8<5:4>; the fraction imm8<3:0> at its top
(defmacro vfp-expand-imm (fw imm8)
  (let ((e (ecase fw (16 5) (32 8) (64 11))) (f (ecase fw (16 10) (32 23) (64 52))) (v (gensym "I")))
    `(let ((,v ,imm8))
       (logior (ash (bit-at ,v 7) ,(- fw 1))
               (ash (logior (ash (- 1 (bit-at ,v 6)) ,(- e 1))
                            (if (= (bit-at ,v 6) 1) ,(ash (ones (- e 3)) 2) 0)
                            (bit-field ,v 4 2))
                    ,f)
               (ash (bit-field ,v 0 4) ,(- f 4))))))
(defa64 fmov-float-imm (:doc "fmov (scalar, immediate)") (by-ftype (set-v rd fw (vfp-expand-imm fw imm8))))

;;; ---- FCVT: between single, double and half precision --------------------------------------
;; [a64.sail] execute_..._float_convert_fp: ftype the source, opc the
;; destination (00 single, 01 double, 11 half); FPConvert in FPCR's mode
;; under FPCR's AHP
(defa64 fcvt-float (:doc "fcvt")
  (let ((c (reg fpcr)) (x (vreg rn)))
    (cond ((and (= ftype 0) (= opc 1)) (set-v rd 64 (fp-s2d cpu c (wrap 32 x))))
          ((and (= ftype 1) (= opc 0)) (set-v rd 32 (fp-d2s cpu c (wrap 64 x) (fp-rm c) 0)))
          ((and (= ftype 0) (= opc 3)) (set-v rd 16 (fp-s2h cpu c (wrap 32 x) (fp-rm c))))
          ((and (= ftype 1) (= opc 3)) (set-v rd 16 (fp-d2h cpu c (wrap 64 x) (fp-rm c))))
          ((and (= ftype 3) (= opc 0)) (set-v rd 32 (fp-h2s cpu c (wrap 16 x))))
          ((and (= ftype 3) (= opc 1)) (set-v rd 64 (fp-h2d cpu c (wrap 16 x))))
          (t (raise :illegal)))))

;;; ---- FRINTN, FRINTA, FRINTP, FRINTM, FRINTZ, FRINTX, FRINTI ------------------------------
;; [a64.sail] execute_..._float_arithmetic_round_frint: FPRoundInt in the
;; instruction's mode (RM a core code), or FPCR's (FRINTX exact, FRINTI not)
(defmacro frint-body (rm exact) `(fp1 (fp fp-round-int fmt c x ,rm ,exact)))
(defa64 frintn-float (:doc "frintn (scalar)") (frint-body 0 0))
(defa64 frinta-float (:doc "frinta (scalar)") (frint-body 1 0))
(defa64 frintp-float (:doc "frintp (scalar)") (frint-body 3 0))
(defa64 frintm-float (:doc "frintm (scalar)") (frint-body 4 0))
(defa64 frintz-float (:doc "frintz (scalar)") (frint-body 2 0))
(defa64 frintx-float (:doc "frintx (scalar)") (frint-body (fp-rm c) 1))
(defa64 frinti-float (:doc "frinti (scalar)") (frint-body (fp-rm c) 0))

;; FRINT32Z, FRINT32X, FRINT64Z, FRINT64X (FEAT_FRINTTS): ftype<0> at bit 22
;; picks single (0) or double (1) precision; Z rounds toward zero, X uses FPCR
(defa64x frint32z-float-s frint32z-float ((22 0)) (:doc "frint32z (single)") (:feature :frintts)
  (let ((c (reg fpcr))) (set-v rd 32 (fp-round-int-n-s cpu c (vget rn 32) 2 32))))
(defa64x frint32z-float-d frint32z-float ((22 1)) (:doc "frint32z (double)") (:feature :frintts)
  (let ((c (reg fpcr))) (set-v rd 64 (fp-round-int-n-d cpu c (vget rn 64) 2 32))))
(defa64x frint32x-float-s frint32x-float ((22 0)) (:doc "frint32x (single)") (:feature :frintts)
  (let ((c (reg fpcr))) (set-v rd 32 (fp-round-int-n-s cpu c (vget rn 32) (fp-rm c) 32))))
(defa64x frint32x-float-d frint32x-float ((22 1)) (:doc "frint32x (double)") (:feature :frintts)
  (let ((c (reg fpcr))) (set-v rd 64 (fp-round-int-n-d cpu c (vget rn 64) (fp-rm c) 32))))
(defa64x frint64z-float-s frint64z-float ((22 0)) (:doc "frint64z (single)") (:feature :frintts)
  (let ((c (reg fpcr))) (set-v rd 32 (fp-round-int-n-s cpu c (vget rn 32) 2 64))))
(defa64x frint64z-float-d frint64z-float ((22 1)) (:doc "frint64z (double)") (:feature :frintts)
  (let ((c (reg fpcr))) (set-v rd 64 (fp-round-int-n-d cpu c (vget rn 64) 2 64))))
(defa64x frint64x-float-s frint64x-float ((22 0)) (:doc "frint64x (single)") (:feature :frintts)
  (let ((c (reg fpcr))) (set-v rd 32 (fp-round-int-n-s cpu c (vget rn 32) (fp-rm c) 64))))
(defa64x frint64x-float-d frint64x-float ((22 1)) (:doc "frint64x (double)") (:feature :frintts)
  (let ((c (reg fpcr))) (set-v rd 64 (fp-round-int-n-d cpu c (vget rn 64) (fp-rm c) 64))))

;; BFCVT (FEAT_BF16): scalar binary32 -> bfloat16 into low 16 bits of Vd
(defa64 bfcvt-float (:doc "bfcvt") (:feature :bf16)
  (set-v rd 16 (fp-s2bf cpu (reg fpcr) (vget rn 32))))

;; FJCVTZS (FEAT_JSCVT): JavaScript binary64 -> signed 32-bit integer + NZCV
(defa64 fjcvtzs (:doc "fjcvtzs") (:feature :jscvt)
  (set-x rd 32 (fp-fjcvtzs cpu (reg fpcr) (vget rn 64))))

;;; ---- the conversions to and from integers -------------------------------------------------
;; [a64.sail] execute_aarch64_instrs_float_convert_int: FPToFixed with no
;; fraction bits into Wd or Xd (31 the zero register) in the mode of the
;; name: N ties to even, A ties away, P up, M down, Z toward zero
(defmacro fcvt-int (w rm unsigned)
  `(by-ftype (set-x rd ,w (fp fp-to-fixed fmt (reg fpcr) (vget rn fw) 0 ,unsigned ,rm ,w))))
(defa64w fcvtns-float (w) (fcvt-int w 0 0))
(defa64w fcvtnu-float (w) (fcvt-int w 0 1))
(defa64w fcvtas-float (w) (fcvt-int w 1 0))
(defa64w fcvtau-float (w) (fcvt-int w 1 1))
(defa64w fcvtps-float (w) (fcvt-int w 3 0))
(defa64w fcvtpu-float (w) (fcvt-int w 3 1))
(defa64w fcvtms-float (w) (fcvt-int w 4 0))
(defa64w fcvtmu-float (w) (fcvt-int w 4 1))
(defa64w fcvtzs-float-int (w) (fcvt-int w 2 0))
(defa64w fcvtzu-float-int (w) (fcvt-int w 2 1))

;; SCVTF, UCVTF (integer): FixedToFP of Wn or Xn in FPCR's mode
(defmacro cvtf-int (w signed fbits)
  `(by-ftype
     (let ((c (reg fpcr)))
       (set-v rd fw ,(if signed
                         `(fp fp-from-sfixed fmt c (sext ,w (xreg rn ,w)) ,fbits (fp-rm c))
                         `(fp fp-from-ufixed fmt c (xreg rn ,w) ,fbits (fp-rm c)))))))
(defa64w scvtf-float-int (w) (cvtf-int w t 0))
(defa64w ucvtf-float-int (w) (cvtf-int w nil 0))

;; [a64.sail] execute_aarch64_instrs_float_convert_fix: fbits = 64 - scale;
;; in the 32-bit form scale<5> 0 (more than 32 fraction bits) is undefined
(defmacro unless-fix-scale (w &body body)
  `(if ,(if (= w 32) '(= (bit-at scale 5) 0) nil) (raise :illegal) (progn ,@body)))
(defmacro fcvt-fix (w unsigned)
  `(by-ftype (set-x rd ,w (fp fp-to-fixed fmt (reg fpcr) (vget rn fw) (- 64 scale) ,unsigned 2 ,w))))
(defa64w fcvtzs-float-fix (w) (unless-fix-scale w (fcvt-fix w 0)))
(defa64w fcvtzu-float-fix (w) (unless-fix-scale w (fcvt-fix w 1)))
(defa64w scvtf-float-fix (w) (unless-fix-scale w (cvtf-int w t (- 64 scale))))
(defa64w ucvtf-float-fix (w) (unless-fix-scale w (cvtf-int w nil (- 64 scale))))

;;; ---- FMOV (general) --------------------------------------------------------------------------
;; [a64.sail] execute_aarch64_instrs_float_convert_int's MOV_FtoI and
;; MOV_ItoF: the bits as they are. rmode<0> (bit 19) picks V[d]'s top half
;; (ftype 10, X only: the D[1] forms), opcode<0> (bit 16) the direction (1:
;; to the V register). A W register goes with ftype 00, an X with 01; a top
;; half write keeps the low half
(defa64x fmov-float-gen-w2s fmov-float-gen-32 ((19 0) (16 1)) (:doc "fmov sd/hd, wn")
  (cond ((= ftype 0) (set-v rd 32 (xreg rn 32)))
        ((= ftype 3) (feature-case (:fp16 (set-v rd 16 (wrap 16 (xreg rn 32)))) (t (raise :illegal))))
        (t (raise :illegal))))
(defa64x fmov-float-gen-s2w fmov-float-gen-32 ((19 0) (16 0)) (:doc "fmov wd, sn/hn")
  (cond ((= ftype 0) (set-x rd 32 (vget rn 32)))
        ((= ftype 3) (feature-case (:fp16 (set-x rd 32 (vget rn 16))) (t (raise :illegal))))
        (t (raise :illegal))))
(defa64x fmov-float-gen-x2d fmov-float-gen-64 ((19 0) (16 1)) (:doc "fmov dd/hd, xn")
  (cond ((= ftype 1) (set-v rd 64 (xreg rn 64)))
        ((= ftype 3) (feature-case (:fp16 (set-v rd 16 (wrap 16 (xreg rn 64)))) (t (raise :illegal))))
        (t (raise :illegal))))
(defa64x fmov-float-gen-d2x fmov-float-gen-64 ((19 0) (16 0)) (:doc "fmov xd, dn/hn")
  (cond ((= ftype 1) (set-x rd 64 (vget rn 64)))
        ((= ftype 3) (feature-case (:fp16 (set-x rd 64 (vget rn 16))) (t (raise :illegal))))
        (t (raise :illegal))))
(defa64x fmov-float-gen-x2top fmov-float-gen-64 ((19 1) (16 1)) (:doc "fmov vd.d[1], xn")
  (if (= ftype 2) (set-reg vreg rd (logior (ash (xreg rn 64) 64) (vget rd 64))) (raise :illegal)))
(defa64x fmov-float-gen-top2x fmov-float-gen-64 ((19 1) (16 0)) (:doc "fmov xd, vn.d[1]")
  (if (= ftype 2) (set-x rd 64 (ash (vreg rn) -64)) (raise :illegal)))
