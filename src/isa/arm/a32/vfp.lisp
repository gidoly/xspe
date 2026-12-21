;;;; vfp.lisp - the VFP's data processing (VFPv3, VFPv4, ARMv8): arithmetic, compares, conversions, immediates.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As int.lisp: an encoding's body is its decode function of [instrs32],
;;;; the execute function a macro shared by its A32 and T32 encodings (DEFVFP
;;;; defines both), on the rules of armfp.lisp under the FPSCR. The size
;;;; field picks the registers: 10 single precision, S[Vx:X]; 11 double,
;;;; D[X:Vx]; 01 is FP16 arithmetic (ARMv8.2), and 00, UNDEFINED in both
;;;; models. The instructions that ARMv7 could run as short vectors
;;;; (VADD ... VSQRT, VMOV) are UNDEFINED with a nonzero FPSCR.Len or Stride,
;;;; which only the a9 model keeps ([ARMARM7] A2.7.4, [A9FPU]).
;;;;
;;;; The model's features: VFMA, VFMS, VFNMA, VFNMS are :vfpv4; VCVTB and
;;;; VCVTT between f16 and f64, VRINT*, VCVTA/N/P/M, VMAXNM, VMINNM and VSEL
;;;; are :armv8. The half-precision conversions between f16 and f32 are
;;;; VFPv3's half-precision extension, which the Cortex-A9 has [A9FPU].
;;;; ARMv8's unconditional forms in an IT block are UNPREDICTABLE in T32;
;;;; here they run under the block's condition.

(in-package :isa.a32)

;;; ---- the operands -------------------------------------------------------------------

;; the register numbers of an S operand (V:X) and a D operand (X:V)
(defmacro s-index (v x) `(logior (ash ,v 1) ,x))
(defmacro d-index (v x) `(logior (ash ,x 4) ,v))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; BODY for one precision: FMT, ESIZE, VR and SET-VR in it bound to the
  ;; format, its width and its register file's accessors
  (defun vfp-precision (w body)
    (sublis (if (= w 32)
                '((fmt . :f32) (esize . 32) (vr . sreg) (set-vr . set-sreg))
                '((fmt . :f64) (esize . 64) (vr . dreg) (set-vr . set-dreg)))
            body)))

;; (d16-check (x ...) body...): BODY, or on a model with 16 D registers (no
;; :d32, VFPv2-D16: the ARM11's VFP11) UNDEFINED where an operand's top bit
;; X is 1, D16-D31 ([ARMARM7] A2.6.1, "VFPv3-D16")
(defmacro d16-check ((&rest xs) &body body)
  `(feature-case (:d32 ,@body)
                 (t (if (or ,@(mapcar (lambda (x) `(= ,x 1)) xs)) (raise :illegal) (progn ,@body)))))

;; the cond clause that makes TEST's D16-D31 access UNDEFINED on a model
;; without :d32 (none on the others)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun d16-clauses (env test) (if (a32-has-in env :d32) nil `((,test (raise :illegal))))))

;; (vfp-sized ((name v x) ...) [:len t] body...): BODY with each NAME the
;; register number its fields V and X give for the size field's precision;
;; size 00 and 01 UNDEFINED; :len, a nonzero Len or Stride UNDEFINED too
(defmacro vfp-sized ((&rest regs) &body body)
  (let ((len (when (eq (first body) :len) (pop body) (pop body))))
    `(if (or (< size 2) ,@(when len '((/= (reg-field fpscr len) 0) (/= (reg-field fpscr stride) 0))))
         (raise :illegal)
         (if (= size 2)
             (let ,(mapcar (lambda (r) `(,(first r) (s-index ,(second r) ,(third r)))) regs)
               ,@(vfp-precision 32 body))
             (d16-check ,(mapcar #'third regs)
               (let ,(mapcar (lambda (r) `(,(first r) (d-index ,(second r) ,(third r)))) regs)
                 ,@(vfp-precision 64 body)))))))

;; (defvfp (a32-name t32-name) [(:feature ...)] body...): both encodings
(defmacro defvfp ((an tn) &body body)
  `(progn (defa32 ,an ,@body) (deft32 ,tn ,@body)))

;; VFPExpandImm: imm8 a:b:cdefgh as a:NOT(b):b...b:cdefgh:0...0
(defmacro vfp-imm (fmt imm8)
  (let ((i (gensym "I")))
    `(let ((,i ,imm8))
       ,(ecase fmt
          (:f32 `(logior (ash (bit-at ,i 7) 31) (ash (- 1 (bit-at ,i 6)) 30)
                         (if (= (bit-at ,i 6) 1) #x3E000000 0) (ash (logand ,i 63) 19)))
          (:f64 `(logior (ash (bit-at ,i 7) 63) (ash (- 1 (bit-at ,i 6)) 62)
                         (if (= (bit-at ,i 6) 1) #x3FC0000000000000 0) (ash (logand ,i 63) 48)))))))

;; FPDecodeRM: 00 ties away, 01 ties to even, 10 toward +infinity, 11 toward -infinity
(defmacro fp-decode-rm (rm) `(case ,rm (0 1) (1 0) (2 3) (t 4)))

;;; ---- the execute functions ---------------------------------------------------------

;; VADD, VSUB, VMUL, VDIV ([instrs32] VADD_f_Op_A ...)
(defmacro vfp-op2 (op)
  `(vfp-sized ((dd vd d) (nn vn n) (mm vm m)) :len t
     (set-vr dd (fp ,op fmt (reg fpscr) (vr nn) (vr mm)))))

;; VMLA, VMLS ([instrs32] VMLA_f_Op_A): Vd + or - the rounded product, rounded
(defmacro vfp-mla ()
  `(vfp-sized ((dd vd d) (nn vn n) (mm vm m)) :len t
     (let* ((c (reg fpscr)) (p (fp fp-mul fmt c (vr nn) (vr mm))))
       (set-vr dd (fp fp-add fmt c (vr dd) (if (= op 0) p (fneg fmt p)))))))

;; VNMLA, VNMLS, VNMUL ([instrs32] VNMLA_Op_A): KIND :nmla (-Vd - p),
;; :nmls (-Vd + p), :nmul (-p), p the rounded product
(defmacro vfp-nmla (kind)
  `(vfp-sized ((dd vd d) (nn vn n) (mm vm m)) :len t
     (let* ((c (reg fpscr)) (p (fp fp-mul fmt c (vr nn) (vr mm))))
       ,(ecase kind
          (:nmla-nmls `(set-vr dd (fp fp-add fmt c (fneg fmt (vr dd)) (if (= op 1) (fneg fmt p) p))))
          (:nmul `(set-vr dd (fneg fmt p)))))))

;; VFMA, VFMS, VFNMA, VFNMS ([instrs32] VFMA_Op_A, VFNMA_Op_A): (-)Vd + (-)Vn * Vm, one rounding
(defmacro vfp-fma (negate-d)
  `(vfp-sized ((dd vd d) (nn vn n) (mm vm m)) :len t
     (let ((a (vr dd)) (x (vr nn)))
       (set-vr dd (fp fp-muladd fmt (reg fpscr) ,(if negate-d '(fneg fmt a) 'a)
                      (if (= op 1) (fneg fmt x) x) (vr mm))))))

;; VCMP, VCMPE ([instrs32] VCMP_Op_A): FPSCR's NZCV from FPCompare of Vd and Vm, or of Vd and +0
(defmacro vfp-cmp (with-zero)
  `(vfp-sized ((dd vd d) ,@(unless with-zero '((mm vm m))))
     (let ((r (fp fp-compare fmt (reg fpscr) (vr dd) ,(if with-zero 0 '(vr mm)) e)))
       (set-reg-fields fpscr n (bit-at r 3) z (bit-at r 2) c (bit-at r 1) v (bit-at r 0)))))

;;; ---- A32 and T32 ----------------------------------------------------------------------
(defvfp (vadd-f-a2 vadd-f-t2) (vfp-op2 fp-add))
(defvfp (vsub-f-a2 vsub-f-t2) (vfp-op2 fp-sub))
(defvfp (vmul-f-a2 vmul-f-t2) (vfp-op2 fp-mul))
(defvfp (vdiv-a1 vdiv-t1) (vfp-op2 fp-div))
(defvfp (vmla-f-a2 vmla-f-t2) (vfp-mla))
(defvfp (vnmla-a1 vnmla-t1) (vfp-nmla :nmla-nmls))
(defvfp (vnmla-a2 vnmla-t2) (vfp-nmla :nmul))
(defvfp (vfma-a2 vfma-t2) (:feature :vfpv4) (vfp-fma nil))
(defvfp (vfnma-a1 vfnma-t1) (:feature :vfpv4) (vfp-fma t))

;; VABS, VNEG ([instrs32] VABS_Op_A, VNEG_Op_A): the sign bit alone, NaNs and all
(defvfp (vabs-a2 vabs-t2) (vfp-sized ((dd vd d) (mm vm m)) :len t (set-vr dd (fabs fmt (vr mm)))))
(defvfp (vneg-a2 vneg-t2) (vfp-sized ((dd vd d) (mm vm m)) :len t (set-vr dd (fneg fmt (vr mm)))))
(defvfp (vsqrt-a1 vsqrt-t1) (vfp-sized ((dd vd d) (mm vm m)) :len t (set-vr dd (fp fp-sqrt fmt (reg fpscr) (vr mm)))))
;; VMOV (register), VMOV (immediate) ([instrs32] VMOV_r_Op_A, VMOV_i_Op_A)
(defvfp (vmov-r-a2 vmov-r-t2) (vfp-sized ((dd vd d) (mm vm m)) :len t (set-vr dd (vr mm))))
(defvfp (vmov-i-a2 vmov-i-t2)
  (vfp-sized ((dd vd d)) :len t (set-vr dd (vfp-imm fmt (logior (ash imm4h 4) imm4l)))))

(defvfp (vcmp-a1 vcmp-t1) (vfp-cmp nil))
(defvfp (vcmp-a2 vcmp-t2) (vfp-cmp t))

;; VCVT between f64 and f32 ([instrs32] VCVT_ds_Op_A): bit 8 (size<0>) 1,
;; f64 to f32 (S[Vd:D] from D[M:Vm]); 0, f32 to f64 (D[D:Vd] from S[Vm:M])
;; (the D operand in D16-D31 UNDEFINED without :d32)
(defvfp (vcvt-ds-a1 vcvt-ds-t1)
  (d16-check ((if (= (bit-at insn 8) 1) m d))
    (if (= (bit-at insn 8) 1)
        (set-sreg (s-index vd d) (fp-d2s cpu (reg fpscr) (dreg (d-index vm m))))
        (set-dreg (d-index vd d) (fp-s2d cpu (reg fpscr) (sreg (s-index vm m)))))))

;; VCVT, VCVTR between floating point and a 32-bit integer ([instrs32]
;; VCVT_iv_Op_A): opc2 1x0 to unsigned, 1x1 to signed, rounding toward zero
;; (op 1) or the FPSCR's (VCVTR, op 0), into S[Vd:D]; opc2 000 from the
;; integer S[Vm:M], unsigned where op is 0, in the FPSCR's rounding; any
;; other opc2 UNDEFINED
(defvfp (vcvt-iv-a1 vcvt-iv-t1)
  (cond ((= (bit-at opc2 2) 1)
         (vfp-sized ((mm vm m))
           (let ((c (reg fpscr)))
             (set-sreg (s-index vd d) (fp fp-to-fixed fmt c (vr mm) 0 (- 1 (bit-at opc2 0)) (if (= op 1) 2 (fp-rm c)) 32)))))
        ((= opc2 0)
         (vfp-sized ((dd vd d))
           (let* ((c (reg fpscr)) (i (sreg (s-index vm m))))
             (set-vr dd (fp fp-from-fixed fmt c (if (= op 0) i (sext 32 i)) 0 (fp-rm c))))))
        (t (raise :illegal))))

;; VCVT between floating point and fixed point ([instrs32] VCVT_xv_Op_A):
;; the register Vd in place, of 16 (sx 0) or 32 bits with 16 or 32 minus
;; imm4:i fraction bits (fewer than 0 UNPREDICTABLE); sf picks the
;; precision as size does. To fixed (op 1) rounds toward zero and extends
;; the result to the register's width; from fixed rounds to nearest
(defmacro vcvt-xv-op ()
  `(let ((size sf) (bits (if (= sx 0) 16 32)) (fbits (- (if (= sx 0) 16 32) (logior (ash imm4 1) i))))
     (if (< fbits 0)
         (raise :unpredictable)
         (vfp-sized ((dd vd d))
           (let ((c (reg fpscr)))
             (if (= op 1)
                 (let ((r (fp fp-to-fixed fmt c (vr dd) fbits u 2 bits)))
                   (set-vr dd (if (= u 1) r (wrap esize (if (= sx 0) (sext 16 r) (sext 32 r))))))
                 (let ((x (logand (vr dd) (if (= sx 0) #xFFFF #xFFFFFFFF))))
                   (set-vr dd (fp fp-from-fixed fmt c (if (= u 1) x (if (= sx 0) (sext 16 x) (sext 32 x))) fbits 0)))))))))
(defvfp (vcvt-xv-a1 vcvt-xv-t1) (vcvt-xv-op))

;; VCVTB, VCVTT ([instrs32] VCVTB_Op_A): the half at bit 0 (B) or 16 (T)
;; of S[Vm:M] to S[Vd:D] (op 0), or to the half of S[Vd:D] from the single
;; (op 1); sz 1, f16 and f64 (D[D:Vd] from, D[M:Vm] to), is :armv8
(defvfp (vcvtb-a1 vcvtb-t1)
  (let ((low (* 16 tt)) (c (reg fpscr)))
    (cond ((= sz 0)
           (if (= op 0)
               (set-sreg (s-index vd d) (fp-h2s cpu c (bit-field (sreg (s-index vm m)) low 16)))
               (let ((hp (fp-s2h cpu c (sreg (s-index vm m)))) (dd (s-index vd d)))
                 (set-sreg dd (dpb hp (byte 16 low) (sreg dd))))))
          (t (feature-case
               (:armv8
                (if (= op 0)
                    (set-dreg (d-index vd d) (fp-h2d cpu c (bit-field (sreg (s-index vm m)) low 16)))
                    (let ((hp (fp-d2h cpu c (dreg (d-index vm m)))) (dd (s-index vd d)))
                      (set-sreg dd (dpb hp (byte 16 low) (sreg dd))))))
               (t (raise :illegal)))))))

;;; ---- ARMv8 ------------------------------------------------------------------------------
;; VRINTX: the FPSCR's rounding, inexact raised; VRINTZ (op 1) toward zero,
;; VRINTR (op 0) the FPSCR's; VRINTA, VRINTN, VRINTP, VRINTM: the field's
(defvfp (vrintx-vfp-a1 vrintx-vfp-t1) (:feature :armv8)
  (vfp-sized ((dd vd d) (mm vm m)) (let ((c (reg fpscr))) (set-vr dd (fp fp-round-int fmt c (vr mm) (fp-rm c) 1)))))
(defvfp (vrintz-vfp-a1 vrintz-vfp-t1) (:feature :armv8)
  (vfp-sized ((dd vd d) (mm vm m))
    (let ((c (reg fpscr))) (set-vr dd (fp fp-round-int fmt c (vr mm) (if (= op 1) 2 (fp-rm c)) 0)))))
(defvfp (vrinta-vfp-a1 vrinta-vfp-t1) (:feature :armv8)
  (vfp-sized ((dd vd d) (mm vm m)) (set-vr dd (fp fp-round-int fmt (reg fpscr) (vr mm) (fp-decode-rm rm) 0))))
;; VCVTA, VCVTN, VCVTP, VCVTM: to a 32-bit integer in the field's rounding, into S[Vd:D]
(defvfp (vcvta-vfp-a1 vcvta-vfp-t1) (:feature :armv8)
  (vfp-sized ((mm vm m))
    (set-sreg (s-index vd d) (fp fp-to-fixed fmt (reg fpscr) (vr mm) 0 (- 1 op) (fp-decode-rm rm) 32))))
;; VMAXNM (op 0), VMINNM (op 1)
(defvfp (vmaxnm-a2 vmaxnm-t2) (:feature :armv8)
  (vfp-sized ((dd vd d) (nn vn n) (mm vm m)) (set-vr dd (fp fp-maxminnum fmt (reg fpscr) (vr nn) (vr mm) (- 1 op)))))
;; VSEL: Vn where the condition cc:(cc<1> EOR cc<0>):0 holds (EQ, VS, GE, GT), else Vm
(defvfp (vsel-a1 vsel-t1) (:feature :armv8)
  (vfp-sized ((dd vd d) (nn vn n) (mm vm m))
    (set-vr dd (if (condition-holds (logior (ash cc 2) (ash (logxor (bit-at cc 1) (bit-at cc 0)) 1))) (vr nn) (vr mm)))))
