;;;; neon-fp.lisp - Advanced SIMD floating point: arithmetic, compares, estimates, conversions, the by-scalar forms.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As vfp.lisp, on [instrs32]'s decode and execute functions: each body is
;;;; the decode function, A32 and T32 sharing it (DEFVFP). The elements are
;;;; f32 (sz 0, or size 10): f16 arithmetic (sz 1, size 01 with F) is
;;;; ARMv8.2's, UNDEFINED in both models. Every operation runs under the
;;;; standard FPSCR value (FP-STD: DN and FZ set, round to nearest, AHP
;;;; kept), and its exceptions set the FPSCR's cumulative flags, as the
;;;; pseudocode's FPProcessException does. The encodings with an F bit that
;;;; also have integer forms (VABS, VNEG, the compares with zero, VMUL and
;;;; VMLA by a scalar) are here whole, both forms.
;;;;
;;;; The compares give all ones or zero: FPCompareEQ raises IOC for a
;;;; signalling NaN only, FPCompareGE and FPCompareGT for any NaN, and a NaN
;;;; compares false. VRECPS and VRSQRTS are armfp.lisp's steps: fused on the
;;;; a57 (ARMv8's FPRecipStepFused), the product rounded on the a9 (ARMv7's
;;;; FPRecipStep). VFMA and VFMS are :vfpv4; VMAXNM, VMINNM, VRINT*,
;;;; VCVTA/N/P/M :armv8.

(in-package :isa.a32)

;;; ---- the pieces -------------------------------------------------------------------------

;; FPCompareEQ (KIND 0), FPCompareGE (1), FPCompareGT (2) of the f32 A and B
;; under C: 1 or 0
(defun neon-fcmp (cpu c a b kind)
  (declare (type arm cpu) (type (unsigned-byte 32) c a b) (type (unsigned-byte 2) kind))
  (with-isa (a32)
    (let ((x (fp-in :f32 c a)) (y (fp-in :f32 c b)))
      (if (or (fnan-p :f32 x) (fnan-p :f32 y))
          (progn (when (or (/= kind 0) (fsnan-p :f32 x) (fsnan-p :f32 y)) (fp-raise 1)) 0)
          (case kind
            (0 (feq :f32 x y))
            (1 (fle :f32 y x))
            (t (flt :f32 y x)))))))

;; all ones of SIZE bits where TEST holds, else 0

;; (neonf3 (x y z) expr): the three-register f32 forms (sz 0), C the
;; standard FPSCR value in EXPR; sz 1 and Q with an odd register UNDEFINED
(defmacro neonf3 ((x y z) expr)
  `(if (or (= sz 1) (q-odd-p vd vn vm))
       (raise :illegal)
       (let ((c (fp-std)) (dd (dn-of vd d)) (nn (dn-of vn n)) (mm (dn-of vm m)))
         (neon-map3 32 (dd nn mm) (,x ,y ,z) ,expr))))

;; (neonf2 (x) expr): the two-register f32 forms of a size field (size 10
;; only), C the standard value
(defmacro neonf2 ((x) expr)
  `(if (or (/= size 2) (q-odd-p vd vm))
       (raise :illegal)
       (let ((c (fp-std)) (dd (dn-of vd d)) (mm (dn-of vm m)))
         (neon-map2 32 (dd mm) (,x z) ,expr))))

;; (neonf-pairwise (x y) expr): VPADD, VPMAX, VPMIN (D registers): element 0
;; from D[n]'s pair, element 1 from D[m]'s
(defmacro neonf-pairwise ((x y) expr)
  `(if (= sz 1)
       (raise :illegal)
       (let* ((c (fp-std)) (a (dreg (dn-of vn n))) (b (dreg (dn-of vm m)))
              (lo (let ((,x (el 32 a 0)) (,y (el 32 a 1))) ,expr))
              (hi (let ((,x (el 32 b 0)) (,y (el 32 b 1))) ,expr)))
         (set-dreg (dn-of vd d) (logior lo (ash hi 32))))))

;; the misc forms with an F bit (VABS, VNEG, the compares with zero): size
;; 11 UNDEFINED, F 1 only at size 10; INT-EXPR on X, the element read as
;; ESIZE bits, FP-EXPR on the f32 X under C
(defmacro neon-misc-f ((x) int-expr fp-expr)
  `(if (or (= size 3) (and (= f 1) (/= size 2)) (q-odd-p vd vm))
       (raise :illegal)
       (let ((dd (dn-of vd d)) (mm (dn-of vm m)))
         (if (= f 1)
             (let ((c (fp-std))) (neon-map2 32 (dd mm) (,x z) ,fp-expr))
             (neon-sized (0 1 2) (neon-map2 esize (dd mm) (,x z) ,int-expr))))))

;; the signed value of a SIZE-bit X
(defmacro sint (size x) `(sext ,size ,x))

;;; ---- three registers of the same length ---------------------------------------------
(defvfp (vadd-f-a1 vadd-f-t1) (neonf3 (x y z) (fp fp-add :f32 c x y)))
(defvfp (vsub-f-a1 vsub-f-t1) (neonf3 (x y z) (fp fp-sub :f32 c x y)))
(defvfp (vmul-f-a1 vmul-f-t1) (neonf3 (x y z) (fp fp-mul :f32 c x y)))
;; VMLA (op 0), VMLS (op 1): Vd + or - the rounded product, rounded
(defvfp (vmla-f-a1 vmla-f-t1)
  (neonf3 (x y z) (let ((p (fp fp-mul :f32 c x y))) (fp fp-add :f32 c z (if (= op 0) p (fneg :f32 p))))))
;; VFMA (op 0), VFMS (op 1): Vd + (-)Vn * Vm, one rounding
(defvfp (vfma-a1 vfma-t1) (:feature :vfpv4)
  (neonf3 (x y z) (fp fp-muladd :f32 c z (if (= op 1) (fneg :f32 x) x) y)))
;; VABD: FPAbs(FPSub)
(defvfp (vabd-f-a1 vabd-f-t1) (neonf3 (x y z) (fabs :f32 (fp fp-sub :f32 c x y))))
;; VMAX (op 0), VMIN (op 1)
(defvfp (vmax-f-a1 vmax-f-t1) (neonf3 (x y z) (fp fp-maxmin :f32 c x y (- 1 op))))
;; VCEQ, VCGE, VCGT (register)
(defvfp (vceq-r-a2 vceq-r-t2) (neonf3 (x y z) (mask-if 32 (= (neon-fcmp cpu c x y 0) 1))))
(defvfp (vcge-r-a2 vcge-r-t2) (neonf3 (x y z) (mask-if 32 (= (neon-fcmp cpu c x y 1) 1))))
(defvfp (vcgt-r-a2 vcgt-r-t2) (neonf3 (x y z) (mask-if 32 (= (neon-fcmp cpu c x y 2) 1))))
;; VACGE (op 0), VACGT (op 1): the compares of the absolute values
(defvfp (vacge-a1 vacge-t1)
  (neonf3 (x y z) (mask-if 32 (= (neon-fcmp cpu c (fabs :f32 x) (fabs :f32 y) (+ 1 op)) 1))))
;; VRECPS, VRSQRTS: the Newton-Raphson steps
(defvfp (vrecps-a1 vrecps-t1) (neonf3 (x y z) (fp-recip-step cpu c x y)))
(defvfp (vrsqrts-a1 vrsqrts-t1) (neonf3 (x y z) (fp-rsqrt-step cpu c x y)))
;; VMAXNM (op 0), VMINNM (op 1)
(defvfp (vmaxnm-a1 vmaxnm-t1) (:feature :armv8) (neonf3 (x y z) (fp fp-maxminnum :f32 c x y (- 1 op))))

;; VPADD; VPMAX (op 0), VPMIN (op 1); VPADD's Q 1 is UNDEFINED
(defvfp (vpadd-f-a1 vpadd-f-t1)
  (if (= q 1) (raise :illegal) (neonf-pairwise (x y) (fp fp-add :f32 c x y))))
(defvfp (vpmax-f-a1 vpmax-f-t1) (neonf-pairwise (x y) (fp fp-maxmin :f32 c x y (- 1 op))))

;;; ---- two registers, with an F bit --------------------------------------------------------
;; VABS: Abs(SInt) truncated; FPAbs
(defvfp (vabs-a1 vabs-t1)
  (neon-misc-f (x) (let ((s (sint esize x))) (if (< s 0) (- s) s)) (fabs :f32 x)))
;; VNEG: -SInt truncated; FPNeg
(defvfp (vneg-a1 vneg-t1) (neon-misc-f (x) (- x) (fneg :f32 x)))
;; VCEQ, VCGE, VCGT, VCLE, VCLT with zero: VCLE and VCLT compare 0 with the element
(defvfp (vceq-i-a1 vceq-i-t1)
  (neon-misc-f (x) (mask-if esize (= x 0)) (mask-if 32 (= (neon-fcmp cpu c x 0 0) 1))))
(defvfp (vcge-i-a1 vcge-i-t1)
  (neon-misc-f (x) (mask-if esize (>= (sint esize x) 0)) (mask-if 32 (= (neon-fcmp cpu c x 0 1) 1))))
(defvfp (vcgt-i-a1 vcgt-i-t1)
  (neon-misc-f (x) (mask-if esize (> (sint esize x) 0)) (mask-if 32 (= (neon-fcmp cpu c x 0 2) 1))))
(defvfp (vcle-i-a1 vcle-i-t1)
  (neon-misc-f (x) (mask-if esize (<= (sint esize x) 0)) (mask-if 32 (= (neon-fcmp cpu c 0 x 1) 1))))
(defvfp (vclt-i-a1 vclt-i-t1)
  (neon-misc-f (x) (mask-if esize (< (sint esize x) 0)) (mask-if 32 (= (neon-fcmp cpu c 0 x 2) 1))))

;; UnsignedRecipEstimate: all ones below 2^31, else RecipEstimate of bits
;; 31-23 at the top; UnsignedRSqrtEstimate: all ones below 2^30, else
;; RecipSqrtEstimate of bits 31-23
(defmacro urecip-est (x)
  `(if (= (bit-at ,x 31) 0) #xFFFFFFFF (ash (aref *recip-table* (bit-field ,x 23 8)) 23)))
(defmacro ursqrt-est (x)
  `(if (= (bit-field ,x 30 2) 0) #xFFFFFFFF (ash (aref *rsqrt-table* (- (bit-field ,x 23 9) 128)) 23)))
;; VRECPE, VRSQRTE: F 1 f32, F 0 u32; size 10 only
(defvfp (vrecpe-a1 vrecpe-t1) (neonf2 (x) (if (= f 1) (fp-recip-est cpu c x) (urecip-est x))))
(defvfp (vrsqrte-a1 vrsqrte-t1) (neonf2 (x) (if (= f 1) (fp-rsqrt-est cpu c x) (ursqrt-est x))))

;;; ---- conversions --------------------------------------------------------------------------
;; VCVT between f32 and 32-bit integers: op<1> to integer (toward zero),
;; op<0> unsigned; from an integer to nearest
(defvfp (vcvt-is-a1 vcvt-is-t1)
  (neonf2 (x) (if (= (bit-at op 1) 1)
                  (fp fp-to-fixed :f32 c x 0 (bit-at op 0) 2 32)
                  (fp fp-from-fixed :f32 c (int-of 32 x (bit-at op 0)) 0 0))))

;; VCVT between f32 and 32-bit fixed point, 64 - imm6 fraction bits: imm6
;; 0xxxxx UNDEFINED (000xxx is another encoding's), op<1> 0 (f16) UNDEFINED;
;; op<0> to fixed, toward zero; from fixed to nearest
(defvfp (vcvt-xs-a1 vcvt-xs-t1)
  (if (or (= (bit-at imm6 5) 0) (= (bit-at op 1) 0) (q-odd-p vd vm))
      (raise :illegal)
      (let ((c (fp-std)) (dd (dn-of vd d)) (mm (dn-of vm m)) (fbits (- 64 imm6)))
        (neon-map2 32 (dd mm) (x z)
          (if (= (bit-at op 0) 1)
              (fp fp-to-fixed :f32 c x fbits u 2 32)
              (fp fp-from-fixed :f32 c (int-of 32 x u) fbits 0))))))

;; VCVT between f16 and f32 (size 01): op 1, Q[d] from the four halves of
;; D[m]; op 0, D[d] from the four singles of Q[m]; an odd Q UNDEFINED
(defvfp (vcvt-hs-a1 vcvt-hs-t1)
  (cond ((/= size 1) (raise :illegal))
        ((= op 1)
         (if (= (logand vd 1) 1)
             (raise :illegal)
             (let* ((c (fp-std)) (h (dreg (dn-of vm m)))
                    (v (lanes128 32 (i) (fp-h2s cpu c (el 16 h i)))))
               (set-qreg (dn-of vd d) v))))
        ((= (logand vm 1) 1) (raise :illegal))
        (t (let* ((c (fp-std)) (s (qreg (dn-of vm m))))
             (set-dreg (dn-of vd d) (lanes 16 (i) (fp-s2h cpu c (el 32 s i))))))))

;;; ---- ARMv8: the rounding forms ----------------------------------------------------------
;; VRINTN (op 000), VRINTA (010), VRINTM (101), VRINTP (111): FPDecodeRM(op<2>:NOT op<1>)
(defvfp (vrinta-asimd-a1 vrinta-asimd-t1) (:feature :armv8)
  (if (/= (bit-at op 2) (bit-at op 0))
      (raise :illegal)
      (neonf2 (x) (fp fp-round-int :f32 c x (fp-decode-rm (logior (ash (bit-at op 2) 1) (- 1 (bit-at op 1)))) 0))))
;; VRINTX: to nearest, inexact raised; VRINTZ: toward zero
(defvfp (vrintx-asimd-a1 vrintx-asimd-t1) (:feature :armv8) (neonf2 (x) (fp fp-round-int :f32 c x 0 1)))
(defvfp (vrintz-asimd-a1 vrintz-asimd-t1) (:feature :armv8) (neonf2 (x) (fp fp-round-int :f32 c x 2 0)))
;; VCVTA, VCVTN, VCVTP, VCVTM to 32-bit integers, unsigned where op is 1
(defvfp (vcvta-asimd-a1 vcvta-asimd-t1) (:feature :armv8)
  (neonf2 (x) (fp fp-to-fixed :f32 c x 0 op (fp-decode-rm rm) 32)))

;;; ---- by a scalar ------------------------------------------------------------------------
;; VMUL, VMLA, VMLS (op 1) by the scalar Dm[index]: esize 16, m = Vm<2:0>
;; and index M:Vm<3>; esize 32, m = Vm and index M. Size 11 is another
;; encoding's, 00 and an f16 one (F 1, size 01) UNDEFINED. F 0 the
;; integers (wrapped), F 1 f32: VMLA's product rounded
(defmacro neon-by-scalar (mla)
  `(if (or (= size 0) (= size 3) (and (= f 1) (= size 1)) (q-odd-p vd vn))
       (if (= size 3) (size3-vext) (raise :illegal))
       (let ((dd (dn-of vd d)) (nn (dn-of vn n)) (c (fp-std)))
         (neon-sized (1 2)
           (let ((s (if (= esize 16)
                        (el 16 (dreg (logand vm 7)) (logior (ash m 1) (bit-at vm 3)))
                        (el esize (dreg vm) m))))
             (neon-map3 esize (dd nn dd) (x y z)
               (if (= f 1)
                   ,(if mla
                        '(let ((p (fp fp-mul :f32 c x s))) (fp fp-add :f32 c z (if (= op 0) p (fneg :f32 p))))
                        '(fp fp-mul :f32 c x s))
                   ,(if mla
                        '(if (= op 0) (+ z (* x s)) (- z (* x s)))
                        '(* x s)))))))))
(defvfp (vmul-s-a1 vmul-s-t1) (neon-by-scalar nil))
(defvfp (vmla-s-a1 vmla-s-t1) (neon-by-scalar t))
