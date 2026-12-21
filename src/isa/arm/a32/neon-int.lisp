;;;; neon-int.lisp - Advanced SIMD integer data processing: three registers of one length, of different lengths, by scalar, two registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As vfp.lisp: [instrs32]'s decode functions on execute macros, an A32 and
;;;; a T32 encoding each (DEFVFP), in neon.lisp's vocabulary. Elements are
;;;; read as integers, signed or unsigned by U (INT-OF); a saturation sets
;;;; FPSCR.QC (SATQ). The 64-bit elements' sums and the doubling multiplies'
;;;; products are kept within 64 bits: a 64-bit saturating add or subtract
;;;; tests the carry or the overflow (core's CARRY-OUT, ADD-OVERFLOW ...)
;;;; instead of forming the 65-bit sum, and a doubling product of two least
;;;; values, the only one that does not fit, saturates on its own test.
;;;;
;;;; Not here: the floating-point and by-scalar multiply-accumulate forms that
;;;; have an F bit (neon-fp.lisp), the shifts (neon-sh.lisp), the loads,
;;;; stores, permutations and immediates (neon-mem.lisp, neon-perm.lisp).
;;;; VMULL.P64 is the :crypto feature's (the a57's).

(in-package :isa.a32)

;;; ---- the operands ---------------------------------------------------------------------

;; three registers of one length: Q 1 with an odd register UNDEFINED; DD NN
;; MM the D numbers; BODY per size listed
(defmacro neon-3same ((&rest sizes) &body body)
  `(if (q-odd-p vd vn vm)
       (raise :illegal)
       (let ((dd (dn-of vd d)) (nn (dn-of vn n)) (mm (dn-of vm m)))
         (neon-sized ,sizes ,@body))))

;; two registers (misc): Vd, Vm
(defmacro neon-2misc ((&rest sizes) &body body)
  `(if (q-odd-p vd vm)
       (raise :illegal)
       (let ((dd (dn-of vd d)) (mm (dn-of vm m)))
         (neon-sized ,sizes ,@body))))

;; Q[n] as a 128-bit value from its first D number N (even), and the write of one
(defmacro dpair (n) (let ((g (gensym "N"))) `(let ((,g ,n)) (logior (ash (dreg (+ ,g 1)) 64) (dreg ,g)))))
(defmacro set-dpair (n v) `(set-qreg ,n ,v))

;; three registers of different lengths: a Q destination (Vd even, else
;; UNDEFINED; W: a Q first operand too, Vn even); size 11 is VEXT's, which
;; fixes fewer bits (neon.lisp, SIZE3-VEXT)
(defmacro neon-3long ((&key wide) &body body)
  `(if (or (= size 3) (= (logand vd 1) 1) ,@(when wide '((and (= op 1) (= (logand vn 1) 1)))))
       (if (= size 3) (size3-vext) (raise :illegal))
       (let ((dd (dn-of vd d)) (nn (dn-of vn n)) (mm (dn-of vm m)))
         (neon-sized (0 1 2) ,@body))))

;; a D destination from Q operands: Vn and Vm even
(defmacro neon-3narrow (&body body)
  `(if (or (= size 3) (= (logand vn 1) 1) (= (logand vm 1) 1))
       (if (= size 3) (size3-vext) (raise :illegal))
       (let ((dd (dn-of vd d)) (nn (dn-of vn n)) (mm (dn-of vm m)))
         (neon-sized (0 1 2) ,@body))))

;; the scalar of a by-scalar form: size 01, D[Vm<2:0>][M:Vm<3>] of 16
;; bits; size 10, D[Vm][M] of 32; others UNDEFINED. BODY with ESIZE and
;; SC (the scalar's bits)
(defmacro with-scalar (&body body)
  `(neon-sized (1 2)
     (let ((sc (if (= esize 16)
                   (el 16 (dreg (logand vm 7)) (logior (ash m 1) (bit-at vm 3)))
                   (el 32 (dreg vm) m))))
       ,@body)))

;; (long-lanes esize (i) expr): a 128-bit value whose 2*ESIZE-bit element i is EXPR
(defmacro long-lanes (esize (i) expr) `(vlanes-le ,(* 2 esize) ,(floor 64 esize) (,i) ,expr))
;; (pair-lanes esize (i) expr): a D value whose 2*ESIZE-bit element i is EXPR
(defmacro pair-lanes (esize (i) expr) `(vlanes-le ,(* 2 esize) ,(floor 32 esize) (,i) ,expr))

;; the carry-less product of the 64-bit A and B: its low and its high 64 bits
(defmacro clmul64-lo (a b)
  `(logxor ,@(loop for k below 64 collect `(if (= (bit-at ,b ,k) 1) (wrap 64 (ash ,a ,k)) 0))))
(defmacro clmul64-hi (a b)
  `(logxor ,@(loop for k from 1 below 64 collect `(if (= (bit-at ,b ,k) 1) (ash ,a ,(- k 64)) 0))))

;;; ---- element operations -----------------------------------------------------------

(defmacro ones-of (esize) (- (ash 1 esize) 1))
(defmacro min-of (esize) (- (ash 1 (- esize 1))))
(defmacro max-of (esize) (- (ash 1 (- esize 1)) 1))

;; VQADD, VQSUB of two ESIZE-bit elements, U unsigned
(defmacro qadd (esize x y u &key sub)
  (if (< esize 64)
      `(satq ,esize (,(if sub '- '+) (int-of ,esize ,x ,u) (int-of ,esize ,y ,u)) ,u)
      (let ((a (gensym "A")) (b (gensym "B")))
        `(let ((,a ,x) (,b ,y))
           (if (= ,u 1)
               ,(if sub
                    `(if (< ,a ,b) (progn (set-qc) 0) (- ,a ,b))
                    `(if (= (carry-out 64 ,a ,b) 1) (progn (set-qc) #xFFFFFFFFFFFFFFFF) (wrap 64 (+ ,a ,b))))
               (if (= ,(if sub `(sub-overflow 64 ,a ,b) `(add-overflow 64 ,a ,b)) 1)
                   (progn (set-qc) (if (= (bit-at ,a 63) 1) #x8000000000000000 #x7FFFFFFFFFFFFFFF))
                   (wrap 64 (,(if sub '- '+) ,a ,b))))))))

;; polynomial multiplication over {0,1} of the 8-bit A and B: a 16-bit product
(defmacro pmul8 (a b)
  (let ((x (gensym "A")) (y (gensym "B")))
    `(let ((,x ,a) (,y ,b))
       (logxor ,@(loop for k below 8 collect `(if (= (bit-at ,y ,k) 1) (ash ,x ,k) 0))))))

;; 2 * A * B of two signed ESIZE-bit values, saturated to 2 * ESIZE bits
;; (QC): only the least value squared does not fit
(defmacro qdmull (esize a b)
  (let ((x (gensym "A")) (y (gensym "B")))
    `(let ((,x ,a) (,y ,b))
       (if (and (= ,x (min-of ,esize)) (= ,y (min-of ,esize)))
           (progn (set-qc) (max-of ,(* 2 esize)))
           (* 2 ,x ,y)))))

;; VQDMULH, VQRDMULH: the high half of 2 * A * B (+ 2^(esize-1) where ROUND), saturated
(defmacro qdmulh (esize a b round)
  (let ((x (gensym "A")) (y (gensym "B")))
    `(let ((,x ,a) (,y ,b))
       (if (and (= ,x (min-of ,esize)) (= ,y (min-of ,esize)))
           (progn (set-qc) (max-of ,esize))
           (ash (+ (* 2 ,x ,y) ,(if round (ash 1 (- esize 1)) 0)) ,(- esize))))))

;; a signed 2*ESIZE-bit A plus or minus B, saturated (QC): 64 bits by overflow
(defmacro qacc (w a b &key sub)
  (if (< w 64)
      `(ssatq ,w (,(if sub '- '+) ,a ,b))
      (let ((x (gensym "A")) (y (gensym "B")))
        `(let ((,x (wrap 64 ,a)) (,y (wrap 64 ,b)))
           (if (= ,(if sub `(sub-overflow 64 ,x ,y) `(add-overflow 64 ,x ,y)) 1)
               (progn (set-qc) (if (= (bit-at ,x 63) 1) #x8000000000000000 #x7FFFFFFFFFFFFFFF))
               (wrap 64 (,(if sub '- '+) ,x ,y)))))))

;;; ---- three registers of the same length ----------------------------------------------
;; VADD, VSUB ([instrs32] VADD_i_Op_A, VSUB_i_Op_A)
(defvfp (vadd-i-a1 vadd-i-t1) (neon-3same (0 1 2 3) (neon-map3 esize (dd nn mm) (x y z) (+ x y))))
(defvfp (vsub-i-a1 vsub-i-t1) (neon-3same (0 1 2 3) (neon-map3 esize (dd nn mm) (x y z) (- x y))))

;; VAND, VBIC, VORR, VORN, VEOR, VBSL, VBIT, VBIF ([instrs32] VAND_r_Op_A ...): on whole D registers
(defmacro neon-bitwise (expr)
  `(if (q-odd-p vd vn vm)
       (raise :illegal)
       (let ((dd (dn-of vd d)) (nn (dn-of vn n)) (mm (dn-of vm m)))
         (dotimes (r (+ q 1))
           (let ((x (dreg (+ nn r))) (y (dreg (+ mm r))) (z (dreg (+ dd r))))
             (declare (ignorable z))
             (set-dreg (+ dd r) (wrap 64 ,expr)))))))
(defvfp (vand-r-a1 vand-r-t1) (neon-bitwise (logand x y)))
(defvfp (vbic-r-a1 vbic-r-t1) (neon-bitwise (logand x (lognot y))))
(defvfp (vorr-r-a1 vorr-r-t1) (neon-bitwise (logior x y)))
(defvfp (vorn-r-a1 vorn-r-t1) (neon-bitwise (logior x (lognot y))))
(defvfp (veor-a1 veor-t1) (neon-bitwise (logxor x y)))
;; op 01 VBSL (Vd selects), 10 VBIT (Vm inserts where set), 11 VBIF (where clear); 00 is VEOR's
(defvfp (vbif-a1 vbif-t1)
  (neon-bitwise (case op
                  (1 (logior (logand z x) (logand (lognot z) y)))
                  (2 (logior (logand y x) (logand (lognot y) z)))
                  (t (logior (logand (lognot y) x) (logand y z))))))

;; VHADD, VHSUB (op 1), VRHADD: halved, rounded for VRHADD
(defvfp (vhadd-a1 vhadd-t1)
  (neon-3same (0 1 2)
    (neon-map3 esize (dd nn mm) (x y z)
      (ash (if (= op 0) (+ (int-of esize x u) (int-of esize y u)) (- (int-of esize x u) (int-of esize y u))) -1))))
(defvfp (vrhadd-a1 vrhadd-t1)
  (neon-3same (0 1 2) (neon-map3 esize (dd nn mm) (x y z) (ash (+ (int-of esize x u) (int-of esize y u) 1) -1))))
;; VQADD, VQSUB
(defvfp (vqadd-a1 vqadd-t1) (neon-3same (0 1 2 3) (neon-map3 esize (dd nn mm) (x y z) (qadd esize x y u))))
(defvfp (vqsub-a1 vqsub-t1) (neon-3same (0 1 2 3) (neon-map3 esize (dd nn mm) (x y z) (qadd esize x y u :sub t))))

;; VCEQ, VCGE, VCGT, VTST (integer): all ones where it holds
(defvfp (vceq-r-a1 vceq-r-t1) (neon-3same (0 1 2) (neon-map3 esize (dd nn mm) (x y z) (mask-if esize (= x y)))))
(defvfp (vcge-r-a1 vcge-r-t1)
  (neon-3same (0 1 2) (neon-map3 esize (dd nn mm) (x y z) (mask-if esize (>= (int-of esize x u) (int-of esize y u))))))
(defvfp (vcgt-r-a1 vcgt-r-t1)
  (neon-3same (0 1 2) (neon-map3 esize (dd nn mm) (x y z) (mask-if esize (> (int-of esize x u) (int-of esize y u))))))
(defvfp (vtst-a1 vtst-t1) (neon-3same (0 1 2) (neon-map3 esize (dd nn mm) (x y z) (mask-if esize (/= (logand x y) 0)))))

;; VMAX, VMIN (op 1)
(defvfp (vmax-i-a1 vmax-i-t1)
  (neon-3same (0 1 2)
    (neon-map3 esize (dd nn mm) (x y z)
      (let ((a (int-of esize x u)) (b (int-of esize y u)))
        (if (= op 0) (if (>= a b) a b) (if (>= a b) b a))))))
;; VABD, VABA: |Vn - Vm|, accumulated
(defvfp (vabd-i-a1 vabd-i-t1)
  (neon-3same (0 1 2) (neon-map3 esize (dd nn mm) (x y z) (abs (- (int-of esize x u) (int-of esize y u))))))
(defvfp (vaba-a1 vaba-t1)
  (neon-3same (0 1 2) (neon-map3 esize (dd nn mm) (x y z) (+ z (abs (- (int-of esize x u) (int-of esize y u)))))))

;; VMUL (integer; op 1 polynomial, bytes only), VMLA, VMLS (op 1)
(defvfp (vmul-i-a1 vmul-i-t1)
  (if (and (= op 1) (/= size 0))
      (raise :illegal)
      (neon-3same (0 1 2)
        (neon-map3 esize (dd nn mm) (x y z) (if (= op 1) (pmul8 x y) (* x y))))))
(defvfp (vmla-i-a1 vmla-i-t1)
  (neon-3same (0 1 2) (neon-map3 esize (dd nn mm) (x y z) (if (= op 0) (+ z (* x y)) (- z (* x y))))))

;; VPADD, VPMAX, VPMIN (integer, D only): element e of the result from the
;; pair 2e, 2e + 1 of Vm:Vn (Vn's elements first)
(defmacro neon-pairwise (esize expr)
  (let ((half (floor 32 esize)))
    `(let* ((a (dreg nn)) (b (dreg mm)))
       (set-dreg dd (lanes ,esize (i)
                      (let* ((src (if (< i ,half) a b)) (k (* 2 (if (< i ,half) i (- i ,half))))
                             (x (el ,esize src k)) (y (el ,esize src (+ k 1))))
                        ,expr))))))
(defvfp (vpadd-i-a1 vpadd-i-t1)
  (if (= q 1) (raise :illegal) (neon-3same (0 1 2) (neon-pairwise esize (+ x y)))))
(defvfp (vpmax-i-a1 vpmax-i-t1)
  (let ((q 0))
    (neon-3same (0 1 2)
      (neon-pairwise esize (let ((a (int-of esize x u)) (b (int-of esize y u)))
                             (if (= op 0) (if (>= a b) a b) (if (>= a b) b a)))))))

;; VQDMULH, VQRDMULH (sizes 01 and 10)
(defvfp (vqdmulh-a1 vqdmulh-t1)
  (neon-3same (1 2) (neon-map3 esize (dd nn mm) (x y z) (qdmulh esize (sext esize x) (sext esize y) nil))))
(defvfp (vqrdmulh-a1 vqrdmulh-t1)
  (neon-3same (1 2) (neon-map3 esize (dd nn mm) (x y z) (qdmulh esize (sext esize x) (sext esize y) t))))

;;; ---- three registers of different lengths ----------------------------------------------
;; VADDL, VADDW (op 1: Vn a Q register), VSUBL, VSUBW: Q[d] of 2*esize elements
(defmacro neon-addl (sub)
  `(neon-3long (:wide t)
     (let ((a (if (= op 1) (dpair nn) (dreg nn))) (b (dreg mm)))
       (set-dpair dd (long-lanes esize (i)
                       (,(if sub '- '+) (if (= op 1) (int-of esize2 (el esize2 a i) u) (int-of esize (el esize a i) u))
                                         (int-of esize (el esize b i) u)))))))
(defvfp (vaddl-a1 vaddl-t1) (neon-addl nil))
(defvfp (vsubl-a1 vsubl-t1) (neon-addl t))

;; VADDHN, VSUBHN, VRADDHN, VRSUBHN: the high halves of the 2*esize sums or differences
(defmacro neon-addhn (sub round)
  `(neon-3narrow
     (let ((a (dpair nn)) (b (dpair mm)))
       (set-dreg dd (lanes esize (i)
                      (ash (+ (,(if sub '- '+) (el esize2 a i) (el esize2 b i)) ,(if round '(ash 1 (- esize 1)) 0))
                           (- esize)))))))
(defvfp (vaddhn-a1 vaddhn-t1) (neon-addhn nil nil))
(defvfp (vsubhn-a1 vsubhn-t1) (neon-addhn t nil))
(defvfp (vraddhn-a1 vraddhn-t1) (neon-addhn nil t))
(defvfp (vrsubhn-a1 vrsubhn-t1) (neon-addhn t t))

;; VABDL, VABAL, VMLAL, VMLSL (op 1), VMULL (op 1: polynomial): Q[d] from two D
(defmacro neon-long (expr)
  `(neon-3long ()
     (let ((a (dreg nn)) (b (dreg mm)) (c (dpair dd)))
       (declare (ignorable c))
       (set-dpair dd (long-lanes esize (i)
                       (let ((x (int-of esize (el esize a i) u)) (y (int-of esize (el esize b i) u))
                             (z (el esize2 c i)))
                         (declare (ignorable z))
                         ,expr))))))
(defvfp (vabd-i-a2 vabd-i-t2) (neon-long (abs (- x y))))
(defvfp (vaba-a2 vaba-t2) (neon-long (+ z (abs (- x y)))))
(defvfp (vmla-i-a2 vmla-i-t2) (neon-long (if (= op 0) (+ z (* x y)) (- z (* x y)))))
;; VMULL: op 1 with U 0 is polynomial, P8 (size 00) or P64 (size 10, :crypto); U 1 or size 01 UNDEFINED
(defvfp (vmul-i-a2 vmul-i-t2)
  (cond ((= op 0) (neon-long (* x y)))
        ((= size 3) (size3-vext))
        ((or (= u 1) (= size 1) (= (logand vd 1) 1)) (raise :illegal))
        ((= size 0)
         (let ((a (dreg (dn-of vn n))) (b (dreg (dn-of vm m))))
           (set-dpair (dn-of vd d) (long-lanes 8 (i) (pmul8 (el 8 a i) (el 8 b i))))))
        (t (feature-case
             (:crypto
              (let ((a (dreg (dn-of vn n))) (b (dreg (dn-of vm m))) (dd (dn-of vd d)))
                (set-dreg dd (clmul64-lo a b))
                (set-dreg (+ dd 1) (clmul64-hi a b))))
             (t (raise :illegal))))))

;; VQDMLAL, VQDMLSL, VQDMULL (signed; sizes 01 and 10): the doubled product
;; saturated, then accumulated with saturation
(defmacro neon-qdml (kind scalar)
  `(if (or (= size 0) (= size 3) (= (logand vd 1) 1))
       (if (= size 3) (size3-vext) (raise :illegal))
       (let ((dd (dn-of vd d)) (nn (dn-of vn n)))
         ,(let ((core `(let ((a (dreg nn)) (c (dpair dd)))
                         (declare (ignorable c))
                         (set-dpair dd (long-lanes esize (i)
                                         (let ((p (qdmull esize (sext esize (el esize a i))
                                                          (sext esize ,(if scalar 'sc '(el esize b i))))))
                                           ,(ecase kind
                                              (:mull 'p)
                                              (:mlal '(qacc esize2 (sext esize2 (el esize2 c i)) p))
                                              (:mlsl '(qacc esize2 (sext esize2 (el esize2 c i)) p :sub t)))))))))
            (if scalar
                `(with-scalar ,core)
                `(let ((b (dreg (dn-of vm m)))) (neon-sized (1 2) ,core)))))))
(defvfp (vqdmlal-a1 vqdmlal-t1) (neon-qdml :mlal nil))
(defvfp (vqdmlsl-a1 vqdmlsl-t1) (neon-qdml :mlsl nil))
(defvfp (vqdmull-a1 vqdmull-t1) (neon-qdml :mull nil))
(defvfp (vqdmlal-a2 vqdmlal-t2) (neon-qdml :mlal t))
(defvfp (vqdmlsl-a2 vqdmlsl-t2) (neon-qdml :mlsl t))
(defvfp (vqdmull-a2 vqdmull-t2) (neon-qdml :mull t))

;;; ---- by scalar (integer, long and doubling) ---------------------------------------------
;; VMLAL, VMLSL (op 1), VMULL by scalar: Q[d]; U unsigned
(defmacro neon-long-scalar (expr)
  `(if (or (= size 0) (= size 3) (= (logand vd 1) 1))
       (if (= size 3) (size3-vext) (raise :illegal))
       (let ((dd (dn-of vd d)) (nn (dn-of vn n)))
         (with-scalar
           (let ((a (dreg nn)) (c (dpair dd)) (y (int-of esize sc u)))
             (declare (ignorable c))
             (set-dpair dd (long-lanes esize (i)
                             (let ((x (int-of esize (el esize a i) u)) (z (el esize2 c i)))
                               (declare (ignorable z))
                               ,expr))))))))
(defvfp (vmla-s-a2 vmla-s-t2) (neon-long-scalar (if (= op 0) (+ z (* x y)) (- z (* x y)))))
(defvfp (vmul-s-a2 vmul-s-t2) (neon-long-scalar (* x y)))

;; VQDMULH, VQRDMULH by scalar: Q 1 with Vd or Vn odd UNDEFINED
(defmacro neon-qdmulh-scalar (round)
  `(if (or (= size 0) (= size 3) (and (= q 1) (or (= (logand vd 1) 1) (= (logand vn 1) 1))))
       (if (= size 3) (size3-vext) (raise :illegal))
       (let ((dd (dn-of vd d)) (nn (dn-of vn n)))
         (with-scalar
           (let ((y (sext esize sc)))
             (dotimes (r (+ q 1))
               (let ((a (dreg (+ nn r))))
                 (set-dreg (+ dd r) (lanes esize (i) (qdmulh esize (sext esize (el esize a i)) y ,round))))))))))
(defvfp (vqdmulh-a2 vqdmulh-t2) (neon-qdmulh-scalar nil))
(defvfp (vqrdmulh-a2 vqrdmulh-t2) (neon-qdmulh-scalar t))

;;; ---- two registers ------------------------------------------------------------------
;; VPADDL, VPADAL (op 1 unsigned): adjacent pairs added into 2*esize elements, accumulated for VPADAL
(defmacro neon-paddl (accumulate)
  `(neon-2misc (0 1 2)
     (dotimes (r (+ q 1))
       (let ((a (dreg (+ mm r))) (c (dreg (+ dd r))))
         (declare (ignorable c))
         (set-dreg (+ dd r)
                   (pair-lanes esize (i)
                     (+ ,(if accumulate '(el esize2 c i) 0)
                        (int-of esize (el esize a (* 2 i)) op) (int-of esize (el esize a (+ (* 2 i) 1)) op))))))))
(defvfp (vpaddl-a1 vpaddl-t1) (neon-paddl nil))
(defvfp (vpadal-a1 vpadal-t1) (neon-paddl t))

;; VCLS, VCLZ, VCNT (bytes), VMVN (register; size 00)
(defvfp (vcls-a1 vcls-t1) (neon-2misc (0 1 2) (neon-map2 esize (dd mm) (x z) (cls esize x))))
(defvfp (vclz-a1 vclz-t1) (neon-2misc (0 1 2) (neon-map2 esize (dd mm) (x z) (clz esize x))))
(defvfp (vcnt-a1 vcnt-t1) (neon-2misc (0) (neon-map2 esize (dd mm) (x z) (popcnt 8 x))))
(defvfp (vmvn-r-a1 vmvn-r-t1) (neon-2misc (0) (neon-map2 64 (dd mm) (x z) (lognot x))))

;; VQABS, VQNEG: signed, saturated
(defvfp (vqabs-a1 vqabs-t1) (neon-2misc (0 1 2) (neon-map2 esize (dd mm) (x z) (ssatq esize (abs (sext esize x))))))
(defvfp (vqneg-a1 vqneg-t1) (neon-2misc (0 1 2) (neon-map2 esize (dd mm) (x z) (ssatq esize (- (sext esize x))))))

;; VMOVN, VQMOVN, VQMOVUN: D[d] from the Q[m] of 2*esize elements; op 01
;; signed to unsigned, 10 signed, 11 unsigned (00 is VMOVN)
(defmacro neon-narrow (&body body)
  `(if (or (= size 3) (= (logand vm 1) 1))
       (raise :illegal)
       (let ((dd (dn-of vd d)) (a (dpair (dn-of vm m))))
         (neon-sized (0 1 2) ,@body))))
(defvfp (vmovn-a1 vmovn-t1) (neon-narrow (set-dreg dd (lanes esize (i) (el esize2 a i)))))
(defvfp (vqmovn-a1 vqmovn-t1)
  (neon-narrow
    (set-dreg dd (lanes esize (i)
                   (let ((x (int-of esize2 (el esize2 a i) (if (= op 3) 1 0))))
                     (satq esize x (bit-at op 0)))))))

;; VSHLL with the shift the element size (A2): Q[d]
(defvfp (vshll-a2 vshll-t2)
  (if (or (= size 3) (= (logand vd 1) 1))
      (raise :illegal)
      (let ((a (dreg (dn-of vm m))))
        (neon-sized (0 1 2) (set-dpair (dn-of vd d) (long-lanes esize (i) (ash (el esize a i) esize)))))))
