;;;; vint.lisp - A64 Advanced SIMD integer: three same, two-register misc, across lanes, pairwise, logic.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As fpu.lisp, the Sail of gen/stubs.lisp in the normalized vocabulary,
;;;; on simd.lisp's lane maps; each instruction names its execute function
;;;; ([a64.sail] execute_aarch64_instrs_vector_...). Elements are read
;;;; unsigned and made signed with sext where the Sail takes SInt; the lane
;;;; maps keep the low esize bits of a result. A saturation sets FPSR.QC.
;;;; The scalar (sisd) forms of ADD, SUB, the compares, ABS and NEG allow
;;;; only size 11; the saturating ones every size.

(in-package :isa.a64)

;; the forms on Vn, Vm and Vd: X, Y, Z their elements
(defmacro v3 (sizes expr) `(vsized ,sizes (a64-vmap esize ((x rn) (y rm) (z rd)) ,expr)))
(defmacro s3 (sizes expr) `(ssized ,sizes (smap esize ((x rn) (y rm) (z rd)) ,expr)))
;; the forms on Vn and Vd
(defmacro v2 (sizes expr) `(vsized ,sizes (a64-vmap esize ((x rn) (z rd)) ,expr)))
(defmacro s2 (sizes expr) `(ssized ,sizes (smap esize ((x rn) (z rd)) ,expr)))

;;; ---- add, subtract, halving -------------------------------------------------------------
;; _arithmetic_binary_uniform_add_wrapping_single: ADD, SUB
(defa64 add-advsimd (:doc "add (scalar)") (s3 (3) (+ x y)))
(defa64 add-advsimd-single-simd (:doc "add (vector)") (v3 (0 1 2 3) (+ x y)))
(defa64 sub-advsimd (:doc "sub (scalar)") (s3 (3) (- x y)))
(defa64 sub-advsimd-single-simd (:doc "sub (vector)") (v3 (0 1 2 3) (- x y)))

;; _add_halving_truncating, _add_halving_rounding, _sub_int: (X + Y) >> 1,
;; (X + Y + 1) >> 1, (X - Y) >> 1 of the integers
(defa64 shadd-advsimd (:doc "shadd") (v3 (0 1 2) (ash (+ (sext esize x) (sext esize y)) -1)))
(defa64 uhadd-advsimd (:doc "uhadd") (v3 (0 1 2) (ash (+ x y) -1)))
(defa64 srhadd-advsimd (:doc "srhadd") (v3 (0 1 2) (ash (+ (sext esize x) (sext esize y) 1) -1)))
(defa64 urhadd-advsimd (:doc "urhadd") (v3 (0 1 2) (ash (+ x y 1) -1)))
(defa64 shsub-advsimd (:doc "shsub") (v3 (0 1 2) (ash (- (sext esize x) (sext esize y)) -1)))
(defa64 uhsub-advsimd (:doc "uhsub") (v3 (0 1 2) (ash (- x y) -1)))

;; _add_saturating, _sub_saturating: SatQ of the sum or difference
(defa64 sqadd-advsimd (:doc "sqadd (scalar)") (s3 (0 1 2 3) (ssatq esize (+ (sext esize x) (sext esize y)))))
(defa64 sqadd-advsimd-saturating-simd (:doc "sqadd (vector)") (v3 (0 1 2 3) (ssatq esize (+ (sext esize x) (sext esize y)))))
(defa64 uqadd-advsimd (:doc "uqadd (scalar)") (s3 (0 1 2 3) (usatq esize (+ x y))))
(defa64 uqadd-advsimd-saturating-simd (:doc "uqadd (vector)") (v3 (0 1 2 3) (usatq esize (+ x y))))
(defa64 sqsub-advsimd (:doc "sqsub (scalar)") (s3 (0 1 2 3) (ssatq esize (- (sext esize x) (sext esize y)))))
(defa64 sqsub-advsimd-saturating-simd (:doc "sqsub (vector)") (v3 (0 1 2 3) (ssatq esize (- (sext esize x) (sext esize y)))))
(defa64 uqsub-advsimd (:doc "uqsub (scalar)") (s3 (0 1 2 3) (usatq esize (- x y))))
(defa64 uqsub-advsimd-saturating-simd (:doc "uqsub (vector)") (v3 (0 1 2 3) (usatq esize (- x y))))

;; _arithmetic_unary_add_saturating: SUQADD Vd = SatQ(SInt(Vd) + UInt(Vn)),
;; USQADD Vd = SatQ(UInt(Vd) + SInt(Vn), unsigned)
(defa64 suqadd-advsimd (:doc "suqadd (scalar)") (s2 (0 1 2 3) (ssatq esize (+ (sext esize z) x))))
(defa64 suqadd-advsimd-saturating-simd (:doc "suqadd (vector)") (v2 (0 1 2 3) (ssatq esize (+ (sext esize z) x))))
(defa64 usqadd-advsimd (:doc "usqadd (scalar)") (s2 (0 1 2 3) (usatq esize (+ z (sext esize x)))))
(defa64 usqadd-advsimd-saturating-simd (:doc "usqadd (vector)") (v2 (0 1 2 3) (usatq esize (+ z (sext esize x)))))

;;; ---- compares ------------------------------------------------------------------------------
;; _cmp_int, _cmp_bitwise: all ones where the test holds
(defa64 cmgt-advsimd-reg (:doc "cmgt-advsimd-reg (scalar)") (s3 (3) (mask-if esize (> (sext esize x) (sext esize y)))))
(defa64 cmgt-advsimd-reg-int-simd (:doc "cmgt-advsimd-reg (vector)") (v3 (0 1 2 3) (mask-if esize (> (sext esize x) (sext esize y)))))
(defa64 cmge-advsimd-reg (:doc "cmge-advsimd-reg (scalar)") (s3 (3) (mask-if esize (>= (sext esize x) (sext esize y)))))
(defa64 cmge-advsimd-reg-int-simd (:doc "cmge-advsimd-reg (vector)") (v3 (0 1 2 3) (mask-if esize (>= (sext esize x) (sext esize y)))))
(defa64 cmhi-advsimd (:doc "cmhi-advsimd (scalar)") (s3 (3) (mask-if esize (> x y))))
(defa64 cmhi-advsimd-int-simd (:doc "cmhi-advsimd (vector)") (v3 (0 1 2 3) (mask-if esize (> x y))))
(defa64 cmhs-advsimd (:doc "cmhs-advsimd (scalar)") (s3 (3) (mask-if esize (>= x y))))
(defa64 cmhs-advsimd-int-simd (:doc "cmhs-advsimd (vector)") (v3 (0 1 2 3) (mask-if esize (>= x y))))
(defa64 cmeq-advsimd-reg (:doc "cmeq-advsimd-reg (scalar)") (s3 (3) (mask-if esize (= x y))))
(defa64 cmeq-advsimd-reg-bitwise-simd (:doc "cmeq-advsimd-reg (vector)") (v3 (0 1 2 3) (mask-if esize (= x y))))
(defa64 cmtst-advsimd (:doc "cmtst-advsimd (scalar)") (s3 (3) (mask-if esize (/= (logand x y) 0))))
(defa64 cmtst-advsimd-bitwise-simd (:doc "cmtst-advsimd (vector)") (v3 (0 1 2 3) (mask-if esize (/= (logand x y) 0))))

;; _unary_cmp_int_bulk, _lessthan: against zero
(defa64 cmgt-advsimd-zero (:doc "cmgt-advsimd-zero (scalar, zero)") (s2 (3) (mask-if esize (> (sext esize x) 0))))
(defa64 cmgt-advsimd-zero-bulk-simd (:doc "cmgt-advsimd-zero (vector, zero)") (v2 (0 1 2 3) (mask-if esize (> (sext esize x) 0))))
(defa64 cmge-advsimd-zero (:doc "cmge-advsimd-zero (scalar, zero)") (s2 (3) (mask-if esize (>= (sext esize x) 0))))
(defa64 cmge-advsimd-zero-bulk-simd (:doc "cmge-advsimd-zero (vector, zero)") (v2 (0 1 2 3) (mask-if esize (>= (sext esize x) 0))))
(defa64 cmeq-advsimd-zero (:doc "cmeq-advsimd-zero (scalar, zero)") (s2 (3) (mask-if esize (= x 0))))
(defa64 cmeq-advsimd-zero-bulk-simd (:doc "cmeq-advsimd-zero (vector, zero)") (v2 (0 1 2 3) (mask-if esize (= x 0))))
(defa64 cmle-advsimd (:doc "cmle-advsimd (scalar, zero)") (s2 (3) (mask-if esize (<= (sext esize x) 0))))
(defa64 cmle-advsimd-bulk-simd (:doc "cmle-advsimd (vector, zero)") (v2 (0 1 2 3) (mask-if esize (<= (sext esize x) 0))))
(defa64 cmlt-advsimd (:doc "cmlt-advsimd (scalar, zero)") (s2 (3) (mask-if esize (< (sext esize x) 0))))
(defa64 cmlt-advsimd-lessthan-simd (:doc "cmlt-advsimd (vector, zero)") (v2 (0 1 2 3) (mask-if esize (< (sext esize x) 0))))

;;; ---- maximum, minimum, absolute difference ------------------------------------------------------
;; _max_min_single, _diff
(defa64 smax-advsimd (:doc "smax") (v3 (0 1 2) (max (sext esize x) (sext esize y))))
(defa64 smin-advsimd (:doc "smin") (v3 (0 1 2) (min (sext esize x) (sext esize y))))
(defa64 umax-advsimd (:doc "umax") (v3 (0 1 2) (max x y)))
(defa64 umin-advsimd (:doc "umin") (v3 (0 1 2) (min x y)))
(defa64 sabd-advsimd (:doc "sabd") (v3 (0 1 2) (abs (- (sext esize x) (sext esize y)))))
(defa64 uabd-advsimd (:doc "uabd") (v3 (0 1 2) (abs (- x y))))
(defa64 saba-advsimd (:doc "saba") (v3 (0 1 2) (+ z (abs (- (sext esize x) (sext esize y))))))
(defa64 uaba-advsimd (:doc "uaba") (v3 (0 1 2) (+ z (abs (- x y)))))

;;; ---- multiply ---------------------------------------------------------------------------------
;; _mul_int_accum, _mul_int_product: the low esize bits; PMUL size 00 only,
;; the polynomial product's low 8 bits
(defa64 mla-advsimd-vec (:doc "mla (vector)") (v3 (0 1 2) (+ z (* x y))))
(defa64 mls-advsimd-vec (:doc "mls (vector)") (v3 (0 1 2) (- z (* x y))))
(defa64 mul-advsimd-vec (:doc "mul (vector)") (v3 (0 1 2) (* x y)))

;; polynomial multiplication over {0,1} of A and B of N bits: 2N - 1 bits
(defmacro pmul-n (n a b)
  (let ((x (gensym "A")) (y (gensym "B")))
    `(let ((,x ,a) (,y ,b))
       (logxor ,@(loop for k below n collect `(if (= (bit-at ,y ,k) 1) (ash ,x ,k) 0))))))
(defa64 pmul-advsimd (:doc "pmul") (v3 (0) (pmul-n 8 x y)))

;; _mul_int_doubling: SQDMULH, SQRDMULH: the high half of 2 X Y (+ 2^(esize
;; - 1) where rounding), saturated: only the least value squared overflows
(defmacro qdmulh (esize a b round)
  `(ssatq ,esize (ash (+ (* 2 ,a ,b) ,(if round (ash 1 (- esize 1)) 0)) ,(- esize))))
(defa64 sqdmulh-advsimd-vec (:doc "sqdmulh (scalar)") (s3 (1 2) (qdmulh esize (sext esize x) (sext esize y) nil)))
(defa64 sqdmulh-advsimd-vec-doubling-simd (:doc "sqdmulh (vector)") (v3 (1 2) (qdmulh esize (sext esize x) (sext esize y) nil)))
(defa64 sqrdmulh-advsimd-vec (:doc "sqrdmulh (scalar)") (s3 (1 2) (qdmulh esize (sext esize x) (sext esize y) t)))
(defa64 sqrdmulh-advsimd-vec-doubling-simd (:doc "sqrdmulh (vector)") (v3 (1 2) (qdmulh esize (sext esize x) (sext esize y) t)))

;; _mul_int_doubling_accum: SQRDMLAH, SQRDMLSH (FEAT_RDM, ARMv8.1; model
;; feature :rdm, the a78c model's): Vd's element C as the high half, plus or
;; minus 2 A B, then the high half rounded (+ 2^(esize - 1)) and saturated.
;; Sizes 01 and 10 only. The sum is exact before the round, as the Sail's
;; integers are: 2 esize + 2 bits
(defmacro qrdmlah (esize a b c sub)
  `(ssatq ,esize (ash (+ (,(if sub '- '+) (ash ,c ,esize) (* 2 ,a ,b)) ,(ash 1 (- esize 1))) ,(- esize))))
(defa64 sqrdmlah-advsimd-vec (:doc "sqrdmlah (scalar)") (:feature :rdm)
  (s3 (1 2) (qrdmlah esize (sext esize x) (sext esize y) (sext esize z) nil)))
(defa64 sqrdmlah-advsimd-vec-accum-simd (:doc "sqrdmlah (vector)") (:feature :rdm)
  (v3 (1 2) (qrdmlah esize (sext esize x) (sext esize y) (sext esize z) nil)))
(defa64 sqrdmlsh-advsimd-vec (:doc "sqrdmlsh (scalar)") (:feature :rdm)
  (s3 (1 2) (qrdmlah esize (sext esize x) (sext esize y) (sext esize z) t)))
(defa64 sqrdmlsh-advsimd-vec-accum-simd (:doc "sqrdmlsh (vector)") (:feature :rdm)
  (v3 (1 2) (qrdmlah esize (sext esize x) (sext esize y) (sext esize z) t)))

;; _mul_int_dotp: SDOT, UDOT (FEAT_DotProd, ARMv8.2; model feature :dotprod,
;; the a78c model's): each 32-bit element of Vd plus the four products of the
;; bytes of the same element of Vn and Vm, signed (U 0) or unsigned (U 1),
;; modulo 2^32. Size 10 only
(defmacro dot4-mixed (ux uy x y z)
  `(+ ,z ,@(loop for i below 4
                 collect `(* (int-of 8 (bit-field ,x ,(* 8 i) 8) ,ux)
                             (int-of 8 (bit-field ,y ,(* 8 i) 8) ,uy)))))
(defmacro dot4 (u x y z) `(dot4-mixed ,u ,u ,x ,y ,z))
(defa64 sdot-advsimd-vec (:doc "sdot (vector)") (:feature :dotprod) (v3 (2) (dot4 0 x y z)))
(defa64 udot-advsimd-vec (:doc "udot (vector)") (:feature :dotprod) (v3 (2) (dot4 1 x y z)))
;; USDOT: unsigned Vn bytes times signed Vm bytes (FEAT_I8MM); no size field, the 32-bit lane fixed
(defa64 usdot-advsimd-vec (:doc "usdot (vector)") (:feature :i8mm)
  (a64-vmap 32 ((x rn) (y rm) (z rd)) (dot4-mixed 1 0 x y z)))

;;; ---- pairwise ---------------------------------------------------------------------------------
;; element K of the concatenation Vm:Vn at the datasize, A and B the values
;; of Vn and Vm, ELEMENTS their elements
(defmacro concat-el (esize a b k)
  (let ((j (gensym "K")) (n (gensym "N")))
    `(let ((,j ,k) (,n (* (+ q 1) ,(floor 64 esize))))
       (if (< ,j ,n) (el ,esize ,a ,j) (el ,esize ,b (- ,j ,n))))))
;; (vpair esize (x y) expr): element e of Vd EXPR of the pair X, Y: elements
;; 2e and 2e + 1 of Vm:Vn. The lane count is constant in each Q branch so
;; symexec / perm-lane-gather-hoist see static lane gathers (no Q inside VMAP).
(defmacro vpair (esize (x y) expr)
  (let* ((n (floor 64 esize))
         (at (lambda (count)
               `(vlanes-le ,esize ,count (e)
                  (let ((,x (if (< (* 2 e) ,count) (el ,esize a (* 2 e)) (el ,esize b (- (* 2 e) ,count))))
                        (,y (if (< (+ (* 2 e) 1) ,count) (el ,esize a (+ (* 2 e) 1)) (el ,esize b (- (+ (* 2 e) 1) ,count)))))
                    (declare (ignorable ,x ,y))
                    (wrap ,esize ,expr))))))
    `(let ((a (vreg rn)) (b (vreg rm)))
       (set-reg vreg rd (if (= q 1) ,(funcall at (* 2 n)) ,(funcall at n))))))
;; _add_wrapping_pair, _max_min_pair
(defa64 addp-advsimd-vec (:doc "addp (vector)") (vsized (0 1 2 3) (vpair esize (x y) (+ x y))))
(defa64 smaxp-advsimd (:doc "smaxp") (vsized (0 1 2) (vpair esize (x y) (max (sext esize x) (sext esize y)))))
(defa64 sminp-advsimd (:doc "sminp") (vsized (0 1 2) (vpair esize (x y) (min (sext esize x) (sext esize y)))))
(defa64 umaxp-advsimd (:doc "umaxp") (vsized (0 1 2) (vpair esize (x y) (max x y))))
(defa64 uminp-advsimd (:doc "uminp") (vsized (0 1 2) (vpair esize (x y) (min x y))))
;; _reduce_add_sisd: ADDP (scalar), size 11 only: D[d] = Vn<63:0> + Vn<127:64>
(defa64 addp-advsimd-pair (:doc "addp (scalar)")
  (if (= size 3) (let ((a (vreg rn))) (set-v rd 64 (+ (el 64 a 0) (el 64 a 1)))) (raise :illegal)))

;; _unary_add_pairwise: SADDLP, UADDLP, SADALP, UADALP: element e of
;; 2 esize bits the sum of elements 2e and 2e + 1 (plus Vd's element)
(defmacro addlp (u acc)
  `(vsized (0 1 2)
     (a64-vmap esize2 ((a rn :raw) (z rd))
       (+ ,(if acc 'z 0) (int-of esize (el esize a (* 2 e)) ,u) (int-of esize (el esize a (+ (* 2 e) 1)) ,u)))))
(defa64 saddlp-advsimd (:doc "saddlp") (addlp 0 nil))
(defa64 uaddlp-advsimd (:doc "uaddlp") (addlp 1 nil))
(defa64 sadalp-advsimd (:doc "sadalp") (addlp 0 t))
(defa64 uadalp-advsimd (:doc "uadalp") (addlp 1 t))

;;; ---- across lanes -------------------------------------------------------------------------------
;; _reduce_add_simd, _reduce_add_long, _reduce_int_max: the elements of Vn
;; at the datasize; size 10 with Q 0 (two elements) and size 11 reserved.
;; The result at esize (ADDV, the maximum and minimum) or 2 esize bits
(defmacro reduce-loop (esize w op u)
  `(let* ((a (vreg rn)) (n (* (+ q 1) ,(floor 64 esize))) (acc (int-of ,esize (el ,esize a 0) ,u)))
     (dotimes (k (- n 1)) (setq acc (,op acc (int-of ,esize (el ,esize a (+ k 1)) ,u))))
     (set-v rd ,w acc)))
(defmacro reduce-body (op u long)
  `(if (and (= size 2) (= q 0))
       (raise :illegal)
       (ssized (0 1 2) (reduce-loop esize ,(if long 'esize2 'esize) ,op ,u))))
(defa64 addv-advsimd (:doc "addv") (reduce-body + 1 nil))
(defa64 saddlv-advsimd (:doc "saddlv") (reduce-body + 0 t))
(defa64 uaddlv-advsimd (:doc "uaddlv") (reduce-body + 1 t))
(defa64 smaxv-advsimd (:doc "smaxv") (reduce-body max 0 nil))
(defa64 sminv-advsimd (:doc "sminv") (reduce-body min 0 nil))
(defa64 umaxv-advsimd (:doc "umaxv") (reduce-body max 1 nil))
(defa64 uminv-advsimd (:doc "uminv") (reduce-body min 1 nil))

;;; ---- one source -----------------------------------------------------------------------------------
;; _diff_neg_int, _diff_neg_sat: ABS, NEG (scalar: size 11 only), SQABS,
;; SQNEG
(defa64 abs-advsimd (:doc "abs (scalar)") (s2 (3) (abs (sext esize x))))
(defa64 abs-advsimd-int-simd (:doc "abs (vector)") (v2 (0 1 2 3) (abs (sext esize x))))
(defa64 neg-advsimd (:doc "neg (scalar)") (s2 (3) (- (sext esize x))))
(defa64 neg-advsimd-int-simd (:doc "neg (vector)") (v2 (0 1 2 3) (- (sext esize x))))
(defa64 sqabs-advsimd (:doc "sqabs (scalar)") (s2 (0 1 2 3) (ssatq esize (abs (sext esize x)))))
(defa64 sqabs-advsimd-sat-simd (:doc "sqabs (vector)") (v2 (0 1 2 3) (ssatq esize (abs (sext esize x)))))
(defa64 sqneg-advsimd (:doc "sqneg (scalar)") (s2 (0 1 2 3) (ssatq esize (- (sext esize x)))))
(defa64 sqneg-advsimd-sat-simd (:doc "sqneg (vector)") (v2 (0 1 2 3) (ssatq esize (- (sext esize x)))))

;; _unary_clsz, _cnt, _not, _rbit
(defa64 cls-advsimd (:doc "cls (vector)") (v2 (0 1 2) (cls esize x)))
(defa64 clz-advsimd (:doc "clz (vector)") (v2 (0 1 2) (clz esize x)))
(defa64 cnt-advsimd (:doc "cnt") (v2 (0) (popcnt 8 x)))
(defa64 not-advsimd (:doc "not") (a64-vmap 8 ((x rn)) (lognot x)))
(defa64 rbit-advsimd (:doc "rbit (vector)") (a64-vmap 8 ((x rn)) (bitrev 8 x)))

;; _unary_rev: REV16, REV32, REV64: the elements of each container of C bits
;; in reverse order: element e from element e XOR (C / esize - 1)
(defmacro rev-body (c sizes)
  `(vsized ,sizes (a64-vmap esize ((a rn :raw)) (el esize a (logxor e (- (floor ,c esize) 1))))))
(defa64 rev16-advsimd (:doc "rev16 (vector)") (rev-body 16 (0)))
(defa64 rev32-advsimd (:doc "rev32 (vector)") (rev-body 32 (0 1)))
(defa64 rev64-advsimd (:doc "rev64") (rev-body 64 (0 1 2)))

;; _unary_special_recip_int, _sqrt_est_int: URECPE, URSQRTE, sz 0 only
(defa64 urecpe-advsimd (:doc "urecpe") (if (= sz 0) (a64-vmap 32 ((x rn)) (urecpe x)) (raise :illegal)))
(defa64 ursqrte-advsimd (:doc "ursqrte") (if (= sz 0) (a64-vmap 32 ((x rn)) (ursqrte x)) (raise :illegal)))

;;; ---- logic --------------------------------------------------------------------------------------
;; _logical_and_orr, _logical_bsl_eor: on the whole datasize
(defmacro vlogic (expr) `(a64-vmap 64 ((x rn) (y rm) (z rd)) ,expr))
(defa64 and-advsimd (:doc "and (vector)") (vlogic (logand x y)))
(defa64 bic-advsimd-reg (:doc "bic (vector, register)") (vlogic (logand x (lognot y))))
(defa64 orr-advsimd-reg (:doc "orr (vector, register)") (vlogic (logior x y)))
(defa64 orn-advsimd (:doc "orn (vector)") (vlogic (logior x (lognot y))))
(defa64 eor-advsimd (:doc "eor (vector)") (vlogic (logxor x y)))
;; BSL: Vm EOR ((Vm EOR Vn) AND Vd); BIT: Vd EOR ((Vd EOR Vn) AND Vm); BIF:
;; Vd EOR ((Vd EOR Vn) AND NOT Vm)
(defa64 bsl-advsimd (:doc "bsl") (vlogic (logxor y (logand (logxor y x) z))))
(defa64 bit-advsimd (:doc "bit") (vlogic (logxor z (logand (logxor z x) y))))
(defa64 bif-advsimd (:doc "bif") (vlogic (logxor z (logand (logxor z x) (lognot y)))))
