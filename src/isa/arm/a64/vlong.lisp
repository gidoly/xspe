;;;; vlong.lisp - A64 Advanced SIMD integer of other widths: long, wide and narrow forms (three different), by element.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As vint.lisp. A long or wide form reads the elements of one half of
;;;; its narrow sources, the top one where Q is 1 (the "2" forms: SADDL2
;;;; ...), and writes 128 bits of 2 esize-bit elements; a narrow one
;;;; (ADDHN ...) writes 64 bits to the half Q of Vd (set-narrow). The by
;;;; element forms take element index of Vm: H:L:M with Vm of 4 bits (size
;;;; 01), H:L with M:Vm (size 10). PMULL is size 00 (8 x 8 bits) or 11 (64 x
;;;; 64 bits, FEAT_PMULL, the A57's [A57TRM]).

(in-package :isa.a64)

;; (vlong esize (bindings...) expr): V[d] of 64 / ESIZE elements of 2 ESIZE
;; bits, element e EXPR; a binding (X REG :part) binds X to element e of the
;; half Q of REG at ESIZE bits, (X REG :wide) element e at 2 ESIZE bits
(defmacro vlong (esize (&rest bindings) expr)
  `(set-reg vreg rd
            (velems ,(* 2 esize) ,(floor 64 esize)
                    ,(mapcar (lambda (b) (if (eq (third b) :part)
                                             `(,(first b) ,(second b) ,esize (part ,esize))
                                             `(,(first b) ,(second b) ,(* 2 esize) 0)))
                             bindings)
                    ,expr)))
;; (vnarrow esize (bindings...) expr): the 64-bit result of 64 / ESIZE
;; elements in the half Q of V[d]; the bindings at 2 ESIZE bits
(defmacro vnarrow (esize (&rest bindings) expr)
  `(set-narrow (velems ,esize ,(floor 64 esize)
                       ,(mapcar (lambda (b) `(,(first b) ,(second b) ,(* 2 esize) 0)) bindings)
                       ,expr)))

;;; ---- three different: long and wide -------------------------------------------------------------
;; _disparate_add_sub_long, _add_sub_wide
(defmacro addl (u sub wide)
  `(vsized (0 1 2)
     (vlong esize ((x rn ,(if wide :wide :part)) (y rm :part))
       (,(if sub '- '+) ,(if wide 'x `(int-of esize x ,u)) (int-of esize y ,u)))))
(defa64 saddl-advsimd (:doc "saddl") (addl 0 nil nil))
(defa64 uaddl-advsimd (:doc "uaddl") (addl 1 nil nil))
(defa64 ssubl-advsimd (:doc "ssubl") (addl 0 t nil))
(defa64 usubl-advsimd (:doc "usubl") (addl 1 t nil))
(defa64 saddw-advsimd (:doc "saddw") (addl 0 nil t))
(defa64 uaddw-advsimd (:doc "uaddw") (addl 1 nil t))
(defa64 ssubw-advsimd (:doc "ssubw") (addl 0 t t))
(defa64 usubw-advsimd (:doc "usubw") (addl 1 t t))

;; _disparate_diff: SABDL, UABDL, SABAL, UABAL
(defmacro abdl (u acc)
  `(vsized (0 1 2)
     (vlong esize ((x rn :part) (y rm :part) (z rd :wide))
       (+ ,(if acc 'z 0) (abs (- (int-of esize x ,u) (int-of esize y ,u)))))))
(defa64 sabdl-advsimd (:doc "sabdl") (abdl 0 nil))
(defa64 uabdl-advsimd (:doc "uabdl") (abdl 1 nil))
(defa64 sabal-advsimd (:doc "sabal") (abdl 0 t))
(defa64 uabal-advsimd (:doc "uabal") (abdl 1 t))

;; _disparate_mul_accum, _mul_product: SMLAL, SMLSL, SMULL and the unsigned
(defmacro mull (u op)
  `(vsized (0 1 2)
     (vlong esize ((x rn :part) (y rm :part) (z rd :wide))
       ,(let ((p `(* (int-of esize x ,u) (int-of esize y ,u))))
          (ecase op (:mul p) (:add `(+ z ,p)) (:sub `(- z ,p)))))))
(defa64 smull-advsimd-vec (:doc "smull (vector)") (mull 0 :mul))
(defa64 umull-advsimd-vec (:doc "umull (vector)") (mull 1 :mul))
(defa64 smlal-advsimd-vec (:doc "smlal (vector)") (mull 0 :add))
(defa64 umlal-advsimd-vec (:doc "umlal (vector)") (mull 1 :add))
(defa64 smlsl-advsimd-vec (:doc "smlsl (vector)") (mull 0 :sub))
(defa64 umlsl-advsimd-vec (:doc "umlsl (vector)") (mull 1 :sub))

;; _disparate_mul_double, _dmacc: SQDMULL, SQDMLAL, SQDMLSL: the doubled
;; product saturated (QC), then the sum or difference with Vd saturated
(defmacro qdml (esize x y z op)
  (let* ((w (* 2 esize)) (p `(ssatq ,w (* 2 (sext ,esize ,x) (sext ,esize ,y)))))
    (ecase op
      (:mul p)
      (:add `(ssatq ,w (+ (sext ,w ,z) (sext ,w ,p))))
      (:sub `(ssatq ,w (- (sext ,w ,z) (sext ,w ,p)))))))
(defmacro qdml-v (op)
  `(vsized (1 2) (vlong esize ((x rn :part) (y rm :part) (z rd :wide)) (qdml esize x y z ,op))))
(defmacro qdml-s (op)
  `(ssized (1 2)
     (let ((x (el esize (vreg rn) 0)) (y (el esize (vreg rm) 0)) (z (el esize2 (vreg rd) 0)))
       (declare (ignorable z))
       (set-v rd esize2 (qdml esize x y z ,op)))))
(defa64 sqdmull-advsimd-vec (:doc "sqdmull (scalar)") (qdml-s :mul))
(defa64 sqdmull-advsimd-vec-double-simd (:doc "sqdmull (vector)") (qdml-v :mul))
(defa64 sqdmlal-advsimd-vec (:doc "sqdmlal (scalar)") (qdml-s :add))
(defa64 sqdmlal-advsimd-vec-dmacc-simd (:doc "sqdmlal (vector)") (qdml-v :add))
(defa64 sqdmlsl-advsimd-vec (:doc "sqdmlsl (scalar)") (qdml-s :sub))
(defa64 sqdmlsl-advsimd-vec-dmacc-simd (:doc "sqdmlsl (vector)") (qdml-v :sub))

;; _disparate_mul_poly: PMULL, PMULL2: size 00 the 16-bit products of the
;; bytes, size 11 the 128-bit product of the 64-bit halves
(defa64 pmull-advsimd (:doc "pmull")
  (case size
    (0 (vlong 8 ((x rn :part) (y rm :part)) (pmul-n 8 x y)))
    (3 (set-reg vreg rd (pmul-n 64 (el 64 (vreg rn) q) (el 64 (vreg rm) q))))
    (t (raise :illegal))))

;;; ---- three different: narrow ---------------------------------------------------------------------
;; _disparate_add_sub_narrow: the high half of the 2 esize-bit sum or
;; difference, rounded (+ 2^(esize - 1)) in RADDHN, RSUBHN
(defmacro addhn (sub round)
  `(vsized (0 1 2)
     (vnarrow esize ((x rn) (y rm))
       (ash (+ (,(if sub '- '+) x y) ,(if round '(ash 1 (- esize 1)) 0)) (- esize)))))
(defa64 addhn-advsimd (:doc "addhn") (addhn nil nil))
(defa64 raddhn-advsimd (:doc "raddhn") (addhn nil t))
(defa64 subhn-advsimd (:doc "subhn") (addhn t nil))
(defa64 rsubhn-advsimd (:doc "rsubhn") (addhn t t))

;;; ---- by element -----------------------------------------------------------------------------------
;; the index and the register of Vm's element
(defmacro elt-index (esize) (if (= esize 16) '(logior (ash h 2) (ash l 1) m) '(logior (ash h 1) l)))
(defmacro elt-reg (esize) (if (= esize 16) 'rm '(logior (ash m 4) rm)))
;; (with-elt esize body...): SC element index of Vm
(defmacro with-elt (esize &body body)
  `(let ((sc (el ,esize (vreg (elt-reg ,esize)) (elt-index ,esize)))) ,@body))

;; _element_mul_int, _mul_acc_int: MUL, MLA, MLS (by element)
(defmacro mul-elt (op)
  `(vsized (1 2)
     (with-elt esize
       (a64-vmap esize ((x rn) (z rd))
         ,(ecase op (:mul '(* x sc)) (:add '(+ z (* x sc))) (:sub '(- z (* x sc))))))))
(defa64 mul-advsimd-elt (:doc "mul (by element)") (mul-elt :mul))
(defa64 mla-advsimd-elt (:doc "mla (by element)") (mul-elt :add))
(defa64 mls-advsimd-elt (:doc "mls (by element)") (mul-elt :sub))

;; _element_mul_long, _mul_acc_long: SMULL, UMULL, SMLAL, ... (by element)
(defmacro mull-elt (u op)
  `(vsized (1 2)
     (with-elt esize
       (vlong esize ((x rn :part) (z rd :wide))
         ,(let ((p `(* (int-of esize x ,u) (int-of esize sc ,u))))
            (ecase op (:mul p) (:add `(+ z ,p)) (:sub `(- z ,p))))))))
(defa64 smull-advsimd-elt (:doc "smull (by element)") (mull-elt 0 :mul))
(defa64 umull-advsimd-elt (:doc "umull (by element)") (mull-elt 1 :mul))
(defa64 smlal-advsimd-elt (:doc "smlal (by element)") (mull-elt 0 :add))
(defa64 umlal-advsimd-elt (:doc "umlal (by element)") (mull-elt 1 :add))
(defa64 smlsl-advsimd-elt (:doc "smlsl (by element)") (mull-elt 0 :sub))
(defa64 umlsl-advsimd-elt (:doc "umlsl (by element)") (mull-elt 1 :sub))

;; _element_mul_double, _mul_acc_double: SQDMULL, SQDMLAL, SQDMLSL (by element)
(defmacro qdml-elt-v (op)
  `(vsized (1 2) (with-elt esize (vlong esize ((x rn :part) (z rd :wide)) (qdml esize x sc z ,op)))))
(defmacro qdml-elt-s (op)
  `(ssized (1 2)
     (with-elt esize
       (let ((x (el esize (vreg rn) 0)) (z (el esize2 (vreg rd) 0)))
         (declare (ignorable z))
         (set-v rd esize2 (qdml esize x sc z ,op))))))
(defa64 sqdmull-advsimd-elt (:doc "sqdmull (scalar, by element)") (qdml-elt-s :mul))
(defa64 sqdmull-advsimd-elt-double-simd (:doc "sqdmull (by element)") (qdml-elt-v :mul))
(defa64 sqdmlal-advsimd-elt (:doc "sqdmlal (scalar, by element)") (qdml-elt-s :add))
(defa64 sqdmlal-advsimd-elt-double-simd (:doc "sqdmlal (by element)") (qdml-elt-v :add))
(defa64 sqdmlsl-advsimd-elt (:doc "sqdmlsl (scalar, by element)") (qdml-elt-s :sub))
(defa64 sqdmlsl-advsimd-elt-double-simd (:doc "sqdmlsl (by element)") (qdml-elt-v :sub))

;; _element_mul_high: SQDMULH, SQRDMULH (by element)
(defmacro qdmulh-elt-v (round)
  `(vsized (1 2) (with-elt esize (a64-vmap esize ((x rn)) (qdmulh esize (sext esize x) (sext esize sc) ,round)))))
(defmacro qdmulh-elt-s (round)
  `(ssized (1 2)
     (with-elt esize (set-v rd esize (qdmulh esize (sext esize (el esize (vreg rn) 0)) (sext esize sc) ,round)))))
(defa64 sqdmulh-advsimd-elt (:doc "sqdmulh (scalar, by element)") (qdmulh-elt-s nil))
(defa64 sqdmulh-advsimd-elt-high-simd (:doc "sqdmulh (by element)") (qdmulh-elt-v nil))
(defa64 sqrdmulh-advsimd-elt (:doc "sqrdmulh (scalar, by element)") (qdmulh-elt-s t))
(defa64 sqrdmulh-advsimd-elt-high-simd (:doc "sqrdmulh (by element)") (qdmulh-elt-v t))

;; _element_mul_acc_high: SQRDMLAH, SQRDMLSH (by element; FEAT_RDM, model
;; feature :rdm): vint.lisp's QRDMLAH on Vm's element
(defmacro qrdmlah-elt-v (sub)
  `(vsized (1 2)
     (with-elt esize
       (a64-vmap esize ((x rn) (z rd)) (qrdmlah esize (sext esize x) (sext esize sc) (sext esize z) ,sub)))))
(defmacro qrdmlah-elt-s (sub)
  `(ssized (1 2)
     (with-elt esize
       (set-v rd esize (qrdmlah esize (sext esize (el esize (vreg rn) 0)) (sext esize sc)
                                (sext esize (el esize (vreg rd) 0)) ,sub)))))
(defa64 sqrdmlah-advsimd-elt (:doc "sqrdmlah (scalar, by element)") (:feature :rdm) (qrdmlah-elt-s nil))
(defa64 sqrdmlah-advsimd-elt-high-simd (:doc "sqrdmlah (by element)") (:feature :rdm) (qrdmlah-elt-v nil))
(defa64 sqrdmlsh-advsimd-elt (:doc "sqrdmlsh (scalar, by element)") (:feature :rdm) (qrdmlah-elt-s t))
(defa64 sqrdmlsh-advsimd-elt-high-simd (:doc "sqrdmlsh (by element)") (:feature :rdm) (qrdmlah-elt-v t))

;; _element_dotp: SDOT, UDOT (by element; FEAT_DotProd, model feature
;; :dotprod): vint.lisp's DOT4 with the 32-bit element H:L of Vm (M:Rm) for
;; every element of Vn. Size 10 only
(defmacro dot-elt (u)
  `(vsized (2) (with-elt esize (a64-vmap esize ((x rn) (z rd)) (dot4 ,u x sc z)))))
(defmacro dot-elt-mixed (ux uy)
  `(with-elt 32 (a64-vmap 32 ((x rn) (z rd)) (dot4-mixed ,ux ,uy x sc z))))
(defa64 sdot-advsimd-elt (:doc "sdot (by element)") (:feature :dotprod) (dot-elt 0))
(defa64 udot-advsimd-elt (:doc "udot (by element)") (:feature :dotprod) (dot-elt 1))
;; SUDOT: signed Vn bytes times unsigned Vm element; USDOT: unsigned times signed (FEAT_I8MM)
(defa64 sudot-advsimd-elt (:doc "sudot (by element)") (:feature :i8mm) (dot-elt-mixed 0 1))
(defa64 usdot-advsimd-elt (:doc "usdot (by element)") (:feature :i8mm) (dot-elt-mixed 1 0))
