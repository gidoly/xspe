;;;; cond.lisp - A64 conditional select and conditional compare, written by hand from the stubs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As int.lisp: the Sail of gen/stubs.lisp (a64.sail) in the normalized
;;;; vocabulary, DEFA64W the two widths of a body.

(in-package :isa.a64)

;; ConditionHolds(cond) (Arm ARM J1.1.3): cond<3:1> picks a test of NZCV,
;; cond<0> negates it, except for 1111 (always)
(defmacro condition-holds (cond)
  (let ((c (gensym "C")) (r (gensym "R")))
    `(let* ((,c ,cond)
            (,r (case (ash ,c -1)
                  (0 (reg-field nzcv z))
                  (1 (reg-field nzcv c))
                  (2 (reg-field nzcv n))
                  (3 (reg-field nzcv v))
                  (4 (logand (reg-field nzcv c) (- 1 (reg-field nzcv z))))
                  (5 (b2i (= (reg-field nzcv n) (reg-field nzcv v))))
                  (6 (logand (b2i (= (reg-field nzcv n) (reg-field nzcv v))) (- 1 (reg-field nzcv z))))
                  (t 1))))
       (if (and (= (bit-at ,c 0) 1) (/= ,c 15)) (- 1 ,r) ,r))))

;;; ---- CSEL, CSINC, CSINV, CSNEG ([a64.sail] execute_..._conditional_select) --------
;; Rn where the condition holds, else Rm, inverted (CSINV, CSNEG) and plus
;; one (CSINC, CSNEG); register 31 the zero register (CSET, CINC ... are these)
(defmacro csel-body (w inv inc)
  `(set-x rd ,w (if (= (condition-holds cond) 1)
                    (xreg rn ,w)
                    (let ((m ,(if inv `(wrap ,w (lognot (xreg rm ,w))) `(xreg rm ,w))))
                      ,(if inc `(wrap ,w (+ m 1)) 'm)))))

(defa64w csel (w) (csel-body w nil nil))
(defa64w csinc (w) (csel-body w nil t))
(defa64w csinv (w) (csel-body w t nil))
(defa64w csneg (w) (csel-body w t t))

;;; ---- CCMP, CCMN (register, immediate) ([a64.sail] execute_..._conditional_compare) --
;; where the condition holds, NZCV is AddWithCarry's of Rn and Rm (or imm5),
;; subtracted for CCMP; else the encoding's nzcv
(defmacro ccmp-body (w sub b-form)
  `(if (= (condition-holds cond) 1)
       (let* ((a (xreg rn ,w))
              (m ,b-form)
              (b ,(if sub `(wrap ,w (lognot m)) 'm))
              (cin ,(if sub 1 0))
              (r (wrap ,w (+ a b cin))))
         (set-nzcv-add ,w r a b cin))
       (set-reg nzcv nzcv)))

(defa64w ccmp-reg (w) (ccmp-body w t (xreg rm w)))
(defa64w ccmn-reg (w) (ccmp-body w nil (xreg rm w)))
(defa64w ccmp-imm (w) (ccmp-body w t imm5))
(defa64w ccmn-imm (w) (ccmp-body w nil imm5))

;;; ---- the flag manipulation of FEAT_FlagM (ARMv8.4; model feature :flagm, the a78c model's) ----
;; ([a64.sail] execute_aarch64_instrs_integer_flags_cfinv, _rmif, _setf.) The
;; decode clauses make them UNDEFINED without the feature, and RMIF with sf 0
;; and SETF with sf 1: the encodings fix sf, so another sf is a word no
;; encoding decodes. CFINV inverts C. RMIF: bits lsb + 3 .. lsb of Xn rotated
;; (Xn:Xn), each to the flag mask<i> selects (N 3, Z 2, C 1, V 0). SETF8,
;; SETF16 (sz): N the top bit of the byte or halfword of Wn, Z that it is 0,
;; V the top bit EOR the bit above it; C kept.
(defa64 cfinv (:doc "cfinv") (:feature :flagm)
  (set-reg-field nzcv c (- 1 (reg-field nzcv c))))

(defa64 rmif (:doc "rmif") (:feature :flagm)
  (let ((tmp (logand (rotr 64 (xreg rn 64) imm6) 15)))
    (set-reg nzcv (logior (logand (reg nzcv) (logxor mask 15)) (logand tmp mask)))))

(defa64 setf (:doc "setf8, setf16") (:feature :flagm)
  (let* ((tmp (xreg rn 32)) (msb (if (= sz 1) 15 7)))
    (set-reg-fields nzcv
                    n (bit-at tmp msb)
                    z (b2i (= (logand tmp (- (ash 1 (+ msb 1)) 1)) 0))
                    v (logxor (bit-at tmp (+ msb 1)) (bit-at tmp msb)))))
