;;;; sve.lisp - A64 SVE (FEAT_SVE) and SVE2: the subset the tree describes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SVE is scalable: Z0-Z31 are VL bits, P0-P15 and FFR VL/8. This tree describes the
;;;; vector length of the model it builds (g4: 128 bits, :sve-vl 16, the Pixel 9's), where Z
;;;; is exactly the V register file, and refuses another length by name rather than
;;;; truncating it. The predicate registers P0-P15 and FFR are declared in state.lisp when
;;;; the model has SVE. Z is read and written as
;;;; V here (VREG), the same registers at this length, so no extra register file changes the
;;;; host's register map.
;;;;
;;;; From sail-arm's Armv9.4-A model (instrs64_sve.sail, BSD-3-Clause-Clear), EOR3_Z_ZZZ__:
;;;;
;;;;   Zdn = Zdn EOR Zm EOR Zk     ; every bit, no predicate, no element size
;;;;
;;;; EOR3 is SVE2 (it needs HaveSVE2 or HaveSME).

(in-package :isa.a64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (a64-has :sve)
    (unless (= (model-prop (isa-model 'a64) :sve-vl) 16)
      (error "SVE at a vector length other than 128 bits is not described: Z is the 128-bit vector file ~
              (src/isa/a64/sve.lisp, state.lisp), and the model's :sve-vl is ~A bytes"
             (model-prop (isa-model 'a64) :sve-vl)))))

(defa64 eor3-z-zzz (:doc "eor3") (:feature :sve2)
  (set-v zdn 128 (logxor (vget zdn 128) (vget zm 128) (vget zk 128))))

;; the predicated saturating family (SQADD, SQSUB, UQADD, UQSUB): each active lane saturates
;; OP of its operands (U 1: unsigned), each inactive lane keeps Zdn (merging). One predicate
;; bit a byte, the lane's at e * esize/8.
(defmacro sve-sat (esize mask op u)
  `(let ((r (vget zdn 128))
         (mask ,mask))
     (dotimes (e ,(floor 128 esize))
       (when (= (bit-at mask (* e ,(floor esize 8))) 1)
         (let ((a (lane-le ,esize (vget zdn 128) e))
               (b (lane-le ,esize (vget zm 128) e)))
           (setq r (set-lane-le ,esize r e
                   ,(if (= u 1)
                        `(satu ,esize (,op a b))
                        `(wrap ,esize (sats ,esize (,op (sext ,esize a) (sext ,esize b))))))))))
     (set-v zdn 128 r)))

(defmacro sve-sat-body (u op)
  `(let ((mask (reg p pg)))
     (case size
       (0 (sve-sat 8 mask ,op ,u))
       (1 (sve-sat 16 mask ,op ,u))
       (2 (sve-sat 32 mask ,op ,u))
       (3 (sve-sat 64 mask ,op ,u)))))

(defa64 sqadd-z-p-zz (:doc "sqadd (predicated)") (:feature :sve2) (sve-sat-body 0 +))
(defa64 sqsub-z-p-zz (:doc "sqsub (predicated)") (:feature :sve2) (sve-sat-body 0 -))
(defa64 uqadd-z-p-zz (:doc "uqadd (predicated)") (:feature :sve2) (sve-sat-body 1 +))
(defa64 uqsub-z-p-zz (:doc "uqsub (predicated)") (:feature :sve2) (sve-sat-body 1 -))

;; the predicated merging family (ADD, SUB, AND, ORR, EOR, BIC): each active lane is FORM of
;; Zdn's and Zm's lanes, each inactive lane keeps Zdn. One predicate bit a byte, the lane's
;; at e * esize/8.
(defmacro sve-bin (esize mask form)
  `(let ((r (vget zdn 128))
         (mask ,mask))
     (dotimes (e ,(floor 128 esize))
       (when (= (bit-at mask (* e ,(floor esize 8))) 1)
         (let ((a (lane-le ,esize (vget zdn 128) e))
               (b (lane-le ,esize (vget zm 128) e)))
           (setq r (set-lane-le ,esize r e ,form)))))
     (set-v zdn 128 r)))

(defmacro sve-bin-body (form)
  "FORM over the lanes a and b, with ESIZE replaced by the element size"
  `(let ((mask (reg p pg)))
     (case size
       (0 (sve-bin 8 mask ,(subst 8 'esize form)))
       (1 (sve-bin 16 mask ,(subst 16 'esize form)))
       (2 (sve-bin 32 mask ,(subst 32 'esize form)))
       (3 (sve-bin 64 mask ,(subst 64 'esize form))))))

(defa64 add-z-p-zz (:doc "add (predicated)") (:feature :sve) (sve-bin-body (+ a b)))
(defa64 sub-z-p-zz (:doc "sub (predicated)") (:feature :sve) (sve-bin-body (- a b)))
(defa64 and-z-p-zz (:doc "and (predicated)") (:feature :sve) (sve-bin-body (logand a b)))
(defa64 orr-z-p-zz (:doc "orr (predicated)") (:feature :sve) (sve-bin-body (logior a b)))
(defa64 eor-z-p-zz (:doc "eor (predicated)") (:feature :sve) (sve-bin-body (logxor a b)))
(defa64 bic-z-p-zz (:doc "bic (predicated)") (:feature :sve) (sve-bin-body (logand a (lognot b))))
(defa64 sabd-z-p-zz (:doc "sabd (predicated)") (:feature :sve)
  (sve-bin-body (abs (- (sext esize a) (sext esize b)))))
(defa64 uabd-z-p-zz (:doc "uabd (predicated)") (:feature :sve) (sve-bin-body (abs (- a b))))
(defa64 smax-z-p-zz (:doc "smax (predicated)") (:feature :sve)
  (sve-bin-body (max (sext esize a) (sext esize b))))
(defa64 smin-z-p-zz (:doc "smin (predicated)") (:feature :sve)
  (sve-bin-body (min (sext esize a) (sext esize b))))
(defa64 umax-z-p-zz (:doc "umax (predicated)") (:feature :sve) (sve-bin-body (max a b)))
(defa64 umin-z-p-zz (:doc "umin (predicated)") (:feature :sve) (sve-bin-body (min a b)))
(defa64 mul-z-p-zz (:doc "mul (predicated)") (:feature :sve) (sve-bin-body (* a b)))

;; the predicated unary family (ABS, NEG): each active lane is OP of Zn's lane, each inactive
;; lane keeps Zd. The lane is signed for both, so it is sign-extended first.
(defmacro sve-un (esize mask form)
  `(let ((r (vget zd 128))
         (mask ,mask))
     (dotimes (e ,(floor 128 esize))
       (when (= (bit-at mask (* e ,(floor esize 8))) 1)
         (let ((a (lane-le ,esize (vget zn 128) e)))
           (setq r (set-lane-le ,esize r e ,form)))))
     (set-v zd 128 r)))

(defmacro sve-un-body (op)
  `(let ((mask (reg p pg)))
     (case size
       (0 (sve-un 8 mask (,op (sext 8 a))))
       (1 (sve-un 16 mask (,op (sext 16 a))))
       (2 (sve-un 32 mask (,op (sext 32 a))))
       (3 (sve-un 64 mask (,op (sext 64 a)))))))

(defa64 abs-z-p-z (:doc "abs (predicated)") (:feature :sve) (sve-un-body abs))
(defa64 neg-z-p-z (:doc "neg (predicated)") (:feature :sve) (sve-un-body -))

;; SABA/UABA Zda.<T>, Zn.<T>, Zm.<T>: every lane is Zda's plus |Zn - Zm| (signed for SABA,
;; unsigned for UABA), wrapping. No predicate, and the destination is a third register.
(defmacro sve-acc (esize form)
  `(let ((r (vget zda 128)))
     (dotimes (e ,(floor 128 esize))
       (let ((a (lane-le ,esize (vget zn 128) e))
             (b (lane-le ,esize (vget zm 128) e)))
         (setq r (set-lane-le ,esize r e (+ (lane-le ,esize r e) ,form)))))
     (set-v zda 128 r)))

(defmacro sve-acc-body (form)
  `(case size
     (0 (sve-acc 8 ,(subst 8 'esize form)))
     (1 (sve-acc 16 ,(subst 16 'esize form)))
     (2 (sve-acc 32 ,(subst 32 'esize form)))
     (3 (sve-acc 64 ,(subst 64 'esize form)))))

(defa64 saba-z-zzz (:doc "saba") (:feature :sve2)
  (sve-acc-body (abs (- (sext esize a) (sext esize b)))))
(defa64 uaba-z-zzz (:doc "uaba") (:feature :sve2) (sve-acc-body (abs (- a b))))
