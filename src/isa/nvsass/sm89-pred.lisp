;;;; pred.lisp - SM89 predicate instructions: ISETP, PLOP3 and their uniform forms, PSETP.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(defmacro int-cmp (cmp signed a b)
  `(let ((x (if (= ,signed 1) (sext 32 ,a) ,a)) (y (if (= ,signed 1) (sext 32 ,b) ,b)))
     (case ,cmp
       (0 0) (1 (b2i (< x y))) (2 (b2i (= x y))) (3 (b2i (<= x y)))
       (4 (b2i (> x y))) (5 (b2i (/= x y))) (6 (b2i (>= x y))) (t 1))))

(defmacro pred-combine (bop x acc)
  `(case ,bop (0 (logand ,x ,acc)) (1 (logior ,x ,acc)) (t (logxor ,x ,acc))))

(defsm89-alu isetp (:doc "ISETP: a compared with b, combined with the predicate at 87")
  (let* ((a op-a) (b op-b)
         (c (if (and (= ex 1) (= a b) (/= cmp 0) (/= cmp 7))
                (pred-at uni pred-lo pred-lo-not)
                (int-cmp cmp signed a b)))
         (acc (pred-at uni pred-s pred-s-not)))
    (set-pred-at uni pred-d (pred-combine bop c acc))
    (set-pred-at uni pred-dn (pred-combine bop (- 1 c) acc))))

(defmacro plop3-body (u)
  `(let ((x (pred-at ,u pred-a pred-a-not))
         (y (pred-at ,u pred-b pred-b-not))
         (z (if (= ,(if (eql u 1) 1 'c-uniform) 1) (pred-at 1 pred-c pred-c-not) (pred-at 0 pred-c pred-c-not))))
     (set-pred-at ,u pred-d (lut3 1 (logior (ash lut0-hi 3) lut0-lo) x y z))
     (set-pred-at ,u pred-dn (lut3 1 lut1 x y z))))

(defsm89 plop3 (:doc "PLOP3: two truth tables of three predicates") (plop3-body 0))
(defsm89 uplop3 (:doc "UPLOP3: PLOP3 of the uniform predicates") (plop3-body 1))

(defsm89 psetp (:doc "PSETP: combine three predicates by two boolean ops into pred-d and pred-dn")
  (let* ((a (pred-at 0 pred-a pred-a-not))
         (b (pred-at 0 pred-b pred-b-not))
         (c (pred-at 0 pred-c pred-c-not))
         (ab (pred-combine bop-ab a b)))
    (set-pred pred-d (pred-combine bop ab c))
    (set-pred pred-dn (pred-combine bop (- 1 ab) c))))
