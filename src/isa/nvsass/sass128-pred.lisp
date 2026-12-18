;;;; sass128-pred.lisp - Unified 128-bit NVSASS predicate instructions: ISETP, PLOP3, UPLOP3, PSETP.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From the Sail ([SCARLETNX] sm86.sail: IntCompare, Combine,
;;;; execute_ISETP, Plop3), with the field places of [NAK] sm70_encode.rs
;;;; (tools/sailscaf/sm86.names). A predicate written to PT (or UPT) is
;;;; dropped (set-pred, sass128-state.lisp). A uniform form reads and writes UP0-UP6.
;;;;
;;;;   ISETP  a and b compared by CMP (NAK's IntCmpOp: 0 false, 1 <, 2 ==,
;;;;          3 <=, 4 >, 5 !=, 6 >=, 7 true), signed with SIGNED; with .EX
;;;;          (EX) equal words take the predicate at 68 (the low words'
;;;;          result). The result and its negation, each combined by BOP
;;;;          (0 and, 1 or, 2 xor; the Sail reads 3 as xor too) with the
;;;;          predicate at 87, go to PRED-D and PRED-DN
;;;;   PLOP3  two truth tables (core's lut3) of the predicates at 87, 77 and
;;;;          68 (the last a uniform one with C-UNIFORM): the table at
;;;;          64-66 and 72-76 into PRED-D, the one at 16-23 into PRED-DN
;;;;
;;;; Refused: UISETP's -ri form (no immediate field: sass128-defsm.lisp).
;;;; UNVERIFIED: PSETP boolean-op combine order inferred relative to ScarletNX
;;;; sm86.sail execute_PSETP (which clears both targets on cull programs).

(in-package :isa.nvsass)

;;; the comparison CMP of a and b, 0 or 1, signed with SIGNED; NEG inverts the result
(defmacro sass128-int-cmp-tree (cmp signed a b neg)
  (flet ((rel (op flip) `(b2i (,(if neg flip op) x y))))
    `(let ((x (if (= ,signed 1) (sext 32 ,a) ,a)) (y (if (= ,signed 1) (sext 32 ,b) ,b)))
       (if (= (bit-at ,cmp 2) 1)
           (if (= (bit-at ,cmp 1) 1)
               (if (= (bit-at ,cmp 0) 1) ,(if neg 0 1) ,(rel '>= '<))
               (if (= (bit-at ,cmp 0) 1) ,(rel '/= '=) ,(rel '> '<=)))
           (if (= (bit-at ,cmp 1) 1)
               (if (= (bit-at ,cmp 0) 1) ,(rel '<= '>) ,(rel '= '/=))
               (if (= (bit-at ,cmp 0) 1) ,(rel '< '>=) ,(if neg 1 0)))))))

;;; x combined with acc by BOP: and, or, xor (2 and 3)
(defmacro sass128-pred-combine (bop x acc)
  `(if (= (bit-at ,bop 1) 1)
       (logxor ,x ,acc)
       (if (= (bit-at ,bop 0) 1) (logior ,x ,acc) (logand ,x ,acc))))

(defmacro pred-combine (bop x acc) `(sass128-pred-combine ,bop ,x ,acc))

;;; PLOP3 and UPLOP3 (U 1: each predicate a uniform one)
(defmacro sass128-plop3-body (u)
  `(let ((x (pred-at ,u pred-a pred-a-not))
         (y (pred-at ,u pred-b pred-b-not))
         (z (if (= ,(if (eql u 1) 1 'c-uniform) 1)
                (pred-at 1 pred-c pred-c-not)
                (pred-at 0 pred-c pred-c-not))))
     (set-pred-at ,u pred-d (lut3-bits 1 (logior (ash lut0-hi 3) lut0-lo) x y z))
     (set-pred-at ,u pred-dn (lut3-bits 1 lut1 x y z))))

(defmacro define-sass128-pred (isa)
  "Define ISETP, UISETP, PLOP3, UPLOP3, and PSETP semantics for 128-bit NVSASS model ISA."
  (let* ((isa-sym (%sass128-sym isa))
         (def-mac (%sass128-sym "DEF" isa-sym))
         (defalu-mac (%sass128-sym "DEF" isa-sym "-ALU")))
    `(progn
       (,defalu-mac isetp (:doc "ISETP: a compared with b, combined with the predicate at 87")
         (let* ((a op-a) (b op-b)
                (ex-eq (and (= ex 1) (= a b) (/= cmp 0) (/= cmp 7)))
                (c (if ex-eq
                       (pred-at uni pred-lo pred-lo-not)
                       (sass128-int-cmp-tree cmp signed a b nil)))
                (cn (if ex-eq
                        (- 1 (pred-at uni pred-lo pred-lo-not))
                        (sass128-int-cmp-tree cmp signed a b t)))
                (acc (pred-at uni pred-s pred-s-not)))
           (set-pred-at uni pred-d (sass128-pred-combine bop c acc))
           (set-pred-at uni pred-dn (sass128-pred-combine bop cn acc))))

       (,def-mac plop3 (:doc "PLOP3: two truth tables of three predicates") (sass128-plop3-body 0))
       (,def-mac uplop3 (:doc "UPLOP3: PLOP3 of the uniform predicates") (sass128-plop3-body 1))

       ;; UNVERIFIED: derived from ScarletNX sm86.sail execute_PSETP (boolean op combine inferred).
       (,def-mac psetp (:doc "PSETP: combine three predicates by two boolean ops into pred-d and pred-dn")
         (let* ((a (pred-at 0 pred-a pred-a-not))
                (b (pred-at 0 pred-b pred-b-not))
                (c (pred-at 0 pred-c pred-c-not))
                (ab (sass128-pred-combine bop-ab a b)))
           (set-pred pred-d (sass128-pred-combine bop ab c))
           (set-pred pred-dn (sass128-pred-combine bop (- 1 ab) c)))))))

(defmacro define-sass128-pred-for-model ()
  `(define-sass128-pred ,(%sass128-sym (nvsass-model))))

(define-sass128-pred-for-model)
