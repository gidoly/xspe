;;;; lw08_structs.lisp - DEFSTRUCT, accessors, (setf slot), copy-*, :include, BOA, 0-slot
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defparameter *st-seq* 0)

(defun st-tick (v)
  (declare (type s64 v))
  (setq *st-seq* (+ (* *st-seq* 10) v))
  v)

(defstruct pt
  (x 10 :type s64)
  (y 20 :type s64))

(defstruct (pt3 (:include pt) (:conc-name p3-))
  (z 30 :type s32))

(defstruct (boa-pair (:constructor make-boa (a b)))
  (a 0 :type s64)
  (b 0 :type s64))

(defstruct empty-box)

(defun pt-sum (p)
  (declare (type pt p))
  (+ (pt-x p) (pt-y p)))

(defun pt-bump (p dx)
  (declare (type pt p) (type s64 dx))
  (setf (pt-x p) (+ (pt-x p) dx))
  (pt-x p))

(defun p3-sum (q)
  (declare (type pt3 q))
  (+ (p3-x q) (p3-y q) (p3-z q)))

(define-entry main "main" ()
  ;; Default slots + keyword overrides + left-to-right keyword arg eval order
  (let ((p (make-pt :y (st-tick 2) :x (st-tick 1)))
        (d (make-pt)))
    (host-write-dec *st-seq*) (host-newline)
    (host-write-dec (pt-x p)) (host-newline)
    (host-write-dec (pt-y p)) (host-newline)
    (host-write-dec (pt-sum d)) (host-newline)
    ;; Mutation through function parameter + copy independence
    (let ((c (copy-pt p)))
      (host-write-dec (pt-bump p 50)) (host-newline)
      (host-write-dec (pt-x p)) (host-newline)
      (host-write-dec (pt-x c)) (host-newline))
    ;; Predicate
    (host-write-dec (if (pt-p p) 1 0)) (host-newline))
  ;; :include + :conc-name
  (let ((q (make-pt3 :x 5 :z -7)))
    (host-write-dec (p3-sum q)) (host-newline)
    (setf (p3-z q) 100)
    (host-write-dec (p3-sum q)) (host-newline))
  ;; BOA constructor
  (let ((b (make-boa 11 22)))
    (host-write-dec (+ (boa-pair-a b) (boa-pair-b b))) (host-newline))
  ;; 0-slot struct + copy
  (let* ((e1 (make-empty-box))
         (e2 (copy-empty-box e1)))
    (host-write-dec (if (empty-box-p e2) 1 0)) (host-newline))
  0)
