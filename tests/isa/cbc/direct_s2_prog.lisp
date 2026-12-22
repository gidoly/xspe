;;;; direct_s2_prog.lisp - Slice 2 direct ctil --cbc test program.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises defstruct (global + local, scalar int/float + fixed-size array
;;;; fields, getters + setf), IEEE-754 f32/f64 arithmetic + fsqrt + comparisons
;;;; + f32-bits/bits-f32 + float/truncate/floor, define-tls via r252,
;;;; values + multiple-value-bind, and case/ecase.
;;;; Expected return value from main: 799.

(defpackage :cbc.direct.s2
  (:use :cl :core))

(in-package :cbc.direct.s2)

;; 1. defstruct (scalar int, float, and fixed-size array field)
(defstruct (vec-rec (:conc-name vr-))
  (x 0 :type (signed-byte 32))
  (y 0 :type (signed-byte 32))
  (w 1.5 :type single-float)
  (arr (make-array 4 :element-type '(unsigned-byte 32) :initial-element 3)
       :type (simple-array (unsigned-byte 32) (4))))

(defparameter *g-rec* (make-vec-rec :x 10 :y 20 :w 2.5))

;; 2. define-tls globals (CBCEXE04 TLS segment, accessed via r252 + offset)
(defparameter *tls-counter* 100)
(defparameter *tls-scale* 3.0)
(define-tls *tls-counter* *tls-scale*)

(defun test-structs ()
  (setf (vr-x *g-rec*) (+ (vr-x *g-rec*) 5))
  (setf (aref (vr-arr *g-rec*) 2) 12)
  (let ((loc (make-vec-rec :x 7 :y -2 :w 4.0)))
    (setf (vr-y loc) (+ (vr-y loc) 10))
    (setf (aref (vr-arr loc) 1) 9)
    (let ((gsum (+ (vr-x *g-rec*) (vr-y *g-rec*)
                   (aref (vr-arr *g-rec*) 0)
                   (aref (vr-arr *g-rec*) 1)
                   (aref (vr-arr *g-rec*) 2)
                   (aref (vr-arr *g-rec*) 3)))
          (lsum (+ (vr-x loc) (vr-y loc)
                   (aref (vr-arr loc) 0)
                   (aref (vr-arr loc) 1)
                   (aref (vr-arr loc) 2)
                   (aref (vr-arr loc) 3)))
          (wf (truncate (+ (vr-w *g-rec*) (vr-w loc)))))
      (+ gsum lsum wf))))

(defun test-floats ()
  (let* ((a 1.5)
         (b 2.5)
         (c (+ a b))
         (d (sqrt c))
         (e (* d (- 5.5 1.5)))
         (f (/ e 2.0))
         (cmp-ok (+ (if (< a b) 1 0)
                    (if (<= c 4.0) 1 0)
                    (if (= f 4.0) 1 0)
                    (if (/= a b) 1 0)))
         (bits-ok (if (= (f32-bits a) #x3FC00000) 10 0))
         (rt-ok (if (= (f32-bits (bits-f32 #x40400000)) #x40400000) 10 0))
         (da (float a 1.0d0))
         (db 7.5d0)
         (ds (sqrt (+ da db)))
         (dval (truncate (* ds 10.0d0)))
         (fl-neg (floor -2.25d0)))
    (+ (truncate f) cmp-ok bits-ok rt-ok dval fl-neg)))

(defun test-tls ()
  (setq *tls-counter* (+ *tls-counter* 23))
  (setq *tls-scale* (+ *tls-scale* 2.0))
  (+ *tls-counter* (truncate *tls-scale*)))

(defun split3 (n)
  (values (+ n 1) (* n 2) (- n 3)))

(defun test-values ()
  (multiple-value-bind (a b c) (split3 10)
    (multiple-value-bind (q r) (truncate 29 6)
      (+ a b c q r))))

(defun dispatch-case (k)
  (case k
    (1 10)
    ((2 3) 25)
    (4 40)
    (otherwise 99)))

(defun dispatch-ecase (k)
  (ecase k
    (10 100)
    ((20 30) 200)))

(defun test-case ()
  (+ (dispatch-case 1)
     (dispatch-case 3)
     (dispatch-case 4)
     (dispatch-case 7)
     (dispatch-ecase 10)
     (dispatch-ecase 30)))

(define-entry main "main" ()
  (+ (test-structs)
     (test-floats)
     (test-tls)
     (test-values)
     (test-case)))
