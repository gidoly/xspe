;;;; direct_prog.lisp - multi-function Lisp test program for ctil --cbc (Slice 1).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises arithmetic, bitwise ops, conditionals, loops (dotimes, loop,
;;;; block/return-from), recursion, global scalars, global 1D arrays, and
;;;; local 1D arrays. Expected return value from main: 595.

(defpackage :cbc.direct.test
  (:use :cl :core))

(in-package :cbc.direct.test)

(defparameter *acc* 10)
(defparameter *tbl* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))

(defun fib (n)
  (if (<= n 1)
      n
      (+ (fib (- n 1)) (fib (- n 2)))))

(defun sum-loop (n)
  (let ((s 0))
    (dotimes (i n s)
      (setq s (+ s i)))))

(defun early-exit (n)
  (block done
    (let ((s 0))
      (loop
        (when (= n 0)
          (return-from done s))
        (setq s (+ s n)
              n (1- n))))))

(defun arith-bits ()
  (let ((a (truncate -17 5))
        (b (rem -17 5))
        (c (floor -17 5))
        (d (mod -17 5))
        (e (ldb (byte 8 4) #xABCD))
        (f (logand (logior (ash 3 4) 5) #xFF))
        (g (wrap 8 (logxor (lognot #xAA) #x0F)))
        (h (min 12 (max -5 7 3))))
    (+ a b c d e f g h)))

(defun array-and-globals ()
  (dotimes (i 4)
    (setf (aref *tbl* i) (* (1+ i) 10)))
  (setq *acc* (+ *acc*
                 (aref *tbl* 0)
                 (aref *tbl* 1)
                 (aref *tbl* 2)
                 (aref *tbl* 3)))
  (let ((buf (make-array 5 :element-type '(unsigned-byte 32) :initial-element 2)))
    (setf (aref buf 2) 20)
    (let ((s 0))
      (dotimes (i 5)
        (setq s (+ s (aref buf i))))
      (+ *acc* s))))

(defun classify (x)
  (cond ((minusp x) 1)
        ((zerop x) 2)
        ((and (plusp x) (< x 10)) 3)
        (t 4)))

(defun cond-test-all ()
  (+ (classify -3) (classify 0) (classify 5) (classify 20)))

(define-entry main "main" ()
  (+ (fib 10)
     (sum-loop 10)
     (early-exit 5)
     (arith-bits)
     (array-and-globals)
     (cond-test-all)))
