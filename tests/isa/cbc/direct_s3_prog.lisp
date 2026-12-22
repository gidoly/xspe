;;;; direct_s3_prog.lisp - Slice 3 direct ctil --cbc / --cbc-native test program.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises defconstant/defvar (with compile-time constant folding in case
;;;; keys and array sizes), global & local typed arrays with :initial-contents
;;;; across u8/u16/u32/u64/i8/i16/i32/i64, string literals in rodata with
;;;; char/schar/aref/char-code/length, prog1/prog2/incf/decf/dotimes/when/
;;;; unless/cond/shiftf/rotatef, and the/locally/declaim/declare value-kind
;;;; propagation.
;;;; Expected return value from main: 2090 (low 8 bits = 42 for cbcaot --exec).

(defpackage :cbc.direct.s3
  (:use :cl :core))

(in-package :cbc.direct.s3)

;; 1. Constants, defvar, declaim
(defconstant +c-base+ 10)
(defconstant +c-step+ 3)
(defconstant +c-len+ (+ 2 2))
(defconstant +c-key-a+ (+ +c-base+ +c-step+))
(defconstant +c-key-b+ (ash 1 4))
(defconstant +hello+ "ABC")

(defvar *g-var* 95)
(declaim (type single-float *g-flt*))
(defvar *g-flt* 2.5)

;; 2. Global typed arrays with :initial-contents across all 8 integer element types
(defparameter *a-u8*  (make-array 4 :element-type '(unsigned-byte 8)  :initial-contents '(200 10 20 30)))
(defparameter *a-i8*  (make-array 4 :element-type '(signed-byte 8)    :initial-contents '(-10 20 -5 15)))
(defparameter *a-u16* (make-array 2 :element-type '(unsigned-byte 16) :initial-contents '(40000 500)))
(defparameter *a-i16* (make-array 2 :element-type '(signed-byte 16)   :initial-contents '(-300 400)))
(defparameter *a-u32* (make-array 2 :element-type '(unsigned-byte 32) :initial-contents '(1000 2000)))
(defparameter *a-i32* (make-array 2 :element-type '(signed-byte 32)   :initial-contents '(-500 600)))
(defparameter *a-u64* (make-array 2 :element-type '(unsigned-byte 64) :initial-contents '(70 80)))
(defparameter *a-i64* (make-array 2 :element-type '(signed-byte 64)   :initial-contents '(-90 100)))

(defun dispatch-const-case (x c)
  (+ (case x
       (+c-key-a+ 11)
       ((+c-key-b+ 17) 22)
       (otherwise 1))
     (case c
       (#\A 5)
       (#\Z 7)
       (otherwise 0))))

(defun test-consts ()
  (incf *g-var* 7)
  (+ (dispatch-const-case 13 #\A)
     (dispatch-const-case 16 #\Z)
     (dispatch-const-case 99 #\B)
     *g-var*))

(defun test-arrays ()
  (setf (aref *a-u8* 1) 15)
  (incf (aref *a-u8* 2) 5)
  (decf (aref *a-i8* 0) 2)
  (let ((sum 0)
        (loc (make-array +c-len+ :element-type '(unsigned-byte 8) :initial-contents '(1 2 3 4)))
        (loc2 (make-array 2 :element-type '(signed-byte 16) :initial-contents (list -7 12))))
    (dotimes (i (length *a-u8*))
      (incf sum (aref *a-u8* i)))
    (dotimes (i (length *a-i8*))
      (incf sum (aref *a-i8* i)))
    (incf sum (- (aref *a-u16* 0) 39900))
    (incf sum (aref *a-u16* 1))
    (incf sum (+ (aref *a-i16* 0) (aref *a-i16* 1)))
    (incf sum (+ (- (aref *a-u32* 0) 1000) (- (aref *a-u32* 1) 1990)))
    (incf sum (+ (aref *a-i32* 0) (aref *a-i32* 1)))
    (incf sum (+ (aref *a-u64* 0) (aref *a-u64* 1) (aref *a-i64* 0) (aref *a-i64* 1)))
    (dotimes (i (length loc))
      (incf (aref loc i) 2)
      (incf sum (aref loc i)))
    (incf sum (length loc))
    (incf sum (+ (aref loc2 0) (aref loc2 1)))
    sum))

(defun test-strings ()
  (let ((s "XY")
        (sum 0))
    (dotimes (i (length +hello+))
      (incf sum (char-code (char +hello+ i))))
    (incf sum (char-code (schar s 0)))
    (incf sum (char-code (aref "012" 2)))
    (incf sum (length s))
    (incf sum (length ""))
    (incf sum (char-code #\a))
    sum))

(defun test-control ()
  (let ((a 10)
        (b 20)
        (c 30)
        (acc 0))
    (incf acc (prog1 a (setq a 15)))
    (incf acc (prog2 (incf a 5) b (decf b 4)))
    (when (= a 20) (incf acc 3))
    (unless (= b 99) (incf acc 4))
    (incf acc (cond ((< a 5) 100)
                    ((= b 16) 7)
                    (t 200)))
    (rotatef a b c)
    (let ((old (shiftf a b 99)))
      (incf acc (+ old a b c)))
    (let* ((f (the single-float (+ *g-flt* 1.5)))
           (d (locally
                (declare (type single-float f))
                (the double-float (+ (float f 1.0d0) 2.5d0)))))
      (incf acc (truncate (* d 2.0d0))))
    acc))

(define-entry main "main" ()
  (+ (test-consts)
     (test-arrays)
     (test-strings)
     (test-control)))
