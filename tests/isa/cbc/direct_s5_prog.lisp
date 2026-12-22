;;;; direct_s5_prog.lisp - Slice 5 direct ctil --cbc / --cbc-native test program.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises Slice 5 Lisp constructs:
;;;;   1. &optional parameters (defaults, sequential dependency on earlier args,
;;;;      supplied-p variables, lazy default evaluation, flet/labels &optional,
;;;;      and indirect funcall on &optional functions/lambdas).
;;;;   2. Bitwise & byte-field primitives: byte, byte-size, byte-position,
;;;;      ldb, dpb, mask-field, deposit-field, ldb-test (both constant-folded
;;;;      and dynamic bytespecs + defconstant bytespecs + (setf (ldb ...))),
;;;;      integer-length, logcount (positive & negative 64-bit signed values),
;;;;      logandc1/2, logorc1/2, lognand, lognor, logeqv, and ash (const + var).
;;;;   3. deftype / the / locally / declare transparency, array-total-size /
;;;;      array-dimension, char / schar / char-code / code-char, and
;;;;      rotatef / shiftf (on locals, array elements, and (ldb ...) places).
;;;; Expected return value from main: 5651 (low 8 bits = 19 for cbcaot --exec).

(defpackage :cbc.direct.s5
  (:use :cl :core))

(in-package :cbc.direct.s5)

;; 1. &optional parameters (defun, flet, lambda, indirect funcall)
(defparameter *opt-side-effects* 0)

(defun bump-default ()
  (incf *opt-side-effects* 1)
  7)

(defun opt-calc (a &optional (b 10) (c (+ a b) c-p) (d (bump-default) d-p))
  (+ a (* b 2) (* c 3) (if c-p 100 0) (* d 4) (if d-p 1000 0)))

(defun opt-float-default (&optional (y 2.5d0))
  y)

(defun opt-nil-sp (a &optional (b nil b-p))
  (if b-p (+ a b) (- a)))

(defun test-optional ()
  (let ((acc 0))
    (setq *opt-side-effects* 0)
    (incf acc (opt-calc 5))               ;; 98  (side-effects = 1)
    (incf acc (opt-calc 5 3))             ;; 63  (side-effects = 2)
    (incf acc (opt-calc 5 3 2))           ;; 145 (side-effects = 3)
    (incf acc (opt-calc 5 3 2 1))         ;; 1121 (side-effects = 3)
    (unless (= (truncate (opt-float-default)) 2)
      (return-from test-optional -1))
    (unless (= (truncate (opt-float-default 3.5d0)) 3)
      (return-from test-optional -2))
    (unless (= (opt-nil-sp 5) -5)
      (return-from test-optional -3))
    (unless (= (opt-nil-sp 5 0) 5)
      (return-from test-optional -4))
    (unless (= (opt-nil-sp 5 7) 12)
      (return-from test-optional -5))
    (flet ((loc-opt (x &optional (y (* x 2) y-p))
             (+ x y (if y-p 10 0))))
      (incf acc (loc-opt 4))              ;; 12
      (incf acc (loc-opt 4 9)))           ;; 23
    (let ((fp #'opt-calc)
          (lam #'(lambda (x &optional (y 6)) (+ (* x 3) y))))
      (incf acc (funcall fp 2 4 1 1))     ;; 1117 (side-effects = 3)
      (incf acc (funcall lam 5))          ;; 21
      (incf acc (funcall lam 5 2)))       ;; 17
    (incf acc *opt-side-effects*)         ;; 3
    acc))                                 ;; total = 2620

;; 2. Byte-field primitives (constant & dynamic bytespecs)
(defconstant +nib-hi+ (byte 4 4))

(defun extract-with-bs (bs x)
  (+ (ldb bs x) (byte-size bs) (byte-position bs)))

(defun test-byte-fields ()
  (let* ((acc 0)
         (x #x12345678)
         (sz 4)
         (pos 12)
         (bs (byte sz pos))
         (bs4 (byte 4 4))
         (w #x15))
    ;; Constant ldb & defconstant bytespec
    (incf acc (ldb (byte 8 8) x))                  ;; 86
    (incf acc (ldb +nib-hi+ #xAB))                 ;; 10
    ;; Dynamic bytespec passed to helper
    (incf acc (extract-with-bs bs x))              ;; 4 + 4 + 12 = 20
    ;; Constant & dynamic dpb
    (incf acc (dpb #xA (byte 4 4) #x12))           ;; #xA2 = 162
    (incf acc (dpb #x5 bs4 #x00))                  ;; #x50 = 80
    ;; (setf (ldb ...)) expands through dynamic bytespec + dpb
    (setf (ldb (byte 4 4) w) #xC)
    (incf acc w)                                   ;; #xC5 = 197
    ;; Constant & dynamic mask-field
    (incf acc (mask-field (byte 4 4) #xAB))        ;; #xA0 = 160
    (incf acc (mask-field bs4 #x37))               ;; #x30 = 48
    ;; Constant & dynamic deposit-field
    (incf acc (deposit-field #xF0 (byte 4 4) #x12));; #xF2 = 242
    (incf acc (deposit-field #x60 bs4 #x19))       ;; #x69 = 105
    ;; Constant & dynamic ldb-test
    (incf acc (if (ldb-test (byte 4 4) #x10) 1 0)) ;; 1
    (incf acc (if (ldb-test (byte 4 4) #x0F) 1 0)) ;; 0
    (incf acc (if (ldb-test bs4 #x20) 1 0))        ;; 1
    acc))                                          ;; total = 1112

;; 3. Bitwise primitives (integer-length, logcount, log* ops, ash, folding)
(defconstant +folded-bits+
  (+ (integer-length #x100) (logcount #x55) (ldb (byte 4 4) #x73)))

(defconstant +folded-u64-bits+
  (+ (logcount #xFFFFFFFFFFFFFFFF) (integer-length #x8000000000000000)))

(defun rt-int-len (v)
  (declare (type (signed-byte 64) v))
  (integer-length v))

(defun rt-logcnt (v)
  (declare (type (signed-byte 64) v))
  (logcount v))

(defun rt-u64-int-len (v)
  (declare (type (unsigned-byte 64) v))
  (integer-length v))

(defun rt-u64-logcnt (v)
  (declare (type (unsigned-byte 64) v))
  (logcount v))

(defun test-bitwise ()
  (let ((acc 0)
        (a #x5A)
        (b #x3C)
        (sh1 3)
        (sh2 -2)
        (sh3 -3)
        (neg -32))
    ;; Unsigned 64-bit literal & declared runtime logcount / integer-length
    (unless (= +folded-u64-bits+ 128)
      (return-from test-bitwise -1))
    (unless (= (logcount #xFFFFFFFFFFFFFFFF) 64)
      (return-from test-bitwise -2))
    (unless (= (integer-length #x8000000000000000) 64)
      (return-from test-bitwise -3))
    (unless (= (rt-u64-logcnt #xFFFFFFFFFFFFFFFF) 64)
      (return-from test-bitwise -4))
    (unless (= (rt-u64-int-len #x8000000000000000) 64)
      (return-from test-bitwise -5))
    (unless (= (rt-u64-logcnt #x8000000000000000) 1)
      (return-from test-bitwise -6))
    (unless (= (rt-u64-int-len 0) 0)
      (return-from test-bitwise -7))
    ;; Runtime integer-length (non-negative & negative signed 64-bit)
    (incf acc (+ (rt-int-len 0) (rt-int-len 1) (rt-int-len 7)
                 (rt-int-len 8) (rt-int-len #x12345)
                 (rt-int-len -1) (rt-int-len -2)
                 (rt-int-len -8) (rt-int-len -9))) ;; 33
    ;; Runtime logcount (non-negative & negative signed 64-bit)
    (incf acc (+ (rt-logcnt 0) (rt-logcnt 13) (rt-logcnt #xFF0F)
                 (rt-logcnt -1) (rt-logcnt -2) (rt-logcnt -13))) ;; 18
    ;; Compound logical ops
    (incf acc (logandc1 a b))                      ;; 36
    (incf acc (logandc2 a b))                      ;; 66
    (incf acc (logand (logorc1 a b) #xFF))         ;; 189
    (incf acc (logand (logorc2 a b) #xFF))         ;; 219
    (incf acc (logand (lognand a b) #xFF))         ;; 231
    (incf acc (logand (lognor a b) #xFF))          ;; 129
    (incf acc (logand (logeqv a b) #xFF))          ;; 153
    ;; Dynamic ash (positive, negative, zero)
    (incf acc (+ (ash 5 sh1) (ash 40 sh2) (ash neg sh3) (ash 7 0))) ;; 53
    ;; Constant-folded defconstant
    (incf acc +folded-bits+)                       ;; 20
    acc))                                          ;; total = 1147

;; 4. deftype / the / locally / declare, char/schar, rotatef/shiftf
(deftype u32-word () '(unsigned-byte 32))
(deftype u32-buf (n) `(simple-array u32-word (,n)))
(deftype f64-val () 'double-float)

(defun test-deftype-places ()
  (let ((acc 0)
        (arr (make-array 3 :element-type 'u32-word :initial-contents '(10 20 30)))
        (s "ABCD")
        (a 1)
        (b 2)
        (c 3)
        (w #x12))
    (locally
      (declare (type (u32-buf 3) arr))
      (let ((old (shiftf (aref arr 0) (aref arr 1) (the u32-word 99))))
        (incf acc (+ old (aref arr 0) (aref arr 1) (aref arr 2)))) ;; 10+20+99+30 = 159
      (incf acc (+ (array-total-size arr) (array-dimension arr 0)))) ;; 3+3 = 6
    ;; deftype double-float transparency
    (let ((fv (the f64-val (+ (the f64-val 2.5d0) (the f64-val 3.5d0)))))
      (declare (type f64-val fv))
      (incf acc (truncate fv)))                    ;; 6
    ;; schar / char / char-code / code-char
    (incf acc (+ (char-code (schar s 0))
                 (char-code (char s 1))
                 (char-code (schar s 2))
                 (char-code (char s 3))))          ;; 266
    (incf acc (char-code (code-char (+ (char-code #\A) 5)))) ;; 70
    ;; rotatef on 3 locals -> (2, 3, 1)
    (rotatef a b c)
    (incf acc (+ (* a 100) (* b 10) c))            ;; 231
    ;; rotatef on two (ldb ...) bitfield places -> #x12 becomes #x21 = 33
    (rotatef (ldb (byte 4 0) w) (ldb (byte 4 4) w))
    (incf acc w)                                   ;; 33
    acc))                                          ;; total = 771

(define-entry main "main" ()
  (+ (test-optional)
     (test-byte-fields)
     (test-bitwise)
     (test-deftype-places)))
