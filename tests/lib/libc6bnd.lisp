;;;; libc6bnd.lisp - a binding of src/lib/libc with 6-bit characters and 18-bit addresses, as a CDC's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :libc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *libc-bound* t))
(libc-choose :compare :difference)

(deftype libc-obj () '(unsigned-byte 18))
(deftype libc-str () '(unsigned-byte 18))
(deftype libc-place () '(unsigned-byte 18))
(deftype libc-size () '(unsigned-byte 18))
(deftype libc-int () '(signed-byte 60))
(deftype libc-uint () '(unsigned-byte 60))
(deftype libc-uchar () '(unsigned-byte 6))

;; the store, one address a character; address 0 is no object's
(declaim (type (simple-array (unsigned-byte 6) (512)) *c6*)
         (type (simple-array (unsigned-byte 18) (4)) *c6-places*)
         (type (unsigned-byte 18) *c6-tok*))
(defparameter *c6* (make-array 512 :element-type '(unsigned-byte 6) :initial-element 0))
(defparameter *c6-places* (make-array 4 :element-type '(unsigned-byte 18) :initial-element 0))
(defparameter *c6-tok* 0)

(defmacro uc (p i) `(aref *c6* (+ ,p ,i)))
(defmacro set-uc (p i v) `(setf (aref *c6* (+ ,p ,i)) ,v))
(defmacro vset-uc (p i v) `(setf (aref *c6* (+ ,p ,i)) ,v))
(defmacro to-uc (c) `(ldb (byte 6 0) ,c))
(defmacro char-of (c) `(ldb (byte 6 0) ,c))
(defmacro p+ (p i) `(+ ,p ,i))
(defmacro p- (q p) `(- ,q ,p))
(defmacro p= (a b) `(= ,a ,b))
(defmacro null-ptr () 0)
(defmacro nullp (p) `(= ,p 0))
(defmacro inside-p (d s n) `(and (> ,d ,s) (< (- ,d ,s) ,n)))
(defmacro place-get (pl) `(aref *c6-places* ,pl))
(defmacro place-set (pl v) `(setf (aref *c6-places* ,pl) ,v))
(defmacro strtok-state () '*c6-tok*)
(defmacro set-strtok-state (v) `(setq *c6-tok* ,v))
