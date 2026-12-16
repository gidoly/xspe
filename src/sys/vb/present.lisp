;;;; present.lisp - Virtual Boy picture hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.vb)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun vb-size () (+ *screen-w* (ash *screen-h* 16)))

(defun screen-pixel (x y)
  (declare (type u32 x y))
  (mem-read 32 (+ +screen+ (* 4 (+ x (* *screen-w* y)))) :le))

(define-picture-hash vb-frame-hash (vb-size) (x y) (screen-pixel x y))

(declaim (notinline vb-show))
(defun vb-show () nil)

(defun vb-frame ()
  (picture-frame-end *frames* 1 vb-show *hash-every* vb-frame-hash (vb-size))
  nil)
