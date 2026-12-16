;;;; present.lisp - Dreamcast picture hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun dreamcast-size () (+ *screen-w* (ash *screen-h* 16)))

(defun screen-pixel (x y)
  (declare (type u32 x y))
  (mem-read 32 (+ +screen+ (* 4 (+ x (* *screen-w* y)))) :le))

(define-picture-hash dreamcast-frame-hash (dreamcast-size) (x y) (screen-pixel x y))

(declaim (notinline dreamcast-show))
(defun dreamcast-show () nil)

(defun dreamcast-frame ()
  (picture-frame-end *frames* 1 dreamcast-show *hash-every* dreamcast-frame-hash (dreamcast-size))
  nil)
