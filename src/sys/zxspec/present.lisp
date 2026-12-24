;;;; present.lisp - ZX Spectrum 48K 320x240 picture: hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.zxspec)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun zx-size () (+ +screen-w+ (ash +screen-h+ 16)))

(defun screen-pixel (x y)
  "screen pixel at (X, Y) as #x00RRGGBB"
  (declare (type u32 x y))
  (zx-rows-pixel x y))

(define-picture-hash zx-frame-hash (zx-size) (x y) (screen-pixel x y))

(declaim (notinline zx-show))
(defun zx-show ()
  "show the screen: nothing without a presenter"
  nil)

(defun zx-frame ()
  "a frame ended: shown, hashed when asked"
  (picture-frame-end *frames* 1 zx-show *hash-every* zx-frame-hash (zx-size))
  nil)
