;;;; lw10_defhost.lisp - DEFHOST FFI extern prototypes and calls
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defhost host-test-add ((a s64) (b s64)) s64
  (+ (* a 3) b))

(defhost host-test-mix ((x u32) (y u32)) u32
  (+ (logxor x (ash y 3)) 17))

(defhost host-test-sink ((v s64)) nil
  (declare (ignore v))
  nil)

(defhost host-test-get () s64
  0)

(defparameter *dh-order* 0)

(defun dh-step (v)
  (declare (type s64 v))
  (setq *dh-order* (+ (* *dh-order* 10) v))
  v)

(define-entry main "main" ()
  (host-write-dec (host-test-add (dh-step 4) (dh-step 7))) (host-newline)
  (host-write-dec *dh-order*) (host-newline)
  (host-write-udec (host-test-mix 123 45)) (host-newline)
  (host-test-sink 3)
  (host-test-sink 8)
  (host-test-sink 5)
  (host-write-dec (host-test-get)) (host-newline)
  0)
