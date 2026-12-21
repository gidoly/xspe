;;;; bpmp_present_stub.lisp - minimal :present stub for headless nx_bpmp_step evaluation test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :present
  (:use :cl)
  (:export #:present-picture #:present-picture-put #:present-show #:present-show-black))
(in-package :present)

(defun present-picture (w h) (declare (ignore w h)) 0)
(defun present-picture-put (i px) (declare (ignore i px)) nil)
(defun present-show () nil)
(defun present-show-black () nil)
