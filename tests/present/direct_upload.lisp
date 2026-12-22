;;;; direct_upload.lisp - checks core:gfx-direct-upload-eligible-p policy.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :direct-upload-test (:use :cl :core))
(in-package :direct-upload-test)

(defvar *fails* 0)

(defun check (name got want)
  (unless (equal (not (null got)) (not (null want)))
    (incf *fails*)
    (format t "FAIL ~A: got ~S want ~S~%" name got want)))

(check "eligible-2d" (gfx-direct-upload-eligible-p 1 0 0 0 0 1) t)
(check "no-cap" (gfx-direct-upload-eligible-p 0 0 0 0 0 1) nil)
(check "reject-depth" (gfx-direct-upload-eligible-p 1 1 0 0 0 1) nil)
(check "reject-rt" (gfx-direct-upload-eligible-p 1 0 1 0 0 1) nil)
(check "reject-3d" (gfx-direct-upload-eligible-p 1 0 0 1 0 1) nil)
(check "reject-cube" (gfx-direct-upload-eligible-p 1 0 0 0 1 1) nil)
(check "reject-bad-fmt" (gfx-direct-upload-eligible-p 1 0 0 0 0 0) nil)
(check "astc-passthrough-on" (gfx-astc-passthrough-eligible-p +gfx-cap-astc-ldr+ 1) t)
(check "astc-passthrough-no-cap" (gfx-astc-passthrough-eligible-p 0 1) nil)
(check "astc-passthrough-not-astc" (gfx-astc-passthrough-eligible-p +gfx-cap-astc-ldr+ 0) nil)

(if (= *fails* 0)
    (format t "direct_upload: PASS~%")
    (error "direct_upload: ~D FAILED" *fails*))
