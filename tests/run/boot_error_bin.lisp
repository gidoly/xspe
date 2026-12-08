;;;; boot_error_bin.lisp - lowered kit binary smoke check for boot failure output (src/run/machine.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :run)

(define-machine-options "IMAGE: test")
(defun machine-boot () fmt-e-io)
(define-machine-entry)
