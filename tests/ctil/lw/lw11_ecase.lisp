;;;; lw11_ecase.lisp - ECASE single & multi-key dispatch (beyond btil's ERROR-less runtime)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun test-ecase (k)
  (declare (type s64 k))
  (ecase k
    (-5 55)
    (10 100)
    ((20 30) 250)))

(define-entry main "main" ()
  (host-write-dec (test-ecase -5)) (host-newline)
  (host-write-dec (test-ecase 10)) (host-newline)
  (host-write-dec (test-ecase 20)) (host-newline)
  (host-write-dec (test-ecase 30)) (host-newline)
  0)
