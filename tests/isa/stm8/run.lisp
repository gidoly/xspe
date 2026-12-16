;;;; run.lisp - Shared assertion helpers for stm8_enc and stm8_sem evaluation tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.stm8)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check-eq (label got want)
  (if (equal got want)
      (incf *pass*)
      (progn
        (incf *fail*)
        (format t "FAIL ~A: got ~S, want ~S~%" label got want))))

(defun check-true (label pred)
  (if pred
      (incf *pass*)
      (progn
        (incf *fail*)
        (format t "FAIL ~A~%" label))))

(defun finish-suite (name)
  (format t "~A: ~D passed, ~D failed~%" name *pass* *fail*)
  (when (> *fail* 0)
    (error "~A: ~D failed" name *fail*)))
