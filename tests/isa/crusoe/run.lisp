;;;; run.lisp - test harness helpers for Transmeta Crusoe evaluation tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

(defvar *pass* 0)
(defvar *fail* 0)

(defun chk (label got want)
  (if (equal got want)
      (incf *pass*)
      (progn
        (incf *fail*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

(defun summary (suite)
  (format t "~A: ~D passed, ~D failed~%" suite *pass* *fail*)
  (unless (= *fail* 0) (error "~A had ~D failures" suite *fail*)))

(defun mkcpu (&optional (pc #x100) (sp #x1000))
  (let ((cpu (make-crusoe-cpu)))
    (crusoe-start cpu pc sp)
    cpu))
