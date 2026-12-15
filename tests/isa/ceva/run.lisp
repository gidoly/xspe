;;;; run.lisp - Helpers for CEVA XpertTeak DSP ISA tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defvar *fails* 0)
(defvar *checks* 0)

(defun poke-bytes (at bytes)
  (loop for b in bytes
        for a from at
        do (mem-write 8 a b :little))
  at)

(defun setup (forms &key (pc 0))
  (poke-bytes (* 2 pc) (ceva-assemble forms pc))
  (let ((cpu (make-ceva)))
    (ceva-start cpu pc)
    cpu))

(defun steps (cpu &optional (n 1))
  (dotimes (i n)
    (ceva-step cpu))
  cpu)

(defun want (what got expected)
  (incf *checks*)
  (format t "~48A ~X~:[  WRONG, want ~X~;~]~%"
          what got (= got expected) expected)
  (unless (= got expected)
    (incf *fails*)))

(defun summary ()
  (format t "~D checks, ~D wrong~%" *checks* *fails*))
