;;;; run.lisp - Helpers for TI PRU ISA tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pru)

(defvar *fails* 0)
(defvar *checks* 0)

(defun poke-bytes (at bytes)
  (loop for b in bytes
        for a from at
        do (mem-write 8 a b :little))
  at)

(defun setup (forms &key (pc #x1000))
  (poke-bytes pc (pru-assemble forms pc))
  (let ((cpu (make-pru)))
    (pru-start cpu pc)
    cpu))

(defun steps (cpu &optional (n 1))
  (dotimes (i n)
    (pru-step cpu))
  cpu)

(defun want (what got expected)
  (incf *checks*)
  (format t "~48A ~8,'0X~:[  WRONG, want ~8,'0X~;~]~%"
          what got (= got expected) expected)
  (unless (= got expected)
    (incf *fails*)))

(defun summary ()
  (format t "~D checks, ~D wrong~%" *checks* *fails*)
  (when (> *fails* 0)
    (error "pru_sem: ~D check(s) failed" *fails*)))
