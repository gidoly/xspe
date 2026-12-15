;;;; run.lisp - Helpers for Ubicom IP2K ISA tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ip2k)

(defvar *fails* 0)
(defvar *checks* 0)

(defun poke-bytes (at bytes)
  (loop for b in bytes
        for a from at
        do (mem-write 8 a b :big))
  at)

(defun setup (forms &key (pc 0))
  (poke-bytes (* 2 pc) (ip2k-assemble forms pc))
  (let ((cpu (make-ip2k)))
    (ip2k-start cpu pc)
    cpu))

(defun steps (cpu &optional (n 1))
  (dotimes (i n)
    (ip2k-step cpu))
  cpu)

(defun want (what got expected)
  (incf *checks*)
  (format t "~48A ~4,'0X~:[  WRONG, want ~4,'0X~;~]~%"
          what got (= got expected) expected)
  (unless (= got expected)
    (incf *fails*)))

(defun summary ()
  (format t "~D checks, ~D wrong~%" *checks* *fails*))
