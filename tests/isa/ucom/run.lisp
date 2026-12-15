;;;; run.lisp - Helpers for uCOM-4 ISA tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isa.ucom)

(defvar *fails* 0)
(defvar *checks* 0)

(defun poke-bytes (at bytes)
  (loop for b in bytes
        for a from at
        do (mem-write 8 a b :le)))

(defun setup (forms &key (pc 0))
  (poke-bytes pc (ucom-assemble forms pc))
  (let ((cpu (make-ucom)))
    (ucom-start cpu pc)
    cpu))

(defun steps (cpu &optional (n 1))
  (dotimes (i n)
    (ucom-step cpu))
  cpu)

(defun ram-at (cpu addr)
  (logand (aref (ucom-ram cpu) addr) #xF))

(defun want (what got expected)
  (incf *checks*)
  (format t "~44A ~4,'0X~:[  WRONG, want ~4,'0X~;~]~%"
          what got (= got expected) expected)
  (unless (= got expected)
    (incf *fails*)))

(defun summary ()
  (format t "~D checks, ~D wrong~%" *checks* *fails*))
