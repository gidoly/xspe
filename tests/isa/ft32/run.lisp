;;;; run.lisp - Helpers for FTDI FT32 ISA tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ft32)

(defvar *fails* 0)
(defvar *checks* 0)

(defun poke-bytes (at bytes)
  (loop for b in bytes
        for a from at
        do (mem-write 8 a b :little))
  at)

(defun poke-string (at str)
  (loop for ch across str
        for a from at
        do (mem-write 8 a (char-code ch) :little))
  (mem-write 8 (+ at (length str)) 0 :little)
  at)

(defun setup (forms &key (pc #x1000))
  (poke-bytes pc (ft32-assemble forms pc))
  (let ((cpu (make-ft32)))
    (ft32-start cpu pc)
    cpu))

(defun steps (cpu &optional (n 1))
  (dotimes (i n)
    (ft32-step cpu))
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
    (error "ft32_sem: ~D check(s) failed" *fails*)))
