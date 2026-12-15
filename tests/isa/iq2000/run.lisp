;;;; run.lisp - Helpers for IQ2000/IQ10 ISA tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.iq2000)

(defvar *fails* 0)
(defvar *checks* 0)

(defun poke-bytes (at bytes)
  (loop for b in bytes
        for a from at
        do (mem-write 8 a b :big))
  at)

(defun poke32 (a v) (mem-write 32 a (logand v #xFFFFFFFF) :big))
(defun peek32 (a) (mem-read 32 a :big))
(defun peek16 (a) (mem-read 16 a :big))
(defun peek8 (a) (mem-read 8 a :big))

(defun setup (forms &key (pc #x1000))
  (poke-bytes pc (iq2000-assemble forms pc))
  (let ((cpu (make-iq2000)))
    (iq2000-start cpu pc)
    cpu))

(defun steps (cpu &optional (n 1))
  (dotimes (i n)
    (iq2000-step cpu))
  cpu)

(defun gr (cpu r) (aref (iq2000-gr cpu) r))
(defun set-gr (cpu r v)
  (when (/= r 0)
    (setf (aref (iq2000-gr cpu) r) (logand v #xFFFFFFFF))))

(defun want (what got expected)
  (incf *checks*)
  (format t "~48A ~8,'0X~:[  WRONG, want ~8,'0X~;~]~%"
          what got (= got expected) expected)
  (unless (= got expected)
    (incf *fails*)))

(defun summary ()
  (format t "~D checks, ~D wrong~%" *checks* *fails*))
