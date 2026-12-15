;;;; run.lisp - Helpers for Xstormy16 ISA tests: memory pokes, steps, register checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.xstormy16)

(defvar *fails* 0)
(defvar *checks* 0)

(defun poke-bytes (at bytes)
  (loop for b in bytes for a from at do (mem-write 8 a b :le))
  at)
(defun poke16 (a v) (mem-write 16 a (ldb (byte 16 0) v) :le))
(defun poke32 (a v) (mem-write 32 a (ldb (byte 32 0) v) :le))
(defun peek8 (a) (mem-read 8 a :le))
(defun peek16 (a) (mem-read 16 a :le))

(defun setup (forms &key (pc #x1000) (sp #x4000))
  "Create a Xstormy16 CPU at PC with SP, assembling FORMS at PC."
  (poke-bytes pc (xstormy16-assemble forms pc))
  (let ((cpu (make-xstormy16)))
    (xstormy16-start cpu pc sp)
    cpu))

(defun steps (cpu &optional (n 1))
  (dotimes (i n) (xstormy16-step cpu))
  cpu)

(defun gr (cpu n) (aref (xstormy16-gr cpu) n))
(defun set-gr (cpu n v) (setf (aref (xstormy16-gr cpu) n) (ldb (byte 16 0) v)))

(defun want (what got expected)
  (incf *checks*)
  (format t "~48A ~4,'0X~:[  WRONG, want ~4,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun summary ()
  (format t "~D checks, ~D wrong~%" *checks* *fails*))
