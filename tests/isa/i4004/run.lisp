;;;; run.lisp - Test helpers for Intel 4004 ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.i4004)

(defvar *fails* 0)
(defvar *checks* 0)

(defun poke-bytes (at bytes)
  (loop for b in bytes
        for a from at
        do (mem-write 8 a b))
  at)

(defun setup (forms &key (pc 0))
  (multiple-value-bind (bytes labels) (i4004-assemble forms pc)
    (poke-bytes pc bytes)
    (let ((cpu (make-i4004)))
      (i4004-start cpu pc)
      (values cpu labels))))

(defun want (what got expected)
  (incf *checks*)
  (format t "~48A ~X~:[  WRONG, want ~X~;~]~%"
          what got (= got expected) expected)
  (unless (= got expected)
    (incf *fails*)))

(defun summary ()
  (format t "~D checks, ~D wrong~%" *checks* *fails*))
