;;;; run.lisp - Shared assertion helpers for rogue_enc and rogue_sem.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rogue)

(defvar *rogue-checks* 0)
(defvar *rogue-fails* 0)

(defun check-eq (label got want)
  (incf *rogue-checks*)
  (if (equal got want)
      t
      (progn
        (incf *rogue-fails*)
        (format t "FAIL ~A: got ~S, want ~S~%" label got want)
        nil)))

(defun check-true (label pred)
  (check-eq label (not (not pred)) t))

(defun rogue-exec-igrp (usc form)
  "Assemble and execute a single instruction group FORM on USC at pc=0."
  (setf (rogue-usc-pc usc) 0
        (rogue-usc-npc usc) 0
        (rogue-usc-exc usc) 0
        (rogue-usc-stop usc) 0)
  (rogue-load-program usc (rogue-assemble (list form)))
  (rogue-step usc)
  usc)

(defun finish-suite (name)
  (format t "~A: ~D checks, ~D failed~%" name *rogue-checks* *rogue-fails*)
  (when (> *rogue-fails* 0)
    (error "~A: ~D failed" name *rogue-fails*)))
