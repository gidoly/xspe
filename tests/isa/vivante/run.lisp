;;;; run.lisp - Shared assertion helpers for vivante_enc and vivante_sem.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.vivante)

(defvar *viv-checks* 0)
(defvar *viv-fails* 0)

(defun check-eq (label got want)
  (incf *viv-checks*)
  (if (equal got want)
      t
      (progn
        (incf *viv-fails*)
        (format t "FAIL ~A: got ~S, want ~S~%" label got want)
        nil)))

(defun check-true (label pred)
  (check-eq label (not (not pred)) t))

(defun viv-exec-insn (gpu form)
  "Assemble and execute a single 128-bit Vivante instruction FORM on GPU at pc=0."
  (setf (viv-gpu-pc gpu) 0
        (viv-gpu-npc gpu) 0
        (viv-gpu-exc gpu) 0
        (viv-gpu-stop gpu) 0)
  (viv-load-program gpu (viv-assemble (list form)))
  (viv-step gpu)
  gpu)

(defun finish-suite (name)
  (format t "~A: ~D checks, ~D failed~%" name *viv-checks* *viv-fails*)
  (when (> *viv-fails* 0)
    (error "~A: ~D failed" name *viv-fails*)))
