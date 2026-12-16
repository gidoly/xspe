;;;; run.lisp - Shared assertion helpers for videocore_enc and videocore_sem.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.videocore)

(defvar *vc4-checks* 0)
(defvar *vc4-fails* 0)

(defun check-eq (label got want)
  (incf *vc4-checks*)
  (if (equal got want)
      t
      (progn
        (incf *vc4-fails*)
        (format t "FAIL ~A: got ~S, want ~S~%" label got want)
        nil)))

(defun check-true (label pred)
  (check-eq label (not (not pred)) t))

(defun vc4-exec-bytes (cpu bytes &optional (org #x1000))
  "Load BYTES at ORG and execute one instruction."
  (setf (vc4-cpu-pc cpu) org
        (vc4-cpu-npc cpu) org
        (vc4-cpu-exc cpu) 0
        (vc4-cpu-stop cpu) 0)
  (vc4-load-program bytes org)
  (vc4-step cpu)
  cpu)

(defun finish-suite (name)
  (format t "~A: ~D checks, ~D failed~%" name *vc4-checks* *vc4-fails*)
  (when (> *vc4-fails* 0)
    (error "~A: ~D failed" name *vc4-fails*)))
