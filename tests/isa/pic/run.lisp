;;;; run.lisp - Shared test harness for pic_enc and pic_sem.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pic)

(defvar *pic-fails* 0)
(defvar *pic-checks* 0)

(defun pic-want (what got expected)
  (incf *pic-checks*)
  (if (equal got expected)
      t
      (progn
        (incf *pic-fails*)
        (format t "FAIL ~A: got ~S, want ~S~%" what got expected)
        nil)))

(defun pic-exec-one (cpu form &optional (pc 0))
  "Assemble and execute a single PIC instruction FORM on CPU at PC."
  (setf (pic-pc cpu) pc
        (pic-npc cpu) (logand (1+ pc) #x7FFF)
        (pic-skip cpu) 0
        (pic-exc cpu) 0
        (pic-stop cpu) 0)
  (let ((w (car (pic-assemble (list form) pc))))
    (pic-execute cpu w))
  cpu)

(defun pic-finish (suite)
  (format t "~A: ~D checks, ~D failed~%" suite *pic-checks* *pic-fails*)
  (when (> *pic-fails* 0)
    (error "~A: ~D failed" suite *pic-fails*)))
