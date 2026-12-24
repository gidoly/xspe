;;;; front.lisp - shared link and IR helpers for non-C front ends (Rust, C++)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Rust (rsfront.lisp) and C++ (cxfront.lisp) both lower checked functions through the shared IR into the
;;;; image of the C units. The shared bookkeeping lives here so neither front end duplicates it.

(in-package :xcc)

(defvar *fe-no-opt* 0)
(defvar *rs-file* 0 "the .rs file of this link, 0 when there is none")
(defvar *cx-file* 0 "the C++ file of this link, 0 when there is none")

(defun fe-c-label (name)
  "the label of the C function NAME, 0 when no file defines it"
  (declare (type (unsigned-byte 32) name))
  (let ((dk (def-find name)))
    (declare (type (unsigned-byte 32) dk))
    (if (= dk 0) 0 (lw fnlab (lw def-sym dk)))))

(defun fe-bind-main (lab)
  "bind non-static C declarations of main to LAB -> 1, or 2 when a C unit also defines main"
  (declare (type (unsigned-byte 32) lab))
  (let ((s (tx nscr)) (main 0))
    (declare (type (unsigned-byte 32) s main))
    (scr-lit "main")
    (setq main (sym-intern-scr s 4))
    (setf (tx nscr) s)
    (when (/= (def-find main) 0) (return-from fe-bind-main 2))
    (dotimes (k (un n))
      (loop for i from (un sym0 k) below (un nsym k)
            do (when (and (= (sy kind i) +cs-func+) (= (sy name i) main) (/= (sy stclass i) +st-static+))
                 (setf (lw fnlab i) lab)))))
  1)

(defun fe-function-begin ()
  "begin lowering a function of a non-C front end through the shared IR"
  ;; the optimizer is the C front end's: these words are as they are written
  (setq *fe-no-opt* (lw no-opt))
  (setf (lw no-opt) 1 (lw floc) 0 (lw fhigh) 0 (lw fsave) 0 (lw fname) 0)
  (ir-function-begin))

(defun fe-frame-bytes ()
  "frame bytes of the function being lowered in the current pass"
  (if (= (lw pass) 2) (frame-bytes (lw saves (lw fi)) (lw locs (lw fi))) 16))

(defun fe-function-end ()
  "finish lowering a function of a non-C front end"
  (ir-function-end (lw ndbg))
  (let ((fi (lw fi)))
    (declare (type (unsigned-byte 32) fi))
    (when (= (lw pass) 1)
      (setf (lw locs fi) (lw fhigh) (lw saves fi) 0)
      (when (and (> (frame-bytes 0 (lw fhigh)) 32752) (= (lw big fi) 0))
        (setf (lw big fi) 1 (lw big-new) 1)))
    (setf (lw fi) (+ fi 1) (lw no-opt) *fe-no-opt*)))
