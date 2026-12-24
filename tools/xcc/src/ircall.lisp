;;;; ircall.lisp - the shared IR: a call, and the two ends of a function
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; lower.c's convention (ir.lisp's registers, README.md "The lowering"), which every front end shares. A
;;;; front end says which of its own registers a call must keep, as forms that the macros put in place.

(in-package :xcc)

(defun ir-save-values (d op)
  "the values below D to the frame's first slots (st) or back (ld)"
  (declare (type (unsigned-byte 32) d op))
  (dotimes (j d)
    (ir-transfer op 3 (rr j) +r-sp+ (+ 8 (* 8 j)))
    (ir-saved-slot)))

;; macros, so that a front end's KEEP and RESTORE are code in place: no function is passed when xcc runs
(defmacro ir-keep-across (d keep)
  "before a call with D values in use: they go to the frame, then KEEP keeps the front end's own registers"
  `(progn
     (ir-save-values ,d +ir-save+)
     (when (> ,d (lw fsave)) (setf (lw fsave) ,d))
     ,keep))

(defmacro ir-bring-back (d restore)
  "after it: the result to R(d), then RESTORE, then the D values below"
  `(progn
     (ir-move (rr ,d) 0)
     ,restore
     (ir-save-values ,d +ir-restore+)))

(defun ir-sys-values (n d k na)
  "the system call K with the NA values in R(d) up; its result is R(d). The values below are kept."
  (declare (type (unsigned-byte 32) n d na) (type (signed-byte 64) k))
  (ir-keep-across d (keep n +ir-save+))
  (dotimes (i na) (ir-move i (rr (+ d i))))
  (ir-sys k)
  (ir-bring-back d (keep n +ir-restore+))
  0)

(defun ir-prologue (frame)
  "a function's start: its frame of FRAME bytes, the return address kept"
  (declare (type (signed-byte 64) frame))
  (ir-lea +r-sp+ +r-sp+ (- frame))
  (ir-store 3 +r-lr+ +r-sp+ 0)
  0)

(defun ir-epilogue (frame)
  "its end: the return address and the frame back, and the return"
  (declare (type (signed-byte 64) frame))
  (ir-load 3 +r-lr+ +r-sp+ 0)
  (ir-lea +r-sp+ +r-sp+ frame)
  (ir-jump +r-lr+)
  0)

(defun ir-callee-saved (mask base way)
  "the callee-saved registers of MASK, to the frame's place BASE (+ir-save+) or back (+ir-restore+)"
  (declare (type (unsigned-byte 32) mask base way))
  (let ((j 0))
    (declare (type (unsigned-byte 32) j))
    (dotimes (k 8)
      (when (/= (logand mask (ash 1 k)) 0)
        (ir-transfer way 3 (+ +r-cs+ k) +r-sp+ (ir-frame-off (+ base (* 8 j))))
        (setq j (+ j 1)))))
  0)
