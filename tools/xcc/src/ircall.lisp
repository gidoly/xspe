;;;; ircall.lisp - the shared IR: a call, and the two ends of a function
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; lower.c's convention (ir.lisp's registers, README.md "The lowering"), which every front end shares. A
;;;; front end says which of its own registers a call must keep, as forms that the macros put in place. It says
;;;; which values are arguments and results; where each goes is here. A language still decides what a value is:
;;;; its promotions and conversions, which arguments are named, and that a named aggregate is the address of a
;;;; copy the callee owns.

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

;;; ---- the caller's side ----------------------------------------------------------------------------------
;;; The first named arguments are in the argument registers. The rest are in an area of the caller's frame, a
;;; slot of 8 bytes or more each: the named ones, then the variable ones, an aggregate among these as its
;;; bytes. AT is the next free place of the area.

(defun ir-slot-bytes (bytes)
  "the bytes of the area that a value of BYTES bytes takes"
  (declare (type (unsigned-byte 32) bytes))
  (* (ceiling bytes 8) 8))

(defun ir-args-area (named nreg vbytes)
  "the area of a call with NAMED named arguments, NREG of them in registers, and VBYTES bytes of variable
   ones -> its place"
  (declare (type (unsigned-byte 32) named nreg vbytes))
  (ir-frame-alloc (+ (* 8 (- named nreg)) vbytes) 8))

(defun ir-arg-word (r at)
  "the scalar in R to the area's place AT -> the next place"
  (declare (type (unsigned-byte 32) r at))
  (ir-store 3 r +r-sp+ (ir-frame-off at))
  (+ at 8))

(defun ir-arg-block (at src size align d)
  "the SIZE bytes at the address in SRC to the area's place AT; R(d) up are free -> the next place"
  (declare (type (unsigned-byte 32) at src size align d))
  (ir-lea (rr d) +r-sp+ (ir-frame-off at))
  (ir-copy (rr d) src size align (+ d 1))
  (+ at (ir-slot-bytes size)))

(defun ir-pass-args (d nreg stack area block res)
  "just before a call: the NREG values in R(d) up to the argument registers; with STACK, the address of the
   area at the frame's place AREA; with BLOCK, that of RES, where the aggregate result goes"
  (declare (type (unsigned-byte 32) d nreg area res))
  (dotimes (i nreg) (ir-move i (rr (+ d i))))
  (when stack (ir-lea +r-va+ +r-sp+ (ir-frame-off area)))
  (when block (ir-lea +r-res+ +r-sp+ (ir-frame-off res))))

(defun ir-pass-result-ptr (at)
  "just before a call: the address in the frame's place AT is where the aggregate result goes"
  (declare (type (unsigned-byte 32) at))
  (ir-load 3 +r-res+ +r-sp+ (ir-frame-off at)))

;;; ---- the callee's side ----------------------------------------------------------------------------------

(defun ir-param (i w)
  "the register that holds the parameter I, of width code W, at the function's start: its argument register,
   or R(0) with the value loaded from the caller's area"
  (declare (type (unsigned-byte 32) i w))
  (if (< i +maxarg+)
      i
      (progn (ir-load w (rr 0) +r-va+ (* 8 (- i +maxarg+)))
             (rr 0))))

(defun ir-save-result ()
  "a function with an aggregate result keeps the address the caller gave -> the frame's place of it"
  (let ((at (ir-frame-alloc 8 8)))
    (declare (type (unsigned-byte 32) at))
    (ir-store 3 +r-res+ +r-sp+ (ir-frame-off at))
    at))

(defun ir-save-va (np)
  "a function with NP named parameters and variable arguments keeps the address of the variable ones, which
   follow the named ones of the area -> the frame's place of it"
  (declare (type (unsigned-byte 32) np))
  (let ((at (ir-frame-alloc 8 8)))
    (declare (type (unsigned-byte 32) at))
    (when (> np +maxarg+) (ir-lea +r-va+ +r-va+ (* 8 (- np +maxarg+))))
    (ir-store 3 +r-va+ +r-sp+ (ir-frame-off at))
    at))

(defun ir-va-start (r at)
  "R = the address of the variable arguments that IR-SAVE-VA kept at AT"
  (declare (type (unsigned-byte 32) r at))
  (ir-load 3 r +r-sp+ (ir-frame-off at)))

(defun ir-return-value (r)
  "the scalar result of the function is in R"
  (declare (type (unsigned-byte 32) r))
  (ir-move 0 r))

(defun ir-return-block (at size align)
  "the aggregate result of the function: the SIZE bytes at the address in R(0) go where the caller said (the
   place AT of IR-SAVE-RESULT), and that address is the result"
  (declare (type (unsigned-byte 32) at size align))
  (ir-load 3 (rr 1) +r-sp+ (ir-frame-off at))
  (ir-copy (rr 1) (rr 0) size align 2)
  (ir-move 0 (rr 1)))

(defun ir-sys-values (n d k na)
  "the system call K with the NA values in R(d) up; its result is R(d). The values below are kept."
  (declare (type (unsigned-byte 32) n d na) (type (signed-byte 64) k))
  (ir-keep-across d (keep n +ir-save+))
  (ir-pass-args d na nil 0 nil 0)
  (ir-sys k)
  (ir-bring-back d (keep n +ir-restore+))
  0)

(defun ir-prologue (frame)
  "a function's start: its frame of FRAME bytes, the return address kept"
  (declare (type (signed-byte 64) frame))
  (ir-unwind-function)
  (ir-lea +r-sp+ +r-sp+ (- frame))
  (ir-store 3 +r-lr+ +r-sp+ 0)
  0)

(defun ir-epilogue (frame)
  "its end: the return address and the frame back, and the return"
  (declare (type (signed-byte 64) frame))
  (ir-load 3 +r-lr+ +r-sp+ 0)
  (ir-lea +r-sp+ +r-sp+ frame)
  (ir-jump +r-lr+)
  (ir-stubs)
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
