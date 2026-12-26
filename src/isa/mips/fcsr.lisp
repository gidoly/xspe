;;;; fcsr.lisp - FCR31's exception fields and rounding mode, shared by the IEEE FPUs: the VR4300's and the Allegrex's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [MIPSIV] "FCR31": RM bits 1..0 (nearest, zero, +inf, -inf), Flags 6..2,
;;;; Enables 11..7, Cause 16..12, each I U O Z V from its lowest bit. An
;;;; operation's conditions set their Cause bits; an enabled one raises the
;;;; floating-point exception (FPE), the others accumulate in Flags. What each
;;;; FPU does around them (the VR4300's unimplemented operations, fpu4k.lisp;
;;;; the Allegrex's, allegrex.lisp) is its own.

(in-package :isa.mips)

(defconstant +fcsr-i+ 1)                ; inexact
(defconstant +fcsr-u+ 2)                ; underflow
(defconstant +fcsr-o+ 4)                ; overflow
(defconstant +fcsr-z+ 8)                ; division by zero
(defconstant +fcsr-v+ 16)               ; invalid
(defconstant +fcsr-cause+ #x3F000)      ; Cause, with the VR4300's E (unimplemented)

(defun mips-fp-raise (cpu bits)
  "signal the IEEE conditions BITS (I U O Z V): each sets its Cause bit;
   the enabled ones raise the FPE (-> 1), the others set their Flag (-> 0)"
  (declare (type mips cpu) (type (unsigned-byte 8) bits))
  (let* ((f (mips-fcr31 cpu)) (enabled (bit-field f 7 5)))
    (setf (mips-fcr31 cpu) (logior f (ash bits 12) (ash (logand bits (wrap 5 (lognot enabled))) 2)))
    (if (/= (logand bits enabled) 0)
        (progn (with-isa (mips) (raise :float)) 1)
        0)))

(defmacro mips-fp-flags (flags)
  "core's IEEE flags (float.lisp: invalid 1, divide 2, overflow 4,
   underflow 8, inexact 16) as FCR31's (I 1, U 2, O 4, Z 8, V 16)"
  (let ((fl (gensym "FL")))
    `(let ((,fl ,flags))
       (logior (if (/= (logand ,fl +fflag-invalid+) 0) +fcsr-v+ 0)
               (if (/= (logand ,fl +fflag-divzero+) 0) +fcsr-z+ 0)
               (if (/= (logand ,fl +fflag-overflow+) 0) +fcsr-o+ 0)
               (if (/= (logand ,fl +fflag-underflow+) 0) +fcsr-u+ 0)
               (if (/= (logand ,fl +fflag-inexact+) 0) +fcsr-i+ 0)))))

;; FCR31.RM as core's rounding mode code (float.lisp: 0 nearest even, 2
;; toward zero, 3 toward +inf, 4 toward -inf)
(defmacro fp-rm ()
  (let ((m (gensym "RM")))
    `(let ((,m (bit-field (mips-fcr31 cpu) 0 2)))
       (cond ((= ,m 0) 0) ((= ,m 1) 2) ((= ,m 2) 3) (t 4)))))


(defmacro fp-clear-cause ()
  '(setf (mips-fcr31 cpu) (logand (mips-fcr31 cpu) (wrap 32 (lognot +fcsr-cause+)))))

