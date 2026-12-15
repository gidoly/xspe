;;;; prog.lisp - A uCOM guest program assembled with ucom-assemble, run via eval and C99 lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ucom)

(defconstant +org+ 0)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *prog-forms*
    `(start
      (ldz 0) (li 0) (s)
      (ldz 1) (li 4) (s)
      sumloop
      (ldz 0) (li 3) (ad) (nop) (s)
      (ldz 1) (lm 0) (dec) (nop) (s)
      (ci 0) (jcp sumloop)
      (cal dbl)
      (ocd #xA5)
      (li 7) (oe)
      done (jcp done)
      dbl
      (ldz 2) (li 5) (s)
      (ldz 0) (lm 0) (cma)
      (ldz 3) (s)
      (rt))))

(defun show-reg (name v)
  (declare (type (unsigned-byte 8) v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 2))

(defvar *cpu* (make-ucom))
(declaim (type ucom *cpu*))

(defmacro store-prog ()
  `(progn ,@(loop for b in (ucom-assemble *prog-forms* +org+) for a from +org+
                  collect `(mem-write 8 ,a ,b :le))))

(defmacro end-pc ()
  (cdr (assoc 'done (ucom-labels *prog-forms* +org+))))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (store-prog)
    (ucom-start cpu +org+)
    (let ((n 0))
      (declare (type (unsigned-byte 32) n))
      (loop while (and (< n 100) (/= (ucom-pc cpu) (end-pc)) (= (ucom-stop cpu) 0))
            do (ucom-step cpu)
               (setq n (+ n 1)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " stop ")
      (host-write-dec (ucom-stop cpu)))
    (host-newline)
    (show-reg "acc" (ucom-acc cpu))
    (show-reg "ram0" (aref (ucom-ram cpu) 0))
    (show-reg "ram1" (aref (ucom-ram cpu) 1))
    (show-reg "ram2" (aref (ucom-ram cpu) 2))
    (show-reg "ram3" (aref (ucom-ram cpu) 3))
    (host-newline)
    (show-reg "portc" (aref (ucom-port-out cpu) +uc-port-c+))
    (show-reg "portd" (aref (ucom-port-out cpu) +uc-port-d+))
    (show-reg "porte" (aref (ucom-port-out cpu) +uc-port-e+))
    (show-reg "pc" (ucom-pc cpu))
    (host-newline)))

#-ctil (main)
