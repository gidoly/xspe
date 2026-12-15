;;;; prog.lisp - IQ2000/IQ10 guest program assembled with iq2000-assemble, run via eval and C99 lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.iq2000)

(defconstant +org+ #x1000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *prog-forms*
    `(start
      (lui r1 #x0000)
      (ori r1 r1 #x2000)
      (addi r2 r0 10)
      (sw r2 0 r1)
      (addi r2 r0 25)
      (sw r2 4 r1)
      (addi r2 r0 -5)
      (sw r2 8 r1)
      (addi r2 r0 12)
      (sw r2 12 r1)
      (addi r3 r0 4)
      (jal sumarr)
      (addi r4 r0 0)
      (lui r5 #x1234)
      (ori r5 r5 #x0005)
      (lui r6 #x0006)
      (ori r6 r6 #x0007)
      (ado16 r7 r5 r6)
      (ram r8 r7 4 4 4)
      done
      (beq r0 r0 done)
      (addi r0 r0 0)
      sumarr
      (addi r2 r0 0)
      loop
      (lw r9 0 r1)
      (addi r3 r3 -1)
      (add r2 r2 r9)
      (bne r3 r0 loop)
      (addi r1 r1 4)
      (jr ra)
      (addi r10 r2 100))))

(defun show-u32 (name v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 8))

(defvar *cpu* (make-iq2000))
(declaim (type iq2000 *cpu*))

(defmacro store-prog ()
  `(progn ,@(loop for b in (iq2000-assemble *prog-forms* +org+) for a from +org+
                  collect `(mem-write 8 ,a ,b :big))))

(defmacro end-pc ()
  (cdr (assoc 'done (iq2000-labels *prog-forms* +org+))))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (store-prog)
    (iq2000-start cpu +org+)
    (let ((n 0))
      (declare (type (unsigned-byte 32) n))
      (loop while (and (< n 200) (/= (iq2000-pc cpu) (end-pc)) (= (iq2000-stop cpu) 0))
            do (iq2000-step cpu)
               (setq n (+ n 1)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " stop ")
      (host-write-dec (iq2000-stop cpu)))
    (host-newline)
    (show-u32 "r2" (aref (iq2000-gr cpu) 2))
    (show-u32 "r7" (aref (iq2000-gr cpu) 7))
    (show-u32 "r8" (aref (iq2000-gr cpu) 8))
    (show-u32 "r10" (aref (iq2000-gr cpu) 10))
    (show-u32 "pc" (iq2000-pc cpu))
    (host-newline)))

#-ctil (main)
