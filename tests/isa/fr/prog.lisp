;;;; prog.lisp - Fujitsu FR / FR60 guest program (sum, MUL, DIV0U/DIV1 loop, CALL.D/RET.D)
;;;;             for both eval and C99 lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.fr)

(defconstant +fr-org+ 0)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *fr-prog-forms*
    '(start
      (ldi32 #x4000 r15)
      (ldi32 #x6000 r14)
      ;; Sum 1..10 using BNE.D delayed branch
      (ldi8 0 r0)
      (ldi8 10 r1)
      sum_loop
      (add r1 r0)
      (add2 15 r1)
      (bne.d sum_loop)
      (nop)
      ;; Multiply sum (55) by 7 via CALL.D helper -> R2 = 385 (#x181)
      (call.d mul7)
      (mov r0 r2)
      ;; Store result big-endian to #x6000 and compute 385 / 11 via DIV0U + 32x DIV1
      (st r2 r14)
      (ldi8 11 r3)
      (movsr r2 mdl)
      (div0u r3)
      (ldi8 32 r4)
      div_loop
      (div1 r3)
      (add2 15 r4)
      (bne.d div_loop)
      (nop)
      (movrs mdl r5)
      (movrs mdh r6)
      (int #xFF)
      mul7
      (ldi8 7 r7)
      (mul r7 r2)
      (ret.d)
      (movrs mdl r2))))

(defun fr-show-u32 (name v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 8))

(defvar *fr-cpu* (make-fr))
(declaim (type fr *fr-cpu*))

(defmacro fr-store-prog ()
  `(progn ,@(loop for b in (fr-assemble *fr-prog-forms* +fr-org+)
                  for a from +fr-org+
                  collect `(mem-write 8 ,a ,b))))

(define-entry main "main" ()
  (let ((cpu *fr-cpu*))
    (fr-reset cpu +fr-org+)
    (fr-store-prog)
    (let ((n (fr-run cpu 300)))
      (declare (type (unsigned-byte 64) n))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " stop ")
      (host-write-dec (fr-stop cpu)))
    (host-newline)
    (fr-show-u32 "r0" (aref (fr-r cpu) 0))
    (fr-show-u32 "r2" (aref (fr-r cpu) 2))
    (fr-show-u32 "q" (aref (fr-r cpu) 5))
    (fr-show-u32 "rem" (aref (fr-r cpu) 6))
    (fr-show-u32 "mem6000" (mem-read 32 #x6000 :big))
    (host-newline)))

#-ctil (main)
