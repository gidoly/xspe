;;;; prog.lisp - TI PRU guest program assembled with pru-assemble, run via eval and C99 lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pru)

(defconstant +org+ #x1000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *prog-forms*
    `(start
      ;; Base address in DMEM and running sum
      (ldi sp #x2000)
      (ldi r1 1)
      (ldi r2 0)
      ;; Hardware LOOP summing 1..5 -> r2=15, r1=6
      (loop sum_end 5)
      (add r2 r2 r1)
      (add r1 r1 1)
      sum_end
      ;; Store sum (15) to DMEM[sp + 4], call helper to scale by 4 (<< 2 -> 60)
      (sbbo r2 sp 4 4)
      (mov r4 r2)
      (call scale4)
      (lbbo r5 sp 4 4)
      (add r7 r4 r5)
      done
      (qba done)
      scale4
      (lsl r4 r4 2)
      (ret))))

(defun show-u32 (name v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 8))

(defvar *cpu* (make-pru))
(declaim (type pru *cpu*))

(defmacro store-prog ()
  `(progn ,@(loop for b in (pru-assemble *prog-forms* +org+) for a from +org+
                  collect `(mem-write 8 ,a ,b :little))))

(defmacro end-pc ()
  (cdr (assoc 'done (pru-labels *prog-forms* +org+))))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (store-prog)
    (pru-start cpu +org+)
    (let ((n 0))
      (declare (type (unsigned-byte 32) n))
      (loop while (and (< n 200) (/= (pru-pc cpu) (end-pc)) (= (pru-stop cpu) 0))
            do (pru-step cpu)
               (setq n (+ n 1)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " stop ")
      (host-write-dec (pru-stop cpu)))
    (host-newline)
    (show-u32 "r1" (aref (pru-r cpu) 1))
    (show-u32 "r2" (aref (pru-r cpu) 2))
    (show-u32 "r4" (aref (pru-r cpu) 4))
    (show-u32 "r5" (aref (pru-r cpu) 5))
    (show-u32 "r7" (aref (pru-r cpu) 7))
    (host-newline)))

#-ctil (main)
