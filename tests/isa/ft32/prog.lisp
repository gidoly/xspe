;;;; prog.lisp - FTDI FT32 guest program assembled with ft32-assemble, run via eval and C99 lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ft32)

(defconstant +org+ #x1000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *prog-forms*
    `(start
      ;; Set up stack pointer
      (ldk sp #x3000)
      ;; Sum 1..5 in r2 with counter r1 = 5..1
      (ldk r1 5)
      (ldk r2 0)
      sum_loop
      (add r2 r2 r1)
      (sub r1 r1 1)
      (cmp r1 0)
      (jmpc gt sum_loop)
      ;; Store sum (15) to stack frame local at [fp - 4], call helper to scale by 3
      (link fp 8)
      (sti.l fp r2 -4)
      (move r0 r2)
      (call scale3)
      ;; Save scaled result (45) and verify reload from [fp - 4]
      (move r4 r0)
      (ldi.l r5 fp -4)
      (add r7 r4 r5)
      (unlink fp)
      done
      (jmp done)
      scale3
      (link fp 0)
      (mul r0 r0 3)
      (unlink fp)
      (return))))

(defun show-u32 (name v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 8))

(defvar *cpu* (make-ft32))
(declaim (type ft32 *cpu*))

(defmacro store-prog ()
  `(progn ,@(loop for b in (ft32-assemble *prog-forms* +org+) for a from +org+
                  collect `(mem-write 8 ,a ,b :little))))

(defmacro end-pc ()
  (cdr (assoc 'done (ft32-labels *prog-forms* +org+))))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (store-prog)
    (ft32-start cpu +org+)
    (let ((n 0))
      (declare (type (unsigned-byte 32) n))
      (loop while (and (< n 200) (/= (ft32-pc cpu) (end-pc)) (= (ft32-stop cpu) 0))
            do (ft32-step cpu)
               (setq n (+ n 1)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " stop ")
      (host-write-dec (ft32-stop cpu)))
    (host-newline)
    (show-u32 "r0" (aref (ft32-r cpu) 0))
    (show-u32 "r2" (aref (ft32-r cpu) 2))
    (show-u32 "r4" (aref (ft32-r cpu) 4))
    (show-u32 "r7" (aref (ft32-r cpu) 7))
    (show-u32 "sp" (aref (ft32-r cpu) +r-sp+))
    (host-newline)))

#-ctil (main)
