;;;; prog.lisp - Toshiba MeP guest program assembled with mep-assemble, run via eval and C99 lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mep)

(defconstant +org+ #x1000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *prog-forms*
    `(start
      ;; Set up stack pointer and tiny-data pointer
      (movu_i16 sp #x2000)
      (movu_i16 tp #x2100)
      ;; Sum 1..5 using hardware repeat loop (r1 = counter 5..1, r2 = sum)
      (mov_i8 r1 5)
      (mov_i8 r2 0)
      (mov_i8 r3 4)                ; repeat count = 4 -> 5 iterations
      (repeat r3 rep_end)
      (add3 r2 r2 r1)
      rep_end
      (add_i6 r1 -1)
      ;; Store sum (15) to stack and TP-relative memory, then call helper to scale by 3
      (sw_sp r2 1)                 ; mem32[sp + 4] = 15
      (sw_tp r2 2)                 ; mem32[tp + 8] = 15
      (mov r0 r2)
      (bsr scale3)
      ;; Save scaled result (45) and verify lw_sp + lw_tp
      (mov r4 r0)                  ; r4 = 45
      (lw_sp r5 1)                 ; r5 = 15
      (lw_tp r6 2)                 ; r6 = 15
      (add3 r7 r4 r5)              ; r7 = 60
      done
      (bra done)
      scale3
      (mov_i8 r10 3)
      (mulr r0 r10)                ; r0 = lo = r0 * 3
      (ret))))

(defun show-u32 (name v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 8))

(defvar *cpu* (make-mep))
(declaim (type mep *cpu*))

(defmacro store-prog ()
  `(progn ,@(loop for b in (mep-assemble *prog-forms* +org+) for a from +org+
                  collect `(mem-write 8 ,a ,b :little))))

(defmacro end-pc ()
  (cdr (assoc 'done (mep-labels *prog-forms* +org+))))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (store-prog)
    (mep-start cpu +org+)
    (let ((n 0))
      (declare (type (unsigned-byte 32) n))
      (loop while (and (< n 200) (/= (mep-pc cpu) (end-pc)) (= (mep-stop cpu) 0))
            do (mep-step cpu)
               (setq n (+ n 1)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " stop ")
      (host-write-dec (mep-stop cpu)))
    (host-newline)
    (show-u32 "r0" (aref (mep-r cpu) 0))
    (show-u32 "r2" (aref (mep-r cpu) 2))
    (show-u32 "r4" (aref (mep-r cpu) 4))
    (show-u32 "r7" (aref (mep-r cpu) 7))
    (show-u32 "lo" (aref (mep-cr cpu) +cr-lo+))
    (host-newline)))

#-ctil (main)
