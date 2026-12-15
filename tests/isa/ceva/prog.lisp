;;;; prog.lisp - CEVA XpertTeak DSP guest program (BKREP dot-product, subroutine, TRAP)
;;;;             for both eval and C99 lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defconstant +org+ 0)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *prog-forms*
    '(start
      ;; Populate DMEM vectors X[0..3] = {3, 4, 5, 6}, Y[16..19] = {7, 8, 9, 10}
      (mov_10 3 a0l)  (mov_2 a0l 0)
      (mov_10 4 a0l)  (mov_2 a0l 1)
      (mov_10 5 a0l)  (mov_2 a0l 2)
      (mov_10 6 a0l)  (mov_2 a0l 3)
      (mov_10 7 a0l)  (mov_2 a0l 16)
      (mov_10 8 a0l)  (mov_2 a0l 17)
      (mov_10 9 a0l)  (mov_2 a0l 18)
      (mov_10 10 a0l) (mov_2 a0l 19)
      ;; Dot product via subroutine: R0 -> X, R4 -> Y
      (mov_10 0 r0)
      (mov_10 16 r4)
      (call dot4 dot4 true)
      ;; Store result to DMEM[32], negate into a1, increment a0
      (mov_2 a0l 32)
      (inc_a0)
      done
      (trap)
      dot4
      (clrp)
      (clr_a0)
      (bkrep 3 dot_end)
      dot_end
      (mul_1 mac r4 +1 r0 +1 a0)
      (app_2 a0)
      (ret true))))

(defun show-u16 (name v)
  (declare (type (unsigned-byte 16) v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 4))

(defvar *cpu* (make-ceva))
(declaim (type ceva *cpu*))

(defmacro store-prog ()
  `(progn ,@(loop for b in (ceva-assemble *prog-forms* +org+) for a from (* 2 +org+)
                  collect `(mem-write 8 ,a ,b :little))))

(defmacro end-pc ()
  (cdr (assoc 'done (ceva-labels *prog-forms* +org+))))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (store-prog)
    (ceva-start cpu +org+)
    (let ((n (ceva-run cpu 200)))
      (declare (type (unsigned-byte 32) n))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " stop ")
      (host-write-dec (ceva-stop cpu)))
    (host-newline)
    (show-u16 "a0l" (logand (ceva-a0 cpu) #xFFFF))
    (show-u16 "dmem32" (ceva-dmem-read cpu 32))
    (show-u16 "r0" (aref (ceva-r cpu) 0))
    (show-u16 "r4" (aref (ceva-r cpu) 4))
    (show-u16 "p0l" (logand (ceva-p0 cpu) #xFFFF))
    (host-newline)))

#-ctil (main)
