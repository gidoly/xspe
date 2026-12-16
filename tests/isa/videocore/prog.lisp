;;;; prog.lisp - End-to-end Broadcom VideoCore IV scalar program (evaluated & lowered to C99).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.videocore)

(defconstant +vc4-org+ #x00001000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *vc4-src*
    '((alu48 mov sp #x00010000)
      (imm16 mov r0 5)
      (imm16 mov r1 0)
      (bl sum_fn)
      (alu48 mov r2 #x12345678)
      (imm16 mov r3 3)
      (cond32 addscale2 al r4 r2 r3 nil)   ; #x12345678 + 12 = #x12345684
      (cond32 count al r5 r2 r2 nil)       ; popcount = 13 (0Dh)
      (cond32 msb al r6 r2 r2 nil)         ; msb = 28 (1Ch)
      (alu16 cmp r1 r1)                    ; Z=1
      (bcc eq done_ok)
      (alu32 mov r7 #xDEAD)
      done_ok
      (imm16 mov r7 #x15)
      (bkpt)
      sum_fn
      (stm 1 1 t)                          ; save r6, r7, lr
      loop_top
      (alu16 add r1 r0)                    ; r1 += r0
      (addcmpbi gt r0 -1 0 loop_top)       ; r0 -= 1; if (r0 > 0) branch
      (ldm 1 1 t)))                        ; restore r6, r7 and return via pc

  (defmacro define-vc4-prog ()
    (let ((bytes (vc4-assemble *vc4-src* +vc4-org+)))
      `(progn
         (defparameter *vc4-prog* (coerce ',bytes 'vector))
         (declaim (type (simple-array (unsigned-byte 8) (,(length bytes))) *vc4-prog*)))))
  (define-vc4-prog))

(defvar *vc4-cpu* (make-vc4-cpu))
(declaim (type vc4-cpu *vc4-cpu*))

(define-entry main "main" ()
  (let ((cpu *vc4-cpu*))
    (vc4-start cpu +vc4-org+)
    (dotimes (i (length *vc4-prog*))
      (vc4-wr8 (+ +vc4-org+ i) (aref *vc4-prog* i)))
    (let ((steps (vc4-run cpu 200)))
      (host-write-string "videocore: steps=")
      (host-write-dec steps)
      (host-write-string " stop=")
      (host-write-dec (vc4-cpu-stop cpu))
      (host-write-string " exc=")
      (host-write-dec (vc4-cpu-exc cpu))
      (host-newline)
      (dotimes (i 8)
        (host-write-string " r")
        (host-write-dec i)
        (host-write-string "=")
        (host-write-hex (vc4-reg cpu i) 8)
        (when (= (logand i 3) 3) (host-newline)))
      (host-write-string " sp=")
      (host-write-hex (vc4-reg cpu 25) 8)
      (host-write-string " sr=")
      (host-write-hex (vc4-sr cpu) 8)
      (host-write-string " pc=")
      (host-write-hex (vc4-cpu-pc cpu) 8)
      (host-newline))))

#-ctil (main)
