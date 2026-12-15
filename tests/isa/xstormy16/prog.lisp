;;;; prog.lisp - A Xstormy16 guest program assembled with xstormy16-assemble, run via eval and C99 lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.xstormy16)

(defconstant +org+ #x1000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *prog-forms*
    `(start
      ;; Loop sum: r1 = 3 * 10 = 30, r2 = 0
      (movwgrimm16 r1 0)
      (movwgrimm8 r2 10)
      loop
      (addgrimm4 r1 3)
      (decgrimm2 r2 1)
      (bccgrimm8 nz r2 0 loop)

      ;; Call subroutine to double r1 + 1 using push/pop -> r3 = 61
      (movgrgr r0 r1)
      (callrimm fn)
      (movgrgr r3 r0)

      ;; Unsigned mul & div: r0 = 1234, r2 = 100 -> r0 = 123400 (r1:r0 = 1:E208), then / 100 -> r0=1234, r1=0
      (movwgrimm16 r0 1234)
      (movwgrimm16 r2 100)
      (mul)
      (movgrgr r4 r0)
      (movgrgr r5 r1)
      (movwgrimm16 r2 100)
      (divlh)

      ;; Byte swap & bit reverse: r6 = swpb(#x1234) = #x3412, r7 = rev(#xB100) = #x008D
      (movwgrimm16 r6 #x1234)
      (swpb r6)
      (movwgrimm16 r7 #xB100)
      (revgr r7)

      ;; Far store/load using r8 = 1 -> address #x10020 (word #xCAFE) -> r0
      (movwgrimm16 r8 1)
      (movwgrimm16 r10 #x0020)
      (movwgrimm16 r0 #xCAFE)
      (movfgrigr 1 r10 r0)
      (movwgrimm16 r0 0)
      (movfgrgrii 1 r0 r8 r10 0)
      (halt)

      fn
      (pushgr r4)
      (movgrgr r4 r0)
      (addgrgr r0 r4)
      (incgrimm2 r0 1)
      (popgr r4)
      (ret))))

(defun show-reg (name v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 4))

(defvar *cpu* (make-xstormy16))
(declaim (type xstormy16 *cpu*))

(defmacro store-prog ()
  `(progn ,@(loop for b in (xstormy16-assemble *prog-forms* +org+) for a from +org+
                  collect `(mem-write 8 ,a ,b :le))))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (store-prog)
    (xstormy16-start cpu +org+ #x4000)
    (let ((n (xstormy16-run cpu 200)))
      (declare (type (unsigned-byte 32) n))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " stop ")
      (host-write-dec (xstormy16-stop cpu)))
    (host-newline)
    (show-reg "r0" (aref (xstormy16-gr cpu) 0))
    (show-reg "r1" (aref (xstormy16-gr cpu) 1))
    (show-reg "r3" (aref (xstormy16-gr cpu) 3))
    (show-reg "r4" (aref (xstormy16-gr cpu) 4))
    (show-reg "r5" (aref (xstormy16-gr cpu) 5))
    (host-newline)
    (show-reg "r6" (aref (xstormy16-gr cpu) 6))
    (show-reg "r7" (aref (xstormy16-gr cpu) 7))
    (show-reg "sp" (aref (xstormy16-gr cpu) 15))
    (show-reg "pc" (xstormy16-pc cpu))
    (host-newline)))

#-ctil (main)
