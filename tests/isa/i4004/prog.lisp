;;;; prog.lisp - Intel 4004 BCD addition + ROM table lookup + loop program for eval and C99 lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.i4004)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *i4004-prog-items*
    '(;; Compute 2-digit BCD 38 + 47 = 85 in bank 0 RAM chip 0 reg 0:
      ;; low digits stored at char 0 (8) and char 1 (7), result low=5 (char 2), high=8 (char 3)
      (clb)
      (fim p1 #x00)
      (src p1) (ldm 8) (wrm)          ; char 0 = 8
      (inc r3) (src p1) (ldm 7) (wrm) ; char 1 = 7
      (fim p2 #x00)
      (src p2) (rdm)                  ; A = 8
      (fim p1 #x01) (src p1) (adm)    ; 8 + 7 = 15, CY=0
      (daa)                           ; 15 + 6 = 21 -> A=5, CY=1
      (inc r3) (src p1) (wrm)         ; char 2 = 5 (r3=2)
      (ldm 3) (xch r4)                ; R4 = 3
      (ldm 4) (add r4) (daa)          ; 3 + 4 + CY(1) = 8, CY=0
      (inc r3) (src p1) (wrm)         ; char 3 = 8 (r3=3)
      ;; Lookup ROM byte #x29 via FIN into P1 (R2=2, R3=9), call sum subroutine -> R5 = 2+9 = #xB
      (fim p0 tbl)
      (fin p1)
      (jms add_pair)                  ; returns A=5, R5=#xB
      (xch r8)                        ; preserve A=5 in R8
      ;; Count 4 iterations with ISZ incrementing R6 from 0 to 4
      (ldm #xC) (xch r7)
      (clb) (xch r6)
      cnt_loop
      (inc r6)
      (isz r7 cnt_loop)
      (ld r8)
      (jun halt)
      add_pair
      (ld r2) (clc) (add r3) (xch r5)
      (bbl 5)
      tbl
      (db #x29)
      halt
      (nop))))

(defmacro i4004-prog-consts ()
  (multiple-value-bind (bytes labels) (i4004-assemble *i4004-prog-items* 0)
    `(progn
       (defconstant +prog-n+ ,(length bytes))
       (defconstant +prog-halt+ ,(cdr (assoc 'halt labels)))
       (defparameter *prog*
         (make-array ,(length bytes) :element-type '(unsigned-byte 8)
                                     :initial-contents ',bytes))
       (declaim (type (simple-array (unsigned-byte 8) (,(length bytes))) *prog*)))))
(i4004-prog-consts)

(defvar *cpu* (make-i4004))
(declaim (type i4004 *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i +prog-n+)
      (with-isa (i4004)
        (set-mem 8 i (aref *prog* i))))
    (i4004-reset cpu 0)
    (let ((ran (i4004-run cpu +prog-halt+ 500)))
      (declare (type (unsigned-byte 64) ran))
      (host-write-string "ran ")
      (host-write-dec ran)
      (host-write-string " cycles ")
      (host-write-dec (i4004-cycles cpu))
      (host-write-string " bcd=")
      (host-write-hex (aref (i4004-ram-main cpu) 3) 1)
      (host-write-hex (aref (i4004-ram-main cpu) 2) 1)
      (host-write-string " r5=")
      (host-write-hex (aref (i4004-r cpu) 5) 1)
      (host-write-string " r6=")
      (host-write-hex (aref (i4004-r cpu) 6) 1)
      (host-write-string " a=")
      (host-write-hex (i4004-a cpu) 1)
      (host-newline)))
  0)
