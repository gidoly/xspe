;;;; octprog.lisp - Cavium/Marvell Octeon end-to-end big-endian guest program
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mips)

(defconstant +oct-org+ #x00400000)
(defconstant +oct-mem+ #x00404000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *oct-src*
    '((lui 1 #x1234) (ori 1 1 #x5678)
      (dsll 1 1 16) (ori 1 1 #x9ABC)           ; r1 = 0000123456789ABCh
      (lui 2 #x0001) (ori 2 2 #x0002)
      (baddu 3 1 2)                             ; (BCh + 02h) & FFh = BEh
      (dpop 4 1)                                ; popcount(0000123456789ABCh) = 23
      (cins 5 1 8 7)                            ; ((9ABCh & FFh) << 8) = BC00h
      (exts 6 1 12 7)                           ; bit 19..12 of 56789ABCh = 89h -> sext 8-bit = FFFFFFFFFFFFFF89h
      (dmul 7 5 6)                              ; BC00h * (-77h)
      (daddiu 8 0 #x11)
      (daddiu 9 0 #x22)
      (mtm0 8 9)                                ; mpl0 = 11h, p0 = 22h
      (daddiu 10 0 3) (daddiu 11 0 5)
      (vmulu 12 10 11)                          ; 3*5 + 22h + 11h = 15 + 34 + 17 = 66 = 42h
      ;; Atomic memory & indexed load around +oct-mem+
      (lui 13 #x0040) (ori 13 13 #x4000)        ; r13 = 00404000h
      (daddiu 14 0 #x100)
      (sw 14 0 13)                              ; mem[+0] = 100h
      (daddiu 15 0 #x25)
      (saa 15 13)                               ; mem[+0] = 125h
      (laa 16 13 15)                            ; r16 = 125h, mem[+0] = 14Ah
      (daddiu 17 0 8)
      (lui 18 #xDEAD) (ori 18 18 #xBEEF)
      (dsll32 18 18 0) (ori 18 18 #xCAFE)
      (sd 18 8 13)                              ; mem[+8] = DEADBEEF0000CAFEh
      (ldx 19 17 13)                            ; r19 = DEADBEEF0000CAFEh
      ;; Loop with bbit1 and seqi/snei + bbit0
      (daddiu 20 0 0)                           ; accumulator
      (daddiu 21 0 #x15)                        ; bit mask (bits 0, 2, 4 set)
      (bbit1 21 2 bit2_hit)
      (daddiu 20 20 1)                          ; delay slot -> r20 = 1
      (daddiu 20 20 #x100)                      ; skipped
      bit2_hit
      (bbit0 21 1 bit1_clear)
      (daddiu 20 20 2)                          ; delay slot -> r20 = 3
      (daddiu 20 20 #x200)                      ; skipped
      bit1_clear
      (seqi 22 20 3)                            ; r22 = 1
      (snei 23 20 3)))                          ; r23 = 0

  (defmacro define-oct-prog ()
    (let ((words (mips-assemble :octeon *oct-src* +oct-org+)))
      `(progn
         (defconstant +oct-end+ ,(+ +oct-org+ (* 4 (length words))))
         (defparameter *oct-prog* (coerce ',words 'vector))
         (declaim (type (simple-array (unsigned-byte 32) (,(length words))) *oct-prog*)))))
  (define-oct-prog))

(defvar *oct-cpu* (make-mips))
(declaim (type mips *oct-cpu*))

(define-entry main "main" ()
  (let ((cpu *oct-cpu*))
    (mips-store 64 +oct-mem+ 0)
    (mips-store 64 (+ +oct-mem+ 8) 0)
    (dotimes (i (length *oct-prog*))
      (mips-store 32 (+ +oct-org+ (* 4 i)) (aref *oct-prog* i)))
    (mips-reset cpu +oct-org+)
    (let ((n (octeon-run cpu +oct-end+ 1000)))
      (host-write-string "octeon: ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (mips-exc cpu))
      (host-newline))
    (dotimes (r 32)
      (host-write-string " r")
      (host-write-dec r)
      (host-write-string "=")
      (host-write-hex (aref (mips-gpr cpu) r) 16)
      (when (= (logand r 3) 3) (host-newline)))
    (host-write-string " m0=")
    (host-write-hex (mips-load 32 +oct-mem+) 8)
    (host-write-string " m8=")
    (host-write-hex (mips-load 64 (+ +oct-mem+ 8)) 16)
    (host-newline)))

#-ctil (main)
