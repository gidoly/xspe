;;;; enc.lisp - VideoCore IV condition codes, float6, and 16/32/48-bit instruction encoding checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.videocore)

(check-true "vc4-cpu-p" (vc4-cpu-p (make-vc4-cpu)))

;; Condition codes (inverted borrow: cs=2 => C=1, cc=3 => C=0)
(check-true "cc-eq" (vc4-cond-p (ash 1 +sr-z+) 0))
(check-true "cc-ne" (vc4-cond-p 0 1))
(check-true "cc-cs" (vc4-cond-p (ash 1 +sr-c+) 2))
(check-true "cc-cc" (vc4-cond-p 0 3))
(check-true "cc-hi" (vc4-cond-p 0 8))
(check-true "cc-ls" (vc4-cond-p (ash 1 +sr-c+) 9))
(check-true "cc-ge" (vc4-cond-p (logior (ash 1 +sr-n+) (ash 1 +sr-v+)) 10))
(check-true "cc-lt" (vc4-cond-p (ash 1 +sr-n+) 11))
(check-true "cc-gt" (vc4-cond-p 0 12))
(check-true "cc-le" (vc4-cond-p (ash 1 +sr-z+) 13))
(check-true "cc-al" (vc4-cond-p 0 14))
(check-eq   "cc-f"  (vc4-cond-p #xF 15) nil)

;; float6 compact immediate decoding
(check-eq "float6-0"    (vc4-float6 0)    0)
(check-eq "float6-0.25" (vc4-float6 #x04) #x3E800000)
(check-eq "float6-1.0"  (vc4-float6 #x0C) #x3F800000)
(check-eq "float6-2.0"  (vc4-float6 #x10) #x40000000)
(check-eq "float6--1.0" (vc4-float6 #x2C) #xBF800000)

;; Little-endian 16/32/48-bit instruction assembly
(let ((b (vc4-assemble '((nop) (alu32 mov r1 #x1234) (alu48 mov r2 #xCAFEBABE)) 0)))
  (check-eq "asm-len" (length b) 12)
  (check-eq "nop-le"  (subseq b 0 2) '(#x01 #x00))
  (check-eq "alu32"   (subseq b 2 6) '(#x01 #xB0 #x34 #x12))
  (check-eq "alu48"   (subseq b 6 12) '(#x02 #xE8 #xBE #xBA #xFE #xCA)))

(finish-suite "videocore_enc")
