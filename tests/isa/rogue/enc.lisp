;;;; enc.lisp - PowerVR Rogue USC encoding, Mesa PCO register bank & constant table tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rogue)

(check-true "rogue-usc-p" (rogue-usc-p (make-rogue-usc)))

;; Mesa pco_const_imms.c constants
(check-eq "sc0"   (rogue-const-val 0) 0)
(check-eq "sc31"  (rogue-const-val 31) 31)
(check-eq "sc64"  (rogue-const-val 64) #x3F800000)
(check-eq "sc65"  (rogue-const-val 65) #x40000000)
(check-eq "sc72"  (rogue-const-val 72) #x3F000000)
(check-eq "sc127" (rogue-const-val 127) #xFFFFFFFF)
(check-eq "sc147" (rogue-const-val 147) #x7F)

;; Instruction group word encoding
(let ((ws (rogue-encode-igrp :alutype 0 :op 6 :sub 0 :sat 1 :w0 'r3 :s0 '-r0 :s1 '\|vi1\| :s2 'cf2)))
  (let ((w0 (first ws)) (w1 (second ws)))
    (check-eq "alutype" (logand w0 3) 0)
    (check-eq "op-fmad" (logand (ash w0 -2) 15) 6)
    (check-eq "sat"     (logand (ash w0 -13) 1) 1)
    (check-eq "neg0"    (logand (ash w0 -14) 1) 1)
    (check-eq "abs1"    (logand (ash w0 -17) 1) 1)
    (check-eq "w0-bank" (logand (ash w0 -21) 7) +bank-temp+)
    (check-eq "w0-idx"  (logand (ash w0 -24) #xFF) 3)
    (check-eq "s0-idx"  (logand (ash w1 -3) #xFF) 0)
    (check-eq "s1-bank" (logand (ash w1 -11) 7) +bank-vtxin+)
    (check-eq "s2-bank" (logand (ash w1 -22) 7) +bank-coeff+)))

;; Control branch relative offset
(let ((words (rogue-assemble '((nop) top (fadd r0 r0 sc64) (b.p0 top)))))
  (check-eq "asm-len" (length words) 12)
  (check-eq "b-rel-off" (sext 32 (nth 10 words)) -1))

(finish-suite "rogue_enc")
