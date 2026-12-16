;;;; enc.lisp - Vivante GCxxx 128-bit instruction encoding checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.vivante)

(check-true "viv-gpu-p" (viv-gpu-p (make-viv-gpu)))

;; Split 7-bit opcode (w0[5:0] | w2[16]<<6) + split 3-bit type (w2[31:30] | w1[21]<<2)
(let ((ws (viv-encode :op 'imullo0 :type 'u32 :dst 't2.xy :src0 't0.xyzw :src1 'u1.xxxx)))
  (let ((w0 (first ws)) (w1 (second ws)) (w2 (third ws)))
    (check-eq "enc-op" (logior (logand w0 #x3F) (ash (logand (ash w2 -16) 1) 6)) #x3C)
    (check-eq "enc-type-u32" (logior (logand (ash w2 -30) 3) (ash (logand (ash w1 -21) 1) 2)) 6)
    (check-eq "enc-dst-reg" (logand (ash w0 -16) #x7F) 2)
    (check-eq "enc-dst-comps" (logand (ash w0 -23) #xF) 3)
    (check-eq "enc-src0-swiz-xyzw" (logand (ash w1 -22) #xFF) #xE4)
    (check-eq "enc-src1-rgroup-u0" (logand (first (last ws)) 7) 2)
    (check-eq "enc-src1-swiz-xxxx" (logand (ash w2 -17) #xFF) #x00)))

;; Opcode bit 6 set (DP2 = #x73 => bit 6 = 1 in w2[16]) + neg/abs modifiers
(let ((ws (viv-encode :op 'dp2 :cond 'lt :sat 1 :dst 't1.x :src0 '-t0.xy :src1 '\|u128\|.zw)))
  (let ((w0 (first ws)) (w1 (second ws)) (w2 (third ws)) (w3 (fourth ws)))
    (check-eq "dp2-op" (logior (logand w0 #x3F) (ash (logand (ash w2 -16) 1) 6)) #x73)
    (check-eq "dp2-cond-lt" (logand (ash w0 -6) #x1F) 2)
    (check-eq "dp2-sat" (logand (ash w0 -11) 1) 1)
    (check-eq "src0-neg" (logand (ash w1 -30) 1) 1)
    (check-eq "src1-abs" (logand (ash w2 -26) 1) 1)
    (check-eq "src1-u128-rgroup" (logand w3 7) 3)))

;; Branch immediate label resolution
(let ((words (viv-assemble '((nop) top (add t0 t0 void t1) (branch.true void void void top)))))
  (check-eq "asm-len" (length words) 12)
  (check-eq "branch-imm" (logand (ash (nth 11 words) -7) #x7FFF) 1))

(finish-suite "vivante_enc")
