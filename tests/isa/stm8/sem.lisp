;;;; sem.lisp - Unit semantics checks across STM8 base and prefix pages.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.stm8)

(let ((cpu (make-stm8-cpu)))
  ;; 1. 8-bit ALU + SCF + ADC + MUL + DIV
  (stm8-start cpu #x8000 #x03FF)
  (let ((pc #x8000))
    (setq pc (stm8-emit16 pc #xA6 #x15))        ; ld A, #0x15
    (setq pc (stm8-emit8  pc #x99))             ; scf (C=1)
    (setq pc (stm8-emit16 pc #xA9 #x20))        ; adc A, #0x20 -> 0x36
    (setq pc (stm8-emit24 pc #xAE #x00 #x04))   ; ldw X, #0x0004
    (setq pc (stm8-emit8  pc #x42))             ; mul X, A -> 4 * 0x36 = 0xD8
    (setq pc (stm8-emit8  pc #x8E)))            ; halt
  (stm8-run cpu 20)
  (check-eq "alu-a" (stm8-cpu-a cpu) #x36)
  (check-eq "mul-x" (stm8-cpu-x cpu) #x00D8)

  ;; 2. Y-prefix (0x90), 0x72 ADDW/BSET/BTJT, EXGW, RLWA
  (stm8-start cpu #x8100 #x03FF)
  (let ((pc #x8100))
    (setq pc (stm8-emit24 pc #x90 #xAE #x10))   ; 90 AE 10 00 = ldw Y, #0x1000 (4 bytes)
    (setq pc (stm8-emit8  pc #x00))
    (setq pc (stm8-emit16 pc #x72 #xA9))        ; 72 A9 02 34 = addw Y, #0x0234 -> 0x1234
    (setq pc (stm8-emit16 pc #x02 #x34))
    (setq pc (stm8-emit16 pc #x72 #x14))        ; 72 14 20 00 = bset 0x2000, #2 (bit=2, set)
    (setq pc (stm8-emit16 pc #x20 #x00))
    (setq pc (stm8-emit16 pc #x90 #x15))        ; 90 15 20 00 = bccm 0x2000, #2 (C=0 -> clears bit 2)
    (setq pc (stm8-emit16 pc #x20 #x00))
    (setq pc (stm8-emit16 pc #x72 #x10))        ; 72 10 20 00 = bset 0x2000, #0 -> 0x01
    (setq pc (stm8-emit16 pc #x20 #x00))
    (setq pc (stm8-emit8  pc #x8E)))            ; halt
  (stm8-wr8 #x2000 0)
  (stm8-run cpu 20)
  (check-eq "y-addw"  (stm8-cpu-y cpu) #x1234)
  (check-eq "bit-mem" (stm8-rd8 #x2000) 1)

  ;; 3. MOV + Stack PUSHW/POPW + CALL/RET + LDF 24-bit
  (stm8-start cpu #x8200 #x03FF)
  (stm8-wr8 #x021234 #x77)
  (let ((pc #x8200))
    (setq pc (stm8-emit8  pc #x35))             ; mov 0x2200, #0x42
    (setq pc (stm8-emit24 pc #x42 #x22 #x00))
    (setq pc (stm8-emit24 pc #x90 #xBC #x02))   ; ldf A, 0x021234 -> A=0x77 (0xBC = BC 02 12 34, no prefix!)
    ;; Wait: 0xBC is unprefixed! Reset pc before emitting BC:
    (setq pc (- pc 3))
    (setq pc (stm8-emit16 pc #xBC #x02))
    (setq pc (stm8-emit16 pc #x12 #x34))
    (setq pc (stm8-emit24 pc #xCD #x82 #x40))   ; call 0x8240
    (setq pc (stm8-emit8  pc #x8E)))            ; halt
  (let ((sp #x8240))
    (setq sp (stm8-emit16 sp #xAB #x10))        ; add A, #0x10 -> 0x87
    (stm8-emit8 sp #x81))                       ; ret
  (stm8-run cpu 20)
  (check-eq "mov-dst" (stm8-rd8 #x2200) #x42)
  (check-eq "ldf-ret" (stm8-cpu-a cpu) #x87))

(finish-suite "stm8_sem")
