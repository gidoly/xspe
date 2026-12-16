;;;; sem.lisp - Semantic checks for Fujitsu FR / FR60 ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.fr)

;;; 1. Immediates (LDI:8/20/32 BE), arithmetic, flags, shifts, sign extensions
(let ((cpu (setup '((ldi8 #xA5 r0)
                    (ldi20 #x12345 r1)
                    (ldi32 #x89ABCDEF r2)
                    (mov r1 r3)
                    (add2 14 r3)             ; r3 = #x12345 - 2 = #x12343
                    (sub r3 r1)              ; r1 = 2
                    (ldi8 #xFF r4)
                    (extsb r4)               ; r4 = #xFFFFFFFF
                    (addi4 2 r4)             ; r4 = 1, C=1, Z=0
                    (ldi8 0 r5)
                    (addc r5 r5)             ; r5 = 0 + 0 + C(1) = 1
                    (ldi8 #x80 r6)
                    (lsl2 8 r6)              ; r6 = #x80 << 24 = #x80000000
                    (asr2 8 r6)              ; r6 = #xFFFFFF80 (arith right >> 24)
                    (int #xFF)))))
  (fr-run cpu 40)
  (want "LDI:8 #xA5" (aref (fr-r cpu) 0) #xA5)
  (want "LDI:20 #x12345" (aref (fr-r cpu) 1) 2)
  (want "LDI:32 #x89ABCDEF" (aref (fr-r cpu) 2) #x89ABCDEF)
  (want "ADD2(-2) + SUB" (aref (fr-r cpu) 3) #x12343)
  (want "ADDC carry-in" (aref (fr-r cpu) 5) 1)
  (want "LSL2/ASR2 sign extend" (aref (fr-r cpu) 6) #xFFFFFF80))

;;; 2. Big-endian load/store, alignment masking, bit RMW, DMOV, ENTER/LEAVE, STM0/LDM0
(let ((cpu (setup '((ldi32 #x1000 r15)
                    (ldi32 #x2000 r13)
                    (ldi32 #x11223344 r0)
                    (ldi32 #x3003 r1)
                    (st r0 r1)               ; stores #x11223344 big-endian at #x3000
                    (ldub r1 r2)             ; byte at #x3003 = #x44
                    (lduh r1 r3)             ; halfword aligned #x3002 = #x3344
                    (ldi32 #x3000 r4)
                    (borl 7 r4)              ; byte at #x3000 (#x11 | 7) = #x17
                    (ldi8 #x17 r5)
                    (enter 2)                ; FP = #x0FFC, SP = #x0FF4
                    (ldi8 #x77 r6)
                    (stfp r6 8)              ; @(FP + 8) = @(0x1004) = #x77
                    (ldfp 8 r7)
                    (leave)
                    (stm0 r0 r1 r2)          ; pushes r2, r1, r0 -> SP = #x0FF4
                    (ldi8 0 r0) (ldi8 0 r1) (ldi8 0 r2)
                    (ldm0 r0 r1 r2)
                    (dmovst #x80)            ; @(4*#x80 = #x200) <- R13 (#x2000)
                    (ldi8 0 r13)
                    (dmovld #x80)            ; R13 <- @#x200 = #x2000
                    (int #xFF)))))
  (fr-run cpu 80)
  (want "BE word store byte3 LDUB" (aref (fr-r cpu) 2) #x44)
  (want "BE LDUH halfword aligned" (aref (fr-r cpu) 3) #x3344)
  (want "BORL RMW @#x3000" (mem-read 8 #x3000) #x17)
  (want "ENTER/STFP/LDFP/LEAVE" (aref (fr-r cpu) 7) #x77)
  (want "STM0/LDM0 SP restored" (aref (fr-r cpu) 15) #x1000)
  (want "STM0/LDM0 r0 restored" (aref (fr-r cpu) 0) #x11223344)
  (want "DMOV @#x200 -> R13" (aref (fr-r cpu) 13) #x2000))

;;; 3. Multiply, 32x DIV1 unsigned step division, delayed CALL:D/RET:D, PS stack swap, INT/RETI
(let ((cpu (setup '(start
                    (ldi8 100 r0)
                    (ldi8 7 r1)
                    (movsr r0 mdl)
                    (div0u r1)
                    (ldi8 32 r2)
                    div_loop
                    (div1 r1)
                    (add2 15 r2)             ; r2 -= 1
                    (bne.d div_loop)
                    (nop)
                    ;; Subroutine via CALL.D (RP must receive PC+4 skipping slot)
                    (call.d add_ten)
                    (ldi8 5 r4)              ; delay slot executes before add_ten
                    ;; Verify PS.S stack swap SSP <-> USP + STILM >=16 protection
                    (ldi32 #x5000 r0)
                    (movsr r0 usp)
                    (orccr #x20)             ; S=1 -> R15 = USP (#x5000)
                    (mov r15 r6)
                    (andccr #xDF)            ; S=0 -> R15 = SSP
                    (stilm 20)               ; old ILM=15 <16 -> sets ILM=20
                    (stilm 3)                ; old ILM=20 >=16 -> sets ILM=3+16=19
                    (movps r7)
                    (int #xFF)
                    add_ten
                    (ret.d)
                    (addi4 10 r4)))))
  (fr-run cpu 300)
  (want "DIV1 100/7 quotient MDL=14" (fr-mdl cpu) 14)
  (want "DIV1 100/7 remainder MDH=2" (fr-mdh cpu) 2)
  (want "CALL.D/RET.D slot r4 = 15" (aref (fr-r cpu) 4) 15)
  (want "PS.S=1 switches R15 to USP" (aref (fr-r cpu) 6) #x5000)
  (want "STILM >=16 protection -> 19" (ldb (byte 5 16) (fr-ps cpu)) 19))

(summary)
(unless (= *fails* 0)
  (error "FR semantic checks failed: ~D" *fails*))
