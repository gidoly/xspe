;;;; sem.lisp - TI PRU instruction semantics and encoding verification tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pru)

;;; 1. Format 2 LDI / LDI32 and Format 1 ALU (full 32-bit, byte/halfword slices, carry/borrow)
(let ((cpu (setup '((ldi r1 #x1234)
                    (ldi32 r2 #xDEADBEEF)
                    (ldi r3.b0 #xAA)
                    (ldi r3.b2 #x55)
                    (add r4 r1 100)
                    (sub r5 r4 50)
                    (rsb r6 r1 200)          ; 200 - #x1234 = wrap32(-4460)
                    (ldi r7.w0 #xFFFF)
                    (ldi r7.w2 #xFFFF)
                    (add r8 r7 1)           ; 0xFFFFFFFF + 1 = 0, carry=1
                    (adc r9 r1 0)           ; 0x1234 + 0 + 1 = 0x1235, carry=0
                    (ldi r10 5)
                    (sub r11 r10 10)        ; 5 - 10 -> borrow -> carry=0
                    (suc r12 r10 1)         ; 5 - 1 - !0 = 3, carry=1
                    (mov r13 r2)
                    (not r14 r1)))))
  (steps cpu 17) ; 17 instructions (ldi32 expands to 2 words)
  (want "ldi r1 #x1234"                    (aref (pru-r cpu) 1)  #x00001234)
  (want "ldi32 r2 #xDEADBEEF"             (aref (pru-r cpu) 2)  #xDEADBEEF)
  (want "ldi r3.b0 + r3.b2"               (aref (pru-r cpu) 3)  #x005500AA)
  (want "add #x1234 + 100 -> r4"          (aref (pru-r cpu) 4)  #x00001298)
  (want "sub r4 - 50 -> r5"               (aref (pru-r cpu) 5)  #x00001266)
  (want "rsb 200 - #x1234 -> r6"          (aref (pru-r cpu) 6)  #xFFFFEE94)
  (want "add overflow -> r8=0"            (aref (pru-r cpu) 8)  0)
  (want "adc consumes carry -> r9"        (aref (pru-r cpu) 9)  #x00001235)
  (want "suc consumes !carry -> r12=3"    (aref (pru-r cpu) 12) 3)
  (want "suc no-borrow sets carry=1"      (pru-carry cpu)       1)
  (want "mov r13 <- r2"                   (aref (pru-r cpu) 13) #xDEADBEEF)
  (want "not #x1234 -> #xFFFFEDCB"        (aref (pru-r cpu) 14) #xFFFFEDCB))

;;; 2. Shifts, logic, min/max, clr/set, lmbd, and byte-slice ALU
(let ((cpu (setup '((ldi32 r1 #xF0F00FF0)
                    (ldi32 r2 #x0FF0F00F)
                    (and r3 r1 r2)
                    (or r4 r1 r2)
                    (xor r5 r1 r2)
                    (lsl r6 r1.b0 4)        ; #xF0 << 4 -> #xF00
                    (lsr r7 r1.w2 4)        ; #xF0F0 >> 4 -> #x0F0F
                    (min r8 r1.w0 r2.w0)    ; min(#x0FF0, #xF00F) = #x0FF0
                    (max r9 r1.w0 r2.w0)    ; max(#x0FF0, #xF00F) = #xF00F
                    (clr r10 r1.w0 4)       ; #x0FF0 & ~(1<<4) = #x0FE0
                    (set r11 r10 0)         ; #x0FE0 | 1 = #x0FE1
                    (lmbd r12 r1 1)         ; leftmost 1 in #xF0F00FF0 = bit 31
                    (lmbd r13 r1 0)         ; leftmost 0 in #xF0F00FF0 = bit 27
                    (ldi r14 0)
                    (lmbd r15 r14 1)))))    ; absent -> 32
  (steps cpu 17)
  (want "and r1 & r2 -> r3"               (aref (pru-r cpu) 3)  #x00F00000)
  (want "or r1 | r2 -> r4"                (aref (pru-r cpu) 4)  #xFFF0FFFF)
  (want "xor r1 ^ r2 -> r5"               (aref (pru-r cpu) 5)  #xFF00FFFF)
  (want "lsl r1.b0 << 4 -> #xF00"         (aref (pru-r cpu) 6)  #x00000F00)
  (want "lsr r1.w2 >> 4 -> #xF0F"         (aref (pru-r cpu) 7)  #x00000F0F)
  (want "min -> #x0FF0"                   (aref (pru-r cpu) 8)  #x00000FF0)
  (want "max -> #xF00F"                   (aref (pru-r cpu) 9)  #x0000F00F)
  (want "clr bit 4 -> #x0FE0"             (aref (pru-r cpu) 10) #x00000FE0)
  (want "set bit 0 -> #x0FE1"             (aref (pru-r cpu) 11) #x00000FE1)
  (want "lmbd(1) #xF0F00FF0 -> 31"        (aref (pru-r cpu) 12) 31)
  (want "lmbd(0) #xF0F00FF0 -> 27"        (aref (pru-r cpu) 13) 27)
  (want "lmbd(1) 0 -> 32 (not found)"     (aref (pru-r cpu) 15) 32))

;;; 3. Memory: LBBO / SBBO (word + burst + r0.b0 length) and LBCO / SBCO (ctable)
(let ((cpu (setup '((ldi r1 #x3000)
                    (ldi32 r4 #x11223344)
                    (ldi32 r5 #x55667788)
                    (sbbo r4 r1 0 8)        ; store 8 bytes (r4..r5) to DMEM[#x3000]
                    (ldi r0.b0 4)
                    (lbbo r6 r1 4 r0.b0)    ; load 4 bytes at #x3004 using r0.b0=4 -> r6
                    (sbco r4 c2 0 4)        ; store 4 bytes to ctable[2]+0 (#x4000)
                    (lbco r7 c2 0 4)))))    ; load back from ctable[2]+0 -> r7
  (setf (aref (pru-ctable cpu) 2) #x4000)
  (steps cpu 10)
  (want "sbbo+lbbo burst[4] -> r6"        (aref (pru-r cpu) 6)  #x55667788)
  (want "sbco+lbco ctable[2] -> r7"       (aref (pru-r cpu) 7)  #x11223344))

;;; 4. XFR: FILL, ZERO, scratchpad bank 10 XOUT/XIN/XCHG, and MAC (wba=0)
(let ((cpu (setup '((fill r4 4)
                    (zero r5 4)
                    (ldi r6 #xBEEF)
                    (xout 10 r6 4)          ; bank 10 <- r6
                    (ldi r6 0)
                    (xin 10 r6 4)           ; r6 <- bank 10
                    (ldi r7 #xCAFE)
                    (xchg 10 r7 4)          ; r7 <-> spad[bank10 reg 7]
                    (ldi32 r28 #x10000)
                    (ldi r29 7)
                    (xout 0 r28 4)          ; trigger MAC: r28 * r29 -> acc_lo/acc_hi
                    (xin 0 r26 8)))))       ; r26=0x70000, r27=0
  (steps cpu 13)
  (want "fill r4 4 -> #xFFFFFFFF"        (aref (pru-r cpu) 4)  #xFFFFFFFF)
  (want "zero r5 4 -> #x00000000"        (aref (pru-r cpu) 5)  0)
  (want "xout+xin bank10 -> r6=#xBEEF"    (aref (pru-r cpu) 6)  #x0000BEEF)
  (want "xin MAC r26 = #x00070000"        (aref (pru-r cpu) 26) #x00070000)
  (want "xin MAC r27 = 0"                 (aref (pru-r cpu) 27) 0))

;;; 5. Flow: Format 4 quick branches (op2 <cond> rs1), Format 5 bit test, LOOP, CALL/RET, HALT
(let ((cpu (setup '((ldi r1 10)
                    (ldi r2 20)
                    (qbgt ok_gt r1 r2)      ; jumps if r2(20) > r1(10) -> TRUE
                    (ldi r9 999)
                    ok_gt
                    (qbbs ok_bit r1 3)      ; bit 3 of 10 (0b1010) is 1 -> TRUE
                    (ldi r9 999)
                    ok_bit
                    (ldi r4 0)
                    (loop lp_end 5)
                    (add r4 r4 3)
                    lp_end
                    (call fn_double)
                    (halt)
                    fn_double
                    (lsl r4 r4 1)
                    (ret)))))
  (pru-run cpu 60)
  (want "qbgt + qbbs skipped r9=0"        (aref (pru-r cpu) 9)  0)
  (want "loop(5) * 3 then double -> r4=30"(aref (pru-r cpu) 4)  30)
  (want "halt sets exc=+exc-halt+"        (pru-exc cpu)         +exc-halt+))

(summary)
