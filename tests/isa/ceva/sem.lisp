;;;; sem.lisp - Semantic checks for CEVA XpertTeak DSP ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

;;; 1. Pure A0 arithmetic/logic, 40-bit flags (fz/fm/fe/fn/fc0/fv), and ALU(And, Imm8) quirk
(let ((cpu (setup '((mov_imm8_a0l #x5A)
                    (or_imm8_a0  #xA5)
                    (xor_imm8_a0 #xFF)
                    (add_imm8_a0 #x0F)
                    (sub_imm8_a0 #x02)
                    (cmp_imm8_a0 #x0D)
                    (inc_a0)
                    (dec_a0)
                    (neg_a0)
                    (not_a0)
                    (clr_a0)
                    ;; Verify teakra Imm8 AND quirk preserves bits 8..15
                    (mov_10 #x1234 a0l)
                    (and_imm8_a0 #x0F)))))
  (steps cpu 1)
  (want "mov_imm8_a0l" (ceva-a0 cpu) #x5A)
  (steps cpu 1)
  (want "or_imm8_a0" (ceva-a0 cpu) #xFF)
  (steps cpu 1)
  (want "xor_imm8_a0" (ceva-a0 cpu) #x00)
  (want "xor fz=1" (ldb (byte 1 11) (ceva-st0 cpu)) 1)
  (steps cpu 1)
  (want "add_imm8_a0 0+0F" (ceva-a0 cpu) #x0F)
  (steps cpu 1)
  (want "sub_imm8_a0 0F-02" (ceva-a0 cpu) #x0D)
  (steps cpu 1)
  (want "cmp_imm8_a0 keeps a0" (ceva-a0 cpu) #x0D)
  (want "cmp_imm8_a0 fz=1" (ldb (byte 1 11) (ceva-st0 cpu)) 1)
  (steps cpu 2)
  (want "inc/dec roundtrip" (ceva-a0 cpu) #x0D)
  (steps cpu 1)
  (want "neg_a0 0D->FFFFFFFFFFF3" (logand (ceva-a0 cpu) #xFFFF) #xFFF3)
  (want "neg_a0 fm=1" (ldb (byte 1 10) (ceva-st0 cpu)) 1)
  (steps cpu 1)
  (want "not_a0" (logand (ceva-a0 cpu) #xFFFF) #x000C)
  (steps cpu 1)
  (want "clr_a0" (ceva-a0 cpu) 0)
  (steps cpu 2)
  (want "and_imm8_a0 preserves hi byte" (ceva-a0 cpu) #x1204))

;;; 2. 40-bit saturation (sata=0), shifts, DMEM page/Rn+StepZIDS, stack push/pop
(let ((cpu (setup '((mov_10 #x7FFF a0h)   ; a0 = 0x007FFF0000
                    (shfi a0 a0 1)       ; a0 <<= 1 -> 0x00FFFE0000
                    (mov_28 #x0000 mod0) ; enable sata=0 (bit 1 = 0)
                    (inc_a0)             ; saturates to +0x7FFFFFFF and sets flm=1
                    (mov_10 #x0100 r0)   ; DMEM ptr
                    (load_page #x02)     ; page=2 -> #x0200+off
                    (mov_10 #x0123 a0l)
                    (mov_2 a0l #x0205)   ; dmem[#x0205] <- a0l
                    (clr_a0)
                    (mov_6 #x05 a0)      ; load dmem[#x0205] -> a0
                    (mov_10 #x0400 sp)
                    (push #xBEEF)
                    (pop r1)))))
  (steps cpu 4)
  (want "sat40 clamp max signed32" (ceva-a0 cpu) #x007FFFFFFF)
  (want "sat40 latched flm=1" (ldb (byte 1 5) (ceva-st0 cpu)) 1)
  (steps cpu 6)
  (want "dmem write+read via a0l" (ceva-a0 cpu) #x0123)
  (steps cpu 3)
  (want "push #xBEEF / pop r1" (aref (ceva-r cpu) 1) #xBEEF)
  (want "sp restored to #x0400" (ceva-sp cpu) #x0400))

;;; 3. Multiply / MAC / MSU, REP single-insn loop, BKREP block loop, CALL/RET, BANK
(let ((cpu (setup `(start
                    (clr_a0)
                    ;; Initialize DMEM[0..2] = 2, 3, 4; DMEM[10..12] = 5, 6, 7
                    (mov_10 2 a0l) (mov_2 a0l 0)
                    (mov_10 3 a0l) (mov_2 a0l 1)
                    (mov_10 4 a0l) (mov_2 a0l 2)
                    (mov_10 5 a0l) (mov_2 a0l 10)
                    (mov_10 6 a0l) (mov_2 a0l 11)
                    (mov_10 7 a0l) (mov_2 a0l 12)
                    ;; REP loop: increment a0 1 + 4 = 5 times
                    (clr_a0)
                    (rep 4)
                    (inc_a0)
                    ;; Set R0=0, R4=10 and compute 3 MAC terms via BKREP (lc=2 -> 3 iters)
                    (mov_10 0 r0)
                    (mov_10 10 r4)
                    (clrp)
                    (clr_a0)
                    (bkrep 2 loop_end)
                    loop_end
                    (mul_1 mac r4 +1 r0 +1 a0)
                    (app_2 a0)
                    ;; Test subroutine call + ret + banke r0
                    (mov_10 #xAAAA r0)
                    (banke #x08) ; swap r0 <-> r0b
                    (mov_10 #x5555 r0)
                    (call sub_fn sub_fn true)
                    (trap)
                    sub_fn
                    (banke #x08) ; restore #xAAAA back into r0
                    (ret true)))))
  (ceva-run cpu 80)
  (want "ceva-run halted on trap" (ceva-stop cpu) 1)
  (want "mac dot 2*5+3*6+4*7" (ceva-a0 cpu) 56)
  (want "r0 restored via banke" (aref (ceva-r cpu) 0) #xAAAA)
  (want "r0b holds #x5555" (ceva-r0b cpu) #x5555))

;;; 4. Decode/length spot-check (1-word vs 2-word, 65466 valid primary words)
(want "ceva-length nop = 1" (ceva-length (ceva-enc/nop)) 1)
(want "ceva-length push imm16 = 2" (ceva-length (ceva-enc/push)) 2)
(let ((valid 0))
  (dotimes (i 65536)
    (let ((d (ceva-decode i)))
      (when (and d (>= d 0) (< d 502)) (incf valid))))
  (want "ceva-decode valid words = 65466" valid 65466))

(summary)
