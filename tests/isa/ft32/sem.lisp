;;;; sem.lisp - FTDI FT32 instruction semantics and encoding verification tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ft32)

;;; 1. LDK, moves, NOP, 3-operand ALU (register & 10-bit signed immediate)
(let ((cpu (setup '((ldk r1 -5)
                    (ldk r2 #x12345)
                    (add r3 r1 r2)
                    (add r4 r2 100)
                    (sub r5 r4 r1)
                    (sub r6 r4 50)
                    (move r7 r5)
                    (nop)
                    (ldl r8 r2 #x2AB)))))
  (steps cpu 9)
  (want "ldk -5 -> r1=#xFFFFFFFB"        (aref (ft32-r cpu) 1) #xFFFFFFFB)
  (want "ldk #x12345 -> r2"              (aref (ft32-r cpu) 2) #x00012345)
  (want "add -5 + #x12345 -> r3"         (aref (ft32-r cpu) 3) #x00012340)
  (want "addi #x12345 + 100 -> r4"       (aref (ft32-r cpu) 4) #x000123A9)
  (want "sub r4 - (-5) -> r5"            (aref (ft32-r cpu) 5) #x000123AE)
  (want "subi r4 - 50 -> r6"             (aref (ft32-r cpu) 6) #x00012377)
  (want "move r7 <- r5"                  (aref (ft32-r cpu) 7) #x000123AE)
  (want "ldl (#x12345<<10)|#x2AB -> r8"  (aref (ft32-r cpu) 8) #x048D16AB))

;;; 2. Bitwise, shifts, rotate, bitfield (bextu/bexts/bins), and flip
(let ((cpu (setup '((ldk r1 #x0F0F0)
                    (ldk r2 #x00FF0)
                    (and r3 r1 r2)
                    (or r4 r1 r2)
                    (xor r5 r1 r2)
                    (xnor r6 r1 0)
                    (ashl r7 r2 4)
                    (lshr r8 r1 4)
                    (ldk r9 -16)
                    (ashr r10 r9 2)
                    (ror r11 r2 4)
                    (ldk r12 #x12345)
                    (bextu r13 r12 #x84)    ; pos=4, len=4 -> #x4
                    (bexts r14 r12 #x84)    ; sext4(4) -> 4
                    (bexts r15 r12 #x90)    ; pos=16, len=4 -> 1 (from #x12345>>16=1)
                    (ldk r16 #x100)         ; len=8 (1<<3 shifted -> (8<<5)=#x100), pos=0
                    (bexts r17 r9 r16)      ; sext8(#xFFFFFFF0 >> 0) -> -16
                    (flip r18 r2 31)))))    ; full 32-bit bit-reverse of #x00000FF0
  (steps cpu 18)
  (want "and #x0F0F0 & #x00FF0 -> r3"     (aref (ft32-r cpu) 3)  #x000000F0)
  (want "or #x0F0F0 | #x00FF0 -> r4"      (aref (ft32-r cpu) 4)  #x0000FFF0)
  (want "xor #x0F0F0 ^ #x00FF0 -> r5"     (aref (ft32-r cpu) 5)  #x0000FF00)
  (want "xnor ~(#x0F0F0 ^ 0) -> r6"       (aref (ft32-r cpu) 6)  #xFFFF0F0F)
  (want "ashl #xFF0 << 4 -> r7"           (aref (ft32-r cpu) 7)  #x0000FF00)
  (want "lshr #x0F0F0 >> 4 -> r8"         (aref (ft32-r cpu) 8)  #x00000F0F)
  (want "ashr -16 >> 2 -> r10=-4"         (aref (ft32-r cpu) 10) #xFFFFFFFC)
  (want "ror #x00FF0 ror 4 -> r11"        (aref (ft32-r cpu) 11) #x000000FF)
  (want "bextu #x12345 [7:4] -> 4"        (aref (ft32-r cpu) 13) 4)
  (want "bexts #x12345 [7:4] -> 4"        (aref (ft32-r cpu) 14) 4)
  (want "bexts #x12345 [19:16] -> 1"      (aref (ft32-r cpu) 15) 1)
  (want "bexts (-16) low 8 -> -16"        (aref (ft32-r cpu) 17) #xFFFFFFF0)
  (want "flip #x00000FF0 31 -> #x0FF00000"(aref (ft32-r cpu) 18) #x0FF00000))

;;; bins register test
(let ((cpu (setup '((ldk r1 #x12345)
                    (ldk r2 #x000C4)         ; pos=4, len=6, fill=0
                    (bins r3 r1 r2)
                    (ldk r4 #x010C4)         ; pos=4, len=6, fill=4 (#x10C4>>10=4)
                    (bins r5 r1 r4)))))
  (steps cpu 5)
  (want "bins fill=0 [9:4] on #x12345"    (aref (ft32-r cpu) 3) #x00012005)
  (want "bins fill=4 [9:4] on #x12345"    (aref (ft32-r cpu) 5) #x00012045))

;;; 3. FFU arithmetic: mul, muluh, udiv, umod, div, mod, MIN_INT/-1, divzero trap
(let ((cpu (setup '((ldk r1 7)
                    (ldk r2 -6)
                    (mul r3 r1 r2)
                    (ldk r4 #x70000)
                    (ldl r4 r4 0)           ; #x1C000000
                    (muluh r5 r4 32)
                    (ldk r6 25)
                    (div r7 r6 4)
                    (mod r8 r6 4)
                    (udiv r9 r6 4)
                    (umod r10 r6 4)
                    (ldk r11 -25)
                    (div r12 r11 4)
                    (mod r13 r11 4)
                    (ashl r14 r1 31)        ; #x80000000
                    (div r15 r14 -1)        ; MIN_INT / -1 -> #x80000000
                    (mod r16 r14 -1)))))    ; MIN_INT % -1 -> 0
  (steps cpu 17)
  (want "mul 7 * (-6) -> -42"             (aref (ft32-r cpu) 3)  #xFFFFFFD6)
  (want "muluh #x1C000000 * 32 hi -> 3"   (aref (ft32-r cpu) 5)  3)
  (want "div 25 / 4 -> 6"                 (aref (ft32-r cpu) 7)  6)
  (want "mod 25 % 4 -> 1"                 (aref (ft32-r cpu) 8)  1)
  (want "udiv 25 / 4 -> 6"                (aref (ft32-r cpu) 9)  6)
  (want "umod 25 % 4 -> 1"                (aref (ft32-r cpu) 10) 1)
  (want "div -25 / 4 -> -6"               (aref (ft32-r cpu) 12) #xFFFFFFFA)
  (want "mod -25 % 4 -> -1"               (aref (ft32-r cpu) 13) #xFFFFFFFF)
  (want "div MIN_INT / -1 -> #x80000000"  (aref (ft32-r cpu) 15) #x80000000)
  (want "mod MIN_INT % -1 -> 0"           (aref (ft32-r cpu) 16) 0))

;;; div-by-zero exception
(let ((cpu (setup '((ldk r1 10) (ldk r2 0) (udiv r3 r1 r2)))))
  (steps cpu 3)
  (want "udiv by 0 raises :divzero"       (ft32-exc cpu) +exc-divzero+)
  (want "udiv by 0 sets stop=2"           (ft32-stop cpu) 2))

;;; 4. Memory (ldi/sti .b/.s/.l with positive, negative & k15 bit-7 quirk, lda/sta, exa/exi, lpm/lpmi)
(let ((cpu (setup '((ldk r1 #x3080)
                    (ldk r2 #x12345)
                    (ldl r2 r2 #x123)       ; #x048D1523
                    (sti.l r1 r2 0)         ; mem32[#x3080] = r2
                    (sti.s r1 r2 8)         ; mem16[#x3088] = #x1523
                    (sti.b r1 r2 -128)      ; mem8[#x3000] = #x23 (k15=-128 tests bit-7 XOR!)
                    (sti.l r1 r2 -4)        ; mem32[#x307C] = r2
                    (ldi.l r3 r1 0)
                    (ldi.s r4 r1 8)
                    (ldi.b r5 r1 -128)
                    (ldi.l r6 r1 -4)
                    (sta.l r2 #x3200)
                    (lda.l r7 #x3200)
                    (ldk r8 #x55)
                    (exi.l r8 r1 0)         ; r8 gets old #x048D1523, mem[#x3080] gets #x55
                    (ldi.l r9 r1 0)
                    (exa.l r9 #x3200)        ; r9 gets #x048D1523, mem[#x3200] gets #x55
                    (lda.l r10 #x3200)))))
  (steps cpu 18)
  (want "sti.l + ldi.l (k15=0)"           (aref (ft32-r cpu) 3)  #x048D1523)
  (want "sti.s + ldi.s (k15=8)"           (aref (ft32-r cpu) 4)  #x00001523)
  (want "sti.b + ldi.b (k15=-128 quirk)"  (aref (ft32-r cpu) 5)  #x00000023)
  (want "sti.l + ldi.l (k15=-4)"          (aref (ft32-r cpu) 6)  #x048D1523)
  (want "sta.l + lda.l"                   (aref (ft32-r cpu) 7)  #x048D1523)
  (want "exi.l old value"                 (aref (ft32-r cpu) 8)  #x048D1523)
  (want "exa.l old value"                 (aref (ft32-r cpu) 9)  #x048D1523)
  (want "exa.l new value stored"          (aref (ft32-r cpu) 10) #x00000055))

;;; 5. Stack, link/unlink, compare, conditional branches, calls & returns, halt
(let ((cpu (setup '((ldk sp #x4000)
                    (ldk r1 42)
                    (push r1)
                    (pop r2)
                    (ldk r3 10)
                    (ldk r4 20)
                    (cmp r3 r4)             ; 10 < 20 signed & unsigned -> Z=0, C=1, LT, B
                    (jmpc lt ok_lt)
                    (ldk r5 999)
                    ok_lt
                    (call add_helper)
                    (move r6 r0)
                    (halt)
                    add_helper
                    (link fp 8)
                    (add r0 r3 r4)
                    (unlink fp)
                    (return)))))
  (ft32-run cpu 40)
  (want "push + pop round-trip -> r2=42"  (aref (ft32-r cpu) 2)  42)
  (want "jmpc lt skipped 999 -> r5=0"     (aref (ft32-r cpu) 5)  0)
  (want "call + link + unlink + ret -> 30"(aref (ft32-r cpu) 6)  30)
  (want "halt sets exc=+exc-halt+"        (ft32-exc cpu) +exc-halt+)
  (want "sp restored after call -> #x4000"(aref (ft32-r cpu) +r-sp+) #x4000))

;;; 6. FFU string & block ops: memset, memcpy, strlen, strcmp, stpcpy
(let ((cpu (setup '((ldk r1 #x41)
                    (ldk r2 #x5000)
                    (memset r2 r1 4)
                    (ldk r3 0)
                    (sti.b r2 r3 4)
                    (ldk r4 #x5100)
                    (memcpy r4 r2 5)
                    (strlen r5 r4)
                    (ldk r6 #x5200)
                    (stpcpy r6 r4)          ; r6 becomes #x5204
                    (ldk r7 #x5200)
                    (strcmp r8 r4 r7)))))
  (steps cpu 12)
  (want "strlen(\"AAAA\") -> 4"           (aref (ft32-r cpu) 5) 4)
  (want "stpcpy returns end #x5204"       (aref (ft32-r cpu) 6) #x5204)
  (want "strcmp identical strings -> 0"   (aref (ft32-r cpu) 8) 0)
  (want "memcpy + memset mem[#x5103]='A'" (ft32-load 8 #x5103) #x41))

(summary)
