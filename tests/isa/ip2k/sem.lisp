;;;; sem.lisp - Semantic checks for Ubicom IP2K ISA (all instruction classes & addressing modes).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ip2k)

;;; 1. Literal W ops + STATUS flags (C, DC, Z; active-low borrow on SUB/CMP)
(let ((cpu (setup '((movw_l #x35)
                    (addw_l #x1C)
                    (subw_l #x60)
                    (subw_l #x05)
                    (cmpw_l #x05)
                    (andw_l #x0F)
                    (orw_l  #xA0)
                    (xorw_l #xAA)))))
  (steps cpu 1)
  (want "movw_l" (ip2k-w cpu) #x35)
  (steps cpu 1)
  (want "addw_l 35+1C" (ip2k-w cpu) #x51)
  (want "addw_l DC=1,C=0,Z=0" (logand (ip2k-status cpu) #x07) #x02)
  (steps cpu 1)
  (want "subw_l 60-51=0F" (ip2k-w cpu) #x0F)
  (want "subw_l DC=0,C=1,Z=0" (logand (ip2k-status cpu) #x07) #x01)
  (steps cpu 1)
  (want "subw_l 05-0F=F6 borrow" (ip2k-w cpu) #xF6)
  (want "subw_l DC=0,C=0,Z=0" (logand (ip2k-status cpu) #x07) #x00)
  (steps cpu 1)
  (want "cmpw_l keeps W" (ip2k-w cpu) #xF6)
  (want "cmpw_l 05<F6 C=0" (logand (ip2k-status cpu) #x07) #x00)
  (steps cpu 3)
  (want "and/or/xor literal" (ip2k-w cpu) #x0C))

;;; 2. FR direct/indirect/(DP), bit ops, skip latch, rotate, swap, multiply
(let ((cpu (setup '((movw_l #x55)
                    (movfr_w #x80)
                    (movw_l #x06)
                    (addfr_w #x80)
                    (movw_l #x10)
                    (subfr_w #x80)
                    (setb #x80 0)
                    (sb #x80 0)
                    (movw_l #x99)
                    (snb #x80 2)
                    (movw_l #x77)
                    (swapw_fr #x80)
                    (movw_l #xF9)
                    (mulsw_l #x06)
                    (movw_fr #x0F)))))
  (steps cpu 6)
  (want "addfr/subfr on #x80 (55+06-10=4B)" (ip2k-read-fr cpu #x80) #x4B)
  (steps cpu 1)
  (want "setb bit 0 -> 4B" (ip2k-read-fr cpu #x80) #x4B)
  (steps cpu 2) ;; sb skips next movw_l #x99
  (want "sb bit0=1 skipped 99" (ip2k-w cpu) #x10)
  (steps cpu 2) ;; snb skips because bit 2 of 4B is 0
  (want "snb bit2=0 skipped 77" (ip2k-w cpu) #x10)
  (steps cpu 1)
  (want "swapw_fr #x4B -> #xB4" (ip2k-w cpu) #xB4)
  (steps cpu 2) ;; movw #F9 (-7) * 6 = -42 = 0xFFD6
  (want "mulsw_l low=#xD6" (ip2k-w cpu) #xD6)
  (steps cpu 1)
  (want "mulsw_l mulh=#xFF" (ip2k-w cpu) #xFF))

;;; 3. Addressing modes: indirect (IP), DP+offset, 16-bit Lreg carry, PUSH/POP
(let ((cpu (setup '((loadh_l #x01)
                    (loadl_l #xFE)
                    (movw_l #x22)
                    (movfr_w #x102)   ;; writes ram[0x01FE + 2 = 0x0200]
                    (inc_fr #x0D)     ;; DPL: 0x01FE -> 0x01FF
                    (inc_fr #x0D)     ;; Lreg carry: 0x01FF -> 0x0200!
                    (movw_l #x00)
                    (movfr_w #x04)    ;; IPH = 0x00
                    (movw_l #x40)
                    (movfr_w #x05)    ;; IPL = 0x40
                    (movw_l #xAB)
                    (movfr_w 0)       ;; indirect (IP) writes ram[0x0040]
                    (movw_l #x03)
                    (movfr_w #x06)    ;; SPH = 0x03
                    (movw_l #x00)
                    (movfr_w #x07)    ;; SPL = 0x00
                    (push_l #x5E)     ;; writes ram[0x300], SP -> 0x2FF
                    (pop_fr #x81))))) ;; SP -> 0x300, reads ram[0x300] into fr[0x81]
  (steps cpu 18)
  (want "DP+offset ram[0x200]" (aref (ip2k-ram cpu) #x200) #x22)
  (want "Lreg carry DPH" (aref (ip2k-fr cpu) +spr-dph+) #x02)
  (want "Lreg carry DPL" (aref (ip2k-fr cpu) +spr-dpl+) #x00)
  (want "indirect (IP) ram[0x40]" (aref (ip2k-ram cpu) #x40) #xAB)
  (want "push/pop round-trip" (ip2k-read-fr cpu #x81) #x5E)
  (want "pop restored SPH:SPL" (logior (ash (aref (ip2k-fr cpu) +spr-sph+) 8)
                                       (aref (ip2k-fr cpu) +spr-spl+)) #x0300))

;;; 4. Loops, CALL/RETW/RET, PAGE, CSE/DECSZ, BREAK, Host encoder & cost
(let ((cpu (setup '(start
                    (movw_l 4)
                    (movfr_w #x82)
                    (clr_fr #x83)
                    loop
                    (movw_l 3)
                    (addfr_w #x83)
                    (decsz_fr #x82)
                    (jmp loop)
                    (call helper)
                    (movfr_w #x84)
                    (break)
                    helper
                    (retw_l #x2A)))))
  (ip2k-run cpu 100)
  (want "loop sum 4*3=12" (ip2k-read-fr cpu #x83) 12)
  (want "retw #x2A saved to fr[84]" (ip2k-read-fr cpu #x84) #x2A)
  (want "break exc=2" (ip2k-exc cpu) 2)
  (want "break stop=2" (ip2k-stop cpu) 2))

;;; 5. Host encoder, decoder, and cost check
(let ((buf (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
  (let* ((w (ip2k-enc/addw_l #x33))
         (p1 (ip2k-emit buf 0 w))
         (bad (ip2k-enc/addw_l #x1FF))
         (p2 (ip2k-emit buf p1 bad)))
    (want "emit pos=2" p1 2)
    (want "emit refused keeps pos" p2 2)
    (want "enc word #x7B33" w #x7B33)
    (want "cost movw_l" (ip2k-insn-cost-units 'movw_l) 1)
    (want "cost jmp" (ip2k-insn-cost-units 'jmp) 2)
    (want "insn count ip2022" (length (isa-insn-list 'ip2k)) 84)))

(summary)
