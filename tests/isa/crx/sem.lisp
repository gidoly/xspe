;;;; sem.lisp - Unit semantics checks for CRX instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crx)

(let ((cpu (make-crx-cpu)))
  ;; 1. Arithmetic b/w/d + cst4/i16/i32 + C/F flags
  (crx-start cpu #x100 #x2000)
  (let ((pc #x100))
    (setq pc (crx-enc16 cpu pc #x25A1))            ; movd $32, r1 (cst4[10]=32)
    (setq pc (crx-enc32 cpu pc #x21E2 #x1234))      ; addd $0x1234, r2
    (setq pc (crx-enc48 cpu pc #x21F3 #xABCD #x0001)) ; addd $0xABCD0001, r3
    (setq pc (crx-enc16 cpu pc #x0554))            ; movb $-4, r4 -> r4[7:0]=0xFC
    (setq pc (crx-enc16 cpu pc #x1545))            ; movw $4, r5
    (setq pc (crx-enc16 cpu pc #x6112))            ; addd r1, r2 -> 0x1234 + 32 = 0x1254
    (crx-enc16 cpu pc #x3006))                      ; wait
  (crx-run cpu 20)
  (check-eq "r1-cst4"  (aref (crx-cpu-r cpu) 1) 32)
  (check-eq "r2-add"   (aref (crx-cpu-r cpu) 2) #x1254)
  (check-eq "r3-i32"   (aref (crx-cpu-r cpu) 3) #xABCD0001)
  (check-eq "r4-movb"  (aref (crx-cpu-r cpu) 4) #xFC)
  (check-eq "r5-movw"  (aref (crx-cpu-r cpu) 5) 4)

  ;; 2. CMP flags + bcond / scond / cmov
  (crx-start cpu #x200 #x2000)
  (setf (aref (crx-cpu-r cpu) 1) 10
        (aref (crx-cpu-r cpu) 2) 20
        (aref (crx-cpu-r cpu) 3) #xDEAD)
  (let ((pc #x200))
    (setq pc (crx-enc16 cpu pc #x6421))            ; cmpd r2, r1 (10 vs 20 -> L=0, Z=0, N=0)
    (setq pc (crx-enc16 cpu pc #xBBA4))            ; slo r4 (r1 <u r2 -> 1)
    (setq pc (crx-enc32 cpu pc #x3008 #x7C35))      ; cmovltd r3, r5 -> r5 = 0xDEAD
    (crx-enc16 cpu pc #x3006))                      ; wait
  (crx-run cpu 10)
  (check-eq "slo"  (aref (crx-cpu-r cpu) 4) 1)
  (check-eq "cmov" (aref (crx-cpu-r cpu) 5) #xDEAD)

  ;; 3. DSP / MAC / bswap / sign-extend
  (crx-start cpu #x300 #x2000)
  (setf (aref (crx-cpu-r cpu) 1) #x12345678
        (aref (crx-cpu-r cpu) 2) 7
        (aref (crx-cpu-r cpu) 3) #xFFFFFFFB)       ; -5
  (let ((pc #x300))
    (setq pc (crx-enc32 cpu pc #x3008 #x3F14))      ; bswap r1, r4 -> 0x78563412
    (setq pc (crx-enc32 cpu pc #x3008 #x6023))      ; macsd r2, r3 -> -35 -> hi:lo
    (setq pc (crx-enc32 cpu pc #x3008 #xA435))      ; absd r3, r5 -> 5
    (setq pc (crx-enc32 cpu pc #x3008 #x3146))      ; sextbd r4, r6 -> low byte 0x12 -> 0x12
    (crx-enc16 cpu pc #x3006))
  (crx-run cpu 10)
  (check-eq "bswap"  (aref (crx-cpu-r cpu) 4) #x78563412)
  (check-eq "mac-lo" (crx-cpu-lo cpu) #xFFFFFFDD)
  (check-eq "mac-hi" (crx-cpu-hi cpu) #xFFFFFFFF)
  (check-eq "absd"   (aref (crx-cpu-r cpu) 5) 5)
  (check-eq "sextbd" (aref (crx-cpu-r cpu) 6) #x12)

  ;; 4. Load / Store / Push / Popret / Bit ops
  (crx-start cpu #x400 #x3000)
  (setf (aref (crx-cpu-r cpu) 1) #x2400
        (aref (crx-cpu-r cpu) 2) #xCAFEBABE
        (aref (crx-cpu-r cpu) 14) #x420)
  (let ((pc #x400))
    (setq pc (crx-enc16 cpu pc #xE212))            ; stord r2, 8(r1) (disp4=2 * 4 = 8)
    (setq pc (crx-enc16 cpu pc #xA312))            ; loadd 8(r1), r3
    (setq pc (crx-enc16 cpu pc #xFFB3))            ; push r3
    (setq pc (crx-enc32 cpu pc #x3870 #x2408))      ; ? sbitd #0, 8(r1): check mem bit via rbase sbitd
    ;; Set bit 0 in mem[#x2400] (initially 0) via sbitd u5=0, (r1) => opc7=0x7C -> #xF801
    (setq pc (crx-enc16 cpu pc #xF801))            ; sbitd $0, (r1)
    (setq pc (crx-enc16 cpu pc #xFA01))            ; tbitd $0, (r1) -> F=1
    (crx-enc16 cpu pc #xFFD6))                      ; popret r6 -> pops r3 (#xCAFEBABE) to r6 & ret to ra (#x420)
  (crx-enc16 cpu #x420 #x3006)
  (crx-run cpu 15)
  (check-eq "ldst"    (aref (crx-cpu-r cpu) 3) #xCAFEBABE)
  (check-eq "popret"  (aref (crx-cpu-r cpu) 6) #xCAFEBABE)
  (check-eq "sbit-f"  (crx-psr-flag (crx-cpu-psr cpu) +psr-f+) 1)
  (check-eq "pc-ret"  (crx-cpu-pc cpu) #x422))

(finish-suite "crx_sem")
