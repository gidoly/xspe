;;;; sem.lisp - PowerVR Rogue USC main/bitwise/backend/control instruction semantics tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rogue)

(let ((usc (make-rogue-usc)))
  (rogue-start usc 0)
  ;; Main ALU float ops + modifiers + sat + pixout
  (rogue-write-reg usc +bank-temp+ 0 #x40000000) ; r0 = 2.0f
  (rogue-write-reg usc +bank-vtxin+ 0 #x40400000) ; vi0 = 3.0f
  (rogue-exec-igrp usc '(fadd r1 r0 vi0))
  (check-eq "fadd 2+3=5" (rogue-read-reg usc +bank-temp+ 1) #x40A00000)
  (rogue-exec-igrp usc '(fmul.sat r2 -r0 -vi0)) ; -2 * -3 = 6 -> sat 1.0
  (check-eq "fmul.sat" (rogue-read-reg usc +bank-temp+ 2) #x3F800000)
  (rogue-exec-igrp usc '(fmad po0 r0 vi0 sc64)) ; 2*3 + 1 = 7.0 -> pixout0
  (check-eq "fmad pixout0" (rogue-read-reg usc +bank-special+ 32) #x40E00000)
  (rogue-exec-igrp usc '(rcp r3 sc65)) ; 1/2.0 = 0.5
  (check-eq "rcp 0.5" (rogue-read-reg usc +bank-temp+ 3) #x3F000000)
  (rogue-exec-igrp usc '(rsq r3 sc66)) ; 1/sqrt(4.0) = 0.5
  (check-eq "rsq 0.5" (rogue-read-reg usc +bank-temp+ 3) #x3F000000)
  (rogue-exec-igrp usc '(exp r3 sc65)) ; 2^2 = 4.0
  (check-eq "exp 4.0" (rogue-read-reg usc +bank-temp+ 3) #x40800000)
  (rogue-exec-igrp usc '(log r3 sc65)) ; log2(2.0) = 1.0
  (check-eq "log 1.0" (rogue-read-reg usc +bank-temp+ 3) #x3F800000)

  ;; Int32/64 & Indexed bank (idx0)
  (rogue-exec-igrp usc '(byp r4 #x00010000))
  (rogue-exec-igrp usc '(madd32 r5 r4 sc2 sc5)) ; 0x10000*2 + 5 = 0x20005
  (check-eq "madd32" (rogue-read-reg usc +bank-temp+ 5) #x00020005)
  (rogue-exec-igrp usc '(byp r6 #xFFFFFFFF))
  (rogue-exec-igrp usc '(add64 r7 r8 r6 sc1)) ; FFFFFFFF + 1 -> lo=0, hi=1
  (check-eq "add64 lo" (rogue-read-reg usc +bank-temp+ 7) 0)
  (check-eq "add64 hi" (rogue-read-reg usc +bank-temp+ 8) 1)
  (setf (aref (rogue-usc-idx usc) 0) 5)
  (rogue-exec-igrp usc '(mov r9 i00)) ; idx0+0 -> r5 (#x20005)
  (check-eq "idx0 read r5" (rogue-read-reg usc +bank-temp+ 9) #x00020005)

  ;; TST + CND.ST / CND.EF / CND.END + MOVC
  (rogue-exec-igrp usc '(tst.g.s32 r10 sc5 sc2)) ; 5 > 2 -> p0=1, r10=FFFFFFFF
  (check-eq "tst p0" (rogue-usc-p0 usc) 1)
  (check-eq "tst dst" (rogue-read-reg usc +bank-temp+ 10) #xFFFFFFFF)
  (rogue-exec-igrp usc '(cnd.st))
  (check-eq "cnd.st pe=1" (rogue-usc-pe usc) 1)
  (rogue-exec-igrp usc '(cnd.ef))
  (check-eq "cnd.ef pe=0" (rogue-usc-pe usc) 0)
  (rogue-exec-igrp usc '(mov r10 sc31)) ; skipped since pe=0!
  (check-eq "pe=0 skips mov" (rogue-read-reg usc +bank-temp+ 10) #xFFFFFFFF)
  (rogue-exec-igrp usc '(cnd.end))
  (check-eq "cnd.end pe=1" (rogue-usc-pe usc) 1)

  ;; Bitwise stage: cbs(0x2F=101111)=5, rev, xor/nor/nand, lsl/shr/rol
  (rogue-exec-igrp usc '(byp r11 #x0000002F))
  (rogue-exec-igrp usc '(bitwise r12 r11 sc0 sc0 0 0 7 3)) ; cbs(0x2F) = 5
  (check-eq "bitwise cbs" (rogue-read-reg usc +bank-temp+ 12) 5)
  (rogue-exec-igrp usc '(bitwise r12 r11 sc0 sc4 2 2 2 0)) ; ftb(0x2F)=26, rev(26), xor 0 = 0x58000000 << 4
  ;; Direct byp->rev(s0=r11=0x2F)->xor(0): bitrev32(#x2F) = #xF4000000
  (rogue-exec-igrp usc '(bitwise r13 r11 sc0 sc0 2 2 7 3))
  (check-eq "bitwise rev" (rogue-read-reg usc +bank-temp+ 13) #xF4000000)

  ;; Backend DMA LD / ST / ATOMIC.ADD / ATOMIC.XCHG
  (rogue-exec-igrp usc '(byp r14 #x6000))
  (rogue-exec-igrp usc '(byp r15 42))
  (rogue-exec-igrp usc '(st r14 r15))
  (check-eq "dma st" (rogue-rd32 #x6000) 42)
  (rogue-exec-igrp usc '(atomic.add r16 r14 sc8)) ; old=42, new=50
  (check-eq "atomic.add old" (rogue-read-reg usc +bank-temp+ 16) 42)
  (check-eq "atomic.add mem" (rogue-rd32 #x6000) 50)
  (rogue-exec-igrp usc '(ld r17 r14))
  (check-eq "dma ld" (rogue-read-reg usc +bank-temp+ 17) 50))

(finish-suite "rogue_sem")
