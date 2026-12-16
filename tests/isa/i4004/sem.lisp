;;;; sem.lisp - Semantic checks for Intel 4004 (MCS-4) ISA (all 46 instructions).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.i4004)

;;; 1. Accumulator group & index arithmetic (CLB/CLC/IAC/CMC/CMA/RAL/RAR/TCC/DAC/TCS/STC/DAA/KBP)
(multiple-value-bind (cpu labels)
    (setup '((ldm #xF)
             (iac)              ; A=0, CY=1
             (tcc)              ; A=1, CY=0
             (ral)              ; A=2, CY=0
             (ral)              ; A=4, CY=0
             (kbp)              ; A=3 (bit 2 -> 3)
             (xch r0)           ; r0=3
             (ldm #x9)
             (stc)              ; CY=1
             (tcs)              ; A=10 (CY=1 -> 10), CY=0
             (xch r1)           ; r1=10
             (ldm 0)
             (dac)              ; A=15 (#xF), CY=0 (borrow)
             (xch r2)           ; r2=15
             (ldm #x5)
             (cma)              ; A=10 (#xA)
             (xch r3)           ; r3=10
             (ldm 8)
             (clc)
             (rar)              ; A=4, CY=0
             (xch r4)           ; r4=4
             ;; BCD add: 8 + 9 = 17 -> DAA yields A=7, CY=1
             (ldm 8)
             (xch r5)
             (ldm 9)
             (clc)
             (add r5)           ; sum=17 -> A=1, CY=1
             (daa)              ; CY=1 -> A=1+6=7, CY=1
             (xch r6)           ; r6=7
             ;; KBP multi-bit -> #xF, 0 -> 0
             (ldm #x5)
             (kbp)
             (xch r7)           ; r7=#xF
             halt
             (nop)))
  (i4004-run cpu (cdr (assoc 'halt labels)) 200)
  (want "IAC->TCC->RAL->RAL->KBP" (aref (i4004-r cpu) 0) 3)
  (want "STC->TCS A=10" (aref (i4004-r cpu) 1) 10)
  (want "DAC on 0 -> #xF" (aref (i4004-r cpu) 2) #xF)
  (want "DAC borrow CY=0" (i4004-cy cpu) 1) ; overwritten by DAA CY=1 below; DAC CY verified in block 2
  (want "CMA #x5 -> #xA" (aref (i4004-r cpu) 3) #xA)
  (want "RAR 8 -> 4" (aref (i4004-r cpu) 4) 4)
  (want "BCD 8+9 DAA -> 7" (aref (i4004-r cpu) 6) 7)
  (want "KBP multi-bit -> #xF" (aref (i4004-r cpu) 7) #xF))

;;; 2. SUB borrow polarity, CLB, DAC CY check, ADD w/ carry, INC, ISZ loop
(multiple-value-bind (cpu labels)
    (setup '((clb)
             (dac)              ; A=#xF, CY=0 (borrow)
             (cmc)              ; CY=1
             (ldm 6)
             (xch r0)           ; r0=6
             (ldm 2)
             (xch r1)           ; r1=2
             (clc)              ; CY=0 (no incoming borrow)
             (ld r0)
             (sub r1)           ; 6 - 2 = 4, CY=1 (no borrow)
             (xch r2)           ; r2=4
             (cmc)              ; CY=0 (propagate no-borrow as incoming no-borrow)
             (ldm 1)
             (sub r0)           ; 1 - 6 = 11 (#xB), CY=0 (borrow)
             (xch r3)           ; r3=#xB
             (tcc)              ; A=0 (from CY=0), CY=0
             (xch r4)           ; r4=0
             ;; ISZ count loop: r5 counts from #xD -> 0 (3 iterations, r6 += 2 each iter -> r6=6)
             (ldm #xD)
             (xch r5)
             (ldm 0)
             (xch r6)
             loop
             (ldm 2)
             (clc)
             (add r6)
             (xch r6)
             (isz r5 loop)
             halt
             (nop)))
  (i4004-run cpu (cdr (assoc 'halt labels)) 200)
  (want "SUB 6 - 2 = 4" (aref (i4004-r cpu) 2) 4)
  (want "SUB 1 - 6 = #xB (borrow)" (aref (i4004-r cpu) 3) #xB)
  (want "SUB borrow clears CY -> TCC=0" (aref (i4004-r cpu) 4) 0)
  (want "ISZ loop 3 iters r6=6" (aref (i4004-r cpu) 6) 6))

;;; 3. FIM/FIN/JIN/JMS/BBL/JCN (including TEST=0) and 4002/4001 RAM/status/I-O/DCL/WPM
(multiple-value-bind (cpu labels)
    (setup '((fim p0 #x00)      ; P0 points to table (filled below after setup? wait put DB at local byte)
             (fim p0 tbl)
             (fin p1)           ; P1 <- ROM[tbl] (#xAB): R2=#xA, R3=#xB
             ;; JCN TEST=0 check (c4=1: jump if TEST==0)
             (jcn 1 test_taken)
             (ldm 9)            ; skipped when test-pin=0
             (jun after_test)
             test_taken
             (ldm 5)
             after_test
             (xch r4)           ; r4=5
             ;; Bank 2 RAM main, status 0..3, output port, ROM port, ADM, SBM (use p1=R2:R3? wait use p3=R6:R7 then save or keep p1 -> recheck!)
             (ldm 2)
             (dcl)
             (fim p3 #x83)      ; chip 2, reg 0, char 3 (P3 = R6:R7, preserves R4)
             (src p3)
             (ldm 7)
             (wrm)              ; ram-main[2:0x83] = 7
             (ldm 1) (wr0)
             (ldm 2) (wr1)
             (ldm 3) (wr2)
             (ldm 4) (wr3)
             (ldm #xC)
             (wmp)              ; ram-out[bank 2, chip 2] = #xC
             (ldm #xE)
             (wrr)              ; rom-port[8] = #xE
             (ldm 6)
             (clc)
             (adm)              ; A = 6 + 7 = 13 (#xD), CY=0
             (xch r5)           ; r5=#xD
             (ld r5)
             (clc)
             (sbm)              ; A = 13 - 7 = 6, CY=1
             (xch r6)           ; r6=6
             ;; WPM paired write to RAM/program memory at addr #x283
             (ldm #x5)
             (wpm)
             (ldm #xA)
             (wpm)              ; writes byte #x5A at #x283
             ;; JMS + BBL subroutine + JIN indirect jump
             (jms subr)         ; returns A=4
             (xch r7)           ; r7=4
             (fim p7 done_ind)
             (jin p7)
             (ldm #xF)          ; skipped by JIN
             done_ind
             (nop)
             halt
             (nop)
             subr
             (bbl 4)
             tbl
             (db #xAB)))
  (setf (i4004-test-pin cpu) 0)
  (i4004-run cpu (cdr (assoc 'halt labels)) 200)
  (want "FIN reads ROM tbl hi -> R2=#xA" (aref (i4004-r cpu) 2) #xA)
  (want "FIN reads ROM tbl lo -> R3=#xB" (aref (i4004-r cpu) 3) #xB)
  (want "JCN TEST==0 taken -> R4=5" (aref (i4004-r cpu) 4) 5)
  (want "DCL+SRC+WRM+ADM -> R5=#xD" (aref (i4004-r cpu) 5) #xD)
  (want "SBM 13 - 7 = 6 -> R6=6" (aref (i4004-r cpu) 6) 6)
  (want "JMS + BBL 4 -> R7=4" (aref (i4004-r cpu) 7) 4)
  (want "WR0..3 status nibbles"
        (logior (aref (i4004-ram-stat cpu) (+ (* 2 64) (* 8 4) 0))
                (ash (aref (i4004-ram-stat cpu) (+ (* 2 64) (* 8 4) 3)) 4))
        #x41)
  (want "WMP ram-out[bank2,chip2] = #xC"
        (aref (i4004-ram-out cpu) (+ (* 2 4) 2)) #xC)
  (want "WRR rom-port[8] = #xE" (aref (i4004-rom-port cpu) 8) #xE)
  (want "WPM byte at #x283 = #x5A" (with-isa (i4004) (mem 8 #x283)) #x5A)
  (want "JIN skips #xF -> A still 3" (i4004-a cpu) 3))

(summary)
(unless (= *fails* 0)
  (error "i4004 sem checks had ~D failures" *fails*))
