;;;; dsp_lle.lisp - Shared GC/Wii DSP LLE integration: IFX DMA, mailbox execution, DIRQ, and PIINT.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(defun r16 (pa) (gc-read16 pa))
(defun w16 (pa v) (gc-write16 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w32 (pa v) (gc-write32 pa v))
(defun pi-dsp () (ldb (byte 1 6) (r32 #x0C003000)))

(gc-reset)
(w32 #x0C003000 #xFFFFFFFF)

;; 1. IFX DMA: RAM -> IRAM, RAM -> DRAM, DRAM -> RAM round-trip (big-endian 16-bit words)
(w32 #x1000 #x11223344)
(w32 #x1004 #x55667788)
(gcdsp-ifx-write *dsp* #xFFCE #x0000)
(gcdsp-ifx-write *dsp* #xFFCF #x1000)
(gcdsp-ifx-write *dsp* #xFFCD #x0080)
(gcdsp-ifx-write *dsp* #xFFC9 #x0002)
(gcdsp-ifx-write *dsp* #xFFCB 8)
(format t "dma-iram: ~4,'0X ~4,'0X ~4,'0X ~4,'0X~%"
        (aref (gcdsp-iram *dsp*) #x80) (aref (gcdsp-iram *dsp*) #x81)
        (aref (gcdsp-iram *dsp*) #x82) (aref (gcdsp-iram *dsp*) #x83))

(gcdsp-ifx-write *dsp* #xFFCD #x0040)
(gcdsp-ifx-write *dsp* #xFFC9 #x0000)
(gcdsp-ifx-write *dsp* #xFFCB 8)
(setf (aref (gcdsp-dram *dsp*) #x41) #xABCD)
(gcdsp-ifx-write *dsp* #xFFCF #x1100)
(gcdsp-ifx-write *dsp* #xFFC9 #x0001)
(gcdsp-ifx-write *dsp* #xFFCB 8)
(format t "dma-ram: ~8,'0X ~8,'0X regs=~4,'0X,~4,'0X,~4,'0X,~4,'0X,~4,'0X~%"
        (r32 #x1100) (r32 #x1104)
        (gcdsp-ifx-read *dsp* #xFFC9) (gcdsp-ifx-read *dsp* #xFFCB)
        (gcdsp-ifx-read *dsp* #xFFCD) (gcdsp-ifx-read *dsp* #xFFCE)
        (gcdsp-ifx-read *dsp* #xFFCF))

;; 2. Real isa.gcdsp execution: poll CMBH, verify IN_HI bit 15 stays set until CMBL read,
;;    send reply via DMBH/DMBL + DIRQ -> DSPINT -> PI +int-dsp+
(let ((prog (isa.gcdsp::gcdsp-assemble
             '((isa.gcdsp::sbset :i 5)                 ; enable EIE (SR bit 11)
               wait-mb
               (isa.gcdsp::lr :d 30 :m #xFFFE)         ; read CMBH
               (isa.gcdsp::andi :d 0 :i #x8000)        ; test bit 15
               (isa.gcdsp::jcc :cc 5 :a wait-mb)       ; loop while Z=1
               (isa.gcdsp::lr :d 30 :m #xFFFE)         ; latch CMBH into DRAM[#x10]
               (isa.gcdsp::sr :s 30 :m #x0010)
               (isa.gcdsp::lr :d 31 :m #xFFFF)         ; read CMBL (clears bit 31) into DRAM[#x11]
               (isa.gcdsp::sr :s 31 :m #x0011)
               (isa.gcdsp::lri :d 30 :i #xCAFE)
               (isa.gcdsp::sr :s 30 :m #xFFFC)         ; DMBH
               (isa.gcdsp::lri :d 31 :i #xBABE)
               (isa.gcdsp::sr :s 31 :m #xFFFD)         ; DMBL (pushes #xCAFEBABE)
               (isa.gcdsp::lri :d 30 :i 1)
               (isa.gcdsp::sr :s 30 :m #xFFFB)         ; DIRQ -> DSPINT
               (isa.gcdsp::halt))
             #x0010)))
  (loop for w in prog
        for i from #x0010
        do (setf (aref (gcdsp-iram *dsp*) i) w)))
(setf (aref (gcdsp-iram *dsp*) #x000E) (first (isa.gcdsp::gcdsp-assemble '((isa.gcdsp::halt)) #x000E)))

(setq *dsp-lle-active* 1)
(setf (gcdsp-pc *dsp*) #x0010 (gcdsp-halt *dsp*) 0 (gcdsp-exc *dsp*) 0 (gcdsp-refused *dsp*) 0)
;; Clear HALT, enable DSPINTMSK (bit 8)
(w16 #x0C00500A #x0100)
;; Poll while CPU->DSP mailbox is empty (1 + 3 + 3 = 7 steps -> still at wait-mb)
(let ((s (dsp-lle-step 7)))
  (format t "poll-empty: steps=~D pc=~4,'0X halt=~D ref=~D~%"
          s (gcdsp-pc *dsp*) (gcdsp-halt *dsp*) (gcdsp-refused *dsp*)))

;; CPU sends #x12345678: bit 15 of IN_HI stays 1 until DSP reads CMBL
(w16 #x0C005000 #x1234)
(w16 #x0C005002 #x5678)
(format t "mb-pending: in=~4,'0X~4,'0X~%" (r16 #x0C005000) (r16 #x0C005002))

(let ((s (dsp-lle-step 64)))
  (format t "run: steps=~D pc=~4,'0X halt=~D ref=~D in=~4,'0X~4,'0X dram=~4,'0X,~4,'0X~%"
          s (gcdsp-pc *dsp*) (gcdsp-halt *dsp*) (gcdsp-refused *dsp*)
          (r16 #x0C005000) (r16 #x0C005002)
          (aref (gcdsp-dram *dsp*) #x10) (aref (gcdsp-dram *dsp*) #x11))
  (format t "reply: dmbh=~4,'0X out=~4,'0X~4,'0X csr=~4,'0X dsp=~D~%"
          (gcdsp-ifx-read *dsp* #xFFFC)
          (r16 #x0C005004) (r16 #x0C005006)
          (r16 #x0C00500A) (pi-dsp)))

;; 3. DSPCR.RES resets *dsp* and IFX regs while keeping *dsp-lle-active*;
;;    DSPCR.PIINT raises external interrupt level 7 (PC = #x000E) and halt stops stepping
(w16 #x0C00500A #x0001)
(format t "res: active=~D pc=~4,'0X halt=~D dscr=~4,'0X dsbl=~4,'0X~%"
        *dsp-lle-active* (gcdsp-pc *dsp*) (gcdsp-halt *dsp*)
        (gcdsp-ifx-read *dsp* #xFFC9) (gcdsp-ifx-read *dsp* #xFFCB))

(setf (aref (gcdsp-iram *dsp*) #x0020) (first (isa.gcdsp::gcdsp-assemble '((isa.gcdsp::nop)) #x0020)))
(setf (aref (gcdsp-iram *dsp*) #x0021) (first (isa.gcdsp::gcdsp-assemble '((isa.gcdsp::halt)) #x0021)))
(setf (gcdsp-pc *dsp*) #x0020 (gcdsp-sr *dsp*) #x0800 (gcdsp-halt *dsp*) 0)
(w16 #x0C00500A #x0002)
(let ((ints-pre (gcdsp-ints *dsp*))
      (s1 (dsp-lle-step 1))
      (s2 (dsp-lle-step 10)))
  (format t "piint: pre=~2,'0X s1=~D s2=~D pc=~4,'0X halt=~D ints=~2,'0X ref=~D~%"
          ints-pre s1 s2 (gcdsp-pc *dsp*) (gcdsp-halt *dsp*)
          (gcdsp-ints *dsp*) (gcdsp-refused *dsp*)))

(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)
