;;;; ndma_dsp_rsa_y2r_gic.lisp - Unit tests for 3DS LLE Batch 16:
;;;;   - ARM9 NDMA per-channel interval timer (NDMA_BCNT prescaler/interval) & channel abort
;;;;   - Teak DSP PSTS bit 9 (PSEM pending), Data RAM bank 1 (+dsp-data+), & byte-lane PADR
;;;;   - ARM9 RSA RSA_SLOTSIZE hardware tracking on EXPFIFO upload & KEY_SET modexp guard
;;;;   - Y2R self-clearing FIFO flush (Y2R_CNT bit 28) for input and output FIFOs
;;;;   - MPCore SCU_CONFIG New3DS 4-core reporting & GIC PMR/RPR/preemption/SGIR nesting
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (id got exp)
  (declare (type u32 id got exp))
  (when (/= got exp)
    (say 0 "FAIL #" (udec id) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun ndma-ch-reg (ch off)
  (declare (type u32 ch off))
  (+ #x10002004 (* ch #x1C) off))

(defun test-ndma-interval-and-abort ()
  (lle-reset)
  ;; Clear ARM9 IRQ flags and enable NDMA ch 0 & ch 1 IRQs (bits 0..1)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10001000 #x00000003)
  (lle-write32 1 #x10002000 #x00000001) ; NDMA_GCNT global enable

  ;; Prepare 8 source words in ARM9 WRAM #x08004000..#x0800401F, zero dest #x08004100..#x0800411F
  (dotimes (i 8)
    (lle-write32 1 (+ #x08004000 (* i 4)) (+ #xB1600001 i))
    (lle-write32 1 (+ #x08004100 (* i 4)) 0))

  ;; Channel 0: finite transfer TCNT=8, WCNT=2 (2 words/block), BCNT: prescaler=4 (code 1), interval=5 -> 20 cycles/block
  ;; Mode 15 non-immediate (bit 28=0, bits 27:24=15), IRQ_EN (bit 30), ENABLE (bit 31)
  (lle-write32 1 (ndma-ch-reg 0 #x00) #x08004000) ; SAD
  (lle-write32 1 (ndma-ch-reg 0 #x04) #x08004100) ; DAD
  (lle-write32 1 (ndma-ch-reg 0 #x08) 8)          ; TCNT = 8 words
  (lle-write32 1 (ndma-ch-reg 0 #x0C) 2)          ; WCNT = 2 words per block
  (lle-write32 1 (ndma-ch-reg 0 #x10) #x00010005) ; BCNT: prescaler=4, interval=5
  (lle-write32 1 (ndma-ch-reg 0 #x18) #xCF000000) ; ENABLE | IRQ_EN | mode=15

  ;; Before 20 cycles: nothing transferred yet
  (lle-ndma-tick 19)
  (check-eq 1 (lle-read32 1 #x08004100) 0)
  (check-eq 2 (logand (lle-read32 1 (ndma-ch-reg 0 #x18)) #x80000000) #x80000000)

  ;; +1 cycle (= 20 total): block 0 (2 words) transferred
  (lle-ndma-tick 1)
  (check-eq 3 (lle-read32 1 #x08004100) #xB1600001)
  (check-eq 4 (lle-read32 1 #x08004104) #xB1600002)
  (check-eq 5 (lle-read32 1 #x08004108) 0)
  (check-eq 6 (logand (lle-read32 1 #x10001004) 1) 0)

  ;; +40 cycles (= 60 total): blocks 1 and 2 transferred (6 words total)
  (lle-ndma-tick 40)
  (check-eq 7 (lle-read32 1 #x08004114) #xB1600006)
  (check-eq 8 (lle-read32 1 #x08004118) 0)
  (check-eq 9 (logand (lle-read32 1 #x10001004) 1) 0)

  ;; +20 cycles (= 80 total): final block 3 transferred, bit 31 auto-clears, IRQ9 bit 0 fires
  (lle-ndma-tick 20)
  (check-eq 10 (lle-read32 1 #x0800411C) #xB1600008)
  (check-eq 11 (logand (lle-read32 1 (ndma-ch-reg 0 #x18)) #x80000000) 0)
  (check-eq 12 (logand (lle-read32 1 #x10001004) 1) 1)
  (lle-write32 1 #x10001004 1)

  ;; Channel 1: repeat-mode fill with BCNT interval=10, prescaler=1, then abort via clearing bit 31
  (lle-write32 1 #x08004200 0)
  (lle-write32 1 #x08004204 0)
  (lle-write32 1 (ndma-ch-reg 1 #x04) #x08004200)
  (lle-write32 1 (ndma-ch-reg 1 #x0C) 1)          ; WCNT = 1 word/block
  (lle-write32 1 (ndma-ch-reg 1 #x10) #x0000000A) ; BCNT: prescaler=1, interval=10
  (lle-write32 1 (ndma-ch-reg 1 #x14) #xCAFE1616) ; FDATA
  ;; ENABLE | IRQ_EN | REPEAT | mode=15 | src-mode=3 (fill) | dst-mode=0 (inc)
  (lle-write32 1 (ndma-ch-reg 1 #x18) #xEF006000)
  (lle-ndma-tick 10)
  (check-eq 13 (lle-read32 1 #x08004200) #xCAFE1616)
  (check-eq 14 (lle-read32 1 #x08004204) 0)
  (check-eq 15 (logand (lle-read32 1 #x10001004) 2) 2)
  (lle-write32 1 #x10001004 2)

  ;; Abort channel 1 by clearing bit 31: subsequent ticks must not transfer or raise IRQ
  (lle-write32 1 (ndma-ch-reg 1 #x18) #x6F006000)
  (lle-ndma-tick 50)
  (check-eq 16 (lle-read32 1 #x08004204) 0)
  (check-eq 17 (logand (lle-read32 1 #x10001004) 2) 0)
  nil)

(defun test-dsp-psts-bank1-and-bytelane ()
  (lle-reset)
  ;; Initial DSP_PSTS has PDATA read ready (#x0020) and bit 9 (PSEM pending) clear
  (check-eq 20 (logand (lle-read16 0 #x1010300C) #x0200) 0)

  ;; Write DSP_PSEM (#x10103010) -> PSTS bit 9 asserts; partial clear keeps bit 9; full clear drops bit 9
  (lle-write16 0 #x10103010 #x0005)
  (check-eq 21 (logand (lle-read16 0 #x1010300C) #x0200) #x0200)
  (dsp-clear-psem #x0001)
  (check-eq 22 (lle-read16 0 #x10103010) #x0004)
  (check-eq 23 (logand (lle-read16 0 #x1010300C) #x0200) #x0200)
  (dsp-clear-psem #x0004)
  (check-eq 24 (lle-read16 0 #x10103010) 0)
  (check-eq 25 (logand (lle-read16 0 #x1010300C) #x0200) 0)

  ;; Data-memory Bank 0 vs Bank 1 isolation (PCFG bit 14=0, bits 13:12=bank, bit 1=auto-inc)
  (lle-write16 0 #x10103008 #x0003) ; bank 0, auto-inc, reset
  (lle-write16 0 #x10103004 #x0010)
  (lle-write16 0 #x10103000 #x1234)
  (lle-write16 0 #x10103000 #x5678)
  (check-eq 26 (lle-read16 0 #x10103004) #x0012)

  (lle-write16 0 #x10103008 #x1003) ; bank 1, auto-inc, reset
  (lle-write16 0 #x10103004 #x0010)
  (lle-write16 0 #x10103000 #xABCD)
  (lle-write16 0 #x10103000 #xEF01)
  (check-eq 27 (lle-read16 0 #x10103004) #x0012)

  ;; Read back bank 0 (must still be #x1234/#x5678) and bank 1 (must be #xABCD/#xEF01)
  (lle-write16 0 #x10103008 #x0003)
  (lle-write16 0 #x10103004 #x0010)
  (check-eq 28 (lle-read16 0 #x10103000) #x1234)
  (check-eq 29 (lle-read16 0 #x10103000) #x5678)

  (lle-write16 0 #x10103008 #x1003)
  (lle-write16 0 #x10103004 #x0010)
  (check-eq 30 (lle-read16 0 #x10103000) #xABCD)
  (check-eq 31 (lle-read16 0 #x10103000) #xEF01)

  ;; Split byte-lane write to DSP_PDATA: low byte keeps PADR, high byte increments PADR
  (lle-write16 0 #x10103008 #x0003)
  (lle-write16 0 #x10103004 #x0020)
  (lle-write8  0 #x10103000 #xAD)
  (check-eq 32 (lle-read16 0 #x10103004) #x0020)
  (lle-write8  0 #x10103001 #xDE)
  (check-eq 33 (lle-read16 0 #x10103004) #x0021)
  (lle-write16 0 #x10103004 #x0020)
  (check-eq 34 (lle-read16 0 #x10103000) #xDEAD)
  nil)

(defun test-rsa-slotsize-and-keyset-guard ()
  (lle-reset)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10001000 (ash 1 22)) ; enable ARM9 RSA IRQ (bit 22)

  ;; Select slot 0, load modulus 3233 and message 65, but do NOT upload exponent (KEY_SET=0)
  (lle-write32 1 #x1000B000 #x00000000)
  (lle-write32 1 #x1000B4FC 3233)
  (lle-write32 1 #x1000B8FC 65)
  (check-eq 40 (lle-read32 1 #x1000B100) 0)
  (check-eq 41 (lle-read32 1 #x1000B104) 0)

  ;; START on unset keyslot: must clear busy, leave TXT untouched, and not raise IRQ 22
  (lle-write32 1 #x1000B000 #x00000003)
  (check-eq 42 (logand (lle-read32 1 #x1000B000) 1) 0)
  (check-eq 43 (lle-read32 1 #x1000B8FC) 65)
  (check-eq 44 (logand (lle-read32 1 #x10001004) (ash 1 22)) 0)

  ;; Upload 3 exponent words to slot 1 via RSA_EXPFIFO (#x1000B200) -> RSA_SLOTSIZE tracks 1, 2, 3
  (lle-write32 1 #x1000B000 #x00000010) ; slot 1
  (lle-write32 1 #x1000B200 0)
  (check-eq 45 (lle-read32 1 #x1000B114) 1)
  (check-eq 46 (logand (lle-read32 1 #x1000B110) 1) 1)
  (lle-write32 1 #x1000B200 0)
  (check-eq 47 (lle-read32 1 #x1000B114) 2)
  (lle-write32 1 #x1000B200 17)
  (check-eq 48 (lle-read32 1 #x1000B114) 3)

  ;; Clearing RSA_SLOTCNT bit 0 clears RSA_SLOTSIZE back to 0
  (lle-write32 1 #x1000B110 0)
  (check-eq 49 (lle-read32 1 #x1000B114) 0)

  ;; Slot 0: upload exponent 17, run 65^17 mod 3233 = 2790 -> succeeds, raises IRQ 22, SLOTSIZE=1
  (lle-write32 1 #x1000B000 #x00000000)
  (lle-write32 1 #x1000B0F0 17)
  (check-eq 50 (lle-read32 1 #x1000B104) 1)
  (lle-write32 1 #x1000B000 #x00000003)
  (check-eq 51 (lle-read32 1 #x1000B8FC) 2790)
  (check-eq 52 (logand (lle-read32 1 #x10001004) (ash 1 22)) (ash 1 22))
  (check-eq 53 (lle-read32 1 #x1000B104) 1)
  nil)

(defun test-y2r-fifo-flush ()
  (lle-reset)
  ;; Identity Y-only coefficients (C0 = #x100) and alpha = #xCC
  (lle-write32 0 #x10102010 #x0100)
  (lle-write32 0 #x10102008 #x00CC)

  ;; Push a YUV pixel then flush FIFOs via Y2R_CNT bit 28 (#x10000000)
  (lle-write32 0 #x10102030 #x80)
  (lle-write32 0 #x10102034 #x80)
  (lle-write32 0 #x10102038 #x80)
  (lle-write32 0 #x10102000 #x10000000)
  (check-eq 60 (lle-read32 0 #x10102000) 0) ; bit 28 self-cleared
  ;; Start conversion with now-empty input FIFOs -> RGB output FIFO must be empty
  (lle-write32 0 #x10102000 #x80000000)
  (check-eq 61 (lle-read32 0 #x10102040) 0)

  ;; Push two pixels, convert, read first pixel, then flush remaining output pixel via bit 28
  (lle-write32 0 #x10102030 #x80)
  (lle-write32 0 #x10102034 #x80)
  (lle-write32 0 #x10102038 #x80)
  (lle-write32 0 #x10102030 #x40)
  (lle-write32 0 #x10102034 #x80)
  (lle-write32 0 #x10102038 #x80)
  (lle-write32 0 #x10102000 #x80000000)
  (check-eq 62 (lle-read32 0 #x10102040) #x808080CC)
  (lle-write32 0 #x10102000 #x10000000)
  (check-eq 63 (lle-read32 0 #x10102040) 0)
  nil)

(defun test-mpcore-scu-n3ds-and-gic-preemption ()
  (lle-reset)
  ;; SCU_CONFIG (#x17E00004): lle-reset defaults to New3DS (3 = 4 CPUs); clearing bit 2 -> Old3DS (1 = 2 CPUs)
  (check-eq 70 (lle-read32 0 #x17E00004) #x00000003)
  (lle-write16 0 #x10140FFC #x0001) ; Old3DS (bit 2 clear)
  (check-eq 71 (lle-read32 0 #x17E00004) #x00000001)
  (lle-write16 0 #x10140FFC #x0007) ; restore New3DS
  (check-eq 72 (lle-read32 0 #x17E00004) #x00000003)

  ;; GIC priority masking (PMR), running priority (RPR), and active-bit preemption
  (setq *bus-master* 0)
  (lle-write32 0 #x17E01000 1) ; GICD_CTLR enable
  (lle-write32 0 #x17E00100 1) ; GICC_CTLR enable
  (lle-write32 0 #x17E00108 0) ; GICC_BPR = 0 (all priority bits for preemption)
  ;; Enable SPI #x50 (80) and #x51 (81), route both to Core 0 (target bit 0)
  (lle-write32 0 #x17E01108 #x00030000) ; ISENABLER2 bits 16..17
  (lle-write8  0 #x17E01850 #x01)      ; ITARGETSR[#x50] = CPU0
  (lle-write8  0 #x17E01851 #x01)      ; ITARGETSR[#x51] = CPU0
  (lle-write8  0 #x17E01450 #x80)      ; IPRIORITYR[#x50] = #x80 (lower prio)
  (lle-write8  0 #x17E01451 #x40)      ; IPRIORITYR[#x51] = #x40 (higher prio)

  ;; Set PMR = #x60: SPI #x50 (#x80 >= #x60) must be masked, SPI #x51 (#x40 < #x60) must signal
  (lle-write32 0 #x17E00104 #x60)
  (lle-write32 0 #x17E01208 #x00010000) ; ISPENDR2 bit 16 (#x50)
  (check-eq 73 (arm-irq-line *arm11-0*) 0)
  (check-eq 74 (lle-read32 0 #x17E00114) #xFF) ; GICC_RPR idle

  ;; Raise PMR = #xF0: #x50 now signals; ack #x50 -> RPR becomes #x80
  (lle-write32 0 #x17E00104 #xF0)
  (check-eq 75 (arm-irq-line *arm11-0*) 1)
  (let ((iar0 (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar0))
    (check-eq 76 iar0 #x50)
    (check-eq 77 (lle-read32 0 #x17E00114) #x80) ; RPR = #x80
    (check-eq 78 (arm-irq-line *arm11-0*) 0)

    ;; Pend higher-priority #x51 (#x40 < #x80) while #x50 is active -> must preempt!
    (lle-write32 0 #x17E01208 #x00020000) ; ISPENDR2 bit 17 (#x51)
    (check-eq 79 (arm-irq-line *arm11-0*) 1)
    (let ((iar1 (lle-read32 0 #x17E0010C)))
      (declare (type u32 iar1))
      (check-eq 80 iar1 #x51)
      (check-eq 81 (lle-read32 0 #x17E00114) #x40) ; RPR = #x40
      ;; EOI #x51 -> RPR unwinds back to #x80
      (lle-write32 0 #x17E00110 iar1)
      (check-eq 82 (lle-read32 0 #x17E00114) #x80))
    ;; EOI #x50 -> RPR unwinds back to #xFF (idle)
    (lle-write32 0 #x17E00110 iar0)
    (check-eq 83 (lle-read32 0 #x17E00114) #xFF)
    (check-eq 84 (arm-irq-line *arm11-0*) 0))

  ;; Core 0 -> Core 1 SGIR IPI: wakes halted Core 1 and delivers SGI ID 3 to Core 1 only
  (setq *bus-master* 1)
  (lle-write32 0 #x17E01100 #x00000008) ; Core 1 ISENABLER0: enable SGI 3
  (lle-write32 0 #x17E00104 #xF0)       ; Core 1 PMR
  (lle-write32 0 #x17E00100 1)          ; Core 1 GICC_CTLR enable
  (setf (arm-halted *arm11-1*) 1)
  (setq *bus-master* 0)
  (lle-write32 0 #x17E01F00 #x00020003) ; target list=CPU1 (bit 17), SGI ID=3
  (check-eq 85 (arm-halted *arm11-1*) 0)
  (check-eq 86 (arm-irq-line *arm11-0*) 0)
  (check-eq 87 (arm-irq-line *arm11-1*) 1)
  (setq *bus-master* 1)
  (let ((sgi-iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 sgi-iar))
    (check-eq 88 (logand sgi-iar #x3FF) 3)
    (lle-write32 0 #x17E00110 sgi-iar)
    (check-eq 89 (arm-irq-line *arm11-1*) 0))
  (setq *bus-master* 0)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-ndma-interval-and-abort)
  (test-dsp-psts-bank1-and-bytelane)
  (test-rsa-slotsize-and-keyset-guard)
  (test-y2r-fifo-flush)
  (test-mpcore-scu-n3ds-and-gic-preemption)
  (say 0 "ctr_lle_ndma_dsp_rsa_y2r_gic: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_ndma_dsp_rsa_y2r_gic failed"))
