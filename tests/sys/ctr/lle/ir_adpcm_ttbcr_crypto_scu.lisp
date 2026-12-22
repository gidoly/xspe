;;;; ir_adpcm_ttbcr_crypto_scu.lisp - Unit tests for 3DS LLE IR transceiver (#x1014B000, SPI #x6D),
;;;;                                  CSND IMA-ADPCM & PSG/Noise capture mixing, ARM11 VMSA TTBCR PD0/PD1,
;;;;                                  ARM11 SHA SPI #x44 & RSA_SLOTSIZE WP, and SCU filter/access regs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (id got exp)
  (declare (type u32 id got exp))
  (when (/= got exp)
    (say 0 "FAIL #" (udec id) ": got=" (hex got 8) " exp=" (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun test-ir-transceiver ()
  (lle-reset)
  ;; Reset state: IR_CNT=0, IR_STAT=4 (TX empty), IR_BAUD=0
  (check-eq 1 (lle-read32 0 #x1014B000) 0)
  (check-eq 2 (lle-read32 0 #x1014B004) #x00000004)
  (check-eq 3 (lle-read32 0 #x1014B00C) 0)

  ;; Subword IR_BAUD R/W (16-bit masked)
  (lle-write8 0 #x1014B00C #x34)
  (lle-write8 0 #x1014B00D #x12)
  (lle-write8 0 #x1014B00E #xFF)
  (check-eq 4 (lle-read32 0 #x1014B00C) #x00001234)
  (check-eq 5 (lle-read16 0 #x1014B00C) #x1234)
  (check-eq 6 (lle-read8  0 #x1014B00D) #x12)

  ;; Enable GIC distributor + CPU0 + SPI #x6D (109 -> reg 3 bit 13 = #x2000)
  (lle-write32 0 #x17E01000 1)
  (lle-write32 0 #x17E00100 1)
  (lle-write32 0 #x17E00104 #xFF)
  (lle-write32 0 #x17E0110C #x00002000)

  ;; Enable + loopback + RX IRQ enable (#x103)
  (lle-write32 0 #x1014B000 #x00000103)
  (check-eq 7 (lle-read32 0 #x1014B000) #x00000103)
  (check-eq 8 (logand (lle-read32 0 #x17E0120C) #x2000) 0)

  ;; Loopback TX -> RX FIFO and GIC SPI #x6D assertion
  (lle-write8 0 #x1014B008 #xA5)
  (lle-write8 0 #x1014B008 #x5A)
  (check-eq 9  (lle-read32 0 #x1014B004) #x80000205)
  (check-eq 10 (logand (lle-read32 0 #x17E0120C) #x2000) #x2000)
  (check-eq 11 (lle-read8  0 #x1014B008) #xA5)
  (check-eq 12 (lle-read8  0 #x1014B008) #x5A)
  (check-eq 13 (lle-read32 0 #x1014B004) #x00000004)
  (check-eq 14 (logand (lle-read32 0 #x17E0120C) #x2000) 0)

  ;; External RX injection + FIFO flush (IR_CNT bit 2 self-clearing)
  (ir-push-rx-byte #x3C)
  (check-eq 15 (lle-read32 0 #x1014B004) #x80000105)
  (check-eq 16 (logand (lle-read32 0 #x17E0120C) #x2000) #x2000)
  (lle-write8 0 #x1014B000 #x07)
  (check-eq 17 (lle-read32 0 #x1014B000) #x00000103)
  (check-eq 18 (lle-read32 0 #x1014B004) #x00000004)
  (check-eq 19 (logand (lle-read32 0 #x17E0120C) #x2000) 0)

  ;; Non-loopback TX empty IRQ enable (#x201) -> asserts when TX empty, clears on TX push
  (lle-write32 0 #x1014B000 #x00000201)
  (check-eq 20 (lle-read32 0 #x1014B004) #x80000004)
  (check-eq 21 (logand (lle-read32 0 #x17E0120C) #x2000) #x2000)
  (lle-write8 0 #x1014B008 #x77)
  (check-eq 22 (lle-read32 0 #x1014B004) #x00010000)
  (check-eq 23 (logand (lle-read32 0 #x17E0120C) #x2000) 0)
  nil)

(defun test-csnd-adpcm-and-psg-noise ()
  (lle-reset)
  ;; 1. IMA-ADPCM channel 0 (fmt=2, loop-mode=1): header pred=100 (#x0064), idx=0; nibbles 4, 8, 7, 0
  (lle-write16 0 #x20042000 #x0064)
  (lle-write8  0 #x20042002 0)
  (lle-write8  0 #x20042003 0)
  (lle-write8  0 #x20042004 #x84)
  (lle-write8  0 #x20042005 #x07)
  (lle-write32 0 #x10103408 #x20042000)
  (lle-write32 0 #x1010340C 6)
  (lle-write32 0 #x10103400 #x80002400) ; PLAY | fmt=2 | loop=1

  ;; Trigger CAP0 (16-bit one-shot, 5 samples = 10 bytes)
  (lle-write32 0 #x10103804 #x20042100)
  (lle-write32 0 #x10103808 10)
  (lle-write32 0 #x10103800 #x80000000)
  (check-eq 30 (lle-read16 0 #x20042100) #x006B) ; 107
  (check-eq 31 (lle-read16 0 #x20042102) #x006A) ; 106
  (check-eq 32 (lle-read16 0 #x20042104) #x0079) ; 121
  (check-eq 33 (lle-read16 0 #x20042106) #x007B) ; 123
  (check-eq 34 (lle-read16 0 #x20042108) #x006B) ; looped back to sample 0 (107)

  ;; 2. PSG square wave on channel 8 (fmt=3, duty=1 -> high on phase 0..1, low on 2..7)
  (lle-write32 0 #x10103400 0)
  (lle-write32 0 #x10103480 #x80003001)
  (lle-write32 0 #x10103804 #x20042200)
  (lle-write32 0 #x10103808 16)
  (lle-write32 0 #x10103800 #x80000000)
  (check-eq 35 (lle-read16 0 #x20042200) #x4000) ; +16384
  (check-eq 36 (lle-read16 0 #x20042202) #x4000) ; +16384
  (check-eq 37 (lle-read16 0 #x20042204) #xC000) ; -16384
  (check-eq 38 (lle-read16 0 #x2004220E) #xC000) ; -16384

  ;; 3. LFSR white noise on channel 14 (fmt=3, 15-bit LFSR from #x7FFF: sample 0 = +16384, sample 15 = -16384)
  (lle-write32 0 #x10103480 0)
  (lle-write32 0 #x101034E0 #x80003000)
  (lle-write32 0 #x10103804 #x20042300)
  (lle-write32 0 #x10103808 32)
  (lle-write32 0 #x10103800 #x80000000)
  (check-eq 39 (lle-read16 0 #x20042300) #x4000)
  (check-eq 40 (lle-read16 0 #x2004231E) #xC000)
  nil)

(defun test-vmsa-ttbcr-pd0-pd1 ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; Set up TTBR0 at #x20020000 and TTBR1 at #x20024000 with N=1 (split at #x80000000)
  (lle-zero-range #x20020000 #x8000)
  (lle-write32 0 #x20100000 #x11223344)
  (lle-write32 0 #x20100004 #xAAAAAAAA)
  (lle-write32 0 #x20200000 #x55667788)
  ;; L1 1 MiB section entries: VA #x00100000 -> PA #x20100000 (TTBR0 idx 1), VA #x80100000 -> PA #x20200000 (TTBR1 idx #x801)
  (lle-write32 0 (+ #x20020000 (* 1 4)) #x20100C02)
  (lle-write32 0 (+ #x20024000 (* #x801 4)) #x20200C02)
  (setf (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+) #x20020000
        (aref (arm-cp15 *arm11-0*) +cp15-ttbr1+) #x20024000
        (aref (arm-cp15 *arm11-0*) +cp15-ttbcr+) 1
        (aref (arm-cp15 *arm11-0*) +cp15-dacr+) #xFFFFFFFF
        (aref (arm-cp15 *arm11-0*) +cp15-control+) 1)

  ;; Both TTBR0 and TTBR1 enabled
  (check-eq 50 (lle-read32 0 #x00100000) #x11223344)
  (check-eq 51 (lle-read32 0 #x80100000) #x55667788)

  ;; PD0=1 (TTBCR bit 4): TTBR0 faults (DFSR=#x5 read / #x805 write), TTBR1 still works
  (setf (aref (arm-cp15 *arm11-0*) +cp15-ttbcr+) #x11)
  (check-eq 52 (lle-read32 0 #x00100000) 0)
  (check-eq 53 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x00000005)
  (check-eq 54 (aref (arm-cp15 *arm11-0*) +cp15-far+)  #x00100000)
  (lle-write32 0 #x00100004 #xDEADBEEF)
  (check-eq 55 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x00000805)
  (check-eq 56 (aref (arm-cp15 *arm11-0*) +cp15-far+)  #x00100004)
  (check-eq 57 (lle-read32 0 #x80100000) #x55667788)

  ;; PD1=1 (TTBCR bit 5): TTBR0 works (and #x00100004 untouched), TTBR1 faults
  (setf (aref (arm-cp15 *arm11-0*) +cp15-ttbcr+) #x21)
  (check-eq 58 (lle-read32 0 #x00100004) #xAAAAAAAA)
  (check-eq 59 (lle-read32 0 #x80100000) 0)
  (check-eq 60 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x00000005)
  (check-eq 61 (aref (arm-cp15 *arm11-0*) +cp15-far+)  #x80100000)
  nil)

(defun test-sha-irq-and-rsa-slotsize-wp ()
  (lle-reset)
  ;; Enable GIC SPI #x44 (68 -> reg 2 bit 4 = #x10)
  (lle-write32 0 #x17E01000 1)
  (lle-write32 0 #x17E00100 1)
  (lle-write32 0 #x17E00104 #xFF)
  (lle-write32 0 #x17E01108 #x00000010)

  ;; ARM11 SHA0 (#x10101000): init with IRQ_EN (bit 2) -> SPI #x44 clear; finalize -> SPI #x44 asserted
  (lle-write32 0 #x10101000 #x0000000D)
  (check-eq 70 (logand (lle-read32 0 #x17E01208) #x10) 0)
  (lle-write32 0 #x10101000 #x0000000E)
  (check-eq 71 (logand (lle-read32 0 #x17E01208) #x10) #x10)
  ;; Clearing IRQ_EN deasserts SPI #x44
  (lle-write8 0 #x10101000 #x08)
  (check-eq 72 (logand (lle-read32 0 #x17E01208) #x10) 0)
  ;; Re-finalize with IRQ_EN -> asserts; re-init clears SPI #x44
  (lle-write32 0 #x10101000 #x0000000E)
  (check-eq 73 (logand (lle-read32 0 #x17E01208) #x10) #x10)
  (lle-write32 0 #x10101000 #x0000000D)
  (check-eq 74 (logand (lle-read32 0 #x17E01208) #x10) 0)

  ;; ARM9 RSA (#x1000B000): RSA_SLOTSIZE is RO hardware-latched by RSA_EXPFIFO and
  ;; write-protected when RSA_SLOTCNT bit 1 (WRITE_PROTECT) is set.
  (lle-write32 1 #x1000B000 #x00000000) ; select slot 0
  (lle-write32 1 #x1000B200 #x00010001)
  (lle-write32 1 #x1000B200 #x00010003)
  (check-eq 75 (lle-read32 1 #x1000B104) #x00000002)
  (lle-write32 1 #x1000B100 #x00000003) ; WRITE_PROTECT slot 0 (keep KEY_SET bit 0)
  (lle-write32 1 #x1000B200 #x00010005) ; must be ignored while protected
  (check-eq 76 (lle-read32 1 #x1000B104) #x00000002)
  ;; Slot 1 remains writable via EXPFIFO
  (lle-write32 1 #x1000B000 #x00000010) ; select slot 1
  (lle-write32 1 #x1000B200 #x00000011)
  (check-eq 77 (lle-read32 1 #x1000B114) #x00000001)
  nil)

(defun test-scu-filter-and-access-regs ()
  (lle-reset)
  ;; SCU_CONFIG reports 4 CPUs (#x00000003) on New3DS default (CFG11_SOCINFO bit 2 set)
  (check-eq 80 (lle-read32 0 #x17E00004) #x00000003)
  (check-eq 81 (lle-read32 0 #x17E00040) 0)
  (check-eq 82 (lle-read32 0 #x17E00044) 0)
  (check-eq 83 (lle-read32 0 #x17E00050) 0)
  (check-eq 84 (lle-read32 0 #x17E00054) 0)

  ;; SCU_FILT_START / SCU_FILT_END: 1 MiB granularity (bits 31:20) + subword lanes
  (lle-write32 0 #x17E00040 #x20345678)
  (check-eq 85 (lle-read32 0 #x17E00040) #x20300000)
  (lle-write8  0 #x17E00043 #x18)
  (check-eq 86 (lle-read32 0 #x17E00040) #x18300000)

  (lle-write32 0 #x17E00044 #x30FFFFFF)
  (check-eq 87 (lle-read32 0 #x17E00044) #x30F00000)
  (check-eq 88 (lle-read16 0 #x17E00046) #x30F0)

  ;; SCU_SAC (bits 3:0) & SCU_SNSAC (bits 11:0) + subword lanes
  (lle-write32 0 #x17E00050 #xFFFFFFFF)
  (check-eq 89 (lle-read32 0 #x17E00050) #x0000000F)
  (lle-write8  0 #x17E00050 #x05)
  (check-eq 90 (lle-read32 0 #x17E00050) #x00000005)

  (lle-write32 0 #x17E00054 #xFFFFFFFF)
  (check-eq 91 (lle-read32 0 #x17E00054) #x00000FFF)
  (lle-write8  0 #x17E00055 #x0A)
  (check-eq 92 (lle-read32 0 #x17E00054) #x00000AFF)

  ;; Reset clears all four
  (lle-reset)
  (check-eq 93 (lle-read32 0 #x17E00040) 0)
  (check-eq 94 (lle-read32 0 #x17E00044) 0)
  (check-eq 95 (lle-read32 0 #x17E00050) 0)
  (check-eq 96 (lle-read32 0 #x17E00054) 0)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-ir-transceiver)
  (test-csnd-adpcm-and-psg-noise)
  (test-vmsa-ttbcr-pd0-pd1)
  (test-sha-irq-and-rsa-slotsize-wp)
  (test-scu-filter-and-access-regs)
  (say 0 "ctr_lle_ir_adpcm_ttbcr_crypto_scu: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_ir_adpcm_ttbcr_crypto_scu failed"))
