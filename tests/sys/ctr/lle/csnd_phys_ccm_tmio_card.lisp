;;;; csnd_phys_ccm_tmio_card.lisp - Unit tests for 3DS LLE Batch 28:
;;;;   - CSND PCM16/IMA-ADPCM/Capture physical bus-master access bypassing ARM11 VMSA MMU + FCSE
;;;;   - AES-CCM AES_BLKCNT low-16 (MAC_BLKCNT) countdown during AAD phase
;;;;   - TMIO SD_PORTSEL (+0x02) live CARD_DETECT IRQ update on port switch
;;;;   - CTRCARD START with IRQ_EN=0 and card-load-rom clearing stale GIC SPI #x4E / DRQ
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

(defun test-csnd-phys-bypass-mmu-fcse ()
  (lle-reset)
  (setq *bus-master* 0)
  (let ((pcm-sad #x20010000)
        (ima-sad #x20010080)
        (cap-dad #x20010100)
        (l1      #x20020000))
    (declare (type u32 pcm-sad ima-sad cap-dad l1))
    ;; Seed 4 PCM16 samples (#x1000, #x2000, #x3000, #x4000) in physical FCRAM
    (mem-write 16 (+ pcm-sad 0) #x1000 :le)
    (mem-write 16 (+ pcm-sad 2) #x2000 :le)
    (mem-write 16 (+ pcm-sad 4) #x3000 :le)
    (mem-write 16 (+ pcm-sad 6) #x4000 :le)
    ;; Seed IMA-ADPCM stream: header pred=#x0500, idx=0, nibbles=0x00, 0x00 -> 4 samples of #x0500
    (mem-write 16 (+ ima-sad 0) #x0500 :le)
    (mem-write 8  (+ ima-sad 2) 0)
    (mem-write 8  (+ ima-sad 3) 0)
    (mem-write 8  (+ ima-sad 4) 0)
    (mem-write 8  (+ ima-sad 5) 0)
    (lle-zero-range cap-dad 16)
    ;; Map ONLY #x10200000 (CSND/DSP MMIO) in ARM11 L1 table; leave FCRAM #x20010000 unmapped
    (lle-zero-range l1 #x4000)
    (mem-write 32 (+ l1 (ash #x102 2)) (logior #x10200000 #x00000C02) :le)
    (setf (arm-cpsr *arm11-0*) #xD3
          (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+) l1
          (aref (arm-cp15 *arm11-0*) +cp15-ttbcr+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-dacr+) 3
          (aref (arm-cp15 *arm11-0*) +cp15-fcse+) #x04000000
          (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-far+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-control+) 1)
    ;; Confirm ARM11 CPU access to FCRAM faults under MMU
    (check-eq 1 (lle-read16 0 pcm-sad) 0)
    (check-eq 2 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x00000005)
    (setf (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-far+) 0)
    ;; Configure CSND ch 0 (PCM16) + ch 1 (IMA-ADPCM) at unity gain
    (lle-write32 0 #x10203404 #x80008000)
    (lle-write32 0 #x10203408 pcm-sad)
    (lle-write32 0 #x1020340C 8)
    (lle-write32 0 #x10203400 #x80001000)
    (lle-write32 0 #x10203414 #x80008000)
    (lle-write32 0 #x10203418 ima-sad)
    (lle-write32 0 #x1020341C 6)
    (lle-write32 0 #x10203410 #x80002000)
    ;; Trigger CSND Capture 0 (PCM16, 4 samples = 8 bytes -> cap-dad)
    (lle-write32 0 #x10203804 cap-dad)
    (lle-write32 0 #x10203808 8)
    (lle-write32 0 #x10203800 #x80000000)
    ;; CSND DMA must not fault ARM11 MMU (DFSR/FAR remain 0)
    (check-eq 3 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) 0)
    (check-eq 4 (aref (arm-cp15 *arm11-0*) +cp15-far+) 0)
    ;; Disable MMU + FCSE and verify mixed PCM16 + IMA-ADPCM captured samples
    (setf (aref (arm-cp15 *arm11-0*) +cp15-control+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-fcse+) 0)
    (check-eq 5 (lle-read16 0 (+ cap-dad 0)) #x1500)
    (check-eq 6 (lle-read16 0 (+ cap-dad 2)) #x2500)
    (check-eq 7 (lle-read16 0 (+ cap-dad 4)) #x3500)
    (check-eq 8 (lle-read16 0 (+ cap-dad 6)) #x4500))
  nil)

(defun test-aes-ccm-mac-blkcnt-countdown ()
  (lle-reset)
  (setq *bus-master* 2)
  ;; Load all-zero key into slot 0 via AES_KEYFIFO
  (lle-write8 1 #x10009010 0)
  (lle-write8 1 #x10009011 #x80)
  (dotimes (i 4)
    (declare (ignorable i))
    (lle-write32 1 #x10009100 0))
  ;; 2 AAD blocks (low 16) + 1 payload block (high 16)
  (lle-write32 1 #x10009004 #x00010002)
  (check-eq 10 (lle-read32 1 #x10009004) #x00010002)
  ;; Start AES-CCM encrypt (mode 1, in_be=1, out_be=1)
  (lle-write32 1 #x10009000 #x88C00000)
  ;; Feed AAD block 1 -> MAC_BLKCNT decrements 2 -> 1
  (dotimes (i 4)
    (declare (ignorable i))
    (lle-write32 1 #x10009008 0))
  (check-eq 11 (lle-read32 1 #x10009004) #x00010001)
  ;; Feed AAD block 2 -> MAC_BLKCNT decrements 1 -> 0
  (dotimes (i 4)
    (declare (ignorable i))
    (lle-write32 1 #x10009008 0))
  (check-eq 12 (lle-read32 1 #x10009004) #x00010000)
  ;; Feed payload block 1 -> BLKCNT decrements 1 -> 0
  (dotimes (i 4)
    (declare (ignorable i))
    (lle-write32 1 #x10009008 0))
  (check-eq 13 (lle-read32 1 #x10009004) #x00000000)
  nil)

(defun test-tmio-portsel-card-detect-irq ()
  (lle-reset)
  (setq *bus-master* 2)
  ;; SD card absent on Port 0; unmask ONLY STAT0 bit 5 (CARD_DETECT)
  (tmio-sd-set-absent-quiet)
  (lle-write16 1 #x10006020 #xFFDF)
  (lle-write16 1 #x10006022 #xFFFF)
  (lle-write16 1 #x10006002 0)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (check-eq 20 (logand (lle-read16 1 #x1000601C) #x0020) 0)
  (check-eq 21 (logand (lle-read32 1 #x10001004) #x00010000) 0)
  ;; Switch SD_PORTSEL to Port 1 (eMMC NAND, always present): STAT0 bit 5 + IRQ9 #16 assert immediately
  (lle-write16 1 #x10006002 1)
  (check-eq 22 (logand (lle-read16 1 #x1000601C) #x0020) #x0020)
  (check-eq 23 (logand (lle-read32 1 #x10001004) #x00010000) #x00010000)
  nil)

(defun test-ctrcard-start-irqen0-clears-spi4e ()
  (lle-reset)
  (setq *bus-master* 0)
  (card-load-rom #x20040000 512 1)
  ;; Start CTRCARD chip-ID (#x82) with IRQ_EN=1 -> GIC SPI #x4E (word 2 bit 14) pending
  (lle-write32 0 #x10164020 #x82000000)
  (lle-write32 0 #x10164000 #xC0000000)
  (check-eq 30 (logand (lle-read32 0 #x17E01208) #x00004000) #x00004000)
  ;; Start a new CTRCARD chip-ID command with IRQ_EN=0 -> SPI #x4E deasserts immediately
  (lle-write32 0 #x10164000 #x80000000)
  (check-eq 31 (logand (lle-read32 0 #x17E01208) #x00004000) 0)
  ;; Re-assert SPI #x4E with IRQ_EN=1, then replace card via card-load-rom -> SPI #x4E and DRQ clear
  (lle-write32 0 #x10164000 #xC0000000)
  (check-eq 32 (logand (lle-read32 0 #x17E01208) #x00004000) #x00004000)
  (card-load-rom #x20040000 512 1)
  (check-eq 33 (logand (lle-read32 0 #x17E01208) #x00004000) 0)
  (check-eq 34 (logand (lle-read32 0 #x10164000) #x08000000) 0)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-csnd-phys-bypass-mmu-fcse)
  (test-aes-ccm-mac-blkcnt-countdown)
  (test-tmio-portsel-card-detect-irq)
  (test-ctrcard-start-irqen0-clears-spi4e)
  (if (= *fail* 0)
      (say 0 "ctr_lle_csnd_phys_ccm_tmio_card: PASS")
      (say 0 "ctr_lle_csnd_phys_ccm_tmio_card: FAIL (" (udec *fail*) ")"))
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_csnd_phys_ccm_tmio_card failed"))
