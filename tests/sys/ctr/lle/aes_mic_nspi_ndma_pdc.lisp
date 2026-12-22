;;;; aes_mic_nspi_ndma_pdc.lisp - Batch 9 LLE tests: AES sub-word lanes & packed AES_BLKCNT /
;;;;                              AES_KEYSEL+KEYCNT, MIC sub-word lanes, NSPI sub-word lanes &
;;;;                              width-aware FIFO TX, NDMA sub-word lanes, and PDC/LCD sub-word lanes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun test-aes-subword-and-blkcnt ()
  ;; Group 1: AES_CNT, AES_BLKCNT, AES_KEYSEL/KEYCNT, AES_CTR, and AES_MAC sub-word lanes.
  (lle-reset)
  ;; AES_CNT (#x10009000..#x10009003): 16-bit upper write + 8-bit lane writes preserve untouched lanes
  (lle-write16 1 #x10009002 #x68C0)
  (check-eq 1 (lle-read32 1 #x10009000) #x68C00000)
  (check-eq 2 (lle-read16 1 #x10009002) #x68C0)
  (check-eq 3 (lle-read8 1 #x10009003) #x68)
  (check-eq 4 (lle-read8 1 #x10009002) #xC0)
  (lle-write8 1 #x10009000 #x00)
  (lle-write8 1 #x10009001 #x30)
  (check-eq 5 (lle-read32 1 #x10009000) #x68C03000)
  (check-eq 6 (lle-read8 1 #x10009001) #x30)
  ;; AES_BLKCNT (#x10009004..#x10009007): symmetric 32-bit packing & sub-word RMW
  (lle-write16 1 #x10009004 #x1234)
  (lle-write16 1 #x10009006 #x5678)
  (check-eq 7 (lle-read32 1 #x10009004) #x56781234)
  (check-eq 8 (lle-read16 1 #x10009004) #x1234)
  (check-eq 9 (lle-read16 1 #x10009006) #x5678)
  (check-eq 10 (lle-read8 1 #x10009005) #x12)
  (check-eq 11 (lle-read8 1 #x10009007) #x56)
  (lle-write8 1 #x10009006 #xAB)
  (check-eq 12 (lle-read32 1 #x10009004) #x56AB1234)
  ;; AES_KEYSEL (#x10) / AES_KEYCNT (#x11): 16-bit combined write & bit 7 FIFO flush
  (lle-write32 1 #x10009100 #x11223344)
  (check-eq 13 *aes-kfifo-pos* 1)
  (lle-write16 1 #x10009010 #x9215)
  (check-eq 14 (lle-read16 1 #x10009010) #x9215)
  (check-eq 15 (lle-read8 1 #x10009010) #x15)
  (check-eq 16 (lle-read8 1 #x10009011) #x92)
  (check-eq 17 *aes-kfifo-pos* 0)
  ;; AES_CTR (#x20..#x2F) and AES_MAC (#x30..#x3F) sub-word RMW
  (lle-write8 1 #x10009020 #x11)
  (lle-write8 1 #x10009021 #x22)
  (lle-write16 1 #x10009022 #x3344)
  (check-eq 18 (lle-read32 1 #x10009020) #x33442211)
  (check-eq 19 (lle-read8 1 #x10009022) #x44)
  (lle-write16 1 #x10009030 #xBEEF)
  (lle-write16 1 #x10009032 #xCAFE)
  (check-eq 20 (lle-read32 1 #x10009030) #xCAFEBEEF)
  (check-eq 21 (lle-read8 1 #x10009033) #xCA)
  nil)

(defun test-mic-subword ()
  ;; Group 2: MIC_CNT (#x10162000..#x10162001) & MIC_DATA (#x10162004..#x10162007) sub-word lanes.
  (lle-reset)
  (lle-write8 0 #x10162000 #x5A)
  (lle-write8 0 #x10162001 #x83)
  ;; FIFO empty sets bit 14 (#x4000) -> #xC35A
  (check-eq 30 (lle-read16 0 #x10162000) #xC35A)
  (check-eq 31 (lle-read8 0 #x10162000) #x5A)
  (check-eq 32 (lle-read8 0 #x10162001) #xC3)
  (mic-push-sample #x12345678)
  (check-eq 33 (lle-read8 0 #x10162001) #x83)
  ;; Upper halfword read from mirror #x10145006 extracts #x1234
  (check-eq 34 (lle-read16 0 #x10145006) #x1234)
  (check-eq 35 (lle-read8 0 #x10162001) #xC3)
  ;; High-byte write with bit 3 (FIFO clear = bit 11) preserves low byte #x5A
  (mic-push-sample #xAABBCCDD)
  (lle-write8 0 #x10162001 #x8B)
  (check-eq 36 (lle-read16 0 #x10162000) #xC35A)
  nil)

(defun test-nspi-subword ()
  ;; Group 3: NSPI sub-word lanes, lane-isolated W1C INT_STAT, and width-aware FIFO TX.
  (lle-reset)
  ;; NSPI1 BLKLEN (#x10142008) byte writes
  (lle-write8 0 #x10142008 #x34)
  (lle-write8 0 #x10142009 #x12)
  (lle-write8 0 #x1014200A #x05)
  (check-eq 40 (lle-read32 0 #x10142008) #x00051234)
  (check-eq 41 (lle-read16 0 #x10142008) #x1234)
  ;; NSPI1 CNT byte writes: select dev 1 (NVRAM) in byte 0, start+write in byte 1
  (lle-write8 0 #x10142000 #x40)
  (lle-write8 0 #x10142001 #xA0)
  (check-eq 42 (lle-read16 0 #x10142000) #x2040)
  (check-eq 43 (lle-read8 0 #x1014201C) #x01)
  ;; Lane-isolated W1C on NSPI_INT_STAT (#x1014201C..#x1014201F)
  (lle-write8 0 #x1014201D #xFF)
  (check-eq 44 (lle-read8 0 #x1014201C) #x01)
  (lle-write8 0 #x1014201C #x01)
  (check-eq 45 (lle-read32 0 #x1014201C) 0)
  ;; 1-byte FIFO TX to NVRAM: RDID (#x9F) -> #x00124020, WREN (#x06) + RDSR (#x05) -> 2
  (lle-write8 0 #x1014200C #x9F)
  (check-eq 46 (lle-read32 0 #x1014200C) #x00124020)
  (lle-write8 0 #x10142004 #x01)
  (lle-write8 0 #x1014200C #x06)
  (lle-write8 0 #x10142004 #x01)
  (lle-write8 0 #x1014200C #x05)
  (check-eq 47 (lle-read8 0 #x1014200C) 2)
  nil)

(defun test-ndma-subword ()
  ;; Group 4: NDMA_GCNT & channel register sub-word lanes + byte-lane immediate trigger.
  (lle-reset)
  (lle-write8 1 #x10002002 #x05)
  (lle-write8 1 #x10002000 #x01)
  (check-eq 50 (lle-read32 1 #x10002000) #x00050001)
  (check-eq 51 (lle-read8 1 #x10002002) #x05)
  ;; Populate source words in ARM9 WRAM
  (lle-write32 1 #x08001000 #x11223344)
  (lle-write32 1 #x08001004 #x55667788)
  (lle-write32 1 #x08001100 0)
  (lle-write32 1 #x08001104 0)
  ;; Configure NDMA ch0 SAD/DAD/TCNT via 16-bit writes, trigger via byte 3 of CNT (#x1000201F)
  (lle-write16 1 #x10002004 #x1000)
  (lle-write16 1 #x10002006 #x0800)
  (lle-write16 1 #x10002008 #x1100)
  (lle-write16 1 #x1000200A #x0800)
  (lle-write16 1 #x1000200C 2)
  (lle-write16 1 #x1000201C 0)
  (lle-write8 1 #x1000201F #x90)
  (check-eq 52 (lle-read32 1 #x08001100) #x11223344)
  (check-eq 53 (lle-read32 1 #x08001104) #x55667788)
  (check-eq 54 (lle-read8 1 #x1000201F) #x10)
  nil)

(defun test-pdc-lcd-subword ()
  ;; Group 5: PDC0/LCD sub-word lanes (lane-isolated PDC_SEL vs PDC_IRQ_ACK & LCD_FILL bytes).
  (lle-reset)
  (pdc-raise-irq 0 3)
  ;; Byte write to PDC0_INT byte 1 (#x10400475) unmasks all, check 16-bit IRQ stat at #x1040047A
  (lle-write8 0 #x10400475 #x00)
  (check-eq 60 (lle-read16 0 #x1040047A) 3)
  ;; Byte write to PDC0_SEL (#x10400478) switches sel to 1 without clearing IRQ stat
  (lle-write8 0 #x10400478 #x01)
  (check-eq 61 (lle-read8 0 #x10400478) #x11)
  (check-eq 62 (lle-read16 0 #x1040047A) 3)
  ;; 16-bit W1C ack on #x1040047A clears HBlank (bit 0) without clobbering PDC0_SEL
  (lle-write16 0 #x1040047A #x0001)
  (check-eq 63 (lle-read8 0 #x10400478) #x11)
  (check-eq 64 (lle-read16 0 #x1040047A) 2)
  ;; Byte W1C ack on #x1040047A clears VBlank (bit 1), PDC0_SEL stays 1
  (lle-write8 0 #x1040047A #x02)
  (check-eq 65 (lle-read16 0 #x1040047A) 0)
  (check-eq 66 (lle-read8 0 #x10400478) #x11)
  ;; Byte write to PDC0_INT mask (#x10400475) sets bit 9
  (lle-write8 0 #x10400475 #x02)
  (check-eq 67 (lle-read32 0 #x10400474) #x00000200)
  ;; LCD_TOP_FILL (#x10202204) byte writes & LCD_BOT_BL_LVL (#x10202A40) sub-word RMW
  (lle-write8 0 #x10202204 #x11)
  (lle-write8 0 #x10202205 #x22)
  (lle-write8 0 #x10202206 #x33)
  (lle-write8 0 #x10202207 #x01)
  (check-eq 68 (lle-read32 0 #x10202204) #x01332211)
  (check-eq 69 (lle-read16 0 #x10202206) #x0133)
  (lle-write16 0 #x10202A40 #x0055)
  (lle-write8 0 #x10202A41 #x01)
  (check-eq 70 (lle-read32 0 #x10202A40) #x00000155)
  (check-eq 71 (if (= *lle-unmapped* 0) 1 0) 1)
  nil)

(defun run-batch9-tests ()
  (setq *fail* 0)
  (test-aes-subword-and-blkcnt)
  (test-mic-subword)
  (test-nspi-subword)
  (test-ndma-subword)
  (test-pdc-lcd-subword)
  (say 0 "ctr_lle_aes_mic_nspi_ndma_pdc: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-batch9-tests) 0)
  (error "ctr_lle_aes_mic_nspi_ndma_pdc failed"))
