;;;; rsa_sha_l2c_ndma_nspi_masks.lisp - Unit tests for 3DS LLE Batch 44:
;;;;   - RSA_CNT (#x1000B000) writable mask #x00000332 & RSA_SLOTCNT (#x1000B100+0x10*n) mask #x80000002 + W0C bit 0
;;;;   - SHA_CNT (#x1000A000 / #x10101000) writable persistent mask #x0000053C
;;;;   - New3DS L2C-310 TAG_RAM_CONTROL (#x17E10108) & DATA_RAM_CONTROL (#x17E1010C) writable mask #x00000777
;;;;   - ARM9 NDMA_CHn_CNT (#x1000201C+0x1C*ch) mask #xFF0FFC00 & NSPI_INT_MASK (+0x18) mask #x0000000F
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

(defun test-rsa-cnt-and-slotcnt-masks ()
  (lle-reset)
  ;; RSA_CNT (#x1000B000): reserved bits masked out, only #x00000332 persists
  (lle-write32 1 #x1000B000 #xFFFFFFFE)
  (check-eq 1 (lle-read32 1 #x1000B000) #x00000332)
  ;; Sub-word byte writes obey mask
  (lle-write32 1 #x1000B000 0)
  (lle-write8 1 #x1000B000 #xFE)
  (lle-write8 1 #x1000B001 #xFF)
  (lle-write16 1 #x1000B002 #xFFFF)
  (check-eq 2 (lle-read32 1 #x1000B000) #x00000332)
  ;; Select slot 0 + IRQ_EN + ENDIAN (#x00000102)
  (lle-write32 1 #x1000B000 #x00000102)
  (check-eq 3 (lle-read32 1 #x1000B000) #x00000102)
  ;; RSA_SLOTCNT (#x1000B100): reserved bits [30:2] RAZ and bit 0 KEY_SET cannot be forged
  (lle-write32 1 #x1000B100 #x7FFFFFFD)
  (check-eq 4 (lle-read32 1 #x1000B100) 0)
  ;; Writing exponent word via RSA_EXPFIFO latches KEY_SET (bit 0)
  (lle-write32 1 #x1000B200 #x00010001)
  (check-eq 5 (lle-read32 1 #x1000B100) 1)
  ;; Writing #xFFFFFFFF preserves KEY_SET, sets WRITE_PROTECT (1) & KEY_PROTECT (31), drops [30:2]
  (lle-write32 1 #x1000B100 #xFFFFFFFF)
  (check-eq 6 (lle-read32 1 #x1000B100) #x80000003)
  ;; Sticky WRITE_PROTECT blocks subsequent clear
  (lle-write32 1 #x1000B100 0)
  (check-eq 7 (lle-read32 1 #x1000B100) #x80000003)
  ;; Slot 1 (#x1000B110): KEY_PROTECT (bit 31) writable without WRITE_PROTECT; reserved bits stay 0
  (lle-write32 1 #x1000B110 #x7FFFFFFC)
  (check-eq 8 (lle-read32 1 #x1000B110) 0)
  (lle-write32 1 #x1000B110 #x80000000)
  (check-eq 9 (lle-read32 1 #x1000B110) #x80000000)
  (lle-write32 1 #x1000B110 0)
  (check-eq 10 (lle-read32 1 #x1000B110) 0)
  nil)

(defun test-sha-cnt-masks ()
  (lle-reset)
  ;; ARM9 SHA1 (#x1000A000): reserved bits masked out, only #x0000053C persists
  (lle-write32 1 #x1000A000 #xFFFFFFFC)
  (check-eq 20 (lle-read32 1 #x1000A000) #x0000053C)
  ;; Sub-word writes obey mask
  (lle-write32 1 #x1000A000 0)
  (lle-write8 1 #x1000A000 #xFC)
  (lle-write8 1 #x1000A001 #xFF)
  (lle-write16 1 #x1000A002 #xFFFF)
  (check-eq 21 (lle-read32 1 #x1000A000) #x0000053C)
  ;; ARM11 SHA0 (#x10101000): INIT + FINAL self-clear while persistent bits mask to #x0000053C
  (lle-write32 0 #x10101000 #xFFFFFFFF)
  (check-eq 22 (lle-read32 0 #x10101000) #x0000053C)
  ;; Clearing IRQ_EN deasserts SPI #x44 and retains remaining valid control bits
  (lle-write32 0 #x10101000 #x00000408)
  (check-eq 23 (lle-read32 0 #x10101000) #x00000408)
  nil)

(defun test-l2c-ram-latency-masks ()
  (lle-reset)
  ;; New3DS L2C-310 TAG_RAM_CONTROL (#x17E10108) & DATA_RAM_CONTROL (#x17E1010C): only #x00000777 writable
  (lle-write32 0 #x17E10108 #xFFFFFFFF)
  (lle-write32 0 #x17E1010C #xFFFFFFFF)
  (check-eq 30 (lle-read32 0 #x17E10108) #x00000777)
  (check-eq 31 (lle-read32 0 #x17E1010C) #x00000777)
  ;; Sub-word byte/halfword writes obey #x777 mask
  (lle-write32 0 #x17E10108 0)
  (lle-write8 0 #x17E10108 #xFF)
  (check-eq 32 (lle-read32 0 #x17E10108) #x00000077)
  (lle-write8 0 #x17E10109 #xFF)
  (check-eq 33 (lle-read32 0 #x17E10108) #x00000777)
  (lle-write16 0 #x17E1010A #xFFFF)
  (check-eq 34 (lle-read32 0 #x17E10108) #x00000777)
  ;; Valid latency encodings round-trip cleanly
  (lle-write32 0 #x17E10108 #x00000121)
  (lle-write32 0 #x17E1010C #x00000352)
  (check-eq 35 (lle-read32 0 #x17E10108) #x00000121)
  (check-eq 36 (lle-read32 0 #x17E1010C) #x00000352)
  nil)

(defun test-ndma-cnt-and-nspi-int-mask ()
  (lle-reset)
  ;; NDMA_CH0_CNT (#x1000201C) & NDMA_CH1_CNT (#x10002038): reserved [23:20] and [9:0] masked out
  (lle-write32 1 #x1000201C #x7FFFFFFF)
  (lle-write32 1 #x10002038 #x7FFFFFFF)
  (check-eq 40 (lle-read32 1 #x1000201C) #x7F0FFC00)
  (check-eq 41 (lle-read32 1 #x10002038) #x7F0FFC00)
  ;; Sub-word byte writes to NDMA_CH0_CNT preserve mask
  (lle-write32 1 #x1000201C 0)
  (lle-write8 1 #x1000201C #xFF)
  (check-eq 42 (lle-read32 1 #x1000201C) #x00000000)
  (lle-write8 1 #x1000201D #xFF)
  (check-eq 43 (lle-read32 1 #x1000201C) #x0000FC00)
  (lle-write8 1 #x1000201E #xFF)
  (check-eq 44 (lle-read32 1 #x1000201C) #x000FFC00)
  (lle-write8 1 #x1000201F #x7F)
  (check-eq 45 (lle-read32 1 #x1000201C) #x7F0FFC00)
  ;; NSPI_INT_MASK (+0x18 on NSPI0 #x10160018, NSPI1 #x10142818, NSPI2 #x10143018): only bits [3:0] writable
  (lle-write32 0 #x10160018 #xFFFFFFFF)
  (lle-write32 0 #x10142818 #xFFFFFFFF)
  (lle-write32 0 #x10143018 #xFFFFFFFF)
  (check-eq 46 (lle-read32 0 #x10160018) #x0000000F)
  (check-eq 47 (lle-read32 0 #x10142818) #x0000000F)
  (check-eq 48 (lle-read32 0 #x10143018) #x0000000F)
  (lle-write8 0 #x10160018 #xFA)
  (lle-write8 0 #x10160019 #xFF)
  (lle-write16 0 #x1016001A #xFFFF)
  (check-eq 49 (lle-read32 0 #x10160018) #x0000000A)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-rsa-cnt-and-slotcnt-masks)
  (test-sha-cnt-masks)
  (test-l2c-ram-latency-masks)
  (test-ndma-cnt-and-nspi-int-mask)
  (when (= *fail* 0)
    (say 0 "ctr_lle_rsa_sha_l2c_ndma_nspi_masks: PASS"))
  *fail*)

(unless (= (main) 0)
  (error "ctr_lle_rsa_sha_l2c_ndma_nspi_masks failed"))
