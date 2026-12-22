;;;; cam_ndma_i2c_l2c.lisp - Unit tests for 3DS LLE Batch 33:
;;;;   - CAM_DAT (#x10205004) split sub-word reads deferring FIFO pop & SPI #x4E clear until byte 3
;;;;   - NDMA_GCNT (#x10002000) upper-byte writes preserving default global enable state
;;;;   - I2C MMIO 32-bit R/W at +0x02 spanning I2C_CNTEX and I2C_SCL (+0x04)
;;;;   - New3DS L2C-310 EV_COUNTER0/1_CFG mode 3 (b11 = Disabled) suppressing ECNTR IRQ / SPI #x76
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

(defun test-cam-dat-subword-pop ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; Enable GIC distributor, CPU0 interface, and SPI #x4E (78 = reg2 bit 14)
  (lle-write32 0 #x17E01000 1)
  (lle-write32 0 #x17E00100 1)
  (lle-write32 0 #x17E00104 #xF0)
  (lle-write32 0 #x17E01108 #x00004000)
  ;; Enable CAM + IRQ enable (bits 15 & 8)
  (lle-write16 0 #x10205002 #x8100)
  (cam-push-word #x11223344)
  (cam-push-word #xAABBCCDD)
  ;; Split 8-bit reads of CAM_DAT (+0x04..+0x06) must NOT pop the first FIFO word
  (check-eq 1 (lle-read8 0 #x10205004) #x44)
  (check-eq 2 (lle-read8 0 #x10205005) #x33)
  (check-eq 3 (lle-read8 0 #x10205006) #x22)
  (check-eq 4 *cam-fifo-n* 2)
  (check-eq 5 (logand (lle-read32 0 #x17E01208) #x00004000) #x00004000)
  ;; Reading byte 3 (+0x07) completes the word and pops it
  (check-eq 6 (lle-read8 0 #x10205007) #x11)
  (check-eq 7 *cam-fifo-n* 1)
  (check-eq 8 (logand (lle-read32 0 #x17E01208) #x00004000) #x00004000)
  ;; Split 16-bit reads of the second word (+0x04 then +0x06) pop on the upper halfword
  (check-eq 9 (lle-read16 0 #x10205004) #xCCDD)
  (check-eq 10 *cam-fifo-n* 1)
  (check-eq 11 (lle-read16 0 #x10205006) #xAABB)
  (check-eq 12 *cam-fifo-n* 0)
  (check-eq 13 (logand (lle-read32 0 #x17E01208) #x00004000) 0)
  (check-eq 14 (lle-read32 0 #x10205004) #xAABBCCDD)
  nil)

(defun test-ndma-gcnt-upper-byte-preserve ()
  (lle-reset)
  (setq *bus-master* 2)
  ;; Write upper byte of NDMA_GCNT (#x10002003 = #x80 round-robin) without touching bit 0
  (lle-write8 1 #x10002003 #x80)
  (check-eq 20 (lle-read32 1 #x10002000) #x80000000)
  (check-eq 21 (ndma-enabled-p) 1)
  ;; Immediate NDMA ch0 transfer must still execute while bit 0 was never explicitly cleared
  (lle-write32 1 #x20001000 #xCAFEBABE)
  (lle-write32 1 #x20001004 #x12345678)
  (lle-write32 1 #x20002000 0)
  (lle-write32 1 #x20002004 0)
  (lle-write32 1 #x10002004 #x20001000) ; SAD
  (lle-write32 1 #x10002008 #x20002000) ; DAD
  (lle-write32 1 #x1000200C 2)          ; TCNT = 2 words
  (lle-write32 1 #x1000201C #x90000000) ; START | IMMEDIATE
  (check-eq 22 (lle-read32 1 #x20002000) #xCAFEBABE)
  (check-eq 23 (lle-read32 1 #x20002004) #x12345678)
  ;; Explicitly clearing bit 0 via byte-0 write disables NDMA
  (lle-write8 1 #x10002000 0)
  (check-eq 24 (ndma-enabled-p) 0)
  (check-eq 25 (lle-read32 1 #x10002000) #x80000000)
  nil)

(defun test-i2c-cntex-scl-32bit ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; Direct 32-bit I2C MMIO write at +0x02 on I2C1 (bus 1, #x10144000) writes both I2C_CNTEX (+0x02) and I2C_SCL (+0x04)
  (i2c-mmio-write 1 #x2 #x05A50123 4)
  (check-eq 30 (lle-read16 0 #x10144002) #x0123)
  (check-eq 31 (lle-read16 0 #x10144004) #x05A5)
  (check-eq 32 (i2c-mmio-read 1 #x2 4) #x05A50123)
  ;; Aligned 32-bit bus write at +0x00 updates DATA, CNTEX, and CNT cleanly without clobbering SCL
  (lle-write32 0 #x10144000 #x00020094)
  (check-eq 33 (lle-read16 0 #x10144002) #x0002)
  (check-eq 34 (lle-read8  0 #x10144000) #x94)
  (check-eq 35 (lle-read16 0 #x10144004) #x05A5)
  nil)

(defun test-l2c-ev-cfg-mode3-disabled ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; Enable GIC distributor, CPU0 interface, and L2C SPI #x76 (118 = reg3 bit 22 = #x00400000)
  (lle-write32 0 #x17E01000 1)
  (lle-write32 0 #x17E00100 1)
  (lle-write32 0 #x17E00104 #xF0)
  (lle-write32 0 #x17E0110C #x00400000)
  ;; Unmask L2C ECNTR IRQ (bit 0) and enable event counters
  (lle-write32 0 #x17E10214 1)
  (lle-write32 0 #x17E10200 1)
  ;; Mode 3 (b11 = Disabled per L2C-310 TRM) on counter 0 & counter 1 must NOT raise ECNTR IRQ
  (lle-write32 0 #x17E10208 #x00000007) ; event=1, int_mode=3 (disabled)
  (lle-write32 0 #x17E10204 #x0000000B) ; event=2, int_mode=3 (disabled)
  (lle-write32 0 #x17E10210 #xFFFFFFFF)
  (lle-write32 0 #x17E1020C #xFFFFFFFF)
  (check-eq 40 (lle-read32 0 #x17E1021C) 0)
  (check-eq 41 (lle-read32 0 #x17E10218) 0)
  (check-eq 42 (logand (lle-read32 0 #x17E0120C) #x00400000) 0)
  ;; Mode 2 (b10 = Overflow enabled) on counter 1 MUST raise ECNTR IRQ & SPI #x76
  (lle-write32 0 #x17E10204 #x0000000A) ; event=2, int_mode=2 (overflow)
  (lle-write32 0 #x17E1020C #xFFFFFFFF)
  (check-eq 43 (lle-read32 0 #x17E1021C) 1)
  (check-eq 44 (lle-read32 0 #x17E10218) 1)
  (check-eq 45 (logand (lle-read32 0 #x17E0120C) #x00400000) #x00400000)
  ;; W1C clears ECNTR IRQ & SPI #x76
  (lle-write32 0 #x17E10220 1)
  (check-eq 46 (lle-read32 0 #x17E1021C) 0)
  (check-eq 47 (logand (lle-read32 0 #x17E0120C) #x00400000) 0)
  nil)

(defun main ()
  (test-cam-dat-subword-pop)
  (test-ndma-gcnt-upper-byte-preserve)
  (test-i2c-cntex-scl-32bit)
  (test-l2c-ev-cfg-mode3-disabled)
  (if (= *fail* 0)
      (say 0 "ctr_lle_cam_ndma_i2c_l2c: PASS")
      (say 0 "ctr_lle_cam_ndma_i2c_l2c: FAIL (" (udec *fail*) ")"))
  *fail*)

(unless (= (main) 0)
  (error "ctr_lle_cam_ndma_i2c_l2c failed"))
