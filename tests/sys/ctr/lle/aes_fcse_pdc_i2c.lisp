;;;; aes_fcse_pdc_i2c.lisp - Unit tests for 3DS LLE Batch 26:
;;;;   - ARM9 AES_CNT START / FLUSH_WRFIFO clearing stale CCM tag-ready & need-mac state
;;;;   - ARM11 FCSE PID (CP15 c13,c0,0) VA->MVA translation when MMU is disabled (SCTLR.M=0)
;;;;   - PDC_LUT_DATA (#x10400484) sub-word read auto-increment only on byte 3
;;;;   - I2C data-write NACK when bus is inactive after a NACKed START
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

(defun test-aes-ccm-stale-state-clear ()
  (lle-reset)
  ;; Load deterministic key into slot #x12 and select it.
  (lle-write8 1 #x10009011 #x12)
  (lle-write32 1 #x10009100 #x01020304)
  (lle-write32 1 #x10009100 #x05060708)
  (lle-write32 1 #x10009100 #x090A0B0C)
  (lle-write32 1 #x10009100 #x0D0E0F10)
  (lle-write8 1 #x10009010 #x12)
  ;; 12-byte nonce
  (lle-write32 1 #x10009020 #x11223344)
  (lle-write32 1 #x10009024 #x55667788)
  (lle-write32 1 #x10009028 #x99AABBCC)
  (lle-write32 1 #x1000902C 0)
  ;; 1. Run 4-block CCM encrypt without draining RDFIFO so RDFIFO fills to 16 words
  ;;    and *aes-ccm-tag-ready* becomes 1 (deferred tag push).
  (lle-write32 1 #x10009004 (ash 4 16)) ; 4 payload blocks, 0 AAD blocks
  (lle-write32 1 #x10009000 #x88070C00) ; START | MODE=1 (CCM enc) | MAC_SIZE=7 | FLUSH_R | FLUSH_W
  (dotimes (blk 4)
    (declare (ignorable blk))
    (dotimes (w 4)
      (lle-write32 1 #x10009008 (logior #x10000000 w))))
  (check-eq 1 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 16)
  (check-eq 2 *aes-ccm-tag-ready* 1)
  ;; Start a new non-CCM op (ECB encrypt) WITHOUT flushing RDFIFO:
  ;; *aes-ccm-tag-ready* must clear so draining 4 words drops RDFIFO to 12 (not back to 16).
  (lle-write32 1 #x10009004 (ash 1 16))
  (lle-write32 1 #x10009000 #xB8000000) ; START | MODE=7 (ECB enc)
  (check-eq 3 *aes-ccm-tag-ready* 0)
  (dotimes (w 4)
    (declare (ignorable w))
    (lle-read32 1 #x1000900C))
  (check-eq 4 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 12)
  ;; 2. CCM decrypt with MAC_INPUT_SRC=1 (bit 20) finishing 1 payload block sets *aes-ccm-need-mac*=1.
  ;;    FLUSH_WRFIFO (bit 11) must clear *aes-ccm-need-mac* back to 0.
  (lle-write32 1 #x10009004 (ash 1 16))
  (lle-write32 1 #x10009000 #x80170C00) ; START | MODE=0 (CCM dec) | MAC_SRC=WRFIFO | MAC_SIZE=7 | FLUSH
  (dotimes (w 4)
    (lle-write32 1 #x10009008 (+ #x20000000 w)))
  (check-eq 5 *aes-ccm-need-mac* 1)
  (lle-write32 1 #x10009000 #x00170800) ; FLUSH_WRFIFO
  (check-eq 6 *aes-ccm-need-mac* 0)
  ;; Re-arm *aes-ccm-need-mac*=1 and verify START on ECB also clears it.
  (lle-write32 1 #x10009004 (ash 1 16))
  (lle-write32 1 #x10009000 #x80170C00)
  (dotimes (w 4)
    (lle-write32 1 #x10009008 (+ #x30000000 w)))
  (check-eq 7 *aes-ccm-need-mac* 1)
  (lle-write32 1 #x10009000 #xB8000000) ; START | MODE=7 (ECB enc)
  (check-eq 8 *aes-ccm-need-mac* 0)
  nil)

(defun test-arm11-fcse-mmu-disabled ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; MMU disabled (SCTLR.M = 0)
  (setf (aref (arm-cp15 *arm11-0*) +cp15-control+) 0
        (aref (arm-cp15 *arm11-0*) +cp15-fcse+) 0)
  (lle-write32 0 #x20000100 #xCAFE1234)
  (lle-write32 0 #x20000104 0)
  ;; Set FCSE PID = 16 (#x20000000): VA < 32 MiB translates VA -> MVA/PA = #x20000000 | VA
  (setf (aref (arm-cp15 *arm11-0*) +cp15-fcse+) #x20000000)
  (check-eq 10 (lle-read32 0 #x00000100) #xCAFE1234)
  (lle-write32 0 #x00000104 #x55AA7788)
  ;; VA >= 32 MiB is unaffected by FCSE
  (check-eq 11 (lle-read32 0 #x20000104) #x55AA7788)
  ;; Clear FCSE and confirm write landed at PA #x20000104
  (setf (aref (arm-cp15 *arm11-0*) +cp15-fcse+) 0)
  (check-eq 12 (lle-read32 0 #x20000104) #x55AA7788)
  nil)

(defun test-pdc-lut-subword-read ()
  (lle-reset)
  ;; Write two 24-bit RGB LUT entries to PDC0 (#x10400480 idx, #x10400484 data)
  (lle-write32 0 #x10400480 0)
  (lle-write32 0 #x10400484 #x00112233)
  (lle-write32 0 #x10400484 #x00445566)
  (check-eq 20 (lle-read32 0 #x10400480) 2)
  ;; Reset LUT index to 0 and read entry 0 byte-by-byte: index must stay 0 until byte 3
  (lle-write32 0 #x10400480 0)
  (check-eq 21 (lle-read8 0 #x10400484) #x33)
  (check-eq 22 (lle-read32 0 #x10400480) 0)
  (check-eq 23 (lle-read8 0 #x10400485) #x22)
  (check-eq 24 (lle-read32 0 #x10400480) 0)
  (check-eq 25 (lle-read8 0 #x10400486) #x11)
  (check-eq 26 (lle-read32 0 #x10400480) 0)
  (check-eq 27 (lle-read8 0 #x10400487) #x00)
  (check-eq 28 (lle-read32 0 #x10400480) 1)
  ;; Read entry 1 as two 16-bit halfwords: index stays 1 on low halfword, increments on high halfword
  (check-eq 29 (lle-read16 0 #x10400484) #x5566)
  (check-eq 30 (lle-read32 0 #x10400480) 1)
  (check-eq 31 (lle-read16 0 #x10400486) #x0044)
  (check-eq 32 (lle-read32 0 #x10400480) 2)
  ;; Full 32-bit read increments immediately
  (lle-write32 0 #x10400480 0)
  (check-eq 33 (lle-read32 0 #x10400484) #x00112233)
  (check-eq 34 (lle-read32 0 #x10400480) 1)
  nil)

(defun test-i2c-inactive-bus-write-nack ()
  (lle-reset)
  ;; Old3DS mode (CFG11_SOCINFO bit 2 = 0): I2C2 #x2A (New3DS C-Stick) NACKs START
  (lle-write16 0 #x10140FFC #x0003)
  (lle-write8 0 #x10148000 #x54) ; addr7=#x2A, write
  (lle-write8 0 #x10148001 #x82) ; ENABLE | START
  (check-eq 40 (logand (lle-read8 0 #x10148001) #x10) 0) ; NACK
  ;; Subsequent data write on inactive bus must also NACK (bit 4 = 0)
  (lle-write8 0 #x10148000 #xAA)
  (lle-write8 0 #x10148001 #x80) ; ENABLE | write data
  (check-eq 41 (logand (lle-read8 0 #x10148001) #x10) 0) ; NACK
  ;; Data read on inactive bus returns #xFF + NACK
  (lle-write8 0 #x10148001 #xB1) ; ENABLE | READ | ACK | STOP
  (check-eq 42 (lle-read8 0 #x10148000) #xFF)
  (check-eq 43 (logand (lle-read8 0 #x10148001) #x10) 0)
  ;; New3DS mode (CFG11_SOCINFO bit 2 = 1): I2C2 #x2A ACKs START and data write
  (lle-write16 0 #x10140FFC #x0007)
  (lle-write8 0 #x10148000 #x54)
  (lle-write8 0 #x10148001 #x82)
  (check-eq 44 (logand (lle-read8 0 #x10148001) #x10) #x10) ; ACK
  (lle-write8 0 #x10148000 #x55)
  (lle-write8 0 #x10148001 #x81) ; ENABLE | write data | STOP
  (check-eq 45 (logand (lle-read8 0 #x10148001) #x10) #x10) ; ACK
  nil)

(defun main ()
  (setq *fail* 0)
  (test-aes-ccm-stale-state-clear)
  (test-arm11-fcse-mmu-disabled)
  (test-pdc-lut-subword-read)
  (test-i2c-inactive-bus-write-nack)
  (if (= *fail* 0)
      (say 0 "ctr_lle_aes_fcse_pdc_i2c: PASS")
      (say 0 "ctr_lle_aes_fcse_pdc_i2c: FAIL (" (udec *fail*) ")"))
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_aes_fcse_pdc_i2c failed"))
