;;;; fcse_socmode_pxi_pl330_pdc.lisp - Unit tests for 3DS LLE Batch 24:
;;;;   - ARM11 VMSA FCSE PID (CP15 c13,c0,0) MVA translation & FAR fault latching
;;;;   - New3DS PDN_LGR_SOCMODE (#x10141300) clock/L2C mode-switch GIC SPI #x59
;;;;   - PXI9/PXI11 empty Receive-FIFO read returns last word + ERROR_ACK
;;;;   - PL330 CDMA0 microcode DMAKILL (#x01), DMALPEND nf=0 (#x28), & invalid DMAGO ch>=8 guard
;;;;   - PDC HBlank IRQ (pdc-on-hblank), PDC_INT active-low masking, & PDC_FB_SELECT swap+W1C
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

(defun gic-enable-spi0 (id)
  (declare (type u32 id))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8)))
    (declare (type u32 word bit tw tb))
    (setq *bus-master* 0)
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (lle-write32 0 (+ #x17E01800 tw)
                 (logior (lle-read32 0 (+ #x17E01800 tw)) (ash 1 tb)))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1))
  nil)

(defun test-arm11-vmsa-fcse-pid ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; L1 page table in AXI WRAM at #x1FF80000 (16 KiB aligned)
  (lle-zero-range #x1FF80000 #x4000)
  ;; MVA #x00000000 (idx 0)  -> PA #x20100000 (1 MiB section, AP=3 RW, Dom 0)
  ;; MVA #x02000000 (idx 32) -> PA #x20200000
  ;; MVA #x04000000 (idx 64) -> PA #x20300000
  ;; MVA #x06000000 (idx 96) -> 0 (unmapped -> translation fault)
  (lle-write32 0 (+ #x1FF80000 (* 0 4))  #x20100C02)
  (lle-write32 0 (+ #x1FF80000 (* 32 4)) #x20200C02)
  (lle-write32 0 (+ #x1FF80000 (* 64 4)) #x20300C02)
  (lle-write32 0 #x20100100 #x11110001)
  (lle-write32 0 #x20200100 #x22220002)
  (lle-write32 0 #x20300100 #x33330003)
  (lle-write32 0 #x20300104 0)
  (setf (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+) #x1FF80000
        (aref (arm-cp15 *arm11-0*) +cp15-ttbcr+) 0
        (aref (arm-cp15 *arm11-0*) +cp15-dacr+)  #x00000001
        (aref (arm-cp15 *arm11-0*) +cp15-fcse+)  0
        (aref (arm-cp15 *arm11-0*) +cp15-control+) 1)
  ;; PID 0: VA #x100 -> MVA #x100 -> PA #x20100100
  (check-eq 1 (lle-read32 0 #x00000100) #x11110001)
  ;; PID 1 (#x02000000): VA < 32 MiB shifts to #x02000100; VA >= 32 MiB unchanged
  (setf (aref (arm-cp15 *arm11-0*) +cp15-fcse+) #x02000000)
  (check-eq 2 (lle-read32 0 #x00000100) #x22220002)
  (check-eq 3 (lle-read32 0 #x04000100) #x33330003)
  ;; PID 2 (#x04000000): VA #x100 -> MVA #x04000100 -> PA #x20300100
  (setf (aref (arm-cp15 *arm11-0*) +cp15-fcse+) #x04000000)
  (check-eq 4 (lle-read32 0 #x00000100) #x33330003)
  (lle-write32 0 #x00000104 #xAABBCCDD)
  ;; PID 3 (#x06000000): unmapped -> translation fault latches MVA in FAR
  (setf (aref (arm-cp15 *arm11-0*) +cp15-fcse+) #x06000000)
  (check-eq 5 (lle-read32 0 #x00000120) 0)
  (check-eq 6 (aref (arm-cp15 *arm11-0*) +cp15-far+) #x06000120)
  (check-eq 7 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x00000005)
  ;; Disable MMU and verify write landed at PA #x20300104
  (setf (aref (arm-cp15 *arm11-0*) +cp15-control+) 0)
  (check-eq 8 (lle-read32 0 #x20300104) #xAABBCCDD)
  nil)

(defun test-n3ds-socmode-spi59 ()
  (lle-reset)
  (gic-enable-spi0 #x59)
  (check-eq 10 (arm-irq-line *arm11-0*) 0)
  ;; New3DS mode transition 0 -> 3 (804 MHz + L2C) pulses GIC SPI #x59
  (lle-write32 0 #x10141300 #x00000003)
  (check-eq 11 (lle-read32 0 #x10141300) #x00000003)
  (check-eq 12 (arm-irq-line *arm11-0*) 1)
  (let ((iar (logand (lle-read32 0 #x17E0010C) #x3FF)))
    (declare (type u32 iar))
    (check-eq 13 iar #x59)
    (lle-write32 0 #x17E00110 iar))
  (check-eq 14 (arm-irq-line *arm11-0*) 0)
  ;; Writing unchanged mode bits [2:0] does not re-pulse SPI #x59
  (lle-write32 0 #x10141300 #x00000003)
  (check-eq 15 (arm-irq-line *arm11-0*) 0)
  ;; Old3DS ignores PDN_LGR_SOCMODE and does not fire SPI #x59
  (lle-write16 0 #x10140FFC #x0001)
  (lle-write32 0 #x10141300 #x00000001)
  (check-eq 16 (lle-read32 0 #x10141300) 0)
  (check-eq 17 (arm-irq-line *arm11-0*) 0)
  nil)

(defun test-pxi-empty-recv-lastword ()
  (lle-reset)
  (lle-write32 1 #x10008004 #x8000)
  (lle-write32 0 #x10163004 #x8000)
  ;; ARM9 -> ARM11: pop word, then empty read returns last word + latches ERROR_ACK
  (lle-write32 1 #x10008008 #x1234ABCD)
  (check-eq 20 (lle-read32 0 #x1016300C) #x1234ABCD)
  (check-eq 21 (logand (lle-read32 0 #x10163004) #x4000) 0)
  (check-eq 22 (lle-read32 0 #x1016300C) #x1234ABCD)
  (check-eq 23 (logand (lle-read32 0 #x10163004) #x4000) #x4000)
  (lle-write32 0 #x10163004 #xC000)
  (check-eq 24 (logand (lle-read32 0 #x10163004) #x4000) 0)
  ;; ARM11 -> ARM9: pop word, then empty read returns last word + latches ERROR_ACK
  (lle-write32 0 #x10163008 #xDEADBEEF)
  (check-eq 25 (lle-read32 1 #x1000800C) #xDEADBEEF)
  (check-eq 26 (lle-read32 1 #x1000800C) #xDEADBEEF)
  (check-eq 27 (logand (lle-read32 1 #x10008004) #x4000) #x4000)
  nil)

(defun test-pl330-dmakill-dmalpfe-dmago-bounds ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; Microcode 1 at #x20010000: DMAMOV SAR, #x20011000; DMAKILL (#x01)
  (lle-write8 0 #x20010000 #xBC)
  (lle-write8 0 #x20010001 #x00)
  (lle-write8 0 #x20010002 #x00)
  (lle-write8 0 #x20010003 #x10)
  (lle-write8 0 #x20010004 #x01)
  (lle-write8 0 #x20010005 #x20)
  (lle-write8 0 #x20010006 #x01)
  (lle-write32 0 #x10200020 1)
  (lle-write32 0 #x10200D08 #x00A20000)
  (lle-write32 0 #x10200D0C #x20010000)
  (lle-write32 0 #x10200D04 0)
  (check-eq 30 (lle-read32 0 #x10200034) 0)
  (check-eq 31 (lle-read32 0 #x10200040) 0)
  (check-eq 32 (lle-read32 0 #x10200100) 0)
  (check-eq 33 (lle-read32 0 #x10200400) #x20011000)
  (check-eq 34 (lle-read32 0 #x10200024) 1)
  (lle-write32 0 #x1020002C 1)
  ;; Invalid DMAGO channel ch=8 must not alias onto ch=0
  (lle-write8 0 #x20010100 #xBC)
  (lle-write8 0 #x20010101 #x00)
  (lle-write8 0 #x20010102 #x22)
  (lle-write8 0 #x20010103 #x22)
  (lle-write8 0 #x20010104 #x01)
  (lle-write8 0 #x20010105 #x20)
  (lle-write8 0 #x20010106 #x00)
  (lle-write32 0 #x10200D08 #x08A20000)
  (lle-write32 0 #x10200D0C #x20010100)
  (lle-write32 0 #x10200D04 0)
  (check-eq 35 (lle-read32 0 #x10200400) #x20011000)
  (check-eq 36 (lle-read32 0 #x10200024) 0)
  ;; DMALPEND nf=0 (#x28, DMALPFE loop-forever) executes without faulting
  (lle-write8 0 #x20010200 #x18) ; DMANOP
  (lle-write8 0 #x20010201 #x28) ; DMALPEND nf=0
  (lle-write8 0 #x20010202 #x01) ; back=1 -> #x20010200
  (lle-write32 0 #x10200D08 #x01A00000)
  (lle-write32 0 #x10200D0C #x20010200)
  (lle-write32 0 #x10200D04 0)
  (check-eq 37 (lle-read32 0 #x10200034) 0)
  (check-eq 38 (lle-read32 0 #x10200044) 0)
  nil)

(defun test-pdc-hblank-mask-and-swap ()
  (lle-reset)
  (gic-enable-spi0 #x2A)
  (gic-enable-spi0 #x2B)
  ;; Mask PDC0 HBlank (bit 8 = 1); leave PDC1 HBlank unmasked
  (lle-write32 0 #x10400474 #x00000100)
  (lle-write32 0 #x10400574 #x00000000)
  (pdc-on-hblank)
  (check-eq 40 (logand (lle-read32 0 #x10400478) #x00070000) #x00010000)
  (check-eq 41 (logand (lle-read32 0 #x10400578) #x00070000) #x00010000)
  (check-eq 42 (arm-irq-line *arm11-0*) 1)
  (let ((iar (logand (lle-read32 0 #x17E0010C) #x3FF)))
    (declare (type u32 iar))
    (check-eq 43 iar #x2B)
    (lle-write32 0 #x10400578 #x00010000)
    (lle-write32 0 #x17E00110 iar))
  (check-eq 44 (arm-irq-line *arm11-0*) 0)
  ;; Unmask PDC0 HBlank -> latched status immediately asserts SPI #x2A
  (lle-write32 0 #x10400474 #x00000000)
  (check-eq 45 (arm-irq-line *arm11-0*) 1)
  (let ((iar (logand (lle-read32 0 #x17E0010C) #x3FF)))
    (declare (type u32 iar))
    (check-eq 46 iar #x2A)
    ;; Swap PDC0 buffer to 1 + W1C clear HBlank in one write
    (lle-write32 0 #x10400478 #x00010001)
    (lle-write32 0 #x17E00110 iar))
  (check-eq 47 (lle-read32 0 #x10400478) #x00000011)
  (check-eq 48 (arm-irq-line *arm11-0*) 0)
  nil)

(defun main ()
  (test-arm11-vmsa-fcse-pid)
  (test-n3ds-socmode-spi59)
  (test-pxi-empty-recv-lastword)
  (test-pl330-dmakill-dmalpfe-dmago-bounds)
  (test-pdc-hblank-mask-and-swap)
  (if (= *fail* 0)
      (progn (say 0 "ctr_lle_fcse_socmode_pxi_pl330_pdc: PASS") 0)
      (progn (say 0 "ctr_lle_fcse_socmode_pxi_pl330_pdc: FAIL (" (udec *fail*) ")") 1)))

(unless (= (main) 0)
  (error "ctr_lle_fcse_socmode_pxi_pl330_pdc failed"))
