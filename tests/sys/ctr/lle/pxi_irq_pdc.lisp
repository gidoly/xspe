;;;; pxi_irq_pdc.lisp - Unit tests for PXI sub-word access, GIC level IRQ de-assertion, CDMA INTCLR, and PDC A/B swap.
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

(defun gic-enable-spi (id)
  (declare (type u32 id))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8)))
    (declare (type u32 word bit tw tb))
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (lle-write32 0 (+ #x17E01800 tw) (ash 1 tb))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1))
  nil)

(defun gic-disable-spi (id)
  (declare (type u32 id))
  (let ((word (ash id -5))
        (bit  (logand id 31)))
    (declare (type u32 word bit))
    (lle-write32 0 (+ #x17E01180 (* word 4)) (ash 1 bit)))
  nil)

(defun test-pxi-subword ()
  (lle-reset)
  ;; 8-bit & 16-bit PXI_SYNC lane preservation
  (lle-write8 1 #x10008001 #xA5)
  (check-eq 1 (lle-read8 1 #x10008001) #xA5)
  (check-eq 2 (lle-read8 0 #x10163000) #xA5)
  (lle-write8 0 #x10163001 #x5A)
  (check-eq 3 (lle-read8 0 #x10163001) #x5A)
  (check-eq 4 (lle-read8 0 #x10163000) #xA5)
  (check-eq 5 (lle-read16 0 #x10163000) #x5AA5)
  (check-eq 6 (lle-read8 1 #x10008000) #x5A)
  (check-eq 7 (lle-read16 1 #x10008000) #xA55A)
  (lle-write8 0 #x10163003 #x80)
  (check-eq 8 (lle-read8 0 #x10163003) #x80)
  (check-eq 9 (lle-read16 0 #x10163000) #x5AA5)
  ;; 8-bit PXI_CNT writes do not clobber adjacent bytes
  (lle-write8 0 #x10163005 #x84)
  (check-eq 10 (lle-read8 0 #x10163005) #x85)
  (lle-write8 0 #x10163004 #x04)
  (check-eq 11 (lle-read8 0 #x10163004) #x05)
  (check-eq 12 (lle-read8 0 #x10163005) #x85)
  (check-eq 13 (lle-read16 0 #x10163004) #x8505)
  nil)

(defun test-pxi-gic-level ()
  (lle-reset)
  (gic-enable-spi #x53)
  (lle-write32 0 #x10163004 #x8400) ; enable + recv-not-empty IRQ
  (lle-write32 1 #x10008004 #x8000)
  (lle-write32 1 #x10008008 #x12345678)
  (check-eq 20 (arm-irq-line *arm11-0*) 1)
  (check-eq 21 (lle-read32 0 #x1016300C) #x12345678)
  (check-eq 22 (arm-irq-line *arm11-0*) 0)
  ;; Send-empty SPI #x52 asserts when empty, de-asserts when non-empty
  (gic-disable-spi #x53)
  (gic-enable-spi #x52)
  (lle-write32 0 #x10163004 #x8404) ; enable + recv IRQ + send-empty IRQ
  (check-eq 23 (arm-irq-line *arm11-0*) 1)
  (lle-write32 0 #x10163008 #xAABBCCDD)
  (check-eq 24 (arm-irq-line *arm11-0*) 0)
  (check-eq 25 (lle-read32 1 #x1000800C) #xAABBCCDD)
  (check-eq 26 (arm-irq-line *arm11-0*) 1)
  nil)

(defun test-cdma-intclr ()
  (lle-reset)
  (gic-enable-spi #x40)
  (lle-write8 0 #x20002000 #x34) ; DMASEV 0
  (lle-write8 0 #x20002001 #x00)
  (lle-write8 0 #x20002002 #x00) ; DMAEND
  (lle-write32 0 #x10200020 #x00000001) ; INTEN bit 0
  (lle-write32 0 #x10200D08 #x00A20000) ; DMAGO ch0
  (lle-write32 0 #x10200D0C #x20002000)
  (lle-write32 0 #x10200D04 0)
  (check-eq 30 (lle-read32 0 #x10200024) 1)
  (check-eq 31 (arm-irq-line *arm11-0*) 1)
  (lle-write32 0 #x1020002C #x00000001) ; INTCLR bit 0
  (check-eq 32 (lle-read32 0 #x10200024) 0)
  (check-eq 33 (arm-irq-line *arm11-0*) 0)
  nil)

(defun test-pdc-swap ()
  (lle-reset)
  (lle-write32 0 #x10400468 #x18000000) ; lt0
  (lle-write32 0 #x1040046C #x18046500) ; lt1
  (lle-write32 0 #x10400470 #x00000001) ; fmt
  (lle-write32 0 #x10400490 720)        ; step
  (lle-write32 0 #x10400478 0)          ; select buffer 0
  (check-eq 40 (aref sys.ctr::*lcd* 0) #x18000000)
  (lle-write32 0 #x10400478 1)          ; swap to buffer 1
  (check-eq 41 (aref sys.ctr::*lcd* 0) #x18046500)
  (lle-write32 0 #x1040046C #x1808CA00) ; update lt1 while active
  (check-eq 42 (aref sys.ctr::*lcd* 0) #x1808CA00)
  (lle-write32 0 #x10400478 0)          ; swap back to buffer 0
  (check-eq 43 (aref sys.ctr::*lcd* 0) #x18000000)
  nil)

(defun run-pxi-irq-pdc-tests ()
  (setq *fail* 0)
  (test-pxi-subword)
  (test-pxi-gic-level)
  (test-cdma-intclr)
  (test-pdc-swap)
  (say 0 "ctr_lle_pxi_irq_pdc: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-pxi-irq-pdc-tests) 0)
  (error "ctr_lle_pxi_irq_pdc failed"))
