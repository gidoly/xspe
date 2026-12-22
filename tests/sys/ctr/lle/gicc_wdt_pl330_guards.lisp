;;;; gicc_wdt_pl330_guards.lisp - Unit tests for 3DS LLE Batch 39:
;;;;   - GICC_IAR/AIAR (#x17E0010C/#x120) & GICC_EOIR/AEOIR (#x17E00110/#x124) 32-bit word-only guards
;;;;   - ARM11 MPCore WDT_DISABLE (#x17E00634) 32-bit word-only sequence guard
;;;;   - PL330 CDMA/XDMA DBGCMD (#xD04) 32-bit word-only trigger guard & *PL330-FIFO* reset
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

(defun gic-spi-pending-p (id)
  (declare (type u32 id))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (v    (lle-read32 0 (+ #x17E01200 (* word 4)))))
    (declare (type u32 word bit v))
    (if (logbitp bit v) 1 0)))

(defun test-gicc-iar-eoir-subword-guard ()
  (lle-reset)
  (setq *bus-master* 0)
  (gic-enable-spi #x44)
  (lle-irq11 #x44 1)
  (check-eq 1 (arm-irq-line *arm11-0*) 1)
  (check-eq 2 (lle-read32 0 #x17E00118) #x44) ; GICC_HPPIR
  (check-eq 3 (lle-read32 0 #x17E00114) #xFF) ; GICC_RPR idle
  ;; Sub-word reads of GICC_IAR (#x17E0010C..#x10F) & GICC_AIAR (#x17E00120..#x123) must NOT acknowledge
  (check-eq 4 (lle-read8  0 #x17E0010C) 0)
  (check-eq 5 (lle-read8  0 #x17E0010D) 0)
  (check-eq 6 (lle-read16 0 #x17E0010C) 0)
  (check-eq 7 (lle-read16 0 #x17E0010E) 0)
  (check-eq 8 (lle-read8  0 #x17E00120) 0)
  (check-eq 9 (lle-read16 0 #x17E00120) 0)
  (check-eq 10 (arm-irq-line *arm11-0*) 1)
  (check-eq 11 (lle-read32 0 #x17E00118) #x44)
  (check-eq 12 (lle-read32 0 #x17E00114) #xFF)
  ;; Full 32-bit read of GICC_IAR acknowledges SPI #x44 and sets running priority 0
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 13 iar #x44))
  (check-eq 14 (lle-read32 0 #x17E00114) 0)
  (lle-irq11 #x44 0)
  ;; Sub-word writes to GICC_EOIR (#x17E00110..#x113) & GICC_AEOIR (#x17E00124..#x127) must NOT pop active priority
  (lle-write8  0 #x17E00110 #x44)
  (lle-write8  0 #x17E00111 0)
  (lle-write16 0 #x17E00110 #x44)
  (lle-write8  0 #x17E00124 #x44)
  (lle-write16 0 #x17E00124 #x44)
  (check-eq 15 (lle-read32 0 #x17E00114) 0)
  ;; Full 32-bit write to GICC_EOIR completes SPI #x44 and restores idle priority (#xFF)
  (lle-write32 0 #x17E00110 #x44)
  (check-eq 16 (lle-read32 0 #x17E00114) #xFF)
  nil)

(defun test-wdt-disable-subword-guard ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; Enter watchdog mode (WDT_CTL bit 3 = #x08)
  (lle-write32 0 #x17E00628 #x00000008)
  (check-eq 30 (lle-read32 0 #x17E00628) #x00000008)
  ;; Step 1 of WDT_DISABLE sequence
  (lle-write32 0 #x17E00634 #x12345678)
  ;; Sub-word writes to WDT_DISABLE must be ignored without resetting step 1
  (lle-write8  0 #x17E00634 #x00)
  (lle-write8  0 #x17E00635 #xFF)
  (lle-write16 0 #x17E00634 #x1234)
  (lle-write16 0 #x17E00636 #x5678)
  (check-eq 31 (lle-read32 0 #x17E00628) #x00000008)
  ;; Step 2 of WDT_DISABLE sequence clears watchdog mode bit 3
  (lle-write32 0 #x17E00634 #x87654321)
  (check-eq 32 (lle-read32 0 #x17E00628) 0)
  nil)

(defun test-pl330-dbgcmd-subword-and-fifo-reset ()
  (lle-reset)
  (setq *bus-master* 0)
  (gic-enable-spi #x42)
  ;; Enable CDMA0 event 2 interrupt
  (lle-write32 0 #x10200020 #x00000004)
  ;; Load manager-thread DMASEV event 2 (op=#x34 in [23:16], ev=2 in [31:27])
  (lle-write32 0 #x10200D08 #x10340000)
  ;; Sub-word writes to DBGCMD (#x10200D04..#x10200D07) must NOT trigger DMASEV
  (lle-write8  0 #x10200D04 0)
  (lle-write8  0 #x10200D05 0)
  (lle-write16 0 #x10200D04 0)
  (lle-write16 0 #x10200D06 0)
  (check-eq 50 (lle-read32 0 #x10200024) 0)
  (check-eq 51 (gic-spi-pending-p #x42) 0)
  ;; Full 32-bit write to DBGCMD triggers DMASEV event 2 -> INT_EVENT_RIS bit 2 & SPI #x42
  (lle-write32 0 #x10200D04 0)
  (check-eq 52 (lle-read32 0 #x10200024) #x00000004)
  (check-eq 53 (gic-spi-pending-p #x42) 1)
  ;; *PL330-FIFO* must be cleared on reset
  (setf (aref *pl330-fifo* 0) #xA5
        (aref *pl330-fifo* 255) #x5A)
  (lle-reset)
  (check-eq 54 (aref *pl330-fifo* 0) 0)
  (check-eq 55 (aref *pl330-fifo* 255) 0)
  nil)

(defun main ()
  (test-gicc-iar-eoir-subword-guard)
  (test-wdt-disable-subword-guard)
  (test-pl330-dbgcmd-subword-and-fifo-reset)
  (if (= *fail* 0)
      (progn (say 0 "ctr_lle_gicc_wdt_pl330_guards: PASS") 0)
      1))

(unless (= (main) 0) (error "ctr_lle_gicc_wdt_pl330_guards failed"))
