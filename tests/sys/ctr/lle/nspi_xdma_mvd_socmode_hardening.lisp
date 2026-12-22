;;;; nspi_xdma_mvd_socmode_hardening.lisp - Unit tests for 3DS LLE Batch 49:
;;;;   - NSPI_CNT (#x10160000/#x10142000/#x10143000) reserved bit mask (#x30C7)
;;;;   - PL330 XDMA (#x1000C000) 8-event mask (#x000000FF) on INTEN & manager/channel DMASEV
;;;;   - New3DS MVD swreg1 (#x10208004) reserved bit mask (#x0010 persistent RW, #x3100 HW-latched)
;;;;   - New3DS PDN_LGR_SOCMODE (#x10141300) reserved bit mask (#x0007) & SPI #x59 non-spurious pulse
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

(defun gic-clear-spi-pending (id)
  (declare (type u32 id))
  (let ((word (ash id -5))
        (bit  (logand id 31)))
    (declare (type u32 word bit))
    (lle-write32 0 (+ #x17E01280 (* word 4)) (ash 1 bit)))
  nil)

(defun test-nspi-cnt-mask ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; All 3 NSPI buses mask NSPI_CNT (+0x00) to #x30C7 (bit 15 START self-clears)
  (lle-write32 0 #x10160000 #xFFFFFFFF)
  (lle-write32 0 #x10142000 #xFFFFFFFF)
  (lle-write32 0 #x10143000 #xFFFFFFFF)
  (check-eq 1 (lle-read32 0 #x10160000) #x000030C7)
  (check-eq 2 (lle-read32 0 #x10142000) #x000030C7)
  (check-eq 3 (lle-read32 0 #x10143000) #x000030C7)
  ;; Writing only reserved bits + START clears persistent bits to 0
  (lle-write32 0 #x10160000 #xFFFFCF38)
  (check-eq 4 (lle-read32 0 #x10160000) 0)
  ;; Sub-word lane writes obey #x30C7
  (lle-write8 0 #x10160000 #xFF)
  (check-eq 5 (lle-read32 0 #x10160000) #x000000C7)
  (lle-write8 0 #x10160001 #xFF)
  (check-eq 6 (lle-read32 0 #x10160000) #x000030C7)
  (lle-write8 0 #x10160002 #xFF)
  (lle-write8 0 #x10160003 #xFF)
  (check-eq 7 (lle-read32 0 #x10160000) #x000030C7)
  ;; Mirror (+0x800) obeys the same mask
  (lle-write16 0 #x10160800 #x4F38)
  (check-eq 8 (lle-read32 0 #x10160000) 0)
  nil)

(defun test-xdma-8event-mask ()
  (lle-reset)
  ;; ARM9 XDMA (#x1000C000): INTEN (+0x20) is masked to 8 events (#x000000FF) matching CR3=#xFF
  (lle-write32 1 #x1000C020 #xFFFFFFFF)
  (check-eq 10 (lle-read32 1 #x1000C020) #x000000FF)
  (lle-write32 1 #x1000C020 0)
  (lle-write8 1 #x1000C021 #xFF)
  (lle-write8 1 #x1000C022 #xFF)
  (lle-write8 1 #x1000C023 #xFF)
  (check-eq 11 (lle-read32 1 #x1000C020) 0)
  (lle-write8 1 #x1000C020 #xFF)
  (check-eq 12 (lle-read32 1 #x1000C020) #x000000FF)
  ;; Manager-thread DMASEV event 8 (out of range for XDMA) must NOT latch INT_EVENT_RIS or IRQ 28
  (lle-write32 1 #x10001004 #xFFFFFFFF) ; clear ARM9 IRQ_IF
  (lle-write32 1 #x1000CD08 #x40340000) ; DMASEV ev=8
  (lle-write32 1 #x1000CD04 0)
  (check-eq 13 (lle-read32 1 #x1000C024) 0)
  (check-eq 14 (logand (lle-read32 1 #x10001004) (ash 1 28)) 0)
  ;; Manager-thread DMASEV event 7 (in range) latches INT_EVENT_RIS bit 7 and raises ARM9 IRQ 28
  (lle-write32 1 #x1000CD08 #x38340000) ; DMASEV ev=7
  (lle-write32 1 #x1000CD04 0)
  (check-eq 15 (lle-read32 1 #x1000C024) #x00000080)
  (check-eq 16 (lle-read32 1 #x1000C028) #x00000080)
  (check-eq 17 (logand (lle-read32 1 #x10001004) (ash 1 28)) (ash 1 28))
  ;; Clear event 7 & IRQ 28
  (lle-write32 1 #x1000C02C #x00000080)
  (lle-write32 1 #x10001004 (ash 1 28))
  (check-eq 18 (lle-read32 1 #x1000C024) 0)
  ;; Channel-thread DMASEV event 9 (out of range for XDMA) at #x08001000: DMASEV 9; DMAEND
  (lle-write8 1 #x08001000 #x34)
  (lle-write8 1 #x08001001 #x48)
  (lle-write8 1 #x08001002 #x00)
  (lle-write32 1 #x1000CD08 #x00A00000) ; DMAGO ch=0
  (lle-write32 1 #x1000CD0C #x08001000)
  (lle-write32 1 #x1000CD04 0)
  (check-eq 19 (lle-read32 1 #x1000C024) 0)
  ;; Channel-thread DMASEV event 3 (in range for XDMA) at #x08001010: DMASEV 3; DMAEND
  (lle-write8 1 #x08001010 #x34)
  (lle-write8 1 #x08001011 #x18)
  (lle-write8 1 #x08001012 #x00)
  (lle-write32 1 #x1000CD08 #x00A00000) ; DMAGO ch=0
  (lle-write32 1 #x1000CD0C #x08001010)
  (lle-write32 1 #x1000CD04 0)
  (check-eq 20 (lle-read32 1 #x1000C024) #x00000008)
  ;; ARM11 CDMA0 (#x10200000) still supports all 32 events in INTEN and DMASEV
  (lle-write32 0 #x10200020 #xFFFFFFFF)
  (check-eq 21 (lle-read32 0 #x10200020) #xFFFFFFFF)
  (lle-write32 0 #x10200D08 #xA0340000) ; DMASEV ev=20
  (lle-write32 0 #x10200D04 0)
  (check-eq 22 (lle-read32 0 #x10200024) (ash 1 20))
  nil)

(defun test-mvd-swreg1-mask ()
  (lle-reset)
  (setq *bus-master* 0)
  (lle-write16 0 #x10140FFC 7) ; New3DS SOCINFO bit 2
  ;; Write all bits except START -> only sw_dec_irq_dis (bit 4) sticks; reserved & #x3100 stay 0
  (lle-write32 0 #x10208004 #xFFFFFFFE)
  (check-eq 30 (lle-read32 0 #x10208004) #x00000010)
  ;; Sub-word writes to upper bytes do not set reserved bits
  (lle-write8 0 #x10208005 #xFF)
  (lle-write8 0 #x10208006 #xFF)
  (lle-write8 0 #x10208007 #xFF)
  (check-eq 31 (lle-read32 0 #x10208004) #x00000010)
  ;; Write #xFFFFFFFF (START + all bits) -> runs job (#x1100) + bit 4 (#x10), reserved bits masked
  (lle-write32 0 #x10208004 #xFFFFFFFF)
  (check-eq 32 (lle-read32 0 #x10208004) #x00001110)
  ;; Clearing bit 8 and bit 4 resets swreg1 to 0
  (lle-write32 0 #x10208004 0)
  (check-eq 33 (lle-read32 0 #x10208004) 0)
  nil)

(defun test-pdn-lgr-socmode-mask ()
  (lle-reset)
  (setq *bus-master* 0)
  (lle-write16 0 #x10140FFC 7) ; New3DS SOCINFO bit 2
  (gic-enable-spi #x59)
  (gic-clear-spi-pending #x59)
  ;; Writing only reserved bits (#xFFFFFFF8) must read back 0 and NOT pulse SPI #x59
  (lle-write32 0 #x10141300 #xFFFFFFF8)
  (check-eq 40 (lle-read32 0 #x10141300) 0)
  (check-eq 41 (gic-spi-pending-p #x59) 0)
  ;; Sub-word writes to upper bytes must read back 0 and NOT pulse SPI #x59
  (lle-write8 0 #x10141301 #xFF)
  (lle-write8 0 #x10141302 #xFF)
  (lle-write8 0 #x10141303 #xFF)
  (check-eq 42 (lle-read32 0 #x10141300) 0)
  (check-eq 43 (gic-spi-pending-p #x59) 0)
  ;; Writing #xFFFFFFFF masks to #x00000007 and pulses SPI #x59
  (lle-write32 0 #x10141300 #xFFFFFFFF)
  (check-eq 44 (lle-read32 0 #x10141300) #x00000007)
  (check-eq 45 (gic-spi-pending-p #x59) 1)
  ;; Clearing SPI #x59 and rewriting same mode 7 with reserved bits must NOT re-pulse SPI #x59
  (gic-clear-spi-pending #x59)
  (lle-write32 0 #x10141300 #xFFFF0007)
  (check-eq 46 (lle-read32 0 #x10141300) #x00000007)
  (check-eq 47 (gic-spi-pending-p #x59) 0)
  ;; Changing mode 7 -> 3 pulses SPI #x59 and masks reserved bits
  (lle-write32 0 #x10141300 #x12345673)
  (check-eq 48 (lle-read32 0 #x10141300) #x00000003)
  (check-eq 49 (gic-spi-pending-p #x59) 1)
  nil)

(defun main ()
  (test-nspi-cnt-mask)
  (test-xdma-8event-mask)
  (test-mvd-swreg1-mask)
  (test-pdn-lgr-socmode-mask)
  (if (= *fail* 0)
      (progn (say 0 "ctr_lle_nspi_xdma_mvd_socmode_hardening: PASS") 0)
      1))

(unless (= (main) 0) (error "ctr_lle_nspi_xdma_mvd_socmode_hardening failed"))
