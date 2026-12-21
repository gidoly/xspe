;;;; cdma_y2r.lisp - Unit tests for 3DS LLE CDMA PL330 (CDMA0/CDMA1) and Y2R MMIO controllers.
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

(defun test-cdma-one (code-base base)
  (declare (type u32 code-base base))
  ;; ARM PrimeCell PL330 Peripheral and PrimeCell IDs
  (check-eq (+ code-base 1) (lle-read32 0 (+ base #xFE0)) #x30)
  (check-eq (+ code-base 2) (lle-read32 0 (+ base #xFE4)) #xB3)
  (check-eq (+ code-base 3) (lle-read32 0 (+ base #xFE8)) #x1B)
  (check-eq (+ code-base 4) (lle-read32 0 (+ base #xFEC)) #x00)
  (check-eq (+ code-base 5) (lle-read32 0 (+ base #xFF0)) #x0D)
  (check-eq (+ code-base 6) (lle-read32 0 (+ base #xFF4)) #xF0)
  (check-eq (+ code-base 7) (lle-read32 0 (+ base #xFF8)) #x05)
  (check-eq (+ code-base 8) (lle-read32 0 (+ base #xFFC)) #xB1)
  ;; Status/fault/debug status read 0 when idle
  (check-eq (+ code-base 9)  (lle-read32 0 (+ base #x000)) 0)
  (check-eq (+ code-base 10) (lle-read32 0 (+ base #x030)) 0)
  (check-eq (+ code-base 11) (lle-read32 0 (+ base #x034)) 0)
  (check-eq (+ code-base 12) (lle-read32 0 (+ base #x038)) 0)
  (check-eq (+ code-base 13) (lle-read32 0 (+ base #xD00)) 0)
  ;; DBGINST0/DBGINST1 R/W and DMAGO (#xA2) on ch 0 sets DPC and INT_EVENT_RIS bit 0
  (lle-write32 0 (+ base #xD08) #x00A20000)
  (lle-write32 0 (+ base #xD0C) #x20001234)
  (check-eq (+ code-base 14) (lle-read32 0 (+ base #xD08)) #x00A20000)
  (check-eq (+ code-base 15) (lle-read32 0 (+ base #xD0C)) #x20001234)
  (lle-write32 0 (+ base #xD04) 0)
  (check-eq (+ code-base 16) (lle-read32 0 (+ base #x004)) #x20001234)
  (check-eq (+ code-base 17) (lle-read32 0 (+ base #x024)) #x00000001)
  ;; INTEN masks INTMIS
  (check-eq (+ code-base 18) (lle-read32 0 (+ base #x028)) #x00000000)
  (lle-write32 0 (+ base #x020) #x00000005)
  (check-eq (+ code-base 19) (lle-read32 0 (+ base #x020)) #x00000005)
  (check-eq (+ code-base 20) (lle-read32 0 (+ base #x028)) #x00000001)
  ;; INTCLR W1C clears INT_EVENT_RIS and INTMIS
  (lle-write32 0 (+ base #x02C) #x00000001)
  (check-eq (+ code-base 21) (lle-read32 0 (+ base #x024)) #x00000000)
  (check-eq (+ code-base 22) (lle-read32 0 (+ base #x028)) #x00000000)
  ;; DMAKILL (#x01) clears DPC
  (lle-write32 0 (+ base #xD08) #x00010000)
  (lle-write32 0 (+ base #xD04) 0)
  (check-eq (+ code-base 23) (lle-read32 0 (+ base #x004)) 0)
  nil)

(defun test-y2r ()
  ;; CNT start (bit 31) self-clears and sets IRQ status (bit 30) when IRQ enable (bit 29) is set
  (lle-write32 0 #x10111000 #xA0000005)
  (check-eq 60 (lle-read32 0 #x10111000) #x60000005)
  ;; Start without IRQ enable self-clears bit 31 without setting bit 30
  (lle-write32 0 #x10111000 #x80000003)
  (check-eq 61 (lle-read32 0 #x10111000) #x00000003)
  ;; WIDTH/HEIGHT (u16) and ALPHA R/W
  (lle-write16 0 #x10111004 #x0190)
  (lle-write16 0 #x10111006 #x00F0)
  (lle-write16 0 #x10111008 #x00FF)
  (check-eq 62 (lle-read16 0 #x10111004) #x0190)
  (check-eq 63 (lle-read16 0 #x10111006) #x00F0)
  (check-eq 64 (lle-read32 0 #x10111004) #x00F00190)
  (check-eq 65 (lle-read16 0 #x10111008) #x00FF)
  ;; COEFF[0..7] R/W
  (dotimes (i 8)
    (let ((v (+ #x100 (* i #x11))))
      (declare (type u32 v))
      (lle-write32 0 (+ #x10111010 (* i 4)) v)))
  (dotimes (i 8)
    (let ((v (+ #x100 (* i #x11))))
      (declare (type u32 v))
      (check-eq (+ 70 i) (lle-read32 0 (+ #x10111010 (* i 4))) v)))
  ;; io-reset restores CDMA and Y2R state to 0
  (lle-write32 0 #x10200020 #x000000FF)
  (lle-write32 0 #x10206020 #x000000AA)
  (io-reset)
  (check-eq 80 (lle-read32 0 #x10111000) 0)
  (check-eq 81 (lle-read32 0 #x10111004) 0)
  (check-eq 82 (lle-read32 0 #x10111008) 0)
  (check-eq 83 (lle-read32 0 #x10111010) 0)
  (check-eq 84 (lle-read32 0 #x1011102C) 0)
  (check-eq 85 (lle-read32 0 #x10200020) 0)
  (check-eq 86 (lle-read32 0 #x10206020) 0)
  nil)

(defun run-cdma-y2r-tests ()
  (lle-reset)
  (setq *fail* 0)
  (test-cdma-one 0 #x10200000)
  (test-cdma-one 30 #x10206000)
  (test-y2r)
  (say 0 "ctr_lle_cdma_y2r: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-cdma-y2r-tests) 0)
  (error "ctr_lle_cdma_y2r failed"))
