;;;; mpcore_wdt.lisp - Unit tests for 3DS LLE ARM11 MPCore SCU and Watchdog Timer (PPI 30).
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

(defun test-scu ()
  ;; SCU_CFG reports 4 CPUs on New3DS default (#x00000003)
  (check-eq 1 (lle-read32 0 #x17E00004) #x00000003)
  ;; SCU_CTRL R/W masked to #x1F
  (lle-write32 0 #x17E00000 #xFFFFFFFF)
  (check-eq 2 (lle-read32 0 #x17E00000) #x0000001F)
  (lle-write32 0 #x17E00000 #x00000005)
  (check-eq 3 (lle-read32 0 #x17E00000) #x00000005)
  ;; SCU_PWR R/W
  (lle-write32 0 #x17E00008 #x03020100)
  (check-eq 4 (lle-read32 0 #x17E00008) #x03020100)
  ;; SCU_INV is a no-op write
  (lle-write32 0 #x17E0000C #x0000FFFF)
  (check-eq 5 (lle-read32 0 #x17E00008) #x03020100)
  nil)

(defun test-wdt-timer-mode ()
  ;; Enable GIC distributor, CPU interface, and PPI 30
  (lle-write32 0 #x17E01000 1)
  (lle-write32 0 #x17E01100 #x40000000)
  (lle-write32 0 #x17E00104 #xF0)
  (lle-write32 0 #x17E00100 1)
  ;; Timer mode: load #x10, enable + auto-reload + IRQ (bits 0, 1, 2)
  (lle-write32 0 #x17E00620 #x10)
  (lle-write32 0 #x17E00628 #x07)
  (check-eq 10 (lle-read32 0 #x17E00624) #x10)
  ;; Tick past #x10 -> ISR=1, counter reloaded to #x10, PPI 30 asserted
  (lle-priv-timer-tick #x11)
  (check-eq 11 (lle-read32 0 #x17E0062C) 1)
  (check-eq 12 (lle-read32 0 #x17E00624) #x10)
  (check-eq 13 (gic-irq *gic* 0) 1)
  (check-eq 14 (arm-irq-line *arm11-0*) 1)
  ;; W1C #x17E0062C clears ISR and PPI 30
  (lle-write32 0 #x17E0062C 1)
  (check-eq 15 (lle-read32 0 #x17E0062C) 0)
  (check-eq 16 (gic-irq *gic* 0) 0)
  (check-eq 17 (arm-irq-line *arm11-0*) 0)
  nil)

(defun test-wdt-watchdog-mode ()
  (irq-reset)
  ;; Set watchdog mode (bit 3) + enable (bit 0) with load = #x05
  (lle-write32 0 #x17E00620 #x05)
  (lle-write32 0 #x17E00628 #x09)
  (check-eq 20 (lle-read32 0 #x17E00628) #x09)
  (check-eq 21 (lle-read32 0 #x17E00624) #x05)
  ;; Writing 0 to WDT_CTL must keep bit 3 sticky
  (lle-write32 0 #x17E00628 0)
  (check-eq 22 (lle-read32 0 #x17E00628) #x08)
  ;; Re-enable without setting bit 3 -> bit 3 stays set, counter reloads
  (lle-write32 0 #x17E00628 #x01)
  (check-eq 23 (lle-read32 0 #x17E00628) #x09)
  (check-eq 24 (lle-read32 0 #x17E00624) #x05)
  ;; Tick to expiry -> WDT_RST=1, WDT_CNT=0, enable bit 0 cleared
  (lle-priv-timer-tick #x06)
  (check-eq 25 (lle-read32 0 #x17E00630) 1)
  (check-eq 26 (lle-read32 0 #x17E00624) 0)
  (check-eq 27 (lle-read32 0 #x17E00628) #x08)
  ;; W1C WDT_RST
  (lle-write32 0 #x17E00630 1)
  (check-eq 28 (lle-read32 0 #x17E00630) 0)
  ;; Interrupted disable sequence must not clear bit 3
  (lle-write32 0 #x17E00634 #x12345678)
  (lle-write32 0 #x17E00634 #x11111111)
  (lle-write32 0 #x17E00634 #x87654321)
  (check-eq 29 (lle-read32 0 #x17E00628) #x08)
  ;; Valid disable sequence clears bit 3
  (lle-write32 0 #x17E00634 #x12345678)
  (lle-write32 0 #x17E00634 #x87654321)
  (check-eq 30 (lle-read32 0 #x17E00628) 0)
  nil)

(defun run-mpcore-wdt-tests ()
  (lle-reset)
  (setq *fail* 0)
  (test-scu)
  (test-wdt-timer-mode)
  (test-wdt-watchdog-mode)
  (say 0 "ctr_lle_mpcore_wdt: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-mpcore-wdt-tests) 0)
  (error "ctr_lle_mpcore_wdt failed"))
