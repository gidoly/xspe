;;;; ccplex_tz.lisp - tests of T210 TZRAM TrustZone gating, RTC alarm IRQ, and PMC MAIN_RST latch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-tzram-ns ()
  (soc-reset)
  (check "TZRAM denied counter zero at reset" *soc-tzram-denied* 0)
  (setq *soc-ns* 0)
  (w32 #x7C010000 #xCAFEBABE)
  (check "secure TZRAM write/read succeeds" (soc-read32 #x7C010000) #xCAFEBABE)
  (setq *soc-ns* 1)
  (check "non-secure TZRAM read returns 0 (RAZ)" (soc-read32 #x7C010000) 0)
  (w32 #x7C010000 #xDEADBEEF)
  (check "non-secure TZRAM accesses increment denied counter by 2" *soc-tzram-denied* 2)
  (setq *soc-ns* 0)
  (check "non-secure TZRAM write ignored (original value preserved)" (soc-read32 #x7C010000) #xCAFEBABE)
  (check "TZRAM test unmapped count is 0" *soc-unmapped* 0))

(defun test-rtc-alarm-irq ()
  (soc-reset)
  (check "RTC registers zero at reset"
         (list (soc-read32 #x7000E000) (soc-read32 #x7000E008)
               (soc-read32 #x7000E010) (soc-read32 #x7000E014)
               (soc-read32 #x7000E028) (soc-read32 #x7000E02C))
         '(0 0 0 0 0 0))
  ;; Set alarm at 5s and enable SEC_ALARM0 (bit 0)
  (w32 #x7000E014 5)
  (w32 #x7000E028 1)
  (setq *soc-us* 4500000)
  (soc-irqs)
  (check "RTC before alarm: sec=4, ms=500, no IRQ"
         (list (soc-read32 #x7000E008) (soc-read32 #x7000E010)
               (logand (soc-read32 #x7000E02C) 1)
               (ldb (byte 1 2) (soc-read32 #x60004010))
               (ldb (byte 1 2) (soc-read32 #x50041204)))
         '(4 500 0 0 0))
  ;; Advance past 5s
  (setq *soc-us* 5250000)
  (soc-irqs)
  (check "RTC alarm fires: INTR_STATUS, LIC bank 0 bit 2, GIC IRQ 34"
         (list (soc-read32 #x7000E008) (soc-read32 #x7000E010)
               (logand (soc-read32 #x7000E02C) 1)
               (ldb (byte 1 2) (soc-read32 #x60004010))
               (ldb (byte 1 2) (soc-read32 #x50041204)))
         '(5 250 1 1 1))
  ;; W1C clears INTR_STATUS and deasserts LIC/GIC lines
  (w32 #x7000E02C 1)
  (check "RTC W1C clears INTR_STATUS, LIC bank 0 bit 2, GIC IRQ 34"
         (list (logand (soc-read32 #x7000E02C) 1)
               (ldb (byte 1 2) (soc-read32 #x60004010))
               (ldb (byte 1 2) (soc-read32 #x50041204)))
         '(0 0 0))
  (check "RTC test unmapped count is 0" *soc-unmapped* 0))

(defun test-pmc-main-rst ()
  (soc-reset)
  (check "PMC reset request latch zero at reset" *soc-pmc-reset-req* 0)
  (w32 #x7000E400 #x10)
  (check "PMC_CNTRL bit 4 (MAIN_RST) sets reset request latch" *soc-pmc-reset-req* 1)
  (check "PMC test unmapped count is 0" *soc-unmapped* 0))

(test-tzram-ns)
(test-rtc-alarm-irq)
(test-pmc-main-rst)
(format t "nx_ccplex_tz: all passed~%")
