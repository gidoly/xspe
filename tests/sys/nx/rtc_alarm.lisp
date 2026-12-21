;;;; rtc_alarm.lisp - tests of T210 RTC shadow seconds, BUSY RO, alarms 0/1/ms, W1C and SPI 2 IRQ (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +rtc+ #x7000E000)

(defun w32 (pa v) (soc-write32 pa v +all+))

(defun irq-state ()
  (list (soc-read32 (+ +rtc+ #x2C))
        (ldb (byte 1 2) (soc-read32 #x60004010))
        (ldb (byte 1 2) (soc-read32 #x50041204))))

(defun test-rtc-defaults-and-ro ()
  (soc-reset)
  (check "RTC reset defaults"
         (list (soc-read32 (+ +rtc+ #x00))
               (soc-read32 (+ +rtc+ #x04))
               (soc-read32 (+ +rtc+ #x08))
               (soc-read32 (+ +rtc+ #x0C))
               (soc-read32 (+ +rtc+ #x10))
               (soc-read32 (+ +rtc+ #x14))
               (soc-read32 (+ +rtc+ #x18))
               (soc-read32 (+ +rtc+ #x1C))
               (soc-read32 (+ +rtc+ #x28))
               (soc-read32 (+ +rtc+ #x2C)))
         '(0 0 0 0 0 0 0 0 0 0))
  (w32 (+ +rtc+ #x04) #xFFFFFFFF)
  (check "RTC_BUSY (04h) stays 0 (RO)"
         (soc-read32 (+ +rtc+ #x04))
         0))

(defun test-rtc-shadow-seconds ()
  (soc-reset)
  (setq *soc-us* 3400000)
  (check "RTC_SHADOW_SECONDS (0Ch) stays 0 before ms read"
         (soc-read32 (+ +rtc+ #x0C))
         0)
  (check "reading ms (08h) returns 400 and latches seconds into SHADOW_SECONDS (0Ch)"
         (list (soc-read32 (+ +rtc+ #x08))
               (soc-read32 (+ +rtc+ #x0C)))
         '(400 3))
  (w32 (+ +rtc+ #x0C) #x12345678)
  (check "RTC_SHADOW_SECONDS (0Ch) ignores writes (RO)"
         (soc-read32 (+ +rtc+ #x0C))
         3)
  (setq *soc-us* 7800000)
  (check "RTC_SHADOW_SECONDS stays latched until next ms read"
         (list (soc-read32 (+ +rtc+ #x0C))
               (soc-read32 (+ +rtc+ #x08))
               (soc-read32 (+ +rtc+ #x0C)))
         '(3 800 7)))

(defun test-rtc-sec-alarm0-and-mask ()
  (soc-reset)
  (w32 (+ +rtc+ #x14) 5)
  (setq *soc-us* 5100000)
  (soc-irqs)
  (check "SEC_ALARM0 (14h) latches bit 0 while masked (no LIC/GIC IRQ)"
         (irq-state)
         '(1 0 0))
  (w32 (+ +rtc+ #x28) 1)
  (check "unmasking SEC_ALARM0 raises LIC IRQ 2 and GIC SPI 2 (IRQ 34)"
         (irq-state)
         '(1 1 1))
  (w32 (+ +rtc+ #x2C) 1)
  (check "W1C clears SEC_ALARM0 and deasserts LIC/GIC"
         (irq-state)
         '(0 0 0)))

(defun test-rtc-alarm1-and-ms-alarm0 ()
  (soc-reset)
  (w32 (+ +rtc+ #x18) 8)
  (w32 (+ +rtc+ #x1C) 2500)
  (w32 (+ +rtc+ #x28) #x6)
  (setq *soc-us* 2400000)
  (soc-irqs)
  (check "before MSEC_ALARM0 and SEC_ALARM1: no IRQ"
         (irq-state)
         '(0 0 0))
  (setq *soc-us* 2600000)
  (soc-irqs)
  (check "MSEC_ALARM0 (1Ch) sets bit 2 and raises LIC/GIC"
         (irq-state)
         '(4 1 1))
  (w32 (+ +rtc+ #x2C) 4)
  (check "W1C clears MSEC_ALARM0 and deasserts LIC/GIC"
         (irq-state)
         '(0 0 0))
  (setq *soc-us* 8100000)
  (soc-irqs)
  (check "SEC_ALARM1 (18h) sets bit 1 and raises LIC/GIC"
         (irq-state)
         '(2 1 1))
  (w32 (+ +rtc+ #x2C) 2)
  (check "W1C clears SEC_ALARM1 and deasserts LIC/GIC"
         (irq-state)
         '(0 0 0)))

(defun test-rtc-multi-alarm-w1c ()
  (soc-reset)
  (w32 (+ +rtc+ #x14) 4)
  (w32 (+ +rtc+ #x18) 6)
  (w32 (+ +rtc+ #x28) #x3)
  (setq *soc-us* 6000000)
  (soc-irqs)
  (check "both SEC_ALARM0 and SEC_ALARM1 pending raises LIC/GIC"
         (irq-state)
         '(3 1 1))
  (w32 (+ +rtc+ #x2C) 1)
  (check "W1C bit 0 leaves SEC_ALARM1 pending and LIC/GIC asserted"
         (irq-state)
         '(2 1 1))
  (w32 (+ +rtc+ #x2C) 2)
  (check "W1C bit 1 clears remaining alarm and deasserts LIC/GIC"
         (irq-state)
         '(0 0 0))
  (soc-reset)
  (check "soc-reset clears alarms, mask, status, shadow, and IRQ lines"
         (list (soc-read32 (+ +rtc+ #x0C))
               (soc-read32 (+ +rtc+ #x14))
               (soc-read32 (+ +rtc+ #x18))
               (soc-read32 (+ +rtc+ #x1C))
               (soc-read32 (+ +rtc+ #x28))
               (soc-read32 (+ +rtc+ #x2C))
               (ldb (byte 1 2) (soc-read32 #x60004010))
               (ldb (byte 1 2) (soc-read32 #x50041204)))
         '(0 0 0 0 0 0 0 0))
  (check "zero unmapped accesses" *soc-unmapped* 0))

(test-rtc-defaults-and-ro)
(test-rtc-shadow-seconds)
(test-rtc-sec-alarm0-and-mask)
(test-rtc-alarm1-and-ms-alarm0)
(test-rtc-multi-alarm-w1c)
(format t "nx_rtc_alarm: all passed~%")
