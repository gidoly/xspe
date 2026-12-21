;;;; mcu_i2c.lisp - Unit tests for 3DS LLE I2C1 MCU (#x4A) registers and GIC SPI #x55.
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

(defun mcu-i2c-read (reg)
  (declare (type u8 reg))
  (lle-write8 0 #x10144000 (ash #x4A 1))
  (lle-write8 0 #x10144001 #x82) ; start write to #x4A
  (lle-write8 0 #x10144000 reg)
  (lle-write8 0 #x10144001 #x80) ; select MCU register
  (lle-write8 0 #x10144000 (logior (ash #x4A 1) 1))
  (lle-write8 0 #x10144001 #x82) ; repeated start read
  (lle-write8 0 #x10144001 #xA1) ; read byte (DIR_READ + ENABLE + STOP)
  (lle-read8 0 #x10144000))

(defun mcu-i2c-write (reg val)
  (declare (type u8 reg val))
  (lle-write8 0 #x10144000 (ash #x4A 1))
  (lle-write8 0 #x10144001 #x82) ; start write to #x4A
  (lle-write8 0 #x10144000 reg)
  (lle-write8 0 #x10144001 #x80) ; select MCU register
  (lle-write8 0 #x10144000 val)
  (lle-write8 0 #x10144001 #x81) ; write byte + STOP
  nil)

(defun test-mcu-info ()
  ;; Firmware major/minor, volume slider default, battery %, shell-open flag
  (check-eq 1 (mcu-i2c-read #x00) #x01)
  (check-eq 2 (mcu-i2c-read #x01) #x00)
  (check-eq 3 (mcu-i2c-read #x09) #x3F)
  (check-eq 4 (mcu-i2c-read #x0B) #x50)
  (check-eq 5 (mcu-i2c-read #x0F) #x02)
  ;; Volume slider R/W
  (mcu-i2c-write #x09 #x2A)
  (check-eq 6 (mcu-i2c-read #x09) #x2A)
  ;; Shell closed clears bit 1 of #x0F
  (setq *mcu-shell-open* 0)
  (check-eq 7 (mcu-i2c-read #x0F) #x00)
  (setq *mcu-shell-open* 1)
  (check-eq 8 (mcu-i2c-read #x0F) #x02)
  nil)

(defun test-mcu-leds-and-lcd ()
  ;; LCD power (#x22) and LED state registers (#x29, #x2A, #x2B, #x2C)
  (mcu-i2c-write #x22 #x28)
  (mcu-i2c-write #x29 #x03)
  (mcu-i2c-write #x2A #x01)
  (mcu-i2c-write #x2B #x02)
  (mcu-i2c-write #x2C #x05)
  (check-eq 10 (mcu-i2c-read #x22) #x28)
  (check-eq 11 (mcu-i2c-read #x29) #x03)
  (check-eq 12 (mcu-i2c-read #x2A) #x01)
  (check-eq 13 (mcu-i2c-read #x2B) #x02)
  (check-eq 14 (mcu-i2c-read #x2C) #x05)
  nil)

(defun test-mcu-irq ()
  ;; Enable GIC distributor, CPU interface, and SPI #x55 (word 2, bit 21) target CPU 0
  (lle-write32 0 #x17E01000 1)
  (lle-write32 0 #x17E01108 #x00200000)
  (lle-write32 0 #x17E01854 #x00000100)
  (lle-write32 0 #x17E00104 #xF0)
  (lle-write32 0 #x17E00100 1)
  ;; Clear mask so all MCU IRQs are enabled; verify initial state is de-asserted
  (mcu-i2c-write #x18 #x00)
  (mcu-i2c-write #x19 #x00)
  (mcu-i2c-write #x1A #x00)
  (mcu-i2c-write #x1B #x00)
  (check-eq 20 (gic-irq *gic* 0) 0)
  (check-eq 21 (arm-irq-line *arm11-0*) 0)
  ;; Raise unmasked MCU IRQ bit 2 (#x00000004) -> GIC SPI #x55 asserts
  (mcu-raise-irq #x00000004)
  (check-eq 22 (gic-irq *gic* 0) 1)
  (check-eq 23 (arm-irq-line *arm11-0*) 1)
  ;; Read #x10 via I2C1 -> returns #x04 and clears status + de-asserts SPI #x55
  (check-eq 24 (mcu-i2c-read #x10) #x04)
  (check-eq 25 (gic-irq *gic* 0) 0)
  (check-eq 26 (arm-irq-line *arm11-0*) 0)
  (check-eq 27 (mcu-i2c-read #x10) #x00)
  ;; Mask bit 3 (#x08) -> raising #x00000008 must NOT assert SPI #x55
  (mcu-i2c-write #x18 #x08)
  (check-eq 28 (mcu-i2c-read #x18) #x08)
  (mcu-raise-irq #x00000008)
  (check-eq 29 (gic-irq *gic* 0) 0)
  (check-eq 30 (arm-irq-line *arm11-0*) 0)
  ;; Unmask bit 3 -> pending IRQ immediately asserts SPI #x55
  (mcu-i2c-write #x18 #x00)
  (check-eq 31 (gic-irq *gic* 0) 1)
  (check-eq 32 (arm-irq-line *arm11-0*) 1)
  ;; Write #x08 to #x10 (W1C) -> clears status and de-asserts SPI #x55
  (mcu-i2c-write #x10 #x08)
  (check-eq 33 (gic-irq *gic* 0) 0)
  (check-eq 34 (arm-irq-line *arm11-0*) 0)
  nil)

(defun run-mcu-i2c-tests ()
  (lle-reset)
  (setq *fail* 0)
  (test-mcu-info)
  (test-mcu-leds-and-lcd)
  (test-mcu-irq)
  (say 0 "ctr_lle_mcu_i2c: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-mcu-i2c-tests) 0)
  (error "ctr_lle_mcu_i2c failed"))
