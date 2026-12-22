;;;; hid_i2c_mcu.lisp - Unit tests for ARM11 HID_PAD, I2C buses 0/1/2 + MCU (#x4A) battery/RTC/power/IRQ, and CODEC/touch SPI.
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

(defun enable-gic-spi (irq-id)
  (declare (type u32 irq-id))
  (let ((reg (ash irq-id -5))
        (bit (logand irq-id 31))
        (treg (ash irq-id -2))
        (tshift (* (logand irq-id 3) 8)))
    (declare (type u32 reg bit treg tshift))
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* reg 4)) (ash 1 bit))
    (lle-write32 0 (+ #x17E01800 (* treg 4)) (ash 1 tshift))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1))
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

(defun codec-write-reg (base reg val)
  (declare (type u32 base) (type u8 reg val))
  (lle-write32 0 (+ base #x08) 2)
  (lle-write32 0 (+ base #x00) #x0000A000)
  (lle-write32 0 (+ base #x0C) (logior (ash (logand reg #x7F) 1) (ash val 8)))
  (lle-write32 0 (+ base #x04) 1)
  nil)

(defun codec-read-reg (base reg)
  (declare (type u32 base) (type u8 reg))
  (lle-write32 0 (+ base #x08) 1)
  (lle-write32 0 (+ base #x00) #x0000A000)
  (lle-write32 0 (+ base #x0C) (logior (ash (logand reg #x7F) 1) 1))
  (lle-write32 0 (+ base #x08) 1)
  (lle-write32 0 (+ base #x00) #x00008000)
  (let ((v (logand (lle-read32 0 (+ base #x0C)) #xFF)))
    (declare (type u32 v))
    (lle-write32 0 (+ base #x04) 1)
    v))

(defun test-hid-pad-state ()
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    ;; Active-low default (#x0FFF) on 16-bit and 32-bit reads; read-only
    (check-eq 1 (lle-read16 0 #x10146000) #x0FFF)
    (check-eq 2 (lle-read32 0 #x10146000) #x00000FFF)
    (lle-write16 0 #x10146000 #x0000)
    (check-eq 3 (lle-read16 0 #x10146000) #x0FFF)
    ;; Multi-button press A|B|START|L|X (#x060B) with out-of-range bits ignored
    (hid-set-buttons #xF60B)
    (check-eq 4 (lle-read16 0 #x10146000) #x09F4)
    ;; Release START|L (#x0208) leaving A|B|X (#x0403) pressed
    (hid-clear-buttons #x0208)
    (check-eq 5 (lle-read16 0 #x10146000) #x0BFC)
    ;; Release all -> #x0FFF
    (hid-clear-buttons #xFFFF)
    (check-eq 6 (lle-read16 0 #x10146000) #x0FFF)
    ;; Reset clears held buttons
    (hid-set-buttons #x00C0)
    (check-eq 7 (lle-read16 0 #x10146000) #x0F3F)
    (lle-reset)
    (check-eq 8 (lle-read16 0 #x10146000) #x0FFF)
    (check-eq 9 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun test-i2c-buses-and-mcu-regs ()
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    ;; I2C bus 0 (#x10161000), bus 1 (#x10144000), bus 2 (#x10148000) distinct DATA/CNT
    (lle-write8 0 #x10161000 #x11)
    (lle-write8 0 #x10144000 #x22)
    (lle-write8 0 #x10148000 #x33)
    (check-eq 10 (lle-read8 0 #x10161000) #x11)
    (check-eq 11 (lle-read8 0 #x10144000) #x22)
    (check-eq 12 (lle-read8 0 #x10148000) #x33)
    ;; CNT busy bit 7 auto-clears on read
    (lle-write8 0 #x10161001 #x84)
    (lle-write8 0 #x10148001 #x88)
    (check-eq 13 (lle-read8 0 #x10161001) #x04)
    (check-eq 14 (lle-read8 0 #x10148001) #x08)

    ;; MCU (#x4A) info, battery, volume mirror (#x09 / #x27), shell state (#x0F)
    (check-eq 15 (mcu-i2c-read #x00) #x01)
    (check-eq 16 (mcu-i2c-read #x01) #x00)
    (check-eq 17 (mcu-i2c-read #x0B) #x50)
    (check-eq 18 (mcu-i2c-read #x09) #x3F)
    (mcu-i2c-write #x09 #x24)
    (check-eq 19 (mcu-i2c-read #x27) #x24)
    (setq *mcu-shell-open* 0)
    (check-eq 20 (mcu-i2c-read #x0F) #x00)
    (setq *mcu-shell-open* 1)
    (check-eq 21 (mcu-i2c-read #x0F) #x02)

    ;; Power/LED registers (#x22, #x29..#x2C) with auto-increment multi-byte readback
    (mcu-i2c-write #x22 #x2A)
    (lle-write8 0 #x10144000 (ash #x4A 1))
    (lle-write8 0 #x10144001 #x82)
    (lle-write8 0 #x10144000 #x29)
    (lle-write8 0 #x10144001 #x80)
    (lle-write8 0 #x10144000 #x01)
    (lle-write8 0 #x10144001 #x80)
    (lle-write8 0 #x10144000 #x02)
    (lle-write8 0 #x10144001 #x80)
    (lle-write8 0 #x10144000 #x03)
    (lle-write8 0 #x10144001 #x80)
    (lle-write8 0 #x10144000 #x04)
    (lle-write8 0 #x10144001 #x81)
    (check-eq 22 (mcu-i2c-read #x22) #x2A)
    (check-eq 23 (mcu-i2c-read #x29) #x01)
    (check-eq 24 (mcu-i2c-read #x2A) #x02)
    (check-eq 25 (mcu-i2c-read #x2B) #x03)
    (check-eq 26 (mcu-i2c-read #x2C) #x04)

    ;; RTC registers (#x30..#x36) via MCU I2C1 -> :dev.timer.rtc (MC146818)
    ;; Set bit 7 (SET) in RTC reg B (#x0B) so time registers #x30 (sec) / #x34 (hr) accept BCD writes
    (rtc-write *rtc* #x0B #x82)
    (mcu-i2c-write #x30 #x15)
    (mcu-i2c-write #x31 #x23)
    (mcu-i2c-write #x34 #x12)
    (rtc-write *rtc* #x0B #x02)
    (check-eq 27 (mcu-i2c-read #x30) #x15)
    (check-eq 28 (mcu-i2c-read #x31) #x23)
    (check-eq 29 (mcu-i2c-read #x34) #x12)
    (check-eq 30 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun test-mcu-irq-and-codec-touch-spi ()
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    ;; Enable GIC SPI #x55 (MCU IRQ)
    (enable-gic-spi #x55)
    ;; Mask byte 1 (bit 10 -> #x04 in #x19) and byte 3 (bit 28 -> #x10 in #x1B)
    (mcu-i2c-write #x18 #x00)
    (mcu-i2c-write #x19 #x04)
    (mcu-i2c-write #x1A #x00)
    (mcu-i2c-write #x1B #x10)
    ;; Masked IRQ in byte 1 stays silent
    (mcu-raise-irq #x00000400)
    (check-eq 40 (arm-irq-line *arm11-0*) 0)
    ;; Unmask byte 1 -> GIC SPI #x55 fires
    (mcu-i2c-write #x19 #x00)
    (check-eq 41 (arm-irq-line *arm11-0*) 1)
    (let ((iar (lle-read32 0 #x17E0010C)))
      (declare (type u32 iar))
      (check-eq 42 iar #x55)
      (lle-write32 0 #x17E00110 iar))
    ;; Read #x11 clears status and drops IRQ line
    (check-eq 43 (mcu-i2c-read #x11) #x04)
    (check-eq 44 (arm-irq-line *arm11-0*) 0)
    ;; Masked IRQ in byte 3 stays silent until unmasked, then cleared by W1C
    (mcu-raise-irq #x10000000)
    (check-eq 45 (arm-irq-line *arm11-0*) 0)
    (mcu-i2c-write #x1B #x00)
    (check-eq 46 (arm-irq-line *arm11-0*) 1)
    (mcu-i2c-write #x13 #x10)
    (check-eq 47 (arm-irq-line *arm11-0*) 0)

    ;; CODEC/touch SPI on NSPI bus 0 (#x10160000) + mirror (#x10160800)
    (codec-write-reg #x10160000 #x00 #xFF)
    (check-eq 50 (codec-read-reg #x10160800 #x05) #x12)
    (lle-write8 0 #x10140FFC #x01)
    (check-eq 51 (codec-read-reg #x10160000 #x05) #x11)
    (lle-write8 0 #x10140FFC #x07)

    ;; Touch pen-up vs pen-down + 12-bit BE coordinates (page #x03)
    (setq *codec-touch-x* #x0321 *codec-touch-y* #x0654 *codec-touch-down* 0)
    (codec-write-reg #x10160000 #x00 #x03)
    (check-eq 52 (codec-read-reg #x10160000 #x09) #x00)
    (setq *codec-touch-down* 1)
    (check-eq 53 (codec-read-reg #x10160000 #x09) #x80)
    (check-eq 54 (codec-read-reg #x10160000 #x0E) #x40)
    (check-eq 55 (codec-read-reg #x10160000 #x10) #x03)
    (check-eq 56 (codec-read-reg #x10160000 #x11) #x21)
    (check-eq 57 (codec-read-reg #x10160000 #x12) #x06)
    (check-eq 58 (codec-read-reg #x10160000 #x13) #x54)

    ;; Page #xFB 52-byte burst with pen-down bit 12 cleared
    (setq *codec-cpad-y* #x0234 *codec-cpad-x* #x0567)
    (codec-write-reg #x10160000 #x00 #xFB)
    (lle-write32 0 #x10160008 1)
    (lle-write32 0 #x10160000 #x0000A000)
    (lle-write32 0 #x1016000C #x03)
    (lle-write32 0 #x10160008 52)
    (lle-write32 0 #x10160000 #x00008000)
    (check-eq 59 (lle-read32 0 #x1016000C) #x21032103) ; X0, X1 (pen-down -> 0x0321)
    (lle-read32 0 #x1016000C)                         ; X2, X3
    (check-eq 60 (lle-read32 0 #x1016000C) #x54062103) ; X4, Y0
    (lle-read32 0 #x1016000C)                         ; Y1, Y2
    (lle-read32 0 #x1016000C)                         ; Y3, Y4
    (check-eq 61 (lle-read32 0 #x1016000C) #x34023402) ; C-Pad Y
    (lle-read32 0 #x1016000C)
    (lle-read32 0 #x1016000C)
    (lle-read32 0 #x1016000C)
    (check-eq 62 (lle-read32 0 #x1016000C) #x67056705) ; C-Pad X
    (lle-write32 0 #x10160004 1)
    (check-eq 63 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-hid-pad-state)
  (test-i2c-buses-and-mcu-regs)
  (test-mcu-irq-and-codec-touch-spi)
  (say 0 "ctr_lle_hid_i2c_mcu: " (udec *fail*) " failures")
  (when (/= *fail* 0) (error "ctr_lle_hid_i2c_mcu failed")))

(main)
