;;;; sdio_hid_gpio_i2c_gpu.lisp - Unit tests for 3DS LLE ARM11 SDIO2/CMD5/52/53,
;;;;                              HID/GPIO/TMIO/PICA200 subword lanes, I2C combined lanes,
;;;;                              and extended MCU registers (Batch 12).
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

(defun sdio-send-cmd (base arm9-p cmd arg)
  (declare (type u32 base cmd arg) (type u8 arm9-p))
  (lle-write16 arm9-p (+ base #x04) (logand arg #xFFFF))
  (lle-write16 arm9-p (+ base #x06) (logand (ash arg -16) #xFFFF))
  (lle-write16 arm9-p (+ base #x00) cmd)
  (logior (lle-read16 arm9-p (+ base #x0C))
          (ash (lle-read16 arm9-p (+ base #x0E)) 16)))

(defun test-arm11-sdio2-and-protocol ()
  (lle-reset)
  ;; Enable ARM11 GIC distributor, CPU interface, and SPI #x4C (word 2, bit 12) -> CPU 0
  (lle-write32 0 #x17E01000 1)
  (lle-write32 0 #x17E01108 #x00001000)
  (lle-write32 0 #x17E0184C #x00000001)
  (lle-write32 0 #x17E00104 #xF0)
  (lle-write32 0 #x17E00100 1)

  ;; ARM9 must not see ARM11 SDIO2 (#x10122000)
  (check-eq 1 (lle-read16 1 #x1012201C) 0)

  ;; Unmask CMD_RESP_END (bit 0) and DATA_END (bit 2) on ARM11 SDIO2
  (lle-write16 0 #x10122020 #xFFFA)
  (check-eq 2 (gic-irq *gic* 0) 0)

  ;; CMD5 (IO_SEND_OP_COND) -> R4 OCR (#x90FF8000) and asserts SPI #x4C
  (check-eq 3 (sdio-send-cmd #x10122000 0 5 0) #x90FF8000)
  (check-eq 4 (gic-irq *gic* 0) 1)
  ;; Clear STAT0 bit 0 -> SPI #x4C de-asserts
  (lle-write16 0 #x1012201C #xFFFE)
  (check-eq 5 (gic-irq *gic* 0) 0)

  ;; CMD52 read CCCR reg #x00 (revision) and #x08 (card capability)
  (check-eq 6 (sdio-send-cmd #x10122000 0 52 (ash #x00 9)) #x00001023)
  (check-eq 7 (sdio-send-cmd #x10122000 0 52 (ash #x08 9)) #x00001017)

  ;; CMD52 write CCCR #x02 (I/O Enable = #x02, RAW=1) -> #x03 (I/O Ready) mirrors #x02
  (check-eq 8 (sdio-send-cmd #x10122000 0 52 (logior #x88000000 (ash #x02 9) #x02)) #x00001002)
  (check-eq 9 (sdio-send-cmd #x10122000 0 52 (ash #x03 9)) #x00001002)

  ;; CMD52 write/read Function 1 reg #x10 on SDIO2; verify ARM9 TMIO1 (#x10007000) is isolated
  (check-eq 10 (sdio-send-cmd #x10122000 0 52 (logior #x90000000 (ash #x10 9) #xA5)) #x000010A5)
  (check-eq 11 (sdio-send-cmd #x10122000 0 52 (logior #x10000000 (ash #x10 9))) #x000010A5)
  (check-eq 12 (sdio-send-cmd #x10007000 1 52 (logior #x10000000 (ash #x10 9))) #x00001000)

  ;; CMD53 incrementing write (RW=1, FN=1, BLK=0, OP=1, addr=#x20, cnt=4) via 16-bit FIFO #x30
  (lle-write16 0 #x1012201C #xFFFA) ; clear CMD_RESP_END + DATA_END
  (check-eq 13 (sdio-send-cmd #x10122000 0 53 (logior #x94000000 (ash #x20 9) 4)) #x00001000)
  (lle-write16 0 #x1012201C #xFFFE) ; clear CMD_RESP_END; DATA_END still clear
  (check-eq 14 (logand (lle-read16 0 #x1012201E) #x0200) #x0200) ; TXRQ set
  (lle-write16 0 #x10122030 #x2211)
  (lle-write16 0 #x10122030 #x4433)
  (check-eq 15 (logand (lle-read16 0 #x1012201C) #x0004) #x0004) ; DATA_END set
  (check-eq 16 (gic-irq *gic* 0) 1)

  ;; CMD53 incrementing read (RW=0, FN=1, BLK=0, OP=1, addr=#x20, cnt=4) via 32-bit FIFO #x10C
  (lle-write16 0 #x1012201C #xFFFA)
  (check-eq 17 (sdio-send-cmd #x10122000 0 53 (logior #x14000000 (ash #x20 9) 4)) #x00001000)
  (check-eq 18 (logand (lle-read16 0 #x1012201E) #x0100) #x0100) ; RXRDY set
  (check-eq 19 (lle-read32 0 #x1012210C) #x44332211)
  (check-eq 20 (logand (lle-read16 0 #x1012201C) #x0004) #x0004) ; DATA_END set

  ;; CMD53 fixed-address write (RW=1, FN=1, BLK=0, OP=0, addr=#x30, cnt=2)
  (sdio-send-cmd #x10122000 0 53 (logior #x90000000 (ash #x30 9) 2))
  (lle-write16 0 #x10122030 #x9955)
  (check-eq 21 (sdio-send-cmd #x10122000 0 52 (logior #x10000000 (ash #x30 9))) #x00001099)
  (check-eq 22 (sdio-send-cmd #x10122000 0 52 (logior #x10000000 (ash #x31 9))) #x00001000)

  ;; CCCR I/O Abort RES bit (#x06 <- #x08) resets Function 0/1 register windows
  (sdio-send-cmd #x10122000 0 52 (logior #x80000000 (ash #x06 9) #x08))
  (check-eq 23 (sdio-send-cmd #x10122000 0 52 (ash #x02 9)) #x00001000)
  (check-eq 24 (sdio-send-cmd #x10122000 0 52 (logior #x10000000 (ash #x10 9))) #x00001000)

  ;; TMIO 8-bit subword lane R/W on SD_ARG0 (#x04/#x05) and SD_DATA32_BLKLEN (#x104/#x105)
  (lle-write16 0 #x10122004 #x1234)
  (check-eq 25 (lle-read8 0 #x10122004) #x34)
  (check-eq 26 (lle-read8 0 #x10122005) #x12)
  (lle-write8 0 #x10122005 #xAB)
  (check-eq 27 (lle-read16 0 #x10122004) #xAB34)
  (lle-write8 0 #x10122104 #x80)
  (lle-write8 0 #x10122105 #x01)
  (check-eq 28 (lle-read16 0 #x10122104) #x0180)
  (check-eq 29 (lle-read8 0 #x10122105) #x01)
  nil)

(defun test-hid-and-gpio-subword ()
  (lle-reset)
  ;; HID_PAD active-low buttons: press bits 0 and 10 (#x0401) -> #x0BFE
  (hid-set-buttons #x0401)
  (check-eq 40 (lle-read8 0 #x10146000) #xFE)
  (check-eq 41 (lle-read8 0 #x10146001) #x0B)
  ;; HID_PADIRQ byte-lane writes preserve the other byte
  (lle-write8 0 #x10146002 #x01)
  (check-eq 42 (lle-read16 0 #x10146002) #x0001)
  (lle-write8 0 #x10146003 #x44) ; EN (bit 14) + bit 10
  (check-eq 43 (lle-read16 0 #x10146002) #x4401)
  (check-eq 44 (lle-read8 0 #x10146003) #x44)
  (check-eq 45 (lle-read32 0 #x10146000) #x44010BFE)
  ;; RO write to HID_PAD does not alter HID_PAD or HID_PADIRQ
  (lle-write16 0 #x10146000 #x0000)
  (check-eq 46 (lle-read32 0 #x10146000) #x44010BFE)

  ;; GPIO 8-bit/16-bit/32-bit lane R/W
  (lle-write16 0 #x10147010 #x1234)
  (check-eq 47 (lle-read8 0 #x10147010) #x34)
  (check-eq 48 (lle-read8 0 #x10147011) #x12)
  (lle-write8 0 #x10147011 #xAB)
  (check-eq 49 (lle-read16 0 #x10147010) #xAB34)
  (lle-write8 0 #x10147010 #xCD)
  (check-eq 50 (lle-read16 0 #x10147010) #xABCD)
  (lle-write32 0 #x10147020 #x55AA1357)
  (check-eq 51 (lle-read32 0 #x10147020) #x55AA1357)
  (check-eq 52 (lle-read8 0 #x10147023) #x55)
  nil)

(defun mcu-write-16 (reg val)
  "Write MCU register via 16-bit combined DATA|CNT writes to I2C1 (#x10144000)."
  (declare (type u8 reg val))
  (lle-write16 0 #x10144000 (logior (ash #x4A 1) (ash #x82 8)))
  (lle-write16 0 #x10144000 (logior reg (ash #x80 8)))
  (lle-write16 0 #x10144000 (logior val (ash #x81 8)))
  nil)

(defun mcu-read-16 (reg)
  "Read MCU register via 16-bit combined DATA|CNT writes to I2C1 (#x10144000)."
  (declare (type u8 reg))
  (lle-write16 0 #x10144000 (logior (ash #x4A 1) (ash #x82 8)))
  (lle-write16 0 #x10144000 (logior reg (ash #x80 8)))
  (lle-write16 0 #x10144000 (logior (logior (ash #x4A 1) 1) (ash #x82 8)))
  (lle-write8 0 #x10144001 #xA1)
  (lle-read8 0 #x10144000))

(defun test-i2c-combined-lanes-and-mcu-ext ()
  (lle-reset)
  ;; Verify 32-bit I2C read/write combines DATA + CNT + CNTEX
  (lle-write32 0 #x10144000 (logior (ash #x4A 1) (ash #x82 8) (ash #x1234 16)))
  (let ((w (lle-read32 0 #x10144000)))
    (declare (type u32 w))
    (check-eq 60 (logand w #xFF) #x94)
    (check-eq 61 (logand (ash w -8) #x90) #x10) ; BUSY=0, ACK=1
    (check-eq 62 (logand (ash w -16) #xFFFF) #x1234))
  (lle-write8 0 #x10144001 #x81) ; stop

  ;; Extended MCU RO telemetry defaults
  (check-eq 63 (mcu-read-16 #x0A) #x19) ; PCB temp
  (check-eq 64 (mcu-read-16 #x0C) #x00) ; battery % frac
  (check-eq 65 (mcu-read-16 #x0D) #x26) ; battery voltage

  ;; Extended MCU R/W registers via 16-bit combined I2C transfers
  (mcu-write-16 #x08 #x7F) ; 3D slider
  (mcu-write-16 #x20 #x04) ; power/reboot ctrl
  (mcu-write-16 #x28 #x55) ; LCD backlight
  (mcu-write-16 #x2D #xA1) ; RGB notification LED
  (mcu-write-16 #x7F #x5C) ; MCU free RAM
  (check-eq 66 (mcu-read-16 #x08) #x7F)
  (check-eq 67 (mcu-read-16 #x20) #x04)
  (check-eq 68 (mcu-read-16 #x28) #x55)
  (check-eq 69 (mcu-read-16 #x2D) #xA1)
  (check-eq 70 (mcu-read-16 #x7F) #x5C)
  nil)

(defun test-pica200-gpu-subword ()
  (lle-reset)
  ;; Non-PDC PICA200/GPU MMIO register (#x10400010 = fill0 start PA) subword lanes
  (lle-write32 0 #x10400010 #x11223344)
  (check-eq 80 (lle-read8 0 #x10400010) #x44)
  (check-eq 81 (lle-read8 0 #x10400011) #x33)
  (check-eq 82 (lle-read8 0 #x10400012) #x22)
  (check-eq 83 (lle-read8 0 #x10400013) #x11)
  (check-eq 84 (lle-read16 0 #x10400010) #x3344)
  (check-eq 85 (lle-read16 0 #x10400012) #x1122)
  (lle-write8 0 #x10400011 #xAA)
  (check-eq 86 (lle-read32 0 #x10400010) #x1122AA44)
  (lle-write16 0 #x10400012 #xBEEF)
  (check-eq 87 (lle-read32 0 #x10400010) #xBEEFAA44)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-arm11-sdio2-and-protocol)
  (test-hid-and-gpio-subword)
  (test-i2c-combined-lanes-and-mcu-ext)
  (test-pica200-gpu-subword)
  (say 0 "ctr_lle_sdio_hid_gpio_i2c_gpu: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_sdio_hid_gpio_i2c_gpu failed"))
