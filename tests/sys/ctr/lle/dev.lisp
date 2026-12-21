;;;; dev.lisp - Unit tests for 3DS LLE subsystems (CFG, IRQ9/GIC, PXI, SHA/AES, I2C/RTC, SDMMC, NDMA, DSP, FIRM).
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

(defun test-cfg-and-prng ()
  (check-eq 1 (lle-read16 0 #x10140FFC) 7)
  (check-eq 2 (lle-read32 1 #x10010000) 0)
  (lle-write8 1 #x10000000 1)
  (check-eq 3 (lle-read8 1 #x10000000) 1)
  (let ((r1 (lle-read32 1 #x10011000))
        (r2 (lle-read32 1 #x10011000)))
    (declare (type u32 r1 r2))
    (when (= r1 r2)
      (say 0 "FAIL prng constant")
      (setq *fail* (+ *fail* 1))))
  nil)

(defun test-pxi ()
  ;; Enable both FIFOs with receive-not-empty IRQ on ARM11 (#x53)
  (lle-write32 0 #x1017F000 0) ; noop
  (lle-write32 0 #x17E01000 1) ; GICD_CTLR enable
  (lle-write32 0 #x17E01108 #x00080000) ; enable GIC IRQ 83 (#x53)
  (lle-write32 0 #x17E01850 #x01000000) ; target CPU 0 for #x53
  (lle-write32 0 #x17E00104 #xF0)       ; GICC_PMR
  (lle-write32 0 #x17E00100 1)         ; GICC_CTLR enable
  (lle-write32 1 #x10163004 0)         ; ignored by ARM9
  (lle-write32 0 #x10163004 #x8400)    ; ARM11 PXI_CNT enable + recv IRQ
  (lle-write32 1 #x10008004 #x8000)    ; ARM9 PXI_CNT enable
  (lle-write32 1 #x10008008 #xCAFE1234)
  (check-eq 10 (arm-irq-line *arm11-0*) 1)
  (check-eq 11 (lle-read32 0 #x1016300C) #xCAFE1234)
  ;; Reverse 11 -> 9
  (lle-write32 1 #x10001000 #x4000)    ; ARM9 IRQ_IE bit 14 (PXI recv)
  (lle-write32 1 #x10008004 #x8400)
  (lle-write32 0 #x10163008 #xBEEF5678)
  (check-eq 12 (arm-irq-line *arm9*) 1)
  (check-eq 13 (lle-read32 1 #x1000800C) #xBEEF5678)
  (lle-write32 1 #x10001004 #x4000)    ; W1C clear
  (check-eq 14 (arm-irq-line *arm9*) 0)
  nil)

(defun test-timers ()
  (lle-write32 1 #x10001000 #x0100) ; enable Timer 0 IRQ (bit 8)
  (lle-write16 1 #x10003000 #xFFF0)
  (lle-write16 1 #x10003002 #x00C0) ; enable + IRQ, prescaler 1
  (lle-timer9-tick 20)
  (check-eq 20 (arm-irq-line *arm9*) 1)
  (lle-write32 1 #x10001004 #x0100)
  ;; ARM11 MPCore private timer (PPI 29)
  (lle-write32 0 #x17E01100 #x20000000) ; GICD_ISENABLER0 bit 29
  (lle-write32 0 #x17E00600 8)           ; LOAD=8
  (lle-write32 0 #x17E00608 7)           ; enable + auto-reload + IRQ
  (lle-priv-timer-tick 12)
  (check-eq 21 (lle-read32 0 #x17E0060C) 1)
  (check-eq 22 (arm-irq-line *arm11-0*) 1)
  (lle-write32 0 #x17E0060C 1)
  nil)

(defun test-crypto ()
  ;; SHA-256 of empty 64-byte block (just compression test via SHA0)
  (lle-write32 0 #x10101000 #x00000009) ; init + big-endian out
  (dotimes (i 16) (lle-write32 0 #x10101080 0))
  (check-eq 30 (lle-read32 0 #x10101004) 1)
  (when (= (lle-read32 0 #x10101040) #x6A09E667)
    (say 0 "FAIL sha0 did not compress")
    (setq *fail* (+ *fail* 1)))
  ;; AES-128 ECB encrypt -> decrypt roundtrip via ARM9 FIFO
  (lle-write8 1 #x10009011 4)           ; AES_KEYCNT = slot 4 for KEYFIFO
  (lle-write8 1 #x10009010 4)           ; AES_KEYSEL = slot 4 for cipher
  (dotimes (i 4) (lle-write32 1 #x10009100 (+ #x11223344 i)))
  (lle-write32 1 #x10009000 #x38000000) ; mode 7 = ECB encrypt
  (lle-write32 1 #x10009008 #x01020304)
  (lle-write32 1 #x10009008 #x05060708)
  (lle-write32 1 #x10009008 #x090A0B0C)
  (lle-write32 1 #x10009008 #x0D0E0F10)
  (let ((c0 (lle-read32 1 #x1000900C))
        (c1 (lle-read32 1 #x1000900C))
        (c2 (lle-read32 1 #x1000900C))
        (c3 (lle-read32 1 #x1000900C)))
    (declare (type u32 c0 c1 c2 c3))
    (lle-write32 1 #x10009000 #x30000000) ; mode 6 = ECB decrypt
    (lle-write32 1 #x10009008 c0)
    (lle-write32 1 #x10009008 c1)
    (lle-write32 1 #x10009008 c2)
    (lle-write32 1 #x10009008 c3)
    (check-eq 31 (lle-read32 1 #x1000900C) #x01020304)
    (check-eq 32 (lle-read32 1 #x1000900C) #x05060708)
    (check-eq 33 (lle-read32 1 #x1000900C) #x090A0B0C)
    (check-eq 34 (lle-read32 1 #x1000900C) #x0D0E0F10))
  nil)

(defun test-dsp-and-ndma ()
  ;; NDMA ch0 copies AXI WRAM -> FCRAM
  (lle-write32 0 #x1FF80200 #xA1B2C3D4)
  (lle-write32 1 #x10002004 #x1FF80200) ; SAD
  (lle-write32 1 #x10002008 #x20001000) ; DAD
  (lle-write32 1 #x10002010 1)          ; WCNT = 1 word
  (lle-write32 1 #x1000201C #x80000000) ; Start
  (check-eq 40 (lle-read32 0 #x20001000) #xA1B2C3D4)
  ;; CEVA XpertTeak DSP via APBP PDATA/PCFG + GIC IRQ 74
  (lle-write16 0 #x10103014 #x0000)     ; PMASK allow sem0
  (lle-write16 0 #x10203008 #x0003)     ; halt/reset with auto-inc
  (lle-write16 0 #x10203004 #x0000)     ; PADR=0
  ;; Release DSP reset, then post mailbox reply block and step DSP
  (lle-write16 0 #x10203008 #x0000)
  (setf (aref (ceva-dmem *dsp*) #xF001) #x7788)
  (setf (aref (ceva-dmem *dsp*) #xF002) #x1122)
  (setf (aref (ceva-dmem *dsp*) #xF003) #x3344)
  (setf (aref (ceva-dmem *dsp*) #xF000) #x5A5A)
  (dsp-step-tick 1)
  (check-eq 41 (lle-read16 0 #x10203024) #x7788)
  ;; I2C1 -> MCU (#x4A) -> RTC (MC146818 requires Reg B SET bit 7 to latch time fields)
  (rtc-write *rtc* #xB #x82)
  (rtc-write *rtc* 0 #x25)
  (rtc-write *rtc* #xB #x02)
  (lle-write8 0 #x10144000 (ash #x4A 1))
  (lle-write8 0 #x10144001 #x82) ; start write to #x4A
  (lle-write8 0 #x10144000 #x30)
  (lle-write8 0 #x10144001 #x80) ; MCU reg #x30 (RTC reg 0)
  (lle-write8 0 #x10144000 (logior (ash #x4A 1) 1))
  (lle-write8 0 #x10144001 #x82) ; repeated start read
  (lle-write8 0 #x10144001 #xA0) ; read byte (DIR_READ + ENABLE)
  (check-eq 42 (lle-read8 0 #x10144000) #x25)
  nil)

(defun run-dev-tests ()
  (lle-reset)
  (setq *fail* 0)
  (test-cfg-and-prng)
  (test-pxi)
  (test-timers)
  (test-crypto)
  (test-dsp-and-ndma)
  (say 0 "ctr_lle_dev: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-dev-tests) 0)
  (error "ctr_lle_dev failed"))
