;;;; starlet_lle_batch31.lisp - Wii LLE Batch 31: level-sensitive HW_ARMIRQFLAG re-assertion
;;;; for EHCI/OHCI0/OHCI1/SD0/SD1/GPIOB, plus subword W1C/W1S/HCRESET/HCR safety on
;;;; USB EHCI, OHCI0/OHCI1, and SDHC0/SDHC1 MMIO registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. Level-sensitive HW_ARMIRQFLAG (#x0D800038) W1C re-assertion for EHCI, OHCI0, OHCI1, SD0, SD1, GPIOB.
(arm-bus-write32 #x0D800038 #xFFFFFFFF)
(arm-bus-write32 #x0D80003C (logior sys.gc::+hw-irq-ehci+
                                    sys.gc::+hw-irq-ohci0+
                                    sys.gc::+hw-irq-ohci1+
                                    sys.gc::+hw-irq-sd0+
                                    sys.gc::+hw-irq-sd1+
                                    sys.gc::+hw-irq-gpio+))
(arm-bus-write32 #x0D800040 #x00000000)

(setq sys.gc::*hw-ehci-sts* #x01)
(arm-bus-write32 #x0D040018 #x01)               ; EHCI USBINTR
(setf (aref sys.gc::*hw-ohci-intsts* 0) #x04)
(arm-bus-write32 #x0D050010 #x80000004)         ; OHCI0 HcInterruptEnable (MIE | bit 2)
(setf (aref sys.gc::*hw-ohci-intsts* 1) #x08)
(arm-bus-write32 #x0D060010 #x80000008)         ; OHCI1 HcInterruptEnable (MIE | bit 3)
(setf (aref sys.gc::*hw-sdhc* 11) #x01)
(arm-bus-write32 #x0D070034 #x01)               ; SD0 INT_STATUS_EN
(arm-bus-write32 #x0D070038 #x01)               ; SD0 INT_SIGNAL_EN
(setf (aref sys.gc::*hw-sdhc* 27) #x02)
(arm-bus-write32 #x0D080034 #x02)               ; SD1 INT_STATUS_EN
(arm-bus-write32 #x0D080038 #x02)               ; SD1 INT_SIGNAL_EN
(setf (aref sys.gc::*hw-gpio* 4) #x04)
(arm-bus-write32 #x0D8000D4 #x04)               ; HW_GPIOB_INTMASK

(let ((f0 (arm-bus-read32 #x0D800038))
      (l0 (arm-irq-line *starlet*)))
  ;; W1C all bits in HW_ARMIRQFLAG while sources remain asserted: all 6 must re-assert.
  (arm-bus-write32 #x0D800038 #xFFFFFFFF)
  (let ((f1 (arm-bus-read32 #x0D800038))
        (l1 (arm-irq-line *starlet*)))
    ;; Clear each peripheral source and verify HW_ARMIRQFLAG and IRQ line de-assert.
    (arm-bus-write32 #x0D040014 #x01)
    (arm-bus-write32 #x0D05000C #x04)
    (arm-bus-write32 #x0D06000C #x08)
    (arm-bus-write32 #x0D070030 #x01)
    (arm-bus-write32 #x0D080030 #x02)
    (arm-bus-write32 #x0D8000D0 #x04)
    (format t "level-irq: f0 ~8,'0X/~D f1 ~8,'0X/~D f2 ~8,'0X/~D~%"
            f0 l0 f1 l1
            (arm-bus-read32 #x0D800038)
            (arm-irq-line *starlet*))))

;; 2. Subword W1C/W1S safety on EHCI USBSTS, OHCI0 HcInterruptStatus/Enable/Disable, and SDHC0/1 INT_STATUS.
(setq sys.gc::*hw-ehci-sts* #x05)
(arm-bus-write8 #x0D040015 #x00)                ; byte 1 write must not clear USBSTS bits 0/2
(let ((e1 (arm-bus-read32 #x0D040014)))
  (arm-bus-write8 #x0D040014 #x01)              ; byte 0 write clears bit 0 only
  (let ((e2 (arm-bus-read32 #x0D040014)))
    (setf (aref sys.gc::*hw-ohci-intsts* 0) #x00010004)
    (arm-bus-write8 #x0D05000C #x04)            ; clears bit 2, preserves bit 16
    (let ((o-sts (arm-bus-read32 #x0D05000C)))
      (arm-bus-write32 #x0D050014 #xFFFFFFFF)    ; clear all OHCI0 enables
      (arm-bus-write8  #x0D050013 #x80)         ; W1S MIE (bit 31)
      (arm-bus-write8  #x0D050010 #x06)         ; W1S bits 1..2
      (let ((o-en1 (arm-bus-read32 #x0D050010)))
        (arm-bus-write8 #x0D050014 #x02)        ; W1C disable bit 1 only
        (let ((o-en2 (arm-bus-read32 #x0D050010)))
          (setf (aref sys.gc::*hw-sdhc* 11) #x00010003)
          (arm-bus-write8  #x0D070030 #x01)     ; SD0 clears bit 0 only
          (let ((s0a (arm-bus-read32 #x0D070030)))
            (arm-bus-write16 #x0D070032 #x0001) ; SD0 clears bit 16 only
            (setf (aref sys.gc::*hw-sdhc* 27) #x00020005)
            (arm-bus-write8  #x0D080030 #x04)   ; SD1 clears bit 2 only
            (format t "subword-w1cs: e1 ~8,'0X e2 ~8,'0X osts ~8,'0X oen ~8,'0X/~8,'0X s0 ~8,'0X/~8,'0X s1 ~8,'0X~%"
                    e1 e2 o-sts o-en1 o-en2 s0a
                    (arm-bus-read32 #x0D070030)
                    (arm-bus-read32 #x0D080030))))))))

;; 3. Subword RMW safety on EHCI USBCMD (HCRESET bit 1) and OHCI0/1 HcCommandStatus (HCR bit 0).
(arm-bus-write32 #x0D040010 #x00000001)         ; EHCI USBCMD.RS = 1
(setq sys.gc::*hw-ehci-sts* #x04)
(arm-bus-write8  #x0D040011 #x02)               ; byte 1 write must NOT trigger HCRESET
(arm-bus-write32 #x0D050004 #x00000080)         ; OHCI0 HcControl
(arm-bus-write32 #x0D050008 #x00000002)         ; OHCI0 HcCommandStatus.CLF = 1
(arm-bus-write8  #x0D050009 #x01)               ; byte 1 write must NOT trigger HCR
(arm-bus-write32 #x0D060004 #x00000040)         ; OHCI1 HcControl
(arm-bus-write32 #x0D060008 #x00000004)         ; OHCI1 HcCommandStatus.BLF = 1
(arm-bus-write8  #x0D060009 #x02)               ; byte 1 write must NOT trigger HCR
(format t "subword-rst: ehci ~8,'0X/~8,'0X o0 ~8,'0X/~8,'0X o1 ~8,'0X/~8,'0X~%"
        (arm-bus-read32 #x0D040010)
        (arm-bus-read32 #x0D040014)
        (arm-bus-read32 #x0D050008)
        (arm-bus-read32 #x0D050004)
        (arm-bus-read32 #x0D060008)
        (arm-bus-read32 #x0D060004))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)