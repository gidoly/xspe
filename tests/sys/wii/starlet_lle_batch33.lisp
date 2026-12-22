;;;; starlet_lle_batch33.lisp - Wii LLE Batch 33: level-sensitive HW_PPCIRQFLAG W1C
;;;; re-assertion across IPC/EHCI/OHCI0/OHCI1/SD0/SD1/GPIOB, symmetric LLE
;;;; HW_IPC_PPCCTRL level-triggered doorbell IRQ on late IY1/IY2 enable, and subword
;;;; HW_IPC_PPCCTRL/HW_IPC_ARMCTRL safety under dual-CPU LLE IPC mode.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; 1. Level-sensitive HW_PPCIRQFLAG (#x0D000030) W1C re-assertion across IPC, EHCI, OHCI0, OHCI1, SD0, SD1, GPIOB.
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x034 (logior sys.gc::+hw-irq-ipc+
                                  sys.gc::+hw-irq-ehci+
                                  sys.gc::+hw-irq-ohci0+
                                  sys.gc::+hw-irq-ohci1+
                                  sys.gc::+hw-irq-sd0+
                                  sys.gc::+hw-irq-sd1+
                                  sys.gc::+hw-irq-gpio+))
(sys.gc::hw-write32 #x004 #x10)                  ; PPC IY1 enable
(arm-bus-write32 #x0D80000C #x04)                ; ARM sets Y1
(setq sys.gc::*hw-ehci-sts* #x01)
(arm-bus-write32 #x0D040018 #x01)                ; EHCI USBINTR
(setf (aref sys.gc::*hw-ohci-intsts* 0) #x04)
(arm-bus-write32 #x0D050010 #x80000004)          ; OHCI0 HcInterruptEnable (MIE | bit 2)
(setf (aref sys.gc::*hw-ohci-intsts* 1) #x08)
(arm-bus-write32 #x0D060010 #x80000008)          ; OHCI1 HcInterruptEnable (MIE | bit 3)
(setf (aref sys.gc::*hw-sdhc* 11) #x01)
(arm-bus-write32 #x0D070034 #x01)                ; SD0 INT_STATUS_EN
(arm-bus-write32 #x0D070038 #x01)                ; SD0 INT_SIGNAL_EN
(setf (aref sys.gc::*hw-sdhc* 27) #x02)
(arm-bus-write32 #x0D080034 #x02)                ; SD1 INT_STATUS_EN
(arm-bus-write32 #x0D080038 #x02)                ; SD1 INT_SIGNAL_EN
(setf (aref sys.gc::*hw-gpio* 4) #x04)
(arm-bus-write32 #x0D8000D4 #x04)                ; HW_GPIOB_INTMASK

(let ((f0 (sys.gc::hw-read32 #x030))
      (a0 (if (/= (logand (sys.gc::gc-read32 #x0C003000) sys.gc::+int-acr+) 0) 1 0)))
  ;; W1C all bits in HW_PPCIRQFLAG while sources remain asserted: all 7 must re-assert.
  (sys.gc::hw-write32 #x030 #xFFFFFFFF)
  (let ((f1 (sys.gc::hw-read32 #x030))
        (a1 (if (/= (logand (sys.gc::gc-read32 #x0C003000) sys.gc::+int-acr+) 0) 1 0)))
    ;; Clear each peripheral source and Y1, then W1C HW_PPCIRQFLAG: must stay clear.
    (sys.gc::hw-write32 #x004 #x14)              ; W1C Y1, keep IY1
    (arm-bus-write32 #x0D040014 #x01)
    (arm-bus-write32 #x0D05000C #x04)
    (arm-bus-write32 #x0D06000C #x08)
    (arm-bus-write32 #x0D070030 #x01)
    (arm-bus-write32 #x0D080030 #x02)
    (arm-bus-write32 #x0D8000D0 #x04)
    (sys.gc::hw-write32 #x030 #xFFFFFFFF)
    (format t "ppc-level-irq: f0 ~8,'0X/~D f1 ~8,'0X/~D f2 ~8,'0X/~D~%"
            f0 a0 f1 a1
            (sys.gc::hw-read32 #x030)
            (if (/= (logand (sys.gc::gc-read32 #x0C003000) sys.gc::+int-acr+) 0) 1 0))))

;; 2. Symmetric LLE HW_IPC_PPCCTRL (#x004) level-triggered doorbell IRQ on late IY1/IY2 enable.
(sys.gc::hw-write32 #x034 sys.gc::+hw-irq-ipc+)
(arm-bus-write32 #x0D80003C sys.gc::+hw-irq-ipc+)
(arm-bus-write32 #x0D800040 #x00000000)
(sys.gc::hw-write32 #x004 #x06)                  ; clear Y1/Y2, disable PPC IY1/IY2
(arm-bus-write32 #x0D80000C #x09)                ; clear X1/X2, disable ARM IY1/IY2
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(arm-bus-write32 #x0D800038 #xFFFFFFFF)
;; Starlet latches Y2 while PPC IY2 is disabled.
(arm-bus-write32 #x0D80000C #x02)
(let ((fa (sys.gc::hw-read32 #x030))
      (aa (if (/= (logand (sys.gc::gc-read32 #x0C003000) sys.gc::+int-acr+) 0) 1 0))
      (ca (sys.gc::hw-read32 #x004)))
  ;; Broadway enables IY2 while Y2 is already latched -> must level-assert HW_PPCIRQFLAG.IPC.
  (sys.gc::hw-write32 #x004 #x20)
  (let ((fb (sys.gc::hw-read32 #x030))
        (ab (if (/= (logand (sys.gc::gc-read32 #x0C003000) sys.gc::+int-acr+) 0) 1 0))
        (cb (sys.gc::hw-read32 #x004)))
    ;; Clear Y2 (keep IY2) and W1C HW_PPCIRQFLAG.IPC -> must de-assert.
    (sys.gc::hw-write32 #x004 #x22)
    (sys.gc::hw-write32 #x030 sys.gc::+hw-irq-ipc+)
    (format t "ppc-ipc-lvl: a ~8,'0X/~D/~8,'0X b ~8,'0X/~D/~8,'0X c ~8,'0X/~D/~8,'0X~%"
            fa aa ca fb ab cb
            (sys.gc::hw-read32 #x030)
            (if (/= (logand (sys.gc::gc-read32 #x0C003000) sys.gc::+int-acr+) 0) 1 0)
            (sys.gc::hw-read32 #x004))))

;; 3. Subword HW_IPC_PPCCTRL (#x004) / HW_IPC_ARMCTRL (#x00C) safety under LLE IPC mode.
(sys.gc::hw-write32 #x004 #x31)                  ; X1=1, PPC IY1/IY2=1
(arm-bus-write32 #x0D80000C #x34)                ; Y1=1, ARM IY1/IY2=1
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(arm-bus-write32 #x0D800038 #xFFFFFFFF)
(arm-bus-write8 #x0D800005 #x00)                 ; byte 1 of HW_IPC_PPCCTRL: must preserve IY1/IY2 and X1/Y1
(arm-bus-write8 #x0D80000D #x00)                 ; byte 1 of HW_IPC_ARMCTRL: must preserve IY1/IY2 and X1/Y1
(format t "ipc-subword-lle: ppc ~8,'0X arm ~8,'0X pf ~8,'0X af ~8,'0X~%"
        (sys.gc::hw-read32 #x004)
        (arm-bus-read32 #x0D80000C)
        (sys.gc::hw-read32 #x030)
        (arm-bus-read32 #x0D800038))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
