;;;; starlet_lle_batch28.lisp - Wii LLE Batch 28: Hollywood HW_BOOT0 bit 12 sticky-1 lockout
;;;; & read-only boot0 ROM write-ignore, subword MMIO W1C/W1S safety on HW_IPC_ARMCTRL /
;;;; HW_IPC_PPCCTRL / HW_GPIOB_INTFLAG / HW_GPIO_INTFLAG, and Starlet NAND/SHA IRQ vs FIQ masking.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. HW_BOOT0 bit 12 sticky-1 lockout & boot0 ROM read-only write-ignore (byte/half/word).
(starlet-boot0-write32 #x00 #xCAFEBABE)
(arm-bus-write8 #xFFFF0000 #xAA)
(arm-bus-write16 #xFFFF0000 #xBEEF)
(arm-bus-write32 #xFFFF0000 #xDEADBEEF)
(let ((r0 (arm-bus-read32 #xFFFF0000)))
  (arm-bus-write32 #x0D80018C #x1000) ; set bit 12 (boot0 disable)
  (arm-bus-write32 #x0D80018C #x0000) ; cannot clear bit 12
  (starlet-sram-write32 #x00 #x12345678)
  (format t "boot0-lock: r0 ~8,'0X b0 ~8,'0X s0 ~8,'0X~%"
          r0
          (arm-bus-read32 #x0D80018C)
          (arm-bus-read32 #xFFFF0000)))

;; 2. Subword writes to HW_IPC_ARMCTRL (#x0D80000C) preserve X1/IY1 without clearing X1 or firing Y1/Y2.
(starlet-set-ipc-lle 1)
(arm-bus-write32 #x0D800038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x034 sys.gc::+hw-irq-ipc+)
(sys.gc::hw-write32 #x004 #x11)      ; PPC: IY1=1, X1=1
(arm-bus-write32 #x0D80000C #x10)     ; ARM: IY1=1 (X1 stays latched)
(arm-bus-write32 #x0D800038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(arm-bus-write8 #x0D80000D #x00)      ; byte 1 write must not RMW-clear X1 or re-fire Y1/Y2
(let ((a1 (arm-bus-read32 #x0D80000C))
      (p1 (sys.gc::hw-read32 #x030)))
  (arm-bus-write16 #x0D80000E #x0000) ; upper halfword write must not RMW-clear X1 or re-fire Y1/Y2
  (let ((a2 (arm-bus-read32 #x0D80000C))
        (p2 (sys.gc::hw-read32 #x030)))
    (arm-bus-write8 #x0D80000C #x14)  ; byte 0 write sets Y1 (W1S), keeps IY1=1 and X1=1
    (format t "ipc-subword-arm: a1 ~8,'0X p1 ~8,'0X a2 ~8,'0X p2 ~8,'0X a3 ~8,'0X p3 ~8,'0X~%"
            a1 p1 a2 p2
            (arm-bus-read32 #x0D80000C)
            (sys.gc::hw-read32 #x030))))

;; 3. Subword writes to HW_IPC_PPCCTRL (#x0D800004) preserve Y1/IY1 without clearing Y1 or re-firing X1/X2.
(arm-bus-write32 #x0D80000C #x11)     ; ARM clears X1, keeps IY1=1 (Y1 remains set)
(arm-bus-write32 #x0D800038 #xFFFFFFFF)
(arm-bus-write8 #x0D800005 #x00)      ; byte 1 write must not RMW-clear Y1 or re-fire X1/X2
(let ((c1 (sys.gc::hw-read32 #x004))
      (f1 (arm-bus-read32 #x0D800038)))
  (arm-bus-write16 #x0D800006 #x0000) ; upper halfword write must not RMW-clear Y1 or re-fire X1/X2
  (let ((c2 (sys.gc::hw-read32 #x004))
        (f2 (arm-bus-read32 #x0D800038)))
    (arm-bus-write8 #x0D800004 #x14)  ; byte 0 write clears Y1 (W1C), keeps IY1=1
    (format t "ipc-subword-ppc: c1 ~8,'0X f1 ~8,'0X c2 ~8,'0X f2 ~8,'0X c3 ~8,'0X f3 ~8,'0X~%"
            c1 f1 c2 f2
            (sys.gc::hw-read32 #x004)
            (arm-bus-read32 #x0D800038))))

;; 4. Subword W1C writes to HW_GPIOB_INTFLAG (#x0D8000D0) and HW_GPIO_INTFLAG (#x0D8000F0).
(setf (aref sys.gc::*hw-gpio* 4)  #x00010204
      (aref sys.gc::*hw-gpio* 12) #x00080402)
(arm-bus-write8 #x0D8000D0 #x04)
(let ((b1 (arm-bus-read32 #x0D8000D0)))
  (arm-bus-write16 #x0D8000D2 #x0001)
  (let ((b2 (arm-bus-read32 #x0D8000D0)))
    (arm-bus-write8 #x0D8000F1 #x04)
    (let ((g1 (arm-bus-read32 #x0D8000F0)))
      (arm-bus-write16 #x0D8000F2 #x0008)
      (format t "gpio-w1c-subword: b1 ~8,'0X b2 ~8,'0X g1 ~8,'0X g2 ~8,'0X~%"
              b1 b2 g1 (arm-bus-read32 #x0D8000F0)))))

;; 5. Starlet NAND/SHA IRQ vs FIQ independent masking and subword W1C.
(arm-bus-write32 #x0D800038 #xFFFFFFFF)
(arm-bus-write32 #x0D80003C sys.gc::+hw-irq-nand+) ; IRQ mask = NAND
(arm-bus-write32 #x0D800040 sys.gc::+hw-irq-sha+)  ; FIQ mask = SHA
(arm-bus-write32 #x0D010000 #xC0FF0000)            ; NAND Reset + exec + IRQ enable
(let ((fn (arm-bus-read32 #x0D800038))
      (in (arm-irq-line *starlet*))
      (qn (arm-fiq-line *starlet*)))
  (arm-bus-write32 #x0D030000 #xC0000000)          ; SHA 1-block exec + IRQ enable
  (let ((fns (arm-bus-read32 #x0D800038))
        (ins (arm-irq-line *starlet*))
        (qns (arm-fiq-line *starlet*)))
    (arm-bus-write8 #x0D800038 sys.gc::+hw-irq-nand+) ; clear NAND only
    (let ((fs (arm-bus-read32 #x0D800038))
          (is (arm-irq-line *starlet*))
          (qs (arm-fiq-line *starlet*)))
      (arm-bus-write32 #x0D800038 sys.gc::+hw-irq-sha+) ; clear SHA
      (format t "crypto-irq-fiq: n ~8,'0X/~D/~D ns ~8,'0X/~D/~D s ~8,'0X/~D/~D c ~8,'0X/~D/~D~%"
              fn in qn fns ins qns fs is qs
              (arm-bus-read32 #x0D800038)
              (arm-irq-line *starlet*)
              (arm-fiq-line *starlet*)))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
