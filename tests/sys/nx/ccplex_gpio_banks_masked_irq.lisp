;;;; ccplex_gpio_banks_masked_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying synchronous GIC-400 Group 1 delivery across the remaining 5 Tegra X1
;;;; GPIO interrupt banks (1, 3, 4, 5, 7) and masked GPIO register semantics
;;;; (CNF +0x80, OE +0x90, OUT +0xA0, INT_ENB +0xD0, INT_LVL +0xE0 preserving
;;;; EDGE/DELTA, and masked W1C INT_STA +0xC0):
;;;;   1. Bank 1 (PE0, +0x100): SPI 33 / INTID 65 (GICD_ISENABLER2 bit 1)
;;;;      Also verifies INT_LVL +0xE0 preserves EDGE bit 8 and INT_STA +0xC0
;;;;      ignores writes whose mask bit (15:8) is 0.
;;;;   2. Bank 3 (PM2, +0x300): SPI 35 / INTID 67 (GICD_ISENABLER2 bit 3)
;;;;   3. Bank 4 (PQ1, +0x400): SPI 55 / INTID 87 (GICD_ISENABLER2 bit 23)
;;;;   4. Bank 5 (PU3, +0x500): SPI 87 / INTID 119 (GICD_ISENABLER3 bit 23)
;;;;   5. Bank 7 (PCC0, +0x700): SPI 125 / INTID 157 (GICD_ISENABLER4 bit 29)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+   #xFFFFFFFF)
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +gpio+  #x6000D000)
(defconstant +pmc+   #x7000E400)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)
(defconstant +tzram+ #x7C010000)

;; Tegra GPIO bank 0..7 register offsets (port 0 of each bank)
(defconstant +gpio-sta+     #x40)
(defconstant +gpio-lvl+     #x60)
(defconstant +gpio-m-cnf+   #x80)
(defconstant +gpio-m-oe+    #x90)
(defconstant +gpio-m-out+   #xA0)
(defconstant +gpio-m-clr+   #xC0)
(defconstant +gpio-m-enb+   #xD0)
(defconstant +gpio-m-lvl+   #xE0)

;; T210 GIC-400 INTIDs (32 + SPI)
(defconstant +irq-gpio1+ 65)  ; SPI 33  -> ISENABLER2 bit 1
(defconstant +irq-gpio3+ 67)  ; SPI 35  -> ISENABLER2 bit 3
(defconstant +irq-gpio4+ 87)  ; SPI 55  -> ISENABLER2 bit 23
(defconstant +irq-gpio5+ 119) ; SPI 87  -> ISENABLER3 bit 23
(defconstant +irq-gpio7+ 157) ; SPI 125 -> ISENABLER4 bit 29

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared state & IRQ log)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100)

(defconstant +done-mark+ #xBEEF0071)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))
(defun r32-mmio (pa) (soc-read32 pa))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strw-idx (rt rn rm)
  ;; STR Wt, [Xn, Xm, LSL #2]
  (logior #xB8207800 (ash rm 16) (ash rn 5) rt))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt) (logior #xD518C000 rt))
(defun a64-mov-sp (rt)       (logior #x9100001F (ash rt 5)))
(defun a64-and-imm3ff (rd rn) (logior #x12002400 (ash rn 5) rd))
(defun a64-add-imm (rd rn i) (logior #x11000000 (ash (logand i #xFFF) 10) (ash rn 5) rd))
(defun a64-cmp-imm (rn i)    (logior #x7100001F (ash (logand i #xFFF) 10) (ash rn 5)))
(defun a64-bcond (cond off)  (logior #x54000000 (ash (logand off #x7FFFF) 5) (logand cond #xF)))
(defun a64-b (off)           (logior #x14000000 (logand off #x3FFFFFF)))

(defconstant +insn-nop+     #xD503201F)
(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-daifclr+ #xD50342FF) ; MSR DAIFClr, #2 (unmask IRQ)

(defvar *emit-pc* 0)
(defvar *emit-dram-p* nil)

(defun emit-at (addr dram-p)
  (setq *emit-pc* addr *emit-dram-p* dram-p))

(defun emit (insn)
  (if *emit-dram-p*
      (dev-dma-write32 *emit-pc* insn)
      (w32-mmio *emit-pc* insn))
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base off val)
  (emit-imm32 0 base)
  (emit-imm32 1 val)
  (emit (a64-strw 1 0 off)))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 in Secure EL3 (while SCR_EL3.NS == 0!) before dropping to NS EL1h
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; GICD_CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x088 #xFFFFFFFF) ; IGROUPR2: INTID 64..95   (GPIO1=65, GPIO3=67, GPIO4=87)
  (emit-mmio-w32 +gicd+ #x08C #xFFFFFFFF) ; IGROUPR3: INTID 96..127  (GPIO5=119)
  (emit-mmio-w32 +gicd+ #x090 #xFFFFFFFF) ; IGROUPR4: INTID 128..159 (GPIO7=157)
  (emit-mmio-w32 +gicd+ #x108 #x0080000A) ; ISENABLER2: bits 1 (65), 3 (67), 23 (87)
  (emit-mmio-w32 +gicd+ #x10C #x00800000) ; ISENABLER3: bit 23 (119)
  (emit-mmio-w32 +gicd+ #x110 #x20000000) ; ISENABLER4: bit 29 (157)
  (emit-mmio-w32 +gicd+ #x840 #x01000100) ; ITARGETSR16: bytes 1 (65), 3 (67) -> CPU0
  (emit-mmio-w32 +gicd+ #x854 #x01000000) ; ITARGETSR21: byte 3 (87) -> CPU0
  (emit-mmio-w32 +gicd+ #x874 #x01000000) ; ITARGETSR29: byte 3 (119) -> CPU0
  (emit-mmio-w32 +gicd+ #x89C #x00000100) ; ITARGETSR39: byte 1 (157) -> CPU0
  (emit-mmio-w32 +gicc+ #x004 #x000000FF) ; GICC_PMR = 0xFF
  (emit-mmio-w32 +gicc+ #x000 #x00000003) ; GICC_CTLR: EnableGrp0 | EnableGrp1
  ;; Set HCR_EL2.RW = 1 (bit 31) and SCR_EL3.RW = 1 (bit 10) + NS = 1 (bit 0)
  (emit-imm32 0 #x80000000)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x00000401)
  (emit (a64-msr-scr-el3 0))
  (emit +insn-isb+)
  ;; Drop to NS EL1h at +el1-code+ with DAIF masked
  (emit-imm32 0 #x000003C5)
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-eret+))

(defun emit-gpio-bank-branch (intid bank-off pin-mask ispendr-off shared-off test-unmasked-p)
  (emit (a64-cmp-imm 12 intid))
  (let ((skip *emit-pc*))
    (emit 0)
    (emit-imm32 16 (+ +gpio+ bank-off))
    (emit (a64-ldrw 17 16 +gpio-sta+))
    (emit (a64-strw 17 13 shared-off))
    (when test-unmasked-p
      ;; Save INT_LVL to verify masked +0xE0 preserved EDGE bit 8
      (emit (a64-ldrw 17 16 +gpio-lvl+))
      (emit (a64-strw 17 13 (+ shared-off #x04)))
      ;; Unmasked W1C (mask bits 15:8 = 0, val = pin-mask) must NOT clear INT_STA
      (emit-imm32 19 pin-mask)
      (emit (a64-strw 19 16 +gpio-m-clr+))
      (emit (a64-ldrw 17 16 +gpio-sta+))
      (emit (a64-strw 17 13 (+ shared-off #x08))))
    ;; Masked W1C clears INT_STA and deasserts the bank SPI synchronously
    (emit-imm32 19 (logior (ash pin-mask 8) pin-mask))
    (emit (a64-strw 19 16 +gpio-m-clr+))
    (emit-imm32 18 +gicd+)
    (emit (a64-ldrw 19 18 ispendr-off))
    (emit (a64-strw 19 13 (+ shared-off (if test-unmasked-p #x0C #x04))))
    (let ((after *emit-pc*))
      (dev-dma-write32 skip (a64-bcond 1 (ash (- after skip) -2))))))

(defun emit-vbar-irq-handler ()
  ;; Install branch from VBAR_EL1 + 0x280 (Current EL with SPx, IRQ) -> +0x400
  (emit-at (+ +vbar-base+ #x280) t)
  (emit (a64-b (ash (- #x400 #x280) -2)))
  ;; Handler body at VBAR_EL1 + 0x400
  (emit-at (+ +vbar-base+ #x400) t)
  ;; x10 = GICC, w11 = GICC_IAR, w12 = INTID (bits 9:0)
  (emit-imm32 10 +gicc+)
  (emit (a64-ldrw 11 10 #x0C))
  (emit (a64-and-imm3ff 12 11))
  ;; x13 = +shared+, x14 = +irq-log+
  (emit-imm32 13 +shared+)
  (emit-imm32 14 +irq-log+)
  ;; Log INTID into irq-log[count] and increment count at shared+0x04
  (emit (a64-ldrw 15 13 #x04))
  (emit (a64-strw-idx 12 14 15))
  (emit (a64-add-imm 15 15 1))
  (emit (a64-strw 15 13 #x04))

  (emit-gpio-bank-branch +irq-gpio1+ #x100 #x01 #x208 #x10 t)
  (emit-gpio-bank-branch +irq-gpio3+ #x300 #x04 #x208 #x20 nil)
  (emit-gpio-bank-branch +irq-gpio4+ #x400 #x02 #x208 #x30 nil)
  (emit-gpio-bank-branch +irq-gpio5+ #x500 #x08 #x20C #x40 nil)
  (emit-gpio-bank-branch +irq-gpio7+ #x700 #x01 #x210 #x50 nil)

  ;; GICC_EOIR <- w11, ERET
  (emit (a64-strw 11 10 #x10))
  (emit +insn-eret+))

(defun emit-gpio-bank-trigger (bank-off pin-mask)
  (let ((base (+ +gpio+ bank-off))
        (masked-val (logior (ash pin-mask 8) pin-mask)))
    (emit-mmio-w32 base +gpio-m-cnf+ masked-val)   ; CNF = GPIO
    (emit-mmio-w32 base +gpio-m-oe+  masked-val)   ; OE = output
    (emit-mmio-w32 base +gpio-lvl+   (ash pin-mask 8)) ; EDGE=1, LVL=0
    (emit-mmio-w32 base +gpio-m-lvl+ masked-val)   ; masked LVL=1 (preserves EDGE!)
    (emit-mmio-w32 base +gpio-m-enb+ masked-val)   ; INT_ENB = 1
    (emit-mmio-w32 base +gpio-m-out+ masked-val)   ; OUT 0 -> 1 rising edge
    (emit +insn-nop+)
    (emit +insn-nop+)
    (emit +insn-nop+)))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)
  (emit +insn-daifclr+)

  (emit-gpio-bank-trigger #x100 #x01) ; Bank 1: PE0  -> SPI 33  / INTID 65
  (emit-gpio-bank-trigger #x300 #x04) ; Bank 3: PM2  -> SPI 35  / INTID 67
  (emit-gpio-bank-trigger #x400 #x02) ; Bank 4: PQ1  -> SPI 55  / INTID 87
  (emit-gpio-bank-trigger #x500 #x08) ; Bank 5: PU3  -> SPI 87  / INTID 119
  (emit-gpio-bank-trigger #x700 #x01) ; Bank 7: PCC0 -> SPI 125 / INTID 157

  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit #xD503207F)) ; WFI

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 128) (dev-dma-write32 (+ +shared+ (* i 4)) 0))

  (emit-el3-stub)
  (emit-vbar-irq-handler)
  (emit-el1-program)

  ;; Power on Core 0 and release from reset at TZRAM (Secure EL3)
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((c0 (aref *ccplex* 0)))
    (dotimes (i 3000)
      (declare (ignore i))
      (when (and (= (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)
                 (/= (a64-wait c0) 0))
        (return))
      (ccplex-step)))

  (check "completion marker" (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)
  (check "IRQ count (GPIO banks 1, 3, 4, 5, 7)" (dev-dma-read32 (+ +shared+ #x04)) 5)
  (check "IRQ 0 was GPIO bank 1 (INTID 65)" (dev-dma-read32 (+ +irq-log+ #x00)) +irq-gpio1+)
  (check "IRQ 1 was GPIO bank 3 (INTID 67)" (dev-dma-read32 (+ +irq-log+ #x04)) +irq-gpio3+)
  (check "IRQ 2 was GPIO bank 4 (INTID 87)" (dev-dma-read32 (+ +irq-log+ #x08)) +irq-gpio4+)
  (check "IRQ 3 was GPIO bank 5 (INTID 119)" (dev-dma-read32 (+ +irq-log+ #x0C)) +irq-gpio5+)
  (check "IRQ 4 was GPIO bank 7 (INTID 157)" (dev-dma-read32 (+ +irq-log+ #x10)) +irq-gpio7+)
  (check "GPIO1 INT_STA latched PE0" (dev-dma-read32 (+ +shared+ #x10)) #x01)
  (check "GPIO1 masked INT_LVL preserved EDGE bit 8" (dev-dma-read32 (+ +shared+ #x14)) #x00000101)
  (check "GPIO1 masked INT_STA W1C ignored unmasked write" (dev-dma-read32 (+ +shared+ #x18)) #x01)
  (check "GPIO1 masked W1C cleared ISPENDR2 bit 1 before EOIR"
         (ldb (byte 1 1) (dev-dma-read32 (+ +shared+ #x1C))) 0)
  (check "GPIO3 INT_STA latched PM2" (dev-dma-read32 (+ +shared+ #x20)) #x04)
  (check "GPIO3 masked W1C cleared ISPENDR2 bit 3 before EOIR"
         (ldb (byte 1 3) (dev-dma-read32 (+ +shared+ #x24))) 0)
  (check "GPIO4 INT_STA latched PQ1" (dev-dma-read32 (+ +shared+ #x30)) #x02)
  (check "GPIO4 masked W1C cleared ISPENDR2 bit 23 before EOIR"
         (ldb (byte 1 23) (dev-dma-read32 (+ +shared+ #x34))) 0)
  (check "GPIO5 INT_STA latched PU3" (dev-dma-read32 (+ +shared+ #x40)) #x08)
  (check "GPIO5 masked W1C cleared ISPENDR3 bit 23 before EOIR"
         (ldb (byte 1 23) (dev-dma-read32 (+ +shared+ #x44))) 0)
  (check "GPIO7 INT_STA latched PCC0" (dev-dma-read32 (+ +shared+ #x50)) #x01)
  (check "GPIO7 masked W1C cleared ISPENDR4 bit 29 before EOIR"
         (ldb (byte 1 29) (dev-dma-read32 (+ +shared+ #x54))) 0)
  (check "GPIO dev-irq lines cleared" (dev-irq sys.nx.soc::*gpio*) 0)
  (check "GICD_ISPENDR2/3/4 GPIO bits cleared"
         (list (ldb (byte 1 1) (r32-mmio (+ +gicd+ #x208)))
               (ldb (byte 1 3) (r32-mmio (+ +gicd+ #x208)))
               (ldb (byte 1 23) (r32-mmio (+ +gicd+ #x208)))
               (ldb (byte 1 23) (r32-mmio (+ +gicd+ #x20C)))
               (ldb (byte 1 29) (r32-mmio (+ +gicd+ #x210))))
         '(0 0 0 0 0))
  (check "unmapped MMIO count" *soc-unmapped* 0)
  (format t "nx_ccplex_gpio_banks_masked_irq: all passed~%"))

(run-test)
