;;;; ccplex_sysctr1_wdt_gpio6_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying three uncovered Tegra X1 hardware blocks:
;;;;   1. SYSCTR1 (7010_0000h) read-only system counter mirror vs SYSCTR0 (700F_0000h):
;;;;      64-bit value match, ignored guest RO writes, and exact 19.2 MHz tick delta.
;;;;   2. WDT2/WDT3/WDT4 (6000_5140h / 6000_5160h / 6000_5180h) sourced from TMR4/TMR5/TMR0:
;;;;      RO status, IRQ_STS/FIQ_STS/SYS_RST_EN escalation, wrong-unlock rejection, and
;;;;      unlock-pattern (#xC45A) disable semantics.
;;;;   3. GPIO bank 6 (6000_D600h, port Y / PY0) rising-edge masked IRQ delivery via
;;;;      LIC bank 2 bit 25 and GIC-400 Group 1 SPI 89 (INTID 121) into VBAR_EL1+0x280,
;;;;      with masked W1C INT_STA clearing before GICC_EOIR.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+     #xFFFFFFFF)
(defconstant +lic+     #x60004000)
(defconstant +tmr+     #x60005000)
(defconstant +car+     #x60006000)
(defconstant +flow+    #x60007000)
(defconstant +sb+      #x6000C000)
(defconstant +gpio+    #x6000D000)
(defconstant +pmc+     #x7000E400)
(defconstant +sysctr0+ #x700F0000)
(defconstant +sysctr1+ #x70100000)
(defconstant +gicd+    #x50041000)
(defconstant +gicc+    #x50042000)
(defconstant +tzram+   #x7C010000)

;; GPIO bank 6 (PY0..PY3 at +0x600) masked register offsets
(defconstant +gpio6-off+  #x600)
(defconstant +gpio-lvl+   #x60)
(defconstant +gpio-m-cnf+ #x80)
(defconstant +gpio-m-oe+  #x90)
(defconstant +gpio-m-out+ #xA0)
(defconstant +gpio-m-clr+ #xC0)
(defconstant +gpio-m-enb+ #xD0)
(defconstant +gpio-m-lvl+ #xE0)

;; GPIO bank 6: SPI 89 -> GIC INTID 121 (ISENABLER3 bit 25, ITARGETSR30 byte 1, LIC bank 2 bit 25)
(defconstant +irq-gpio6+ 121)

;; WDT2 (+0x140), WDT3 (+0x160), WDT4 (+0x180)
(defconstant +wdt2-off+ #x140)
(defconstant +wdt3-off+ #x160)
(defconstant +wdt4-off+ #x180)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared mailbox)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

(defconstant +done-mark+ #xBEEF0078)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))
(defun r32-mmio (pa) (soc-read32 pa))

;; Minimal AArch64 encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm12)
  (logior #x11000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-mov-sp (rn)       (logior #x91000000 (ash rn 5) 31))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt) (logior #xD518C000 rt))

(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-nop+     #xD503201F)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-daifclr+ #xD50342FF)
(defconstant +insn-wfi+     #xD503207F)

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

(defun emit-save-read (base off shared-off)
  (emit-imm32 0 base)
  (emit (a64-ldrw 1 0 off))
  (emit-imm32 2 +shared+)
  (emit (a64-strw 1 2 shared-off)))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 SPI 89 (GPIO bank 6, INTID 121) in Secure EL3 BEFORE SCR_EL3.NS=1
  (emit-mmio-w32 +gicd+ #x000 3)          ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x08C #x02000000) ; GICD_IGROUPR3 bit 25 -> Group 1
  (emit-mmio-w32 +gicd+ #x10C #x02000000) ; GICD_ISENABLER3 bit 25 -> enable INTID 121
  (emit-mmio-w32 +gicd+ #x878 #x00000100) ; GICD_ITARGETSR30 byte 1 -> CPU 0
  (emit-mmio-w32 +gicc+ #x004 #xFF)       ; GICC_PMR = 0xFF
  (emit-mmio-w32 +gicc+ #x000 3)          ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Drop to NS EL1h in DRAM
  (emit-imm32 0 #x80000000)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x401)
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 5)
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-vbar-irq-handler ()
  (emit-at (+ +vbar-base+ #x280) t)
  ;; Acknowledge IRQ
  (emit-imm32 9 +gicc+)
  (emit (a64-ldrw 10 9 #x00C))            ; w10 = GICC_IAR
  (emit-imm32 11 +shared+)
  (emit (a64-strw 10 11 #x04))            ; shared+0x04 = INTID
  (emit (a64-ldrw 12 11 #x08))
  (emit (a64-addw-imm 12 12 1))
  (emit (a64-strw 12 11 #x08))            ; shared+0x08 = IRQ count
  ;; Sample LIC bank 2 pending (+0x210) and GICD_ISPENDR3 (+0x20C) before clearing
  (emit-imm32 13 (+ +lic+ #x200))
  (emit (a64-ldrw 14 13 #x10))
  (emit (a64-strw 14 11 #x0C))            ; shared+0x0C = LIC bank 2 raw pending
  (emit-imm32 15 +gicd+)
  (emit (a64-ldrw 14 15 #x20C))
  (emit (a64-strw 14 11 #x10))            ; shared+0x10 = ISPENDR3 before clear
  ;; Clear GPIO6 PY0 via masked W1C (+0x6C0)
  (emit-imm32 13 (+ +gpio+ +gpio6-off+))
  (emit-imm32 14 #x0101)
  (emit (a64-strw 14 13 +gpio-m-clr+))
  ;; Sample LIC bank 2 pending and ISPENDR3 after clearing, before EOIR
  (emit-imm32 13 (+ +lic+ #x200))
  (emit (a64-ldrw 14 13 #x10))
  (emit (a64-strw 14 11 #x14))            ; shared+0x14 = LIC bank 2 after clear
  (emit (a64-ldrw 14 15 #x20C))
  (emit (a64-strw 14 11 #x18))            ; shared+0x18 = ISPENDR3 after clear
  ;; Complete IRQ
  (emit (a64-strw 10 9 #x010))            ; GICC_EOIR
  (emit +insn-eret+))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)
  (emit +insn-daifclr+)

  ;; 1. SYSCTR0 / SYSCTR1 read-only mirror verification
  (emit-mmio-w32 +sysctr0+ #x00 1)           ; CNTCR.EN = 1
  (emit-mmio-w32 +sysctr0+ #x08 #x23456780)  ; CNTCV_LO
  (emit-mmio-w32 +sysctr0+ #x0C #x00000001)  ; CNTCV_HI
  (emit-save-read +sysctr1+ #x00 #x20)       ; SYSCTR1 LO before RO write
  (emit-save-read +sysctr1+ #x04 #x24)       ; SYSCTR1 HI before RO write
  (emit-mmio-w32 +sysctr1+ #x00 #xDEAD1111)  ; ignored (RO)
  (emit-mmio-w32 +sysctr1+ #x04 #xDEAD2222)  ; ignored (RO)
  (emit-save-read +sysctr1+ #x00 #x28)       ; SYSCTR1 LO after RO write
  (emit-save-read +sysctr1+ #x04 #x2C)       ; SYSCTR1 HI after RO write
  (emit-save-read +sysctr0+ #x08 #x30)       ; SYSCTR0 LO
  (emit-save-read +sysctr0+ #x0C #x34)       ; SYSCTR0 HI

  ;; 2. Configure & start WDT2 (TMR4, IRQ_EN), WDT3 (TMR5, FIQ_EN), WDT4 (TMR0, SYS_RST_EN)
  (emit-mmio-w32 +tmr+ (+ +wdt2-off+ #x00) #x00001014) ; src=4 (TMR4), per=1, IRQ_EN
  (emit-mmio-w32 +tmr+ (+ +wdt2-off+ #x08) 1)          ; START
  (emit-save-read +tmr+ (+ +wdt2-off+ #x04) #x40)      ; initial WDT2_STATUS
  (emit-mmio-w32 +tmr+ (+ +wdt3-off+ #x00) #x00002015) ; src=5 (TMR5), per=1, FIQ_EN
  (emit-mmio-w32 +tmr+ (+ +wdt3-off+ #x08) 1)          ; START
  (emit-mmio-w32 +tmr+ (+ +wdt4-off+ #x00) #x00004010) ; src=0 (TMR0), per=1, SYS_RST_EN
  (emit-mmio-w32 +tmr+ (+ +wdt4-off+ #x08) 1)          ; START
  ;; Arm TMR4 (+0x58), TMR5 (+0x60), TMR0 (+0x88) periodic 100 us (EN|PER|99)
  (emit-mmio-w32 +tmr+ #x58 #xC0000063)
  (emit-mmio-w32 +tmr+ #x60 #xC0000063)
  (emit-mmio-w32 +tmr+ #x88 #xC0000063)

  ;; 3. Trigger GPIO bank 6 PY0 rising-edge masked IRQ (SPI 89 / INTID 121)
  (let ((g6 (+ +gpio+ +gpio6-off+)))
    (emit-mmio-w32 g6 +gpio-m-cnf+ #x0101)     ; CNF = GPIO
    (emit-mmio-w32 g6 +gpio-m-oe+  #x0101)     ; OE = output
    (emit-mmio-w32 g6 +gpio-lvl+   #x0100)     ; EDGE = 1, LVL = 0
    (emit-mmio-w32 g6 +gpio-m-lvl+ #x0101)     ; masked LVL = 1 (preserves EDGE)
    (emit-mmio-w32 g6 +gpio-m-enb+ #x0101)     ; INT_ENB = 1
    (emit-mmio-w32 g6 +gpio-m-out+ #x0101))    ; OUT 0 -> 1 rising edge
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit +insn-wfi+))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 64) (dev-dma-write32 (+ +shared+ (* i 4)) 0))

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
    (dotimes (i 2000)
      (declare (ignore i))
      (when (and (= (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)
                 (/= (a64-wait c0) 0))
        (return))
      (ccplex-step)))

  (check "completion marker" (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)
  ;; Part 1: SYSCTR1 RO mirror checks
  (check "SYSCTR1 mirrors seeded SYSCTR0 64-bit value"
         (list (dev-dma-read32 (+ +shared+ #x20))
               (dev-dma-read32 (+ +shared+ #x24))
               (dev-dma-read32 (+ +shared+ #x30))
               (dev-dma-read32 (+ +shared+ #x34)))
         '(#x23456780 1 #x23456780 1))
  (check "SYSCTR1 ignores guest RO writes"
         (list (dev-dma-read32 (+ +shared+ #x28))
               (dev-dma-read32 (+ +shared+ #x2C)))
         '(#x23456780 1))
  ;; Part 3: GPIO bank 6 IRQ checks (already fired during Phase 1)
  (check "GPIO6 IRQ count and INTID 121"
         (list (dev-dma-read32 (+ +shared+ #x08))
               (dev-dma-read32 (+ +shared+ #x04)))
         (list 1 +irq-gpio6+))
  (check "LIC bank 2 bit 25 and ISPENDR3 bit 25 asserted before W1C"
         (list (ldb (byte 1 25) (dev-dma-read32 (+ +shared+ #x0C)))
               (ldb (byte 1 25) (dev-dma-read32 (+ +shared+ #x10))))
         '(1 1))
  (check "masked W1C cleared LIC bank 2 bit 25 and ISPENDR3 bit 25 before EOIR"
         (list (ldb (byte 1 25) (dev-dma-read32 (+ +shared+ #x14)))
               (ldb (byte 1 25) (dev-dma-read32 (+ +shared+ #x18))))
         '(0 0))

  ;; Part 2: WDT2/WDT3/WDT4 escalation, RO status, unlock rejection, and disable
  (check "WDT2 initial status armed (per=1, en=1)"
         (dev-dma-read32 (+ +shared+ #x40)) #x0011)
  (soc-advance 100) ; 1st expiry
  (check "WDT2 1st expiry sets EXP=1 and IRQ_STS"
         (r32-mmio (+ +tmr+ +wdt2-off+ #x04)) #x5011)
  (w32-mmio (+ +tmr+ +wdt2-off+ #x04) #xFFFFFFFF)
  (check "WDT2_STATUS is read-only"
         (r32-mmio (+ +tmr+ +wdt2-off+ #x04)) #x5011)
  (w32-mmio (+ +tmr+ +wdt2-off+ #x0C) #xDEAD)
  (w32-mmio (+ +tmr+ +wdt2-off+ #x08) 2)
  (check "WDT2 rejects disable with wrong unlock pattern"
         (r32-mmio (+ +tmr+ +wdt2-off+ #x04)) #x5011)
  (w32-mmio (+ +tmr+ +wdt2-off+ #x0C) #xC45A)
  (w32-mmio (+ +tmr+ +wdt2-off+ #x08) 2)
  (check "WDT2 disabled with #xC45A unlock pattern"
         (r32-mmio (+ +tmr+ +wdt2-off+ #x04)) 0)

  (soc-advance 100) ; 2nd expiry
  (check "WDT3 2nd expiry sets EXP=2 and FIQ_STS"
         (r32-mmio (+ +tmr+ +wdt3-off+ #x04)) #xA011)
  (w32-mmio (+ +tmr+ +wdt3-off+ #x0C) #xC45A)
  (w32-mmio (+ +tmr+ +wdt3-off+ #x08) 2)
  (check "WDT3 disabled with #xC45A unlock pattern"
         (r32-mmio (+ +tmr+ +wdt3-off+ #x04)) 0)

  (soc-advance 100) ; 3rd expiry
  (check "WDT4 3rd expiry reaches EXP=3 without early reset"
         (list (r32-mmio (+ +tmr+ +wdt4-off+ #x04))
               sys.nx.soc::*soc-pmc-reset-req*)
         '(#x3011 0))
  (soc-advance 100) ; 4th expiry -> SYS_RST_EN escalation to PMC reset request
  (check "WDT4 4th expiry asserts PMC reset request (src=1)"
         (list sys.nx.soc::*soc-pmc-reset-req*
               sys.nx.soc::*soc-pmc-reset-src*)
         '(1 1))
  (w32-mmio (+ +tmr+ +wdt4-off+ #x0C) #xC45A)
  (w32-mmio (+ +tmr+ +wdt4-off+ #x08) 2)
  (check "WDT4 disabled with #xC45A unlock pattern"
         (r32-mmio (+ +tmr+ +wdt4-off+ #x04)) 0)

  ;; Verify SYSCTR0 and SYSCTR1 advance together by exact 19.2 MHz delta
  (let* ((s0-lo0 (r32-mmio (+ +sysctr0+ #x08)))
         (s1-lo0 (r32-mmio (+ +sysctr1+ #x00)))
         (_      (soc-advance 1000))
         (s0-lo1 (r32-mmio (+ +sysctr0+ #x08)))
         (s1-lo1 (r32-mmio (+ +sysctr1+ #x00))))
    (declare (ignore _))
    (check "SYSCTR1 tracks SYSCTR0 with exact 19.2 MHz 1ms delta (19200)"
           (list (= s0-lo0 s1-lo0)
                 (= s0-lo1 s1-lo1)
                 (- s0-lo1 s0-lo0)
                 (- s1-lo1 s1-lo0))
           '(t t 19200 19200)))

  (check "unmapped MMIO count" *soc-unmapped* 0)
  (format t "nx_ccplex_sysctr1_wdt_gpio6_irq: all passed~%"))

(run-test)
