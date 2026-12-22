;;;; ccplex_gpio_pwm_wdt.lisp - Slice 127: CCPLEX Live Tegra X1 GPIO / PINMUX /
;;;;   PWM + WDT0 Watchdog Timer Expiry & GICv2 SPI 0 Delivery:
;;;;   - Core 0 boots in Secure EL3 at TZRAM (+tzram+ = #x7C010000):
;;;;     1. Configures GICv2 (GICD/GICC) for TMR1/WDT0 SPI 0 (INTID 32)
;;;;        targeting Core 0 as Group 1 (GICD_CTLR=3, GICC_PMR=#xFF, GICC_CTLR=3).
;;;;     2. Sets HCR_EL2.RW=1 (#x80000000), SCR_EL3=#x501, and ERETs to NS EL1h.
;;;;   - In NS EL1h (+el1-code+ = #x80010000):
;;;;     1. Installs VBAR_EL1 (+vbar-el1+) and SP_EL1 (+sp-el1+), unmasks IRQ.
;;;;     2. Exercises GPIO (#x6000D000) Port A CNF/OE/OUT/IN and masked writes
;;;;        (MSK_CNF/MSK_OE/MSK_OUT) round-trip.
;;;;     3. Exercises PINMUX (#x70003000) config R/W including sticky LOCK (bit 7),
;;;;        and PWM (#x7000A000) PWM_CSR_0..1 config R/W.
;;;;     4. Programs WDT0 (#x60005100) paired with TMR1 (TMR_SRC=1, PERIOD=2,
;;;;        INT_EN=1, FIQ_EN=1): verifies arm, locked disable rejected, unlock
;;;;        (#xC45A) + disable clears WDT_STATUS, then re-arms and starts
;;;;        periodic TMR1 (reload=9 -> 10 us period). Signals ready
;;;;        ([shared+40] = 1); host calls (soc-advance 25) (2 expiries). Spins
;;;;        on [shared+48] until live TMR1 SPI 0 (INTID 32) fires into
;;;;        VBAR_EL1+0x280, which W1Cs TMR1_PCR bit 30 and EOIs. Verifies
;;;;        WDT0_STATUS = #x5021 (INT_ACTIVE | exp=1 | cnt=2 | enabled),
;;;;        TMR_IRQ == 0, gic-irq == 0, zero unexpected EL1 faults, and
;;;;        *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+         #xFFFFFFFF)
(defconstant +gicd+        #x50041000)
(defconstant +gicc+        #x50042000)
(defconstant +tmr+         #x60005000)
(defconstant +car+         #x60006000)
(defconstant +flow+        #x60007000)
(defconstant +sb+          #x6000C000)
(defconstant +gpio+        #x6000D000)
(defconstant +pinmux+      #x70003000)
(defconstant +pwm+         #x7000A000)
(defconstant +pmc+         #x7000E400)
(defconstant +tzram+       #x7C010000)

;; DRAM layout
(defconstant +el1-code+    #x80010000)
(defconstant +vbar-el1+    #x80011000)
(defconstant +irq-stub+    #x80011800)
(defconstant +sp-el1+      #x80018000)
(defconstant +shared+      #x80020000)

;; GPIO bank 0 port A offsets
(defconstant +gpio-cnf+     #x00)
(defconstant +gpio-oe+      #x10)
(defconstant +gpio-out+     #x20)
(defconstant +gpio-in+      #x30)
(defconstant +gpio-msk-cnf+ #x80)
(defconstant +gpio-msk-oe+  #x90)
(defconstant +gpio-msk-out+ #xA0)

;; PWM channel CSR offsets
(defconstant +pwm-csr0+     #x00)
(defconstant +pwm-csr1+     #x10)

;; TMR1 / WDT0 offsets (relative to +tmr+ = #x60005000)
(defconstant +tmr1-ptv+     #x000)
(defconstant +tmr1-pcr+     #x004)
(defconstant +wdt0-cfg+     #x100)
(defconstant +wdt0-status+  #x104)
(defconstant +wdt0-cmd+     #x108)
(defconstant +wdt0-unlock+  #x10C)
(defconstant +tmr-irq+      #x1A0)

(defconstant +wdt-unlock-key+ #xC45A)
(defconstant +tmr1-intid+     32)       ; SPI 0 -> GIC INTID 32 + 0
(defconstant +done-mark+      #xCAFE1270)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-cmpw-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b (imm26)
  (declare (type (signed-byte 32) imm26))
  (logior #x14000000 (logand imm26 #x3FFFFFF)))
(defun a64-bne (imm19)
  (declare (type (signed-byte 32) imm19))
  (logior #x54000001 (ash (logand imm19 #x7FFFF) 5)))
(defun a64-cbz (rt imm19)
  (declare (type u32 rt) (type (signed-byte 32) imm19))
  (logior #x34000000 (ash (logand imm19 #x7FFFF) 5) rt))
(defun a64-msr-vbar-el1 (rt)
  (declare (type u32 rt))
  (logior #xD518C000 rt))
(defun a64-msr-hcr-el2 (rt)
  (declare (type u32 rt))
  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E4020 rt))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))

(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)
(defconstant +insn-daifclr+ #xD50342FF) ; MSR DAIFCLR, #2 (unmask IRQ)

(defparameter *emit-pc* 0)

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (declare (type u32 hi))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 1 val)
  (emit (a64-strw 1 base-reg off)))

(defun emit-irq-stub ()
  ;; Dispatches TMR1/WDT0 SPI 0 (INTID 32) from VBAR_EL1+0x280
  (let ((br-unexp-addr 0)
        (br-eoir-addr 0)
        (unexp-label 0)
        (eoir-label 0))
    (declare (type u64 br-unexp-addr br-eoir-addr unexp-label eoir-label))
    (emit-at +irq-stub+)
    (emit-imm32 28 +gicc+)
    (emit-imm32 29 +shared+)
    (emit (a64-ldrw 27 28 #x0C))                ; w27 = GICC_IAR
    (emit (a64-cmpw-imm 27 +tmr1-intid+))
    (setq br-unexp-addr *emit-pc*)
    (emit 0)                                    ; placeholder B.NE unexp_label
    (emit (a64-strw 27 29 #x44))                ; [shared+44] = 32
    (emit (a64-ldrw 26 29 #x48))
    (emit (a64-addw-imm 26 26 1))
    (emit (a64-strw 26 29 #x48))                ; [shared+48] = irq count
    (emit-imm32 26 +tmr+)
    (emit-imm32 25 #x40000000)
    (emit (a64-strw 25 26 +tmr1-pcr+))          ; W1C TMR1 INTR_CLR (bit 30)
    (setq br-eoir-addr *emit-pc*)
    (emit 0)                                    ; placeholder B eoir_label
    ;; Unexpected INTID
    (setq unexp-label *emit-pc*)
    (emit (a64-ldrw 26 29 #x04))
    (emit (a64-addw-imm 26 26 1))
    (emit (a64-strw 26 29 #x04))
    ;; EOI + ERET
    (setq eoir-label *emit-pc*)
    (emit (a64-strw 27 28 #x10))                ; GICC_EOIR
    (emit +insn-eret+)
    ;; Patch branches
    (w32 br-unexp-addr (a64-bne (ash (- unexp-label br-unexp-addr) -2)))
    (w32 br-eoir-addr (a64-b (ash (- eoir-label br-eoir-addr) -2)))))

(defun emit-el1-vectors ()
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i 16) do
      (let ((slot (+ +vbar-el1+ (* i #x80))))
        (declare (type u64 slot))
        (emit-at slot)
        (if (= i 5)
            ;; VBAR_EL1 + 0x280: Current EL SPx IRQ -> branch to +irq-stub+
            (emit (a64-b (ash (- +irq-stub+ slot) -2)))
            ;; Unexpected fault/interrupt vector: increment [shared+04] and halt
            (progn
              (emit-imm32 28 +shared+)
              (emit (a64-ldrw 29 28 #x04))
              (emit (a64-addw-imm 29 29 1))
              (emit (a64-strw 29 28 #x04))
              (emit +insn-wfi+))))
      (setq i (+ i 1))))
  (emit-irq-stub))

(defun emit-el3-entry ()
  ;; x20 = +shared+, x21 = +gicd+, x22 = +gicc+
  (emit-at +tzram+)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +gicd+)
  (emit-imm32 22 +gicc+)

  ;; Configure GICv2 for TMR1/WDT0 SPI 0 (INTID 32) in bank 1 (INTIDs 32..63):
  ;; bit 0 = #x00000001; ITARGETSR8 (byte 0 = INTID 32) = CPU 0 (#x00000001).
  (emit-mmio-w32 21 #x084 #xFFFFFFFF)  ; GICD_IGROUPR1 = all Group 1
  (emit-mmio-w32 21 #x104 #x00000001)  ; GICD_ISENABLER1 = INTID 32
  (emit-mmio-w32 21 #x820 #x00000001)  ; GICD_ITARGETSR8 (byte 0 = INTID 32) = CPU 0
  (emit-mmio-w32 21 #x000 #x00000003)  ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 22 #x004 #x000000FF)  ; GICC_PMR = 0xFF
  (emit-mmio-w32 22 #x000 #x00000003)  ; GICC_CTLR = EnableGrp0 | EnableGrp1 (Secure view)

  ;; Set HCR_EL2.RW=1 and drop to NS EL1h at +el1-code+
  (emit-imm32 1 #x80000000)
  (emit (a64-msr-hcr-el2 1))
  (emit-imm32 1 #x501)                 ; SCR_EL3: RW=1, HCE=1, NS=1
  (emit (a64-msr-scr-el3 1))
  (emit-imm32 1 #x3C5)                 ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 1))
  (emit-imm32 1 +el1-code+)
  (emit (a64-msr-elr-el3 1))
  (emit +insn-eret+))

(defun emit-el1-code ()
  (emit-at +el1-code+)
  (emit-imm32 1 +vbar-el1+)
  (emit (a64-msr-vbar-el1 1))
  (emit-imm32 1 +sp-el1+)
  (emit (a64-mov-sp 1))
  (emit +insn-daifclr+)

  ;; 1) GPIO (#x6000D000) Port A CNF/OE/OUT/IN + masked write round-trip
  (emit-imm32 23 +gpio+)
  (emit-mmio-w32 23 +gpio-cnf+ #x0F)
  (emit-mmio-w32 23 +gpio-oe+  #x05)
  (emit-mmio-w32 23 +gpio-out+ #x01)
  (emit-mmio-w32 23 +gpio-msk-cnf+ #x3010) ; mask={4,5}, val={4=1,5=0} -> #x1F
  (emit-mmio-w32 23 +gpio-msk-oe+  #x1410) ; mask={2,4}, val={4=1,2=0} -> #x11
  (emit-mmio-w32 23 +gpio-msk-out+ #x1111) ; mask={0,4}, val={0=1,4=1} -> #x11
  (emit (a64-ldrw 2 23 +gpio-cnf+))
  (emit (a64-strw 2 20 #x08))          ; [shared+08] = #x1F
  (emit (a64-ldrw 2 23 +gpio-oe+))
  (emit (a64-strw 2 20 #x0C))          ; [shared+0C] = #x11
  (emit (a64-ldrw 2 23 +gpio-out+))
  (emit (a64-strw 2 20 #x10))          ; [shared+10] = #x11
  (emit (a64-ldrw 2 23 +gpio-in+))
  (emit (a64-strw 2 20 #x14))          ; [shared+14] = #x11

  ;; 2) PINMUX (#x70003000) R/W + sticky LOCK (bit 7), PWM (#x7000A000) CSR0/1 R/W
  (emit-imm32 24 +pinmux+)
  (emit-mmio-w32 24 #x00 #x50)
  (emit (a64-ldrw 2 24 #x00))
  (emit (a64-strw 2 20 #x18))          ; [shared+18] = #x50
  (emit-mmio-w32 24 #x00 #xD4)         ; set LOCK (bit 7)
  (emit-mmio-w32 24 #x00 #x12)         ; ignored once locked
  (emit (a64-ldrw 2 24 #x00))
  (emit (a64-strw 2 20 #x1C))          ; [shared+1C] = #xD4

  (emit-imm32 25 +pwm+)
  (emit-mmio-w32 25 +pwm-csr0+ #x80010050)
  (emit-mmio-w32 25 +pwm-csr1+ #x80008020)
  (emit (a64-ldrw 2 25 +pwm-csr0+))
  (emit (a64-strw 2 20 #x20))          ; [shared+20] = #x80010050
  (emit (a64-ldrw 2 25 +pwm-csr1+))
  (emit (a64-strw 2 20 #x24))          ; [shared+24] = #x80008020

  ;; 3) WDT0 (#x60005100) paired with TMR1 (TMR_SRC=1, PERIOD=2, INT_EN=1, FIQ_EN=1)
  (emit-imm32 26 +tmr+)
  (emit-mmio-w32 26 +wdt0-cfg+ #x00003021)
  (emit-mmio-w32 26 +wdt0-cmd+ 1)      ; START_COUNTER
  (emit (a64-ldrw 2 26 +wdt0-status+))
  (emit (a64-strw 2 20 #x28))          ; [shared+28] = #x21

  ;; Locked disable must be ignored
  (emit-mmio-w32 26 +wdt0-cmd+ 2)
  (emit (a64-ldrw 2 26 +wdt0-status+))
  (emit (a64-strw 2 20 #x2C))          ; [shared+2C] = #x21

  ;; Unlock (#xC45A) and disable clears WDT_STATUS
  (emit-mmio-w32 26 +wdt0-unlock+ +wdt-unlock-key+)
  (emit-mmio-w32 26 +wdt0-cmd+ 2)
  (emit (a64-ldrw 2 26 +wdt0-status+))
  (emit (a64-strw 2 20 #x30))          ; [shared+30] = 0

  ;; Re-arm WDT0 and enable periodic TMR1 (reload=9 -> 10 us period)
  (emit-mmio-w32 26 +wdt0-cmd+ 1)
  (emit-mmio-w32 26 +tmr1-ptv+ #xC0000009)

  ;; Signal ready ([shared+40] = 1) and spin on IRQ count ([shared+48])
  (emit-imm32 1 1)
  (emit (a64-strw 1 20 #x40))
  (let ((spin-pc *emit-pc*))
    (declare (type u64 spin-pc))
    (emit (a64-ldrw 2 20 #x48))
    (emit (a64-cbz 2 (ash (- spin-pc *emit-pc*) -2))))

  ;; Capture post-expiry WDT0_STATUS and post-W1C TMR_IRQ
  (emit (a64-ldrw 2 26 +wdt0-status+))
  (emit (a64-strw 2 20 #x34))          ; [shared+34] = #x5021
  (emit (a64-ldrw 2 26 +tmr-irq+))
  (emit (a64-strw 2 20 #x38))          ; [shared+38] = 0

  ;; Completion marker and halt
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 20 #x00))          ; [shared+00] = +done-mark+
  (emit +insn-wfi+))

(defun test-gpio-pwm-wdt ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  (emit-el3-entry)
  (emit-el1-vectors)
  (emit-el1-code)

  ;; Power on Core 0 at +tzram+ (Secure EL3)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Run Core 0 through GPIO/PINMUX/PWM and WDT0 setup until ready [shared+40] == 1
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 500) (= (r32 (+ +shared+ #x40)) 0)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  ;; Advance SoC time by 25 us (2 periodic TMR1 expiries -> WDT0 expiry + SPI 0)
  (soc-advance 25)

  ;; Run Core 0 through TMR1/WDT0 IRQ handler until completion marker
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 500) (/= (r32 +shared+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  (check "completion marker set with zero unexpected EL1 faults"
         (list (r32 +shared+) (r32 (+ +shared+ #x04)))
         (list +done-mark+ 0))

  (check "GPIO port A CNF/OE/OUT/IN and masked write round-trip"
         (list (r32 (+ +shared+ #x08))
               (r32 (+ +shared+ #x0C))
               (r32 (+ +shared+ #x10))
               (r32 (+ +shared+ #x14)))
         '(#x1F #x11 #x11 #x11))

  (check "PINMUX R/W with sticky LOCK and PWM CSR0/1 config R/W"
         (list (r32 (+ +shared+ #x18))
               (r32 (+ +shared+ #x1C))
               (r32 (+ +shared+ #x20))
               (r32 (+ +shared+ #x24)))
         '(#x50 #xD4 #x80010050 #x80008020))

  (check "WDT0 unlock/disable and armed expiry delivered SPI 0 (INTID 32)"
         (list (r32 (+ +shared+ #x28))
               (r32 (+ +shared+ #x2C))
               (r32 (+ +shared+ #x30))
               (r32 (+ +shared+ #x34))
               (r32 (+ +shared+ #x38))
               (r32 (+ +shared+ #x44))
               (r32 (+ +shared+ #x48))
               (gic-irq sys.nx.soc::*gic* 0))
         '(#x21 #x21 0 #x5021 0 32 1 0))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-gpio-pwm-wdt)
(format t "nx_ccplex_gpio_pwm_wdt: all passed~%")
