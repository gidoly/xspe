;;;; ccplex_tmr_wdt_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM) driving
;;;; TMR1 (periodic, SPI 0 / INTID 32), TMR2 (periodic, SPI 1 / INTID 33),
;;;; TMR3 (one-shot, SPI 41 / INTID 73), WDT0 (expiry/IRQ/FIQ/unlock-pattern escalation),
;;;; and WDT1 (SYS_RST_EN escalation to PMC reset request) with LIC/ICTLR visibility,
;;;; GIC-400 Group 1 SPI delivery into VBAR_EL1+0x280, W1C ack, and GICC_EOIR completion.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+       #xFFFFFFFF)
(defconstant +car+       #x60006000)
(defconstant +flow+      #x60007000)
(defconstant +sb+        #x6000C000)
(defconstant +pmc+       #x7000E400)
(defconstant +gicd+      #x50041000)
(defconstant +gicc+      #x50042000)
(defconstant +lic+       #x60004000)
(defconstant +tmr+       #x60005000)
(defconstant +tzram+     #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results/IRQ telemetry)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

;; GIC-400 SPI INTIDs (32 + T210 SPI number)
(defconstant +irq-tmr1+  32) ; SPI 0
(defconstant +irq-tmr2+  33) ; SPI 1
(defconstant +irq-tmr3+  73) ; SPI 41
(defconstant +done-mark+ #xCAFE0054)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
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

(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)
(defconstant +insn-daifclr+ #xD50342FF) ; MSR DAIFClr, #2 (unmask IRQ)
(defconstant +insn-b-self+  #x14000000)

(defvar *emit-pc* 0)
(defvar *emit-dram-p* nil)

(defun emit-at (addr dram-p)
  (setq *emit-pc* addr *emit-dram-p* dram-p))

(defun emit (insn)
  (if *emit-dram-p*
      (dev-dma-write32 *emit-pc* insn)
      (w32-mmio *emit-pc* insn))
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun patch-dram (pc insn)
  (dev-dma-write32 pc insn))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-w32 (rn off val)
  (emit-imm32 1 val)
  (emit (a64-strw 1 rn off)))

(defun emit-core0-el3 ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Distributor: enable Group 0 & Group 1, assign SPIs 32..95 to Group 1
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x084))           ; GICD_IGROUPR1 (INTIDs 32..63 -> Group 1)
  (emit (a64-strw 9 10 #x088))           ; GICD_IGROUPR2 (INTIDs 64..95 -> Group 1)
  ;; Route SPI 0 (INTID 32), SPI 1 (INTID 33), SPI 41 (INTID 73) to Core 0 (target 0x01)
  (emit-imm32 9 #x00000101)
  (emit (a64-strw 9 10 #x820))           ; GICD_ITARGETSR8 bytes 0,1 -> INTID 32, 33
  (emit-imm32 9 #x00000100)
  (emit (a64-strw 9 10 #x848))           ; GICD_ITARGETSR18 byte 1 -> INTID 73
  ;; Enable SPI 0 (TMR1), SPI 1 (TMR2), SPI 41 (TMR3) in Distributor
  (emit-imm32 9 #x00000003)
  (emit (a64-strw 9 10 #x104))           ; GICD_ISENABLER1
  (emit-imm32 9 (ash 1 9))
  (emit (a64-strw 9 10 #x108))           ; GICD_ISENABLER2
  ;; Unlock NS PMR writes from Secure state
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  ;; Drop Core 0 to NS EL1h in DRAM
  (emit-imm32 15 #x80000000)             ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 15))
  (emit-imm32 15 #x00000401)             ; SCR_EL3.RW=1 | NS=1
  (emit (a64-msr-scr-el3 15))
  (emit-imm32 15 #x000003C5)             ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 15))
  (emit-imm32 15 +el1-code+)
  (emit (a64-msr-elr-el3 15))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-core0-el1 ()
  (emit-at +el1-code+ t)
  ;; Install VBAR_EL1 and SP_EL1
  (emit-imm32 15 +vbar-base+)
  (emit (a64-msr-vbar-el1 15))
  (emit-imm32 15 +sp-base+)
  (emit (a64-mov-sp 15))
  ;; Enable NS GIC-400 CPU interface (Group 1)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))            ; GICC_CTLR = 1
  ;; x3 = shared DRAM base, x10 = TMR base, x11 = LIC base
  (emit-imm32 3 +shared+)
  (emit-imm32 10 +tmr+)
  (emit-imm32 11 +lic+)
  ;; Enable LIC CPU_IER for SPI 0/1 (PRI_ICTLR) and SPI 41 (SEC_ICTLR)
  (emit-w32 11 #x024 #x00000003)
  (emit-w32 11 #x124 (ash 1 9))

  ;; --- Phase 1: WDT0 sourced from TMR1 (periodic 100us) ---
  ;; WDT0_CFG: TMR_SRC=1 (TMR1), PERIOD=2, IRQ_EN|FIQ_EN|SYS_RST_EN (bits 12..14)
  (emit-w32 10 #x100 (logior (ash 1 14) (ash 1 13) (ash 1 12) (ash 2 4) 1))
  (emit-w32 10 #x108 1)                  ; WDT0_CMD = START_COUNTER
  (emit (a64-ldrw 2 10 #x104))           ; record initial WDT0_STATUS (0x21)
  (emit (a64-strw 2 3 #x44))
  (emit-w32 10 #x000 #xC0000063)          ; TMR1_PTV: EN=1, PER=1, PTV=99 (100us)
  (emit +insn-daifclr+)
  ;; Wait in WFI until 4 TMR1 IRQs have been serviced
  (let ((loop1 *emit-pc*))
    (emit (a64-ldrw 2 3 #x04))
    (emit (a64-cmp-imm 2 4))
    (let ((br-done *emit-pc*))
      (emit 0)                           ; B.EQ phase2
      (emit +insn-wfi+)
      (emit (a64-b (ash (- loop1 *emit-pc*) -2)))
      (patch-dram br-done (a64-bcond 0 (ash (- *emit-pc* br-done) -2)))))

  ;; Disable TMR1 and test WDT0 unlock protection
  (emit-w32 10 #x000 0)                  ; TMR1_PTV = 0
  (emit-w32 10 #x10C #x1234)             ; wrong unlock pattern
  (emit-w32 10 #x108 2)                  ; DISABLE_COUNTER (must be ignored)
  (emit (a64-ldrw 2 10 #x104))
  (emit (a64-strw 2 3 #x24))             ; still 0xE021
  (emit-w32 10 #x10C #xC45A)             ; valid unlock pattern
  (emit-w32 10 #x108 2)                  ; DISABLE_COUNTER (must clear status to 0)
  (emit (a64-ldrw 2 10 #x104))
  (emit (a64-strw 2 3 #x28))             ; 0x0000

  ;; --- Phase 2: TMR3 one-shot (50us, SPI 41 / INTID 73) ---
  (emit-w32 10 #x050 #x80000031)          ; TMR3_PTV: EN=1, PER=0 (one-shot), PTV=49 (50us)
  (let ((loop2 *emit-pc*))
    (emit (a64-ldrw 2 3 #x0C))
    (emit (a64-cmp-imm 2 1))
    (let ((br-done *emit-pc*))
      (emit 0)                           ; B.EQ phase3
      (emit +insn-wfi+)
      (emit (a64-b (ash (- loop2 *emit-pc*) -2)))
      (patch-dram br-done (a64-bcond 0 (ash (- *emit-pc* br-done) -2)))))

  ;; --- Phase 3: WDT1 sourced from TMR2 (periodic 100us) -> SYS_RST_EN escalation ---
  ;; WDT1_CFG: TMR_SRC=2 (TMR2), PERIOD=1, SYS_RST_EN (bit 14)
  (emit-w32 10 #x120 (logior (ash 1 14) (ash 1 4) 2))
  (emit-w32 10 #x128 1)                  ; WDT1_CMD = START_COUNTER
  (emit-w32 10 #x008 #xC0000063)          ; TMR2_PTV: EN=1, PER=1, PTV=99 (100us)
  (let ((loop3 *emit-pc*))
    (emit (a64-ldrw 2 3 #x08))
    (emit (a64-cmp-imm 2 4))
    (let ((br-done *emit-pc*))
      (emit 0)                           ; B.EQ done
      (emit +insn-wfi+)
      (emit (a64-b (ash (- loop3 *emit-pc*) -2)))
      (patch-dram br-done (a64-bcond 0 (ash (- *emit-pc* br-done) -2)))))

  ;; Disable TMR2, write completion marker, and park
  (emit-w32 10 #x008 0)
  (emit-w32 3 #x4C +done-mark+)
  (emit +insn-b-self+))

(defun emit-core0-irq ()
  ;; Current EL SPx IRQ vector at VBAR_EL1 + 0x280
  (emit-at (+ +vbar-base+ #x280) t)
  (emit (a64-ldrw 4 8 #x00C))            ; w4 = GICC_IAR
  (emit (a64-and-imm3ff 5 4))            ; w5 = INTID
  (emit (a64-strw 5 3 #x10))             ; shared[0x10] = last_iar
  ;; Increment total_irqs at shared[0x00]
  (emit (a64-ldrw 2 3 #x00))
  (emit (a64-add-imm 2 2 1))
  (emit (a64-strw 2 3 #x00))

  ;; Dispatch INTID 32 (TMR1)
  (emit (a64-cmp-imm 5 +irq-tmr1+))
  (let ((br-not-tmr1 *emit-pc*))
    (emit 0)
    (emit (a64-ldrw 2 3 #x04))
    (emit (a64-add-imm 2 2 1))
    (emit (a64-strw 2 3 #x04))           ; shared[0x04] = tmr1_irqs
    ;; Snapshot LIC PRI_VIRQ_CPU, SIS, and TIMERUS_CNTR_1US on 1st TMR1 IRQ
    (emit (a64-cmp-imm 2 1))
    (let ((br-not1 *emit-pc*))
      (emit 0)
      (emit (a64-ldrw 0 11 #x000))       ; LIC PRI_VIRQ_CPU
      (emit (a64-strw 0 3 #x34))
      (emit (a64-ldrw 0 10 #x1A0))       ; TMR SHARED_INTR_STATUS
      (emit (a64-strw 0 3 #x38))
      (emit (a64-ldrw 0 10 #x010))       ; TIMERUS_CNTR_1US
      (emit (a64-strw 0 3 #x48))
      (emit (a64-ldrw 0 10 #x104))       ; WDT0_STATUS after exp1
      (emit (a64-strw 0 3 #x14))
      (patch-dram br-not1 (a64-bcond 1 (ash (- *emit-pc* br-not1) -2))))
    ;; Record WDT0_STATUS after exp2, exp3, exp4
    (emit (a64-cmp-imm 2 2))
    (let ((br-not2 *emit-pc*))
      (emit 0)
      (emit (a64-ldrw 0 10 #x104))
      (emit (a64-strw 0 3 #x18))
      (patch-dram br-not2 (a64-bcond 1 (ash (- *emit-pc* br-not2) -2))))
    (emit (a64-cmp-imm 2 3))
    (let ((br-not3 *emit-pc*))
      (emit 0)
      (emit (a64-ldrw 0 10 #x104))
      (emit (a64-strw 0 3 #x1C))
      (patch-dram br-not3 (a64-bcond 1 (ash (- *emit-pc* br-not3) -2))))
    (emit (a64-cmp-imm 2 4))
    (let ((br-not4 *emit-pc*))
      (emit 0)
      (emit (a64-ldrw 0 10 #x104))
      (emit (a64-strw 0 3 #x20))
      (patch-dram br-not4 (a64-bcond 1 (ash (- *emit-pc* br-not4) -2))))
    ;; W1C TMR1_PCR bit 30
    (emit-w32 10 #x004 (ash 1 30))
    (let ((br-eoir *emit-pc*))
      (emit 0)
      (patch-dram br-not-tmr1 (a64-bcond 1 (ash (- *emit-pc* br-not-tmr1) -2)))

      ;; Dispatch INTID 33 (TMR2)
      (emit (a64-cmp-imm 5 +irq-tmr2+))
      (let ((br-not-tmr2 *emit-pc*))
        (emit 0)
        (emit (a64-ldrw 2 3 #x08))
        (emit (a64-add-imm 2 2 1))
        (emit (a64-strw 2 3 #x08))       ; shared[0x08] = tmr2_irqs
        (emit (a64-cmp-imm 2 1))
        (let ((br-n1 *emit-pc*))
          (emit 0)
          (emit (a64-ldrw 0 11 #x000))   ; LIC PRI_VIRQ_CPU
          (emit (a64-strw 0 3 #x3C))
          (patch-dram br-n1 (a64-bcond 1 (ash (- *emit-pc* br-n1) -2))))
        (emit (a64-cmp-imm 2 4))
        (let ((br-n4 *emit-pc*))
          (emit 0)
          (emit (a64-ldrw 0 10 #x124))   ; WDT1_STATUS after exp4
          (emit (a64-strw 0 3 #x40))
          (patch-dram br-n4 (a64-bcond 1 (ash (- *emit-pc* br-n4) -2))))
        ;; W1C TMR2_PCR bit 30
        (emit-w32 10 #x00C (ash 1 30))
        (let ((br-eoir2 *emit-pc*))
          (emit 0)
          (patch-dram br-not-tmr2 (a64-bcond 1 (ash (- *emit-pc* br-not-tmr2) -2)))

          ;; Dispatch INTID 73 (TMR3 one-shot)
          (emit (a64-cmp-imm 5 +irq-tmr3+))
          (let ((br-not-tmr3 *emit-pc*))
            (emit 0)
            (emit (a64-ldrw 2 3 #x0C))
            (emit (a64-add-imm 2 2 1))
            (emit (a64-strw 2 3 #x0C))   ; shared[0x0C] = tmr3_irqs
            (emit (a64-ldrw 0 11 #x100)) ; LIC SEC_VIRQ_CPU
            (emit (a64-strw 0 3 #x2C))
            (emit (a64-ldrw 0 10 #x050)) ; TMR3_PTV after one-shot (EN bit 31 cleared)
            (emit (a64-strw 0 3 #x30))
            ;; W1C TMR3_PCR bit 30
            (emit-w32 10 #x054 (ash 1 30))
            (patch-dram br-not-tmr3 (a64-bcond 1 (ash (- *emit-pc* br-not-tmr3) -2))))

          ;; Common EOIR + ERET
          (let ((eoir-pc *emit-pc*))
            (patch-dram br-eoir (a64-b (ash (- eoir-pc br-eoir) -2)))
            (patch-dram br-eoir2 (a64-b (ash (- eoir-pc br-eoir2) -2)))
            (emit (a64-strw 4 8 #x010))  ; GICC_EOIR
            (emit +insn-eret+)))))))

(defun step-until-wait-or-done (cpu max-steps)
  (dotimes (i max-steps)
    (when (or (/= (a64-wait cpu) 0)
              (= (dev-dma-read32 (+ +shared+ #x4C)) +done-mark+))
      (return-from step-until-wait-or-done i))
    (ccplex-step))
  max-steps)

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 32) (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  ;; Emit EL3 bootstrap (TZRAM) and NS EL1h code + IRQ vector (DRAM)
  (emit-core0-el3)
  (emit-core0-el1)
  (emit-core0-irq)
  ;; Power on Core 0 and release from reset at TZRAM
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((c0 (aref *ccplex* 0)))
    ;; Boot EL3 -> NS EL1h, arm WDT0 + TMR1, park in WFI
    (step-until-wait-or-done c0 500)
    (check "core 0 booted EL3->NS EL1h and parked in WFI with WDT0 armed"
           (list (a64-el c0)
                 (dev-dma-read32 (+ +shared+ #x44))
                 (a64-wait c0))
           '(1 #x21 1))

    ;; Drive 4 periodic TMR1 expiries (100us each) for WDT0 escalation + LIC/GIC INTID 32
    (dotimes (k 4)
      (declare (ignore k))
      (sys.nx.soc::soc-advance 100)
      (ccplex-step)
      (step-until-wait-or-done c0 500))

    (check "TMR1 periodic SPI 0 (INTID 32) fired 4x with LIC and TIMERUS snapshots"
           (list (dev-dma-read32 (+ +shared+ #x04))
                 (dev-dma-read32 (+ +shared+ #x34))
                 (dev-dma-read32 (+ +shared+ #x38))
                 (dev-dma-read32 (+ +shared+ #x48)))
           '(4 1 1 100))

    (check "WDT0 escalated EXP 0->1 (IRQ_ACTIVE) -> 2 (FIQ_ACTIVE) and enforced unlock pattern"
           (list (dev-dma-read32 (+ +shared+ #x14))
                 (dev-dma-read32 (+ +shared+ #x18))
                 (dev-dma-read32 (+ +shared+ #x1C))
                 (dev-dma-read32 (+ +shared+ #x20))
                 (dev-dma-read32 (+ +shared+ #x24))
                 (dev-dma-read32 (+ +shared+ #x28)))
           '(#x11 #x5021 #x5011 #xE021 #xE021 0))

    ;; Drive 50us for TMR3 one-shot (SPI 41 / INTID 73)
    (sys.nx.soc::soc-advance 50)
    (ccplex-step)
    (step-until-wait-or-done c0 500)

    (check "TMR3 one-shot SPI 41 (INTID 73) fired via LIC SEC_ICTLR and auto-cleared EN"
           (list (dev-dma-read32 (+ +shared+ #x0C))
                 (dev-dma-read32 (+ +shared+ #x2C))
                 (dev-dma-read32 (+ +shared+ #x30)))
           '(1 #x200 #x31))

    ;; Drive 4 periodic TMR2 expiries (100us each) for WDT1 SYS_RST_EN escalation
    (dotimes (k 4)
      (declare (ignore k))
      (sys.nx.soc::soc-advance 100)
      (ccplex-step)
      (step-until-wait-or-done c0 500))

    (check "TMR2 periodic SPI 1 (INTID 33) drove WDT1 to EXP=3 and PMC reset request"
           (list (dev-dma-read32 (+ +shared+ #x08))
                 (dev-dma-read32 (+ +shared+ #x3C))
                 (dev-dma-read32 (+ +shared+ #x40))
                 sys.nx.soc::*soc-pmc-reset-req*
                 sys.nx.soc::*soc-pmc-reset-src*)
           '(4 2 #x3011 1 1))

    (check "total IRQ count is 9, last INTID 33, completion marker written"
           (list (dev-dma-read32 (+ +shared+ #x00))
                 (dev-dma-read32 (+ +shared+ #x10))
                 (dev-dma-read32 (+ +shared+ #x4C)))
           (list 9 33 +done-mark+))

    (check "all GIC SPI pending bits deasserted after W1C + EOIR"
           (list (ldb (byte 1 0) (soc-read32 #x50041204))
                 (ldb (byte 1 1) (soc-read32 #x50041204))
                 (ldb (byte 1 9) (soc-read32 #x50041208)))
           '(0 0 0))

    (check "no unmapped SoC accesses"
           *soc-unmapped*
           0))
  (format t "nx_ccplex_tmr_wdt_irq: all passed~%"))

(run-test)
