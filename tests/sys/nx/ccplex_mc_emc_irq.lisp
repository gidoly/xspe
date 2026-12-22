;;;; ccplex_mc_emc_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying synchronous MC (7001_9000h, GIC SPI 77 / INTID 109) and
;;;; EMC0/EMC1 (7001_E000h/F000h, GIC SPI 78 / INTID 110) IRQ propagation:
;;;; APB-DMA ch0 SMMU fault asserts MC_INTSTATUS bit 10 immediately via
;;;; mc-sync-irq, and EMC_TIMING_CONTROL (28h) bit 0 raises CLKCHANGE_COMPLETE
;;;; (INTSTATUS bit 4) immediately via emc-sync-irq on both channels.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+      #xFFFFFFFF)
(defconstant +car+      #x60006000)
(defconstant +flow+     #x60007000)
(defconstant +apbdma+   #x60020000)
(defconstant +sb+       #x6000C000)
(defconstant +pwm-csr0+ #x7000A000)
(defconstant +pmc+      #x7000E400)
(defconstant +mc+       #x70019000)
(defconstant +emc0+     #x7001E000)
(defconstant +emc1+     #x7001F000)
(defconstant +gicd+     #x50041000)
(defconstant +gicc+     #x50042000)
(defconstant +tzram+    #x7C010000)

;; MC / EMC register offsets
(defconstant +mc-intsts+      #x000)
(defconstant +mc-intmask+     #x004)
(defconstant +mc-err-status+  #x008)
(defconstant +mc-err-adr+     #x00C)
(defconstant +mc-smmu-cfg+    #x010)
(defconstant +mc-smmu-asid+   #x01C)
(defconstant +mc-smmu-ptb+    #x020)
(defconstant +mc-ppcs-asid+   #x270)
(defconstant +emc-intsts+     #x000)
(defconstant +emc-intmask+    #x004)
(defconstant +emc-timing-ctl+ #x028)

;; T210 GIC-400 INTIDs (32 + SPI)
(defconstant +irq-mc+  109) ; SPI 77 -> ISENABLER3 bit 13
(defconstant +irq-emc+ 110) ; SPI 78 -> ISENABLER3 bit 14

;; Unmapped IOVA used to trigger PPCS SMMU fault
(defconstant +fault-iova+ #x80050000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared state & IRQ log)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100)

(defconstant +done-mark+ #xBEEF0068)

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
  (emit-mmio-w32 +gicd+ #x08C #xFFFFFFFF) ; IGROUPR3: INTID 96..127 (MC=109, EMC=110)
  (emit-mmio-w32 +gicd+ #x10C #x00006000) ; ISENABLER3: bit 13 (MC 109) | bit 14 (EMC 110)
  (emit-mmio-w32 +gicd+ #x86C #x01010101) ; ITARGETSR27 (INTIDs 108..111 -> CPU0)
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

  ;; Branch 1: MC (INTID 109) — record fault regs, W1C clear INTSTATUS, snapshot GICD_ISPENDR3
  (emit (a64-cmp-imm 12 +irq-mc+))
  (let ((skip-mc *emit-pc*))
    (emit 0)
    (emit-imm32 16 +mc+)
    (emit (a64-ldrw 17 16 +mc-intsts+))
    (emit (a64-strw 17 13 #x10))         ; shared+0x10 = MC_INTSTATUS
    (emit (a64-ldrw 18 16 +mc-err-adr+))
    (emit (a64-strw 18 13 #x14))         ; shared+0x14 = MC_ERR_ADR
    (emit (a64-ldrw 19 16 +mc-err-status+))
    (emit (a64-strw 19 13 #x18))         ; shared+0x18 = MC_ERR_STATUS
    (emit (a64-strw 17 16 +mc-intsts+))  ; W1C clears bit 10 -> mc-sync-irq clears SPI 77
    (emit-imm32 18 +gicd+)
    (emit (a64-ldrw 19 18 #x20C))        ; sample GICD_ISPENDR3 before EOIR
    (emit (a64-strw 19 13 #x1C))         ; shared+0x1C = GICD_ISPENDR3 after MC W1C
    (let ((after *emit-pc*))
      (dev-dma-write32 skip-mc (a64-bcond 1 (ash (- after skip-mc) -2)))))

  ;; Branch 2: EMC (INTID 110) — W1C clear EMC0 & EMC1, record status & GICD_ISPENDR3
  (emit (a64-cmp-imm 12 +irq-emc+))
  (let ((skip-emc *emit-pc*))
    (emit 0)
    (emit-imm32 16 +emc0+)
    (emit (a64-ldrw 17 16 +emc-intsts+))
    (emit-imm32 18 #x10)
    (emit (a64-strw 18 16 +emc-intsts+)) ; W1C EMC0 CLKCHANGE_COMPLETE
    (emit-imm32 16 +emc1+)
    (emit (a64-ldrw 19 16 +emc-intsts+))
    (emit (a64-strw 18 16 +emc-intsts+)) ; W1C EMC1 CLKCHANGE_COMPLETE
    (emit (a64-strw 17 13 #x20))         ; shared+0x20 = EMC0 INTSTATUS snapshot
    (emit (a64-strw 19 13 #x24))         ; shared+0x24 = EMC1 INTSTATUS snapshot
    (emit-imm32 18 +gicd+)
    (emit (a64-ldrw 19 18 #x20C))        ; sample GICD_ISPENDR3 before EOIR
    (emit (a64-strw 19 13 #x28))         ; shared+0x28 = GICD_ISPENDR3 after EMC W1C
    (let ((after *emit-pc*))
      (dev-dma-write32 skip-emc (a64-bcond 1 (ash (- after skip-emc) -2)))))

  ;; GICC_EOIR <- w11, ERET
  (emit (a64-strw 11 10 #x10))
  (emit +insn-eret+))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  ;; Set SP_EL1 and VBAR_EL1
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)
  (emit +insn-daifclr+)

  ;; 1. Configure MC SMMU with invalid PTB for ASID 1, bind PPCS/APBDMA, enable MC_INTMASK bit 10
  (emit-mmio-w32 +mc+ +mc-smmu-asid+ 1)
  (emit-mmio-w32 +mc+ +mc-smmu-ptb+  0)
  (emit-mmio-w32 +mc+ +mc-ppcs-asid+ #x80000001)
  (emit-mmio-w32 +mc+ +mc-smmu-cfg+  1)
  (emit-mmio-w32 +mc+ +mc-intmask+   #x00000400)
  ;; Trigger 4-byte to-dev APB-DMA ch0 transfer from unmapped IOVA -> synchronous MC SMMU fault (INTID 109)
  (emit-mmio-w32 +apbdma+ #x0000 #x80000000)
  (emit-mmio-w32 +apbdma+ #x1010 +fault-iova+)
  (emit-mmio-w32 +apbdma+ #x1014 #x26000000)
  (emit-mmio-w32 +apbdma+ #x1018 +pwm-csr0+)
  (emit-mmio-w32 +apbdma+ #x101C #x20010000)
  (emit-mmio-w32 +apbdma+ #x1020 0)
  (emit-mmio-w32 +apbdma+ #x1000 #x98000000)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; 2. EMC0 TIMING_CONTROL bit 0 -> CLKCHANGE_COMPLETE (INTID 110)
  (emit-mmio-w32 +emc0+ +emc-intmask+    #x10)
  (emit-mmio-w32 +emc0+ +emc-timing-ctl+ #x01)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; 3. EMC1 TIMING_CONTROL bit 0 -> CLKCHANGE_COMPLETE (INTID 110)
  (emit-mmio-w32 +emc1+ +emc-intmask+    #x10)
  (emit-mmio-w32 +emc1+ +emc-timing-ctl+ #x01)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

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
  (check "IRQ count (MC + EMC0 + EMC1)" (dev-dma-read32 (+ +shared+ #x04)) 3)
  (check "IRQ 0 was MC SPI 77 (INTID 109)" (dev-dma-read32 (+ +irq-log+ #x00)) +irq-mc+)
  (check "IRQ 1 was EMC0 SPI 78 (INTID 110)" (dev-dma-read32 (+ +irq-log+ #x04)) +irq-emc+)
  (check "IRQ 2 was EMC1 SPI 78 (INTID 110)" (dev-dma-read32 (+ +irq-log+ #x08)) +irq-emc+)
  (check "MC_INTSTATUS bit 10 latched" (dev-dma-read32 (+ +shared+ #x10)) #x400)
  (check "MC_ERR_ADR captured faulting IOVA" (dev-dma-read32 (+ +shared+ #x14)) +fault-iova+)
  (check "MC_ERR_STATUS captured SMMU fault for PPCS read" (dev-dma-read32 (+ +shared+ #x18)) #x6000001D)
  (check "mc-sync-irq cleared GICD_ISPENDR3 bit 13 (MC) before EOIR"
         (ldb (byte 1 13) (dev-dma-read32 (+ +shared+ #x1C))) 0)
  (check "EMC0/EMC1 INTSTATUS bit 4 (CLKCHANGE_COMPLETE) observed"
         (list (ldb (byte 1 4) (dev-dma-read32 (+ +shared+ #x20)))
               (ldb (byte 1 4) (dev-dma-read32 (+ +shared+ #x24))))
         '(1 1))
  (check "emc-sync-irq cleared GICD_ISPENDR3 bit 14 (EMC) before EOIR"
         (ldb (byte 1 14) (dev-dma-read32 (+ +shared+ #x28))) 0)
  (check "MC/EMC0/EMC1 IRQ lines cleared"
         (list (dev-irq sys.nx.soc::*mc*)
               (dev-irq sys.nx.soc::*emc0*)
               (dev-irq sys.nx.soc::*emc1*))
         '(0 0 0))
  (check "GICD_ISPENDR3 bits 13/14 cleared"
         (list (ldb (byte 1 13) (r32-mmio (+ +gicd+ #x20C)))
               (ldb (byte 1 14) (r32-mmio (+ +gicd+ #x20C))))
         '(0 0))
  (check "unmapped MMIO count" *soc-unmapped* 0)
  (format t "nx_ccplex_mc_emc_irq: all passed~%"))

(run-test)
