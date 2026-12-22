;;;; ccplex_spi2_spi3_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying synchronous SPI2 (7000_D600h, GIC SPI 82 / INTID 114) and
;;;; SPI3 (7000_D800h, GIC SPI 83 / INTID 115) IRQ propagation:
;;;;   1. SPI2 2-packet 8-bit PIO transfer -> RDY IRQ (INTID 114), RX drain
;;;;      (floating MISO = 0xFF), W1C RDY clears GICD_ISPENDR3 bit 18 before EOIR.
;;;;   2. SPI3 empty RX_FIFO read with RDY masked -> ERR|RX_FIFO_UNF (0x110)
;;;;      IRQ (INTID 115), W1C clears GICD_ISPENDR3 bit 19 before EOIR.
;;;;   3. SPI3 1-packet 8-bit PIO transfer with RDY unmasked -> RDY IRQ
;;;;      (INTID 115), RX drain, W1C RDY clears GICD_ISPENDR3 bit 19 before EOIR.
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
(defconstant +pmc+   #x7000E400)
(defconstant +spi2+  #x7000D600)
(defconstant +spi3+  #x7000D800)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)
(defconstant +tzram+ #x7C010000)

;; Tegra SPI register offsets
(defconstant +spi-cmd1+      #x000)
(defconstant +spi-trans-sts+ #x010)
(defconstant +spi-fifo-sts+  #x014)
(defconstant +spi-dma-ctl+   #x020)
(defconstant +spi-dma-blk+   #x024)
(defconstant +spi-tx-fifo+   #x108)
(defconstant +spi-rx-fifo+   #x188)
(defconstant +spi-intr-mask+ #x18C)

;; SPI COMMAND1: PIO=1 (31), M_S=1 (30), RX_EN=1 (12), TX_EN=1 (11), BIT_LEN=7 (8-bit)
(defconstant +spi-cmd-pio8+ #xC0001807)
;; SPI DMA_CTL: IE_RX=1 (29), IE_TX=1 (28)
(defconstant +spi-ie-txrx+  #x30000000)
(defconstant +spi-ie-rx+    #x20000000)
;; SPI INTR_MASK: RDY_MASK (29)
(defconstant +spi-mask-rdy+ #x20000000)

;; T210 GIC-400 INTIDs (32 + SPI)
(defconstant +irq-spi2+ 114) ; SPI 82 -> ISENABLER3 bit 18
(defconstant +irq-spi3+ 115) ; SPI 83 -> ISENABLER3 bit 19

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared state & IRQ log)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100)

(defconstant +done-mark+ #xBEEF0069)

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
(defun a64-tbz (rt bit off)
  (logior #x36000000 (ash (logand bit 31) 19) (ash (logand off #x3FFF) 5) (logand rt 31)))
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
  (emit-mmio-w32 +gicd+ #x08C #xFFFFFFFF) ; IGROUPR3: INTID 96..127 (SPI2=114, SPI3=115)
  (emit-mmio-w32 +gicd+ #x10C #x000C0000) ; ISENABLER3: bit 18 (SPI2 114) | bit 19 (SPI3 115)
  (emit-mmio-w32 +gicd+ #x870 #x01010101) ; ITARGETSR28 (INTIDs 112..115 -> CPU0)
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

  ;; Branch 1: SPI2 (INTID 114) — read TRANS_STATUS, drain 2 RX packets, W1C RDY, sample ISPENDR3
  (emit (a64-cmp-imm 12 +irq-spi2+))
  (let ((skip-spi2 *emit-pc*))
    (emit 0)
    (emit-imm32 16 +spi2+)
    (emit (a64-ldrw 17 16 +spi-trans-sts+))
    (emit (a64-strw 17 13 #x10))         ; shared+0x10 = SPI2 TRANS_STATUS
    (emit (a64-ldrw 18 16 +spi-rx-fifo+))
    (emit (a64-strw 18 13 #x14))         ; shared+0x14 = SPI2 RX packet 0
    (emit (a64-ldrw 18 16 +spi-rx-fifo+))
    (emit (a64-strw 18 13 #x18))         ; shared+0x18 = SPI2 RX packet 1
    (emit-imm32 19 #x40000000)
    (emit (a64-strw 19 16 +spi-trans-sts+)) ; W1C RDY -> clears SPI 82 synchronously
    (emit-imm32 18 +gicd+)
    (emit (a64-ldrw 19 18 #x20C))        ; sample GICD_ISPENDR3 before EOIR
    (emit (a64-strw 19 13 #x1C))         ; shared+0x1C = GICD_ISPENDR3 after SPI2 W1C
    (let ((after *emit-pc*))
      (dev-dma-write32 skip-spi2 (a64-bcond 1 (ash (- after skip-spi2) -2)))))

  ;; Branch 2: SPI3 (INTID 115) — distinguish RDY (bit 30) vs RX_FIFO_UNF error
  (emit (a64-cmp-imm 12 +irq-spi3+))
  (let ((skip-spi3 *emit-pc*))
    (emit 0)
    (emit-imm32 16 +spi3+)
    (emit (a64-ldrw 17 16 +spi-trans-sts+))
    (let ((to-unf *emit-pc*))
      (emit 0)
      ;; RDY path: save TRANS_STATUS, drain 1 RX packet, W1C RDY, sample ISPENDR3
      (emit (a64-strw 17 13 #x30))       ; shared+0x30 = SPI3 TRANS_STATUS
      (emit (a64-ldrw 18 16 +spi-rx-fifo+))
      (emit (a64-strw 18 13 #x34))       ; shared+0x34 = SPI3 RX packet 0
      (emit-imm32 19 #x40000000)
      (emit (a64-strw 19 16 +spi-trans-sts+)) ; W1C RDY -> clears SPI 83 synchronously
      (emit-imm32 18 +gicd+)
      (emit (a64-ldrw 19 18 #x20C))
      (emit (a64-strw 19 13 #x38))       ; shared+0x38 = GICD_ISPENDR3 after SPI3 RDY W1C
      (let ((jmp-done *emit-pc*))
        (emit 0)
        ;; RX_FIFO_UNF path: save FIFO_STATUS, W1C ERR|RX_FIFO_UNF (0x110), sample ISPENDR3
        (let ((unf-pc *emit-pc*))
          (dev-dma-write32 to-unf (a64-tbz 17 30 (ash (- unf-pc to-unf) -2))))
        (emit (a64-ldrw 18 16 +spi-fifo-sts+))
        (emit (a64-strw 18 13 #x20))     ; shared+0x20 = SPI3 FIFO_STATUS (ERR|RX_FIFO_UNF)
        (emit-imm32 19 #x00000110)
        (emit (a64-strw 19 16 +spi-fifo-sts+)) ; W1C ERR|RX_FIFO_UNF -> clears SPI 83 synchronously
        (emit-imm32 18 +gicd+)
        (emit (a64-ldrw 19 18 #x20C))
        (emit (a64-strw 19 13 #x24))     ; shared+0x24 = GICD_ISPENDR3 after SPI3 UNF W1C
        (let ((after-spi3 *emit-pc*))
          (dev-dma-write32 jmp-done (a64-b (ash (- after-spi3 jmp-done) -2)))
          (dev-dma-write32 skip-spi3 (a64-bcond 1 (ash (- after-spi3 skip-spi3) -2)))))))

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

  ;; 1. SPI2: 2-packet 8-bit PIO transfer -> RDY IRQ (INTID 114)
  (emit-mmio-w32 +spi2+ +spi-intr-mask+ 0)
  (emit-mmio-w32 +spi2+ +spi-dma-ctl+   +spi-ie-txrx+)
  (emit-mmio-w32 +spi2+ +spi-dma-blk+   1) ; 2 packets
  (emit-mmio-w32 +spi2+ +spi-tx-fifo+   #xA5)
  (emit-mmio-w32 +spi2+ +spi-tx-fifo+   #x5A)
  (emit-mmio-w32 +spi2+ +spi-cmd1+      +spi-cmd-pio8+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; 2. SPI3: empty RX_FIFO read with RDY masked -> ERR|RX_FIFO_UNF IRQ (INTID 115)
  (emit-mmio-w32 +spi3+ +spi-intr-mask+ +spi-mask-rdy+)
  (emit-mmio-w32 +spi3+ +spi-dma-ctl+   +spi-ie-rx+)
  (emit-imm32 0 +spi3+)
  (emit (a64-ldrw 1 0 +spi-rx-fifo+))
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; 3. SPI3: unmask RDY, 1-packet 8-bit PIO transfer -> RDY IRQ (INTID 115)
  (emit-mmio-w32 +spi3+ +spi-intr-mask+ 0)
  (emit-mmio-w32 +spi3+ +spi-dma-ctl+   +spi-ie-txrx+)
  (emit-mmio-w32 +spi3+ +spi-dma-blk+   0) ; 1 packet
  (emit-mmio-w32 +spi3+ +spi-tx-fifo+   #x3C)
  (emit-mmio-w32 +spi3+ +spi-cmd1+      +spi-cmd-pio8+)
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
  (check "IRQ count (SPI2 RDY + SPI3 UNF + SPI3 RDY)" (dev-dma-read32 (+ +shared+ #x04)) 3)
  (check "IRQ 0 was SPI2 (INTID 114)" (dev-dma-read32 (+ +irq-log+ #x00)) +irq-spi2+)
  (check "IRQ 1 was SPI3 UNF (INTID 115)" (dev-dma-read32 (+ +irq-log+ #x04)) +irq-spi3+)
  (check "IRQ 2 was SPI3 RDY (INTID 115)" (dev-dma-read32 (+ +irq-log+ #x08)) +irq-spi3+)
  (check "SPI2 TRANS_STATUS RDY + BLOCK_COUNT=2"
         (logand (dev-dma-read32 (+ +shared+ #x10)) #x4000FFFF) #x40000002)
  (check "SPI2 RX packets drained (floating MISO 0xFF)"
         (list (dev-dma-read32 (+ +shared+ #x14))
               (dev-dma-read32 (+ +shared+ #x18)))
         '(#xFF #xFF))
  (check "SPI2 W1C cleared GICD_ISPENDR3 bit 18 before EOIR"
         (ldb (byte 1 18) (dev-dma-read32 (+ +shared+ #x1C))) 0)
  (check "SPI3 FIFO_STATUS ERR|RX_FIFO_UNF latched"
         (logand (dev-dma-read32 (+ +shared+ #x20)) #x110) #x110)
  (check "SPI3 UNF W1C cleared GICD_ISPENDR3 bit 19 before EOIR"
         (ldb (byte 1 19) (dev-dma-read32 (+ +shared+ #x24))) 0)
  (check "SPI3 TRANS_STATUS RDY + BLOCK_COUNT=1"
         (logand (dev-dma-read32 (+ +shared+ #x30)) #x4000FFFF) #x40000001)
  (check "SPI3 RX packet drained (floating MISO 0xFF)" (dev-dma-read32 (+ +shared+ #x34)) #xFF)
  (check "SPI3 RDY W1C cleared GICD_ISPENDR3 bit 19 before EOIR"
         (ldb (byte 1 19) (dev-dma-read32 (+ +shared+ #x38))) 0)
  (check "SPI2/SPI3 IRQ lines cleared"
         (list (dev-irq sys.nx.soc::*spi2*)
               (dev-irq sys.nx.soc::*spi3*))
         '(0 0))
  (check "GICD_ISPENDR3 bits 18/19 cleared"
         (list (ldb (byte 1 18) (r32-mmio (+ +gicd+ #x20C)))
               (ldb (byte 1 19) (r32-mmio (+ +gicd+ #x20C))))
         '(0 0))
  (check "unmapped MMIO count" *soc-unmapped* 0)
  (format t "nx_ccplex_spi2_spi3_irq: all passed~%"))

(run-test)
