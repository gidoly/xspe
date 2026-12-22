;;;; ccplex_spi4_lsm6ds3h_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; driving SPI4 (7000_DA00h, GIC SPI 93 / INTID 125) master PIO transfers
;;;; against the LSM6DS3H six-axis IMU on chip select 0 (WHO_AM_I, CTRL1_XL
;;;; power-up, STATUS_REG, and OUTZ_L/H_XL +1g readback) with synchronous
;;;; LIC/GIC-400 Group 1 IRQ delivery into VBAR_EL1+0x280.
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
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)
(defconstant +tzram+ #x7C010000)
(defconstant +spi4+  #x7000DA00)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100) ; 32-bit word per handled INTID
(defconstant +rx-log+    #x80020200) ; RX FIFO bytes captured by EL1

;; T210 GIC-400 SPI4 INTID (32 + SPI 93 = 125)
(defconstant +irq-spi4+  125)

;; SPI4 register offsets ([T210TRM] 37.3)
(defconstant +spi-cmd+       #x000)
(defconstant +spi-xstatus+   #x010)
(defconstant +spi-dma-ctl+   #x020)
(defconstant +spi-blk-size+  #x024)
(defconstant +spi-tx-fifo+   #x108)
(defconstant +spi-rx-fifo+   #x188)
(defconstant +spi-intr-mask+ #x18C)

;; PIO | M/S | CS_SEL=0 | Rx_EN | Tx_EN | BIT_LEN=7 (8-bit unpacked)
(defconstant +spi-cmd-pio8+  #xC0001807)
;; IE_RX | IE_TX
(defconstant +spi-ie-both+   #x30000000)
;; TRANSFER_STATUS.RDY (bit 30, W1C)
(defconstant +spi-rdy-bit+   #x40000000)

(defconstant +init-mark+ #xCAFE0064)
(defconstant +done-mark+ #xBEEF0064)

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

(defun emit-spi-xfer (tx-bytes rx-off)
  "Emit a synchronous SPI4 master PIO transfer of TX-BYTES, storing RX FIFO words at +rx-log+ + RX-OFF."
  (emit-imm32 0 +spi4+)
  (emit-imm32 1 (- (length tx-bytes) 1))
  (emit (a64-strw 1 0 +spi-blk-size+))
  (dolist (b tx-bytes)
    (emit-imm32 1 b)
    (emit (a64-strw 1 0 +spi-tx-fifo+)))
  (emit-imm32 1 +spi-cmd-pio8+)
  (emit (a64-strw 1 0 +spi-cmd+))
  ;; Absorb already-pending SPI4 RDY IRQ with NOPs (never WFI)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  ;; Drain RX FIFO words into +rx-log+
  (emit-imm32 0 +spi4+)
  (emit-imm32 2 +rx-log+)
  (dotimes (i (length tx-bytes))
    (emit (a64-ldrw 1 0 +spi-rx-fifo+))
    (emit (a64-strw 1 2 (+ rx-off (* i 4))))))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 from Secure EL3 (while SCR_EL3.NS == 0!) before dropping to NS EL1h
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; GICD_CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x08C #xFFFFFFFF) ; IGROUPR3: INTID 96..127 -> Group 1 (SPI4 = INTID 125)
  (emit-mmio-w32 +gicd+ #x10C #x20000000) ; ISENABLER3: bit 29 (INTID 125, SPI 93)
  (emit-mmio-w32 +gicd+ #x87C #x01010101) ; ITARGETSR31 (INTIDs 124..127 -> CPU0)
  (emit-mmio-w32 +gicc+ #x004 #x000000FF) ; GICC_PMR = 0xFF
  (emit-mmio-w32 +gicc+ #x000 #x00000003) ; GICC_CTLR: EnableGrp0 | EnableGrp1
  ;; Set HCR_EL2.RW = 1 (bit 31) and SCR_EL3.RW = 1 (bit 10) + NS = 1 (bit 0)
  (emit-imm32 0 #x80000000)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x00000401)
  (emit (a64-msr-scr-el3 0))
  (emit +insn-isb+)
  ;; Drop to NS EL1h at +el1-code+ with DAIF masked
  (emit-imm32 0 #x000003C5)              ; SPSR_EL3: EL1h + D/A/I/F masked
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
  (emit (a64-strw 12 13 #x08))            ; shared+0x08 = last INTID

  ;; If INTID == 125 (SPI4), clear TRANSFER_STATUS.RDY (W1C bit 30)
  (emit (a64-cmp-imm 12 +irq-spi4+))
  (let ((skip *emit-pc*))
    (emit 0)
    (emit-imm32 16 +spi4+)
    (emit-imm32 17 +spi-rdy-bit+)
    (emit (a64-strw 17 16 +spi-xstatus+))
    (let ((after *emit-pc*))
      (dev-dma-write32 skip (a64-bcond 1 (ash (- after skip) -2))))) ; B.NE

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

  ;; Write EL1 init marker to shared+0x00
  (emit-mmio-w32 +shared+ #x00 +init-mark+)

  ;; Enable SPI4 RDY interrupts (IE_RX | IE_TX, INTR_MASK = 0) and unmask IRQs
  (emit-mmio-w32 +spi4+ +spi-dma-ctl+ +spi-ie-both+)
  (emit-mmio-w32 +spi4+ +spi-intr-mask+ 0)
  (emit +insn-daifclr+)

  ;; Transaction 1: read LSM6DS3H WHO_AM_I (0Fh) -> expect [FFh, 69h]
  (emit-spi-xfer '(#x8F #x00) #x00)
  ;; Transaction 2: write CTRL1_XL (10h) = 40h (ODR_XL non-zero, +-2g)
  (emit-spi-xfer '(#x10 #x40) #x08)
  ;; Transaction 3: read STATUS_REG (1Eh) -> expect [FFh, 05h] (XLDA | TDA)
  (emit-spi-xfer '(#x9E #x00) #x10)
  ;; Transaction 4: burst read OUTZ_L_XL..OUTZ_H_XL (2Ch..2Dh) -> expect [FFh, 09h, 40h] (+1g)
  (emit-spi-xfer '(#xAC #x00 #x00) #x18)

  ;; Completion marker and park in WFI
  (emit-mmio-w32 +shared+ #x10 +done-mark+)
  (emit #xD503207F))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 192) (dev-dma-write32 (+ +shared+ (* i 4)) 0))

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
      (sys.nx.soc::soc-irqs)
      (when (and (= (dev-dma-read32 (+ +shared+ #x10)) +done-mark+)
                 (/= (a64-wait c0) 0))
        (return))
      (ccplex-step)))

  (check "EL1 init marker" (dev-dma-read32 +shared+) +init-mark+)
  (check "completion marker" (dev-dma-read32 (+ +shared+ #x10)) +done-mark+)
  (check "total SPI4 IRQ count" (dev-dma-read32 (+ +shared+ #x04)) 4)
  (check "all 4 IRQs were SPI4 INTID 125"
         (list (dev-dma-read32 +irq-log+)
               (dev-dma-read32 (+ +irq-log+ #x04))
               (dev-dma-read32 (+ +irq-log+ #x08))
               (dev-dma-read32 (+ +irq-log+ #x0C)))
         (list +irq-spi4+ +irq-spi4+ +irq-spi4+ +irq-spi4+))
  (check "LSM6DS3H WHO_AM_I response"
         (list (dev-dma-read32 +rx-log+)
               (dev-dma-read32 (+ +rx-log+ #x04)))
         '(#xFF #x69))
  (check "LSM6DS3H CTRL1_XL write response"
         (list (dev-dma-read32 (+ +rx-log+ #x08))
               (dev-dma-read32 (+ +rx-log+ #x0C)))
         '(#xFF #xFF))
  (check "LSM6DS3H STATUS_REG response"
         (list (dev-dma-read32 (+ +rx-log+ #x10))
               (dev-dma-read32 (+ +rx-log+ #x14)))
         '(#xFF #x05))
  (check "LSM6DS3H OUTZ_XL +1g burst response"
         (list (dev-dma-read32 (+ +rx-log+ #x18))
               (dev-dma-read32 (+ +rx-log+ #x1C))
               (dev-dma-read32 (+ +rx-log+ #x20)))
         '(#xFF #x09 #x40))
  (check "SPI4 IRQ line cleared" (dev-irq sys.nx.soc::*spi4*) 0)
  (check "SPI4 RDY cleared" (logand (soc-read32 (+ +spi4+ +spi-xstatus+)) +spi-rdy-bit+) 0)
  (check "unmapped MMIO count" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_spi4_lsm6ds3h_irq: all passed~%"))

(run-test)
