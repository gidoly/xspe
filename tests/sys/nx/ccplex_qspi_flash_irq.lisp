;;;; ccplex_qspi_flash_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; driving QSPI (7041_0000h) TX/RX FIFOs, SPI-NOR flash commands (RDID 9Fh, RDSR 05h,
;;;; 4-word READ 03h), FIFO_STATUS flush/counts, masked vs enabled INTR_MASK.RDY,
;;;; and GIC-400 Group 1 SPI 10 (INTID 42 / LIC bank 0 bit 10) delivery into VBAR_EL1+0x280.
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
(defconstant +qspi+      #x70410000)
(defconstant +gicd+      #x50041000)
(defconstant +gicc+      #x50042000)
(defconstant +lic+       #x60004000)
(defconstant +tzram+     #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results/IRQ telemetry)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

;; GIC-400 SPI INTID (32 + T210 SPI 10; LIC bank 0 bit 10; UNVERIFIED live boot)
(defconstant +irq-qspi+  42)
(defconstant +init-mark+ #xCAFE0056)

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
  ;; Configure GIC-400 Distributor: enable Group 0 & Group 1, assign INTIDs 32..63 to Group 1
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x084))           ; GICD_IGROUPR1 (INTIDs 32..63 -> Group 1)
  ;; Route INTID 42 (SPI 10, QSPI) to Core 0 (target 0x01 in byte 2 of ITARGETSR10)
  (emit-imm32 9 #x00010000)
  (emit (a64-strw 9 10 #x828))           ; GICD_ITARGETSR10
  ;; Enable INTID 42 (bit 10) in GICD_ISENABLER1
  (emit-imm32 9 (ash 1 10))
  (emit (a64-strw 9 10 #x104))
  ;; Unlock NS PMR writes from Secure state
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  ;; Drop Core 0 to NS EL1h in DRAM
  (emit-imm32 15 #x80000000)             ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 15))
  (emit-imm32 15 #x00000401)             ; SCR_EL3.RW=1 | NS=1
  (emit (a64-msr-scr-el3 15))
  (emit +insn-isb+)
  (emit-imm32 15 #x000003C5)             ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 15))
  (emit-imm32 15 +el1-code+)
  (emit (a64-msr-elr-el3 15))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-core0-el1 ()
  (emit-at +el1-code+ t)
  ;; Set SP_EL1 and VBAR_EL1
  (emit-imm32 15 +sp-base+)
  (emit (a64-mov-sp 15))
  (emit-imm32 15 +vbar-base+)
  (emit (a64-msr-vbar-el1 15))
  (emit +insn-isb+)
  ;; Enable GICC Group 1 signaling
  (emit-imm32 8 +gicc+)
  (emit-w32 8 #x000 1)                   ; GICC_CTLR = EnableGrp1
  (emit-imm32 3 +shared+)
  (emit-imm32 10 +qspi+)

  ;; 1. Reset defaults
  (emit (a64-ldrw 0 10 #x000))           ; COMMAND1
  (emit (a64-strw 0 3 #x30))
  (emit (a64-ldrw 0 10 #x010))           ; TRANS_STATUS
  (emit (a64-strw 0 3 #x34))
  (emit (a64-ldrw 0 10 #x014))           ; FIFO_STATUS
  (emit (a64-strw 0 3 #x38))

  ;; 2. Masked RDID (9Fh) via PIO COMMAND1 GO
  (emit-w32 10 #x18C (ash 1 29))         ; INTR_MASK.RDY = 1 (masked)
  (emit-w32 10 #x108 #x0000009F)         ; TX_FIFO <- RDID
  (emit-w32 10 #x000 #xC3C00000)         ; COMMAND1.GO (bit 31)
  (emit (a64-ldrw 0 10 #x000))           ; COMMAND1 (GO self-cleared)
  (emit (a64-strw 0 3 #x3C))
  (emit (a64-ldrw 0 10 #x010))           ; TRANS_STATUS (RDY | BLOCK_COUNT=1)
  (emit (a64-strw 0 3 #x40))
  (emit (a64-ldrw 0 10 #x014))           ; FIFO_STATUS (RX count=1, TX empty)
  (emit (a64-strw 0 3 #x44))
  (emit (a64-ldrw 0 10 #x188))           ; RX_FIFO pop JEDEC ID
  (emit (a64-strw 0 3 #x48))

  ;; 3. RDSR (05h) and TRANS_STATUS.RDY W1C
  (emit-w32 10 #x108 #x00000005)         ; TX_FIFO <- RDSR
  (emit-w32 10 #x000 #xC3C00000)         ; COMMAND1.GO
  (emit (a64-ldrw 0 10 #x188))           ; RX_FIFO pop status
  (emit (a64-strw 0 3 #x4C))
  (emit-w32 10 #x010 #x40000000)         ; W1C RDY
  (emit (a64-ldrw 0 10 #x010))           ; TRANS_STATUS (RDY cleared)
  (emit (a64-strw 0 3 #x50))

  ;; 4. FIFO_STATUS TX/RX flush
  (emit-w32 10 #x108 #xDEADBEEF)         ; push dummy TX word
  (emit (a64-ldrw 0 10 #x014))           ; FIFO_STATUS (TX empty count=63)
  (emit (a64-strw 0 3 #x54))
  (emit-w32 10 #x014 #x0000C000)         ; RX_FIFO_FLUSH | TX_FIFO_FLUSH
  (emit (a64-ldrw 0 10 #x014))           ; FIFO_STATUS (back to reset #x00400005)
  (emit (a64-strw 0 3 #x58))

  ;; 5. Queue 4-word SPI-NOR READ (03h) at flash offset #x000100 with IRQ enabled
  (emit-w32 10 #x024 #x00000003)         ; DMA_BLK_SIZE = 3 (4 words)
  (emit-w32 10 #x108 #x00010003)         ; TX_FIFO <- op 03h, BE addr 00_01_00h
  (emit-w32 10 #x18C #x00000000)         ; INTR_MASK.RDY = 0 (unmasked)
  (emit-w32 10 #x020 #xA0000000)         ; DMA_CTL = DMA(31) | IE_RX(29)
  (emit (a64-ldrw 0 10 #x014))           ; FIFO_STATUS (RX count=4, TX empty)
  (emit (a64-strw 0 3 #x5C))

  ;; Mark init complete, unmask IRQ (delivers pending SPI 10), park in WFI loop
  (emit-w32 3 #x60 +init-mark+)
  (emit +insn-daifclr+)
  (let ((loop-pc *emit-pc*))
    (emit +insn-wfi+)
    (emit (a64-b (ash (- loop-pc *emit-pc*) -2)))))

(defun emit-core0-irq ()
  (emit-at (+ +vbar-base+ #x280) t)
  (emit-imm32 3 +shared+)
  (emit-imm32 8 +gicc+)
  (emit-imm32 11 +lic+)
  (emit (a64-ldrw 4 8 #x00C))            ; x4 = GICC_IAR
  (emit (a64-and-imm3ff 5 4))            ; x5 = INTID
  ;; Increment total IRQ count & record last INTID
  (emit (a64-ldrw 2 3 #x00))
  (emit (a64-add-imm 2 2 1))
  (emit (a64-strw 2 3 #x00))
  (emit (a64-strw 5 3 #x0C))

  ;; Branch if INTID == 42 (QSPI, SPI 10)
  (emit (a64-cmp-imm 5 +irq-qspi+))
  (let ((br-not-qspi *emit-pc*))
    (emit 0)
    (emit-imm32 10 +qspi+)
    (emit (a64-ldrw 2 3 #x04))
    (emit (a64-add-imm 2 2 1))
    (emit (a64-strw 2 3 #x04))           ; shared[0x04] = qspi_irqs
    (emit (a64-ldrw 0 11 #x010))         ; LIC bank 0 ISR (SPI 0..31)
    (emit (a64-strw 0 3 #x10))
    (emit (a64-ldrw 0 10 #x010))         ; QSPI TRANS_STATUS
    (emit (a64-strw 0 3 #x14))
    ;; Pop up to 4 words from RX_FIFO
    (emit (a64-ldrw 0 10 #x188))
    (emit (a64-strw 0 3 #x18))
    (emit (a64-ldrw 0 10 #x188))
    (emit (a64-strw 0 3 #x1C))
    (emit (a64-ldrw 0 10 #x188))
    (emit (a64-strw 0 3 #x20))
    (emit (a64-ldrw 0 10 #x188))
    (emit (a64-strw 0 3 #x24))
    ;; W1C TRANS_STATUS.RDY (bit 30) to drop level-triggered SPI 10
    (emit-w32 10 #x010 #x40000000)
    (patch-dram br-not-qspi (a64-bcond 1 (ash (- *emit-pc* br-not-qspi) -2))))

  ;; Common EOIR + ERET
  (emit (a64-strw 4 8 #x010))            ; GICC_EOIR
  (emit +insn-eret+))

(defun step-until-wait (cpu max-steps)
  (dotimes (i max-steps)
    (when (/= (a64-wait cpu) 0)
      (return-from step-until-wait i))
    (ccplex-step))
  max-steps)

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 32) (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  ;; Seed 4 words into SPI-NOR flash at offset #x0100
  (sys.nx.soc::qspi-flash-put32 #x0100 #x4E58464C)
  (sys.nx.soc::qspi-flash-put32 #x0104 #x00010002)
  (sys.nx.soc::qspi-flash-put32 #x0108 #xDEADBEEF)
  (sys.nx.soc::qspi-flash-put32 #x010C #x5A5AA5A5)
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
    ;; Boot EL3 -> NS EL1h, run QSPI tests, unmask IRQ -> fires SPI 10, park in WFI
    (step-until-wait c0 1000)
    (check "core 0 booted EL3->NS EL1h, completed QSPI init, parked in WFI"
           (list (a64-el c0)
                 (dev-dma-read32 (+ +shared+ #x60))
                 (a64-wait c0))
           (list 1 +init-mark+ 1))

    (check "QSPI reset defaults match T210 COMMAND1/TRANS_STATUS/FIFO_STATUS"
           (list (dev-dma-read32 (+ +shared+ #x30))
                 (dev-dma-read32 (+ +shared+ #x34))
                 (dev-dma-read32 (+ +shared+ #x38)))
           '(#x43C00000 #x00FF0000 #x00400005))

    (check "masked QSPI RDID (9Fh) self-cleared GO, set RDY, returned JEDEC ID"
           (list (dev-dma-read32 (+ +shared+ #x3C))
                 (dev-dma-read32 (+ +shared+ #x40))
                 (dev-dma-read32 (+ +shared+ #x44))
                 (dev-dma-read32 (+ +shared+ #x48)))
           '(#x43C00000 #x40FF0001 #x00C00004 #x001520C2))

    (check "QSPI RDSR (05h) returned 0 and TRANS_STATUS.RDY cleared on W1C"
           (list (dev-dma-read32 (+ +shared+ #x4C))
                 (dev-dma-read32 (+ +shared+ #x50)))
           '(0 #x00FF0001))

    (check "QSPI FIFO_STATUS tracks TX depth and flushes back to #x00400005"
           (list (dev-dma-read32 (+ +shared+ #x54))
                 (dev-dma-read32 (+ +shared+ #x58))
                 (dev-dma-read32 (+ +shared+ #x5C)))
           '(#x003F0001 #x00400005 #x02400004))

    (check "QSPI SPI 10 (INTID 42) fired via LIC bank 0 bit 10 and read 4 flash words"
           (list (dev-dma-read32 (+ +shared+ #x04))
                 (dev-dma-read32 (+ +shared+ #x10))
                 (dev-dma-read32 (+ +shared+ #x14))
                 (dev-dma-read32 (+ +shared+ #x18))
                 (dev-dma-read32 (+ +shared+ #x1C))
                 (dev-dma-read32 (+ +shared+ #x20))
                 (dev-dma-read32 (+ +shared+ #x24)))
           '(1 #x00000400 #x40FF0004 #x4E58464C #x00010002 #xDEADBEEF #x5A5AA5A5))

    ;; Second IRQ: generic PIO loopback transfer (opcode ABh) triggers SPI 10 again
    (w32-mmio (+ +qspi+ #x108) #x123456AB)
    (w32-mmio (+ +qspi+ #x000) #xC3C00000)
    (ccplex-step)
    (step-until-wait c0 500)

    (check "second QSPI SPI 10 loopback transfer fired and returned #x123456AB"
           (list (dev-dma-read32 (+ +shared+ #x00))
                 (dev-dma-read32 (+ +shared+ #x04))
                 (dev-dma-read32 (+ +shared+ #x0C))
                 (dev-dma-read32 (+ +shared+ #x18))
                 (soc-read32 (+ +qspi+ #x010))
                 (soc-read32 (+ +qspi+ #x014))
                 (ldb (byte 1 10) (soc-read32 #x50041204)))
           '(2 2 42 #x123456AB #x00FF0001 #x00400005 0))

    (check "no unmapped SoC accesses"
           *soc-unmapped*
           0))
  (format t "nx_ccplex_qspi_flash_irq: all passed~%"))

(run-test)
