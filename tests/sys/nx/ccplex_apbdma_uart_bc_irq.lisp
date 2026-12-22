;;;; ccplex_apbdma_uart_bc_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; driving APB-DMA (6002_0000h) flow-controlled TX/RX transfers over UART-B
;;;; (7000_6040h, REQ_SEL=9, SPI 37 / INTID 69) and UART-C (7000_6200h,
;;;; REQ_SEL=10, SPI 46 / INTID 78) in internal loopback, with synchronous
;;;; LIC/GIC-400 Group 1 delivery of UART-B, UART-C, and APB-DMA ch 1/2/3 EOC
;;;; IRQs (SPI 105/106/107, INTIDs 137/138/139) into VBAR_EL1+0x280.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+    #xFFFFFFFF)
(defconstant +car+    #x60006000)
(defconstant +flow+   #x60007000)
(defconstant +sb+     #x6000C000)
(defconstant +apbdma+ #x60020000)
(defconstant +uartb+  #x70006040)
(defconstant +uartc+  #x70006200)
(defconstant +pmc+    #x7000E400)
(defconstant +gicd+   #x50041000)
(defconstant +gicc+   #x50042000)
(defconstant +tzram+  #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results, DMA buffers)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100) ; 32-bit word per handled INTID
(defconstant +dma-tx+    #x80030000) ; +0: UART-B TX word, +4: UART-C TX word
(defconstant +dma-rx+    #x80030100) ; +0: UART-B RX word (via APB-DMA ch 2)

;; T210 GIC-400 SPI INTIDs (32 + SPI)
(defconstant +irq-uartb+ 69)  ; SPI 37
(defconstant +irq-uartc+ 78)  ; SPI 46
(defconstant +irq-dma1+  137) ; SPI 105 (APB-DMA ch 1)
(defconstant +irq-dma2+  138) ; SPI 106 (APB-DMA ch 2)
(defconstant +irq-dma3+  139) ; SPI 107 (APB-DMA ch 3)

(defconstant +init-mark+ #xCAFE0062)
(defconstant +done-mark+ #xBEEF0062)
(defconstant +word-b+    #x0A31434A) ; "JC1\n"
(defconstant +word-c+    #x0A32434A) ; "JC2\n"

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

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 from Secure EL3 (while SCR_EL3.NS == 0!) before dropping to NS EL1h
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; GICD_CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x088 #xFFFFFFFF) ; IGROUPR2: INTID 64..95 -> Group 1 (UART-B 69, UART-C 78)
  (emit-mmio-w32 +gicd+ #x090 #xFFFFFFFF) ; IGROUPR4: INTID 128..159 -> Group 1 (DMA ch1..3 137..139)
  (emit-mmio-w32 +gicd+ #x108 #x00004020) ; ISENABLER2: SPI 37 (bit 5, INTID 69), SPI 46 (bit 14, INTID 78)
  (emit-mmio-w32 +gicd+ #x110 #x00000E00) ; ISENABLER4: SPI 105..107 (bits 9..11, INTID 137..139)
  (emit-mmio-w32 +gicd+ #x844 #x01010101) ; ITARGETSR17 (INTIDs 68..71 -> CPU0)
  (emit-mmio-w32 +gicd+ #x84C #x01010101) ; ITARGETSR19 (INTIDs 76..79 -> CPU0)
  (emit-mmio-w32 +gicd+ #x888 #x01010101) ; ITARGETSR34 (INTIDs 136..139 -> CPU0)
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

  ;; Dispatch INTID 69 (UART-B RHR): disable IER so RX FIFO stays full for APB-DMA ch 2
  (emit (a64-cmp-imm 12 +irq-uartb+))
  (let ((skip-ub *emit-pc*))
    (emit 0)
    (emit-imm32 16 +uartb+)
    (emit (a64-strw 31 16 #x04))          ; UART-B IER = 0
    (let ((after-ub *emit-pc*))
      (dev-dma-write32 skip-ub (a64-bcond 1 (ash (- after-ub skip-ub) -2))))) ; B.NE

  ;; Dispatch INTID 78 (UART-C RHR): drain 4 bytes from RBR into shared+0x20..0x2C
  (emit (a64-cmp-imm 12 +irq-uartc+))
  (let ((skip-uc *emit-pc*))
    (emit 0)
    (emit-imm32 16 +uartc+)
    (dotimes (i 4)
      (emit (a64-ldrw 17 16 #x00))
      (emit (a64-strw 17 13 (+ #x20 (* 4 i)))))
    (let ((after-uc *emit-pc*))
      (dev-dma-write32 skip-uc (a64-bcond 1 (ash (- after-uc skip-uc) -2))))) ; B.NE

  ;; Dispatch INTID 137 (APB-DMA ch 1 EOC): W1C CH1.STA ISE_EOC (bit 30)
  (emit (a64-cmp-imm 12 +irq-dma1+))
  (let ((skip-d1 *emit-pc*))
    (emit 0)
    (emit-imm32 16 (+ +apbdma+ #x1040))
    (emit-imm32 17 #x40000000)
    (emit (a64-strw 17 16 #x04))
    (let ((after-d1 *emit-pc*))
      (dev-dma-write32 skip-d1 (a64-bcond 1 (ash (- after-d1 skip-d1) -2))))) ; B.NE

  ;; Dispatch INTID 138 (APB-DMA ch 2 EOC): W1C CH2.STA ISE_EOC (bit 30)
  (emit (a64-cmp-imm 12 +irq-dma2+))
  (let ((skip-d2 *emit-pc*))
    (emit 0)
    (emit-imm32 16 (+ +apbdma+ #x1080))
    (emit-imm32 17 #x40000000)
    (emit (a64-strw 17 16 #x04))
    (let ((after-d2 *emit-pc*))
      (dev-dma-write32 skip-d2 (a64-bcond 1 (ash (- after-d2 skip-d2) -2))))) ; B.NE

  ;; Dispatch INTID 139 (APB-DMA ch 3 EOC): W1C CH3.STA ISE_EOC (bit 30)
  (emit (a64-cmp-imm 12 +irq-dma3+))
  (let ((skip-d3 *emit-pc*))
    (emit 0)
    (emit-imm32 16 (+ +apbdma+ #x10C0))
    (emit-imm32 17 #x40000000)
    (emit (a64-strw 17 16 #x04))
    (let ((after-d3 *emit-pc*))
      (dev-dma-write32 skip-d3 (a64-bcond 1 (ash (- after-d3 skip-d3) -2))))) ; B.NE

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

  ;; Configure UART-B (7000_6040h): 8N1, FIFO en + DMA + RX_TRIG=1 byte, loopback, IE_RHR=1
  (emit-mmio-w32 +uartb+ #x0C #x03) ; LCR = 8N1
  (emit-mmio-w32 +uartb+ #x08 #x0F) ; FCR = EN_FIFO | RX_CLR | TX_CLR | DMA (RX_TRIG=1)
  (emit-mmio-w32 +uartb+ #x10 #x10) ; MCR = LOOPBK
  (emit-mmio-w32 +uartb+ #x04 #x01) ; IER = IE_RHR

  ;; Configure UART-C (7000_6200h): 8N1, FIFO en + DMA + RX_TRIG=1 byte, loopback, IE_RHR=1
  (emit-mmio-w32 +uartc+ #x0C #x03)
  (emit-mmio-w32 +uartc+ #x08 #x0F)
  (emit-mmio-w32 +uartc+ #x10 #x10)
  (emit-mmio-w32 +uartc+ #x04 #x01)

  ;; Enable APB-DMA globally and unmask channels 1, 2, 3
  (emit-mmio-w32 +apbdma+ #x000 #x80000000) ; COMMAND.GEN = 1
  (emit-mmio-w32 +apbdma+ #x020 #x0000000E) ; IRQ_MASK_SET = ch1 | ch2 | ch3

  ;; Step 1: APB-DMA ch 1 TX -> UART-B THR (FLOW=1, DIR=1, ONCE=1, IE_EOC=1, REQ_SEL=9, 4 bytes)
  (emit-mmio-w32 (+ +apbdma+ #x1040) #x10 +dma-tx+)
  (emit-mmio-w32 (+ +apbdma+ #x1040) #x14 #xA6000000)
  (emit-mmio-w32 (+ +apbdma+ #x1040) #x18 +uartb+)
  (emit-mmio-w32 (+ +apbdma+ #x1040) #x1C #x00010000) ; APB byte width, fixed reg
  (emit-mmio-w32 (+ +apbdma+ #x1040) #x20 #x00000000) ; WCOUNT=0 (4 bytes)
  (emit-mmio-w32 (+ +apbdma+ #x1040) #x00 #xD8290000) ; start ch 1

  ;; Unmask IRQs and let NOPs absorb pending INTID 69 (UART-B) and INTID 137 (DMA ch 1)
  (emit +insn-daifclr+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; Step 2: APB-DMA ch 2 RX <- UART-B RBR (FLOW=1, DIR=0, ONCE=1, IE_EOC=1, REQ_SEL=9, 4 bytes)
  (emit-mmio-w32 (+ +apbdma+ #x1080) #x10 +dma-rx+)
  (emit-mmio-w32 (+ +apbdma+ #x1080) #x14 #xA6000000)
  (emit-mmio-w32 (+ +apbdma+ #x1080) #x18 +uartb+)
  (emit-mmio-w32 (+ +apbdma+ #x1080) #x1C #x00010000)
  (emit-mmio-w32 (+ +apbdma+ #x1080) #x20 #x00000000)
  (emit-mmio-w32 (+ +apbdma+ #x1080) #x00 #xC8290000) ; start ch 2

  ;; Absorb pending INTID 138 (DMA ch 2)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; Step 3: APB-DMA ch 3 TX -> UART-C THR (FLOW=1, DIR=1, ONCE=1, IE_EOC=1, REQ_SEL=10, 4 bytes)
  (emit-mmio-w32 (+ +apbdma+ #x10C0) #x10 (+ +dma-tx+ 4))
  (emit-mmio-w32 (+ +apbdma+ #x10C0) #x14 #xA6000000)
  (emit-mmio-w32 (+ +apbdma+ #x10C0) #x18 +uartc+)
  (emit-mmio-w32 (+ +apbdma+ #x10C0) #x1C #x00010000)
  (emit-mmio-w32 (+ +apbdma+ #x10C0) #x20 #x00000000)
  (emit-mmio-w32 (+ +apbdma+ #x10C0) #x00 #xD82A0000) ; start ch 3

  ;; Absorb pending INTID 78 (UART-C) and INTID 139 (DMA ch 3)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; Completion marker and park in WFI
  (emit-mmio-w32 +shared+ #x10 +done-mark+)
  (emit #xD503207F))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 64) (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  ;; Seed DRAM TX buffers for UART-B and UART-C
  (dev-dma-write32 +dma-tx+ +word-b+)
  (dev-dma-write32 (+ +dma-tx+ 4) +word-c+)
  (dev-dma-write32 +dma-rx+ 0)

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
  (check "total IRQ count" (dev-dma-read32 (+ +shared+ #x04)) 5)
  (check "IRQ 0 was UART-B SPI 37" (dev-dma-read32 +irq-log+) +irq-uartb+)
  (check "IRQ 1 was APB-DMA ch1 SPI 105" (dev-dma-read32 (+ +irq-log+ #x04)) +irq-dma1+)
  (check "IRQ 2 was APB-DMA ch2 SPI 106" (dev-dma-read32 (+ +irq-log+ #x08)) +irq-dma2+)
  (check "IRQ 3 was UART-C SPI 46" (dev-dma-read32 (+ +irq-log+ #x0C)) +irq-uartc+)
  (check "IRQ 4 was APB-DMA ch3 SPI 107" (dev-dma-read32 (+ +irq-log+ #x10)) +irq-dma3+)
  (check "UART-B loopback DMA word" (dev-dma-read32 +dma-rx+) +word-b+)
  (check "UART-C loopback byte 0" (dev-dma-read32 (+ +shared+ #x20)) (ldb (byte 8 0) +word-c+))
  (check "UART-C loopback byte 1" (dev-dma-read32 (+ +shared+ #x24)) (ldb (byte 8 8) +word-c+))
  (check "UART-C loopback byte 2" (dev-dma-read32 (+ +shared+ #x28)) (ldb (byte 8 16) +word-c+))
  (check "UART-C loopback byte 3" (dev-dma-read32 (+ +shared+ #x2C)) (ldb (byte 8 24) +word-c+))
  (check "APB-DMA ch1-3 lines cleared" (dev-irq sys.nx.soc::*apbdma*) 0)
  (check "unmapped MMIO count" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_apbdma_uart_bc_irq: all passed~%"))

(run-test)
