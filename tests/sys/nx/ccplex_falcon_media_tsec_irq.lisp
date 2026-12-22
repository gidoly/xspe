;;;; ccplex_falcon_media_tsec_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; driving NVENC (544C_0000h, SPI 68 / INTID 100), TSEC (5450_0000h, SPI 69 /
;;;; INTID 101, including DMEM DMA), NVJPG (5438_0000h, SPI 76 / INTID 108), and
;;;; NVDEC (5448_0000h, SPI 98 / INTID 130) Falcon engines with synchronous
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
(defconstant +nvjpg+ #x54380000)
(defconstant +nvdec+ #x54480000)
(defconstant +nvenc+ #x544C0000)
(defconstant +tsec+  #x54500000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results, TSEC DMA buffer)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100) ; 32-bit word per handled INTID
(defconstant +tsec-dma+  #x80030000) ; 256-byte aligned external source for TSEC DMEM DMA

;; T210 GIC-400 SPI INTIDs (32 + SPI, UNVERIFIED live boot)
(defconstant +irq-nvenc+ 100) ; SPI 68
(defconstant +irq-tsec+  101) ; SPI 69
(defconstant +irq-nvjpg+ 108) ; SPI 76
(defconstant +irq-nvdec+ 130) ; SPI 98

(defconstant +init-mark+ #xCAFE0063)
(defconstant +done-mark+ #xBEEF0063)
(defconstant +tsec-word+ #x54534543) ; "TSEC" little-endian bytes: 43 45 53 54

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
  (emit-mmio-w32 +gicd+ #x08C #xFFFFFFFF) ; IGROUPR3: INTID 96..127 -> Group 1 (NVENC 100, TSEC 101, NVJPG 108)
  (emit-mmio-w32 +gicd+ #x090 #xFFFFFFFF) ; IGROUPR4: INTID 128..159 -> Group 1 (NVDEC 130)
  (emit-mmio-w32 +gicd+ #x10C #x00001030) ; ISENABLER3: SPI 68 (bit 4), SPI 69 (bit 5), SPI 76 (bit 12)
  (emit-mmio-w32 +gicd+ #x110 #x00000004) ; ISENABLER4: SPI 98 (bit 2, INTID 130)
  (emit-mmio-w32 +gicd+ #x864 #x01010101) ; ITARGETSR25 (INTIDs 100..103 -> CPU0)
  (emit-mmio-w32 +gicd+ #x86C #x01010101) ; ITARGETSR27 (INTIDs 108..111 -> CPU0)
  (emit-mmio-w32 +gicd+ #x880 #x01010101) ; ITARGETSR32 (INTIDs 128..131 -> CPU0)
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

(defun emit-irq-clear (intid base clr-bits)
  (emit (a64-cmp-imm 12 intid))
  (let ((skip *emit-pc*))
    (emit 0)
    (emit-imm32 16 base)
    (emit-imm32 17 clr-bits)
    (emit (a64-strw 17 16 #x1004))        ; FALCON_IRQSCLR
    (let ((after *emit-pc*))
      (dev-dma-write32 skip (a64-bcond 1 (ash (- after skip) -2)))))) ; B.NE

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

  ;; Clear each Falcon engine's IRQSCLR register
  (emit-irq-clear +irq-nvenc+ +nvenc+ #x02)
  (emit-irq-clear +irq-tsec+  +tsec+  #x10)
  (emit-irq-clear +irq-nvjpg+ +nvjpg+ #x04)
  (emit-irq-clear +irq-nvdec+ +nvdec+ #x08)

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

  ;; Step 1: NVENC Falcon (544C_0000h) mailbox + IRQMASK/IRQSTAT -> SPI 68 (INTID 100)
  (emit-mmio-w32 +nvenc+ #x1040 #xE4C00001)
  (emit-mmio-w32 +nvenc+ #x1010 #x02)
  (emit-mmio-w32 +nvenc+ #x1000 #x02)
  ;; Unmask IRQs and let NOPs absorb pending INTID 100 (NVENC)
  (emit +insn-daifclr+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; Step 2: TSEC Falcon (5450_0000h) DMEM DMA + mailbox + IRQMSET/IRQSET -> SPI 69 (INTID 101)
  (emit-mmio-w32 +tsec+ #x1040 #x5EC00002)
  (emit-mmio-w32 +tsec+ #x1110 (ash +tsec-dma+ -8)) ; DMATRFBASE (256-byte units)
  (emit-mmio-w32 +tsec+ #x1114 #x0000)              ; DMATRFMOFFS = 0
  (emit-mmio-w32 +tsec+ #x111C #x0000)              ; DMATRFFBOFFS = 0
  (emit-mmio-w32 +tsec+ #x1118 #x0000)              ; DMATRFCMD: 4 bytes -> DMEM
  (emit-mmio-w32 +tsec+ #x1010 #x10)
  (emit-mmio-w32 +tsec+ #x1000 #x10)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; Step 3: NVJPG Falcon (5438_0000h) mailbox + IRQMASK/IRQSTAT -> SPI 76 (INTID 108)
  (emit-mmio-w32 +nvjpg+ #x1040 #x7A900003)
  (emit-mmio-w32 +nvjpg+ #x1010 #x04)
  (emit-mmio-w32 +nvjpg+ #x1000 #x04)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; Step 4: NVDEC Falcon (5448_0000h) mailbox + IRQMASK/IRQSTAT -> SPI 98 (INTID 130)
  (emit-mmio-w32 +nvdec+ #x1040 #xDEC00004)
  (emit-mmio-w32 +nvdec+ #x1010 #x08)
  (emit-mmio-w32 +nvdec+ #x1000 #x08)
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
  (dev-dma-write32 +tsec-dma+ +tsec-word+)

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
  (check "total IRQ count" (dev-dma-read32 (+ +shared+ #x04)) 4)
  (check "IRQ 0 was NVENC SPI 68" (dev-dma-read32 +irq-log+) +irq-nvenc+)
  (check "IRQ 1 was TSEC SPI 69" (dev-dma-read32 (+ +irq-log+ #x04)) +irq-tsec+)
  (check "IRQ 2 was NVJPG SPI 76" (dev-dma-read32 (+ +irq-log+ #x08)) +irq-nvjpg+)
  (check "IRQ 3 was NVDEC SPI 98" (dev-dma-read32 (+ +irq-log+ #x0C)) +irq-nvdec+)
  (check "NVENC mailbox0" (soc-read32 (+ +nvenc+ #x1040)) #xE4C00001)
  (check "TSEC mailbox0" (soc-read32 (+ +tsec+ #x1040)) #x5EC00002)
  (check "NVJPG mailbox0" (soc-read32 (+ +nvjpg+ #x1040)) #x7A900003)
  (check "NVDEC mailbox0" (soc-read32 (+ +nvdec+ #x1040)) #xDEC00004)
  (check "TSEC DMEM DMA bytes"
         (let ((d (dev.soc.tegra::ttsec-dmem sys.nx.soc::*tsec*)))
           (list (aref d 0) (aref d 1) (aref d 2) (aref d 3)))
         (list #x43 #x45 #x53 #x54))
  (check "Falcon IRQ lines cleared"
         (list sys.nx.soc::*soc-nvenc-irq*
               sys.nx.soc::*soc-tsec-irq*
               sys.nx.soc::*soc-nvjpg-irq*
               sys.nx.soc::*soc-nvdec-irq*
               (dev-irq sys.nx.soc::*tsec*))
         '(0 0 0 0 0))
  (check "unmapped MMIO count" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_falcon_media_tsec_irq: all passed~%"))

(run-test)
