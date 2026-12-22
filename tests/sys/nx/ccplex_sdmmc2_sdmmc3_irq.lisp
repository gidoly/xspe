;;;; ccplex_sdmmc2_sdmmc3_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying synchronous SDMMC2 (700B_0200h, GIC SPI 15 / INTID 47) and
;;;; SDMMC3 (700B_0400h, GIC SPI 19 / INTID 51) IRQ propagation:
;;;;   1. SDMMC2 unpowered CMD0 -> CMD_TIMEOUT_ERR | ERR_INT (0x00018000) IRQ
;;;;      (INTID 47); W1C bit 16 clears ERR_INT (bit 15) and GICD_ISPENDR1 bit 15
;;;;      before GICC_EOIR.
;;;;   2. SDMMC3 unpowered CMD0 (card attached, bus power/SD_CLK off) ->
;;;;      CMD_TIMEOUT_ERR | ERR_INT (0x00018000) IRQ (INTID 51); SW_RESET_CMD
;;;;      (CLOCK_CONTROL bit 25) clears CMD error status and GICD_ISPENDR1 bit 19
;;;;      before GICC_EOIR.
;;;;   3. SDMMC3 powered+clocked CMD0 -> CMD_COMPLETE (0x00000001) IRQ (INTID 51);
;;;;      W1C bit 0 clears GICD_ISPENDR1 bit 19 before GICC_EOIR.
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
(defconstant +pmc+    #x7000E400)
(defconstant +sdmmc2+ #x700B0200)
(defconstant +sdmmc3+ #x700B0400)
(defconstant +gicd+   #x50041000)
(defconstant +gicc+   #x50042000)
(defconstant +tzram+  #x7C010000)

;; SDHCI register offsets
(defconstant +sd-arg+     #x08)
(defconstant +sd-cmd+     #x0C)
(defconstant +sd-hostctl+ #x28)
(defconstant +sd-clkctl+  #x2C)
(defconstant +sd-intsts+  #x30)
(defconstant +sd-inten+   #x34)
(defconstant +sd-sigen+   #x38)

;; INT_STATUS_EN: CMD_TIMEOUT_ERR (16) | CMD_COMPLETE (0)
(defconstant +sd-inten-val+ #x00010001)
;; INT_SIGNAL_EN: CMD_TIMEOUT_ERR (16) | ERR_INT (15) | CMD_COMPLETE (0)
(defconstant +sd-sigen-val+ #x00018001)

;; T210 GIC-400 INTIDs (32 + SPI)
(defconstant +irq-sdmmc2+ 47) ; SPI 15 -> ISENABLER1 bit 15
(defconstant +irq-sdmmc3+ 51) ; SPI 19 -> ISENABLER1 bit 19

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared state & IRQ log)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100)

(defconstant +done-mark+ #xBEEF0070)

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

(defun attach-sdmmc3-card ()
  ;; Attach a minimal SD card to SDMMC3 so Phase B (powered+clocked CMD0)
  ;; satisfies sdhci-powered-p and raises CMD_COMPLETE.
  (let* ((card (dev.storage.sdhci::sdhci-card sys.nx.soc::*sdmmc3*))
         (med (dev.storage.sdcard::sd-med card)))
    (setf (dev.storage.blk::blk-file med) 0
          (dev.storage.blk::blk-bs med) 512
          (dev.storage.blk::blk-bytes med) (* 2 8192 512)
          (dev.storage.blk::blk-sparse med) 0
          (dev.storage.blk::blk-ovf med) -1
          (dev.storage.sdcard::sd-mmc card) 0
          (dev.storage.sdcard::sd-window card) 0
          (dev.storage.sdcard::sd-blocks card) 8192)
    (dev.storage.sdcard::sd-power-up card)))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 in Secure EL3 (while SCR_EL3.NS == 0!) before dropping to NS EL1h
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; GICD_CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x084 #xFFFFFFFF) ; IGROUPR1: INTID 32..63 (SDMMC2=47, SDMMC3=51)
  (emit-mmio-w32 +gicd+ #x104 #x00088000) ; ISENABLER1: bit 15 (SDMMC2 47) | bit 19 (SDMMC3 51)
  (emit-mmio-w32 +gicd+ #x82C #x01010101) ; ITARGETSR11 (INTIDs 44..47 -> CPU0)
  (emit-mmio-w32 +gicd+ #x830 #x01010101) ; ITARGETSR12 (INTIDs 48..51 -> CPU0)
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

  ;; Branch 1: SDMMC2 (INTID 47) — read INT_STATUS, W1C CMD_TIMEOUT_ERR (bit 16), sample status & ISPENDR1
  (emit (a64-cmp-imm 12 +irq-sdmmc2+))
  (let ((skip-sd2 *emit-pc*))
    (emit 0)
    (emit-imm32 16 +sdmmc2+)
    (emit (a64-ldrw 17 16 +sd-intsts+))
    (emit (a64-strw 17 13 #x10))          ; shared+0x10 = SDMMC2 INT_STATUS on entry
    (emit-imm32 19 #x00010000)
    (emit (a64-strw 19 16 +sd-intsts+))   ; W1C CMD_TIMEOUT_ERR -> clears ERR_INT & SPI 15
    (emit (a64-ldrw 17 16 +sd-intsts+))
    (emit (a64-strw 17 13 #x14))          ; shared+0x14 = SDMMC2 INT_STATUS after W1C
    (emit-imm32 18 +gicd+)
    (emit (a64-ldrw 19 18 #x204))         ; sample GICD_ISPENDR1 before EOIR
    (emit (a64-strw 19 13 #x18))          ; shared+0x18 = GICD_ISPENDR1 after SDMMC2 W1C
    (let ((after *emit-pc*))
      (dev-dma-write32 skip-sd2 (a64-bcond 1 (ash (- after skip-sd2) -2)))))

  ;; Branch 2: SDMMC3 (INTID 51) — distinguish CMD_TIMEOUT_ERR (bit 16) vs CMD_COMPLETE (bit 0)
  (emit (a64-cmp-imm 12 +irq-sdmmc3+))
  (let ((skip-sd3 *emit-pc*))
    (emit 0)
    (emit-imm32 16 +sdmmc3+)
    (emit (a64-ldrw 17 16 +sd-intsts+))
    (let ((to-complete *emit-pc*))
      (emit 0)
      ;; CMD_TIMEOUT_ERR path: save INT_STATUS, clear via SW_RESET_CMD (bit 25 of CLOCK_CONTROL)
      (emit (a64-strw 17 13 #x20))        ; shared+0x20 = SDMMC3 timeout INT_STATUS
      (emit-imm32 19 #x02000000)
      (emit (a64-strw 19 16 +sd-clkctl+)) ; SW_RESET_CMD -> clears CMD errors & SPI 19
      (emit (a64-ldrw 17 16 +sd-intsts+))
      (emit (a64-strw 17 13 #x24))        ; shared+0x24 = SDMMC3 INT_STATUS after SW_RESET_CMD
      (emit-imm32 18 +gicd+)
      (emit (a64-ldrw 19 18 #x204))
      (emit (a64-strw 19 13 #x28))        ; shared+0x28 = GICD_ISPENDR1 after SW_RESET_CMD
      (let ((jmp-done *emit-pc*))
        (emit 0)
        ;; CMD_COMPLETE path: save INT_STATUS, W1C bit 0, sample ISPENDR1
        (let ((complete-pc *emit-pc*))
          (dev-dma-write32 to-complete (a64-tbz 17 16 (ash (- complete-pc to-complete) -2))))
        (emit (a64-strw 17 13 #x30))      ; shared+0x30 = SDMMC3 CMD_COMPLETE INT_STATUS
        (emit-imm32 19 #x00000001)
        (emit (a64-strw 19 16 +sd-intsts+)) ; W1C CMD_COMPLETE -> clears SPI 19
        (emit-imm32 18 +gicd+)
        (emit (a64-ldrw 19 18 #x204))
        (emit (a64-strw 19 13 #x34))      ; shared+0x34 = GICD_ISPENDR1 after SDMMC3 W1C
        (let ((after-sd3 *emit-pc*))
          (dev-dma-write32 jmp-done (a64-b (ash (- after-sd3 jmp-done) -2)))
          (dev-dma-write32 skip-sd3 (a64-bcond 1 (ash (- after-sd3 skip-sd3) -2)))))))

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

  ;; 1. SDMMC2: unpowered CMD0 -> CMD_TIMEOUT_ERR | ERR_INT (INTID 47)
  (emit-mmio-w32 +sdmmc2+ +sd-inten+ +sd-inten-val+)
  (emit-mmio-w32 +sdmmc2+ +sd-sigen+ +sd-sigen-val+)
  (emit-mmio-w32 +sdmmc2+ +sd-arg+   0)
  (emit-mmio-w32 +sdmmc2+ +sd-cmd+   0)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; 2. SDMMC3: unpowered CMD0 -> CMD_TIMEOUT_ERR | ERR_INT (INTID 51), cleared via SW_RESET_CMD
  (emit-mmio-w32 +sdmmc3+ +sd-inten+ +sd-inten-val+)
  (emit-mmio-w32 +sdmmc3+ +sd-sigen+ +sd-sigen-val+)
  (emit-mmio-w32 +sdmmc3+ +sd-arg+   0)
  (emit-mmio-w32 +sdmmc3+ +sd-cmd+   0)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; 3. SDMMC3: enable bus power & SD_CLK, issue CMD0 -> CMD_COMPLETE (INTID 51)
  (emit-mmio-w32 +sdmmc3+ +sd-hostctl+ #x00000100) ; SD_BUS_POWER
  (emit-mmio-w32 +sdmmc3+ +sd-clkctl+  #x00000005) ; INT_CLK_EN | SD_CLK_EN
  (emit-mmio-w32 +sdmmc3+ +sd-arg+     0)
  (emit-mmio-w32 +sdmmc3+ +sd-cmd+     0)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit #xD503207F)) ; WFI

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (attach-sdmmc3-card)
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
  (check "IRQ count (SDMMC2 TIMEOUT + SDMMC3 TIMEOUT + SDMMC3 CMD_COMPLETE)"
         (dev-dma-read32 (+ +shared+ #x04)) 3)
  (check "IRQ 0 was SDMMC2 (INTID 47)" (dev-dma-read32 (+ +irq-log+ #x00)) +irq-sdmmc2+)
  (check "IRQ 1 was SDMMC3 TIMEOUT (INTID 51)" (dev-dma-read32 (+ +irq-log+ #x04)) +irq-sdmmc3+)
  (check "IRQ 2 was SDMMC3 CMD_COMPLETE (INTID 51)" (dev-dma-read32 (+ +irq-log+ #x08)) +irq-sdmmc3+)
  (check "SDMMC2 INT_STATUS CMD_TIMEOUT_ERR|ERR_INT latched"
         (dev-dma-read32 (+ +shared+ #x10)) #x00018000)
  (check "SDMMC2 W1C bit 16 cleared ERR_INT and INT_STATUS"
         (dev-dma-read32 (+ +shared+ #x14)) 0)
  (check "SDMMC2 W1C cleared GICD_ISPENDR1 bit 15 before EOIR"
         (ldb (byte 1 15) (dev-dma-read32 (+ +shared+ #x18))) 0)
  (check "SDMMC3 INT_STATUS CMD_TIMEOUT_ERR|ERR_INT latched"
         (dev-dma-read32 (+ +shared+ #x20)) #x00018000)
  (check "SDMMC3 SW_RESET_CMD cleared ERR_INT and INT_STATUS"
         (dev-dma-read32 (+ +shared+ #x24)) 0)
  (check "SDMMC3 SW_RESET_CMD cleared GICD_ISPENDR1 bit 19 before EOIR"
         (ldb (byte 1 19) (dev-dma-read32 (+ +shared+ #x28))) 0)
  (check "SDMMC3 INT_STATUS CMD_COMPLETE latched"
         (dev-dma-read32 (+ +shared+ #x30)) #x00000001)
  (check "SDMMC3 W1C cleared GICD_ISPENDR1 bit 19 before EOIR"
         (ldb (byte 1 19) (dev-dma-read32 (+ +shared+ #x34))) 0)
  (check "SDMMC2/SDMMC3 IRQ lines cleared"
         (list (dev-irq sys.nx.soc::*sdmmc2*)
               (dev-irq sys.nx.soc::*sdmmc3*))
         '(0 0))
  (check "GICD_ISPENDR1 bits 15/19 cleared"
         (list (ldb (byte 1 15) (r32-mmio (+ +gicd+ #x204)))
               (ldb (byte 1 19) (r32-mmio (+ +gicd+ #x204))))
         '(0 0))
  (check "unmapped MMIO count" *soc-unmapped* 0)
  (format t "nx_ccplex_sdmmc2_sdmmc3_irq: all passed~%"))

(run-test)
