;;;; ccplex_sdmmc1_sdma_cd_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying SD-card detect falling-edge IRQ on GPIO PZ1 (bank 6, GIC SPI 89 /
;;;; INTID 121) with synchronous INT_CLR deassertion, followed by SDMMC1
;;;; (700B_0000h, GIC SPI 14 / INTID 46) SD-card multi-block CMD18 read via
;;;; 32-bit SDMA crossing a 4 KiB boundary (DMA_INT pause -> handler resumes by
;;;; writing updated SDMA_SYS_ADDR -> XFER_COMPLETE IRQ).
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
(defconstant +gpio+   #x6000D000)
(defconstant +pmc+    #x7000E400)
(defconstant +gicd+   #x50041000)
(defconstant +gicc+   #x50042000)
(defconstant +tzram+  #x7C010000)
(defconstant +sdmmc1+ #x700B0000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared state, SDMA 4 KiB-straddling buffers)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100) ; 32-bit word per handled INTID
(defconstant +dma-buf0+  #x8003FE00) ; Block 0 (512B): 0x8003FE00..0x8003FFFF
(defconstant +dma-buf1+  #x80040000) ; Block 1 (512B): starts on 4 KiB boundary

;; T210 GIC-400 INTIDs
(defconstant +irq-sdmmc1+ 46)  ; 32 + SPI 14
(defconstant +irq-gpio6+  121) ; 32 + SPI 89 (Port Y..BB, includes PZ1)

;; GPIO Port Z (port 25 = bank 6, offset +0x04) register offsets from +gpio+
(defconstant +gpio-z-cnf+     #x604)
(defconstant +gpio-z-oe+      #x614)
(defconstant +gpio-z-in+      #x634)
(defconstant +gpio-z-int-sta+ #x644)
(defconstant +gpio-z-int-enb+ #x654)
(defconstant +gpio-z-int-lvl+ #x664)
(defconstant +gpio-z-int-clr+ #x674)

;; SDHCI register offsets
(defconstant +sd-sdma+    #x00)
(defconstant +sd-blksize+ #x04)
(defconstant +sd-arg+     #x08)
(defconstant +sd-cmd+     #x0C)
(defconstant +sd-hostctl+ #x28)
(defconstant +sd-clkctl+  #x2C)
(defconstant +sd-intsts+  #x30)
(defconstant +sd-inten+   #x34)
(defconstant +sd-sigen+   #x38)

;; CMD_COMPLETE (0) | XFER_COMPLETE (1) | DMA_INT (3)
(defconstant +sd-irq-mask+ #x0000000B)

(defconstant +init-mark+ #xCAFE0066)
(defconstant +done-mark+ #xBEEF0066)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))
(defun r32-mmio (pa) (soc-read32 pa))

(defun read-words (pa count)
  (loop for i below count collect (dev-dma-read32 (+ pa (* 4 i)))))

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
(defun a64-orrw (rd rn rm)
  (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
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
(defun a64-tbz (rt bit off)  (logior #x36000000 (ash (logand bit #x1F) 19) (ash (logand off #x3FFF) 5) rt))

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

(defun seed-overlay-sector (blk words)
  (let ((base (+ sys.nx.soc::+sd-overlay-base+ (* blk 512))))
    (dotimes (i 512) (wmem-write 8 (+ base i) 0))
    (loop for w in words for wi from 0 do
      (dotimes (bi 4)
        (wmem-write 8 (+ base (* wi 4) bi) (ldb (byte 8 (* 8 bi)) w))))))

(defun attach-sd-card (blk0 blk1)
  (let* ((card (dev.storage.sdhci::sdhci-card sys.nx.soc::*sdmmc1*))
         (med (dev.storage.sdcard::sd-med card)))
    (setf (dev.storage.blk::blk-file med) 0
          (dev.storage.blk::blk-bs med) 512
          (dev.storage.blk::blk-bytes med) (* 2 8192 512)
          (dev.storage.blk::blk-sparse med) 0
          (dev.storage.blk::blk-ovf med) -1
          (dev.storage.blk::blk-overlay med) sys.nx.soc::+sd-overlay-base+
          (dev.storage.sdcard::sd-mmc card) 0
          (dev.storage.sdcard::sd-window card) 0
          (dev.storage.sdcard::sd-blocks card) 8192)
    (dev.storage.sdcard::sd-power-up card)
    (seed-overlay-sector 0 blk0)
    (seed-overlay-sector 1 blk1)
    ;; Mark overlay blocks 0 and 1 as written (bits 0..1 = 0x03)
    (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ dev.storage.blk::+blk-overlay-map+) #x03)
    ;; Assert bus power & clock before card init so EL1's HOST_CONTROL write preserves card state
    (w32-mmio (+ +sdmmc1+ +sd-hostctl+) #x00000100) ; Bus power | SDMA (DMA Select = 00b)
    (w32-mmio (+ +sdmmc1+ +sd-clkctl+)  #x00000005)
    ;; Standard SDHC init sequence -> TRAN state
    (dev.storage.sdcard::sd-command card 0 0)
    (dev.storage.sdcard::sd-command card 8 #x000001AA)
    (dev.storage.sdcard::sd-command card 55 0)
    (dev.storage.sdcard::sd-command card 41 #x40300000)
    (dev.storage.sdcard::sd-command card 2 0)
    (dev.storage.sdcard::sd-command card 3 0)
    (let ((rca (ash (aref (dev.storage.sdcard::sd-resp card) 0) -16)))
      (dev.storage.sdcard::sd-command card 7 (ash rca 16)))
    card))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 from Secure EL3 (while SCR_EL3.NS == 0!) before dropping to NS EL1h
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; GICD_CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x084 #xFFFFFFFF) ; IGROUPR1: INTID 32..63 -> Group 1 (SDMMC1 = INTID 46)
  (emit-mmio-w32 +gicd+ #x08C #xFFFFFFFF) ; IGROUPR3: INTID 96..127 -> Group 1 (GPIO6 = INTID 121)
  (emit-mmio-w32 +gicd+ #x104 #x00004000) ; ISENABLER1: bit 14 (INTID 46, SPI 14)
  (emit-mmio-w32 +gicd+ #x10C #x02000000) ; ISENABLER3: bit 25 (INTID 121, SPI 89)
  (emit-mmio-w32 +gicd+ #x82C #x01010101) ; ITARGETSR11 (INTIDs 44..47 -> CPU0)
  (emit-mmio-w32 +gicd+ #x878 #x01010101) ; ITARGETSR30 (INTIDs 120..123 -> CPU0)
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
  (emit (a64-strw 12 13 #x08))            ; shared+0x08 = last INTID

  ;; Branch 1: INTID == 121 (GPIO bank 6, PZ1 card detect)
  (emit (a64-cmp-imm 12 +irq-gpio6+))
  (let ((skip-gpio *emit-pc*))
    (emit 0)
    (emit-imm32 16 +gpio+)
    (emit (a64-movz 17 2 0))
    (emit (a64-strw 17 16 +gpio-z-int-clr+)) ; W1C clears INT_STA and SPI 89 synchronously
    (emit (a64-strw 17 13 #x0C))             ; shared+0x0C = CD IRQ handled flag
    (let ((after *emit-pc*))
      (dev-dma-write32 skip-gpio (a64-bcond 1 (ash (- after skip-gpio) -2))))) ; B.NE

  ;; Branch 2: INTID == 46 (SDMMC1)
  (emit (a64-cmp-imm 12 +irq-sdmmc1+))
  (let ((skip-sd *emit-pc*))
    (emit 0)
    (emit-imm32 16 +sdmmc1+)
    (emit (a64-ldrw 17 16 +sd-intsts+))      ; w17 = INT_STATUS
    (emit (a64-ldrw 18 13 #x14))             ; w18 = seen INT_STATUS mask
    (emit (a64-orrw 18 18 17))
    (emit (a64-strw 18 13 #x14))
    (emit (a64-strw 17 16 +sd-intsts+))      ; W1C clear INT_STATUS
    ;; If DMA_INT (bit 3) is set, record SDMA_SYS_ADDR and write it back to resume SDMA
    (let ((no-dma *emit-pc*))
      (emit 0)
      (emit (a64-ldrw 19 16 +sd-sdma+))      ; w19 = paused SDMA_SYS_ADDR (0x80040000)
      (emit (a64-strw 19 13 #x18))           ; shared+0x18 = paused SDMA_SYS_ADDR
      (emit (a64-strw 19 16 +sd-sdma+))      ; write SDMA_SYS_ADDR to resume transfer
      (let ((after-dma *emit-pc*))
        (dev-dma-write32 no-dma (a64-tbz 17 3 (ash (- after-dma no-dma) -2)))))
    (let ((after *emit-pc*))
      (dev-dma-write32 skip-sd (a64-bcond 1 (ash (- after skip-sd) -2))))) ; B.NE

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

  ;; Configure GPIO PZ1 as input, falling-edge interrupt (bit 9 = EDGE, bit 1 = 0 falling)
  (emit-mmio-w32 +gpio+ +gpio-z-cnf+     #x00000002)
  (emit-mmio-w32 +gpio+ +gpio-z-oe+      #x00000000)
  (emit-mmio-w32 +gpio+ +gpio-z-int-lvl+ #x00000200)
  (emit-mmio-w32 +gpio+ +gpio-z-int-clr+ #x00000002)
  (emit-mmio-w32 +gpio+ +gpio-z-int-enb+ #x00000002)

  ;; Enable SDMMC1 interrupts (CMD_COMPLETE | XFER_COMPLETE | DMA_INT) and unmask IRQs
  (emit-mmio-w32 +sdmmc1+ +sd-hostctl+ #x00000100) ; Bus power | SDMA (DMA Select = 00b)
  (emit-mmio-w32 +sdmmc1+ +sd-clkctl+  #x00000005)
  (emit-mmio-w32 +sdmmc1+ +sd-inten+   +sd-irq-mask+)
  (emit-mmio-w32 +sdmmc1+ +sd-sigen+   +sd-irq-mask+)
  (emit +insn-daifclr+)

  ;; Signal ready for host card-insert falling edge on PZ1
  (emit-mmio-w32 +shared+ #x00 +init-mark+)

  ;; Wait for GPIO PZ1 card-detect IRQ handler to set shared+0x0C
  (emit-imm32 2 +shared+)
  (let ((wait-cd *emit-pc*))
    (emit (a64-ldrw 1 2 #x0C))
    (emit (a64-cmp-imm 1 0))
    (emit (a64-bcond 0 (ash (- wait-cd *emit-pc*) -2)))) ; B.EQ wait-cd

  ;; Launch SDMMC1 CMD18 (2x 512B blocks) starting at 0x8003FE00 (crosses 4 KiB boundary at 0x80040000)
  (emit-mmio-w32 +sdmmc1+ +sd-sdma+    +dma-buf0+)
  (emit-mmio-w32 +sdmmc1+ +sd-blksize+ (logior (ash 0 12) (ash 2 16) 512)) ; 4 KiB boundary, 2 blocks, 512B
  (emit-mmio-w32 +sdmmc1+ +sd-arg+     0)
  (emit-mmio-w32 +sdmmc1+ +sd-cmd+     #x123A0037) ; CMD18 + DATA + R1, DMA|BCNT|ACMD12|RD|MULTI

  ;; Absorb SDMA DMA_INT pause IRQ (resumes inside handler) and XFER_COMPLETE IRQ with NOPs
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; Save post-transfer BLOCK_COUNT/SIZE (shared+0x1C) and completion marker
  (emit-imm32 0 +sdmmc1+)
  (emit-imm32 2 +shared+)
  (emit (a64-ldrw 1 0 +sd-blksize+))
  (emit (a64-strw 1 2 #x1C))
  (emit-mmio-w32 +shared+ #x10 +done-mark+)
  (emit #xD503207F)) ; WFI

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 192) (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 4)
    (dev-dma-write32 (+ +dma-buf0+ (* i 4)) 0)
    (dev-dma-write32 (+ +dma-buf1+ (* i 4)) 0))

  (let ((blk0 '(#x304B4C42 #x414D4453 #x00010000 #xCAFE0066))  ; "BLK0", "SDMA", v1, cookie
        (blk1 '(#x314B4C42 #x344B4258 #x80040000 #xBEEF0066))  ; "BLK1", "XBK4", buf1, cookie
        (inserted nil))
    (attach-sd-card blk0 blk1)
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
        ;; Once EL1 has enabled GPIO PZ1 falling-edge IRQ, drive PZ1 LOW (SD card inserted).
        (when (and (not inserted) (= (dev-dma-read32 (+ +shared+ #x00)) +init-mark+))
          (setq inserted t)
          (dev.soc.tegra::tgpio-drive sys.nx.soc::*gpio* sys.nx.soc::+port-z+ 2 0)
          (sys.nx.soc::soc-irqs))
        (when (and (= (dev-dma-read32 (+ +shared+ #x10)) +done-mark+)
                   (/= (a64-wait c0) 0))
          (return))
        (ccplex-step)))

    (check "EL1 init marker" (dev-dma-read32 (+ +shared+ #x00)) +init-mark+)
    (check "completion marker" (dev-dma-read32 (+ +shared+ #x10)) +done-mark+)
    (check "IRQ count (GPIO6 CD + SDMMC1 DMA_INT + XFER_COMPLETE)"
           (dev-dma-read32 (+ +shared+ #x04)) 3)
    (check "IRQ 0 was GPIO6 PZ1 card-detect SPI 89 (INTID 121)"
           (dev-dma-read32 (+ +irq-log+ #x00)) +irq-gpio6+)
    (check "IRQ 1 was SDMMC1 SDMA pause SPI 14 (INTID 46)"
           (dev-dma-read32 (+ +irq-log+ #x04)) +irq-sdmmc1+)
    (check "IRQ 2 was SDMMC1 XFER_COMPLETE SPI 14 (INTID 46)"
           (dev-dma-read32 (+ +irq-log+ #x08)) +irq-sdmmc1+)
    (check "INT_STATUS saw CMD_COMPLETE|XFER_COMPLETE|DMA_INT"
           (dev-dma-read32 (+ +shared+ #x14)) +sd-irq-mask+)
    (check "SDMA paused at 4 KiB boundary (0x80040000)"
           (dev-dma-read32 (+ +shared+ #x18)) +dma-buf1+)
    (check "SDMA block 0 transferred to 0x8003FE00" (read-words +dma-buf0+ 4) blk0)
    (check "SDMA resumed and transferred block 1 to 0x80040000" (read-words +dma-buf1+ 4) blk1)
    (check "BLOCK_COUNT decremented to 0"
           (ldb (byte 16 16) (dev-dma-read32 (+ +shared+ #x1C))) 0)
    (check "GPIO PZ1 INT_STA cleared" (r32-mmio (+ +gpio+ +gpio-z-int-sta+)) 0)
    (check "GICD_ISPENDR3 bit 25 (GPIO6 SPI 89) cleared"
           (ldb (byte 1 25) (r32-mmio (+ +gicd+ #x20C))) 0)
    (check "SDMMC1 IRQ line cleared" (dev-irq sys.nx.soc::*sdmmc1*) 0)
    (check "SDMMC1 INT_STATUS cleared" (r32-mmio (+ +sdmmc1+ +sd-intsts+)) 0)
    (check "GICD_ISPENDR1 bit 14 (SDMMC1 SPI 14) cleared"
           (ldb (byte 1 14) (r32-mmio (+ +gicd+ #x204))) 0)
    (check "unmapped MMIO count" *soc-unmapped* 0)
    (format t "nx_ccplex_sdmmc1_sdma_cd_irq: all passed~%")))

(run-test)
