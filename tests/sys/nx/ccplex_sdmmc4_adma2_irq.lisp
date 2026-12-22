;;;; ccplex_sdmmc4_adma2_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; driving SDMMC4 (700B_0600h, GIC SPI 31 / INTID 63) eMMC CMD18 multi-block
;;;; read through a chained 3-descriptor 32-bit ADMA2 scatter-gather table
;;;; (Transfer -> Link -> Transfer+Int+End) with synchronous LIC/GIC-400 Group 1
;;;; IRQ delivery into VBAR_EL1+0x280 without polling soc-irqs in the step loop.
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
(defconstant +gicd+   #x50041000)
(defconstant +gicc+   #x50042000)
(defconstant +tzram+  #x7C010000)
(defconstant +sdmmc4+ #x700B0600)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared state, ADMA2 descriptors & scatter buffers)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100) ; 32-bit word per handled INTID
(defconstant +adma-tbl0+ #x80030000) ; Desc 0 (Transfer 512B), Desc 1 (Link -> tbl1)
(defconstant +adma-tbl1+ #x80030100) ; Desc 2 (Transfer 512B | Int | End)
(defconstant +dma-buf0+  #x80040000) ; Block 0 destination
(defconstant +dma-buf1+  #x80050000) ; Block 1 destination

;; T210 GIC-400 SDMMC4 INTID (32 + SPI 31 = 63)
(defconstant +irq-sdmmc4+ 63)

;; SDHCI register offsets
(defconstant +sd-blksize+  #x04)
(defconstant +sd-arg+      #x08)
(defconstant +sd-cmd+      #x0C)
(defconstant +sd-hostctl+  #x28)
(defconstant +sd-clkctl+   #x2C)
(defconstant +sd-intsts+   #x30)
(defconstant +sd-inten+    #x34)
(defconstant +sd-sigen+    #x38)
(defconstant +sd-admalo+   #x58)
(defconstant +sd-admahi+   #x5C)

;; CMD_COMPLETE (0) | XFER_COMPLETE (1) | DMA_INT (3)
(defconstant +sd-irq-mask+ #x0000000B)

(defconstant +init-mark+ #xCAFE0065)
(defconstant +done-mark+ #xBEEF0065)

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
  ;; ORR Wd, Wn, Wm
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

(defun attach-emmc (blk0 blk1)
  (let* ((card (dev.storage.sdhci::sdhci-card sys.nx.soc::*sdmmc4*))
         (med (dev.storage.sdcard::sd-med card)))
    (setf (dev.storage.blk::blk-file med) 0
          (dev.storage.blk::blk-bs med) 512
          (dev.storage.blk::blk-bytes med) (* 2 8192 512)
          (dev.storage.blk::blk-sparse med) 0
          (dev.storage.blk::blk-ovf med) -1
          (dev.storage.blk::blk-overlay med) sys.nx.soc::+sd-overlay-base+
          (dev.storage.sdcard::sd-mmc card) 1
          (dev.storage.sdcard::sd-window card) 0
          (dev.storage.sdcard::sd-blocks card) 8192)
    (dev.storage.sdcard::sd-mmc-power-up card)
    (seed-overlay-sector 0 blk0)
    (seed-overlay-sector 1 blk1)
    ;; Mark overlay blocks 0 and 1 as written (bits 0..1 = 0x03)
    (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ dev.storage.blk::+blk-overlay-map+) #x03)
    ;; Assert bus power & clock before card init so EL1's HOST_CONTROL write does not reset card state
    (w32-mmio (+ +sdmmc4+ +sd-hostctl+) #x00000110) ; Bus power | ADMA2 32-bit
    (w32-mmio (+ +sdmmc4+ +sd-clkctl+)  #x00000005)
    ;; Put card in TRAN state and select BOOT0 partition for CMD18 (EXT_CSD[179] = 0x49)
    (dev.storage.sdcard::sd-command card 1 #x40FF8080)
    (dev.storage.sdcard::sd-command card 2 0)
    (dev.storage.sdcard::sd-command card 3 (ash 1 16))
    (dev.storage.sdcard::sd-command card 7 (ash 1 16))
    (dev.storage.sdcard::sd-command card 6 (logior (ash 3 24) (ash 179 16) (ash #x49 8)))
    card))

(defun stage-adma2-descriptors ()
  ;; Desc 0 at +adma-tbl0+: Valid(0) | Tran(2<<4) | len=512 -> +dma-buf0+
  (dev-dma-write32 (+ +adma-tbl0+ 0) (logior (ash 512 16) #x21))
  (dev-dma-write32 (+ +adma-tbl0+ 4) +dma-buf0+)
  ;; Desc 1 at +adma-tbl0+8: Valid(0) | Link(3<<4) -> +adma-tbl1+
  (dev-dma-write32 (+ +adma-tbl0+ 8) #x31)
  (dev-dma-write32 (+ +adma-tbl0+ 12) +adma-tbl1+)
  ;; Desc 2 at +adma-tbl1+: Valid(0) | End(1) | Int(2) | Tran(2<<4) | len=512 -> +dma-buf1+
  (dev-dma-write32 (+ +adma-tbl1+ 0) (logior (ash 512 16) #x27))
  (dev-dma-write32 (+ +adma-tbl1+ 4) +dma-buf1+))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 from Secure EL3 (while SCR_EL3.NS == 0!) before dropping to NS EL1h
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; GICD_CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x084 #xFFFFFFFF) ; IGROUPR1: INTID 32..63 -> Group 1 (SDMMC4 = INTID 63)
  (emit-mmio-w32 +gicd+ #x104 #x80000000) ; ISENABLER1: bit 31 (INTID 63, SPI 31)
  (emit-mmio-w32 +gicd+ #x83C #x01010101) ; ITARGETSR15 (INTIDs 60..63 -> CPU0)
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

  ;; If INTID == 63 (SDMMC4), record and W1C clear INT_STATUS
  (emit (a64-cmp-imm 12 +irq-sdmmc4+))
  (let ((skip *emit-pc*))
    (emit 0)
    (emit-imm32 16 +sdmmc4+)
    (emit (a64-ldrw 17 16 +sd-intsts+))   ; w17 = INT_STATUS
    (emit (a64-ldrw 18 13 #x14))          ; w18 = seen INT_STATUS mask
    (emit (a64-orrw 18 18 17))
    (emit (a64-strw 18 13 #x14))
    (emit (a64-strw 17 16 +sd-intsts+))   ; W1C clear -> synchronously clears SPI 31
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

  ;; Enable SDMMC4 interrupts (CMD_COMPLETE | XFER_COMPLETE | DMA_INT) and unmask IRQs
  (emit-mmio-w32 +sdmmc4+ +sd-hostctl+ #x00000110) ; Bus power | ADMA2 32-bit
  (emit-mmio-w32 +sdmmc4+ +sd-clkctl+  #x00000005)
  (emit-mmio-w32 +sdmmc4+ +sd-inten+   +sd-irq-mask+)
  (emit-mmio-w32 +sdmmc4+ +sd-sigen+   +sd-irq-mask+)
  (emit +insn-daifclr+)

  ;; Program chained ADMA2 descriptor table and launch CMD18 (2x 512B blocks) + Auto CMD12
  (emit-mmio-w32 +sdmmc4+ +sd-admahi+  0)
  (emit-mmio-w32 +sdmmc4+ +sd-admalo+  +adma-tbl0+)
  (emit-mmio-w32 +sdmmc4+ +sd-blksize+ (logior (ash 2 16) 512))
  (emit-mmio-w32 +sdmmc4+ +sd-arg+     0)
  (emit-mmio-w32 +sdmmc4+ +sd-cmd+     #x123A0037) ; CMD18 + DATA + R1, DMA|BCNT|ACMD12|RD|MULTI

  ;; Absorb already-pending SDMMC4 SPI 31 IRQ with NOPs (never WFI)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; Save post-transfer ADMA_SYS_ADDR_LO (shared+0x18) and BLOCK_COUNT/SIZE (shared+0x1C)
  (emit-imm32 0 +sdmmc4+)
  (emit-imm32 2 +shared+)
  (emit (a64-ldrw 1 0 +sd-admalo+))
  (emit (a64-strw 1 2 #x18))
  (emit (a64-ldrw 1 0 +sd-blksize+))
  (emit (a64-strw 1 2 #x1C))

  ;; Completion marker and park in WFI
  (emit-mmio-w32 +shared+ #x10 +done-mark+)
  (emit #xD503207F))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 192) (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 4)
    (dev-dma-write32 (+ +dma-buf0+ (* i 4)) 0)
    (dev-dma-write32 (+ +dma-buf1+ (* i 4)) 0))

  (let ((blk0 '(#x20494645 #x54524150 #x00010000 #x0000005C))  ; "EFI PART", rev 1.0, size 92
        (blk1 '(#x504B3231 #x80040000 #x00000002 #xCAFE0065))) ; "PK21", buf0, ver 2, cookie
    (attach-emmc blk0 blk1)
    (stage-adma2-descriptors)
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

    ;; Do NOT call sys.nx.soc::soc-irqs here: proves soc-sdmmc-write propagates SPI 31 synchronously.
    (let ((c0 (aref *ccplex* 0)))
      (dotimes (i 2000)
        (declare (ignore i))
        (when (and (= (dev-dma-read32 (+ +shared+ #x10)) +done-mark+)
                   (/= (a64-wait c0) 0))
          (return))
        (ccplex-step)))

    (check "EL1 init marker" (dev-dma-read32 (+ +shared+ #x00)) +init-mark+)
    (check "completion marker" (dev-dma-read32 (+ +shared+ #x10)) +done-mark+)
    (check "SDMMC4 ADMA2 IRQ count" (dev-dma-read32 (+ +shared+ #x04)) 1)
    (check "IRQ was SDMMC4 SPI 31 (INTID 63)" (dev-dma-read32 (+ +irq-log+ #x00)) +irq-sdmmc4+)
    (check "INT_STATUS saw CMD_COMPLETE|XFER_COMPLETE|DMA_INT"
           (dev-dma-read32 (+ +shared+ #x14)) +sd-irq-mask+)
    (check "ADMA2 desc 0 transferred block 0 to buf0" (read-words +dma-buf0+ 4) blk0)
    (check "ADMA2 link desc 1 + desc 2 transferred block 1 to buf1" (read-words +dma-buf1+ 4) blk1)
    (check "ADMA_SYS_ADDR_LO advanced across link to tbl1"
           (dev-dma-read32 (+ +shared+ #x18)) +adma-tbl1+)
    (check "BLOCK_COUNT decremented to 0"
           (ldb (byte 16 16) (dev-dma-read32 (+ +shared+ #x1C))) 0)
    (check "SDMMC4 IRQ line cleared" (dev-irq sys.nx.soc::*sdmmc4*) 0)
    (check "SDMMC4 INT_STATUS cleared" (r32-mmio (+ +sdmmc4+ +sd-intsts+)) 0)
    (check "GICD_ISPENDR1 bit 31 cleared" (ldb (byte 1 31) (r32-mmio (+ +gicd+ #x204))) 0)
    (check "unmapped MMIO count" *soc-unmapped* 0)
    (format t "nx_ccplex_sdmmc4_adma2_irq: all passed~%")))

(run-test)
