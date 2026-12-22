;;;; ccplex_apbdma_adv_ape_sema.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying uncovered Tegra X1 APB-DMA, APE AMISC arbitrated semaphore, and
;;;; ADMA soft-reset behaviors:
;;;;   1. APB-DMA (6002_0000h): CHAN_WT_REG0..3 (+044h..+050h) reset defaults,
;;;;      AHB_DATA_SWAP XOR APB_DATA_SWAP 32-bit byte-swap (both directions and
;;;;      both-set cancellation), CSR.HOLD (bit 29) pinning AHB_PTR across a
;;;;      multi-word block, INTR_ENB=0 routing EOC to IRQ_STA_COP (+018h) only,
;;;;      IRQ_MASK_CLR/SET gating, and INTR_ENB=1 firing GIC SPI 108 (INTID 140)
;;;;      on ch4 with W1C clear in the NS EL1h IRQ handler.
;;;;   2. APE AMISC (702E_C000h): arbitrated semaphore contention and atomic
;;;;      handoff between CPU (+028h/+02Ch/+030h/+044h) and ADSP (+034h/+038h/
;;;;      +03Ch/+040h).
;;;;   3. APE ADMA (702E_2000h): per-channel SOFT_RESET (+004h) clearing CMD/
;;;;      INT_STATUS/GLOBAL_INT_STATUS, and GLOBAL_SOFT_RESET (+C04h) clearing
;;;;      global and per-channel interrupt state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+    #xFFFFFFFF)
(defconstant +flow+   #x60007000)
(defconstant +car+    #x60006000)
(defconstant +sb+     #x6000C000)
(defconstant +apbdma+ #x60020000)
(defconstant +pmc+    #x7000E400)
(defconstant +adma+   #x702E2000)
(defconstant +amisc+  #x702EC000)
(defconstant +gicd+   #x50041000)
(defconstant +gicc+   #x50042000)
(defconstant +tzram+  #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results mailbox, DMA buffers)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80014000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +dma-buf+   #x80021000)

(defconstant +done-mark+ #xBEEF0082)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))

;; Minimal AArch64 encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm)
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-mov-sp (rn)        (logior #x91000000 (ash rn 5) 31))
(defun a64-msr-vbar-el1 (rt)  (logior #xD518C000 rt))
(defun a64-msr-hcr-el2 (rt)   (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)   (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)   (logior #xD51E4020 rt))

(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-nop+     #xD503201F)
(defconstant +insn-daifclr+ #xD50342FF) ; DAIFClr #2 (unmask IRQ)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)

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

(defun emit-save-read (base off shared-off)
  (emit-imm32 0 base)
  (emit (a64-ldrw 1 0 off))
  (emit-imm32 2 +shared+)
  (emit (a64-strw 1 2 shared-off)))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 SPI 108 (APB-DMA ch4, INTID 140) in Secure EL3 BEFORE SCR_EL3.NS=1
  (emit-mmio-w32 +gicd+ #x000 3)          ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x090 #x00001000) ; GICD_IGROUPR4 bit 12 -> Group 1
  (emit-mmio-w32 +gicd+ #x110 #x00001000) ; GICD_ISENABLER4 bit 12 -> enable INTID 140
  (emit-mmio-w32 +gicd+ #x88C #x00000001) ; GICD_ITARGETSR35 byte 0 -> CPU 0
  (emit-mmio-w32 +gicc+ #x004 #xFF)       ; GICC_PMR = 0xFF
  (emit-mmio-w32 +gicc+ #x000 3)          ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Drop to NS EL1h in DRAM
  (emit-imm32 0 #x80000000)              ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x401)                    ; SCR_EL3.RW | SCR_EL3.NS
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 #x3C5)                    ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-irq-handler ()
  ;; VBAR_EL1 + 0x280: Current EL with SPx, IRQ
  (emit-at (+ +vbar-base+ #x280) t)
  ;; Read GICC_IAR (INTID 140 = APB-DMA ch4)
  (emit-imm32 0 +gicc+)
  (emit (a64-ldrw 1 0 #x00C))
  (emit-imm32 2 +shared+)
  (emit (a64-strw 1 2 #x80))
  ;; Snapshot IRQ_STA_CPU before W1C
  (emit-imm32 3 +apbdma+)
  (emit (a64-ldrw 4 3 #x014))
  (emit (a64-strw 4 2 #x84))
  ;; W1C APB-DMA ch4 STA.ISE_EOC (bit 30)
  (emit-imm32 4 #x40000000)
  (emit (a64-strw 4 3 #x1104))
  ;; Snapshot IRQ_STA_CPU after W1C
  (emit (a64-ldrw 4 3 #x014))
  (emit (a64-strw 4 2 #x88))
  ;; Increment IRQ count
  (emit (a64-ldrw 4 2 #x8C))
  (emit (a64-addw-imm 4 4 1))
  (emit (a64-strw 4 2 #x8C))
  ;; End of interrupt
  (emit (a64-strw 1 0 #x010))
  (emit +insn-eret+))

(defun emit-el1-main ()
  (emit-at +el1-code+ t)
  ;; Setup SP_EL1 and VBAR_EL1
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)

  ;; 1. Verify APB-DMA CHAN_WT_REG0..3 reset values
  (emit-save-read +apbdma+ #x044 #x04)
  (emit-save-read +apbdma+ #x048 #x08)
  (emit-save-read +apbdma+ #x04C #x0C)
  (emit-save-read +apbdma+ #x050 #x10)

  ;; 2. APB-DMA global enable + 32-bit byte-swap tests via PMC_SCRATCH1 (+054h)
  (emit-mmio-w32 +apbdma+ #x000 #x80000000) ; COMMAND.GEN = 1

  ;; 2a. to-dev ch0: AHB_DATA_SWAP=1, APB_DATA_SWAP=0 -> 0x11223344 becomes 0x44332211
  (emit-mmio-w32 +apbdma+ #x1010 +dma-buf+)
  (emit-mmio-w32 +apbdma+ #x1014 #x2E000000)
  (emit-mmio-w32 +apbdma+ #x1018 (+ +pmc+ #x054))
  (emit-mmio-w32 +apbdma+ #x101C #x20010000)
  (emit-mmio-w32 +apbdma+ #x1020 0)
  (emit-mmio-w32 +apbdma+ #x1000 #x98000000) ; ENB | DIR | ONCE
  (emit-save-read +pmc+ #x054 #x14)
  (emit-mmio-w32 +apbdma+ #x1004 #x40000000) ; W1C ISE_EOC

  ;; 2b. from-dev ch0: AHB_DATA_SWAP=0, APB_DATA_SWAP=1 -> 0x44332211 becomes 0x11223344
  (emit-mmio-w32 +apbdma+ #x1010 (+ +dma-buf+ 4))
  (emit-mmio-w32 +apbdma+ #x1014 #x26000000)
  (emit-mmio-w32 +apbdma+ #x1018 (+ +pmc+ #x054))
  (emit-mmio-w32 +apbdma+ #x101C #x28010000)
  (emit-mmio-w32 +apbdma+ #x1020 0)
  (emit-mmio-w32 +apbdma+ #x1000 #x88000000) ; ENB | ONCE
  (emit-save-read +dma-buf+ 4 #x18)
  (emit-mmio-w32 +apbdma+ #x1004 #x40000000)

  ;; 2c. to-dev ch0: AHB_DATA_SWAP=1, APB_DATA_SWAP=1 -> XOR=0, unswapped 0x11223344
  (emit-mmio-w32 +apbdma+ #x1010 +dma-buf+)
  (emit-mmio-w32 +apbdma+ #x1014 #x2E000000)
  (emit-mmio-w32 +apbdma+ #x1018 (+ +pmc+ #x054))
  (emit-mmio-w32 +apbdma+ #x101C #x28010000)
  (emit-mmio-w32 +apbdma+ #x1020 0)
  (emit-mmio-w32 +apbdma+ #x1000 #x98000000)
  (emit-save-read +pmc+ #x054 #x1C)
  (emit-mmio-w32 +apbdma+ #x1004 #x40000000)

  ;; 3. APB-DMA ch3: CSR.HOLD (bit 29) pins AHB_PTR; INTR_ENB=0 routes EOC to IRQ_STA_COP
  (emit-mmio-w32 +apbdma+ #x020 #x00000018) ; IRQ_MASK_SET ch3 | ch4
  (emit-mmio-w32 +apbdma+ #x10D0 (+ +dma-buf+ 8))
  (emit-mmio-w32 +apbdma+ #x10D4 #x26000000) ; INTR_ENB=0
  (emit-mmio-w32 +apbdma+ #x10D8 (+ +pmc+ #x054))
  (emit-mmio-w32 +apbdma+ #x10DC #x20010000)
  (emit-mmio-w32 +apbdma+ #x10E0 4)          ; 8 bytes (2 words)
  (emit-mmio-w32 +apbdma+ #x10C0 #xF8000000) ; ENB | IE_EOC | HOLD | DIR | ONCE
  (emit-save-read +pmc+ #x054 #x20)          ; must stay word0 (0xCAFEBABE), not word1
  (emit-save-read +apbdma+ #x018 #x24)       ; IRQ_STA_COP = 0x08
  (emit-save-read +apbdma+ #x014 #x28)       ; IRQ_STA_CPU = 0x00
  (emit-mmio-w32 +apbdma+ #x10C4 #x40000000) ; W1C ch3 ISE_EOC
  (emit-save-read +apbdma+ #x018 #x2C)       ; IRQ_STA_COP = 0x00

  ;; 4. APB-DMA IRQ_MASK_CLR gating + ch4 CPU IRQ (GIC SPI 108 / INTID 140)
  (emit-mmio-w32 +apbdma+ #x024 #x00000010) ; mask ch4
  (emit-save-read +apbdma+ #x01C #x30)       ; IRQ_MASK = 0x08
  (emit-mmio-w32 +apbdma+ #x1110 +dma-buf+)
  (emit-mmio-w32 +apbdma+ #x1114 #xA6000000) ; INTR_ENB=1
  (emit-mmio-w32 +apbdma+ #x1118 (+ +pmc+ #x054))
  (emit-mmio-w32 +apbdma+ #x111C #x20010000)
  (emit-mmio-w32 +apbdma+ #x1120 0)
  (emit-mmio-w32 +apbdma+ #x1100 #xD8000000) ; ENB | IE_EOC | DIR | ONCE
  (emit-save-read +apbdma+ #x014 #x34)       ; IRQ_STA_CPU = 0 while masked
  (emit-mmio-w32 +apbdma+ #x020 #x00000010) ; unmask ch4 -> assert GIC SPI 108
  (emit +insn-daifclr+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; 5. APE AMISC arbitrated semaphore CPU acquire (bits 0 and 2)
  (emit-mmio-w32 +amisc+ #x02C #x05)
  (emit-save-read +amisc+ #x028 #x40)

  ;; 6. APE ADMA per-channel soft reset (+004h) and global soft reset (+C04h)
  (emit-mmio-w32 +adma+ #x080 1)             ; ch1 CMD enable
  (emit-mmio-w32 +adma+ #x094 1)             ; ch1 INT_SET
  (emit-save-read +adma+ #x08C #x50)         ; ch1 STATUS = 1
  (emit-save-read +adma+ #x090 #x54)         ; ch1 INT_STATUS = 1
  (emit-save-read +adma+ #xC20 #x58)         ; GLOBAL_INT_STATUS = 2
  (emit-mmio-w32 +adma+ #x084 1)             ; ch1 SOFT_RESET
  (emit-save-read +adma+ #x08C #x5C)         ; ch1 STATUS = 0
  (emit-save-read +adma+ #x090 #x60)         ; ch1 INT_STATUS = 0
  (emit-save-read +adma+ #xC20 #x64)         ; GLOBAL_INT_STATUS = 0
  (emit-mmio-w32 +adma+ #xC28 #x03)          ; GLOBAL_INT_SET ch0 | ch1
  (emit-save-read +adma+ #xC20 #x68)         ; GLOBAL_INT_STATUS = 3
  (emit-mmio-w32 +adma+ #xC04 1)             ; GLOBAL_SOFT_RESET
  (emit-save-read +adma+ #xC20 #x6C)         ; GLOBAL_INT_STATUS = 0
  (emit-save-read +adma+ #x010 #x70)         ; ch0 INT_STATUS = 0
  (emit-save-read +adma+ #x090 #x74)         ; ch1 INT_STATUS = 0

  ;; Completion marker and park in WFI
  (emit-imm32 0 +shared+)
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 0 #x00))
  (emit +insn-wfi+))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  ;; Clear shared mailbox and seed APB-DMA source buffer in DRAM
  (dotimes (i 64)
    (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  (dev-dma-write32 +dma-buf+ #x11223344)
  (dev-dma-write32 (+ +dma-buf+ 4) 0)
  (dev-dma-write32 (+ +dma-buf+ 8) #xCAFEBABE)
  (dev-dma-write32 (+ +dma-buf+ 12) #xDEADBEEF)
  (emit-el3-stub)
  (emit-irq-handler)
  (emit-el1-main)
  ;; Power on CCPLEX Core 0 via PMC/FLOW/SB/CAR
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ #x60007000 #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (dotimes (i 600)
    (ccplex-step)
    (when (= (dev-dma-read32 +shared+) +done-mark+)
      (return)))
  (check "completion marker" (dev-dma-read32 +shared+) +done-mark+)
  (check "APB-DMA CHAN_WT_REG0..3 reset defaults"
         (list (dev-dma-read32 (+ +shared+ #x04))
               (dev-dma-read32 (+ +shared+ #x08))
               (dev-dma-read32 (+ +shared+ #x0C))
               (dev-dma-read32 (+ +shared+ #x10)))
         '(#x11111111 #x11111111 #x11111111 #x11111111))
  (check "APB-DMA AHB_DATA_SWAP to-dev byte-swaps 32-bit word"
         (dev-dma-read32 (+ +shared+ #x14)) #x44332211)
  (check "APB-DMA APB_DATA_SWAP from-dev byte-swaps back"
         (dev-dma-read32 (+ +shared+ #x18)) #x11223344)
  (check "APB-DMA both AHB_DATA_SWAP and APB_DATA_SWAP cancel"
         (dev-dma-read32 (+ +shared+ #x1C)) #x11223344)
  (check "APB-DMA CSR.HOLD pins AHB_PTR across 8-byte block"
         (dev-dma-read32 (+ +shared+ #x20)) #xCAFEBABE)
  (check "APB-DMA INTR_ENB=0 routes ch3 EOC to IRQ_STA_COP only"
         (list (dev-dma-read32 (+ +shared+ #x24))
               (dev-dma-read32 (+ +shared+ #x28))
               (dev-dma-read32 (+ +shared+ #x2C)))
         '(#x08 #x00 #x00))
  (check "APB-DMA IRQ_MASK_CLR gates ch4 before unmask"
         (list (dev-dma-read32 (+ +shared+ #x30))
               (dev-dma-read32 (+ +shared+ #x34)))
         '(#x08 #x00))
  (check "APB-DMA ch4 GIC SPI 108 (INTID 140) fired and cleared via W1C"
         (list (dev-dma-read32 (+ +shared+ #x80))
               (dev-dma-read32 (+ +shared+ #x84))
               (dev-dma-read32 (+ +shared+ #x88))
               (dev-dma-read32 (+ +shared+ #x8C)))
         '(140 #x10 #x00 1))
  (check "APE AMISC CPU acquired arbitrated semaphores 0 and 2"
         (dev-dma-read32 (+ +shared+ #x40)) #x05)
  ;; Verify ADSP contention and atomic ownership handoff on bit 0
  (let ((sys.nx.soc::*ape-master* 1))
    (soc-write32 (+ +amisc+ #x038) #x05 +all+) ; ADSP requests 0 and 2 (both held by CPU)
    (check "APE AMISC ADSP blocked with pending requests 0 and 2"
           (list (soc-read32 (+ +amisc+ #x034))
                 (soc-read32 (+ +amisc+ #x040)))
           '(#x00 #x05)))
  (soc-write32 (+ +amisc+ #x030) #x01 +all+)   ; CPU releases bit 0
  (check "APE AMISC handoff transfers bit 0 atomically to ADSP"
         (list (soc-read32 (+ +amisc+ #x028))
               (soc-read32 (+ +amisc+ #x034))
               (soc-read32 (+ +amisc+ #x040)))
         '(#x04 #x01 #x04))
  (check "APE ADMA ch1 enable and INT_SET mirror to GLOBAL_INT_STATUS"
         (list (dev-dma-read32 (+ +shared+ #x50))
               (dev-dma-read32 (+ +shared+ #x54))
               (dev-dma-read32 (+ +shared+ #x58)))
         '(1 1 2))
  (check "APE ADMA ch1 SOFT_RESET clears CMD, INT_STATUS, and global bit"
         (list (dev-dma-read32 (+ +shared+ #x5C))
               (dev-dma-read32 (+ +shared+ #x60))
               (dev-dma-read32 (+ +shared+ #x64)))
         '(0 0 0))
  (check "APE ADMA GLOBAL_SOFT_RESET clears global and channel INT_STATUS"
         (list (dev-dma-read32 (+ +shared+ #x68))
               (dev-dma-read32 (+ +shared+ #x6C))
               (dev-dma-read32 (+ +shared+ #x70))
               (dev-dma-read32 (+ +shared+ #x74)))
         '(3 0 0 0))
  (check "unmapped MMIO count" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_apbdma_adv_ape_sema: all passed~%"))

(run-test)
