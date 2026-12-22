;;;; ccplex_bus_qspi_dfll_edge.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying three uncovered Tegra X1 bus and peripheral edge-case paths from guest code:
;;;;   1. Unmapped MMIO (in-window 5005_0000h plain wide-space RAM, UART gap 7000_6080h,
;;;;      out-of-window 9000_0000h RO=0/write-drop) and sub-word 8/16-bit byte-lane
;;;;      accesses (STRB/LDRB/STRH/LDRH) on both DRAM and MMIO (PMC_SCRATCH10).
;;;;   2. QSPI (7041_0000h) edge cases: unknown opcode loopback, DMA_CTL.GO (bit 31)
;;;;      self-clear and execution, TX FIFO overflow (#x180), RX FIFO overflow (#x120),
;;;;      FIFO_STATUS counts/full/empty flags, and flush/W1C clear.
;;;;   3. DFLL CL-DVFS (7011_0000h) edge cases: reset defaults, open-loop vs closed-loop
;;;;      DVCO sample lock (MONITOR_CTRL=6, MONITOR_DATA 2*MULT after soc-advance, NEW
;;;;      clear-on-read), OUTPUT_CFG.I2C_ENABLE + OUTPUT_FORCE -> I2C_STS, and RO drops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+         #xFFFFFFFF)
(defconstant +car+         #x60006000)
(defconstant +flow+        #x60007000)
(defconstant +sb+          #x6000C000)
(defconstant +pmc+         #x7000E400)
(defconstant +uart-gap+    #x70006080)
(defconstant +qspi+        #x70410000)
(defconstant +dfll+        #x70110000)
(defconstant +tzram+       #x7C010000)
(defconstant +unmap-in+    #x50050000)
(defconstant +unmap-out+   #x30000000)
(defconstant +pmc-scr10+   #x7000E478)

;; DRAM layout (NS EL1h code, shared mailbox)
(defconstant +el1-code+    #x80010000)
(defconstant +shared+      #x80020000)
(defconstant +phase1-mark+ #xCAFE0086)
(defconstant +done-mark+   #xBEEF0086)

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
(defun a64-strb (rt rn off)
  (logior #x39000000 (ash (logand off #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrb (rt rn off)
  (logior #x39400000 (ash (logand off #xFFF) 10) (ash rn 5) rt))
(defun a64-strh (rt rn off)
  (logior #x79000000 (ash (ash off -1) 10) (ash rn 5) rt))
(defun a64-ldrh (rt rn off)
  (logior #x79400000 (ash (ash off -1) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm)
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-subsw-imm (rd rn imm)
  (logior #x71000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-cmpw-imm (rn imm)
  (a64-subsw-imm 31 rn imm))
(defun a64-bcond (cond off)
  (logior #x54000000 (ash (logand off #x7FFFF) 5) (logand cond #xF)))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))

(defconstant +insn-isb+  #xD5033FDF)
(defconstant +insn-eret+ #xD69F03E0)
(defconstant +insn-wfi+  #xD503207F)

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

(defun run-test ()
  (soc-reset)
  (ccplex-reset)

  ;; Secure EL3 trampoline in TZRAM -> NS EL1h in DRAM
  (emit-at +tzram+ nil)
  (emit-imm32 0 #x80000000)      ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x00000401)      ; SCR_EL3.RW | NS
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 #x000003C5)      ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; NS EL1h guest test program in DRAM (+el1-code+)
  (emit-at +el1-code+ t)
  (emit-imm32 20 +shared+)      ; x20 = +shared+

  ;; --- Part 1: Unmapped MMIO and sub-word byte-lane accesses ---
  ;; In-window unmapped MMIO (5005_0000h): stores/reads back via wide space
  (emit-imm32 10 +unmap-in+)
  (emit-imm32 1 #xCAFEBABE)
  (emit (a64-strw 1 10 0))
  (emit (a64-ldrw 2 10 0))
  (emit (a64-strw 2 20 #x04))   ; [shared+04] = #xCAFEBABE

  ;; UART register gap (7000_6080h): drops write, reads 0
  (emit-imm32 10 +uart-gap+)
  (emit-imm32 1 #x12345678)
  (emit (a64-strw 1 10 0))
  (emit (a64-ldrw 2 10 0))
  (emit (a64-strw 2 20 #x08))   ; [shared+08] = 0

  ;; Out-of-window unmapped MMIO (9000_0000h): drops write, reads 0
  (emit-imm32 10 +unmap-out+)
  (emit-imm32 1 #xDEADBEEF)
  (emit (a64-strw 1 10 0))
  (emit (a64-ldrw 2 10 0))
  (emit (a64-strw 2 20 #x0C))   ; [shared+0C] = 0

  ;; Sub-word byte lanes on DRAM (+shared+ + #x80)
  (emit-imm32 1 #x11223344)
  (emit (a64-strw 1 20 #x80))
  (emit-imm32 1 #xAA)
  (emit (a64-strb 1 20 #x81))
  (emit-imm32 1 #xBEEF)
  (emit (a64-strh 1 20 #x82))
  (emit (a64-ldrw 2 20 #x80))
  (emit (a64-strw 2 20 #x10))   ; [shared+10] = #xBEEFAA44
  (emit (a64-ldrb 2 20 #x81))
  (emit (a64-strw 2 20 #x14))   ; [shared+14] = #xAA
  (emit (a64-ldrh 2 20 #x82))
  (emit (a64-strw 2 20 #x18))   ; [shared+18] = #xBEEF

  ;; Sub-word byte lanes on MMIO (PMC_SCRATCH10 at 7000_E478h)
  (emit-imm32 10 +pmc-scr10+)
  (emit-imm32 1 #xA1B2C3D4)
  (emit (a64-strw 1 10 0))
  (emit-imm32 1 #x55)
  (emit (a64-strb 1 10 1))
  (emit-imm32 1 #xF00D)
  (emit (a64-strh 1 10 2))
  (emit (a64-ldrw 2 10 0))
  (emit (a64-strw 2 20 #x1C))   ; [shared+1C] = #xF00D55D4
  (emit (a64-ldrb 2 10 1))
  (emit (a64-strw 2 20 #x20))   ; [shared+20] = #x55
  (emit (a64-ldrh 2 10 2))
  (emit (a64-strw 2 20 #x24))   ; [shared+24] = #xF00D

  ;; --- Part 2: QSPI edge cases (loopback, DMA_CTL GO, TX/RX overflow, flush) ---
  (emit-imm32 10 +qspi+)
  (emit-imm32 1 #xAB12CD34)
  (emit (a64-strw 1 10 #x108))  ; TX_FIFO <- unknown opcode ABh
  (emit-imm32 1 #x80000000)
  (emit (a64-strw 1 10 #x020))  ; DMA_CTL.GO = 1
  (emit (a64-ldrw 2 10 #x020))
  (emit (a64-strw 2 20 #x28))   ; [shared+28] = 0 (GO self-cleared)
  (emit (a64-ldrw 2 10 #x010))
  (emit (a64-strw 2 20 #x2C))   ; [shared+2C] = #x40000001 (RDY=1, done=1)
  (emit (a64-ldrw 2 10 #x188))
  (emit (a64-strw 2 20 #x30))   ; [shared+30] = #xAB12CD34 (loopback)
  (emit-imm32 1 #x40000000)
  (emit (a64-strw 1 10 #x010))  ; W1C TRANS_STATUS.RDY

  ;; Push 65 words to trigger TX FIFO overflow (#x180)
  (emit-imm32 2 #x100)
  (emit-imm32 3 65)
  ;; loop_start:
  (emit (a64-strw 2 10 #x108))
  (emit (a64-addw-imm 2 2 1))
  (emit (a64-subsw-imm 3 3 1))
  (emit (a64-bcond 1 -3))       ; B.NE loop_start
  (emit (a64-ldrw 2 10 #x014))
  (emit (a64-strw 2 20 #x34))   ; [shared+34] = #x00000189 (TX_OVF|TX_FULL|RX_EMPTY)

  ;; Execute loopback to fill RX FIFO (64 words), then push 1 more and GO to trigger RX overflow (#x120)
  (emit-imm32 1 #x80000000)
  (emit (a64-strw 1 10 #x020))  ; DMA_CTL.GO = 1 -> RX has 64 words
  (emit-imm32 1 #x55AA55AA)
  (emit (a64-strw 1 10 #x108))  ; TX has 1 word
  (emit-imm32 1 #x80000000)
  (emit (a64-strw 1 10 #x020))  ; DMA_CTL.GO = 1 -> RX overflow (#x120)
  (emit (a64-ldrw 2 10 #x014))
  (emit (a64-strw 2 20 #x38))   ; [shared+38] = #x204001A6 (RX=64, TX_FREE=64, TX_OVF|RX_OVF|TX_EMPTY|RX_FULL)

  ;; Flush both FIFOs (bits 14/15) and W1C overflow flags (#x1A0)
  (emit-imm32 1 #x0000C1A0)
  (emit (a64-strw 1 10 #x014))
  (emit (a64-ldrw 2 10 #x014))
  (emit (a64-strw 2 20 #x3C))   ; [shared+3C] = #x00400005 (TX_FREE=64, TX_EMPTY|RX_EMPTY)

  ;; --- Part 3: DFLL CL-DVFS edge cases ---
  (emit-imm32 10 +dfll+)
  (emit (a64-ldrw 2 10 #x04))
  (emit (a64-strw 2 20 #x40))   ; [shared+40] = #x06 (CONFIG default)
  (emit (a64-ldrw 2 10 #x14))
  (emit (a64-strw 2 20 #x44))   ; [shared+44] = #xFF40 (FREQ_REQ default)
  (emit (a64-ldrw 2 10 #x20))
  (emit (a64-strw 2 20 #x48))   ; [shared+48] = #x50200000 (OUTPUT_CFG default)

  ;; Open loop -> monitor reads 0
  (emit-imm32 1 6)
  (emit (a64-strw 1 10 #x28))   ; MONITOR_CTRL = 6 (DVCO)
  (emit-imm32 1 1)
  (emit (a64-strw 1 10 #x00))   ; CTRL = 1 (open loop)
  (emit (a64-ldrw 2 10 #x2C))
  (emit (a64-strw 2 20 #x4C))   ; [shared+4C] = 0

  ;; Closed loop with FREQ_VALID=1, MULT=40 -> rate = 2*40 = 80 (#x50)
  (emit-imm32 1 #x000000A8)
  (emit (a64-strw 1 10 #x14))   ; FREQ_REQ = FREQ_VALID | 40
  (emit-imm32 1 2)
  (emit (a64-strw 1 10 #x00))   ; CTRL = 2 (closed loop)

  ;; OUTPUT_FORCE (ENABLE=1, VALUE=23) + OUTPUT_CFG.I2C_ENABLE -> I2C_STS = 46 (#x2E)
  (emit-imm32 1 #x00000057)
  (emit (a64-strw 1 10 #x24))   ; OUTPUT_FORCE
  (emit-imm32 1 #x40200000)
  (emit (a64-strw 1 10 #x20))   ; OUTPUT_CFG
  (emit-imm32 1 #xDEADBEEF)
  (emit (a64-strw 1 10 #x48))   ; RO write to I2C_STS dropped
  (emit (a64-strw 1 10 #x2C))   ; RO write to MONITOR_DATA dropped
  (emit (a64-ldrw 2 10 #x48))
  (emit (a64-strw 2 20 #x50))   ; [shared+50] = #x2E
  (emit (a64-ldrw 2 10 #x2C))
  (emit (a64-strw 2 20 #x54))   ; [shared+54] = 0 (same sample before lock)

  ;; Signal host to advance SoC time past 2 DFLL sample periods (10 us)
  (emit-imm32 1 +phase1-mark+)
  (emit (a64-strw 1 20 #xF0))
  ;; wait_loop:
  (emit (a64-ldrw 4 20 #xF4))
  (emit (a64-cmpw-imm 4 0))
  (emit (a64-bcond 0 -2))       ; B.EQ wait_loop

  ;; Read MONITOR_DATA twice in the new sample: first has NEW (bit 16), second clears NEW
  (emit (a64-ldrw 2 10 #x2C))
  (emit (a64-strw 2 20 #x58))   ; [shared+58] = #x00010050 (NEW=1, VAL=80)
  (emit (a64-ldrw 2 10 #x2C))
  (emit (a64-strw 2 20 #x5C))   ; [shared+5C] = #x00000050 (NEW=0, VAL=80)

  ;; Completion marker + exit WFI
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 20 #x00))
  (emit +insn-wfi+)

  ;; Power on CCPLEX Core 0 via PMC, FLOW, SB, CAR
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Run Phase 1 until guest signals +phase1-mark+
  (dotimes (i 2000)
    (ccplex-step)
    (when (= (dev-dma-read32 (+ +shared+ #xF0)) +phase1-mark+)
      (return)))
  (check "phase 1 marker" (dev-dma-read32 (+ +shared+ #xF0)) +phase1-mark+)

  ;; Advance SoC time by 10 us (DFLL sample = 51*10/(32*6) = 2 >= req-k + 2)
  (soc-advance 10)
  (dev-dma-write32 (+ +shared+ #xF4) 1)

  ;; Run Phase 2 until completion marker
  (dotimes (i 500)
    (ccplex-step)
    (when (= (dev-dma-read32 +shared+) +done-mark+)
      (return)))

  (check "completion marker" (dev-dma-read32 +shared+) +done-mark+)
  (check "unmapped MMIO in-window, UART gap, out-of-window"
         (list (dev-dma-read32 (+ +shared+ #x04))
               (dev-dma-read32 (+ +shared+ #x08))
               (dev-dma-read32 (+ +shared+ #x0C))
               sys.nx.soc::*soc-unmapped*
               sys.nx.soc::*soc-last-unmapped*)
         '(#xCAFEBABE 0 0 6 #x30000000))
  (check "sub-word 8/16-bit byte lanes on DRAM and PMC_SCRATCH10"
         (list (dev-dma-read32 (+ +shared+ #x10))
               (dev-dma-read32 (+ +shared+ #x14))
               (dev-dma-read32 (+ +shared+ #x18))
               (dev-dma-read32 (+ +shared+ #x1C))
               (dev-dma-read32 (+ +shared+ #x20))
               (dev-dma-read32 (+ +shared+ #x24)))
         '(#xBEEFAA44 #xAA #xBEEF #xF00D55D4 #x55 #xF00D))
  (check "QSPI loopback and DMA_CTL.GO self-clear"
         (list (dev-dma-read32 (+ +shared+ #x28))
               (logand (dev-dma-read32 (+ +shared+ #x2C)) #x4000FFFF)
               (dev-dma-read32 (+ +shared+ #x30)))
         '(0 #x40000001 #xAB12CD34))
  (check "QSPI TX/RX overflow flags, FIFO_STATUS counts, and flush W1C"
         (list (dev-dma-read32 (+ +shared+ #x34))
               (dev-dma-read32 (+ +shared+ #x38))
               (dev-dma-read32 (+ +shared+ #x3C)))
         '(#x00000189 #x204001A6 #x00400005))
  (check "DFLL reset defaults and open-loop monitor"
         (list (dev-dma-read32 (+ +shared+ #x40))
               (dev-dma-read32 (+ +shared+ #x44))
               (dev-dma-read32 (+ +shared+ #x48))
               (dev-dma-read32 (+ +shared+ #x4C)))
         '(#x00000006 #x0000FF40 #x50200000 0))
  (check "DFLL I2C_STS force, RO drops, and closed-loop lock NEW clear-on-read"
         (list (dev-dma-read32 (+ +shared+ #x50))
               (dev-dma-read32 (+ +shared+ #x54))
               (dev-dma-read32 (+ +shared+ #x58))
               (dev-dma-read32 (+ +shared+ #x5C)))
         '(#x0000002E 0 #x00010050 #x00000050))
  (format t "nx_ccplex_bus_qspi_dfll_edge: all passed~%"))

(run-test)
