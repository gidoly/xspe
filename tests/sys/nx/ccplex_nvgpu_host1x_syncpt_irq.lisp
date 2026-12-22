;;;; ccplex_nvgpu_host1x_syncpt_irq.lisp - T210 CCPLEX A57 EL1 Host1x (0x50000000) +
;;;; NVGPU GM20B (0x57000000) syncpoint threshold SPI IRQ delivery test:
;;;; configures Host1x syncpoint 0 threshold and GIC-400 Distributor/CPU0 interface for
;;;; SPI 65 (GIC IRQ 97 = 32 + 65), enables NVGPU PGRAPH interrupt mask, triggers
;;;; syncpoint CPU_INCR from CCPLEX EL1 with DAIF.I unmasked, takes the real GIC-400
;;;; SPI IRQ into VBAR_EL1+0x280, acknowledges via GICC_IAR, clears Host1x/NVGPU
;;;; interrupt status, and returns cleanly via GICC_EOIR + ERET.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-nvgpu-host1x-syncpt-irq
  (:use :cl :core :lib :dev :dev.irq.gic :dev.soc.tegra :isa.a64 :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-nvgpu-host1x-syncpt-irq)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+    #xFFFFFFFF)
(defconstant +host1x+ #x50000000)
(defconstant +bar0+   #x57000000)
(defconstant +car+    #x60006000)
(defconstant +flow+   #x60007000)
(defconstant +sb+     #x6000C000)
(defconstant +pmc+    #x7000E400)
(defconstant +gicd+   #x50041000)
(defconstant +gicc+   #x50042000)
(defconstant +tzram+  #x7C010000)
(defconstant +el1+    #x7C010040)
(defconstant +vbar+   #x7C010800)
(defconstant +sp-el1+ #x80008000)
(defconstant +shared+ #x80200000)
(defconstant +spi65-irq+ 97) ; 32 + 65

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

;; Minimal AArch64 instruction encoders.
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)
  (logior #xF9400000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-add-imm (rd rn imm12)
  (logior #x11000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-cmp-imm (rn imm12)
  (logior #x7100001F (ash (logand imm12 #xFFF) 10) (ash rn 5)))
(defun a64-bcond (cond off-insns)
  (logior #x54000000 (ash (logand off-insns #x7FFFF) 5) (logand cond #xF)))

(defvar *emit-pc* 0)

(defun emit-at (addr)
  (setq *emit-pc* addr))

(defun emit (insn)
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-w32-reg (base-reg off val tmp-reg)
  (emit-imm32 tmp-reg val)
  (emit (a64-strw tmp-reg base-reg off)))

(defun emit-el3-stub ()
  (emit-at +tzram+)
  (emit #xD2808000)                ; movz x0, #0x400 (SCR_EL3: RW=1, NS=0)
  (emit #xD51E1100)                ; msr scr_el3, x0
  (emit #xD28078A0)                ; movz x0, #0x3C5 (SPSR_EL3: EL1h, DAIF masked)
  (emit #xD51E4000)                ; msr spsr_el3, x0
  (emit-imm32 0 +el1+)
  (emit #xD51E4020)                ; msr elr_el3, x0
  (emit #xD5033FDF)                ; isb
  (emit #xD69F03E0))               ; eret

(defun emit-irq-handler ()
  ;; Current-EL SPx IRQ vector at VBAR_EL1 + 0x280
  (emit-at (+ +vbar+ #x280))
  (emit #xD100C3FF)                ; sub sp, sp, #48
  (emit (a64-strx 0 31 0))
  (emit (a64-strx 1 31 8))
  (emit (a64-strx 2 31 16))
  (emit (a64-strx 3 31 24))
  (emit (a64-strx 4 31 32))
  ;; Acknowledge GIC-400 SPI 65 via GICC_IAR
  (emit-imm32 0 +gicc+)
  (emit (a64-ldrw 1 0 #x00C))      ; w1 = GICC_IAR (97)
  (emit-imm32 3 +shared+)
  (emit (a64-strw 1 3 #x04))       ; shared[0x04] = IAR
  ;; Capture & clear Host1x syncpoint threshold IRQ status
  (emit-imm32 4 +host1x+)
  (emit (a64-ldrw 2 4 #x2100))     ; w2 = HOST1X_SYNC_INTSTATUS (#x40000000)
  (emit (a64-strw 2 3 #x08))       ; shared[0x08] = INTSTATUS
  (emit (a64-ldrw 2 4 #x2F80))     ; w2 = SYNCPT_THRESH_CPU0_INT_STATUS_0 (1)
  (emit (a64-strw 2 3 #x0C))       ; shared[0x0C] = thresh status
  (emit-w32-reg 4 #x2F80 1 2)      ; W1C SYNCPT_THRESH_CPU0_INT_STATUS_0
  ;; Capture & clear NVGPU GM20B NV_PMC_INTR_0 / ST_0
  (emit-imm32 4 +bar0+)
  (emit (a64-ldrw 2 4 #x110))      ; w2 = NV_PMC_INTR_ST_0 (#x1000)
  (emit (a64-strw 2 3 #x14))       ; shared[0x14] = NV_PMC_INTR_ST_0
  (emit-w32-reg 4 #x100 0 2)       ; clear NV_PMC_INTR_0
  ;; Complete IRQ via GICC_EOIR
  (emit (a64-strw 1 0 #x010))
  ;; Increment irq-handled counter at shared[0x10]
  (emit (a64-ldrw 2 3 #x10))
  (emit (a64-add-imm 2 2 1))
  (emit (a64-strw 2 3 #x10))
  ;; Restore regs & ERET
  (emit (a64-ldrx 0 31 0))
  (emit (a64-ldrx 1 31 8))
  (emit (a64-ldrx 2 31 16))
  (emit (a64-ldrx 3 31 24))
  (emit (a64-ldrx 4 31 32))
  (emit #x9100C3FF)                ; add sp, sp, #48
  (emit #xD69F03E0))               ; eret

(defun emit-el1-main ()
  (emit-at +el1+)
  ;; Setup VBAR_EL1 and SP_EL1
  (emit-imm32 0 +vbar+)
  (emit #xD518C000)                ; msr vbar_el1, x0
  (emit-imm32 0 +sp-el1+)
  (emit #x9100001F)                ; mov sp, x0
  ;; Configure GIC-400 Distributor & CPU0 interface for SPI 65 (IRQ 97)
  (emit-imm32 5 +gicd+)
  (emit-imm32 6 +gicc+)
  (emit-w32-reg 5 #x000 1 1)           ; GICD_CTLR = 1
  (emit-w32-reg 6 #x004 #xF0 1)        ; GICC_PMR = 0xF0
  (emit-w32-reg 6 #x000 1 1)           ; GICC_CTLR = 1
  (emit-w32-reg 5 #x10C (ash 1 1) 1)   ; GICD_ISENABLER3 bit 1 (SPI 65 = IRQ 97)
  (emit-w32-reg 5 #x860 #x00000100 1)  ; GICD_ITARGETSR[97] = CPU0
  (emit-w32-reg 5 #x460 #x00004000 1)  ; GICD_IPRIORITYR[97] = 0x40
  ;; Shared DRAM base in x3
  (emit-imm32 3 +shared+)
  ;; Configure NVGPU GM20B BAR0: read BOOT_0, enable PMC, enable/pend PGRAPH intr bit 12
  (emit-imm32 4 +bar0+)
  (emit (a64-ldrw 2 4 #x000))          ; w2 = NV_PMC_BOOT_0
  (emit (a64-strw 2 3 #x00))           ; shared[0x00] = BOOT_0
  (emit-w32-reg 4 #x200 #x002010A5 1)  ; NV_PMC_ENABLE
  (emit-w32-reg 4 #x144 #x00001000 1)  ; NV_PMC_INTR_EN_SET_0 (PGRAPH)
  (emit-w32-reg 4 #x100 #x00001000 1)  ; NV_PMC_INTR_0 pending
  ;; Configure Host1x syncpoint 0 threshold = 3 and enable CPU0 threshold IRQ
  (emit-imm32 7 +host1x+)
  (emit-w32-reg 7 #x3380 3 1)          ; SYNCPT_THRESH_0 = 3
  (emit-w32-reg 7 #x3020 1 1)          ; SYNCPT_THRESH_INT_ENABLE_CPU0_0 bit 0
  ;; Unmask IRQ at EL1h (DAIF.I = 0)
  (emit #xD50342FF)                    ; msr daifclr, #2
  ;; Trigger 3 CPU_INCR increments on syncpoint 0 to hit threshold 3
  (emit-w32-reg 7 #x3060 1 1)          ; incr 1
  (emit-w32-reg 7 #x3060 1 1)          ; incr 2
  (emit-w32-reg 7 #x3060 1 1)          ; incr 3 -> asserts GIC SPI 65
  ;; Wait until IRQ handler increments shared[0x10]
  (emit (a64-ldrw 2 3 #x10))
  (emit (a64-cmp-imm 2 0))
  (emit (a64-bcond 0 -2))              ; b.eq -2
  ;; Post-IRQ verification reads
  (emit (a64-ldrw 2 7 #x3080))         ; w2 = SYNCPT_0 (3)
  (emit (a64-strw 2 3 #x20))           ; shared[0x20] = SYNCPT_0
  (emit (a64-ldrw 2 7 #x2100))         ; w2 = HOST1X_SYNC_INTSTATUS (0)
  (emit (a64-strw 2 3 #x24))           ; shared[0x24] = INTSTATUS
  (emit (a64-ldrw 2 4 #x110))          ; w2 = NV_PMC_INTR_ST_0 (0)
  (emit (a64-strw 2 3 #x28))           ; shared[0x28] = NV_PMC_INTR_ST_0
  (emit-w32-reg 3 #x2C #xCAFE0039 1)   ; completion marker
  (emit #x14000000))                   ; b .

(defun test-ccplex-nvgpu-host1x-syncpt-irq ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (dotimes (i 16) (w32 (+ +shared+ (* i 4)) 0))
  (emit-el3-stub)
  (emit-irq-handler)
  (emit-el1-main)
  ;; Power CRAIL (0), C0NC (15), CE0 (14) and release Core 0
  (dolist (p '(0 15 14)) (w32 (+ +pmc+ #x30) (logior #x100 p)))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  ;; Run CCPLEX A57 Core 0 while propagating Host1x IRQ into GIC-400 SPI 65
  (dotimes (i 300)
    (sys.nx.soc::soc-irqs)
    (ccplex-step))
  (let ((c0 (aref *ccplex* 0)))
    (check "Core 0 returned to EL1h with zero exceptions and completion marker"
           (list (a64-el c0) (a64-exc c0) (r32 (+ +shared+ #x2C)))
           '(1 0 #xCAFE0039))
    (check "NVGPU GM20B BAR0 BOOT_0 read and PGRAPH intr captured then cleared"
           (list (r32 (+ +shared+ #x00))
                 (r32 (+ +shared+ #x14))
                 (r32 (+ +shared+ #x28)))
           '(#x12B000A1 #x00001000 0))
    (check "VBAR_EL1+0x280 handled Host1x SPI 65 via GICC_IAR and EOIR"
           (list (r32 (+ +shared+ #x04))
                 (r32 (+ +shared+ #x08))
                 (r32 (+ +shared+ #x0C))
                 (r32 (+ +shared+ #x10)))
           (list +spi65-irq+ #x40000000 1 1))
    (check "Host1x syncpoint 0 reached 3 and IRQ deasserted after W1C + EOIR"
           (list (r32 (+ +shared+ #x20))
                 (r32 (+ +shared+ #x24))
                 (gic-irq *gic* 0))
           '(3 0 0))
    (check "no unmapped SoC accesses" *soc-unmapped* 0)
    (format t "nx_ccplex_nvgpu_host1x_syncpt_irq: all passed~%")))

(test-ccplex-nvgpu-host1x-syncpt-irq)
