;;;; ccplex_dc_host1x_syncpt_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying synchronous Host1x syncpoint threshold IRQ propagation (SPI 65 /
;;;; INTID 97, LIC bank 2 bit 1) from:
;;;;   1. DC-A (5420_0000h) immediate DC_CMD_GENERAL_INCR_SYNCPT (syncpt 1)
;;;;   2. DC-B (5424_0000h) immediate DC_CMD_GENERAL_INCR_SYNCPT (syncpt 2)
;;;;   3. soc-advance frame boundary draining DC-A FRAME_DONE queued syncpt 3
;;;;      and DC-B DC_CMD_CONT_SYNCPT_VSYNC syncpt 4 without an extra soc-irqs call.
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
(defconstant +lic+    #x60004000)
(defconstant +pmc+    #x7000E400)
(defconstant +host1x+ #x50000000)
(defconstant +dc+     #x54200000)
(defconstant +dcb+    #x54240000)
(defconstant +gicd+   #x50041000)
(defconstant +gicc+   #x50042000)
(defconstant +tzram+  #x7C010000)

;; Host1x register byte offsets
(defconstant +h1x-intstatus+ #x2100) ; HOST1X_SYNC_INTSTATUS (bit 30 = CPU0 syncpt IRQ)
(defconstant +h1x-cpu0-stat+ #x2F80) ; SYNCPT_THRESH_CPU0_INT_STATUS_0 (W1C)
(defconstant +h1x-int-en0+   #x3020) ; SYNCPT_THRESH_INT_ENABLE_CPU0_0
(defconstant +h1x-syncpt0+   #x3080) ; SYNCPT_0 (+ 4*n)
(defconstant +h1x-thresh0+   #x3380) ; SYNCPT_THRESH_0 (+ 4*n)

;; Display Controller register byte offsets
(defconstant +dc-gen-incr+   #x0000) ; DC_CMD_GENERAL_INCR_SYNCPT
(defconstant +dc-cont-vsync+ #x00A0) ; DC_CMD_CONT_SYNCPT_VSYNC (word 28h * 4)
(defconstant +dc-cmd+        #x00C8) ; DC_CMD_DISPLAY_COMMAND (word 32h * 4)
(defconstant +dc-int-en+     #x00E4) ; DC_CMD_INT_ENABLE (word 39h * 4)

;; T210 GIC-400 Host1x syncpoint CPU0 IRQ: SPI 65 -> INTID 97 (UNVERIFIED live boot)
(defconstant +irq-host1x+ 97) ; ISENABLER3/ISPENDR3 bit 1, ITARGETSR24 byte 1

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared state & IRQ logs)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100)
(defconstant +stat-log+  #x80020200)
(defconstant +ints-log+  #x80020300)
(defconstant +pend-log+  #x80020400)

(defconstant +done-mark+ #xBEEF0075)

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

(defun emit-poll-shared-nz (off)
  (emit-imm32 0 +shared+)
  (let ((loop-pc *emit-pc*))
    (emit (a64-ldrw 1 0 off))
    (emit (a64-cmp-imm 1 0))
    (emit (a64-bcond 0 (ash (- loop-pc *emit-pc*) -2))))) ; B.EQ loop-pc

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 in Secure EL3 (while SCR_EL3.NS == 0) before dropping to NS EL1h
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; GICD_CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x08C #xFFFFFFFF) ; IGROUPR3: INTID 96..127 (Host1x = 97)
  (emit-mmio-w32 +gicd+ #x10C #x00000002) ; ISENABLER3: bit 1 (Host1x SPI 65 / INTID 97)
  (emit-mmio-w32 +gicd+ #x860 #x01010101) ; ITARGETSR24 (INTIDs 96..99 -> CPU0)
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
  ;; x13 = +shared+, w15 = count
  (emit-imm32 13 +shared+)
  (emit (a64-ldrw 15 13 #x04))
  ;; Log INTID into irq-log[count]
  (emit-imm32 14 +irq-log+)
  (emit (a64-strw-idx 12 14 15))

  ;; If INTID == 97 (Host1x syncpt CPU0): record INTSTATUS & CPU0 status, W1C clear, snapshot GICD_ISPENDR3
  (emit (a64-cmp-imm 12 +irq-host1x+))
  (let ((skip-h1x *emit-pc*))
    (emit 0)
    (emit-imm32 16 +host1x+)
    ;; Record HOST1X_SYNC_INTSTATUS
    (emit (a64-ldrw 17 16 +h1x-intstatus+))
    (emit-imm32 14 +ints-log+)
    (emit (a64-strw-idx 17 14 15))
    ;; Record & W1C clear SYNCPT_THRESH_CPU0_INT_STATUS_0 -> host1x-sync-irq clears SPI 65 synchronously
    (emit (a64-ldrw 17 16 +h1x-cpu0-stat+))
    (emit-imm32 14 +stat-log+)
    (emit (a64-strw-idx 17 14 15))
    (emit (a64-strw 17 16 +h1x-cpu0-stat+))
    ;; Sample GICD_ISPENDR3 before EOIR
    (emit-imm32 18 +gicd+)
    (emit (a64-ldrw 19 18 #x20C))
    (emit-imm32 14 +pend-log+)
    (emit (a64-strw-idx 19 14 15))
    (let ((after *emit-pc*))
      (dev-dma-write32 skip-h1x (a64-bcond 1 (ash (- after skip-h1x) -2)))))

  ;; Increment IRQ count at shared+0x04, write GICC_EOIR, ERET
  (emit (a64-add-imm 15 15 1))
  (emit (a64-strw 15 13 #x04))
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

  ;; Keep DC-A and DC-B INT_ENABLE masked so only Host1x SPI 65 fires
  (emit-mmio-w32 +dc+  +dc-int-en+ 0)
  (emit-mmio-w32 +dcb+ +dc-int-en+ 0)

  ;; Phase 1: DC-A immediate DC_CMD_GENERAL_INCR_SYNCPT on syncpt 1 -> immediate SPI 65 / INTID 97
  (emit-mmio-w32 +host1x+ (+ +h1x-syncpt0+ 4) 0)
  (emit-mmio-w32 +host1x+ (+ +h1x-thresh0+ 4) 1)
  (emit-mmio-w32 +host1x+ +h1x-int-en0+ #x02)
  (emit-mmio-w32 +dc+     +dc-gen-incr+ #x0001) ; cond=0 (immediate), syncpt=1
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit-mmio-w32 +shared+ #x00 1)
  (emit-poll-shared-nz #x30)

  ;; Phase 2: DC-B immediate DC_CMD_GENERAL_INCR_SYNCPT on syncpt 2 -> immediate SPI 65 / INTID 97
  (emit-mmio-w32 +host1x+ (+ +h1x-syncpt0+ 8) 0)
  (emit-mmio-w32 +host1x+ (+ +h1x-thresh0+ 8) 1)
  (emit-mmio-w32 +host1x+ +h1x-int-en0+ #x04)
  (emit-mmio-w32 +dcb+    +dc-gen-incr+ #x0002) ; cond=0 (immediate), syncpt=2
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit-mmio-w32 +shared+ #x00 2)
  (emit-poll-shared-nz #x34)

  ;; Phase 3: Enable DC-A/DC-B C_DISPLAY; queue DC-A FRAME_DONE syncpt 3 and DC-B CONT_SYNCPT_VSYNC syncpt 4
  (emit-mmio-w32 +host1x+ (+ +h1x-syncpt0+ 12) 0)
  (emit-mmio-w32 +host1x+ (+ +h1x-thresh0+ 12) 1)
  (emit-mmio-w32 +host1x+ (+ +h1x-syncpt0+ 16) 0)
  (emit-mmio-w32 +host1x+ (+ +h1x-thresh0+ 16) 1)
  (emit-mmio-w32 +host1x+ +h1x-int-en0+ #x18)      ; enable syncpt 3 | syncpt 4
  (emit-mmio-w32 +dc+     +dc-cmd+ #x20)           ; C_DISPLAY (mode=1)
  (emit-mmio-w32 +dcb+    +dc-cmd+ #x20)           ; C_DISPLAY (mode=1)
  (emit-mmio-w32 +dc+     +dc-gen-incr+ #x0503)    ; cond=5 (FRAME_DONE), syncpt=3
  (emit-mmio-w32 +dcb+    +dc-cont-vsync+ #x0104)  ; ENABLE | syncpt=4
  (emit-mmio-w32 +shared+ #x00 3)
  (emit-poll-shared-nz #x38)

  ;; Absorb pending Host1x SPI 65 triggered by soc-advance
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; Stop DC-A and DC-B
  (emit-mmio-w32 +dc+  +dc-cmd+ 0)
  (emit-mmio-w32 +dcb+ +dc-cmd+ 0)
  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit #xD503207F)) ; WFI

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 320) (dev-dma-write32 (+ +shared+ (* i 4)) 0))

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

  (let ((c0 (aref *ccplex* 0))
        (phase1-done nil)
        (phase2-done nil)
        (phase3-done nil))
    (dotimes (i 5000)
      (declare (ignore i))
      (let ((st (dev-dma-read32 (+ +shared+ #x00))))
        (when (and (not phase1-done) (= st 1))
          (setq phase1-done t)
          (check "Phase 1 DC-A immediate syncpt 1 incremented"
                 (r32-mmio (+ +host1x+ +h1x-syncpt0+ 4)) 1)
          (check "Phase 1 IRQ count" (dev-dma-read32 (+ +shared+ #x04)) 1)
          (dev-dma-write32 (+ +shared+ #x30) 1))
        (when (and phase1-done (not phase2-done) (= st 2))
          (setq phase2-done t)
          (check "Phase 2 DC-B immediate syncpt 2 incremented"
                 (r32-mmio (+ +host1x+ +h1x-syncpt0+ 8)) 1)
          (check "Phase 2 IRQ count" (dev-dma-read32 (+ +shared+ #x04)) 2)
          (dev-dma-write32 (+ +shared+ #x34) 1))
        (when (and phase2-done (not phase3-done) (= st 3))
          (setq phase3-done t)
          ;; Before frame boundary, queued FRAME_DONE syncpt 3 and CONT_SYNCPT_VSYNC syncpt 4 must be 0
          (check "Phase 3 frame syncpts deferred before soc-advance"
                 (list (r32-mmio (+ +host1x+ +h1x-syncpt0+ 12))
                       (r32-mmio (+ +host1x+ +h1x-syncpt0+ 16))
                       (ldb (byte 1 1) (r32-mmio (+ +gicd+ #x20C)))
                       (ldb (byte 1 1) (r32-mmio (+ +lic+ #x210))))
                 '(0 0 0 0))
          ;; Advance one frame without calling soc-irqs: host1x-sync-irq must propagate immediately
          (sys.nx.soc::soc-advance 16667)
          (check "Phase 3 soc-advance immediately asserted Host1x SPI 65"
                 (list (r32-mmio (+ +host1x+ +h1x-syncpt0+ 12))
                       (r32-mmio (+ +host1x+ +h1x-syncpt0+ 16))
                       (ldb (byte 1 1) (r32-mmio (+ +gicd+ #x20C)))
                       (ldb (byte 1 1) (r32-mmio (+ +lic+ #x210))))
                 '(1 1 1 1))
          (dev-dma-write32 (+ +shared+ #x38) 1))
        (when (and (= st +done-mark+) (/= (a64-wait c0) 0))
          (return)))
      (ccplex-step)))

  (check "completion marker" (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)
  (check "IRQ count (DC-A imm + DC-B imm + frame syncpts)"
         (dev-dma-read32 (+ +shared+ #x04)) 3)
  (check "all 3 IRQs were Host1x SPI 65 (INTID 97)"
         (list (dev-dma-read32 (+ +irq-log+ #x00))
               (dev-dma-read32 (+ +irq-log+ #x04))
               (dev-dma-read32 (+ +irq-log+ #x08)))
         '(97 97 97))
  (check "HOST1X_SYNC_INTSTATUS bit 30 observed in all 3 IRQs"
         (list (dev-dma-read32 (+ +ints-log+ #x00))
               (dev-dma-read32 (+ +ints-log+ #x04))
               (dev-dma-read32 (+ +ints-log+ #x08)))
         (list (ash 1 30) (ash 1 30) (ash 1 30)))
  (check "SYNCPT_THRESH_CPU0_INT_STATUS_0 observed (1, 2, 3|4)"
         (list (dev-dma-read32 (+ +stat-log+ #x00))
               (dev-dma-read32 (+ +stat-log+ #x04))
               (dev-dma-read32 (+ +stat-log+ #x08)))
         '(#x02 #x04 #x18))
  (check "host1x-sync-irq cleared GICD_ISPENDR3 bit 1 before EOIR"
         (list (ldb (byte 1 1) (dev-dma-read32 (+ +pend-log+ #x00)))
               (ldb (byte 1 1) (dev-dma-read32 (+ +pend-log+ #x04)))
               (ldb (byte 1 1) (dev-dma-read32 (+ +pend-log+ #x08))))
         '(0 0 0))
  (check "Host1x IRQ, LIC bank 2 bit 1, and GICD_ISPENDR3 bit 1 cleared"
         (list (r32-mmio (+ +host1x+ +h1x-intstatus+))
               (ldb (byte 1 1) (r32-mmio (+ +lic+ #x210)))
               (ldb (byte 1 1) (r32-mmio (+ +gicd+ #x20C))))
         '(0 0 0))
  (check "unmapped MMIO count" *soc-unmapped* 0)
  (format t "nx_ccplex_dc_host1x_syncpt_irq: all passed~%"))

(run-test)
