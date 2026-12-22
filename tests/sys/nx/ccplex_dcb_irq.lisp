;;;; ccplex_dcb_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying DC-B (5424_0000h, GIC SPI 74 / INTID 106, LIC bank 2 bit 10)
;;;; and DC-A (5420_0000h, GIC SPI 73 / INTID 105, LIC bank 2 bit 9) synchronous
;;;; IRQ propagation, masked INT_STATUS latching, W1C clearing before GICC_EOIR,
;;;; window assembly/active activation, and NC_DISPLAY one-shot stop.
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
(defconstant +lic+   #x60004000)
(defconstant +pmc+   #x7000E400)
(defconstant +dc+    #x54200000)
(defconstant +dcb+   #x54240000)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)
(defconstant +tzram+ #x7C010000)

;; Display Controller register byte offsets (word * 4)
(defconstant +dc-cmd+       #x00C8) ; 032h DISPLAY_COMMAND
(defconstant +dc-int-sts+   #x00DC) ; 037h INT_STATUS (W1C: bit 1 FRAME_END, bit 2 V_BLANK)
(defconstant +dc-int-en+    #x00E4) ; 039h INT_ENABLE
(defconstant +dc-state-ctl+ #x0104) ; 041h STATE_CONTROL
(defconstant +dc-win-hdr+   #x0108) ; 042h DISPLAY_WINDOW_HEADER
(defconstant +dc-win-opt+   #x1C00) ; 700h WIN_OPTIONS
(defconstant +dc-win-depth+ #x1C0C) ; 703h WIN_COLOR_DEPTH
(defconstant +dc-win-size+  #x1C14) ; 705h WIN_SIZE
(defconstant +dc-win-str+   #x1C28) ; 70Ah WIN_LINE_STRIDE
(defconstant +dc-winbuf+    #x2000) ; 800h WINBUF_START_ADDR

;; T210 GIC-400 INTIDs (32 + SPI; DC-B SPI 74 UNVERIFIED live boot)
(defconstant +irq-dc+  105) ; SPI 73 -> ISENABLER3 bit 9
(defconstant +irq-dcb+ 106) ; SPI 74 -> ISENABLER3 bit 10

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared state & IRQ log)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100)

(defconstant +done-mark+ #xBEEF0072)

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
  ;; Configure GIC-400 Group 1 in Secure EL3 (while SCR_EL3.NS == 0!) before dropping to NS EL1h
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; GICD_CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x08C #xFFFFFFFF) ; IGROUPR3: INTID 96..127 (DC-A=105, DC-B=106)
  (emit-mmio-w32 +gicd+ #x10C #x00000600) ; ISENABLER3: bit 9 (DC-A 105) | bit 10 (DC-B 106)
  (emit-mmio-w32 +gicd+ #x868 #x01010101) ; ITARGETSR26 (INTIDs 104..107 -> CPU0)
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

  ;; Branch 1: DC-B (INTID 106) — record INT_STATUS, W1C clear, snapshot GICD_ISPENDR3 before EOIR
  (emit (a64-cmp-imm 12 +irq-dcb+))
  (let ((skip-dcb *emit-pc*))
    (emit 0)
    (emit-imm32 16 +dcb+)
    (emit (a64-ldrw 17 16 +dc-int-sts+))
    (emit (a64-strw 17 13 #x10))           ; shared+0x10 = DC-B INT_STATUS
    (emit (a64-strw 17 16 +dc-int-sts+))   ; W1C clears bits -> dcb-sync-irq clears SPI 74
    (emit-imm32 18 +gicd+)
    (emit (a64-ldrw 19 18 #x20C))          ; sample GICD_ISPENDR3 before EOIR
    (emit (a64-strw 19 13 #x14))           ; shared+0x14 = GICD_ISPENDR3 after DC-B W1C
    (let ((after *emit-pc*))
      (dev-dma-write32 skip-dcb (a64-bcond 1 (ash (- after skip-dcb) -2)))))

  ;; Branch 2: DC-A (INTID 105) — record INT_STATUS, W1C clear, snapshot GICD_ISPENDR3 before EOIR
  (emit (a64-cmp-imm 12 +irq-dc+))
  (let ((skip-dc *emit-pc*))
    (emit 0)
    (emit-imm32 16 +dc+)
    (emit (a64-ldrw 17 16 +dc-int-sts+))
    (emit (a64-strw 17 13 #x18))           ; shared+0x18 = DC-A INT_STATUS
    (emit (a64-strw 17 16 +dc-int-sts+))   ; W1C clears bits -> dc-sync-irq clears SPI 73
    (emit-imm32 18 +gicd+)
    (emit (a64-ldrw 19 18 #x20C))          ; sample GICD_ISPENDR3 before EOIR
    (emit (a64-strw 19 13 #x1C))           ; shared+0x1C = GICD_ISPENDR3 after DC-A W1C
    (let ((after *emit-pc*))
      (dev-dma-write32 skip-dc (a64-bcond 1 (ash (- after skip-dc) -2)))))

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

  ;; Phase 1: Configure DC-B Window A, activate, enable C_DISPLAY with INT_ENABLE=0 (masked)
  (emit-mmio-w32 +dcb+ +dc-win-hdr+   #x10)        ; select Window A
  (emit-mmio-w32 +dcb+ +dc-win-opt+   #x40000000)  ; WIN_ENABLE
  (emit-mmio-w32 +dcb+ +dc-win-depth+ #x0C)        ; B8G8R8A8
  (emit-mmio-w32 +dcb+ +dc-win-size+  #x00400040)  ; 64x64
  (emit-mmio-w32 +dcb+ +dc-win-str+   256)
  (emit-mmio-w32 +dcb+ +dc-winbuf+    #x80100000)
  (emit-mmio-w32 +dcb+ +dc-state-ctl+ #x02)        ; WIN_A_ACT_REQ (self-clears)
  (emit-mmio-w32 +dcb+ +dc-int-en+    #x00)        ; masked
  (emit-mmio-w32 +dcb+ +dc-cmd+       #x20)        ; C_DISPLAY (mode=1)
  (emit-mmio-w32 +shared+ #x00 1)
  (emit-poll-shared-nz #x30)

  ;; Phase 2: Unmask DC-B INT_ENABLE (#x6 = FRAME_END | V_BLANK) -> immediate SPI 74 / INTID 106
  (emit-mmio-w32 +dcb+ +dc-int-en+ #x06)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  ;; Stop DC-B and arm DC-A in NC_DISPLAY one-shot mode (mode=2) with INT_ENABLE=#x6
  (emit-mmio-w32 +dcb+ +dc-cmd+    #x00)
  (emit-mmio-w32 +dc+  +dc-int-en+ #x06)
  (emit-mmio-w32 +dc+  +dc-cmd+    #x40)           ; NC_DISPLAY (mode=2)
  (emit-mmio-w32 +shared+ #x00 2)
  (emit-poll-shared-nz #x34)

  ;; Absorb pending DC-A SPI 73 / INTID 105
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit #xD503207F)) ; WFI

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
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

  (let ((c0 (aref *ccplex* 0))
        (phase1-done nil)
        (phase2-done nil))
    (dotimes (i 4000)
      (declare (ignore i))
      (let ((st (dev-dma-read32 (+ +shared+ #x00))))
        (when (and (not phase1-done) (= st 1))
          (setq phase1-done t)
          (check "DC-B STATE_CONTROL WIN_A_ACT_REQ self-cleared"
                 (r32-mmio (+ +dcb+ +dc-state-ctl+)) 0)
          (check "DC-B scanout enabled 64x64"
                 (list (dev.video.fb:fb-enabled sys.nx.soc::*dcb*)
                       (dev.video.fb:fb-width sys.nx.soc::*dcb*)
                       (dev.video.fb:fb-height sys.nx.soc::*dcb*))
                 '(1 64 64))
          ;; Advance one frame while DC-B INT_ENABLE=0 -> latches INT_STATUS, no IRQ
          (sys.nx.soc::soc-advance 16667)
          (check "DC-B masked INT_STATUS latched FRAME_END|V_BLANK"
                 (r32-mmio (+ +dcb+ +dc-int-sts+)) #x6)
          (check "DC-B masked does not assert dev-irq or GIC SPI 74"
                 (list (dev-irq sys.nx.soc::*dcb*)
                       (ldb (byte 1 10) (r32-mmio (+ +gicd+ #x20C)))
                       (ldb (byte 1 10) (r32-mmio (+ +lic+ #x210)))
                       (dev-dma-read32 (+ +shared+ #x04)))
                 '(0 0 0 0))
          (dev-dma-write32 (+ +shared+ #x30) 1))
        (when (and phase1-done (not phase2-done) (= st 2))
          (setq phase2-done t)
          ;; Advance one frame for DC-A NC_DISPLAY one-shot -> triggers SPI 73 immediately
          (sys.nx.soc::soc-advance 16667)
          (check "DC-A NC_DISPLAY self-stopped after one frame"
                 (ldb (byte 2 5) (r32-mmio (+ +dc+ +dc-cmd+))) 0)
          (dev-dma-write32 (+ +shared+ #x34) 1))
        (when (and (= st +done-mark+) (/= (a64-wait c0) 0))
          (return)))
      (ccplex-step)))

  (check "completion marker" (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)
  (check "IRQ count (DC-B + DC-A)" (dev-dma-read32 (+ +shared+ #x04)) 2)
  (check "IRQ 0 was DC-B SPI 74 (INTID 106)" (dev-dma-read32 (+ +irq-log+ #x00)) +irq-dcb+)
  (check "IRQ 1 was DC-A SPI 73 (INTID 105)" (dev-dma-read32 (+ +irq-log+ #x04)) +irq-dc+)
  (check "DC-B INT_STATUS observed in handler" (dev-dma-read32 (+ +shared+ #x10)) #x6)
  (check "dcb-sync-irq cleared GICD_ISPENDR3 bit 10 before EOIR"
         (ldb (byte 1 10) (dev-dma-read32 (+ +shared+ #x14))) 0)
  (check "DC-A INT_STATUS observed in handler" (dev-dma-read32 (+ +shared+ #x18)) #x6)
  (check "dc-sync-irq cleared GICD_ISPENDR3 bit 9 before EOIR"
         (ldb (byte 1 9) (dev-dma-read32 (+ +shared+ #x1C))) 0)
  (check "DC-A/DC-B IRQ lines cleared"
         (list (dev-irq sys.nx.soc::*dc*)
               (dev-irq sys.nx.soc::*dcb*))
         '(0 0))
  ;; Further frame advance must not re-fire stopped DC-B or one-shot DC-A
  (let ((fa (dev.video.fb:fb-frames sys.nx.soc::*dc*))
        (fb (dev.video.fb:fb-frames sys.nx.soc::*dcb*)))
    (sys.nx.soc::soc-advance 16667)
    (check "stopped DC-A/DC-B frame counts unchanged"
           (list (dev.video.fb:fb-frames sys.nx.soc::*dc*)
                 (dev.video.fb:fb-frames sys.nx.soc::*dcb*)
                 (ldb (byte 1 9) (r32-mmio (+ +gicd+ #x20C)))
                 (ldb (byte 1 10) (r32-mmio (+ +gicd+ #x20C))))
           (list fa fb 0 0)))
  (check "unmapped MMIO count" *soc-unmapped* 0)
  (format t "nx_ccplex_dcb_irq: all passed~%"))

(run-test)
