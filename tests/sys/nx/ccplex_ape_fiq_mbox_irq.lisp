;;;; ccplex_ape_fiq_mbox_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying APE/AGIC Group 0 FIQ (APE_INT0, SPI 103 / INTID 135, LIC bank 3
;;;; bit 7) on AMISC SHRD_MBOX2 empty (AGIC SPI 38), Group 1 IRQ (APE_INT1,
;;;; SPI 102 / INTID 134, LIC bank 3 bit 6) on AMISC SHRD_MBOX1 full (AGIC
;;;; SPI 33), synchronous LIC bank 3 mirroring in ape-lines, and ADMA global
;;;; INT_SET/INT_CLEAR multi-channel synchronization.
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
(defconstant +gicd+   #x50041000)
(defconstant +gicc+   #x50042000)
(defconstant +adma+   #x702E2000)
(defconstant +amisc+  #x702EC000)
(defconstant +agicd+  #x702F9000)
(defconstant +agicc0+ #x702FA000)
(defconstant +tzram+  #x7C010000)

;; CCPLEX GIC-400 SPI INTIDs (32 + SPI; UNVERIFIED live boot)
(defconstant +irq-ape-int1+ 134) ; SPI 102, LIC bank 3 bit 6 (AGIC CPU0 IRQ)
(defconstant +irq-ape-int0+ 135) ; SPI 103, LIC bank 3 bit 7 (AGIC CPU0 FIQ)

;; AGIC SPI INTIDs (32 + SPI; [T210TRM] 23.1.8.1 Table 117)
(defconstant +agic-mbox1-full+  65) ; SPI 33 (ISENABLER2 bit 1, Group 1)
(defconstant +agic-mbox2-empty+ 70) ; SPI 38 (ISENABLER2 bit 6, Group 0 -> FIQ)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared state & IRQ logs)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100)
(defconstant +agic-log+  #x80020200)
(defconstant +lic-log+   #x80020300)
(defconstant +pend-log+  #x80020400)

(defconstant +done-mark+ #xBEEF0076)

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

(defun emit-poll-cnt (want)
  (emit-imm32 0 +shared+)
  (let ((loop-pc *emit-pc*))
    (emit (a64-ldrw 1 0 #x00))
    (emit (a64-cmp-imm 1 want))
    (emit (a64-bcond 0 (ash (- loop-pc *emit-pc*) -2))))) ; B.EQ loop-pc

(defun patch-branch (at target)
  (dev-dma-write32 at (a64-b (ash (- target at) -2))))

(defun patch-bcond (at cond target)
  (dev-dma-write32 at (a64-bcond cond (ash (- target at) -2))))

(defun emit-el3-trampoline ()
  (emit-at +tzram+ nil)
  ;; Configure CCPLEX GIC-400 in Secure EL3 BEFORE setting SCR_EL3.NS=1
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x090))           ; GICD_IGROUPR4 (INTIDs 128..159 -> Group 1)
  (emit-imm32 9 #x01010000)
  (emit (a64-strw 9 10 #x884))           ; GICD_ITARGETSR33 bytes 2,3 -> Core 0 (INTID 134, 135)
  (emit-imm32 9 #x000000C0)
  (emit (a64-strw 9 10 #x110))           ; GICD_ISENABLER4 bits 6,7 (SPI 102, 103)
  (emit-imm32 10 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 10 #x004))           ; GICC_PMR = 0xFF
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; GICC_CTLR = EnableGrp0 | EnableGrp1

  ;; HCR_EL2.RW=1, SCR_EL3.RW|NS=0x401 -> ERET to NS EL1h at +el1-code+
  (emit-imm32 15 #x80000000)
  (emit (a64-msr-hcr-el2 15))
  (emit-imm32 15 #x401)
  (emit (a64-msr-scr-el3 15))
  (emit-imm32 15 #x3C5)                  ; EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 15))
  (emit-imm32 15 +el1-code+)
  (emit (a64-msr-elr-el3 15))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-irq-handler ()
  ;; Place 1-insn B trampoline at VBAR_EL1 + 0x280, body at VBAR_EL1 + 0x400
  (let ((vec-addr (+ +vbar-base+ #x280))
        (body-addr (+ +vbar-base+ #x400)))
    (dev-dma-write32 vec-addr (a64-b (ash (- body-addr vec-addr) -2)))
    (emit-at body-addr t)
    ;; x0 = GICC, w11 = IAR (preserved across emit-mmio-w32), w2 = INTID, x3 = +shared+, w4 = count
    (emit-imm32 0 +gicc+)
    (emit (a64-ldrw 11 0 #x00C))
    (emit (a64-and-imm3ff 2 11))
    (emit-imm32 3 +shared+)
    (emit (a64-ldrw 4 3 #x00))

    ;; Log CCPLEX INTID
    (emit-imm32 5 +irq-log+)
    (emit (a64-strw-idx 2 5 4))

    ;; Log LIC bank 3 ISR (+0x310) BEFORE clearing mailbox source
    (emit-imm32 6 (+ +lic+ #x310))
    (emit (a64-ldrw 7 6 #x00))
    (emit-imm32 5 +lic-log+)
    (emit (a64-strw-idx 7 5 4))

    ;; Read and log AGICC_IAR (#x702FA00C)
    (emit-imm32 8 +agicc0+)
    (emit (a64-ldrw 9 8 #x00C))
    (emit (a64-and-imm3ff 10 9))
    (emit-imm32 5 +agic-log+)
    (emit (a64-strw-idx 10 5 4))

    ;; If INTID == 135 (APE_INT0 FIQ from SHRD_MBOX2 empty), restore MBOX2 TAG=1
    (emit (a64-cmp-imm 2 +irq-ape-int0+))
    (let ((b-not-fiq *emit-pc*))
      (emit +insn-nop+)
      (emit-mmio-w32 +amisc+ #x60 #x80001234)
      (emit-imm32 8 +agicc0+)
      (emit (a64-strw 9 8 #x010))        ; AGICC_EOIR
      (let ((b-after-src *emit-pc*))
        (emit +insn-nop+)
        ;; Else (INTID == 134, APE_INT1 IRQ from SHRD_MBOX1 full), clear MBOX1 TAG
        (patch-bcond b-not-fiq 1 *emit-pc*) ; B.NE
        (emit-mmio-w32 +amisc+ #x5C #x00000000)
        (emit-imm32 8 +agicc0+)
        (emit (a64-strw 9 8 #x010))      ; AGICC_EOIR
        (patch-branch b-after-src *emit-pc*)))

    ;; Reload x0=+gicc+, x3=+shared+, w4=count (clobbered by emit-mmio-w32)
    (emit-imm32 0 +gicc+)
    (emit-imm32 3 +shared+)
    (emit (a64-ldrw 4 3 #x00))

    ;; Snapshot GICD_ISPENDR4 (#x50041210) BEFORE CCPLEX GICC_EOIR
    (emit-imm32 6 (+ +gicd+ #x210))
    (emit (a64-ldrw 7 6 #x00))
    (emit-imm32 5 +pend-log+)
    (emit (a64-strw-idx 7 5 4))

    ;; Increment IRQ count and write CCPLEX GICC_EOIR
    (emit (a64-add-imm 4 4 1))
    (emit (a64-strw 4 3 #x00))
    (emit (a64-strw 11 0 #x010))
    (emit +insn-eret+)))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  ;; Set SP_EL1 and VBAR_EL1
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)

  ;; Pre-seed SHRD_MBOX2 with TAG=1 so enabling AGIC SPI 38 does not fire yet
  (emit-mmio-w32 +amisc+ #x60 #x80001234)

  ;; Configure AGIC:
  ;;   SPI 33 (INTID 65, MBOX1 full)  -> Group 1 (bit 1 = 1), CPU 0
  ;;   SPI 38 (INTID 70, MBOX2 empty) -> Group 0 (bit 6 = 0), CPU 0
  ;;   AGICC_CTLR = #xB (EnableGrp0 | EnableGrp1 | FIQEn)
  (emit-imm32 10 +agicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; AGICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 9 #x00000002)
  (emit (a64-strw 9 10 #x088))           ; AGICD_IGROUPR2: bit 1=Grp1, bit 6=Grp0
  (emit-imm32 9 #x00000100)
  (emit (a64-strw 9 10 #x840))           ; AGICD_ITARGETSR16 byte 1 -> INTID 65 -> CPU 0
  (emit-imm32 9 #x00010000)
  (emit (a64-strw 9 10 #x844))           ; AGICD_ITARGETSR17 byte 2 -> INTID 70 -> CPU 0
  (emit-imm32 9 #x00000042)
  (emit (a64-strw 9 10 #x108))           ; AGICD_ISENABLER2 bits 1, 6
  (emit-imm32 10 +agicc0+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 10 #x004))           ; AGICC_PMR = 0xFF
  (emit-imm32 9 #x0F)
  (emit (a64-strw 9 10 #x000))           ; AGICC_CTLR = EnableGrp0 | EnableGrp1 | AckCtl | FIQEn

  ;; Unmask IRQs (NOP after DAIFClr; never WFI before pending check)
  (emit +insn-daifclr+)
  (emit +insn-nop+)

  ;; Phase 1: Clear SHRD_MBOX2 TAG -> AGIC SPI 38 (Group 0 FIQ) -> APE_INT0 (SPI 103 / INTID 135)
  (emit-mmio-w32 +amisc+ #x60 #x00005678)
  (emit-poll-cnt 0)

  ;; Phase 2: Write SHRD_MBOX1 TAG=1 -> AGIC SPI 33 (Group 1 IRQ) -> APE_INT1 (SPI 102 / INTID 134)
  (emit-mmio-w32 +amisc+ #x5C #x8000CAFE)
  (emit-poll-cnt 1)

  ;; Phase 3: ADMA global INT_SET/CLEAR multi-channel sync
  (emit-mmio-w32 +adma+ #xC28 #x00000005) ; global set ch0 + ch2
  (emit-imm32 0 +adma+)
  (emit-imm32 3 +shared+)
  (emit (a64-ldrw 1 0 #xC20))
  (emit (a64-strw 1 3 #x08))              ; global status after set (want 0x5)
  (emit (a64-ldrw 1 0 #x010))
  (emit (a64-strw 1 3 #x0C))              ; ch0 status (want 1)
  (emit (a64-ldrw 1 0 #x110))
  (emit (a64-strw 1 3 #x10))              ; ch2 status (want 1)
  (emit-mmio-w32 +adma+ #xC2C #x00000001) ; global clear ch0
  (emit-imm32 0 +adma+)
  (emit-imm32 3 +shared+)
  (emit (a64-ldrw 1 0 #xC20))
  (emit (a64-strw 1 3 #x14))              ; global status after ch0 clear (want 0x4)
  (emit (a64-ldrw 1 0 #x010))
  (emit (a64-strw 1 3 #x18))              ; ch0 status after clear (want 0)
  (emit (a64-ldrw 1 0 #x110))
  (emit (a64-strw 1 3 #x1C))              ; ch2 status still set (want 1)
  (emit-mmio-w32 +adma+ #x118 #x00000001) ; ch2 INT_CLEAR
  (emit-imm32 0 +adma+)
  (emit-imm32 3 +shared+)
  (emit (a64-ldrw 1 0 #xC20))
  (emit (a64-strw 1 3 #x20))              ; global status after ch2 clear (want 0)

  ;; Write completion marker and park in WFI
  (emit-imm32 3 +shared+)
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 3 #x04))
  (emit +insn-wfi+)
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dev-dma-write32 (+ +shared+ #x00) 0)
  (dev-dma-write32 (+ +shared+ #x04) 0)

  (emit-el3-trampoline)
  (emit-irq-handler)
  (emit-el1-program)

  ;; Power on Core 0 and release from reset at TZRAM (Secure EL3)
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (dotimes (i 4000)
    (when (= (dev-dma-read32 (+ +shared+ #x04)) +done-mark+)
      (return))
    (ccplex-step))

  (check "completion marker" (dev-dma-read32 (+ +shared+ #x04)) +done-mark+)
  (check "IRQ count (APE_INT0 FIQ + APE_INT1 IRQ)" (dev-dma-read32 (+ +shared+ #x00)) 2)
  (check "Phase 1 CCPLEX INTID was APE_INT0 (SPI 103 / INTID 135)"
         (dev-dma-read32 (+ +irq-log+ 0)) +irq-ape-int0+)
  (check "Phase 1 AGICC_IAR was SHRD_MBOX2 empty (SPI 38 / INTID 70)"
         (dev-dma-read32 (+ +agic-log+ 0)) +agic-mbox2-empty+)
  (check "Phase 1 LIC bank 3 ISR mirrored bit 7 (SPI 103)"
         (logand (dev-dma-read32 (+ +lic-log+ 0)) #x80) #x80)
  (check "Phase 1 GICD_ISPENDR4 bit 7 cleared before EOIR"
         (logand (dev-dma-read32 (+ +pend-log+ 0)) #x80) 0)
  (check "Phase 2 CCPLEX INTID was APE_INT1 (SPI 102 / INTID 134)"
         (dev-dma-read32 (+ +irq-log+ 4)) +irq-ape-int1+)
  (check "Phase 2 AGICC_IAR was SHRD_MBOX1 full (SPI 33 / INTID 65)"
         (dev-dma-read32 (+ +agic-log+ 4)) +agic-mbox1-full+)
  (check "Phase 2 LIC bank 3 ISR mirrored bit 6 (SPI 102)"
         (logand (dev-dma-read32 (+ +lic-log+ 4)) #x40) #x40)
  (check "Phase 2 GICD_ISPENDR4 bit 6 cleared before EOIR"
         (logand (dev-dma-read32 (+ +pend-log+ 4)) #x40) 0)
  (check "LIC bank 3 bits 6 and 7 cleared after both EOIRs"
         (logand (r32-mmio (+ +lic+ #x310)) #xC0) 0)
  (check "ADMA GLOBAL_INT_STATUS set ch0+ch2"
         (dev-dma-read32 (+ +shared+ #x08)) #x5)
  (check "ADMA CH0 and CH2 INT_STATUS set"
         (list (dev-dma-read32 (+ +shared+ #x0C)) (dev-dma-read32 (+ +shared+ #x10)))
         '(1 1))
  (check "ADMA GLOBAL_INT_CLEAR cleared only ch0"
         (list (dev-dma-read32 (+ +shared+ #x14))
               (dev-dma-read32 (+ +shared+ #x18))
               (dev-dma-read32 (+ +shared+ #x1C)))
         '(4 0 1))
  (check "ADMA CH2 INT_CLEAR cleared GLOBAL_INT_STATUS"
         (dev-dma-read32 (+ +shared+ #x20)) 0)
  (check "unmapped MMIO count" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_ape_fiq_mbox_irq: all passed~%"))

(run-test)
