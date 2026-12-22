;;;; ccplex_host1x_cdma_mlock_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; driving Host1x (5000_0000h) MLOCK_0 acquire/owner/release, SYNCPT_BASE_0
;;;; 16-bit masking, channel 0 CDMA pushbuffer execution from DRAM (DMASTOP hold,
;;;; SETCLASS/IMM/NONINCR INCR_SYNCPT, ring-buffer wrap across DMAEND->DMASTART),
;;;; and synchronous LIC bank 2 bit 1 / GIC-400 Group 1 SPI 65 (INTID 97) delivery
;;;; into VBAR_EL1+0x280.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+       #xFFFFFFFF)
(defconstant +car+       #x60006000)
(defconstant +flow+      #x60007000)
(defconstant +sb+        #x6000C000)
(defconstant +pmc+       #x7000E400)
(defconstant +host1x+    #x50000000)
(defconstant +gicd+      #x50041000)
(defconstant +gicc+      #x50042000)
(defconstant +lic+       #x60004000)
(defconstant +tzram+     #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results/IRQ telemetry, CDMA ring)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +cdma-ring+ #x80030000)
(defconstant +cdma-end+  #x80030040)

;; GIC-400 SPI INTID (32 + T210 SPI 65; LIC bank 2 bit 1; UNVERIFIED live boot)
(defconstant +irq-host1x+ 97)
(defconstant +init-mark+  #xCAFE0057)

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

(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)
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

(defun patch-dram (pc insn)
  (dev-dma-write32 pc insn))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-w32 (rn off val)
  (emit-imm32 1 val)
  (emit (a64-strw 1 rn off)))

(defun emit-core0-el3 ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Distributor: enable Group 0 & Group 1, assign INTIDs 96..127 to Group 1
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x08C))           ; GICD_IGROUPR3 (INTIDs 96..127 -> Group 1)
  ;; Route INTID 97 (SPI 65, Host1x) to Core 0 (target 0x01 in byte 1 of ITARGETSR24)
  (emit-imm32 9 #x00000100)
  (emit (a64-strw 9 10 #x860))           ; GICD_ITARGETSR24
  ;; Enable INTID 97 (bit 1) in GICD_ISENABLER3
  (emit-imm32 9 (ash 1 1))
  (emit (a64-strw 9 10 #x10C))
  ;; Unlock NS PMR writes from Secure state
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  ;; Drop Core 0 to NS EL1h in DRAM
  (emit-imm32 15 #x80000000)             ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 15))
  (emit-imm32 15 #x00000401)             ; SCR_EL3.RW=1 | NS=1
  (emit (a64-msr-scr-el3 15))
  (emit +insn-isb+)
  (emit-imm32 15 #x000003C5)             ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 15))
  (emit-imm32 15 +el1-code+)
  (emit (a64-msr-elr-el3 15))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-core0-el1 ()
  (emit-at +el1-code+ t)
  ;; Set SP_EL1 and VBAR_EL1
  (emit-imm32 15 +sp-base+)
  (emit (a64-mov-sp 15))
  (emit-imm32 15 +vbar-base+)
  (emit (a64-msr-vbar-el1 15))
  (emit +insn-isb+)
  ;; Enable GICC Group 1 signaling
  (emit-imm32 8 +gicc+)
  (emit-w32 8 #x000 1)                   ; GICC_CTLR = EnableGrp1
  (emit-imm32 3 +shared+)
  (emit-imm32 10 +host1x+)

  ;; 1. Host1x MLOCK_0 acquire, owner check, release, owner check
  (emit (a64-ldrw 0 10 #x23C0))          ; MLOCK_0 acquire -> 0
  (emit (a64-strw 0 3 #x30))
  (emit (a64-ldrw 0 10 #x2440))          ; MLOCK_OWNER_0 -> 2 (CPU)
  (emit (a64-strw 0 3 #x34))
  (emit-w32 10 #x23C0 0)                 ; MLOCK_0 release
  (emit (a64-ldrw 0 10 #x2440))          ; MLOCK_OWNER_0 -> 0
  (emit (a64-strw 0 3 #x38))

  ;; 2. Host1x SYNCPT_BASE_0 16-bit masking
  (emit-w32 10 #x2700 #x00000042)
  (emit (a64-ldrw 0 10 #x2700))          ; #x42
  (emit (a64-strw 0 3 #x3C))
  (emit-w32 10 #x2700 #xFFFF1234)
  (emit (a64-ldrw 0 10 #x2700))          ; #x1234 (masked to 16 bits)
  (emit (a64-strw 0 3 #x40))

  ;; 3. Arm syncpt 7 threshold = 3 and enable CPU0 threshold IRQ (bit 7)
  (emit-w32 10 #x339C 3)                 ; SYNCPT_THRESH_7 = 3
  (emit-w32 10 #x3020 #x80)              ; SYNCPT_THRESH_INT_ENABLE_CPU0_0 bit 7

  ;; 4. Program Host1x ch0 CDMA ring while DMASTOP (bit 0) holds execution
  (emit-w32 10 #x0024 1)                 ; DMACTRL = DMASTOP
  (emit-w32 10 #x0014 +cdma-ring+)       ; DMASTART
  (emit-w32 10 #x0020 +cdma-end+)        ; DMAEND
  (emit-w32 10 #x001C +cdma-ring+)       ; DMAGET
  (emit-w32 10 #x0018 (+ +cdma-ring+ #x14)) ; DMAPUT (5 words)
  (emit (a64-ldrw 0 10 #x309C))          ; SYNCPT_7 still 0 while stopped
  (emit (a64-strw 0 3 #x44))
  (emit (a64-ldrw 0 10 #x001C))          ; DMAGET still at ring start
  (emit (a64-strw 0 3 #x48))

  ;; Mark init complete, unmask IRQ, kick ch0 CDMA (DMACTRL = 0) -> fires SPI 65
  (emit-w32 3 #x60 +init-mark+)
  (emit +insn-daifclr+)
  (emit-w32 10 #x0024 0)                 ; DMACTRL = 0 (run pushbuffer)
  (let ((loop-pc *emit-pc*))
    (emit +insn-wfi+)
    (emit (a64-b (ash (- loop-pc *emit-pc*) -2)))))

(defun emit-core0-irq ()
  (emit-at (+ +vbar-base+ #x280) t)
  (emit-imm32 3 +shared+)
  (emit-imm32 8 +gicc+)
  (emit-imm32 11 +lic+)
  (emit (a64-ldrw 4 8 #x00C))            ; x4 = GICC_IAR
  (emit (a64-and-imm3ff 5 4))            ; x5 = INTID
  ;; Increment total IRQ count & record last INTID
  (emit (a64-ldrw 2 3 #x00))
  (emit (a64-add-imm 2 2 1))
  (emit (a64-strw 2 3 #x00))
  (emit (a64-strw 5 3 #x0C))

  ;; Branch if INTID == 97 (Host1x, SPI 65)
  (emit (a64-cmp-imm 5 +irq-host1x+))
  (let ((br-not-h1x *emit-pc*))
    (emit 0)
    (emit-imm32 10 +host1x+)
    (emit (a64-ldrw 2 3 #x04))
    (emit (a64-add-imm 2 2 1))
    (emit (a64-strw 2 3 #x04))           ; shared[0x04] = host1x_irqs
    (emit (a64-ldrw 0 11 #x210))         ; LIC bank 2 ISR (SPI 64..95)
    (emit (a64-strw 0 3 #x10))
    (emit (a64-ldrw 0 10 #x2100))        ; HOST1X_SYNC_INTSTATUS
    (emit (a64-strw 0 3 #x14))
    (emit (a64-ldrw 0 10 #x2F80))        ; SYNCPT_THRESH_CPU0_INT_STATUS_0
    (emit (a64-strw 0 3 #x18))
    (emit (a64-ldrw 0 10 #x309C))        ; SYNCPT_7
    (emit (a64-strw 0 3 #x1C))
    (emit (a64-ldrw 0 10 #x001C))        ; DMAGET
    (emit (a64-strw 0 3 #x20))
    ;; W1C SYNCPT_THRESH_CPU0_INT_STATUS_0 bit 7 to drop level-triggered SPI 65
    (emit-w32 10 #x2F80 #x80)
    (patch-dram br-not-h1x (a64-bcond 1 (ash (- *emit-pc* br-not-h1x) -2))))

  ;; Common EOIR + ERET
  (emit (a64-strw 4 8 #x010))            ; GICC_EOIR
  (emit +insn-eret+))

(defun step-until-wait (cpu max-steps)
  (dotimes (i max-steps)
    (when (/= (a64-wait cpu) 0)
      (return-from step-until-wait i))
    (ccplex-step))
  max-steps)

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 32) (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  ;; Seed first CDMA pushbuffer in DRAM (5 words -> increments syncpt 7 by 3)
  (dev-dma-write32 (+ +cdma-ring+ #x00) #x00000000) ; SETCLASS class 0, mask 0
  (dev-dma-write32 (+ +cdma-ring+ #x04) #x40000007) ; IMM INCR_SYNCPT syncpt 7
  (dev-dma-write32 (+ +cdma-ring+ #x08) #x20000002) ; NONINCR INCR_SYNCPT count=2
  (dev-dma-write32 (+ +cdma-ring+ #x0C) 7)          ; syncpt 7
  (dev-dma-write32 (+ +cdma-ring+ #x10) 7)          ; syncpt 7
  (emit-core0-el3)
  (emit-core0-el1)
  (emit-core0-irq)
  ;; Power on Core 0 and release from reset at TZRAM
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((c0 (aref *ccplex* 0)))
    ;; Boot EL3 -> NS EL1h, test MLOCK/BASE, kick CDMA pushbuffer -> fires SPI 65, park in WFI
    (step-until-wait c0 1000)
    (check "core 0 booted EL3->NS EL1h, kicked Host1x CDMA, parked in WFI"
           (list (a64-el c0)
                 (dev-dma-read32 (+ +shared+ #x60))
                 (a64-wait c0))
           (list 1 +init-mark+ 1))

    (check "Host1x MLOCK_0 acquire/owner/release sequence succeeded"
           (list (dev-dma-read32 (+ +shared+ #x30))
                 (dev-dma-read32 (+ +shared+ #x34))
                 (dev-dma-read32 (+ +shared+ #x38)))
           '(0 2 0))

    (check "Host1x SYNCPT_BASE_0 masked writes to 16 bits"
           (list (dev-dma-read32 (+ +shared+ #x3C))
                 (dev-dma-read32 (+ +shared+ #x40)))
           '(#x42 #x1234))

    (check "Host1x ch0 CDMA held execution while DMACTRL.DMASTOP=1"
           (list (dev-dma-read32 (+ +shared+ #x44))
                 (dev-dma-read32 (+ +shared+ #x48)))
           (list 0 +cdma-ring+))

    (check "Host1x SPI 65 (INTID 97) fired via LIC bank 2 bit 1 after DRAM pushbuffer"
           (list (dev-dma-read32 (+ +shared+ #x04))
                 (dev-dma-read32 (+ +shared+ #x10))
                 (dev-dma-read32 (+ +shared+ #x14))
                 (dev-dma-read32 (+ +shared+ #x18))
                 (dev-dma-read32 (+ +shared+ #x1C))
                 (dev-dma-read32 (+ +shared+ #x20)))
           (list 1 #x00000002 #x40000000 #x00000080 3 (+ +cdma-ring+ #x14)))

    ;; Second IRQ: wrap-around pushbuffer across DMAEND (#x80030040) -> DMASTART (#x80030000)
    (w32-mmio (+ +host1x+ #x339C) 5)                 ; re-arm SYNCPT_THRESH_7 = 5
    (dev-dma-write32 (+ +cdma-ring+ #x3C) #x40000007) ; IMM INCR_SYNCPT syncpt 7
    (dev-dma-write32 (+ +cdma-ring+ #x00) #x20000001) ; NONINCR INCR_SYNCPT count=1
    (dev-dma-write32 (+ +cdma-ring+ #x04) 7)          ; syncpt 7
    (w32-mmio (+ +host1x+ #x0024) 1)                  ; DMACTRL = DMASTOP
    (w32-mmio (+ +host1x+ #x001C) (+ +cdma-ring+ #x3C)) ; DMAGET = #x8003003C
    (w32-mmio (+ +host1x+ #x0018) (+ +cdma-ring+ #x08)) ; DMAPUT = #x80030008 (wraps!)
    (w32-mmio (+ +host1x+ #x0024) 0)                  ; DMACTRL = 0 (kick wrap pushbuffer)
    (ccplex-step)
    (step-until-wait c0 500)

    (check "second Host1x CDMA wrap pushbuffer fired SPI 65 and advanced syncpt 7 to 5"
           (list (dev-dma-read32 (+ +shared+ #x00))
                 (dev-dma-read32 (+ +shared+ #x04))
                 (dev-dma-read32 (+ +shared+ #x0C))
                 (dev-dma-read32 (+ +shared+ #x1C))
                 (dev-dma-read32 (+ +shared+ #x20))
                 (ldb (byte 1 1) (soc-read32 #x5004120C))
                 (ldb (byte 1 1) (soc-read32 #x60004210)))
           (list 2 2 97 5 (+ +cdma-ring+ #x08) 0 0))

    (check "no unmapped SoC accesses"
           *soc-unmapped*
           0))
  (format t "nx_ccplex_host1x_cdma_mlock_irq: all passed~%"))

(run-test)
