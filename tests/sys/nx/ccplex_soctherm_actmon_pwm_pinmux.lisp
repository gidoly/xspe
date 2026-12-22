;;;; ccplex_soctherm_actmon_pwm_pinmux.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; driving PINMUX sticky LOCK, PWM channels 0..3 (including thermal fan-ramp response),
;;;; SOCTHERM TSENSOR STOP/VALID + THERMCTL_INTR (SPI 48 / INTID 80 / LIC bank 1 bit 16),
;;;; and ACTMON DEV_AVG_COUNT + GLB_STATUS/DEV_INTR_STATUS (SPI 45 / INTID 77 / LIC bank 1 bit 13)
;;;; through GIC-400 Group 1 SPI delivery into VBAR_EL1+0x280, W1C ack, and GICC_EOIR completion.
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
(defconstant +actmon+    #x6000C800)
(defconstant +pmc+       #x7000E400)
(defconstant +pinmux+    #x70003000)
(defconstant +pwm+       #x7000A000)
(defconstant +soctherm+  #x700E2000)
(defconstant +gicd+      #x50041000)
(defconstant +gicc+      #x50042000)
(defconstant +lic+       #x60004000)
(defconstant +tzram+     #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results/IRQ telemetry)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

;; GIC-400 SPI INTIDs (32 + T210 SPI number; UNVERIFIED live boot)
(defconstant +irq-actmon+   77) ; SPI 45, LIC bank 1 bit 13
(defconstant +irq-soctherm+ 80) ; SPI 48, LIC bank 1 bit 16
(defconstant +init-mark+    #xCAFE0055)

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
  ;; Configure GIC-400 Distributor: enable Group 0 & Group 1, assign INTIDs 64..95 to Group 1
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x088))           ; GICD_IGROUPR2 (INTIDs 64..95 -> Group 1)
  ;; Route INTID 77 (SPI 45, ACTMON) and INTID 80 (SPI 48, SOCTHERM) to Core 0 (target 0x01)
  (emit-imm32 9 #x00000100)
  (emit (a64-strw 9 10 #x84C))           ; GICD_ITARGETSR19 byte 1 -> INTID 77
  (emit-imm32 9 #x00000001)
  (emit (a64-strw 9 10 #x850))           ; GICD_ITARGETSR20 byte 0 -> INTID 80
  ;; Enable INTID 77 (bit 13) and INTID 80 (bit 16) in GICD_ISENABLER2
  (emit-imm32 9 (logior (ash 1 13) (ash 1 16)))
  (emit (a64-strw 9 10 #x108))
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

  ;; 1. PINMUX sticky LOCK bit 7 test
  (emit-imm32 12 +pinmux+)
  (emit-w32 12 #x100 #x00000095)         ; write with LOCK (bit 7) set
  (emit-w32 12 #x100 #x00000000)         ; must be ignored once locked
  (emit (a64-ldrw 0 12 #x100))
  (emit (a64-strw 0 3 #x30))             ; shared[0x30] = locked pad readback
  (emit-w32 12 #x104 #x00000048)         ; unlocked sibling pad
  (emit (a64-ldrw 0 12 #x104))
  (emit (a64-strw 0 3 #x34))             ; shared[0x34] = unlocked pad readback

  ;; 2. PWM channels 0..3 initial configuration
  (emit-imm32 13 +pwm+)
  (emit-w32 13 #x00 #x80010010)
  (emit-w32 13 #x10 #x80020020)
  (emit-w32 13 #x20 #x80030030)
  (emit-w32 13 #x30 #x80040040)
  (emit (a64-ldrw 0 13 #x00))
  (emit (a64-strw 0 3 #x38))
  (emit (a64-ldrw 0 13 #x10))
  (emit (a64-strw 0 3 #x3C))
  (emit (a64-ldrw 0 13 #x20))
  (emit (a64-strw 0 3 #x40))
  (emit (a64-ldrw 0 13 #x30))
  (emit (a64-strw 0 3 #x44))

  ;; 3. SOCTHERM sensor temp, STOP/VALID toggle, and THERMCTL_INTR_ENABLE
  (emit-imm32 10 +soctherm+)
  (emit (a64-ldrw 0 10 #x088))           ; SENSOR_TEMP1 (RO #x04600460)
  (emit (a64-strw 0 3 #x48))
  (emit-w32 10 #x000 1)                  ; CONFIG0.STOP = 1
  (emit (a64-ldrw 0 10 #x00C))           ; TSENSOR_STATUS0 (VALID cleared -> 0)
  (emit (a64-strw 0 3 #x4C))
  (emit-w32 10 #x000 0)                  ; CONFIG0.STOP = 0
  (emit (a64-ldrw 0 10 #x00C))           ; TSENSOR_STATUS0 (VALID restored -> #x80000000)
  (emit (a64-strw 0 3 #x50))
  (emit-w32 10 #x0E4 #x00000005)         ; THERMCTL_INTR_ENABLE = bits 0, 2

  ;; 4. ACTMON global period + dev 0 enable & DEV_AVG_COUNT readback
  (emit-imm32 14 +actmon+)
  (emit-w32 14 #x004 #x00000105)         ; GLB_PERIOD_CTRL
  (emit-w32 14 #x08C #x00012345)         ; dev 0 DEV_INIT_AVG
  (emit-w32 14 #x080 #x80000000)         ; dev 0 DEV_CTRL.ENB = 1
  (emit (a64-ldrw 0 14 #x0A0))           ; dev 0 DEV_AVG_COUNT
  (emit (a64-strw 0 3 #x54))

  ;; Mark init complete, unmask IRQ, park in WFI loop
  (emit-w32 3 #x58 +init-mark+)
  (emit +insn-daifclr+)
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

  ;; Branch if INTID == 80 (SOCTHERM, SPI 48)
  (emit (a64-cmp-imm 5 +irq-soctherm+))
  (let ((br-not-therm *emit-pc*))
    (emit 0)
    (emit-imm32 10 +soctherm+)
    (emit (a64-ldrw 2 3 #x04))
    (emit (a64-add-imm 2 2 1))
    (emit (a64-strw 2 3 #x04))           ; shared[0x04] = soctherm_irqs
    (emit (a64-ldrw 0 10 #x0E0))         ; THERMCTL_INTR_STATUS
    (emit (a64-strw 0 3 #x10))
    (emit (a64-ldrw 0 11 #x110))         ; LIC bank 1 ISR (SPI 32..63)
    (emit (a64-strw 0 3 #x14))
    (emit-w32 10 #x0E0 #x000000FF)       ; W1C THERMCTL_INTR_STATUS
    ;; Fan ramp response on PWM channel 0
    (emit-imm32 13 +pwm+)
    (emit-w32 13 #x00 #x800500FF)
    (let ((br-eoir *emit-pc*))
      (emit 0)
      (patch-dram br-not-therm (a64-bcond 1 (ash (- *emit-pc* br-not-therm) -2)))

      ;; Branch if INTID == 77 (ACTMON, SPI 45)
      (emit (a64-cmp-imm 5 +irq-actmon+))
      (let ((br-not-actmon *emit-pc*))
        (emit 0)
        (emit-imm32 14 +actmon+)
        (emit (a64-ldrw 2 3 #x08))
        (emit (a64-add-imm 2 2 1))
        (emit (a64-strw 2 3 #x08))       ; shared[0x08] = actmon_irqs
        (emit (a64-ldrw 0 14 #x000))     ; GLB_STATUS
        (emit (a64-strw 0 3 #x18))
        (emit (a64-ldrw 0 14 #x0A4))     ; dev 0 DEV_INTR_STATUS
        (emit (a64-strw 0 3 #x1C))
        (emit (a64-ldrw 0 14 #x224))     ; dev 6 DEV_INTR_STATUS
        (emit (a64-strw 0 3 #x20))
        (emit (a64-ldrw 0 11 #x110))     ; LIC bank 1 ISR (SPI 32..63)
        (emit (a64-strw 0 3 #x24))
        (emit-w32 14 #x0A4 #xFFFFFFFF)   ; W1C dev 0 DEV_INTR_STATUS
        (emit-w32 14 #x224 #xFFFFFFFF)   ; W1C dev 6 DEV_INTR_STATUS
        (patch-dram br-not-actmon (a64-bcond 1 (ash (- *emit-pc* br-not-actmon) -2))))

      ;; Common EOIR + ERET
      (patch-dram br-eoir (a64-b (ash (- *emit-pc* br-eoir) -2)))
      (emit (a64-strw 4 8 #x010))        ; GICC_EOIR
      (emit +insn-eret+))))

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
    ;; Boot EL3 -> NS EL1h, run init sequence, park in WFI
    (step-until-wait c0 500)
    (check "core 0 booted EL3->NS EL1h, initialized subsystems, parked in WFI"
           (list (a64-el c0)
                 (dev-dma-read32 (+ +shared+ #x58))
                 (a64-wait c0))
           (list 1 +init-mark+ 1))

    (check "PINMUX sticky LOCK bit 7 preserved and sibling pad independent"
           (list (dev-dma-read32 (+ +shared+ #x30))
                 (dev-dma-read32 (+ +shared+ #x34)))
           '(#x95 #x48))

    (check "PWM channels 0..3 programmed distinctly from NS EL1h"
           (list (dev-dma-read32 (+ +shared+ #x38))
                 (dev-dma-read32 (+ +shared+ #x3C))
                 (dev-dma-read32 (+ +shared+ #x40))
                 (dev-dma-read32 (+ +shared+ #x44)))
           '(#x80010010 #x80020020 #x80030030 #x80040040))

    (check "SOCTHERM temp RO, STOP/VALID toggle, and ACTMON DEV_AVG_COUNT"
           (list (dev-dma-read32 (+ +shared+ #x48))
                 (dev-dma-read32 (+ +shared+ #x4C))
                 (dev-dma-read32 (+ +shared+ #x50))
                 (dev-dma-read32 (+ +shared+ #x54)))
           '(#x04600460 0 #x80000000 #x00012345))

    ;; Masked SOCTHERM bit (bit 3 not in THERMCTL_INTR_ENABLE=#x05) must not assert SPI 48
    (setf (dev-reg sys.nx.soc::*soctherm* #x0E0) #x00000008)
    (sys.nx.soc::soc-irqs)
    (check "masked SOCTHERM status bit does not assert GIC SPI 48"
           (list (ldb (byte 1 16) (soc-read32 #x50041208))
                 (dev-dma-read32 (+ +shared+ #x04)))
           '(0 0))

    ;; Inject unmasked SOCTHERM thermal trip (bit 0 | bit 2) -> SPI 48 / INTID 80
    (setf (dev-reg sys.nx.soc::*soctherm* #x0E0) #x00000005)
    (sys.nx.soc::soc-irqs)
    (ccplex-step)
    (step-until-wait c0 500)

    (check "SOCTHERM SPI 48 (INTID 80) fired, acked W1C, and ramped PWM0"
           (list (dev-dma-read32 (+ +shared+ #x04))
                 (dev-dma-read32 (+ +shared+ #x10))
                 (dev-dma-read32 (+ +shared+ #x14))
                 (soc-read32 (+ +soctherm+ #x0E0))
                 (soc-read32 (+ +pwm+ #x00)))
           '(1 #x05 #x00010000 0 #x800500FF))

    ;; Inject ACTMON dev 0 and dev 6 interrupt status -> GLB_STATUS=#x41 -> SPI 45 / INTID 77
    (setf (dev-reg sys.nx.soc::*actmon* #x0A4) #x10000001
          (dev-reg sys.nx.soc::*actmon* #x224) #x20000002)
    (sys.nx.soc::soc-irqs)
    (ccplex-step)
    (step-until-wait c0 500)

    (check "ACTMON SPI 45 (INTID 77) reported GLB_STATUS #x41 and cleared on W1C"
           (list (dev-dma-read32 (+ +shared+ #x08))
                 (dev-dma-read32 (+ +shared+ #x18))
                 (dev-dma-read32 (+ +shared+ #x1C))
                 (dev-dma-read32 (+ +shared+ #x20))
                 (dev-dma-read32 (+ +shared+ #x24))
                 (soc-read32 (+ +actmon+ #x000)))
           '(1 #x41 #x10000001 #x20000002 #x00002000 0))

    (check "total IRQ count is 2, last INTID 77, GIC pending bits clear"
           (list (dev-dma-read32 (+ +shared+ #x00))
                 (dev-dma-read32 (+ +shared+ #x0C))
                 (ldb (byte 1 13) (soc-read32 #x50041208))
                 (ldb (byte 1 16) (soc-read32 #x50041208)))
           '(2 77 0 0))

    (check "no unmapped SoC accesses"
           *soc-unmapped*
           0))
  (format t "nx_ccplex_soctherm_actmon_pwm_pinmux: all passed~%"))

(run-test)
