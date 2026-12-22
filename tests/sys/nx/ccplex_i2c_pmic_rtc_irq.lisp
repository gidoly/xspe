;;;; ccplex_i2c_pmic_rtc_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM) driving
;;;; I2C5 PMIC (MAX77620/MAX77620-RTC/MAX77621, SPI 53 / IRQ 85), I2C1 charger & fuel gauge
;;;; (BQ24193/MAX17050, SPI 38 / IRQ 70), and RTC alarm (SPI 2 / IRQ 34) with GIC-400 Group 1
;;;; SPI delivery into VBAR_EL1+0x280, GICC_IAR dispatch, W1C ack, and GICC_EOIR completion.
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
(defconstant +gicd+      #x50041000)
(defconstant +gicc+      #x50042000)
(defconstant +i2c1+      #x7000C000)
(defconstant +i2c5+      #x7000D000)
(defconstant +rtc+       #x7000E000)
(defconstant +tzram+     #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results/IRQ telemetry)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

;; GIC-400 SPI INTIDs (32 + T210 SPI number)
(defconstant +irq-rtc+   34) ; SPI 2
(defconstant +irq-i2c1+  70) ; SPI 38
(defconstant +irq-i2c5+  85) ; SPI 53
(defconstant +done-mark+ #xCAFE0053)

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
(defconstant +insn-b-self+  #x14000000)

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

(defun emit-i2c-write1 (addr b0 rep-start)
  (let ((hdr (logior (ash addr 1) (if (/= rep-start 0) #x10000 0))))
    (emit-w32 0 #x50 4)
    (emit-w32 0 #x50 0)
    (emit-w32 0 #x50 hdr)
    (emit-w32 0 #x50 (logand b0 #xFF))))

(defun emit-i2c-write2 (addr b0 b1)
  (emit-w32 0 #x50 4)
  (emit-w32 0 #x50 1)
  (emit-w32 0 #x50 (ash addr 1))
  (emit-w32 0 #x50 (logior (logand b0 #xFF) (ash (logand b1 #xFF) 8))))

(defun emit-i2c-read (rd addr reg nbytes)
  (emit-i2c-write1 addr reg 1)
  (emit-w32 0 #x50 4)
  (emit-w32 0 #x50 (- nbytes 1))
  (emit-w32 0 #x50 (logior (ash addr 1) #x80000))
  (emit (a64-ldrw rd 0 #x54)))

(defun emit-core0-el3 ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Distributor: enable Group 0 & Group 1, assign SPIs 32..95 to Group 1
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x084))           ; GICD_IGROUPR1 (INTIDs 32..63 -> Group 1)
  (emit (a64-strw 9 10 #x088))           ; GICD_IGROUPR2 (INTIDs 64..95 -> Group 1)
  ;; Route SPI 2 (INTID 34), SPI 38 (INTID 70), SPI 53 (INTID 85) to Core 0 (target 0x01)
  (emit-imm32 9 #x00010000)
  (emit (a64-strw 9 10 #x820))           ; GICD_ITARGETSR8 byte 2 -> INTID 34
  (emit (a64-strw 9 10 #x844))           ; GICD_ITARGETSR17 byte 2 -> INTID 70
  (emit-imm32 9 #x00000100)
  (emit (a64-strw 9 10 #x854))           ; GICD_ITARGETSR21 byte 1 -> INTID 85
  ;; Enable SPI 2 (RTC), SPI 38 (I2C1), SPI 53 (I2C5) in Distributor
  (emit-imm32 9 (ash 1 2))
  (emit (a64-strw 9 10 #x104))           ; GICD_ISENABLER1
  (emit-imm32 9 (logior (ash 1 6) (ash 1 21)))
  (emit (a64-strw 9 10 #x108))           ; GICD_ISENABLER2
  ;; Unlock NS PMR writes from Secure state
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  ;; Drop Core 0 to NS EL1h in DRAM
  (emit-imm32 15 #x80000000)             ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 15))
  (emit-imm32 15 #x00000401)             ; SCR_EL3.RW=1 | NS=1
  (emit (a64-msr-scr-el3 15))
  (emit-imm32 15 #x000003C5)             ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 15))
  (emit-imm32 15 +el1-code+)
  (emit (a64-msr-elr-el3 15))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-core0-el1 ()
  (emit-at +el1-code+ t)
  ;; Install VBAR_EL1 and SP_EL1
  (emit-imm32 15 +vbar-base+)
  (emit (a64-msr-vbar-el1 15))
  (emit-imm32 15 +sp-base+)
  (emit (a64-mov-sp 15))
  ;; Enable NS GIC-400 CPU interface (Group 1)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))            ; GICC_CTLR = 1
  ;; x3 = shared DRAM base
  (emit-imm32 3 +shared+)

  ;; --- Phase 1: I2C5 PMIC (MAX77620 / MAX77620-RTC / MAX77621) + SPI 53 ---
  (emit-imm32 0 +i2c5+)
  (emit-w32 0 #x00 #xC00)                ; packet mode + NEW_MASTER_FSM
  (emit-i2c-read 2 #x3C #x5C 1)          ; MAX77620 CID4 -> 0x35
  (emit (a64-strw 2 3 #x00))
  (emit-i2c-write2 #x3C #x25 #xEA)       ; LDO1 CNFG1 enable
  (emit-i2c-read 2 #x3C #x26 1)          ; LDO1 CNFG2 POK bit 3 -> 0x08
  (emit (a64-strw 2 3 #x04))
  (emit-i2c-write2 #x3C #x16 #x2A)       ; SD0
  (emit-i2c-write2 #x3C #x17 #x30)       ; SD1
  (emit-i2c-read 2 #x3C #x14 1)          ; STATSD -> 0x00
  (emit (a64-strw 2 3 #x08))
  (emit-i2c-read 2 #x68 #x03 1)          ; MAX77620-RTC CONTROL -> 0x03
  (emit (a64-strw 2 3 #x0C))
  (emit-i2c-write2 #x68 #x04 #x11)       ; UPDATE0 = write+read update
  (emit-i2c-read 2 #x68 #x04 1)          ; UPDATE0 self-clears -> 0x00
  (emit (a64-strw 2 3 #x10))
  (emit-i2c-read 2 #x68 #x05 1)          ; UPDATE1 -> 0x03
  (emit (a64-strw 2 3 #x14))
  (emit-i2c-read 2 #x1B #x05 1)          ; MAX77621 CPU CHIPID1 -> 0x21
  (emit (a64-strw 2 3 #x18))
  (emit-i2c-read 2 #x1C #x06 1)          ; MAX77621 GPU CHIPID2 -> 0x01
  (emit (a64-strw 2 3 #x1C))
  (emit (a64-ldrw 2 0 #x1C))             ; I2C5 PKT_STATUS (NOACK)
  (emit (a64-strw 2 3 #x20))
  (emit-w32 0 #x64 #xC0)                 ; enable I2C5 packet-complete IRQ (SPI 53 / INTID 85)
  (emit +insn-daifclr+)
  (emit (a64-ldrw 6 3 #x44))             ; wait for I2C5 IRQ handler to ack & record count == 1
  (emit (a64-cmp-imm 6 1))
  (emit (a64-bcond 1 -2))

  ;; --- Phase 2: I2C1 Charger (BQ24193) & Fuel Gauge (MAX17050) + SPI 38 ---
  (emit-imm32 0 +i2c1+)
  (emit-w32 0 #x00 #xC00)                ; packet mode + NEW_MASTER_FSM
  (emit-i2c-write2 #x6B #x00 #x37)       ; BQ24193 reg 0x00
  (emit-i2c-write2 #x6B #x01 #x1B)       ; BQ24193 reg 0x01
  (emit-i2c-read 2 #x6B #x00 1)
  (emit (a64-strw 2 3 #x24))
  (emit-i2c-read 2 #x6B #x01 1)
  (emit (a64-strw 2 3 #x28))
  (emit-i2c-read 2 #x36 #x06 2)          ; MAX17050 RepSOC -> 0x6400
  (emit (a64-strw 2 3 #x2C))
  (emit-i2c-read 2 #x36 #x08 2)          ; MAX17050 TEMP -> 0x1900
  (emit (a64-strw 2 3 #x30))
  (emit-i2c-read 2 #x36 #x09 2)          ; MAX17050 VCELL -> 0xD200
  (emit (a64-strw 2 3 #x34))
  (emit (a64-ldrw 2 0 #x1C))             ; I2C1 PKT_STATUS (NOACK)
  (emit (a64-strw 2 3 #x38))
  (emit-w32 0 #x64 #xC0)                 ; enable I2C1 packet-complete IRQ (SPI 38 / INTID 70)
  (emit (a64-ldrw 6 3 #x4C))             ; wait for I2C1 IRQ handler to ack & record count == 1
  (emit (a64-cmp-imm 6 1))
  (emit (a64-bcond 1 -2))

  ;; --- Phase 3: T210 RTC alarm + SPI 2 ---
  (emit-imm32 0 +rtc+)
  (emit-w32 0 #x14 5)                    ; SEC_ALARM0 = 5s
  (emit-w32 0 #x1C 2500)                 ; MSEC_ALARM0 = 2500ms
  (emit-w32 0 #x28 #x5)                  ; INTR_MASK = SEC_ALARM0 | MSEC_ALARM0
  (emit +insn-wfi+)                      ; wait for GIC SPI 2 (INTID 34)
  (emit (a64-ldrw 2 0 #x10))             ; MILLISECONDS (latches SHADOW_SECONDS)
  (emit (a64-strw 2 3 #x40))
  (emit (a64-ldrw 2 0 #x0C))             ; SHADOW_SECONDS
  (emit (a64-strw 2 3 #x3C))

  ;; Completion marker and park
  (emit-imm32 9 +done-mark+)
  (emit (a64-strw 9 3 #x60))
  (emit +insn-b-self+))

(defun emit-core0-irq ()
  ;; Dedicated registers x16..x21 to preserve main thread x0..x15.
  (emit-at (+ +vbar-base+ #x280) t)
  (emit-imm32 16 +gicc+)
  (emit-imm32 17 +shared+)
  (emit (a64-ldrw 18 16 #x00C))          ; w18 = GICC_IAR
  (emit (a64-and-imm3ff 19 18))          ; w19 = INTID (low 10 bits)

  ;; Branch to I2C5 handler if INTID == 85
  (emit (a64-cmp-imm 19 +irq-i2c5+))
  (let ((br-not-i2c5 *emit-pc*))
    (emit 0)
    (emit-imm32 20 +i2c5+)
    (emit-imm32 21 #xC0)
    (emit (a64-strw 21 20 #x68))         ; W1C I2C5 INT_STATUS
    (emit (a64-strw 18 17 #x48))         ; record I2C5 IAR
    (emit (a64-ldrw 21 17 #x44))
    (emit (a64-add-imm 21 21 1))
    (emit (a64-strw 21 17 #x44))         ; I2C5 IRQ count += 1
    (let ((br-done-i2c5 *emit-pc*))
      (emit 0)
      (patch-dram br-not-i2c5 (a64-bcond 1 (ash (- *emit-pc* br-not-i2c5) -2)))

      ;; Branch to I2C1 handler if INTID == 70
      (emit (a64-cmp-imm 19 +irq-i2c1+))
      (let ((br-not-i2c1 *emit-pc*))
        (emit 0)
        (emit-imm32 20 +i2c1+)
        (emit-imm32 21 #xC0)
        (emit (a64-strw 21 20 #x68))     ; W1C I2C1 INT_STATUS
        (emit (a64-strw 18 17 #x50))     ; record I2C1 IAR
        (emit (a64-ldrw 21 17 #x4C))
        (emit (a64-add-imm 21 21 1))
        (emit (a64-strw 21 17 #x4C))     ; I2C1 IRQ count += 1
        (let ((br-done-i2c1 *emit-pc*))
          (emit 0)
          (patch-dram br-not-i2c1 (a64-bcond 1 (ash (- *emit-pc* br-not-i2c1) -2)))

          ;; Branch to RTC handler if INTID == 34
          (emit (a64-cmp-imm 19 +irq-rtc+))
          (let ((br-not-rtc *emit-pc*))
            (emit 0)
            (emit-imm32 20 +rtc+)
            (emit-imm32 21 #x7)
            (emit (a64-strw 21 20 #x2C)) ; W1C RTC INTR_STATUS
            (emit (a64-strw 18 17 #x58)) ; record RTC IAR
            (emit (a64-ldrw 21 17 #x54))
            (emit (a64-add-imm 21 21 1))
            (emit (a64-strw 21 17 #x54)) ; RTC IRQ count += 1
            (patch-dram br-not-rtc (a64-bcond 1 (ash (- *emit-pc* br-not-rtc) -2))))

          (let ((epilogue *emit-pc*))
            (patch-dram br-done-i2c5 (a64-b (ash (- epilogue br-done-i2c5) -2)))
            (patch-dram br-done-i2c1 (a64-b (ash (- epilogue br-done-i2c1) -2))))))))

  ;; Total IRQ count += 1, EOIR, ERET
  (emit (a64-ldrw 21 17 #x5C))
  (emit (a64-add-imm 21 21 1))
  (emit (a64-strw 21 17 #x5C))
  (emit (a64-strw 18 16 #x010))          ; GICC_EOIR
  (emit +insn-eret+))

(defun step-until-wait-or-done (c limit)
  (let ((steps 0))
    (loop while (and (< steps limit)
                     (= (a64-wait c) 0)
                     (/= (dev-dma-read32 (+ +shared+ #x60)) +done-mark+))
          do (ccplex-step)
             (setq steps (+ steps 1)))
    steps))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  ;; Clear shared DRAM telemetry
  (dotimes (i 32) (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  ;; Emit EL3 bootstrap (TZRAM) and NS EL1h code + IRQ vector (DRAM)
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
    ;; Phases 1 & 2 handle I2C5 SPI 53 and I2C1 SPI 38 synchronously via soc-i2c-write -> soc-line,
    ;; then Phase 3 arms RTC alarms and parks in WFI awaiting SPI 2 (INTID 34).
    (step-until-wait-or-done c0 1000)
    (check "core 0 NS EL1h handled I2C5 SPI 53 and I2C1 SPI 38, waiting in WFI for RTC SPI 2"
           (list (a64-el c0)
                 (dev-dma-read32 (+ +shared+ #x44))
                 (dev-dma-read32 (+ +shared+ #x48))
                 (dev-dma-read32 (+ +shared+ #x4C))
                 (dev-dma-read32 (+ +shared+ #x50))
                 (a64-wait c0))
           '(1 1 85 1 70 1))
    ;; Advance time to 3.4s so MSEC_ALARM0 (2500ms) fires and wakes Core 0 from WFI
    (setq *soc-us* 3400000)
    (sys.nx.soc::soc-irqs)
    (ccplex-step) ; wake from WFI and enter IRQ handler

    ;; Finish Phase 3 and park with completion marker
    (step-until-wait-or-done c0 500)
    (sys.nx.soc::soc-irqs)

    (check "I2C5 MAX77620/MAX77620-RTC/MAX77621 probes and NOACK=0"
           (list (logand (dev-dma-read32 (+ +shared+ #x00)) #xFF)
                 (logand (dev-dma-read32 (+ +shared+ #x04)) #xFF)
                 (logand (dev-dma-read32 (+ +shared+ #x08)) #xFF)
                 (logand (dev-dma-read32 (+ +shared+ #x0C)) #xFF)
                 (logand (dev-dma-read32 (+ +shared+ #x10)) #xFF)
                 (logand (dev-dma-read32 (+ +shared+ #x14)) #xFF)
                 (logand (dev-dma-read32 (+ +shared+ #x18)) #xFF)
                 (logand (dev-dma-read32 (+ +shared+ #x1C)) #xFF)
                 (logand (dev-dma-read32 (+ +shared+ #x20)) #xF))
           '(#x35 #x08 #x00 #x03 #x00 #x03 #x21 #x01 0))

    (check "I2C1 BQ24193 R/W and MAX17050 16-bit fuel-gauge telemetry"
           (list (logand (dev-dma-read32 (+ +shared+ #x24)) #xFF)
                 (logand (dev-dma-read32 (+ +shared+ #x28)) #xFF)
                 (logand (dev-dma-read32 (+ +shared+ #x2C)) #xFFFF)
                 (logand (dev-dma-read32 (+ +shared+ #x30)) #xFFFF)
                 (logand (dev-dma-read32 (+ +shared+ #x34)) #xFFFF)
                 (logand (dev-dma-read32 (+ +shared+ #x38)) #xF))
           '(#x37 #x1B #x6400 #x1900 #xD200 0))

    (check "RTC alarm SPI 2 handled, ms=400 latched shadow_seconds=3"
           (list (dev-dma-read32 (+ +shared+ #x54))
                 (dev-dma-read32 (+ +shared+ #x58))
                 (dev-dma-read32 (+ +shared+ #x40))
                 (dev-dma-read32 (+ +shared+ #x3C)))
           '(1 34 400 3))

    (check "total IRQ count is 3 and completion marker written"
           (list (dev-dma-read32 (+ +shared+ #x5C))
                 (dev-dma-read32 (+ +shared+ #x60)))
           (list 3 +done-mark+))

    (check "all GIC SPI pending bits deasserted after W1C + EOIR"
           (list (ldb (byte 1 2)  (soc-read32 #x50041204))
                 (ldb (byte 1 6)  (soc-read32 #x50041208))
                 (ldb (byte 1 21) (soc-read32 #x50041208)))
           '(0 0 0))

    (check "no unmapped SoC accesses"
           *soc-unmapped*
           0))
  (format t "nx_ccplex_i2c_pmic_rtc_irq: all passed~%"))

(run-test)
