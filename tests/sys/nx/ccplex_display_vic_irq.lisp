;;;; ccplex_display_vic_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; driving SOR1 (5458_0000h), DPAUX1 (545C_0000h), MIPI_CAL (700E_3000h),
;;;; and VIC/NVJPG/NVDEC/NVENC Falcon media engines (5434/5438/5448/544C_0000h)
;;;; with LIC bank 2 bit 8 / GIC-400 Group 1 SPI 72 (INTID 104) delivery into
;;;; VBAR_EL1+0x280.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+      #xFFFFFFFF)
(defconstant +car+      #x60006000)
(defconstant +flow+     #x60007000)
(defconstant +sb+       #x6000C000)
(defconstant +pmc+      #x7000E400)
(defconstant +gicd+     #x50041000)
(defconstant +gicc+     #x50042000)
(defconstant +tzram+    #x7C010000)
(defconstant +sor1+     #x54580000)
(defconstant +dpaux1+   #x545C0000)
(defconstant +mipi-cal+ #x700E3000)
(defconstant +vic+      #x54340000)
(defconstant +nvjpg+    #x54380000)
(defconstant +nvdec+    #x54480000)
(defconstant +nvenc+    #x544C0000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results/IRQ telemetry)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

;; T210 VIC GIC-400 SPI INTID: 32 + 72 = 104 (LIC bank 2 bit 8, UNVERIFIED live boot)
(defconstant +irq-vic+   104)
(defconstant +init-mark+ #xCAFE0059)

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

(defconstant +insn-nop+     #xD503201F)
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
  (emit-imm32 9 #x00000100)
  (emit (a64-strw 9 10 #x10C))           ; GICD_ISENABLER3: enable INTID 104 (VIC, bit 8)
  (emit-imm32 9 #x01010101)
  (emit (a64-strw 9 10 #x868))           ; GICD_ITARGETSR26 (INTIDs 104..107 -> CPU0)
  ;; Configure GIC-400 CPU interface
  (emit-imm32 10 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 10 #x004))           ; GICC_PMR = 0xFF
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Drop Secure EL3 -> Non-Secure EL1h in DRAM
  (emit-imm32 9 #x80000000)
  (emit (a64-msr-hcr-el2 9))             ; HCR_EL2.RW = 1
  (emit-imm32 9 #x401)
  (emit (a64-msr-scr-el3 9))             ; SCR_EL3.RW | NS
  (emit-imm32 9 #x3C5)
  (emit (a64-msr-spsr-el3 9))            ; SPSR_EL3 = EL1h, DAIF masked
  (emit-imm32 9 +el1-code+)
  (emit (a64-msr-elr-el3 9))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-vbar-irq-handler ()
  (emit-at (+ +vbar-base+ #x280) t)
  (emit-imm32 20 +gicc+)
  (emit-imm32 21 +shared+)
  (emit (a64-ldrw 22 20 #x00C))          ; x22 = GICC_IAR
  (emit (a64-and-imm3ff 23 22))          ; x23 = intid
  (emit (a64-strw 23 21 #x000))          ; shared[0x00] = last intid
  ;; total_irq++
  (emit (a64-ldrw 24 21 #x004))
  (emit (a64-add-imm 24 24 1))
  (emit (a64-strw 24 21 #x004))          ; shared[0x04] = total_irq
  ;; Check if INTID == 104 (VIC)
  (emit (a64-cmp-imm 23 +irq-vic+))
  (let ((b-not-vic *emit-pc*))
    (emit 0)
    (emit-imm32 25 +vic+)
    (emit (a64-ldrw 26 25 #x1008))       ; x26 = VIC.IRQSTAT
    (emit (a64-strw 26 21 #x008))        ; shared[0x08] = VIC IRQSTAT at IRQ
    (emit (a64-strw 26 25 #x1004))       ; VIC.IRQSCLR = stat
    (emit (a64-ldrw 24 21 #x00C))
    (emit (a64-add-imm 24 24 1))
    (emit (a64-strw 24 21 #x00C))        ; shared[0x0C] = vic_irq_count
    (patch-dram b-not-vic (a64-bcond 1 (ash (- *emit-pc* b-not-vic) -2))))
  (emit (a64-strw 22 20 #x010))          ; GICC_EOIR = iar
  (emit +insn-eret+))

(defun emit-el1-main ()
  (emit-at +el1-code+ t)
  ;; Set VBAR_EL1 and SP_EL1
  (emit-imm32 9 +vbar-base+)
  (emit (a64-msr-vbar-el1 9))
  (emit-imm32 9 +sp-base+)
  (emit (a64-mov-sp 9))
  (emit +insn-isb+)
  (emit-imm32 19 +shared+)
  (emit-w32 19 #x010 +init-mark+)        ; shared[0x10] = init marker
  ;; 1) SOR1 (0x5458_0000): SETTING_NEW self-clear + DP_SPARE0/HDCP BKSV R/W
  (emit-imm32 2 +sor1+)
  (emit-w32 2 #x550 #x80000001)
  (emit (a64-ldrw 3 2 #x550))
  (emit (a64-strw 3 19 #x014))
  (emit-w32 2 #x554 #x8010000F)
  (emit (a64-ldrw 3 2 #x554))
  (emit (a64-strw 3 19 #x018))
  (emit-w32 2 #x590 #x11223344)
  (emit (a64-ldrw 3 2 #x590))
  (emit (a64-strw 3 19 #x01C))
  (emit-w32 2 #x7A0 #x55667788)
  (emit (a64-ldrw 3 2 #x7A0))
  (emit (a64-strw 3 19 #x020))
  ;; 2) DPAUX1 (0x545C_0000): DP_AUXCTL self-clear bit 8, DP_AUXSTAT RO=0, INTR_AUX W1C
  (emit-imm32 2 +dpaux1+)
  (emit-w32 2 #x038 #x0000110F)
  (emit (a64-ldrw 3 2 #x038))
  (emit (a64-strw 3 19 #x024))
  (emit-w32 2 #x03C #xFFFFFFFF)
  (emit (a64-ldrw 3 2 #x03C))
  (emit (a64-strw 3 19 #x028))
  (emit-w32 2 #x058 #x00000005)          ; host pre-seeded 0x0F -> expect 0x0A
  (emit (a64-ldrw 3 2 #x058))
  (emit (a64-strw 3 19 #x02C))
  ;; 3) MIPI_CAL (0x700E_3000): STARTCAL self-clear + CAL_DONE RO bit 0
  (emit-imm32 2 +mipi-cal+)
  (emit-w32 2 #x000 #x00000001)
  (emit (a64-ldrw 3 2 #x000))
  (emit (a64-strw 3 19 #x030))
  (emit-w32 2 #x008 #x00000000)          ; RO status ignores write
  (emit (a64-ldrw 3 2 #x008))
  (emit (a64-strw 3 19 #x034))
  ;; 4) VIC Falcon media engine (0x5434_0000): mailboxes, BOOTVEC, DMACTL, STARTCPU -> HALTED
  (emit-imm32 2 +vic+)
  (emit-w32 2 #x1040 #xA0000001)
  (emit-w32 2 #x1044 #xB0000001)
  (emit-w32 2 #x1104 #x12340001)
  (emit-w32 2 #x110C #x00000001)
  (emit-w32 2 #x1100 #x00000002)         ; STARTCPU -> HALTED (0x10)
  (emit (a64-ldrw 3 2 #x1040))
  (emit (a64-strw 3 19 #x038))
  (emit (a64-ldrw 3 2 #x1044))
  (emit (a64-strw 3 19 #x03C))
  (emit (a64-ldrw 3 2 #x1104))
  (emit (a64-strw 3 19 #x040))
  (emit (a64-ldrw 3 2 #x1100))
  (emit (a64-strw 3 19 #x044))
  (emit (a64-ldrw 3 2 #x104C))           ; IDLESTATE = 0
  (emit (a64-strw 3 19 #x048))
  (emit (a64-ldrw 3 2 #x1108))           ; HWCFG = 0x00000404
  (emit (a64-strw 3 19 #x04C))
  ;; 5) VIC Falcon SPI 72 (INTID 104) IRQ delivery (already asserted -> NOP after DAIFClr)
  (emit-w32 2 #x1010 #x00000010)         ; IRQMSET bit 4
  (emit-w32 2 #x1000 #x00000010)         ; IRQSSET bit 4
  (emit +insn-daifclr+)
  (emit +insn-nop+)                      ; IRQ fires immediately on DAIFClr
  (emit (a64-ldrw 3 2 #x1008))           ; IRQSTAT after handler IRQSCLR == 0
  (emit (a64-strw 3 19 #x050))
  ;; 6) Masked VIC IRQ must NOT fire
  (emit-w32 2 #x1014 #x00000010)         ; IRQMCLR bit 4
  (emit-w32 2 #x1000 #x00000020)         ; IRQSSET bit 5 (unenabled)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit (a64-ldrw 3 2 #x1008))           ; expect 0x20 still pending
  (emit (a64-strw 3 19 #x054))
  ;; 7) Window isolation across NVJPG/NVDEC/NVENC mailboxes
  (emit-imm32 4 +nvjpg+)
  (emit-w32 4 #x1040 #xA0000002)
  (emit-imm32 5 +nvdec+)
  (emit-w32 5 #x1040 #xA0000003)
  (emit-imm32 6 +nvenc+)
  (emit-w32 6 #x1040 #xA0000004)
  (emit (a64-ldrw 3 2 #x1040))
  (emit (a64-strw 3 19 #x058))
  (emit (a64-ldrw 3 4 #x1040))
  (emit (a64-strw 3 19 #x05C))
  (emit (a64-ldrw 3 5 #x1040))
  (emit (a64-strw 3 19 #x060))
  (emit (a64-ldrw 3 6 #x1040))
  (emit (a64-strw 3 19 #x064))
  (emit-w32 19 #x068 #xBEEF0059)         ; completion marker
  (emit +insn-wfi+))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  ;; Clear shared region
  (dotimes (i 32) (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  ;; Pre-seed DPAUX1 INTR_AUX (#x058) for W1C verification
  (setf (dev-reg sys.nx.soc::*dpaux1* #x058) #x0000000F)
  (emit-core0-el3)
  (emit-vbar-irq-handler)
  (emit-el1-main)
  ;; Power on Core 0 and release from reset at TZRAM (Secure EL3)
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((c0 (aref *ccplex* 0)))
    (dotimes (i 2000)
      (declare (ignore i))
      (sys.nx.soc::soc-irqs)
      (when (and (= (dev-dma-read32 (+ +shared+ #x068)) #xBEEF0059)
                 (/= (a64-wait c0) 0))
        (return))
      (ccplex-step))
    (check "EL1 init marker" (dev-dma-read32 (+ +shared+ #x010)) +init-mark+)
    (check "SOR1 SOR_PWR SETTING_NEW self-cleared" (dev-dma-read32 (+ +shared+ #x014)) #x00000001)
    (check "SOR1 SOR_LANE_SEQ_CTL SETTING_NEW self-cleared" (dev-dma-read32 (+ +shared+ #x018)) #x0010000F)
    (check "SOR1 DP_SPARE0 RW" (dev-dma-read32 (+ +shared+ #x01C)) #x11223344)
    (check "SOR1 HDCP BKSV RW" (dev-dma-read32 (+ +shared+ #x020)) #x55667788)
    (check "DPAUX1 DP_AUXCTL TRANSACTREQ self-cleared" (dev-dma-read32 (+ +shared+ #x024)) #x0000100F)
    (check "DPAUX1 DP_AUXSTAT RO idle 0" (dev-dma-read32 (+ +shared+ #x028)) 0)
    (check "DPAUX1 INTR_AUX W1C" (dev-dma-read32 (+ +shared+ #x02C)) #x0000000A)
    (check "MIPI_CAL STARTCAL self-cleared" (dev-dma-read32 (+ +shared+ #x030)) 0)
    (check "MIPI_CAL CAL_DONE RO bit set" (dev-dma-read32 (+ +shared+ #x034)) 1)
    (check "VIC MAILBOX0/1 RW"
           (list (dev-dma-read32 (+ +shared+ #x038))
                 (dev-dma-read32 (+ +shared+ #x03C)))
           '(#xA0000001 #xB0000001))
    (check "VIC BOOTVEC RW" (dev-dma-read32 (+ +shared+ #x040)) #x12340001)
    (check "VIC CPUCTL start->halted" (dev-dma-read32 (+ +shared+ #x044)) #x10)
    (check "VIC IDLESTATE and HWCFG"
           (list (dev-dma-read32 (+ +shared+ #x048))
                 (dev-dma-read32 (+ +shared+ #x04C)))
           '(0 #x00000404))
    (check "VIC SPI 72 last INTID" (dev-dma-read32 (+ +shared+ #x000)) +irq-vic+)
    (check "VIC IRQSTAT at IRQ" (dev-dma-read32 (+ +shared+ #x008)) #x10)
    (check "VIC SPI 72 IRQ count" (dev-dma-read32 (+ +shared+ #x00C)) 1)
    (check "VIC IRQSTAT cleared by handler" (dev-dma-read32 (+ +shared+ #x050)) 0)
    (check "masked VIC IRQ stayed pending" (dev-dma-read32 (+ +shared+ #x054)) #x20)
    (check "total IRQ count" (dev-dma-read32 (+ +shared+ #x004)) 1)
    (check "media mailbox isolation"
           (list (dev-dma-read32 (+ +shared+ #x058))
                 (dev-dma-read32 (+ +shared+ #x05C))
                 (dev-dma-read32 (+ +shared+ #x060))
                 (dev-dma-read32 (+ +shared+ #x064)))
           '(#xA0000001 #xA0000002 #xA0000003 #xA0000004))
    (check "completion marker" (dev-dma-read32 (+ +shared+ #x068)) #xBEEF0059))
  (format t "nx_ccplex_display_vic_irq: all passed~%"))

(run-test)
