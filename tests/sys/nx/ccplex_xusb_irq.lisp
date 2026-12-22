;;;; ccplex_xusb_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; driving XUSB (PADCTL 7009_F000h, host IPFS 7009_9000h, PCI config/CSB/ARU mailbox 7009_8000h,
;;;; host xHCI 7009_0000h, device controller 700D_0000h) with LIC bank 1 bits 7/8 and
;;;; GIC-400 Group 1 SPI 39 (INTID 71, xHCI host) and SPI 40 (INTID 72, ARU mailbox)
;;;; delivery into VBAR_EL1+0x280.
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
(defconstant +gicd+        #x50041000)
(defconstant +gicc+        #x50042000)
(defconstant +tzram+       #x7C010000)
(defconstant +xusb-xhci+   #x70090000)
(defconstant +xusb-hcfg+   #x70098000)
(defconstant +xusb-hipfs+  #x70099000)
(defconstant +xusb-padctl+ #x7009F000)
(defconstant +xusb-dctl+   #x700D0000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results/IRQ telemetry)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

;; T210 XUSB GIC-400 SPI INTIDs (tegra210.dtsi; UNVERIFIED live boot)
(defconstant +irq-xusb-host+ 71) ; SPI 39, LIC bank 1 bit 7
(defconstant +irq-xusb-mbox+ 72) ; SPI 40, LIC bank 1 bit 8
(defconstant +init-mark+     #xCAFE0060)
(defconstant +done-mark+     #xBEEF0060)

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
  ;; Configure GIC-400 Distributor: enable Group 0 & Group 1, assign INTIDs 64..95 to Group 1
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x088))           ; GICD_IGROUPR2 (INTIDs 64..95 -> Group 1)
  (emit-imm32 9 #x00000180)
  (emit (a64-strw 9 10 #x108))           ; GICD_ISENABLER2: enable INTID 71 (bit 7) and 72 (bit 8)
  (emit-imm32 9 #x01010101)
  (emit (a64-strw 9 10 #x844))           ; GICD_ITARGETSR17 (INTIDs 68..71 -> CPU0)
  (emit (a64-strw 9 10 #x848))           ; GICD_ITARGETSR18 (INTIDs 72..75 -> CPU0)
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
  ;; Current EL SPx IRQ vector at VBAR_EL1 + 0x280
  (emit-at (+ +vbar-base+ #x280) t)
  ;; x11 = GICC, x12 = shared
  (emit-imm32 11 +gicc+)
  (emit (a64-ldrw 13 11 #x00C))          ; w13 = GICC_IAR
  (emit (a64-and-imm3ff 14 13))          ; w14 = INTID
  (emit-imm32 12 +shared+)
  (emit (a64-strw 14 12 #x000))          ; shared[0x00] = last INTID
  (emit (a64-ldrw 15 12 #x004))
  (emit (a64-add-imm 15 15 1))
  (emit (a64-strw 15 12 #x004))          ; shared[0x04] = total IRQ count

  ;; Check INTID 72 (XUSB ARU mailbox)
  (emit (a64-cmp-imm 14 +irq-xusb-mbox+))
  (let ((br-skip-mbox *emit-pc*))
    (emit 0)                             ; placeholder b.ne skip_mbox
    (emit-imm32 16 +xusb-hcfg+)
    (emit (a64-ldrw 15 16 #x0E4))        ; ARU_MAILBOX_CMD
    (emit (a64-strw 15 12 #x008))        ; shared[0x08] = CMD at IRQ
    (emit (a64-ldrw 15 16 #x0EC))        ; ARU_MAILBOX_DATA_OUT
    (emit (a64-strw 15 12 #x00C))        ; shared[0x0C] = DATA_OUT at IRQ
    (emit (a64-ldrw 15 12 #x010))
    (emit (a64-add-imm 15 15 1))
    (emit (a64-strw 15 12 #x010))        ; shared[0x10] = mbox IRQ count
    (emit-imm32 15 #x20000000)           ; RW1C clear bit 29 (deasserts SPI 40)
    (emit (a64-strw 15 16 #x0E4))
    (patch-dram br-skip-mbox (a64-bcond 1 (ash (- *emit-pc* br-skip-mbox) -2))))

  ;; Check INTID 71 (XUSB host xHCI)
  (emit (a64-cmp-imm 14 +irq-xusb-host+))
  (let ((br-skip-host *emit-pc*))
    (emit 0)                             ; placeholder b.ne skip_host
    (emit-imm32 16 +xusb-xhci+)
    (emit (a64-ldrw 15 16 #x820))        ; IMAN0
    (emit (a64-strw 15 12 #x014))        ; shared[0x14] = IMAN0 at IRQ
    (emit (a64-ldrw 15 16 #x024))        ; USBSTS
    (emit (a64-strw 15 12 #x018))        ; shared[0x18] = USBSTS at IRQ
    (emit (a64-ldrw 15 12 #x01C))
    (emit (a64-add-imm 15 15 1))
    (emit (a64-strw 15 12 #x01C))        ; shared[0x1C] = host IRQ count
    (emit-imm32 15 #x00000003)           ; RW1C IP (bit 0), keep IE (bit 1)
    (emit (a64-strw 15 16 #x820))
    (emit-imm32 15 #x00000008)           ; RW1C USBSTS.EINT (bit 3)
    (emit (a64-strw 15 16 #x024))
    (patch-dram br-skip-host (a64-bcond 1 (ash (- *emit-pc* br-skip-host) -2))))

  ;; EOIR and return
  (emit (a64-strw 13 11 #x010))          ; GICC_EOIR
  (emit +insn-eret+))

(defun emit-el1-main ()
  (emit-at +el1-code+ t)
  ;; Set VBAR_EL1 and SP_EL1
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit +insn-isb+)

  ;; x19 = shared base
  (emit-imm32 19 +shared+)
  (emit-w32 19 #x020 +init-mark+)

  ;; 1. PADCTL UPHY PLL P0 lock + host IPFS idle + Falcon HLE bringup via CSB
  (emit-imm32 2 +xusb-padctl+)
  (emit-w32 2 #x360 #x0190001F)          ; ENABLE=1 -> LOCKDET_STATUS (15)
  (emit (a64-ldrw 3 2 #x360))
  (emit (a64-strw 3 19 #x024))           ; shared[0x24] = UPHY PLL P0 CTL_1
  (emit-imm32 2 +xusb-hipfs+)
  (emit (a64-ldrw 3 2 #x180))
  (emit (a64-strw 3 19 #x028))           ; shared[0x28] = IPFS CONFIGURATION (idle bits)
  (emit-imm32 4 +xusb-hcfg+)
  (emit-w32 4 #x41C 0)                   ; ARU_C11_CSBRANGE = page 0
  (emit-w32 4 #x900 2)                   ; CSB FALCON_CPUCTL.STARTCPU (1) -> HLE firmware up
  (emit-imm32 5 +xusb-xhci+)
  (emit (a64-ldrw 3 5 #x000))            ; CAPLENGTH | HCIVERSION
  (emit (a64-strw 3 19 #x02C))           ; shared[0x2C] = 0x01000020
  (emit (a64-ldrw 3 5 #x024))            ; USBSTS (CNR cleared, HCH=1)
  (emit (a64-strw 3 19 #x030))           ; shared[0x30] = 0x00000001

  ;; 2. ARU mailbox command -> HLE ACK sets CMD bit 29 -> SPI 40 (INTID 72)
  ;; IMAN0 starts pre-seeded with IP=1, IE=0 so SPI 39 must NOT fire yet.
  (emit-w32 4 #x0E8 #x01123456)          ; DATA_IN: cmd 1, data 0x123456
  (emit-w32 4 #x0E4 #x40000000)          ; CMD bit 30 -> ACK sets bit 29 + OWNER=1
  (emit +insn-daifclr+)                  ; unmask IRQ; level SPI 40 already pending -> NOP, not WFI
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit (a64-ldrw 3 4 #x0E4))            ; ARU_MAILBOX_CMD after handler RW1C
  (emit (a64-strw 3 19 #x034))           ; shared[0x34] = 0
  (emit (a64-ldrw 3 4 #x0F0))            ; ARU_MAILBOX_OWNER
  (emit (a64-strw 3 19 #x038))           ; shared[0x38] = 1

  ;; 3. Start xHCI (USBCMD.RS=1 clears HCH) and enable IMAN0.IE=1 -> SPI 39 (INTID 71)
  (emit-w32 5 #x020 1)                   ; USBCMD.RS = 1
  (emit (a64-ldrw 3 5 #x024))            ; USBSTS (HCH=0, CNR=0)
  (emit (a64-strw 3 19 #x03C))           ; shared[0x3C] = 0
  (emit-w32 5 #x820 2)                   ; IMAN0.IE = 1 (RW1C bit 0 is 0 -> IP=1 stays set -> SPI 39)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit (a64-ldrw 3 5 #x820))            ; IMAN0 after handler RW1C (IE=1, IP=0 -> 2)
  (emit (a64-strw 3 19 #x040))           ; shared[0x40] = 2

  ;; 4. Device controller EP_HALT change -> EP_STCHG latch + RW1C clear
  (emit-imm32 6 +xusb-dctl+)
  (emit-w32 6 #x050 #x00000005)          ; EP_HALT = 0x5 -> EP_STCHG = 0x5
  (emit (a64-ldrw 3 6 #x05C))
  (emit (a64-strw 3 19 #x044))           ; shared[0x44] = 5
  (emit-w32 6 #x05C #x00000001)          ; RW1C bit 0
  (emit (a64-ldrw 3 6 #x05C))
  (emit (a64-strw 3 19 #x048))           ; shared[0x48] = 4

  (emit-w32 19 #x04C +done-mark+)
  (emit +insn-wfi+))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 32) (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  ;; Pre-seed xHCI IMAN0.IP=1, IE=0 (masked) so SPI 39 stays quiet until EL1 sets IE=1
  (setf (dev-reg (dev.soc.tegra::txusb-xhci sys.nx.soc::*xusb*) #x820) 1)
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
      (when (and (= (dev-dma-read32 (+ +shared+ #x04C)) +done-mark+)
                 (/= (a64-wait c0) 0))
        (return))
      (ccplex-step))
    (check "EL1 init marker" (dev-dma-read32 (+ +shared+ #x020)) +init-mark+)
    (check "PADCTL UPHY PLL P0 lock" (logand (dev-dma-read32 (+ +shared+ #x024)) #x8000) #x8000)
    (check "host IPFS idle bits" (logand (dev-dma-read32 (+ +shared+ #x028)) #x60E00) #x60E00)
    (check "xHCI CAPLENGTH/HCIVERSION" (dev-dma-read32 (+ +shared+ #x02C)) #x01000020)
    (check "xHCI USBSTS ready halted" (dev-dma-read32 (+ +shared+ #x030)) #x00000001)
    (check "XUSB mbox CMD at IRQ" (dev-dma-read32 (+ +shared+ #x008)) #x20000000)
    (check "XUSB mbox DATA_OUT ACK" (dev-dma-read32 (+ +shared+ #x00C)) #x80123456)
    (check "XUSB mbox SPI 40 IRQ count" (dev-dma-read32 (+ +shared+ #x010)) 1)
    (check "XUSB mbox CMD cleared by handler" (dev-dma-read32 (+ +shared+ #x034)) 0)
    (check "XUSB mbox OWNER" (dev-dma-read32 (+ +shared+ #x038)) 1)
    (check "xHCI USBSTS running" (dev-dma-read32 (+ +shared+ #x03C)) 0)
    (check "XUSB host IMAN0 at IRQ" (dev-dma-read32 (+ +shared+ #x014)) 3)
    (check "XUSB host USBSTS at IRQ" (dev-dma-read32 (+ +shared+ #x018)) 0)
    (check "XUSB host SPI 39 IRQ count" (dev-dma-read32 (+ +shared+ #x01C)) 1)
    (check "XUSB host IMAN0 cleared by handler" (dev-dma-read32 (+ +shared+ #x040)) 2)
    (check "last INTID was XUSB host SPI 39" (dev-dma-read32 (+ +shared+ #x000)) +irq-xusb-host+)
    (check "total IRQ count" (dev-dma-read32 (+ +shared+ #x004)) 2)
    (check "XUSB device EP_STCHG latch" (dev-dma-read32 (+ +shared+ #x044)) 5)
    (check "XUSB device EP_STCHG W1C" (dev-dma-read32 (+ +shared+ #x048)) 4)
    (check "completion marker" (dev-dma-read32 (+ +shared+ #x04C)) +done-mark+))
  (format t "nx_ccplex_xusb_irq: all passed~%"))

(run-test)
