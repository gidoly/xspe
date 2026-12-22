;;;; ccplex_usb1_pd_alert_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; driving USB-PD BM92T36 (I2C1 slave 0x18) -> active-low GPIO PK4 (bank 2,
;;;; LIC bank 1 bit 2 / GIC-400 Group 1 SPI 34, INTID 66) alert delivery and
;;;; SYS_RESET (0x0D0D), plus USB1/USBD (7D00_0000h) USB_SUSP_CTRL, USBCMD.RST,
;;;; ENDPTPRIME/ENDPTFLUSH/ENDPTSTAT, PORTSC1 W1C, and synchronous LIC bank 0
;;;; bit 20 / GIC-400 Group 1 SPI 20 (INTID 52) delivery into VBAR_EL1+0x280.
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
(defconstant +gpio+      #x6000D000)
(defconstant +i2c1+      #x7000C000)
(defconstant +pmc+       #x7000E400)
(defconstant +usb1+      #x7D000000)
(defconstant +gicd+      #x50041000)
(defconstant +gicc+      #x50042000)
(defconstant +lic+       #x60004000)
(defconstant +tzram+     #x7C010000)

;; GPIO Port K (port 10 = bank 2, slot 2), pin 4 (mask 0x10)
(defconstant +gpio-cnf-k+     #x6000D208)
(defconstant +gpio-oe-k+      #x6000D218)
(defconstant +gpio-in-k+      #x6000D238)
(defconstant +gpio-int-sta-k+ #x6000D248)
(defconstant +gpio-int-enb-k+ #x6000D258)
(defconstant +gpio-int-lvl-k+ #x6000D268)
(defconstant +gpio-int-clr-k+ #x6000D278)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results/IRQ telemetry)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

;; GIC-400 SPI INTIDs (UNVERIFIED live boot)
(defconstant +irq-usb1+  52)  ; 32 + T210 SPI 20 (LIC bank 0 bit 20)
(defconstant +irq-gpio2+ 66)  ; 32 + T210 SPI 34 (LIC bank 1 bit 2)
(defconstant +init-mark+ #xCAFE0058)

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

(defun emit-i2c-write1 (addr b0 rep-start)
  (let ((hdr (logior (ash addr 1) (if (/= rep-start 0) #x10000 0))))
    (emit-w32 0 #x50 4)
    (emit-w32 0 #x50 0)
    (emit-w32 0 #x50 hdr)
    (emit-w32 0 #x50 (logand b0 #xFF))))

(defun emit-i2c-write3 (addr reg lo hi)
  (emit-w32 0 #x50 4)
  (emit-w32 0 #x50 2)
  (emit-w32 0 #x50 (ash addr 1))
  (emit-w32 0 #x50 (logior (logand reg #xFF)
                           (ash (logand lo #xFF) 8)
                           (ash (logand hi #xFF) 16))))

(defun emit-i2c-read (rd addr reg nbytes)
  (emit-i2c-write1 addr reg 1)
  (emit-w32 0 #x50 4)
  (emit-w32 0 #x50 (- nbytes 1))
  (emit-w32 0 #x50 (logior (ash addr 1) #x80000))
  (emit (a64-ldrw rd 0 #x54)))

(defun emit-core0-el3 ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Distributor: enable Group 0 & Group 1, assign INTIDs 32..95 to Group 1
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x084))           ; GICD_IGROUPR1 (INTIDs 32..63 -> Group 1)
  (emit (a64-strw 9 10 #x088))           ; GICD_IGROUPR2 (INTIDs 64..95 -> Group 1)
  (emit-imm32 9 #x00100000)
  (emit (a64-strw 9 10 #x104))           ; GICD_ISENABLER1: enable INTID 52 (USB1)
  (emit-imm32 9 #x00000004)
  (emit (a64-strw 9 10 #x108))           ; GICD_ISENABLER2: enable INTID 66 (GPIO2)
  (emit-imm32 9 #x01010101)
  (emit (a64-strw 9 10 #x834))           ; GICD_ITARGETSR13 (INTIDs 52..55 -> CPU0)
  (emit (a64-strw 9 10 #x840))           ; GICD_ITARGETSR16 (INTIDs 64..67 -> CPU0)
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
  ;; Check if INTID == 66 (GPIO bank 2 / PK4)
  (emit (a64-cmp-imm 23 +irq-gpio2+))
  (let ((b-not-gpio *emit-pc*))
    (emit 0)
    (emit-imm32 25 +gpio+)
    (emit (a64-ldrw 26 25 #x238))        ; x26 = GPIO_IN_K
    (emit (a64-strw 26 21 #x008))        ; shared[0x08] = GPIO_IN_K at IRQ
    (emit (a64-ldrw 26 25 #x248))        ; x26 = GPIO_INT_STA_K
    (emit (a64-strw 26 21 #x00C))        ; shared[0x0C] = GPIO_INT_STA_K at IRQ
    (emit-imm32 26 0)
    (emit (a64-strw 26 25 #x258))        ; GPIO_INT_ENB_K = 0 (mask level alert until cleared)
    (emit-imm32 26 #x10)
    (emit (a64-strw 26 25 #x278))        ; GPIO_INT_CLR_K = 0x10
    (emit (a64-ldrw 24 21 #x010))
    (emit (a64-add-imm 24 24 1))
    (emit (a64-strw 24 21 #x010))        ; shared[0x10] = gpio_irq_count
    (let ((b-done1 *emit-pc*))
      (emit 0)
      (patch-dram b-not-gpio (a64-bcond 1 (ash (- *emit-pc* b-not-gpio) -2)))
      ;; Check if INTID == 52 (USB1)
      (emit (a64-cmp-imm 23 +irq-usb1+))
      (let ((b-not-usb *emit-pc*))
        (emit 0)
        (emit-imm32 25 +usb1+)
        (emit (a64-ldrw 26 25 #x144))    ; x26 = USB1.USBSTS
        (emit (a64-strw 26 21 #x014))    ; shared[0x14] = USBSTS at IRQ
        (emit (a64-strw 26 25 #x144))    ; W1C USB1.USBSTS
        (emit (a64-ldrw 24 21 #x018))
        (emit (a64-add-imm 24 24 1))
        (emit (a64-strw 24 21 #x018))    ; shared[0x18] = usb1_irq_count
        (patch-dram b-not-usb (a64-bcond 1 (ash (- *emit-pc* b-not-usb) -2)))
        (patch-dram b-done1 (a64-b (ash (- *emit-pc* b-done1) -2))))))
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
  (emit-w32 19 #x01C +init-mark+)        ; shared[0x1C] = init marker
  ;; 1) Configure GPIO PK4 as input, active-low level IRQ, unmask CPU IRQ -> expect INTID 66
  (emit-imm32 2 +gpio+)
  (emit-w32 2 #x208 #x10)                ; GPIO_CNF_K = PK4 GPIO
  (emit-w32 2 #x218 #x00)                ; GPIO_OE_K = input
  (emit-w32 2 #x268 #x00)                ; GPIO_INT_LVL_K = active-low level
  (emit-w32 2 #x258 #x10)                ; GPIO_INT_ENB_K = enable PK4
  (emit +insn-daifclr+)
  (emit #xD503201F)                      ; NOP: PK4 alert is already asserted -> IRQ fires immediately on DAIFClr
  ;; 2) Read BM92T36 (I2C1 slave 0x18) IDs and ALERT_STATUS (0x02, clears alert -> PK4 high)
  (emit-imm32 0 +i2c1+)
  (emit-w32 0 #x00 #xC00)                ; packet mode + NEW_MASTER_FSM
  (emit-i2c-read 3 #x18 #x4B 2)          ; FW_TYPE = 0x0603
  (emit (a64-strw 3 19 #x020))
  (emit-i2c-read 3 #x18 #x4D 2)          ; MAN_ID  = 0x04B5
  (emit (a64-strw 3 19 #x024))
  (emit-i2c-read 3 #x18 #x4E 2)          ; DEV_ID  = 0x03B0
  (emit (a64-strw 3 19 #x028))
  (emit-i2c-read 3 #x18 #x02 2)          ; ALERT_STATUS = 0x0008 (clears to 0 -> PK4 high)
  (emit (a64-strw 3 19 #x02C))
  (emit (a64-ldrw 3 2 #x238))            ; GPIO_IN_K after clear (bit 4 == 1)
  (emit (a64-strw 3 19 #x030))
  ;; 3) Issue BM92T36 SYS_RESET (0x0D0D to reg 0x05) -> reasserts ALERT_STATUS (0x000C) and PK4 low
  (emit-i2c-write3 #x18 #x05 #x0D #x0D)
  (emit (a64-ldrw 3 2 #x238))            ; GPIO_IN_K after SYS_RESET (bit 4 == 0)
  (emit (a64-strw 3 19 #x034))
  (emit-i2c-read 3 #x18 #x02 2)          ; ALERT_STATUS = 0x000C (CMD_DONE | PLUGPULL)
  (emit (a64-strw 3 19 #x038))
  ;; 4) Exercise USB1/USBD (0x7D00_0000) registers
  (emit-imm32 4 +usb1+)
  (emit-w32 4 #x400 #x800)               ; USB_SUSP_CTRL bit 11 = 1 -> bit 7 = 0
  (emit (a64-ldrw 3 4 #x400))
  (emit (a64-strw 3 19 #x03C))
  (emit-w32 4 #x400 #x000)               ; USB_SUSP_CTRL bit 11 = 0 -> bit 7 = 1
  (emit (a64-ldrw 3 4 #x400))
  (emit (a64-strw 3 19 #x040))
  (emit-w32 4 #x140 #x003)               ; USBCMD = RUN | RST (RST self-clears)
  (emit (a64-ldrw 3 4 #x140))
  (emit (a64-strw 3 19 #x044))
  (emit-w32 4 #x1B0 #x00010001)          ; ENDPTPRIME (self-clears)
  (emit (a64-ldrw 3 4 #x1B0))
  (emit (a64-strw 3 19 #x048))
  (emit-w32 4 #x1B4 #x00010001)          ; ENDPTFLUSH (self-clears)
  (emit (a64-ldrw 3 4 #x1B4))
  (emit (a64-strw 3 19 #x04C))
  (emit (a64-ldrw 3 4 #x1B8))            ; ENDPTSTAT (RO = 0)
  (emit (a64-strw 3 19 #x050))
  (emit-w32 4 #x174 #x0000002E)          ; W1C CSC|PEC|OCC on PORTSC1 while preserving RW bit 2 (PE)
  (emit (a64-ldrw 3 4 #x174))
  (emit (a64-strw 3 19 #x054))
  ;; 5) Enable USBINTR bit 0 (UEI); host seeds USBSTS bit 0 before WFI -> expect INTID 52
  (emit-w32 4 #x148 #x001)
  (emit +insn-wfi+)
  (emit (a64-ldrw 3 4 #x144))            ; USBSTS after IRQ W1C (bit 0 == 0)
  (emit (a64-strw 3 19 #x058))
  (emit-w32 19 #x05C #xBEEF0058)         ; completion marker
  (emit +insn-wfi+))

(defun step-until-wait (c max-steps)
  (dotimes (i max-steps)
    (when (/= (a64-wait c) 0)
      (return-from step-until-wait i))
    (ccplex-step))
  max-steps)

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  ;; Clear shared region
  (dotimes (i 32) (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  ;; Seed USB1 PORTSC1 W1C bits (CSC=2, PEC=8) + RW port-enabled bit (4) before guest clears W1C
  (setf (dev-reg sys.nx.soc::*usb1* #x174) #x0000000E)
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
    ;; Boot EL3 -> NS EL1h, enable PK4 alert IRQ (INTID 66), handle alert, exercise BM92T36 & USB1
    (dotimes (i 2000)
      (declare (ignore i))
      (sys.nx.soc::soc-irqs)
      (when (and (= (dev-reg sys.nx.soc::*usb1* #x148) 1)
                 (/= (a64-wait c0) 0))
        (return))
      (ccplex-step))
    (check "EL1 init marker" (dev-dma-read32 (+ +shared+ #x01C)) +init-mark+)
    (check "GPIO2 PK4 alert IRQ count" (dev-dma-read32 (+ +shared+ #x010)) 1)
    (check "GPIO_IN_K PK4 low at alert IRQ" (logand (dev-dma-read32 (+ +shared+ #x008)) #x10) 0)
    (check "GPIO_INT_STA_K PK4 bit set" (logand (dev-dma-read32 (+ +shared+ #x00C)) #x10) #x10)
    (check "BM92T36 FW_TYPE" (logand (dev-dma-read32 (+ +shared+ #x020)) #xFFFF) #x0603)
    (check "BM92T36 MAN_ID" (logand (dev-dma-read32 (+ +shared+ #x024)) #xFFFF) #x04B5)
    (check "BM92T36 DEV_ID" (logand (dev-dma-read32 (+ +shared+ #x028)) #xFFFF) #x03B0)
    (check "BM92T36 initial ALERT_STATUS" (logand (dev-dma-read32 (+ +shared+ #x02C)) #xFFFF) #x0008)
    (check "PK4 high after ALERT_STATUS clear" (logand (dev-dma-read32 (+ +shared+ #x030)) #x10) #x10)
    (check "PK4 low after SYS_RESET" (logand (dev-dma-read32 (+ +shared+ #x034)) #x10) 0)
    (check "BM92T36 ALERT_STATUS after SYS_RESET" (logand (dev-dma-read32 (+ +shared+ #x038)) #xFFFF) #x000C)
    (check "USB1 USB_SUSP_CTRL bit7=0 when bit11=1" (logand (dev-dma-read32 (+ +shared+ #x03C)) #x80) 0)
    (check "USB1 USB_SUSP_CTRL bit7=1 when bit11=0" (logand (dev-dma-read32 (+ +shared+ #x040)) #x80) #x80)
    (check "USB1 USBCMD RST self-cleared" (dev-dma-read32 (+ +shared+ #x044)) 1)
    (check "USB1 ENDPTPRIME/FLUSH/STAT"
           (list (dev-dma-read32 (+ +shared+ #x048))
                 (dev-dma-read32 (+ +shared+ #x04C))
                 (dev-dma-read32 (+ +shared+ #x050)))
           '(0 0 0))
    (check "USB1 PORTSC1 W1C preserved RW bit" (dev-dma-read32 (+ +shared+ #x054)) 4)
    ;; Assert USBSTS bit 0 (UEI) and sync IRQ -> expect GIC INTID 52 delivery
    (dev-set-bits sys.nx.soc::*usb1* #x144 1)
    (sys.nx.soc::soc-irqs)
    (ccplex-step)
    (step-until-wait c0 500)
    (check "USB1 SPI 20 IRQ count" (dev-dma-read32 (+ +shared+ #x018)) 1)
    (check "USB1 last INTID" (dev-dma-read32 (+ +shared+ #x000)) +irq-usb1+)
    (check "USB1 USBSTS W1C cleared" (logand (dev-dma-read32 (+ +shared+ #x058)) 1) 0)
    (check "total IRQ count" (dev-dma-read32 (+ +shared+ #x004)) 2)
    (check "completion marker" (dev-dma-read32 (+ +shared+ #x05C)) #xBEEF0058))
  (format t "nx_ccplex_usb1_pd_alert_irq: all passed~%"))

(run-test)
