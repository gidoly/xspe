;;;; ccplex_lic_gpio2_uarte.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying three uncovered Tegra X1 hardware blocks:
;;;;   1. GPIO bank 2 (6000_D200h, port I / PI0) rising-edge masked IRQ delivery via
;;;;      LIC bank 1 bit 2 and GIC-400 Group 1 SPI 34 (INTID 66) into VBAR_EL1+0x280,
;;;;      with masked W1C INT_STA clearing before GICC_EOIR (completing 8/8 GPIO banks).
;;;;   2. T210 LIC/ICTLR (6000_4000h-6000_45FFh) CPU/COP routing and IRQ/FIQ
;;;;      classification across banks 0 and 5: FIR_SET/CLR, CPU_IER_SET/CLR,
;;;;      CPU_IEP_CLASS, COP_IER_SET/CLR, COP_IEP_CLASS, VIRQ_CPU/VFIQ_CPU,
;;;;      VIRQ_COP/VFIQ_COP, and lic-cop-irq-pending-p / lic-cop-fiq-pending-p.
;;;;   3. UART-E (7000_6400h) internal loopback, DLAB/DLL/DLM divisor access,
;;;;      FIFO enable/clear, LSR/IIR/VENDOR_STATUS counter semantics (no IRQ wired).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+   #xFFFFFFFF)
(defconstant +lic+   #x60004000)
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +gpio+  #x6000D000)
(defconstant +uarte+ #x70006400)
(defconstant +pmc+   #x7000E400)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)
(defconstant +tzram+ #x7C010000)

;; GPIO bank 2 (PI0..PI3 at +0x200) masked register offsets
(defconstant +gpio2-off+  #x200)
(defconstant +gpio-lvl+   #x60)
(defconstant +gpio-m-cnf+ #x80)
(defconstant +gpio-m-oe+  #x90)
(defconstant +gpio-m-out+ #xA0)
(defconstant +gpio-m-clr+ #xC0)
(defconstant +gpio-m-enb+ #xD0)
(defconstant +gpio-m-lvl+ #xE0)

;; GPIO bank 2: SPI 34 -> GIC INTID 66 (ISENABLER2 bit 2, ITARGETSR16 byte 2, LIC bank 1 bit 2)
(defconstant +irq-gpio2+ 66)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared mailbox)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

(defconstant +done-mark+ #xBEEF0079)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))

;; Minimal AArch64 encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm12)
  (logior #x11000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-mov-sp (rn)       (logior #x91000000 (ash rn 5) 31))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt) (logior #xD518C000 rt))

(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-nop+     #xD503201F)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-daifclr+ #xD50342FF)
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

(defun emit-save-read (base off shared-off)
  (emit-imm32 0 base)
  (emit (a64-ldrw 1 0 off))
  (emit-imm32 2 +shared+)
  (emit (a64-strw 1 2 shared-off)))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 SPI 34 (GPIO bank 2, INTID 66) in Secure EL3 BEFORE SCR_EL3.NS=1
  (emit-mmio-w32 +gicd+ #x000 3)          ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x088 #x00000004) ; GICD_IGROUPR2 bit 2 -> Group 1
  (emit-mmio-w32 +gicd+ #x108 #x00000004) ; GICD_ISENABLER2 bit 2 -> enable INTID 66
  (emit-mmio-w32 +gicd+ #x840 #x00010000) ; GICD_ITARGETSR16 byte 2 -> CPU 0
  (emit-mmio-w32 +gicc+ #x004 #xFF)       ; GICC_PMR = 0xFF
  (emit-mmio-w32 +gicc+ #x000 3)          ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Drop to NS EL1h in DRAM
  (emit-imm32 0 #x80000000)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x401)
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 5)
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-vbar-irq-handler ()
  (emit-at (+ +vbar-base+ #x280) t)
  ;; Acknowledge IRQ
  (emit-imm32 9 +gicc+)
  (emit (a64-ldrw 10 9 #x00C))            ; w10 = GICC_IAR
  (emit-imm32 11 +shared+)
  (emit (a64-strw 10 11 #x04))            ; shared+0x04 = INTID
  (emit (a64-ldrw 12 11 #x08))
  (emit (a64-addw-imm 12 12 1))
  (emit (a64-strw 12 11 #x08))            ; shared+0x08 = IRQ count
  ;; Sample LIC bank 1 pending (+0x110) and GICD_ISPENDR2 (+0x208) before clearing
  (emit-imm32 13 (+ +lic+ #x100))
  (emit (a64-ldrw 14 13 #x10))
  (emit (a64-strw 14 11 #x0C))            ; shared+0x0C = LIC bank 1 raw pending
  (emit-imm32 15 +gicd+)
  (emit (a64-ldrw 14 15 #x208))
  (emit (a64-strw 14 11 #x10))            ; shared+0x10 = ISPENDR2 before clear
  ;; Clear GPIO2 PI0 via masked W1C (+0x2C0)
  (emit-imm32 13 (+ +gpio+ +gpio2-off+))
  (emit-imm32 14 #x0101)
  (emit (a64-strw 14 13 +gpio-m-clr+))
  ;; Sample LIC bank 1 pending and ISPENDR2 after clearing, before EOIR
  (emit-imm32 13 (+ +lic+ #x100))
  (emit (a64-ldrw 14 13 #x10))
  (emit (a64-strw 14 11 #x14))            ; shared+0x14 = LIC bank 1 after clear
  (emit (a64-ldrw 14 15 #x208))
  (emit (a64-strw 14 11 #x18))            ; shared+0x18 = ISPENDR2 after clear
  ;; Complete IRQ
  (emit (a64-strw 10 9 #x010))            ; GICC_EOIR
  (emit +insn-eret+))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)
  (emit +insn-daifclr+)

  ;; 1. Trigger GPIO bank 2 PI0 rising-edge masked IRQ (SPI 34 / INTID 66)
  (let ((g2 (+ +gpio+ +gpio2-off+)))
    (emit-mmio-w32 g2 +gpio-m-cnf+ #x0101)     ; CNF = GPIO
    (emit-mmio-w32 g2 +gpio-m-oe+  #x0101)     ; OE = output
    (emit-mmio-w32 g2 +gpio-lvl+   #x0100)     ; EDGE = 1, LVL = 0
    (emit-mmio-w32 g2 +gpio-m-lvl+ #x0101)     ; masked LVL = 1 (preserves EDGE)
    (emit-mmio-w32 g2 +gpio-m-enb+ #x0101)     ; INT_ENB = 1
    (emit-mmio-w32 g2 +gpio-m-out+ #x0101))    ; OUT 0 -> 1 rising edge
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; 2. LIC/ICTLR bank 0: CPU/COP routing and IRQ/FIQ classification
  (emit-mmio-w32 +lic+ #x18 #x00000005)        ; FIR_SET = bits 0, 2
  (emit-save-read +lic+ #x14 #x20)             ; FIR
  (emit-save-read +lic+ #x10 #x24)             ; ISR (includes FIR)
  (emit-mmio-w32 +lic+ #x24 #x00000005)        ; CPU_IER_SET = bits 0, 2
  (emit-mmio-w32 +lic+ #x2C #x00000004)        ; CPU_IEP_CLASS = bit 2 -> FIQ, bit 0 -> IRQ
  (emit-save-read +lic+ #x20 #x28)             ; CPU_IER
  (emit-save-read +lic+ #x00 #x2C)             ; VIRQ_CPU (expect 1)
  (emit-save-read +lic+ #x08 #x30)             ; VFIQ_CPU (expect 4)
  (emit-save-read +lic+ #x04 #x34)             ; VIRQ_COP before COP_IER (expect 0)
  (emit-save-read +lic+ #x0C #x38)             ; VFIQ_COP before COP_IER (expect 0)

  (emit-mmio-w32 +lic+ #x34 #x00000005)        ; COP_IER_SET = bits 0, 2
  (emit-mmio-w32 +lic+ #x3C #x00000001)        ; COP_IEP_CLASS = bit 0 -> FIQ, bit 2 -> IRQ
  (emit-save-read +lic+ #x30 #x3C)             ; COP_IER (expect 5)
  (emit-save-read +lic+ #x04 #x40)             ; VIRQ_COP (expect 4)
  (emit-save-read +lic+ #x0C #x44)             ; VFIQ_COP (expect 1)

  ;; Clear bit 2 from FIR and CPU_IER; COP_IER remains independent
  (emit-mmio-w32 +lic+ #x1C #x00000004)        ; FIR_CLR = bit 2
  (emit-mmio-w32 +lic+ #x28 #x00000004)        ; CPU_IER_CLR = bit 2
  (emit-save-read +lic+ #x14 #x48)             ; FIR after clear (expect 1)
  (emit-save-read +lic+ #x20 #x4C)             ; CPU_IER after clear (expect 1)
  (emit-save-read +lic+ #x30 #x50)             ; COP_IER unchanged (expect 5)
  (emit-save-read +lic+ #x08 #x54)             ; VFIQ_CPU after clear (expect 0)
  (emit-save-read +lic+ #x04 #x58)             ; VIRQ_COP after clear (expect 0)
  (emit-save-read +lic+ #x0C #x5C)             ; VFIQ_COP still pending (expect 1)

  ;; LIC/ICTLR bank 5 (highest valid bank, IRQs 160..191)
  (let ((lic5 (+ +lic+ #x500)))
    (emit-mmio-w32 lic5 #x18 #x80000000)       ; FIR_SET bit 31
    (emit-mmio-w32 lic5 #x34 #x80000000)       ; COP_IER_SET bit 31
    (emit-save-read lic5 #x14 #x60)            ; bank 5 FIR
    (emit-save-read lic5 #x04 #x64)            ; bank 5 VIRQ_COP
    (emit-mmio-w32 lic5 #x1C #x80000000)       ; FIR_CLR bit 31
    (emit-save-read lic5 #x04 #x68))           ; bank 5 VIRQ_COP cleared

  ;; 3. UART-E (7000_6400h) internal loopback, DLAB/DLL/DLM, FIFO, LSR, VENDOR_STATUS
  (emit-save-read +uarte+ #x14 #x70)           ; initial LSR (expect 0x260)
  (emit-mmio-w32 +uarte+ #x0C #x83)            ; LCR = DLAB | 8N1
  (emit-mmio-w32 +uarte+ #x00 #x0D)            ; DLL = 0x0D
  (emit-mmio-w32 +uarte+ #x04 #x00)            ; DLM = 0x00
  (emit-save-read +uarte+ #x00 #x74)           ; read back DLL (expect 0x0D)
  (emit-mmio-w32 +uarte+ #x0C #x03)            ; LCR = 8N1 (DLAB=0)
  (emit-mmio-w32 +uarte+ #x08 #x07)            ; FCR = EN_FIFO | RX_CLR | TX_CLR
  (emit-mmio-w32 +uarte+ #x10 #x10)            ; MCR = LOOPBK
  (emit-mmio-w32 +uarte+ #x00 #x5A)            ; THR = 0x5A
  (emit-mmio-w32 +uarte+ #x00 #xA5)            ; THR = 0xA5
  (emit-save-read +uarte+ #x14 #x78)           ; LSR with 2 bytes in RX (expect 0x61)
  (emit-save-read +uarte+ #x2C #x7C)           ; VENDOR_STATUS (RX_CNT=2, TX_CNT=0, IDLE=3)
  (emit-save-read +uarte+ #x00 #x80)           ; RBR byte 0 (expect 0x5A)
  (emit-save-read +uarte+ #x00 #x84)           ; RBR byte 1 (expect 0xA5)
  (emit-save-read +uarte+ #x14 #x88)           ; LSR after drain (expect 0x260)
  (emit-save-read +uarte+ #x08 #x8C)           ; IIR (EN_FIFO=01, no IRQ -> 0x41)

  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit +insn-wfi+))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 64) (dev-dma-write32 (+ +shared+ (* i 4)) 0))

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

  (let ((c0 (aref *ccplex* 0)))
    (dotimes (i 2000)
      (declare (ignore i))
      (when (and (= (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)
                 (/= (a64-wait c0) 0))
        (return))
      (ccplex-step)))

  (check "completion marker" (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)

  ;; Part 1: GPIO bank 2 IRQ checks
  (check "GPIO2 IRQ count and INTID 66"
         (list (dev-dma-read32 (+ +shared+ #x08))
               (dev-dma-read32 (+ +shared+ #x04)))
         (list 1 +irq-gpio2+))
  (check "LIC bank 1 bit 2 and ISPENDR2 bit 2 asserted before W1C"
         (list (ldb (byte 1 2) (dev-dma-read32 (+ +shared+ #x0C)))
               (ldb (byte 1 2) (dev-dma-read32 (+ +shared+ #x10))))
         '(1 1))
  (check "masked W1C cleared LIC bank 1 bit 2 and ISPENDR2 bit 2 before EOIR"
         (list (ldb (byte 1 2) (dev-dma-read32 (+ +shared+ #x14)))
               (ldb (byte 1 2) (dev-dma-read32 (+ +shared+ #x18))))
         '(0 0))

  ;; Part 2: LIC/ICTLR bank 0 and bank 5 checks
  (check "LIC0 FIR_SET reflected in FIR and ISR"
         (list (dev-dma-read32 (+ +shared+ #x20))
               (logand (dev-dma-read32 (+ +shared+ #x24)) 5))
         '(5 5))
  (check "LIC0 CPU_IER and IRQ/FIQ class split"
         (list (dev-dma-read32 (+ +shared+ #x28))
               (dev-dma-read32 (+ +shared+ #x2C))
               (dev-dma-read32 (+ +shared+ #x30)))
         '(5 1 4))
  (check "LIC0 COP masked before COP_IER_SET"
         (list (dev-dma-read32 (+ +shared+ #x34))
               (dev-dma-read32 (+ +shared+ #x38)))
         '(0 0))
  (check "LIC0 COP_IER and inverted IRQ/FIQ class split"
         (list (dev-dma-read32 (+ +shared+ #x3C))
               (dev-dma-read32 (+ +shared+ #x40))
               (dev-dma-read32 (+ +shared+ #x44)))
         '(5 4 1))
  (check "LIC0 FIR_CLR and CPU_IER_CLR preserve COP_IER and VFIQ_COP"
         (list (dev-dma-read32 (+ +shared+ #x48))
               (dev-dma-read32 (+ +shared+ #x4C))
               (dev-dma-read32 (+ +shared+ #x50))
               (dev-dma-read32 (+ +shared+ #x54))
               (dev-dma-read32 (+ +shared+ #x58))
               (dev-dma-read32 (+ +shared+ #x5C)))
         '(1 1 5 0 0 1))
  (check "LIC COP pending helpers reflect VFIQ_COP only after FIR_CLR"
         (list (sys.nx.soc::lic-cop-irq-pending-p)
               (sys.nx.soc::lic-cop-fiq-pending-p))
         '(0 1))
  (check "LIC5 FIR_SET/CLR and COP routing"
         (list (dev-dma-read32 (+ +shared+ #x60))
               (dev-dma-read32 (+ +shared+ #x64))
               (dev-dma-read32 (+ +shared+ #x68)))
         '(#x80000000 #x80000000 0))

  ;; Part 3: UART-E internal loopback and register semantics
  (check "UART-E initial LSR is 0x260 and DLL readback is 0x0D"
         (list (dev-dma-read32 (+ +shared+ #x70))
               (dev-dma-read32 (+ +shared+ #x74)))
         '(#x260 #x0D))
  (check "UART-E loopback LSR and VENDOR_STATUS show 2 RX bytes"
         (list (dev-dma-read32 (+ +shared+ #x78))
               (dev-dma-read32 (+ +shared+ #x7C)))
         '(#x61 #x00020003))
  (check "UART-E loopback RX FIFO returned 0x5A, 0xA5 in order"
         (list (dev-dma-read32 (+ +shared+ #x80))
               (dev-dma-read32 (+ +shared+ #x84)))
         '(#x5A #xA5))
  (check "UART-E post-drain LSR, IIR (EN_FIFO=01, no IRQ), and dev-irq=0"
         (list (dev-dma-read32 (+ +shared+ #x88))
               (dev-dma-read32 (+ +shared+ #x8C))
               (dev-irq sys.nx.soc::*uarte*))
         '(#x260 #x41 0))

  (check "unmapped MMIO count" *soc-unmapped* 0)
  (format t "nx_ccplex_lic_gpio2_uarte: all passed~%"))

(run-test)
