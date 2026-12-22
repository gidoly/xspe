;;;; ccplex_uartd_bt_hci_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; driving GPIO BT_RST (PH4, 6000_D10Ch..6000_D13Ch) and UART-D (7000_6300h)
;;;; attached to the BCM4356A3 Bluetooth H4 HCI controller, with LIC bank 2
;;;; bit 26 / GIC-400 Group 1 SPI 90 (INTID 122) delivery into VBAR_EL1+0x280.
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
(defconstant +gpio+  #x6000D000)
(defconstant +pmc+   #x7000E400)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)
(defconstant +uartd+ #x70006300)
(defconstant +tzram+ #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results/IRQ telemetry)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +rx-buf+    #x80020100) ; 32-bit word per received H4 byte

;; T210 UART-D GIC-400 SPI INTID: 32 + 90 = 122 (LIC bank 2 bit 26)
(defconstant +irq-uartd+ 122)
(defconstant +init-mark+ #xCAFE0061)
(defconstant +done-mark+ #xBEEF0061)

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
(defun a64-and-imm1 (rd rn)   (logior #x12000000 (ash rn 5) rd))
(defun a64-add-imm (rd rn i) (logior #x11000000 (ash (logand i #xFFF) 10) (ash rn 5) rd))
(defun a64-cmp-imm (rn i)    (logior #x7100001F (ash (logand i #xFFF) 10) (ash rn 5)))
(defun a64-bcond (cond off)  (logior #x54000000 (ash (logand off #x7FFFF) 5) (logand cond #xF)))
(defun a64-b (off)           (logior #x14000000 (logand off #x3FFFFFF)))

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

(defun emit-uartd-bytes (base-reg bytes)
  (dolist (b bytes)
    (emit-imm32 1 b)
    (emit (a64-strw 1 base-reg #x000))))

(defun emit-core0-el3 ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Distributor: enable Group 0 & Group 1, assign INTIDs 96..127 to Group 1
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x08C))           ; GICD_IGROUPR3 (INTIDs 96..127 -> Group 1)
  (emit-imm32 9 #x04000000)
  (emit (a64-strw 9 10 #x10C))           ; GICD_ISENABLER3: enable INTID 122 (bit 26 = SPI 90)
  (emit-imm32 9 #x01010101)
  (emit (a64-strw 9 10 #x878))           ; GICD_ITARGETSR30 (INTIDs 120..123 -> CPU0)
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
  ;; Shared layout:
  ;;   0x00: last INTID
  ;;   0x04: total IRQ count
  ;;   0x08: rx byte count
  ;;   0x100+: 32-bit word per received H4 byte
  (emit-at (+ +vbar-base+ #x280) t)
  (emit-imm32 11 +gicc+)
  (emit-imm32 12 +shared+)
  (emit (a64-ldrw 13 11 #x00C))          ; GICC_IAR
  (emit (a64-and-imm3ff 14 13))          ; INTID
  (emit (a64-strw 14 12 #x000))          ; shared[0x00] = last INTID
  (emit (a64-ldrw 15 12 #x004))
  (emit (a64-add-imm 15 15 1))
  (emit (a64-strw 15 12 #x004))          ; shared[0x04] = total IRQ count

  ;; Check INTID 122 (UART-D SPI 90)
  (emit (a64-cmp-imm 14 +irq-uartd+))
  (let ((br-skip-uart *emit-pc*))
    (emit 0)
    (emit-imm32 16 +uartd+)
    (emit-imm32 17 +rx-buf+)
    (let ((loop-pc *emit-pc*))
      (emit (a64-ldrw 18 16 #x014))      ; LSR
      (emit (a64-and-imm1 18 18))        ; LSR.RDR (bit 0)
      (emit (a64-cmp-imm 18 0))
      (let ((br-done *emit-pc*))
        (emit 0)
        (emit (a64-ldrw 18 16 #x000))    ; RBR (drains byte & clears IRQ when empty)
        (emit (a64-ldrw 15 12 #x008))    ; rx_count
        (emit (a64-strw-idx 18 17 15))   ; rx_buf[rx_count] = byte
        (emit (a64-add-imm 15 15 1))
        (emit (a64-strw 15 12 #x008))    ; rx_count++
        (emit (a64-b (ash (- loop-pc *emit-pc*) -2)))
        (patch-dram br-done (a64-bcond 0 (ash (- *emit-pc* br-done) -2)))))
    (patch-dram br-skip-uart (a64-bcond 1 (ash (- *emit-pc* br-skip-uart) -2))))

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

  ;; x19 = shared base, x20 = UART-D base, x21 = GPIO base
  (emit-imm32 19 +shared+)
  (emit-imm32 20 +uartd+)
  (emit-imm32 21 +gpio+)
  (emit-w32 19 #x020 +init-mark+)

  ;; 1. Verify BT_RST (PH4) holds BCM4356A3 in reset (UART-D MSR.CTS == 0)
  (emit (a64-ldrw 3 20 #x018))           ; UART-D MSR before release
  (emit (a64-strw 3 19 #x024))           ; shared[0x24]

  ;; 2. Configure UART-D: 8N1, FIFO enable + clear + RX trig 1 byte, RTS asserted, IE_RHR=1
  (emit-w32 20 #x00C #x03)               ; LCR = 8N1
  (emit-w32 20 #x008 #x07)               ; FCR = EN_FIFO | RX_CLR | TX_CLR (trig 1 byte)
  (emit-w32 20 #x010 #x02)               ; MCR = RTS
  (emit-w32 20 #x004 #x01)               ; IER = IE_RHR

  ;; 3. Release BT_RST (GPIO PH4 = bank 1 port H, offset 10Ch/11Ch/12Ch, bit 4)
  (emit-w32 21 #x10C #x10)               ; GPIO_CNF_H |= PH4 (GPIO)
  (emit-w32 21 #x11C #x10)               ; GPIO_OE_H  |= PH4 (output)
  (emit-w32 21 #x12C #x10)               ; GPIO_OUT_H |= PH4 (high -> release reset)
  (emit (a64-ldrw 3 20 #x018))           ; UART-D MSR after release (CTS bit 4 set)
  (emit (a64-strw 3 19 #x028))           ; shared[0x28]

  ;; 4. HCI Reset (01 03 0C 00) -> 7-byte Command Complete via SPI 90 (INTID 122)
  (emit-uartd-bytes 20 '(#x01 #x03 #x0C #x00))
  (emit +insn-daifclr+)                  ; level SPI 90 already pending -> NOP, not WFI
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; 5. HCI Read Local Version Information (01 01 10 00) -> 15 bytes
  (emit-uartd-bytes 20 '(#x01 #x01 #x10 #x00))
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; 6. HCI Read BD_ADDR (01 09 10 00) -> 13 bytes (default Nintendo OUI 98:B6:E9:00:00:01)
  (emit-uartd-bytes 20 '(#x01 #x09 #x10 #x00))
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; 7. Broadcom vendor Write BD_ADDR (01 01 FC 06 5A 4B 3C E9 B6 98) -> 7 bytes
  (emit-uartd-bytes 20 '(#x01 #x01 #xFC #x06 #x5A #x4B #x3C #xE9 #xB6 #x98))
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; 8. HCI Read BD_ADDR (01 09 10 00) -> 13 bytes (verify updated address)
  (emit-uartd-bytes 20 '(#x01 #x09 #x10 #x00))
  (emit +insn-nop+)
  (emit +insn-nop+)

  (emit-w32 19 #x02C +done-mark+)
  (emit +insn-wfi+))

(defun rx-byte (i)
  (dev-dma-read32 (+ +rx-buf+ (* i 4))))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 96) (dev-dma-write32 (+ +shared+ (* i 4)) 0))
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
      (when (and (= (dev-dma-read32 (+ +shared+ #x02C)) +done-mark+)
                 (/= (a64-wait c0) 0))
        (return))
      (ccplex-step))
    (check "EL1 init marker" (dev-dma-read32 (+ +shared+ #x020)) +init-mark+)
    (check "BT_RST held MSR.CTS clear" (logand (dev-dma-read32 (+ +shared+ #x024)) #x10) 0)
    (check "BT_RST released MSR.CTS set" (logand (dev-dma-read32 (+ +shared+ #x028)) #x10) #x10)
    (check "last INTID was UART-D SPI 90" (dev-dma-read32 (+ +shared+ #x000)) +irq-uartd+)
    (check "total UART-D IRQ count" (dev-dma-read32 (+ +shared+ #x004)) 5)
    (check "total H4 RX byte count" (dev-dma-read32 (+ +shared+ #x008)) 55)
    ;; HCI Reset response (offset 0..6): 04 0E 04 01 03 0C 00
    (check "HCI Reset event header" (logior (ash (rx-byte 0) 8) (rx-byte 1)) #x040E)
    (check "HCI Reset opcode/status" (logior (ash (rx-byte 4) 16) (ash (rx-byte 5) 8) (rx-byte 6)) #x030C00)
    ;; Read Local Version response (offset 7..21): 04 0E 0C 01 01 10 00 08 00 00 08 0F 00 09 24
    (check "Read Version HCI/LMP ver" (logior (ash (rx-byte 14) 8) (rx-byte 17)) #x0808)
    (check "Read Version Broadcom company" (logior (ash (rx-byte 19) 8) (rx-byte 18)) #x000F)
    (check "Read Version BCM4356A3 subver" (logior (ash (rx-byte 21) 8) (rx-byte 20)) #x2409)
    ;; Read BD_ADDR default response (offset 22..34): ... 01 00 00 E9 B6 98
    (check "default BD_ADDR OUI" (logior (ash (rx-byte 34) 16) (ash (rx-byte 33) 8) (rx-byte 32)) #x98B6E9)
    (check "default BD_ADDR low" (logior (ash (rx-byte 31) 16) (ash (rx-byte 30) 8) (rx-byte 29)) #x000001)
    ;; Write BD_ADDR response (offset 35..41): 04 0E 04 01 01 FC 00
    (check "Write BD_ADDR opcode/status" (logior (ash (rx-byte 39) 16) (ash (rx-byte 40) 8) (rx-byte 41)) #x01FC00)
    ;; Read BD_ADDR updated response (offset 42..54): ... 5A 4B 3C E9 B6 98
    (check "updated BD_ADDR OUI" (logior (ash (rx-byte 54) 16) (ash (rx-byte 53) 8) (rx-byte 52)) #x98B6E9)
    (check "updated BD_ADDR low" (logior (ash (rx-byte 51) 16) (ash (rx-byte 50) 8) (rx-byte 49)) #x3C4B5A)
    (check "completion marker" (dev-dma-read32 (+ +shared+ #x02C)) +done-mark+))
  (format t "nx_ccplex_uartd_bt_hci_irq: all passed~%"))

(run-test)
