;;;; ccplex_i2c_2_3_4_6_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying synchronous I2C1-6 IRQ line propagation in soc-i2c-read across
;;;; I2C2 (7000_C400h, GIC SPI 84 / INTID 116) packet-mode TMP451 read with
;;;; RFIFO_DATA_REQ IRQ cleared solely by reading RX_FIFO (+0x54), plus normal-
;;;; mode NOACK IRQs on I2C3 (7000_C500h, SPI 92 / INTID 124), I2C4 (7000_C700h,
;;;; SPI 120 / INTID 152), and I2C6 (7000_D100h, SPI 63 / INTID 95).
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
(defconstant +pmc+   #x7000E400)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)
(defconstant +tzram+ #x7C010000)

;; Tegra X1 I2C2, I2C3, I2C4, I2C6 MMIO bases
(defconstant +i2c2+ #x7000C400)
(defconstant +i2c3+ #x7000C500)
(defconstant +i2c4+ #x7000C700)
(defconstant +i2c6+ #x7000D100)

;; Tegra I2C register offsets
(defconstant +i2c-cnfg+     #x00)
(defconstant +i2c-cmdaddr0+ #x04)
(defconstant +i2c-txfifo+   #x50)
(defconstant +i2c-rxfifo+   #x54)
(defconstant +i2c-intmask+  #x64)
(defconstant +i2c-intsts+   #x68)

;; Tegra I2C IRQ bits
(defconstant +i2c-int-rfifo+ #x01) ; RFIFO_DATA_REQ (level, clears on RX_FIFO drain)
(defconstant +i2c-int-noack+ #x08) ; NOACK (latched, W1C)

;; T210 GIC-400 INTIDs (32 + SPI)
(defconstant +irq-i2c6+ 95)  ; SPI 63  -> ISENABLER2 bit 31
(defconstant +irq-i2c2+ 116) ; SPI 84  -> ISENABLER3 bit 20
(defconstant +irq-i2c3+ 124) ; SPI 92  -> ISENABLER3 bit 28
(defconstant +irq-i2c4+ 152) ; SPI 120 -> ISENABLER4 bit 24

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared state & IRQ log)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100)

(defconstant +done-mark+ #xBEEF0067)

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

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 in Secure EL3 (while SCR_EL3.NS == 0!) before dropping to NS EL1h
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; GICD_CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x088 #xFFFFFFFF) ; IGROUPR2: INTID 64..95   (I2C6 = 95)
  (emit-mmio-w32 +gicd+ #x08C #xFFFFFFFF) ; IGROUPR3: INTID 96..127  (I2C2 = 116, I2C3 = 124)
  (emit-mmio-w32 +gicd+ #x090 #xFFFFFFFF) ; IGROUPR4: INTID 128..159 (I2C4 = 152)
  (emit-mmio-w32 +gicd+ #x108 #x80000000) ; ISENABLER2: bit 31 (I2C6 INTID 95)
  (emit-mmio-w32 +gicd+ #x10C #x10100000) ; ISENABLER3: bit 20 (I2C2 116) | bit 28 (I2C3 124)
  (emit-mmio-w32 +gicd+ #x110 #x01000000) ; ISENABLER4: bit 24 (I2C4 INTID 152)
  (emit-mmio-w32 +gicd+ #x85C #x01010101) ; ITARGETSR23 (INTIDs 92..95 -> CPU0)
  (emit-mmio-w32 +gicd+ #x874 #x01010101) ; ITARGETSR29 (INTIDs 116..119 -> CPU0)
  (emit-mmio-w32 +gicd+ #x87C #x01010101) ; ITARGETSR31 (INTIDs 124..127 -> CPU0)
  (emit-mmio-w32 +gicd+ #x898 #x01010101) ; ITARGETSR38 (INTIDs 152..155 -> CPU0)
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

(defun emit-noack-branch (intid base save-off)
  (emit (a64-cmp-imm 12 intid))
  (let ((skip *emit-pc*))
    (emit 0)
    (emit-imm32 16 base)
    (emit (a64-ldrw 17 16 +i2c-intsts+))
    (emit (a64-strw 17 13 save-off))
    (emit (a64-strw 17 16 +i2c-intsts+)) ; W1C clears NOACK and deasserts SPI synchronously
    (let ((after *emit-pc*))
      (dev-dma-write32 skip (a64-bcond 1 (ash (- after skip) -2))))))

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

  ;; Branch 1: I2C2 (INTID 116) — drain RX_FIFO ONLY; soc-i2c-read must clear GICD_ISPENDR3 bit 20
  (emit (a64-cmp-imm 12 +irq-i2c2+))
  (let ((skip-i2c2 *emit-pc*))
    (emit 0)
    (emit-imm32 16 +i2c2+)
    (emit (a64-ldrw 17 16 +i2c-rxfifo+)) ; read TMP451 local(30) | remote(40)<<8 -> clears RFIFO_DATA_REQ
    (emit (a64-strw 17 13 #x10))         ; shared+0x10 = RX_FIFO word
    (emit-imm32 18 +gicd+)
    (emit (a64-ldrw 19 18 #x20C))        ; sample GICD_ISPENDR3 right after RX_FIFO read, before EOIR
    (emit (a64-strw 19 13 #x14))         ; shared+0x14 = GICD_ISPENDR3 snapshot
    (let ((after *emit-pc*))
      (dev-dma-write32 skip-i2c2 (a64-bcond 1 (ash (- after skip-i2c2) -2)))))

  ;; Branches 2-4: I2C3, I2C4, I2C6 NOACK W1C clear
  (emit-noack-branch +irq-i2c3+ +i2c3+ #x18)
  (emit-noack-branch +irq-i2c4+ +i2c4+ #x1C)
  (emit-noack-branch +irq-i2c6+ +i2c6+ #x20)

  ;; GICC_EOIR <- w11, ERET
  (emit (a64-strw 11 10 #x10))
  (emit +insn-eret+))

(defun emit-noack-probe (base)
  (emit-mmio-w32 base +i2c-intmask+  +i2c-int-noack+)
  (emit-mmio-w32 base +i2c-cmdaddr0+ #x00000044) ; unpopulated 7-bit address 0x22, write
  (emit-mmio-w32 base +i2c-cnfg+     #x00000200) ; NORMAL_MODE_GO | length=1
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  ;; Set SP_EL1 and VBAR_EL1
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)
  (emit +insn-daifclr+)

  ;; 1. I2C2 packet-mode 2-byte read from attached TMP451 (0x4C) -> RFIFO_DATA_REQ (INTID 116)
  (emit-mmio-w32 +i2c2+ +i2c-intmask+ +i2c-int-rfifo+)
  (emit-mmio-w32 +i2c2+ +i2c-cnfg+    #x00000400) ; PACKET_MODE_GO
  (emit-mmio-w32 +i2c2+ +i2c-txfifo+  #x00000004) ; HDR0: I2C protocol (4)
  (emit-mmio-w32 +i2c2+ +i2c-txfifo+  #x00000001) ; HDR1: payload size - 1 (2 bytes)
  (emit-mmio-w32 +i2c2+ +i2c-txfifo+  #x00080099) ; HDR2: READ | addr=0x4C (0x98) | R=1
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; 2-4. I2C3 (INTID 124), I2C4 (INTID 152), I2C6 (INTID 95) normal-mode NOACK IRQs
  (emit-noack-probe +i2c3+)
  (emit-noack-probe +i2c4+)
  (emit-noack-probe +i2c6+)

  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit #xD503207F)) ; WFI

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 128) (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  ;; Attach TMP451 temperature sensor (0x4C: local=30C/0x1E, remote=40C/0x28) on I2C2 bus
  (dev.bus.i2c:i2c-attach (dev.soc.tegra::ti2c-bus sys.nx.soc::*i2c2*) #x4C dev.bus.i2c:+tmp451+)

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
    (dotimes (i 3000)
      (declare (ignore i))
      (when (and (= (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)
                 (/= (a64-wait c0) 0))
        (return))
      (ccplex-step)))

  (check "completion marker" (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)
  (check "IRQ count (I2C2 + I2C3 + I2C4 + I2C6)" (dev-dma-read32 (+ +shared+ #x04)) 4)
  (check "IRQ 0 was I2C2 SPI 84 (INTID 116)" (dev-dma-read32 (+ +irq-log+ #x00)) +irq-i2c2+)
  (check "IRQ 1 was I2C3 SPI 92 (INTID 124)" (dev-dma-read32 (+ +irq-log+ #x04)) +irq-i2c3+)
  (check "IRQ 2 was I2C4 SPI 120 (INTID 152)" (dev-dma-read32 (+ +irq-log+ #x08)) +irq-i2c4+)
  (check "IRQ 3 was I2C6 SPI 63 (INTID 95)" (dev-dma-read32 (+ +irq-log+ #x0C)) +irq-i2c6+)
  (check "I2C2 RX_FIFO read TMP451 local 30C / remote 40C"
         (dev-dma-read32 (+ +shared+ #x10)) #x0000281E)
  (check "soc-i2c-read cleared GICD_ISPENDR3 bit 20 (I2C2) before EOIR"
         (ldb (byte 1 20) (dev-dma-read32 (+ +shared+ #x14))) 0)
  (check "I2C3 NOACK INT_STATUS bit 3 set"
         (ldb (byte 1 3) (dev-dma-read32 (+ +shared+ #x18))) 1)
  (check "I2C4 NOACK INT_STATUS bit 3 set"
         (ldb (byte 1 3) (dev-dma-read32 (+ +shared+ #x1C))) 1)
  (check "I2C6 NOACK INT_STATUS bit 3 set"
         (ldb (byte 1 3) (dev-dma-read32 (+ +shared+ #x20))) 1)
  (check "I2C2/3/4/6 IRQ lines cleared"
         (list (dev-irq sys.nx.soc::*i2c2*)
               (dev-irq sys.nx.soc::*i2c3*)
               (dev-irq sys.nx.soc::*i2c4*)
               (dev-irq sys.nx.soc::*i2c6*))
         '(0 0 0 0))
  (check "GICD_ISPENDR2/3/4 bits for I2C2/3/4/6 cleared"
         (list (ldb (byte 1 20) (r32-mmio (+ +gicd+ #x20C)))
               (ldb (byte 1 28) (r32-mmio (+ +gicd+ #x20C)))
               (ldb (byte 1 24) (r32-mmio (+ +gicd+ #x210)))
               (ldb (byte 1 31) (r32-mmio (+ +gicd+ #x208))))
         '(0 0 0 0))
  (check "unmapped MMIO count" *soc-unmapped* 0)
  (format t "nx_ccplex_i2c_2_3_4_6_irq: all passed~%"))

(run-test)
