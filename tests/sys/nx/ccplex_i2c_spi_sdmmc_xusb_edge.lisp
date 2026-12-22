;;;; ccplex_i2c_spi_sdmmc_xusb_edge.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying four Tegra X1 peripheral & bus edge-case paths:
;;;;   1. I2C1..6 (7000_C000h..7000_D1FFh): unmapped gaps (7000_C100h..C3FFh, C600h..C6FFh,
;;;;      C800h..CFFFh) return 0, count in *soc-unmapped*, and do not alias onto I2C1/3/4;
;;;;      out-of-window 3000_0000h is unmapped; distinct I2C1..6 register isolation.
;;;;   2. SPI1..4 (7000_D400h..7000_DBFFh): distinct addressing & isolation across stride 200h,
;;;;      and SPI1 empty RX_FIFO read raising ERR|RX_FIFO_UNF -> LIC bank 1 bit 27 / SPI 59.
;;;;   3. SDMMC1..4 (700B_0000h..700B_07FFh): distinct argument isolation across stride 200h,
;;;;      SMMU ASID client register wiring (A94h/A98h/A9Ch/AA0h), and sdhci-iova bypass/identity.
;;;;   4. XUSB (7009_0000h..9FFFh, 7009_F000h..FFFFh, 700D_0000h..9FFFh): block/offset decode,
;;;;      HLE Falcon start, ARU mailbox request/ack/W1C (SPI 40 = INTID 72), plus live NS EL1h
;;;;      GIC-400 Group 1 delivery of SPI1 (INTID 91) and XUSB mailbox (INTID 72) via VBAR_EL1+0x280.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+       #xFFFFFFFF)
(defconstant +gicd+      #x50041000)
(defconstant +gicc+      #x50042000)
(defconstant +lic+       #x60004000)
(defconstant +car+       #x60006000)
(defconstant +flow+      #x60007000)
(defconstant +sb+        #x6000C000)
(defconstant +pmc+       #x7000E400)
(defconstant +spi1+      #x7000D400)
(defconstant +spi2+      #x7000D600)
(defconstant +spi3+      #x7000D800)
(defconstant +spi4+      #x7000DA00)
(defconstant +sdmmc1+    #x700B0000)
(defconstant +xusb-hcfg+ #x70098000)
(defconstant +tzram+     #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results/IRQ telemetry)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

;; GIC-400 SPIs (UNVERIFIED live boot)
(defconstant +irq-xusb-mbox+ 72) ; SPI 40, LIC bank 1 bit 8
(defconstant +irq-spi1+      91) ; SPI 59, LIC bank 1 bit 27
(defconstant +done-mark+ #xBEEF0092)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))
(defun r32-mmio (pa)   (soc-read32 pa))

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
(defun a64-cmpw-imm (rn imm12)
  (logior #x7100001F (ash (logand imm12 #xFFF) 10) (ash rn 5)))
(defun a64-bne (imm19)
  (logior #x54000001 (ash (logand imm19 #x7FFFF) 5)))
(defun a64-lslw-2 (rd rn)
  (logior #x531E7400 (ash rn 5) rd))
(defun a64-addx-reg (rd rn rm)
  (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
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
  ;; Configure GIC-400 Group 1 in Secure EL3 before dropping to NS EL1h:
  ;; INTID 72 (XUSB mbox, SPI 40) = ISENABLER2 bit 8 (#x100),
  ;; INTID 91 (SPI1, SPI 59) = ISENABLER2 bit 27 (#x08000000).
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x088 #x08000100) ; IGROUPR2: INTID 72 & 91 -> Group 1
  (emit-mmio-w32 +gicd+ #x108 #x08000100) ; ISENABLER2: INTID 72 & 91
  (emit-mmio-w32 +gicd+ #x848 #x00000001) ; ITARGETSR18: INTID 72 -> CPU 0
  (emit-mmio-w32 +gicd+ #x858 #x01000000) ; ITARGETSR22: INTID 91 -> CPU 0
  (emit-mmio-w32 +gicc+ #x004 #x000000FF) ; PMR
  (emit-mmio-w32 +gicc+ #x000 #x00000003) ; CTLR: EnableGrp0 | EnableGrp1
  (emit-imm32 0 #x80000000)              ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x00000501)              ; SCR_EL3: RW=1, HCE=1, NS=1
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 #x000003C5)              ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-vbar-irq-handler ()
  (emit-at (+ +vbar-base+ #x280) t)
  ;; Read GICC_IAR -> w10
  (emit-imm32 9 +gicc+)
  (emit (a64-ldrw 10 9 #x0C))
  ;; Log INTID into +shared+ + #x100, increment count at +shared+ + #xF0
  (emit-imm32 11 +shared+)
  (emit (a64-ldrw 12 11 #xF0))
  (emit (a64-lslw-2 13 12))
  (emit (a64-addx-reg 14 11 13))
  (emit (a64-strw 10 14 #x100))
  (emit (a64-addw-imm 12 12 1))
  (emit (a64-strw 12 11 #xF0))
  ;; If INTID == 72 (XUSB mbox): W1C ARU_MBOX_CMD (+E4h) bit 29
  (emit (a64-cmpw-imm 10 +irq-xusb-mbox+))
  (emit (a64-bne 5))
  (emit-imm32 12 +xusb-hcfg+)
  (emit (a64-movz 13 #x2000 1))
  (emit (a64-strw 13 12 #xE4))
  ;; If INTID == 91 (SPI1): W1C SPI_TRANS_STATUS (+10h) bit 30 (RDY) and clear FIFO err via mask
  (emit (a64-cmpw-imm 10 +irq-spi1+))
  (emit (a64-bne 5))
  (emit-imm32 12 +spi1+)
  (emit (a64-movz 13 #x0110 0))
  (emit (a64-strw 13 12 #x14))
  ;; GICC_EOIR <- w10
  (emit (a64-strw 10 9 #x10))
  (emit +insn-eret+))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)
  ;; Unmask IRQ in NS EL1h
  (emit +insn-daifclr+)
  ;; Wait until 2 IRQs (XUSB mbox 72, SPI1 91) have been delivered
  (emit-imm32 3 +shared+)
  (emit (a64-ldrw 4 3 #xF0))
  (emit (a64-cmpw-imm 4 2))
  (emit (a64-bne -2))
  ;; Write completion marker
  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit +insn-nop+))

(defun run-i2c-gap-checks ()
  ;; Seed distinct CLK_DIVISOR (+6Ch) values on all 6 controllers
  (let ((bases '(#x7000C000 #x7000C400 #x7000C500 #x7000C700 #x7000D000 #x7000D100))
        (vals  '(#x00110001 #x00220002 #x00330003 #x00440004 #x00550005 #x00660006)))
    (mapc (lambda (b v) (w32-mmio (+ b #x6C) v)) bases vals)
    (let ((u0 sys.nx.soc::*soc-unmapped*))
      ;; Writes & reads to unmapped gaps must return 0, bump *soc-unmapped*, and NOT alias I2C1/3/4
      (w32-mmio #x7000C16C #xBAD00001)
      (w32-mmio #x7000C66C #xBAD00003)
      (w32-mmio #x7000C86C #xBAD00004)
      (let ((g1 (r32-mmio #x7000C16C))
            (g3 (r32-mmio #x7000C66C))
            (g4 (r32-mmio #x7000C86C))
            (last-gap sys.nx.soc::*soc-last-unmapped*)
            (u1 sys.nx.soc::*soc-unmapped*))
        ;; Out-of-window address #x30000000 also hits soc-unmapped
        (w32-mmio #x30000000 #x12345678)
        (let ((oob (r32-mmio #x30000000))
              (u2 sys.nx.soc::*soc-unmapped*))
          (check "I2C1..6 gap guards, out-of-window 30000000h, and isolation"
                 (list g1 g3 g4 last-gap (- u1 u0) oob (- u2 u1)
                       (mapcar (lambda (b) (r32-mmio (+ b #x6C))) bases))
                 '(0 0 0 #x7000C86C 6 0 2 (#x00110001 #x00220002 #x00330003 #x00440004 #x00550005 #x00660006))))))))

(defun run-spi-checks ()
  ;; Distinct COMMAND1 (+00h) BIT_LEN values across SPI1..4 (stride 200h)
  (w32-mmio (+ +spi1+ #x00) #x43D00007)
  (w32-mmio (+ +spi2+ #x00) #x43D0000F)
  (w32-mmio (+ +spi3+ #x00) #x43D00017)
  (w32-mmio (+ +spi4+ #x00) #x43D0001F)
  ;; Trigger empty RX_FIFO read on SPI1 (+188h) with IE_RX enabled and RDY masked -> ERR|RX_FIFO_UNF (0x110)
  (w32-mmio (+ +spi1+ #x020) #x20000000)
  (w32-mmio (+ +spi1+ #x18C) #x20000000)
  (r32-mmio (+ +spi1+ #x188))
  (let ((fst (logand (r32-mmio (+ +spi1+ #x14)) #x110))
        (lic1 (logbitp 27 (r32-mmio (+ +lic+ #x110)))))
    (check "SPI1..4 isolation and SPI1 RX_FIFO underflow -> LIC bank 1 bit 27"
           (list (r32-mmio (+ +spi1+ #x00)) (r32-mmio (+ +spi2+ #x00))
                 (r32-mmio (+ +spi3+ #x00)) (r32-mmio (+ +spi4+ #x00))
                 fst lic1)
           '(#x43D00007 #x43D0000F #x43D00017 #x43D0001F #x110 t))))

(defun run-sdmmc-checks ()
  (dotimes (i 4)
    (w32-mmio (+ +sdmmc1+ (* i #x200) #x08) (+ #x11110000 (* i #x1111))))
  (let ((args (list (r32-mmio (+ +sdmmc1+ #x008))
                    (r32-mmio (+ +sdmmc1+ #x208))
                    (r32-mmio (+ +sdmmc1+ #x408))
                    (r32-mmio (+ +sdmmc1+ #x608))))
        (clients (list (sys.nx.soc::sdhci-client sys.nx.soc::*sdmmc1*)
                       (sys.nx.soc::sdhci-client sys.nx.soc::*sdmmc2*)
                       (sys.nx.soc::sdhci-client sys.nx.soc::*sdmmc3*)
                       (sys.nx.soc::sdhci-client sys.nx.soc::*sdmmc4*)))
        (iova (sys.nx.soc::sdhci-iova sys.nx.soc::*sdmmc4* #x80123000)))
    (check "SDMMC1..4 isolation, SMMU ASID clients, and sdhci-iova identity"
           (list args clients iova)
           '((#x11110000 #x11111111 #x11112222 #x11113333)
             (#xA94 #xA98 #xA9C #xAA0)
             #x80123000))))

(defun run-xusb-checks ()
  ;; Block/offset decode for all 7 XUSB windows
  (let ((blks (list (sys.nx.soc::soc-xusb-block #x7009F010)
                    (sys.nx.soc::soc-xusb-block #x70099180)
                    (sys.nx.soc::soc-xusb-block #x700980E4)
                    (sys.nx.soc::soc-xusb-block #x70090024)
                    (sys.nx.soc::soc-xusb-block #x700D9180)
                    (sys.nx.soc::soc-xusb-block #x700D8000)
                    (sys.nx.soc::soc-xusb-block #x700D005C)))
        (in-p (list (sys.nx.soc::soc-xusb-block-p #x70090000)
                    (sys.nx.soc::soc-xusb-block-p #x7009A000)
                    (sys.nx.soc::soc-xusb-block-p #x7009F000)
                    (sys.nx.soc::soc-xusb-block-p #x700D9FFC))))
    ;; Start host Falcon (HLE) and exercise ARU mailbox request -> reply -> SPI 40 / LIC bank 1 bit 8
    (w32-mmio (+ +xusb-hcfg+ #x41C) 0)          ; ARU_C11_CSBRANGE = page 0
    (w32-mmio (+ +xusb-hcfg+ #x900) 2)          ; FALCON_CPUCTL.STARTCPU
    (w32-mmio (+ +xusb-hcfg+ #xE8) #x0100ABCD)  ; MBOX_DATA_IN: cmd=1, data=ABCD
    (w32-mmio (+ +xusb-hcfg+ #xE4) #x40000000)  ; MBOX_CMD: trigger request
    (let ((out (r32-mmio (+ +xusb-hcfg+ #xEC)))
          (owner (r32-mmio (+ +xusb-hcfg+ #xF0)))
          (lic1 (logbitp 8 (r32-mmio (+ +lic+ #x110)))))
      (check "XUSB block decode, Falcon HLE up, and ARU mailbox -> LIC bank 1 bit 8"
             (list blks in-p out owner lic1)
             '((0 1 2 3 4 5 6) (t nil t t) #x8000ABCD 1 t)))))

(defun power-on-core0 ()
  ;; Power on CCPLEX Core 0 via PMC, FLOW, SB, CAR
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29))))

(defun main ()
  (soc-reset)
  (ccplex-reset)
  (run-i2c-gap-checks)
  (run-spi-checks)
  (run-sdmmc-checks)
  (run-xusb-checks)
  ;; Emit Secure EL3 stub + NS EL1h VBAR IRQ handler + NS EL1h program
  (emit-el3-stub)
  (emit-vbar-irq-handler)
  (emit-el1-program)
  (power-on-core0)
  ;; Step Core 0 until completion marker or timeout
  (let ((steps 0))
    (loop while (and (< steps 4000) (/= (dev-dma-read32 +shared+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))
  (check "completion marker" (dev-dma-read32 +shared+) +done-mark+)
  (check "GIC-400 Group 1 delivery of XUSB mbox (72) and SPI1 (91)"
         (list (dev-dma-read32 (+ +shared+ #xF0))
               (dev-dma-read32 (+ +shared+ #x100))
               (dev-dma-read32 (+ +shared+ #x104))
               (logbitp 8 (r32-mmio (+ +lic+ #x110)))
               (logbitp 27 (r32-mmio (+ +lic+ #x110))))
         '(2 72 91 nil nil))
  (format t "nx_ccplex_i2c_spi_sdmmc_xusb_edge: all passed~%"))

(main)
