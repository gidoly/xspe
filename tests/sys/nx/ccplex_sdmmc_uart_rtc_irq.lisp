;;;; ccplex_sdmmc_uart_rtc_irq.lisp - Slice 125: CCPLEX Live Tegra X1 SDMMC4
;;;;   eMMC DMA (CMD24/CMD17) + UART-A Loopback + RTC Alarm SPI 2 Delivery
;;;;   to GICv2:
;;;;   - Core 0 boots in Secure EL3 at TZRAM (+tzram+ = #x7C010000):
;;;;     1. Configures GICv2 (GICD/GICC) for RTC Alarm SPI 2 (INTID 34)
;;;;        targeting Core 0 as Group 1 (GICD_CTLR=3, GICC_PMR=#xFF, GICC_CTLR=3).
;;;;     2. Sets HCR_EL2.RW=1 (#x80000000), SCR_EL3=#x501, and ERETs to NS EL1h.
;;;;   - In NS EL1h (+el1-code+ = #x80010000):
;;;;     1. Installs VBAR_EL1 (+vbar-el1+) and SP_EL1 (+sp-el1+), unmasks IRQ.
;;;;     2. Exercises UART-A (#x70006000) internal loopback (MCR bit 4 = #x10):
;;;;        writes THR = #x5A, captures LSR (#x61) and echoed RBR (#x5A).
;;;;     3. Exercises SDMMC4 (#x700B0600) eMMC single-block SDMA write (CMD24)
;;;;        from +sd-wr-buf+ (512 bytes) -> readback (CMD17) into +sd-rd-buf+;
;;;;        host verifies exact 512-byte (128-word) payload match.
;;;;     4. Programs RTC (#x7000E000) Alarm 0 (SEC_ALARM0=2, INTR_MASK=1),
;;;;        signals ready ([shared+28] = 1); host calls (soc-advance 2000000)
;;;;        (2 seconds). Spins on [shared+14] until live RTC Alarm SPI 2
;;;;        (INTID 34) fires into VBAR_EL1+0x280, which W1Cs INTR_STATUS (#x2C)
;;;;        and EOIs. Captures post-W1C INTR_STATUS (0).
;;;;     5. Writes completion marker (+done-mark+) and halts in WFI.
;;;;   - Zero unexpected EL1 faults, GIC IRQ line deasserted, *soc-unmapped* == 0.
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
(defconstant +car+       #x60006000)
(defconstant +flow+      #x60007000)
(defconstant +sb+        #x6000C000)
(defconstant +uarta+     #x70006000)
(defconstant +rtc+       #x7000E000)
(defconstant +pmc+       #x7000E400)
(defconstant +sdmmc4+    #x700B0600)
(defconstant +tzram+     #x7C010000)

;; DRAM layout
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-el1+  #x80011000)
(defconstant +irq-stub+  #x80011800)
(defconstant +sp-el1+    #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +sd-wr-buf+ #x80040000)
(defconstant +sd-rd-buf+ #x80041000)

;; UART-A offsets
(defconstant +uart-thr+  #x00)
(defconstant +uart-rbr+  #x00)
(defconstant +uart-mcr+  #x10)
(defconstant +uart-lsr+  #x14)

;; SDHCI offsets
(defconstant +sd-sdma+    #x00)
(defconstant +sd-blksize+ #x04)
(defconstant +sd-arg+     #x08)
(defconstant +sd-cmd+     #x0C)
(defconstant +sd-hostctl+ #x28)
(defconstant +sd-clkctl+  #x2C)
(defconstant +sd-intsts+  #x30)

;; RTC offsets
(defconstant +rtc-alarm0+ #x14)
(defconstant +rtc-imask+  #x28)
(defconstant +rtc-istat+  #x2C)

(defconstant +rtc-intid+  34)           ; SPI 2 -> GIC INTID 32 + 2
(defconstant +done-mark+  #xCAFE1250)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-cmpw-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b (imm26)
  (declare (type (signed-byte 32) imm26))
  (logior #x14000000 (logand imm26 #x3FFFFFF)))
(defun a64-bne (imm19)
  (declare (type (signed-byte 32) imm19))
  (logior #x54000001 (ash (logand imm19 #x7FFFF) 5)))
(defun a64-cbz (rt imm19)
  (declare (type u32 rt) (type (signed-byte 32) imm19))
  (logior #x34000000 (ash (logand imm19 #x7FFFF) 5) rt))
(defun a64-msr-vbar-el1 (rt)
  (declare (type u32 rt))
  (logior #xD518C000 rt))
(defun a64-msr-hcr-el2 (rt)
  (declare (type u32 rt))
  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E4020 rt))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))

(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)
(defconstant +insn-daifclr+ #xD50342FF) ; MSR DAIFClr, #2 (unmask IRQ)

(defparameter *emit-pc* 0)

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (declare (type u32 hi))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 1 val)
  (emit (a64-strw 1 base-reg off)))

(defun attach-synthetic-emmc ()
  (let* ((card (dev.storage.sdhci::sdhci-card sys.nx.soc::*sdmmc4*))
         (med (dev.storage.sdcard::sd-med card)))
    (setf (dev.storage.blk::blk-file med) 0
          (dev.storage.blk::blk-bs med) 512
          (dev.storage.blk::blk-bytes med) (* 2 8192 512)
          (dev.storage.blk::blk-sparse med) 0
          (dev.storage.blk::blk-ovf med) -1
          (dev.storage.blk::blk-overlay med) sys.nx.soc::+sd-overlay-base+
          (dev.storage.sdcard::sd-mmc card) 1
          (dev.storage.sdcard::sd-window card) 0
          (dev.storage.sdcard::sd-blocks card) 8192)
    (dev.storage.sdcard::sd-mmc-power-up card)
    ;; Clear overlay bitmap byte 0 so CMD17 sees only what CMD24 writes
    (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ dev.storage.blk::+blk-overlay-map+) 0)
    ;; Assert bus power & clock before card init
    (w32 (+ +sdmmc4+ +sd-hostctl+) #x00000100) ; Bus power | SDMA
    (w32 (+ +sdmmc4+ +sd-clkctl+)  #x00000005)
    ;; Put eMMC card in TRAN state
    (dev.storage.sdcard::sd-command card 1 #x40FF8080)
    (dev.storage.sdcard::sd-command card 2 0)
    (dev.storage.sdcard::sd-command card 3 (ash 1 16))
    (dev.storage.sdcard::sd-command card 7 (ash 1 16))
    card))

(defun emit-irq-stub ()
  ;; Dispatches RTC Alarm SPI 2 (INTID 34) from VBAR_EL1+0x280
  (let ((br-unexp-addr 0)
        (br-eoir-addr 0)
        (unexp-label 0)
        (eoir-label 0))
    (declare (type u64 br-unexp-addr br-eoir-addr unexp-label eoir-label))
    (emit-at +irq-stub+)
    (emit-imm32 28 +gicc+)
    (emit-imm32 29 +shared+)
    (emit (a64-ldrw 27 28 #x0C))                ; w27 = GICC_IAR
    ;; Check RTC Alarm INTID 34
    (emit (a64-cmpw-imm 27 +rtc-intid+))
    (setq br-unexp-addr *emit-pc*)
    (emit 0)                                    ; placeholder B.NE unexp_label
    (emit (a64-strw 27 29 #x10))                ; [shared+10] = 34
    (emit (a64-ldrw 26 29 #x14))
    (emit (a64-addw-imm 26 26 1))
    (emit (a64-strw 26 29 #x14))                ; [shared+14] = rtc irq count
    (emit-imm32 26 +rtc+)
    (emit-imm32 25 1)
    (emit (a64-strw 25 26 +rtc-istat+))         ; W1C RTC INTR_STATUS bit 0
    (setq br-eoir-addr *emit-pc*)
    (emit 0)                                    ; placeholder B eoir_label
    ;; Unexpected INTID
    (setq unexp-label *emit-pc*)
    (emit (a64-ldrw 26 29 #x04))
    (emit (a64-addw-imm 26 26 1))
    (emit (a64-strw 26 29 #x04))
    ;; EOI + ERET
    (setq eoir-label *emit-pc*)
    (emit (a64-strw 27 28 #x10))                ; GICC_EOIR
    (emit +insn-eret+)
    ;; Patch branches
    (w32 br-unexp-addr (a64-bne (ash (- unexp-label br-unexp-addr) -2)))
    (w32 br-eoir-addr (a64-b (ash (- eoir-label br-eoir-addr) -2)))))

(defun emit-el1-vectors ()
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i 16) do
      (let ((slot (+ +vbar-el1+ (* i #x80))))
        (declare (type u64 slot))
        (emit-at slot)
        (if (= i 5)
            ;; VBAR_EL1 + 0x280: Current EL SPx IRQ -> branch to +irq-stub+
            (emit (a64-b (ash (- +irq-stub+ slot) -2)))
            ;; Unexpected fault/interrupt vector: increment [shared+04] and halt
            (progn
              (emit-imm32 28 +shared+)
              (emit (a64-ldrw 29 28 #x04))
              (emit (a64-addw-imm 29 29 1))
              (emit (a64-strw 29 28 #x04))
              (emit +insn-wfi+))))
      (setq i (+ i 1))))
  (emit-irq-stub))

(defun emit-el3-entry ()
  ;; x20 = +shared+, x21 = +gicd+, x22 = +gicc+
  (emit-at +tzram+)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +gicd+)
  (emit-imm32 22 +gicc+)

  ;; Configure GICv2 for RTC Alarm SPI 2 (INTID 34) in bank 1 (INTIDs 32..63):
  ;; bit 2 = #x00000004; ITARGETSR8 (byte 2 = INTID 34) = CPU 0 (#x00010000).
  (emit-mmio-w32 21 #x084 #xFFFFFFFF)  ; GICD_IGROUPR1 = all Group 1
  (emit-mmio-w32 21 #x104 #x00000004)  ; GICD_ISENABLER1 = INTID 34
  (emit-mmio-w32 21 #x820 #x00010000)  ; GICD_ITARGETSR8 (byte 2 = INTID 34) = CPU 0
  (emit-mmio-w32 21 #x000 #x00000003)  ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 22 #x004 #x000000FF)  ; GICC_PMR = 0xFF
  (emit-mmio-w32 22 #x000 #x00000003)  ; GICC_CTLR = EnableGrp0 | EnableGrp1 (Secure view)

  ;; Set HCR_EL2.RW=1 and drop to NS EL1h at +el1-code+
  (emit-imm32 1 #x80000000)
  (emit (a64-msr-hcr-el2 1))
  (emit-imm32 1 #x501)                 ; SCR_EL3: RW=1, HCE=1, NS=1
  (emit (a64-msr-scr-el3 1))
  (emit-imm32 1 #x3C5)                 ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 1))
  (emit-imm32 1 +el1-code+)
  (emit (a64-msr-elr-el3 1))
  (emit +insn-eret+))

(defun emit-el1-code ()
  (emit-at +el1-code+)
  (emit-imm32 1 +vbar-el1+)
  (emit (a64-msr-vbar-el1 1))
  (emit-imm32 1 +sp-el1+)
  (emit (a64-mov-sp 1))
  (emit +insn-daifclr+)

  ;; 1) UART-A internal loopback: MCR bit 4 = #x10, THR = #x5A, verify LSR & RBR
  (emit-imm32 23 +uarta+)
  (emit-mmio-w32 23 +uart-mcr+ #x10)
  (emit-mmio-w32 23 +uart-thr+ #x5A)
  (emit (a64-ldrw 2 23 +uart-lsr+))
  (emit (a64-strw 2 20 #x08))          ; [shared+08] = #x61 (TEMT|THRE|DR)
  (emit (a64-ldrw 2 23 +uart-rbr+))
  (emit (a64-strw 2 20 #x0C))          ; [shared+0C] = #x5A

  ;; 2) SDMMC4 eMMC single-block SDMA write (CMD24) -> readback (CMD17)
  (emit-imm32 24 +sdmmc4+)
  (emit-mmio-w32 24 +sd-hostctl+ #x00000100) ; Bus power | SDMA
  (emit-mmio-w32 24 +sd-clkctl+  #x00000005)
  ;; CMD24: write 512 bytes from +sd-wr-buf+ to block 0
  (emit-mmio-w32 24 +sd-sdma+    +sd-wr-buf+)
  (emit-mmio-w32 24 +sd-blksize+ (logior (ash 1 16) 512))
  (emit-mmio-w32 24 +sd-arg+     0)
  (emit-mmio-w32 24 +sd-cmd+     #x183A0003) ; CMD24 | DATA | R1 | DMA | BCNT | WR
  (emit-mmio-w32 24 +sd-intsts+  #x00000003) ; W1C CMD_COMPLETE | XFER_COMPLETE
  ;; CMD17: read 512 bytes from block 0 into +sd-rd-buf+
  (emit-mmio-w32 24 +sd-sdma+    +sd-rd-buf+)
  (emit-mmio-w32 24 +sd-blksize+ (logior (ash 1 16) 512))
  (emit-mmio-w32 24 +sd-arg+     0)
  (emit-mmio-w32 24 +sd-cmd+     #x113A0013) ; CMD17 | DATA | R1 | DMA | BCNT | RD
  (emit-mmio-w32 24 +sd-intsts+  #x00000003) ; W1C CMD_COMPLETE | XFER_COMPLETE
  ;; Capture first readback word for sanity
  (emit-imm32 25 +sd-rd-buf+)
  (emit (a64-ldrw 2 25 #x00))
  (emit (a64-strw 2 20 #x20))          ; [shared+20] = rd_buf[0]

  ;; 3) RTC Alarm 0: SEC_ALARM0 = 2, INTR_MASK = 1, signal ready and spin on IRQ count
  (emit-imm32 26 +rtc+)
  (emit-mmio-w32 26 +rtc-alarm0+ 2)
  (emit-mmio-w32 26 +rtc-imask+  1)
  (emit-mmio-w32 20 #x28 1)            ; [shared+28] = ready for host (soc-advance 2000000)
  (emit (a64-ldrw 2 20 #x14))
  (emit (a64-cbz 2 -1))
  ;; Capture post-W1C RTC INTR_STATUS
  (emit (a64-ldrw 2 26 +rtc-istat+))
  (emit (a64-strw 2 20 #x18))          ; [shared+18] = 0

  ;; 4) Completion marker and halt
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 20 #x00))          ; [shared+00] = +done-mark+
  (emit +insn-wfi+))

(defun sd-buffers-match-p ()
  (let ((i 0)
        (ok t))
    (declare (type u32 i))
    (loop while (and ok (< i 128)) do
      (let ((w (dev-dma-read32 (+ +sd-wr-buf+ (* i 4))))
            (r (dev-dma-read32 (+ +sd-rd-buf+ (* i 4)))))
        (declare (type u32 w r))
        (unless (= w r) (setq ok nil)))
      (setq i (+ i 1)))
    ok))

(defun test-sdmmc-uart-rtc-irq ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  ;; Fill SD write buffer (512 bytes) with deterministic pattern, zero read buffer
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i 128) do
      (dev-dma-write32 (+ +sd-wr-buf+ (* i 4)) (logior #x51D00000 i))
      (dev-dma-write32 (+ +sd-rd-buf+ (* i 4)) 0)
      (setq i (+ i 1))))

  (attach-synthetic-emmc)
  (emit-el3-entry)
  (emit-el1-vectors)
  (emit-el1-code)

  ;; Power on Core 0 at +tzram+ (Secure EL3)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Run Core 0 through UART-A loopback and SDMMC4 CMD24/CMD17 until RTC ready [shared+28] == 1
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 500) (= (r32 (+ +shared+ #x28)) 0)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  ;; Advance SoC time by 2 seconds to trigger RTC SEC_ALARM0 (SPI 2 / INTID 34)
  (soc-advance 2000000)

  ;; Run Core 0 through RTC Alarm IRQ handler until completion marker
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 500) (/= (r32 +shared+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  (check "completion marker set with zero unexpected EL1 faults"
         (list (r32 +shared+) (r32 (+ +shared+ #x04)))
         (list +done-mark+ 0))

  (check "UART-A loopback echoed 0x5A with LSR 0x61"
         (list (r32 (+ +shared+ #x08)) (r32 (+ +shared+ #x0C)))
         '(#x61 #x5A))

  (check "SDMMC4 CMD24/CMD17 512-byte DMA roundtrip matched"
         (list (sd-buffers-match-p) (r32 (+ +shared+ #x20)))
         '(t #x51D00000))

  (check "RTC Alarm 0 fired SPI 2 (INTID 34) after 2s and cleared"
         (list (r32 (+ +shared+ #x10))
               (r32 (+ +shared+ #x14))
               (r32 (+ +shared+ #x18))
               (gic-irq sys.nx.soc::*gic* 0))
         '(34 1 0 0))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-sdmmc-uart-rtc-irq)
(format t "nx_ccplex_sdmmc_uart_rtc_irq: all passed~%")
