;;;; ccplex_sdmmc_se_smmu_irq_edge.lisp - T210 SDMMC1 (MC_SMMU_SDMMC1A_ASID #xA94)
;;;; and SE (MC_SMMU_SE_ASID #xABC) checked SMMU translation via tmc-translate-checked,
;;;; bypass/passthrough modes, immediate mc-sync-irq propagation into LIC bank 2 bit 13,
;;;; and live CCPLEX Core 0 EL3 -> NS EL1h GIC-400 Group 1 delivery of MC SMMU fault IRQ
;;;; (SPI 77 = INTID 109).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+   #xFFFFFFFF)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)
(defconstant +lic+   #x60004000)
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +mc+    #x70019000)
(defconstant +tzram+ #x7C010000)

;; DRAM layout (4 GiB: #x80000000..#x17FFFFFFF)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +sd-pd+     #x80040000)
(defconstant +sd-pt+     #x80041000)
(defconstant +se-pd+     #x80042000)
(defconstant +se-pt+     #x80043000)
(defconstant +pa-sd-map+ #x80060000)
(defconstant +pa-se-map+ #x80078000)

;; IOVA layout
(defconstant +iova-sd-map+   #x30000000)
(defconstant +iova-sd-unmap+ #x30001000)
(defconstant +iova-se-iram+  #x40010000)
(defconstant +iova-se-map+   #x80070000)
(defconstant +iova-se-unmap+ #x80071000)

;; MC offsets
(defconstant +mc-intstatus+         #x000)
(defconstant +mc-intmask+           #x004)
(defconstant +mc-err-status+        #x008)
(defconstant +mc-err-adr+           #x00C)
(defconstant +mc-smmu-config+       #x010)
(defconstant +mc-smmu-ptb-asid+     #x01C)
(defconstant +mc-smmu-ptb-data+     #x020)
(defconstant +mc-smmu-sdmmc1a-asid+ #xA94)
(defconstant +mc-smmu-se-asid+      #xABC)

;; GIC-400 MC fault IRQ (SPI 77 = INTID 109, LIC bank 2 bit 13; UNVERIFIED live boot)
(defconstant +irq-mc+    109)
(defconstant +done-mark+ #xBEEF0096)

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
  ;; INTID 109 (MC fault, SPI 77) = bank 3 bit 13 (#x2000).
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x08C #x00002000) ; IGROUPR3: INTID 109 -> Group 1
  (emit-mmio-w32 +gicd+ #x10C #x00002000) ; ISENABLER3: INTID 109
  (emit-mmio-w32 +gicd+ #x86C #x00000100) ; ITARGETSR27: INTID 109 -> CPU 0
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
  ;; Store INTID at +shared+ + #x100, increment count at +shared+ + #xF0
  (emit-imm32 11 +shared+)
  (emit (a64-strw 10 11 #x100))
  (emit (a64-ldrw 12 11 #xF0))
  (emit (a64-addw-imm 12 12 1))
  (emit (a64-strw 12 11 #xF0))
  ;; Capture MC_INTSTATUS (+00h) and W1C bit 10 (#x400)
  (emit-imm32 12 +mc+)
  (emit (a64-ldrw 13 12 +mc-intstatus+))
  (emit (a64-strw 13 11 #x20))
  (emit-imm32 14 #x00000400)
  (emit (a64-strw 14 12 +mc-intstatus+))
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
  ;; Unmask IRQ in NS EL1h (takes pending MC SMMU fault IRQ 109 immediately)
  (emit +insn-daifclr+)
  ;; Wait until IRQ 1 (INTID 109) has arrived
  (emit-imm32 3 +shared+)
  (emit (a64-ldrw 4 3 #xF0))
  (emit (a64-cmpw-imm 4 1))
  (emit (a64-bne -2))
  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit +insn-nop+))

(defun setup-smmu-tables ()
  ;; ASID 6 (SDMMC1A): map +iova-sd-map+ -> +pa-sd-map+, leave +iova-sd-unmap+ unmapped
  (dev-dma-write32 (+ +sd-pd+ (* 4 (ldb (byte 10 22) +iova-sd-map+)))
                   (logior #xF0000000 (ash +sd-pt+ -12))) ; R/W/NS/TABLE
  (dev-dma-write32 (+ +sd-pt+ (* 4 (ldb (byte 10 12) +iova-sd-map+)))
                   (logior #xE0000000 (ash +pa-sd-map+ -12))) ; RW
  (dev-dma-write32 (+ +sd-pt+ (* 4 (ldb (byte 10 12) +iova-sd-unmap+))) 0)
  (w32-mmio (+ +mc+ +mc-smmu-ptb-asid+) 6)
  (w32-mmio (+ +mc+ +mc-smmu-ptb-data+) (logior #xE0000000 (ash +sd-pd+ -12)))

  ;; ASID 7 (SE): map +iova-se-map+ -> +pa-se-map+, leave +iova-se-unmap+ unmapped
  (dev-dma-write32 (+ +se-pd+ (* 4 (ldb (byte 10 22) +iova-se-map+)))
                   (logior #xF0000000 (ash +se-pt+ -12))) ; R/W/NS/TABLE
  (dev-dma-write32 (+ +se-pt+ (* 4 (ldb (byte 10 12) +iova-se-map+)))
                   (logior #xE0000000 (ash +pa-se-map+ -12))) ; RW
  (dev-dma-write32 (+ +se-pt+ (* 4 (ldb (byte 10 12) +iova-se-unmap+))) 0)
  (w32-mmio (+ +mc+ +mc-smmu-ptb-asid+) 7)
  (w32-mmio (+ +mc+ +mc-smmu-ptb-data+) (logior #xE0000000 (ash +se-pd+ -12)))

  ;; Enable MC SMMU fault IRQ (bit 10)
  (w32-mmio (+ +mc+ +mc-intmask+) #x400))

(defun run-sdmmc-and-se-smmu-checks ()
  ;; 1. SDMMC1 bypass with SMMU_CONFIG=0
  (w32-mmio (+ +mc+ +mc-smmu-config+) 0)
  (w32-mmio (+ +mc+ +mc-smmu-sdmmc1a-asid+) 6)
  (let ((b0 (dev.storage.sdhci:sdhci-iova *sdmmc1* +iova-sd-map+)))
    ;; 2. SDMMC1 bypass with SMMU_CONFIG=1 but SDMMC1A_ASID bit 31=0
    (setup-smmu-tables)
    (w32-mmio (+ +mc+ +mc-smmu-config+) 1)
    (w32-mmio (+ +mc+ +mc-smmu-sdmmc1a-asid+) 6)
    (let ((b1 (dev.storage.sdhci:sdhci-iova *sdmmc1* +iova-sd-map+))
          (lic0 (logbitp 13 (r32-mmio (+ +lic+ #x210)))))
      (check "SDMMC1 SMMU bypass when SMMU or ASID disabled"
             (list b0 b1 lic0)
             (list +iova-sd-map+ +iova-sd-map+ nil))))
  ;; 3. SDMMC1 enabled translation + unmapped fault IRQ edge
  (w32-mmio (+ +mc+ +mc-smmu-sdmmc1a-asid+) #x80000006)
  (let* ((sd-ok  (dev.storage.sdhci:sdhci-iova *sdmmc1* +iova-sd-map+))
         (sd-flt (dev.storage.sdhci:sdhci-iova *sdmmc1* +iova-sd-unmap+))
         (sd-adr (r32-mmio (+ +mc+ +mc-err-adr+)))
         (sd-sts (r32-mmio (+ +mc+ +mc-err-status+)))
         (sd-int (r32-mmio (+ +mc+ +mc-intstatus+)))
         (sd-lic (logbitp 13 (r32-mmio (+ +lic+ #x210)))))
    (w32-mmio (+ +mc+ +mc-intstatus+) #x400)
    (let ((clr-lic (logbitp 13 (r32-mmio (+ +lic+ #x210)))))
      (check "SDMMC1 SMMU translation and unmapped fault IRQ"
             (list sd-ok sd-flt sd-adr sd-sts sd-int sd-lic clr-lic)
             (list +pa-sd-map+ +iova-sd-unmap+ +iova-sd-unmap+ #x60000060 #x400 t nil))))
  ;; 4. SE sub-DRAM passthrough + DRAM translation + unmapped fault IRQ edge
  (w32-mmio (+ +mc+ +mc-smmu-se-asid+) #x80000007)
  (let* ((se-iram (dev.soc.tegra:tse-iova *se* +iova-se-iram+))
         (se-ok   (dev.soc.tegra:tse-iova *se* +iova-se-map+))
         (se-flt  (dev.soc.tegra:tse-iova *se* +iova-se-unmap+))
         (se-adr  (r32-mmio (+ +mc+ +mc-err-adr+)))
         (se-sts  (r32-mmio (+ +mc+ +mc-err-status+)))
         (se-int  (r32-mmio (+ +mc+ +mc-intstatus+)))
         (se-lic  (logbitp 13 (r32-mmio (+ +lic+ #x210)))))
    (w32-mmio (+ +mc+ +mc-intstatus+) #x400)
    (let ((clr-lic (logbitp 13 (r32-mmio (+ +lic+ #x210)))))
      (check "SE SMMU IRAM passthrough, translation and unmapped fault IRQ"
             (list se-iram se-ok se-flt se-adr se-sts se-int se-lic clr-lic)
             (list +iova-se-iram+ +pa-se-map+ +iova-se-unmap+ +iova-se-unmap+ #x600000BC #x400 t nil)))))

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
  (run-sdmmc-and-se-smmu-checks)
  ;; Trigger a live SDMMC1 SMMU fault IRQ to be delivered to CCPLEX Core 0 NS EL1h
  (dev.storage.sdhci:sdhci-iova *sdmmc1* +iova-sd-unmap+)
  (emit-el3-stub)
  (emit-vbar-irq-handler)
  (emit-el1-program)
  (power-on-core0)
  (let ((steps 0))
    (loop while (and (< steps 4000) (/= (dev-dma-read32 +shared+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))
  (check "completion marker" (dev-dma-read32 +shared+) +done-mark+)
  (check "GIC-400 Group 1 delivery of SDMMC1 MC SMMU fault (109)"
         (list (dev-dma-read32 (+ +shared+ #xF0))
               (dev-dma-read32 (+ +shared+ #x100))
               (dev-dma-read32 (+ +shared+ #x20))
               (r32-mmio (+ +mc+ +mc-intstatus+))
               (logbitp 13 (r32-mmio (+ +lic+ #x210))))
         '(1 109 #x400 0 nil))
  (format t "nx_ccplex_sdmmc_se_smmu_irq_edge: all passed~%"))

(main)
