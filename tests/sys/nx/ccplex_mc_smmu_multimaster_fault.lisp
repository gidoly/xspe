;;;; ccplex_mc_smmu_multimaster_fault.lisp - Slice 110 Multi-Master MC SMMU Fault
;;;; Isolation & Recovery across live CCPLEX Core 0 EL3 -> NS EL1h, Host1x CDMA
;;;; (MC_SMMU_HC_ASID #x250, ASID 1), SDMMC4 (MC_SMMU_SDMMC4A_ASID #xAA0, ASID 2),
;;;; and ADSP/APE (MC_SMMU_APE_ASID #xAB8, ASID 3):
;;;;   1. Multi-ASID isolation: all three masters map the identical IOVA #x20000000
;;;;      to distinct physical pages (#x80210000 / #x80220000 / #x80230000) with zero
;;;;      cross-ASID aliasing.
;;;;   2. Controlled per-ASID fault #1 (Host1x CDMA, ASID 1) on unmapped IOVA
;;;;      #x20001000: live NS EL1h handles GIC-400 Group 1 SPI 77 (INTID 109),
;;;;      records MC_INTSTATUS/MC_ERR_STATUS/MC_ERR_ADR, demand-maps PT1[1] only,
;;;;      flushes MC_SMMU_TLB_FLUSH, W1C-clears MC_INTSTATUS, EOIRs; re-kick recovers
;;;;      Host1x CDMA and increments syncpt 1.
;;;;   3. Controlled per-ASID fault #2 (SDMMC4, ASID 2) on the same IOVA #x20001000
;;;;      (now mapped in ASID 1, still unmapped in ASID 2): live NS EL1h services
;;;;      INTID 109, maps PT2[1] only, flushes TLB, clears MC_INTSTATUS; retry
;;;;      recovers SDMMC4 translation to PA #x80221000.
;;;;   4. Controlled per-ASID fault #3 (ADSP/APE, ASID 3) on the same IOVA #x20001000
;;;;      (now mapped in ASID 1 & ASID 2, still unmapped in ASID 3): ADSP write is
;;;;      dropped, live NS EL1h services INTID 109, maps PT3[1] only, flushes TLB,
;;;;      clears MC_INTSTATUS; retry writes/reads PA #x80231000 cleanly.
;;;;   5. Verifies *soc-unmapped* == 0, tmc-tlb-flushes == 3, LIC bank 2 bit 13 == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

;; ADSP bus hooks (same pattern as ccplex_adsp_smmu_irq_edge.lisp)
(defun isa.a32:arm-bus-read8 (a) (declare (type u32 a)) (sys.nx.adsp:adsp-read-any a 1))
(defun isa.a32:arm-bus-read16 (a) (declare (type u32 a)) (sys.nx.adsp:adsp-read-any a 2))
(defun isa.a32:arm-bus-read32 (a) (declare (type u32 a)) (sys.nx.adsp:adsp-read-any a 4))
(defun isa.a32:arm-bus-read64 (a)
  (declare (type u32 a))
  (logior (sys.nx.adsp:adsp-read-any a 4)
          (ash (sys.nx.adsp:adsp-read-any (wrap 32 (+ a 4)) 4) 32)))
(defun isa.a32:arm-bus-write8 (a v) (declare (type u32 a) (type u8 v)) (sys.nx.adsp:adsp-write-any a 1 v) nil)
(defun isa.a32:arm-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (sys.nx.adsp:adsp-write-any a 2 v) nil)
(defun isa.a32:arm-bus-write32 (a v) (declare (type u32 a v)) (sys.nx.adsp:adsp-write-any a 4 v) nil)
(defun isa.a32:arm-bus-write64 (a v)
  (declare (type u32 a) (type u64 v))
  (sys.nx.adsp:adsp-write-any a 4 (ldb (byte 32 0) v))
  (sys.nx.adsp:adsp-write-any (wrap 32 (+ a 4)) 4 (ldb (byte 32 32) v))
  nil)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+     #xFFFFFFFF)
(defconstant +host1x+  #x50000000)
(defconstant +gicd+    #x50041000)
(defconstant +gicc+    #x50042000)
(defconstant +lic+     #x60004000)
(defconstant +car+     #x60006000)
(defconstant +flow+    #x60007000)
(defconstant +sb+      #x6000C000)
(defconstant +pmc+     #x7000E400)
(defconstant +mc+      #x70019000)
(defconstant +tzram+   #x7C010000)

;; Host1x ch0 CDMA & syncpt registers (UNVERIFIED live boot)
(defconstant +h1x-dmastart+ #x0014)
(defconstant +h1x-dmaput+   #x0018)
(defconstant +h1x-dmaget+   #x001C)
(defconstant +h1x-dmaend+   #x0020)
(defconstant +h1x-dmactrl+  #x0024)
(defconstant +h1x-syncpt1+  #x3084)

;; MC SMMU registers (UNVERIFIED live boot)
(defconstant +mc-intstatus+     #x000)
(defconstant +mc-intmask+       #x004)
(defconstant +mc-err-status+    #x008)
(defconstant +mc-err-adr+       #x00C)
(defconstant +mc-smmu-config+   #x010)
(defconstant +mc-smmu-ptb-asid+ #x01C)
(defconstant +mc-smmu-ptb-data+ #x020)
(defconstant +mc-smmu-tlb-fl+   #x030)
(defconstant +mc-hc-asid+       #x250)
(defconstant +mc-sdmmc4-asid+   #xAA0)
(defconstant +mc-ape-asid+      #xAB8)

;; DRAM layout
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

;; SMMU page tables: 3 completely independent ASIDs (1=Host1x, 2=SDMMC4, 3=ADSP)
(defconstant +pd1+ #x80100000)
(defconstant +pt1+ #x80101000)
(defconstant +pd2+ #x80102000)
(defconstant +pt2+ #x80103000)
(defconstant +pd3+ #x80104000)
(defconstant +pt3+ #x80105000)

;; Distinct physical pages mapped at the SAME IOVAs across ASIDs 1/2/3
(defconstant +iova-iso+   #x20000000) ; mapped in all 3 ASIDs from the start
(defconstant +iova-fault+ #x20001000) ; initially unmapped in all 3 ASIDs
(defconstant +pa-hc-0+    #x80210000)
(defconstant +pa-hc-1+    #x80211000)
(defconstant +pa-sd-0+    #x80220000)
(defconstant +pa-sd-1+    #x80221000)
(defconstant +pa-ape-0+   #x80230000)
(defconstant +pa-ape-1+   #x80231000)

;; PTE values (R=1, W=1, NS=1 -> top nibble 0xE)
(defconstant +pte-hc-1+  (logior #xE0000000 (ash +pa-hc-1+  -12)))
(defconstant +pte-sd-1+  (logior #xE0000000 (ash +pa-sd-1+  -12)))
(defconstant +pte-ape-1+ (logior #xE0000000 (ash +pa-ape-1+ -12)))

(defconstant +done-mark+ #xC1100D0E)
(defconstant +ape-magic+ #xAD50C0DE)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))
(defun r32-mmio (pa)   (soc-read32 pa))

;; --- Minimal AArch64 encoders ----------------------------------------------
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
(defun a64-addx-imm (rd rn imm12)
  (logior #x91000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-addx-x (rd rn rm)
  (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lslw-4 (rd rn)
  ;; LSL Wd, Wn, #4 == UBFM Wd, Wn, #28, #27
  (logior #x531C6C00 (ash rn 5) rd))
(defun a64-cmpw-imm (rn imm12)
  (logior #x7100001F (ash (logand imm12 #xFFF) 10) (ash rn 5)))
(defun a64-b (off-words)
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-beq (off-words)
  (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-bne (off-words)
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-mov-sp (rn)       (logior #x91000000 (ash rn 5) 31))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt) (logior #xD518C000 rt))

(defconstant +insn-dsb-sy+  #xD5033F9F)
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
  ;; Secure EL3 GIC-400 setup: bank-0 IGROUPR0 + SPI 77 (INTID 109 = bank 3 bit 13)
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x080 #xFFFFFFFF) ; IGROUPR0 (banked per CPU) -> Group 1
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
  ;; Vector slot at VBAR_EL1+0x280 is only 0x80 bytes: branch out to +0x800.
  (emit-at (+ +vbar-base+ #x280) t)
  (emit (a64-b (ash (- #x800 #x280) -2)))
  ;; Full demand-mapping recovery handler at VBAR_EL1+0x800 (uses x9..x18 only)
  (emit-at (+ +vbar-base+ #x800) t)
  (emit-imm32 9 +gicc+)
  (emit (a64-ldrw 10 9 #x0C))             ; w10 = GICC_IAR (INTID)
  (emit-imm32 11 +shared+)
  (emit (a64-ldrw 12 11 #x00))            ; w12 = irq-count (0, 1, 2)
  ;; Record pointer x15 = shared + 4 + (w12 << 4)
  (emit (a64-lslw-4 13 12))
  (emit (a64-addx-x 15 11 13))
  (emit (a64-addx-imm 15 15 4))
  (emit-imm32 14 +mc+)
  (emit (a64-strw 10 15 #x00))            ; [rec+0] = INTID
  (emit (a64-ldrw 16 14 +mc-intstatus+))
  (emit (a64-strw 16 15 #x04))            ; [rec+4] = MC_INTSTATUS
  (emit (a64-ldrw 16 14 +mc-err-status+))
  (emit (a64-strw 16 15 #x08))            ; [rec+8] = MC_ERR_STATUS
  (emit (a64-ldrw 16 14 +mc-err-adr+))
  (emit (a64-strw 16 15 #x0C))            ; [rec+C] = MC_ERR_ADR
  ;; Select which ASID's missing PTE[1] to populate:
  ;;   0 -> ASID 1 (Host1x CDMA, +pt1+ + 4 <- +pte-hc-1+)
  ;;   1 -> ASID 2 (SDMMC4,      +pt2+ + 4 <- +pte-sd-1+)
  ;;   2 -> ASID 3 (ADSP/APE,    +pt3+ + 4 <- +pte-ape-1+)
  (emit (a64-cmpw-imm 12 0))
  (let ((b0 *emit-pc*)) (emit +insn-nop+)
    (emit (a64-cmpw-imm 12 1))
    (let ((b1 *emit-pc*)) (emit +insn-nop+)
      ;; else: ASID 3 (ADSP)
      (emit-imm32 16 (+ +pt3+ 4))
      (emit-imm32 17 +pte-ape-1+)
      (let ((j-end0 *emit-pc*)) (emit +insn-nop+)
        ;; case 0: ASID 1 (Host1x)
        (let ((lbl0 *emit-pc*))
          (emit-imm32 16 (+ +pt1+ 4))
          (emit-imm32 17 +pte-hc-1+)
          (let ((j-end1 *emit-pc*)) (emit +insn-nop+)
            ;; case 1: ASID 2 (SDMMC4)
            (let ((lbl1 *emit-pc*))
              (emit-imm32 16 (+ +pt2+ 4))
              (emit-imm32 17 +pte-sd-1+)
              (let ((lbl-map *emit-pc*))
                ;; Patch branches
                (dev-dma-write32 b0     (a64-beq (ash (- lbl0 b0) -2)))
                (dev-dma-write32 b1     (a64-beq (ash (- lbl1 b1) -2)))
                (dev-dma-write32 j-end0 (a64-b   (ash (- lbl-map j-end0) -2)))
                (dev-dma-write32 j-end1 (a64-b   (ash (- lbl-map j-end1) -2)))
                ;; Commit PTE, flush SMMU TLB, W1C MC_INTSTATUS, bump irq-count, EOIR
                (emit (a64-strw 17 16 #x00))
                (emit +insn-dsb-sy+)
                (emit (a64-strw 18 14 +mc-smmu-tlb-fl+)) ; TLB flush (value ignored)
                (emit-imm32 18 #x00000400)
                (emit (a64-strw 18 14 +mc-intstatus+))   ; W1C bit 10
                (emit (a64-addw-imm 12 12 1))
                (emit (a64-strw 12 11 #x00))             ; irq-count++
                (emit (a64-strw 10 9 #x10))              ; GICC_EOIR <- INTID
                (emit +insn-eret+)))))))))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  (emit-imm32 20 +sp-base+)
  (emit (a64-mov-sp 20))
  (emit-imm32 20 +vbar-base+)
  (emit (a64-msr-vbar-el1 20))
  (emit +insn-isb+)
  (emit +insn-daifclr+)                   ; unmask IRQ at NS EL1h
  ;; Round 1 (live from NS EL1h): kick Host1x CDMA at unmapped IOVA #x20001000
  ;; -> triggers MC fault SPI 77 (INTID 109) -> IRQ handler maps PT1[1] -> PA #x80211000
  (emit-imm32 21 +host1x+)
  (emit-imm32 22 +iova-fault+)
  (emit-imm32 23 (+ +iova-fault+ 4))
  (emit-imm32 24 (+ +iova-fault+ #x10))
  (emit-imm32 25 1)
  (emit (a64-strw 25 21 +h1x-dmactrl+))   ; pause CDMA while reprogramming
  (emit (a64-strw 22 21 +h1x-dmastart+))
  (emit (a64-strw 24 21 +h1x-dmaend+))
  (emit (a64-strw 22 21 +h1x-dmaget+))
  (emit (a64-strw 23 21 +h1x-dmaput+))
  (emit-imm32 25 0)
  (emit (a64-strw 25 21 +h1x-dmactrl+))   ; kick -> faults on unmapped PT1[1]
  ;; Wait until IRQ handler #1 has mapped PT1[1] and bumped irq-count to 1
  (emit-imm32 26 +shared+)
  (let ((wait1 *emit-pc*))
    (emit (a64-ldrw 27 26 #x00))
    (emit (a64-cmpw-imm 27 1))
    (emit (a64-bne (ash (- wait1 *emit-pc*) -2))))
  ;; Re-kick Host1x CDMA -> recovers cleanly and executes IMM INCR_SYNCPT 1
  (emit (a64-strw 23 21 +h1x-dmaput+))
  ;; Wait for Rounds 2 & 3 (SDMMC4 & ADSP faults) to be serviced by our IRQ handler
  (let ((wait3 *emit-pc*))
    (emit (a64-ldrw 27 26 #x00))
    (emit (a64-cmpw-imm 27 3))
    (emit (a64-bne (ash (- wait3 *emit-pc*) -2))))
  ;; Signal completion
  (emit-imm32 28 +done-mark+)
  (emit (a64-strw 28 26 #x40))
  (let ((halt *emit-pc*))
    (emit (a64-b (ash (- halt *emit-pc*) -2)))))

(defun setup-smmu-3asid ()
  ;; Zero page directories/tables
  (dotimes (i 1024)
    (dev-dma-write32 (+ +pd1+ (* 4 i)) 0)
    (dev-dma-write32 (+ +pt1+ (* 4 i)) 0)
    (dev-dma-write32 (+ +pd2+ (* 4 i)) 0)
    (dev-dma-write32 (+ +pt2+ (* 4 i)) 0)
    (dev-dma-write32 (+ +pd3+ (* 4 i)) 0)
    (dev-dma-write32 (+ +pt3+ (* 4 i)) 0))
  ;; PDE index 128 covers IOVA #x20000000..#x203FFFFF; bit 28 = table, bits 31:29 = RW+NS (0xF)
  (dev-dma-write32 (+ +pd1+ (* 4 128)) (logior #xF0000000 (ash +pt1+ -12)))
  (dev-dma-write32 (+ +pd2+ (* 4 128)) (logior #xF0000000 (ash +pt2+ -12)))
  (dev-dma-write32 (+ +pd3+ (* 4 128)) (logior #xF0000000 (ash +pt3+ -12)))
  ;; PTE[0] (IOVA #x20000000) maps to 3 DISTINCT physical pages across ASID 1/2/3
  (dev-dma-write32 +pt1+ (logior #xE0000000 (ash +pa-hc-0+  -12)))
  (dev-dma-write32 +pt2+ (logior #xE0000000 (ash +pa-sd-0+  -12)))
  (dev-dma-write32 +pt3+ (logior #xE0000000 (ash +pa-ape-0+ -12)))
  ;; PTE[1] (IOVA #x20001000) intentionally LEFT 0 (unmapped) in all 3 ASIDs
  ;; Program MC_SMMU_PTB_ASID / PTB_DATA for ASID 1, 2, 3
  (w32-mmio (+ +mc+ +mc-smmu-ptb-asid+) 1)
  (w32-mmio (+ +mc+ +mc-smmu-ptb-data+) (logior #xE0000000 (ash +pd1+ -12)))
  (w32-mmio (+ +mc+ +mc-smmu-ptb-asid+) 2)
  (w32-mmio (+ +mc+ +mc-smmu-ptb-data+) (logior #xE0000000 (ash +pd2+ -12)))
  (w32-mmio (+ +mc+ +mc-smmu-ptb-asid+) 3)
  (w32-mmio (+ +mc+ +mc-smmu-ptb-data+) (logior #xE0000000 (ash +pd3+ -12)))
  ;; Enable per-client SMMU translation
  (w32-mmio (+ +mc+ +mc-hc-asid+)     #x80000001)
  (w32-mmio (+ +mc+ +mc-sdmmc4-asid+) #x80000002)
  (w32-mmio (+ +mc+ +mc-ape-asid+)    #x80000003)
  ;; Enable MC SMMU globally and unmask MC_INT_INVALID_SMMU_PAGE (bit 10)
  (w32-mmio (+ +mc+ +mc-smmu-config+) 1)
  (w32-mmio (+ +mc+ +mc-intmask+)     #x00000400))

(defun power-on-core0 ()
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29))))

(defun main ()
  (soc-reset)
  (ccplex-reset)
  (sys.nx.adsp:adsp-power-reset)
  (setup-smmu-3asid)
  ;; Clear target PAs and stage Host1x CDMA IMM INCR_SYNCPT 1 at PA #x80211000
  (dev-dma-write32 +pa-hc-0+  #x11111111)
  (dev-dma-write32 +pa-sd-0+  #x22222222)
  (dev-dma-write32 +pa-ape-0+ #x33333333)
  (dev-dma-write32 +pa-hc-1+  #x40000001) ; IMM INCR_SYNCPT 1
  (dev-dma-write32 +pa-sd-1+  #x5D440001)
  (dev-dma-write32 +pa-ape-1+ 0)
  ;; 1. Verify valid multi-ASID isolation at the SAME IOVA #x20000000
  (let ((pa-hc  (sys.nx.soc::tmc-translate-checked sys.nx.soc::*mc* +mc-hc-asid+ +iova-iso+ 1))
        (pa-sd  (sys.nx.soc::sdhci-iova sys.nx.soc::*sdmmc4* +iova-iso+))
        (v-ape  (sys.nx.adsp:adsp-read-any +iova-iso+ 4)))
    (check "multi-ASID isolation on shared IOVA 0x20000000"
           (list pa-hc pa-sd v-ape)
           (list +pa-hc-0+ +pa-sd-0+ #x33333333)))
  ;; Boot CCPLEX Core 0 EL3 -> NS EL1h; Round 1 (Host1x CDMA fault + recovery) runs live
  (emit-el3-stub)
  (emit-vbar-irq-handler)
  (emit-el1-program)
  (power-on-core0)
  (let ((s 0))
    (loop while (and (< s 2000) (< (dev-dma-read32 +shared+) 1)) do
      (ccplex-step)
      (setq s (+ s 1))))
  ;; Let NS EL1h re-kick Host1x CDMA and reach its wait3 loop
  (dotimes (i 20) (declare (ignore i)) (ccplex-step))
  (check "Round 1 Host1x CDMA ASID 1 fault + recovery"
         (list (dev-dma-read32 (+ +shared+ #x04))
               (dev-dma-read32 (+ +shared+ #x08))
               (dev-dma-read32 (+ +shared+ #x0C))
               (dev-dma-read32 (+ +shared+ #x10))
               (r32-mmio (+ +host1x+ +h1x-syncpt1+))
               (r32-mmio (+ +host1x+ +h1x-dmaget+)))
         '(109 #x400 #x60000050 #x20001000 1 #x20001004))
  ;; 2. Round 2: SDMMC4 (ASID 2) faults on #x20001000 even though ASID 1 is now mapped
  (let ((f-sd (sys.nx.soc::sdhci-iova sys.nx.soc::*sdmmc4* +iova-fault+)))
    (declare (ignore f-sd))
    (let ((s 0))
      (loop while (and (< s 1000) (< (dev-dma-read32 +shared+) 2)) do
        (ccplex-step)
        (setq s (+ s 1))))
    (let ((r-sd (sys.nx.soc::sdhci-iova sys.nx.soc::*sdmmc4* +iova-fault+)))
      (check "Round 2 SDMMC4 ASID 2 fault + recovery"
             (list (dev-dma-read32 (+ +shared+ #x14))
                   (dev-dma-read32 (+ +shared+ #x18))
                   (dev-dma-read32 (+ +shared+ #x1C))
                   (dev-dma-read32 (+ +shared+ #x20))
                   r-sd
                   (dev-dma-read32 r-sd))
             (list 109 #x400 #x600000A0 #x20001000 +pa-sd-1+ #x5D440001))))
  ;; 3. Round 3: ADSP/APE (ASID 3) write faults on #x20001000 (drops write), recovers cleanly
  (sys.nx.adsp:adsp-write-any +iova-fault+ 4 +ape-magic+)
  (let ((dropped (dev-dma-read32 +pa-ape-1+)))
    (let ((s 0))
      (loop while (and (< s 1000) (/= (dev-dma-read32 (+ +shared+ #x40)) +done-mark+)) do
        (ccplex-step)
        (setq s (+ s 1))))
    (sys.nx.adsp:adsp-write-any +iova-fault+ 4 +ape-magic+)
    (let ((rd-ape (sys.nx.adsp:adsp-read-any +iova-fault+ 4)))
      (check "Round 3 ADSP APE ASID 3 write fault + recovery"
             (list dropped
                   (dev-dma-read32 (+ +shared+ #x24))
                   (dev-dma-read32 (+ +shared+ #x28))
                   (dev-dma-read32 (+ +shared+ #x2C))
                   (dev-dma-read32 (+ +shared+ #x30))
                   rd-ape
                   (dev-dma-read32 +pa-ape-1+))
             (list 0 109 #x400 #x600100B8 #x20001000 +ape-magic+ +ape-magic+))))
  ;; Final global invariants
  (check "completion marker, TLB flushes, IRQ count, LIC clear, unmapped == 0"
         (list (dev-dma-read32 (+ +shared+ #x40))
               (dev-dma-read32 +shared+)
               (dev.soc.tegra::tmc-tlb-flushes sys.nx.soc::*mc*)
               (r32-mmio (+ +mc+ +mc-intstatus+))
               (logbitp 13 (r32-mmio (+ +lic+ #x210)))
               sys.nx.soc::*soc-unmapped*)
         (list +done-mark+ 3 3 0 nil 0))
  (format t "nx_ccplex_mc_smmu_multimaster_fault: all passed~%"))

(main)
