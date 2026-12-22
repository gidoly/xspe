;;;; ccplex_gm20b_host1x_dc_timer.lisp - Slice 99 coupled end-to-end T210
;;;; graphics/display/CDMA/SMMU/timer LLE test on CCPLEX Core 0 (EL3 -> NS EL1h):
;;;;   1. GM20B BAR0 identity (NV_PMC_BOOT_0 = 0x12B000A1), GPCPLL lock bit 17,
;;;;      PTOP read-only topology, PMU Falcon HLE STARTCPU.
;;;;   2. GM20B BAR1 virtual-mode 2-level GMMU walk through MC SMMU GPUB_ASID
;;;;      (0xAAC, ASID 3): live NS EL1h write/read of 0xCAFEBABE at BAR1+0
;;;;      verified at DRAM PA 0x80063000.
;;;;   3. Host1x ch0 CDMA pushbuffer fetch through MC SMMU HC_ASID (0x250, ASID 1)
;;;;      executing IMM INCR_SYNCPT(0) -> syncpt 0 = 1 -> GIC SPI 65 (INTID 97).
;;;;   4. DC-A & DC-B continuous mode VSYNC syncpt (1 and 2) driven by
;;;;      soc-advance -> syncpt 1 = 1, syncpt 2 = 1 -> DC-A SPI 73 (INTID 105)
;;;;      and DC-B SPI 74 (INTID 106).
;;;;   5. GM20B INT_GPU (NV_PMC_INTR_0 / EN_SET_0) -> SPI 157 (INTID 189).
;;;;   6. AArch64 Generic Timers CNTV_CTL_EL0 (PPI 27) and CNTP_CTL_EL0 (PPI 30)
;;;;      driven by SysCtr0 -> live NS EL1h VBAR_EL1+0x280 IRQ delivery.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-gm20b-host1x-dc-timer
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-gm20b-host1x-dc-timer)

(defconstant +all+ #xFFFFFFFF)

;; SoC MMIO bases
(defconstant +host1x+     #x50000000)
(defconstant +gicd+       #x50041000)
(defconstant +gicc+       #x50042000)
(defconstant +dca+        #x54200000)
(defconstant +dcb+        #x54240000)
;; +gm20b-bar0+ (#x57000000) is inherited from :dev.soc.tegra
(defconstant +gm20b-bar1+ #x58000000)
(defconstant +car+        #x60006000)
(defconstant +flow+       #x60007000)
(defconstant +sb+         #x6000C000)
(defconstant +pmc+        #x7000E400)
(defconstant +mc+         #x70019000)
(defconstant +tzram+      #x7C010000)

;; MC SMMU registers
(defconstant +mc-smmu-cfg+       #x010)
(defconstant +mc-smmu-ptb-asid+  #x01C)
(defconstant +mc-smmu-ptb-data+  #x020)
(defconstant +mc-smmu-hc-asid+   #x250)
(defconstant +mc-smmu-gpub-asid+ #xAAC)

;; DRAM layout
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +irq-tramp+ #x80012280) ; VBAR_EL1 + 0x280 (EL1h IRQ slot)
(defconstant +irq-body+  #x80012800)
(defconstant +sp-el1+    #x80018000)
(defconstant +res-base+  #x80020000)

;; MC SMMU page tables (ASID 1 = Host1x, ASID 3 = GM20B GPUB)
(defconstant +smmu-pd1+  #x80040000)
(defconstant +smmu-pt1+  #x80041000)
(defconstant +smmu-pd3+  #x80044000)
(defconstant +smmu-pt3+  #x80045000)

;; Host1x CDMA buffer (IOVA 0x10000000 -> PA 0x80050000)
(defconstant +h1x-iova+  #x10000000)
(defconstant +h1x-pa+    #x80050000)

;; GM20B GMMU & BAR1 target (IOVA 0x30000000.. -> PA 0x80060000..)
(defconstant +gpu-iova+  #x30000000)
(defconstant +gpu-inst+  #x80060000)
(defconstant +gpu-pd+    #x80061000)
(defconstant +gpu-pt+    #x80062000)
(defconstant +gpu-buf+   #x80063000)

;; Host1x offsets
(defconstant +h1x-dmastart+  #x0014)
(defconstant +h1x-dmaput+    #x0018)
(defconstant +h1x-dmaget+    #x001C)
(defconstant +h1x-dmaend+    #x0020)
(defconstant +h1x-dmactrl+   #x0024)
(defconstant +h1x-cpu0-stat+ #x2F80)
(defconstant +h1x-int-en0+   #x3020)
(defconstant +h1x-syncpt0+   #x3080)
(defconstant +h1x-syncpt1+   #x3084)
(defconstant +h1x-syncpt2+   #x3088)
(defconstant +h1x-thresh0+   #x3380)

;; DC offsets (bytes)
(defconstant +dc-cont-syncpt-vsync+ #x0A0)
(defconstant +dc-display-command+   #x0C8)
(defconstant +dc-int-status+        #x0E0)
(defconstant +dc-int-enable+        #x0E4)

;; GM20B BAR0 offsets
(defconstant +nv-pmc-boot-0+     #x000)
(defconstant +nv-pmc-intr-0+     #x100)
(defconstant +nv-pmc-intr-en-0+  #x140)
(defconstant +nv-pmc-intr-set-0+ #x144)
(defconstant +nv-pmc-intr-clr-0+ #x148)
(defconstant +nv-bus-bar1-block+ #x1704)
(defconstant +nv-ptop-num-gpcs+  #x22430)
(defconstant +nv-ptop-tpc-gpc+   #x22434)
(defconstant +nv-pmu-cpuctl+     #x10A100)
(defconstant +nv-pmu-mbox0+      #x10A040)
(defconstant +nv-gpcpll-cfg+     #x137000)

;; Sentinels
(defconstant +bar1-magic+ #xCAFEBABE)
(defconstant +done-magic+ #x534C3939) ; "SL99"

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: got ~S, want ~S" label got want)))

;;; ---- Minimal AArch64 emitter -----------------------------------------------

(defvar *a64-pc* 0)
(defvar *a64-dram* nil)

(defun emit-at (addr dram-p)
  (setq *a64-pc* addr *a64-dram* dram-p))

(defun emit (insn)
  (if *a64-dram*
      (dev-dma-write32 *a64-pc* (logand insn +all+))
      (w32 *a64-pc* (logand insn +all+)))
  (setq *a64-pc* (+ *a64-pc* 4)))

(defun a64-movz (rd imm16 hw) (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw) (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp (rn)       (logior #x91000000 (ash rn 5) 31))
(defun a64-strw (rt rn off)  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm12) (logior #x11000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-orrw (rd rn rm)   (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmpw-imm (rn imm12) (logior #x7100001F (ash (logand imm12 #xFFF) 10) (ash rn 5)))
(defun a64-b (off-bytes)     (logior #x14000000 (logand (ash off-bytes -2) #x03FFFFFF)))
(defun a64-beq (off-bytes)   (logior #x54000000 (ash (logand (ash off-bytes -2) #x7FFFF) 5)))
(defun a64-bne (off-bytes)   (logior #x54000001 (ash (logand (ash off-bytes -2) #x7FFFF) 5)))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt) (logior #xD518C000 rt))
(defun a64-msr-cntp-tval (rt) (logior #xD51BE200 rt))
(defun a64-msr-cntp-ctl (rt)  (logior #xD51BE220 rt))
(defun a64-msr-cntv-tval (rt) (logior #xD51BE300 rt))
(defun a64-msr-cntv-ctl (rt)  (logior #xD51BE320 rt))

(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-wfi+     #xD503207F)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-daifclr+ #xD50342FF)

(defun emit-imm32 (rd val)
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (unless (= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (addr val)
  (emit-imm32 0 addr)
  (emit-imm32 1 val)
  (emit (a64-strw 1 0 0)))

(defun emit-patch-bne (at target)
  (let ((saved-pc *a64-pc*) (saved-dram *a64-dram*))
    (dev-dma-write32 at (a64-bne (- target at)))
    (setq *a64-pc* saved-pc *a64-dram* saved-dram)))

(defun emit-patch-beq (at target)
  (let ((saved-pc *a64-pc*) (saved-dram *a64-dram*))
    (dev-dma-write32 at (a64-beq (- target at)))
    (setq *a64-pc* saved-pc *a64-dram* saved-dram)))

(defun emit-patch-b (at target)
  (let ((saved-pc *a64-pc*) (saved-dram *a64-dram*))
    (dev-dma-write32 at (a64-b (- target at)))
    (setq *a64-pc* saved-pc *a64-dram* saved-dram)))

;;; ---- EL3 stub (TZRAM 0x7C010000): configure GICD_IGROUPR, drop to NS EL1h --

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Route PPIs (0..31), Host1x/DC-A/DC-B (96..127), GM20B (160..191) to Group 1 and enable Grp0|Grp1
  (emit-mmio-w32 (+ +gicd+ #x000) 3)          ; GICD_CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 (+ +gicd+ #x080) #xFFFFFFFF) ; GICD_IGROUPR0
  (emit-mmio-w32 (+ +gicd+ #x08C) #xFFFFFFFF) ; GICD_IGROUPR3
  (emit-mmio-w32 (+ +gicd+ #x094) #xFFFFFFFF) ; GICD_IGROUPR5
  (emit-mmio-w32 (+ +gicc+ #x004) #xFF)       ; GICC_PMR
  (emit-mmio-w32 (+ +gicc+ #x000) 3)          ; GICC_CTLR: EnableGrp0 | EnableGrp1
  ;; HCR_EL2.RW = 1 (AArch64 EL1)
  (emit-imm32 15 #x80000000)
  (emit (a64-msr-hcr-el2 15))
  ;; SCR_EL3: NS | IRQ | RW (0x403 -> IRQ routed to EL3? No: 0x401 = NS|RW so NS EL1 takes Group 1 IRQs)
  (emit-imm32 15 #x401)
  (emit (a64-msr-scr-el3 15))
  ;; SPSR_EL3: EL1h (0x05) with DAIF masked (0x3C0 -> 0x3C5)
  (emit-imm32 15 #x3C5)
  (emit (a64-msr-spsr-el3 15))
  (emit-imm32 15 +el1-code+)
  (emit (a64-msr-elr-el3 15))
  (emit +insn-isb+)
  (emit +insn-eret+))

;;; ---- EL1h IRQ vector trampoline & handler ----------------------------------

(defun emit-irq-case (intid bit-mask clear-fn eoir-patches)
  (emit (a64-cmpw-imm 5 intid))
  (let ((skip-at *a64-pc*))
    (emit 0) ; placeholder BNE next
    ;; Set bit in [+res-base+ + 0x10]
    (emit (a64-ldrw 2 3 #x10))
    (emit-imm32 4 bit-mask)
    (emit (a64-orrw 2 2 4))
    (emit (a64-strw 2 3 #x10))
    ;; Increment count in [+res-base+ + 0x18]
    (emit (a64-ldrw 2 3 #x18))
    (emit (a64-addw-imm 2 2 1))
    (emit (a64-strw 2 3 #x18))
    ;; Deassert source (may clobber x0, x1; x5 holds INTID, x3 holds +res-base+)
    (funcall clear-fn)
    ;; Jump to EOIR
    (let ((b-at *a64-pc*))
      (emit 0)
      (emit-patch-bne skip-at *a64-pc*)
      (cons b-at eoir-patches))))

(defun emit-irq-vector ()
  (emit-at +irq-tramp+ t)
  (emit (a64-b (- +irq-body+ +irq-tramp+)))
  (emit-at +irq-body+ t)
  ;; x0 = GICC base, x5 = INTID, x3 = +res-base+
  (emit-imm32 0 +gicc+)
  (emit (a64-ldrw 5 0 #x0C)) ; GICC_IAR -> x5
  (emit-imm32 3 +res-base+)
  (let ((patches nil))
    (setq patches (emit-irq-case 27 #x01
                    (lambda () (emit (a64-msr-cntv-ctl 31))) ; disable CNTV
                    patches))
    (setq patches (emit-irq-case 30 #x02
                    (lambda () (emit (a64-msr-cntp-ctl 31))) ; disable CNTP
                    patches))
    (setq patches (emit-irq-case 97 #x04
                    (lambda ()
                      (emit-mmio-w32 (+ +host1x+ +h1x-cpu0-stat+) 1)
                      (emit-mmio-w32 (+ +host1x+ +h1x-int-en0+) 0))
                    patches))
    (setq patches (emit-irq-case 105 #x08
                    (lambda ()
                      (emit-mmio-w32 (+ +dca+ +dc-int-status+) #x06)
                      (emit-mmio-w32 (+ +dca+ +dc-int-enable+) 0))
                    patches))
    (setq patches (emit-irq-case 106 #x10
                    (lambda ()
                      (emit-mmio-w32 (+ +dcb+ +dc-int-status+) #x06)
                      (emit-mmio-w32 (+ +dcb+ +dc-int-enable+) 0))
                    patches))
    (setq patches (emit-irq-case 189 #x20
                    (lambda ()
                      (emit-mmio-w32 (+ +gm20b-bar0+ +nv-pmc-intr-clr-0+) 1)
                      (emit-mmio-w32 (+ +gm20b-bar0+ +nv-pmc-intr-0+) 0))
                    patches))
    (let ((eoir-pc *a64-pc*))
      (dolist (p patches) (emit-patch-b p eoir-pc))
      ;; Reload GICC base (clear-fn clobbered x0) and write EOIR from x5
      (emit-imm32 0 +gicc+)
      (emit (a64-strw 5 0 #x10)) ; GICC_EOIR
      (emit +insn-eret+))))

;;; ---- NS EL1h main program --------------------------------------------------

(defun emit-el1-main ()
  (emit-at +el1-code+ t)
  ;; SP_EL1 and VBAR_EL1
  (emit-imm32 20 +sp-el1+)
  (emit (a64-mov-sp 20))
  (emit-imm32 20 +vbar-base+)
  (emit (a64-msr-vbar-el1 20))
  (emit +insn-isb+)

  ;; GIC-400 Distributor & CPU interface enable (Grp0 | Grp1)
  (emit-mmio-w32 (+ +gicd+ #x000) 3)     ; GICD_CTLR
  (emit-mmio-w32 (+ +gicc+ #x004) #xFF)  ; GICC_PMR
  (emit-mmio-w32 (+ +gicc+ #x000) 3)     ; GICC_CTLR
  ;; Enable PPI 27 & 30, SPI 65 (97), SPI 73 (105), SPI 74 (106), SPI 157 (189)
  (emit-mmio-w32 (+ +gicd+ #x100) (logior (ash 1 27) (ash 1 30)))
  (emit-mmio-w32 (+ +gicd+ #x10C) (logior (ash 1 1) (ash 1 9) (ash 1 10)))
  (emit-mmio-w32 (+ +gicd+ #x114) (ash 1 29))
  ;; Route SPIs 97, 105, 106, 189 to Core 0
  (emit-mmio-w32 (+ +gicd+ #x860) #x00000100)
  (emit-mmio-w32 (+ +gicd+ #x868) #x00010100)
  (emit-mmio-w32 (+ +gicd+ #x8BC) #x00000100)

  ;; Keep +res-base+ in x20 across IRQs (IRQ handler only uses x0..x4)
  (emit-imm32 20 +res-base+)

  ;; 1. GM20B BAR0 checks
  (emit-imm32 21 (+ +gm20b-bar0+ +nv-pmc-boot-0+))
  (emit (a64-ldrw 22 21 0))
  (emit (a64-strw 22 20 #x00))

  (emit-mmio-w32 (+ +gm20b-bar0+ +nv-gpcpll-cfg+) 1)
  (emit-imm32 21 (+ +gm20b-bar0+ +nv-gpcpll-cfg+))
  (emit (a64-ldrw 22 21 0))
  (emit (a64-strw 22 20 #x04))

  ;; 2. GM20B BAR1 virtual-mode write/read through GMMU + MC SMMU GPUB_ASID
  (emit-mmio-w32 +gm20b-bar1+ +bar1-magic+)
  (emit-imm32 21 +gm20b-bar1+)
  (emit (a64-ldrw 22 21 0))
  (emit (a64-strw 22 20 #x08))

  ;; 3. Host1x ch0 CDMA pushbuffer fetch through MC SMMU HC_ASID
  (emit-mmio-w32 (+ +host1x+ +h1x-thresh0+) 1)
  (emit-mmio-w32 (+ +host1x+ +h1x-int-en0+) 1)
  (emit-mmio-w32 (+ +host1x+ +h1x-dmactrl+) 1) ; pause CDMA while reprogramming ring
  (emit-mmio-w32 (+ +host1x+ +h1x-dmastart+) +h1x-iova+)
  (emit-mmio-w32 (+ +host1x+ +h1x-dmaend+) (+ +h1x-iova+ #x10))
  (emit-mmio-w32 (+ +host1x+ +h1x-dmaget+) +h1x-iova+)
  (emit-mmio-w32 (+ +host1x+ +h1x-dmaput+) (+ +h1x-iova+ 4))
  (emit-mmio-w32 (+ +host1x+ +h1x-dmactrl+) 0)

  ;; 4. DC-A & DC-B continuous mode + VSYNC syncpt (1 and 2) + FRAME_END/V_BLANK IRQ
  (emit-mmio-w32 (+ +dca+ +dc-display-command+) #x20)
  (emit-mmio-w32 (+ +dca+ +dc-int-enable+) #x06)
  (emit-mmio-w32 (+ +dca+ +dc-cont-syncpt-vsync+) #x101)

  (emit-mmio-w32 (+ +dcb+ +dc-display-command+) #x20)
  (emit-mmio-w32 (+ +dcb+ +dc-int-enable+) #x06)
  (emit-mmio-w32 (+ +dcb+ +dc-cont-syncpt-vsync+) #x102)

  ;; 5. Trigger GM20B INT_GPU (SPI 157 / INTID 189)
  (emit-mmio-w32 (+ +gm20b-bar0+ +nv-pmc-intr-en-0+) 1)
  (emit-mmio-w32 (+ +gm20b-bar0+ +nv-pmc-intr-0+) 1)

  ;; 6. Arm AArch64 CNTV (PPI 27) and CNTP (PPI 30)
  (emit-imm32 22 1)
  (emit (a64-msr-cntv-tval 22))
  (emit (a64-msr-cntv-ctl 22))
  (emit (a64-msr-cntp-tval 22))
  (emit (a64-msr-cntp-ctl 22))
  (emit +insn-isb+)

  ;; Unmask IRQ and spin until all 6 IRQ bits (0x3F) are recorded
  (emit +insn-daifclr+)
  (let ((loop-pc *a64-pc*))
    (emit (a64-ldrw 22 20 #x10))
    (emit (a64-cmpw-imm 22 #x3F))
    (emit (a64-bne (- loop-pc *a64-pc*))))

  ;; Write completion sentinel and wait forever
  (emit-imm32 22 +done-magic+)
  (emit (a64-strw 22 20 #x14))
  (let ((halt-pc *a64-pc*))
    (emit +insn-wfi+)
    (emit (a64-b (- halt-pc *a64-pc*)))))

;;; ---- Host-side MC SMMU / GMMU / Host1x setup -------------------------------

(defun smmu-pte (pa)
  ;; Non-secure R/W valid 4 KiB SMMU entry (bits 31=R, 30=W, 29=NS)
  (logior #xE0000000 (ash pa -12)))

(defun smmu-pde-pt (pt-pa)
  ;; Valid table pointer (bits 31=R, 30=W, 29=NS, 28=NEXT=1)
  (logior #xF0000000 (ash pt-pa -12)))

(defun setup-smmu-and-gmmu ()
  ;; ASID 1 (Host1x): IOVA 0x10000000 -> PA 0x80050000
  (let ((pde-idx (ldb (byte 10 22) +h1x-iova+))
        (pte-idx (ldb (byte 10 12) +h1x-iova+)))
    (dev-dma-write32 (+ +smmu-pd1+ (* 4 pde-idx)) (smmu-pde-pt +smmu-pt1+))
    (dev-dma-write32 (+ +smmu-pt1+ (* 4 pte-idx)) (smmu-pte +h1x-pa+)))
  (w32 (+ +mc+ +mc-smmu-ptb-asid+) 1)
  (w32 (+ +mc+ +mc-smmu-ptb-data+) (logior #xE0000000 (ash +smmu-pd1+ -12)))
  (w32 (+ +mc+ +mc-smmu-hc-asid+) (logior #x80000000 1))

  ;; ASID 3 (GM20B GPUB): IOVA 0x30000000..0x30003000 -> PA 0x80060000..0x80063000
  (let ((pde-idx (ldb (byte 10 22) +gpu-iova+)))
    (dev-dma-write32 (+ +smmu-pd3+ (* 4 pde-idx)) (smmu-pde-pt +smmu-pt3+))
    (dotimes (i 4)
      (let* ((iova (+ +gpu-iova+ (* i #x1000)))
             (pa   (+ +gpu-inst+ (* i #x1000)))
             (pte-idx (ldb (byte 10 12) iova)))
        (dev-dma-write32 (+ +smmu-pt3+ (* 4 pte-idx)) (smmu-pte pa)))))
  (w32 (+ +mc+ +mc-smmu-ptb-asid+) 3)
  (w32 (+ +mc+ +mc-smmu-ptb-data+) (logior #xE0000000 (ash +smmu-pd3+ -12)))
  (w32 (+ +mc+ +mc-smmu-gpub-asid+) (logior #x80000000 3))
  ;; Enable MC SMMU globally
  (w32 (+ +mc+ +mc-smmu-cfg+) 1)

  ;; Stage Host1x CDMA pushbuffer: IMM INCR_SYNCPT(0) = opcode 4 << 28
  (dev-dma-write32 +h1x-pa+ (ash 4 28))

  ;; Stage GM20B GMMU instance block, dual PDE, and small PTE for BAR1+0 -> +gpu-buf+
  (dev-dma-write32 (+ +gpu-inst+ #x200) (+ +gpu-iova+ #x1000)) ; PDB = 0x30001000, big=128KiB
  (dev-dma-write32 (+ +gpu-inst+ #x204) 0)
  (dev-dma-write32 +gpu-pd+ 0)                                 ; big PDE invalid
  (dev-dma-write32 (+ +gpu-pd+ 4) (logior (ash (ash (+ +gpu-iova+ #x2000) -12) 4) 1))
  (dev-dma-write32 +gpu-pt+ (logior (ash (ash (+ +gpu-iova+ #x3000) -12) 4) 1))
  (w32 (+ +gm20b-bar0+ +nv-bus-bar1-block+) (logior #x80000000 (ash +gpu-iova+ -12))))

(defun power-on-core0 ()
  ;; Power on CCPLEX Core 0 via PMC, FLOW, SB, CAR
  (dolist (p '(0 15 14))
    (w32 (+ +pmc+ #x030) (logior #x100 p)))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29))))

;;; ---- Main test runner ------------------------------------------------------

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (w32 #x700F0000 1) ; SysCtr0 CNTCR.EN = 1 so soc-advance ticks CNTV/CNTP
  (setq sys.nx.soc::*soc-unmapped* 0)

  (setup-smmu-and-gmmu)
  (emit-el3-stub)
  (emit-irq-vector)
  (emit-el1-main)

  ;; Pre-check GM20B PTOP read-only topology & PMU Falcon HLE STARTCPU
  (check "GM20B PTOP NUM_GPCS=1 and TPC_PER_GPC=2"
         (list (r32 (+ +gm20b-bar0+ +nv-ptop-num-gpcs+))
               (r32 (+ +gm20b-bar0+ +nv-ptop-tpc-gpc+)))
         '(1 2))
  (w32 (+ +gm20b-bar0+ +nv-pmu-mbox0+) #xDEAD)
  (w32 (+ +gm20b-bar0+ +nv-pmu-cpuctl+) #x02) ; STARTCPU
  (check "GM20B PMU Falcon HLE halted with MAILBOX0=0"
         (list (r32 (+ +gm20b-bar0+ +nv-pmu-cpuctl+))
               (r32 (+ +gm20b-bar0+ +nv-pmu-mbox0+)))
         '(#x10 0))

  (power-on-core0)

  ;; Step Core 0 until EL1 enables devices and enters the IRQ wait loop
  (dotimes (i 250) (ccplex-step))
  ;; Advance one display frame so DC-A & DC-B VSYNC fire and SysCtr0 expires CNTV/CNTP
  (soc-advance 17000)
  ;; Step Core 0 to take and handle all 6 IRQs (PPI 27, 30; SPI 65, 73, 74, 157)
  (dotimes (i 600)
    (when (= (dev-dma-read32 (+ +res-base+ #x14)) +done-magic+)
      (return))
    (ccplex-step))

  ;; Verify GM20B BAR0 + BAR1 GMMU + MC SMMU GPUB_ASID
  (check "GM20B NV_PMC_BOOT_0 = 0x12B000A1"
         (dev-dma-read32 (+ +res-base+ #x00)) #x12B000A1)
  (check "GM20B GPCPLL_CFG lock bit 17 set"
         (ldb (byte 1 17) (dev-dma-read32 (+ +res-base+ #x04))) 1)
  (check "GM20B BAR1 GMMU + SMMU GPUB_ASID DRAM roundtrip"
         (list (dev-dma-read32 (+ +res-base+ #x08))
               (dev-dma-read32 +gpu-buf+))
         (list +bar1-magic+ +bar1-magic+))

  ;; Verify Host1x CDMA syncpt 0 and DC-A/DC-B VSYNC syncpt 1/2
  (check "Host1x CDMA (SMMU HC_ASID) syncpt 0 and DC-A/DC-B VSYNC syncpts 1..2"
         (list (r32 (+ +host1x+ +h1x-syncpt0+))
               (r32 (+ +host1x+ +h1x-syncpt1+))
               (r32 (+ +host1x+ +h1x-syncpt2+)))
         '(1 1 1))

  ;; Verify all 6 live IRQs delivered in NS EL1h
  (check "CCPLEX NS EL1h handled all 6 IRQs (PPI 27/30, SPI 65/73/74/157)"
         (list (dev-dma-read32 (+ +res-base+ #x10))
               (dev-dma-read32 (+ +res-base+ #x18))
               (dev-dma-read32 (+ +res-base+ #x14)))
         (list #x3F 6 +done-magic+))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0)
  (host-write-string "nx_ccplex_gm20b_host1x_dc_timer: all passed")
  (host-newline))

(run-test)
