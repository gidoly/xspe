;;;; ccplex_horizon_spsel_excl_imo.lisp - Slice 203 Horizon OS SPSel EL1t/EL1h
;;;; vector routing, exclusive monitor clear on ERET, and HCR_EL2.IMO=1 physical
;;;; IRQ routing to EL2 +0x480 with CNTV PPI 27.
;;;; Live Core 0 Secure EL3 -> NS EL1h (4 KiB split MMU, TTBR0_EL1 ASID=1,
;;;; tiny 1-insn VBAR_EL2/VBAR_EL1 stubs with handlers at +0x800) -> EL0t:
;;;;   Part 1 (SPSel EL1t +0x000 vs EL1h +0x200): MSR SPSel,#0 selects SP_EL0
;;;;     and BRK #0x101 traps to VBAR_EL1+0x000 (SPSR_EL1[3:0]=0x4 EL1t).
;;;;     MSR SPSel,#1 selects SP_EL1 and BRK #0x102 traps to VBAR_EL1+0x200
;;;;     (SPSR_EL1[3:0]=0x5 EL1h).
;;;;   Part 2 (HCR_EL2.IMO=1 physical IRQ to EL2 +0x480): With GICv2 Group 1 NS
;;;;     PPI 27 (CNTV) enabled, HCR_EL2.IMO=1, and PSTATE.I=1 in EL1h, arming
;;;;     CNTV_CTL_EL0=1 + (soc-advance 10) routes the physical IRQ to EL2
;;;;     Lower-EL IRQ (VBAR_EL2+0x480). EL2 reads GICC_IAR==27, disables
;;;;     CNTV_CTL_EL0, writes GICC_EOIR, clears HCR_EL2.IMO=0, and ERETs.
;;;;   Part 3 (Exclusive monitor clear on ERET): In EL0t, LDAXR -> STLXR
;;;;     without ERET succeeds (W2==0); LDAXR -> SVC #0x20 -> ERET -> STLXR
;;;;     fails (W2==1) and leaves memory unchanged because ERET clears the
;;;;     local exclusive monitor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-ccplex-horizon-spsel-excl-imo
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-horizon-spsel-excl-imo)

;; SoC MMIO physical bases
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)

;; Identity-mapped 4 KiB split MMU DRAM layout (ASID=1)
;; Collision-free 64-entry TLB slots across all active EL1/EL0 pages:
;;   idx  1: +el0-entry+   (0x80201000)
;;   idx 16: +el1-entry+   (0x80010000)
;;   idx 19: +sp0+         (0x80213000)
;;   idx 20: +vbar-el1-pa+ (0x80014000)
;;   idx 26: +sp1+         (0x8001A000)
;;   idx 32: +el1-mb+      (0x80020000)
;;   idx 36: +el0-mb+      (0x80224000)
;; EL2/EL3 run in physical space (MMU off):
;;   +vbar-el2-pa+ = 0x80050000
;;   +sp3+         = 0x80018000
(defconstant +el1-entry+    #x80010000)
(defconstant +vbar-el1-pa+  #x80014000)
(defconstant +sp3+          #x80018000)
(defconstant +sp1+          #x8001A000)
(defconstant +el1-mb+       #x80020000)
(defconstant +pt-l1+        #x80040000)
(defconstant +pt-l2+        #x80041000)
(defconstant +pt-l3-el1+    #x80042000)
(defconstant +pt-l3-el0+    #x80043000)
(defconstant +vbar-el2-pa+  #x80050000)

(defconstant +el0-entry+    #x80201000)
(defconstant +sp0+          #x80213000)
(defconstant +el0-mb+       #x80224000)

;; Page-table descriptors (T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, IPS=0)
(defconstant +tcr-base+     #x0000000080190019)
(defconstant +pte-table+    #x3)
(defconstant +pte-el1-attr+ #x703) ; AF=1, SH=3, AP=00 (EL1 RW)
(defconstant +pte-el0-attr+ #x743) ; AF=1, SH=3, AP=01 (EL1/EL0 RW)
(defconstant +sctlr-base+   #x01005) ; M(0) | C(2) | I(12)
(defconstant +asid-1+       1)

;; SCR_EL3 / HCR_EL2 control values
(defconstant +scr-ns-rw+    #x401)      ; RW(10) | NS(0), IRQ=0
(defconstant +hcr-rw+       #x80000000) ; RW(31)
(defconstant +hcr-rw-imo+   #x80000010) ; RW(31) | IMO(4)

;; Expected ESR values (IL=1 << 25)
(defconstant +esr-brk-101+  #xF2000101) ; EC=0x3C, ISS=0x101
(defconstant +esr-brk-102+  #xF2000102) ; EC=0x3C, ISS=0x102
(defconstant +esr-svc-20+   #x56000020) ; EC=0x15, ISS=0x20

(defconstant +excl-init+    #x11112222)
(defconstant +excl-ok-val+  #x00003333)
(defconstant +excl-bad-val+ #x00004444)
(defconstant +done-val+     #xC0203D0E)

;; Shared mailbox layout (+el1-mb+)
(defconstant +mb-unexp+       #x00)
(defconstant +mb-unexp-esr+   #x04)
(defconstant +mb-el1t-cnt+    #x08)
(defconstant +mb-el1t-esr+    #x0C)
(defconstant +mb-el1t-spsr+   #x10)
(defconstant +mb-el1t-sp+     #x14)
(defconstant +mb-el1h-cnt+    #x18)
(defconstant +mb-el1h-esr+    #x1C)
(defconstant +mb-el1h-spsr+   #x20)
(defconstant +mb-el1h-sp+     #x24)
(defconstant +mb-arm-cntv+    #x28)
(defconstant +mb-el2-irq-cnt+ #x2C)
(defconstant +mb-el2-iar+     #x30)
(defconstant +mb-svc20-cnt+   #x34)
(defconstant +mb-svc20-esr+   #x38)

;; EL0 mailbox layout (+el0-mb+)
(defconstant +mb0-excl-word+  #x00)
(defconstant +mb0-ok-old+     #x04)
(defconstant +mb0-ok-st+      #x08)
(defconstant +mb0-ok-mem+     #x0C)
(defconstant +mb0-eret-old+   #x10)
(defconstant +mb0-eret-st+    #x14)
(defconstant +mb0-eret-mem+   #x18)
(defconstant +mb0-done+       #x1C)

;; --- Minimal AArch64 assembler helpers -------------------------------------
(defparameter *cursor* 0)
(defun emit (w) (dev-dma-write32 *cursor* (logand w #xFFFFFFFF)) (incf *cursor* 4))
(defun emit-at (addr w) (dev-dma-write32 addr (logand w #xFFFFFFFF)))
(defun w32-mmio (addr v) (soc-write addr 4 (logand v #xFFFFFFFF)))
(defun w64-dma (addr v)
  (dev-dma-write32 addr (logand v #xFFFFFFFF))
  (dev-dma-write32 (+ addr 4) (logand (ash v -32) #xFFFFFFFF)))

(defun a64-dsb-sy ()             #xD5033F9F)
(defun a64-isb ()                #xD5033FDF)
(defun a64-eret ()               #xD69F03E0)
(defun a64-svc (imm16)           (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-brk (imm16)           (logior #xD4200000 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)         (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)      (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm) (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn imm) (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)         (logior #x91000000 (ash rn 5) 31))
(defun a64-mov-x-sp (rd)         (logior #x91000000 (ash 31 5) rd))
(defun a64-and-w-imm-f (rd rn)   (logior #x12000C00 (ash rn 5) rd)) ; AND Wd, Wn, #0xF
(defun a64-ldr-w (rt rn off)     (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)     (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)       (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)    (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-cmp-w-imm (rn imm)    (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-movz-w (rd imm16)     (logior #x52800000 (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movz (rd imm16 hw)    (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)    (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-msr-spsel (imm1)      (logior #xD50040BF (ash (logand imm1 1) 8)))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))

(defun emit-imm64 (rd val)
  (let ((w0 (logand val #xFFFF))
        (w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd w0 0))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun emit-cmp-esr-ne (reg want-esr tmp)
  (emit-imm64 tmp want-esr)
  (emit (logior #xEB00001F (ash tmp 16) (ash reg 5))) ; CMP xreg, xtmp
  (let ((br-pos *cursor*))
    (emit 0)
    br-pos))

;; 4 KiB L1 -> L2 -> L3 split page tables
(defun build-page-tables ()
  (dotimes (i 512)
    (w64-dma (+ +pt-l1+ (* i 8)) 0)
    (w64-dma (+ +pt-l2+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-el1+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-el0+ (* i 8)) 0))
  (w64-dma (+ +pt-l1+ (* 2 8)) (logior +pt-l2+ +pte-table+))
  (w64-dma (+ +pt-l2+ (* 0 8)) (logior +pt-l3-el1+ +pte-table+))
  (loop for idx from 16 to 47
        for pa = (+ #x80000000 (* idx #x1000))
        do (w64-dma (+ +pt-l3-el1+ (* idx 8)) (logior pa +pte-el1-attr+)))
  (w64-dma (+ +pt-l2+ (* 1 8)) (logior +pt-l3-el0+ +pte-table+))
  (loop for idx from 0 to 63
        for pa = (+ #x80200000 (* idx #x1000))
        do (w64-dma (+ +pt-l3-el0+ (* idx 8)) (logior pa +pte-el0-attr+))))

;; Secure EL3 stub: install GICv2 Group 1 NS PPI 27, VBAR_EL2, HCR_EL2=RW|IMO, drop to NS EL1h
(defun emit-el3-stub ()
  (setq *cursor* +tzram+)
  (emit-imm64 0 +sp3+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 19200000)                ; CNTFRQ_EL0 = 19.2 MHz
  (emit (a64-msr 3 3 14 0 0 0))
  ;; Configure GICv2 Distributor & CPU Interface for Group 1 NS PPI 27 (CNTV)
  (emit-imm64 8 +gicd+)
  (emit-imm64 9 #xFFFFFFFF)
  (emit (a64-str-w 9 8 #x080))           ; GICD_IGROUPR0 = all Group 1 NS
  (emit-imm64 9 3)
  (emit (a64-str-w 9 8 #x000))           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm64 9 (ash 1 27))
  (emit (a64-str-w 9 8 #x100))           ; GICD_ISENABLER0 = PPI 27 (CNTV)
  (emit-imm64 8 +gicc+)
  (emit-imm64 9 #xFF)
  (emit (a64-str-w 9 8 #x004))           ; GICC_PMR = 0xFF
  (emit-imm64 9 3)
  (emit (a64-str-w 9 8 #x000))           ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Install VBAR_EL2, HCR_EL2 = RW | IMO, SCR_EL3 = RW | NS
  (emit-imm64 0 +vbar-el2-pa+)
  (emit (a64-msr 3 4 12 0 0 0))          ; VBAR_EL2
  (emit-imm64 0 +hcr-rw-imo+)            ; HCR_EL2.RW=1 | IMO=1
  (emit (a64-msr 3 4 1 1 0 0))
  (emit-imm64 0 +scr-ns-rw+)             ; SCR_EL3.RW=1 | NS=1, IRQ=0
  (emit (a64-msr 3 6 1 1 0 0))
  (emit-imm64 0 #x3C5)                   ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-imm64 0 +el1-entry+)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; VBAR_EL2: Lower-EL IRQ (+0x480) stub -> handler at +0x800
;; Acknowledges GICC_IAR (27), disables CNTV_CTL_EL0, writes GICC_EOIR,
;; clears HCR_EL2.IMO=0, and ERETs cleanly.
(defun emit-vbar-el2 ()
  (emit-at (+ +vbar-el2-pa+ #x480) (a64-b (ash #x380 -2)))
  (setq *cursor* (+ +vbar-el2-pa+ #x800))
  (emit-imm64 26 +el1-mb+)
  (emit-imm64 25 +gicc+)
  (emit (a64-ldr-w 27 25 #x00C))         ; W27 = GICC_IAR
  (emit (a64-str-w 27 26 +mb-el2-iar+))
  (emit (a64-msr 3 3 14 3 1 31))         ; CNTV_CTL_EL0 = 0 (disable timer)
  (emit (a64-str-w 27 25 #x010))         ; GICC_EOIR = W27
  (emit-imm64 28 +hcr-rw+)               ; Clear HCR_EL2.IMO = 0
  (emit (a64-msr 3 4 1 1 0 28))
  (emit (a64-ldr-w 28 26 +mb-el2-irq-cnt+))
  (emit (a64-add-w-imm 28 28 1))
  (emit (a64-str-w 28 26 +mb-el2-irq-cnt+))
  (emit (a64-isb))
  (emit (a64-eret)))

;; EL1h entry:
;;   1) Enable 4 KiB split MMU (TTBR0_EL1 ASID=1), VBAR_EL1, SP_EL0=+sp0+, SP_EL1=+sp1+.
;;   2) Part 1: MSR SPSel,#0 -> record SP, BRK #0x101 (+0x000, SPSR[3:0]=4);
;;              MSR SPSel,#1 -> record SP, BRK #0x102 (+0x200, SPSR[3:0]=5).
;;   3) Part 2: With PSTATE.I=1 and HCR_EL2.IMO=1, arm CNTV_TVAL_EL0=0,
;;              set +mb-arm-cntv+=1, CNTV_CTL_EL0=1, wait for EL2 +0x480 handler.
;;   4) ERET to EL0t (+el0-entry+) for Part 3.
(defun emit-el1-entry ()
  (setq *cursor* +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +sp0+)
  (emit (a64-msr 3 0 4 1 0 0))           ; SP_EL0
  (emit-imm64 0 +vbar-el1-pa+)
  (emit (a64-msr 3 0 12 0 0 0))          ; VBAR_EL1
  ;; Configure and enable 4 KiB split MMU
  (emit-imm64 0 #x00000000000000FF)
  (emit (a64-msr 3 0 10 2 0 0))          ; MAIR_EL1
  (emit-imm64 0 +tcr-base+)
  (emit (a64-msr 3 0 2 0 2 0))           ; TCR_EL1
  (emit-imm64 0 (logior (ash +asid-1+ 48) +pt-l1+))
  (emit (a64-msr 3 0 2 0 0 0))           ; TTBR0_EL1
  (emit (a64-isb))
  (emit-imm64 0 +sctlr-base+)
  (emit (a64-msr 3 0 1 0 0 0))           ; SCTLR_EL1
  (emit (a64-isb))
  ;; Part 1: SPSel = 0 (EL1t) -> SP_EL0, BRK #0x101 -> VBAR_EL1+0x000
  (emit-imm64 16 +el1-mb+)
  (emit (a64-msr-spsel 0))
  (emit (a64-mov-x-sp 1))
  (emit (a64-str-w 1 16 +mb-el1t-sp+))
  (emit (a64-brk #x101))
  ;; Part 1: SPSel = 1 (EL1h) -> SP_EL1, BRK #0x102 -> VBAR_EL1+0x200
  (emit (a64-msr-spsel 1))
  (emit (a64-mov-x-sp 1))
  (emit (a64-str-w 1 16 +mb-el1h-sp+))
  (emit (a64-brk #x102))
  ;; Part 2: Arm CNTV PPI 27 with PSTATE.I=1 (still masked from EL3 drop)
  (emit (a64-msr 3 3 14 3 0 31))         ; CNTV_TVAL_EL0 = 0
  (emit-imm64 1 1)
  (emit (a64-str-w 1 16 +mb-arm-cntv+))
  (emit (a64-dsb-sy))
  (emit (a64-msr 3 3 14 3 1 1))          ; CNTV_CTL_EL0 = 1 (ENABLE=1, IMASK=0)
  (let ((spin *cursor*))
    (emit (a64-ldr-w 2 16 +mb-el2-irq-cnt+))
    (emit (a64-cmp-w-imm 2 1))
    (emit (a64-b-ne (ash (- spin *cursor*) -2))))
  ;; Drop to EL0t for Part 3 (ERET clears exclusive monitor)
  (emit-imm64 0 0)                       ; SPSR_EL1: EL0t, DAIF unmasked
  (emit (a64-msr 3 0 4 0 0 0))
  (emit-imm64 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; VBAR_EL1: 1-insn stubs routing to handlers at +0x800, +0x880, +0x900
;;   +0x000 (EL1t Sync): BRK #0x101 -> record ESR, SPSR[3:0]=4, ELR+=4, ERET
;;   +0x200 (EL1h Sync): BRK #0x102 -> record ESR, SPSR[3:0]=5, ELR+=4, ERET
;;   +0x400 (EL0t Sync): SVC #0x20  -> record ESR, immediately ERET
(defun emit-vbar-el1 ()
  (emit-at (+ +vbar-el1-pa+ #x000) (a64-b (ash #x800 -2)))
  (emit-at (+ +vbar-el1-pa+ #x200) (a64-b (ash #x680 -2)))
  (emit-at (+ +vbar-el1-pa+ #x400) (a64-b (ash #x500 -2)))

  ;; +0x800: EL1t Sync handler
  (setq *cursor* (+ +vbar-el1-pa+ #x800))
  (emit-imm64 16 +el1-mb+)
  (emit (a64-mrs 3 0 5 2 0 17))          ; ESR_EL1
  (let ((br-bad (emit-cmp-esr-ne 17 +esr-brk-101+ 18)))
    (emit (a64-ldr-w 18 16 +mb-el1t-cnt+))
    (emit (a64-add-w-imm 18 18 1))
    (emit (a64-str-w 18 16 +mb-el1t-cnt+))
    (emit (a64-str-w 17 16 +mb-el1t-esr+))
    (emit (a64-mrs 3 0 4 0 0 18))        ; SPSR_EL1
    (emit (a64-and-w-imm-f 18 18))       ; SPSR_EL1[3:0]
    (emit (a64-str-w 18 16 +mb-el1t-spsr+))
    (emit (a64-mrs 3 0 4 0 1 18))        ; ELR_EL1 += 4
    (emit (a64-add-x-imm 18 18 4))
    (emit (a64-msr 3 0 4 0 1 18))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((unexp *cursor*))
      (emit-at br-bad (a64-b-ne (ash (- unexp br-bad) -2)))
      (emit (a64-ldr-w 18 16 +mb-unexp+))
      (emit (a64-add-w-imm 18 18 1))
      (emit (a64-str-w 18 16 +mb-unexp+))
      (emit (a64-str-w 17 16 +mb-unexp-esr+))
      (emit (a64-b 0))))

  ;; +0x880: EL1h Sync handler
  (setq *cursor* (+ +vbar-el1-pa+ #x880))
  (emit-imm64 16 +el1-mb+)
  (emit (a64-mrs 3 0 5 2 0 17))          ; ESR_EL1
  (let ((br-bad (emit-cmp-esr-ne 17 +esr-brk-102+ 18)))
    (emit (a64-ldr-w 18 16 +mb-el1h-cnt+))
    (emit (a64-add-w-imm 18 18 1))
    (emit (a64-str-w 18 16 +mb-el1h-cnt+))
    (emit (a64-str-w 17 16 +mb-el1h-esr+))
    (emit (a64-mrs 3 0 4 0 0 18))        ; SPSR_EL1
    (emit (a64-and-w-imm-f 18 18))       ; SPSR_EL1[3:0]
    (emit (a64-str-w 18 16 +mb-el1h-spsr+))
    (emit (a64-mrs 3 0 4 0 1 18))        ; ELR_EL1 += 4
    (emit (a64-add-x-imm 18 18 4))
    (emit (a64-msr 3 0 4 0 1 18))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((unexp *cursor*))
      (emit-at br-bad (a64-b-ne (ash (- unexp br-bad) -2)))
      (emit (a64-ldr-w 18 16 +mb-unexp+))
      (emit (a64-add-w-imm 18 18 1))
      (emit (a64-str-w 18 16 +mb-unexp+))
      (emit (a64-str-w 17 16 +mb-unexp-esr+))
      (emit (a64-b 0))))

  ;; +0x900: EL0t Sync handler (SVC #0x20 -> immediate ERET clears exclusive monitor)
  (setq *cursor* (+ +vbar-el1-pa+ #x900))
  (emit-imm64 16 +el1-mb+)
  (emit (a64-mrs 3 0 5 2 0 17))          ; ESR_EL1
  (let ((br-bad (emit-cmp-esr-ne 17 +esr-svc-20+ 18)))
    (emit (a64-ldr-w 18 16 +mb-svc20-cnt+))
    (emit (a64-add-w-imm 18 18 1))
    (emit (a64-str-w 18 16 +mb-svc20-cnt+))
    (emit (a64-str-w 17 16 +mb-svc20-esr+))
    (emit (a64-eret))                    ; ELR_EL1 already pc+4
    (let ((unexp *cursor*))
      (emit-at br-bad (a64-b-ne (ash (- unexp br-bad) -2)))
      (emit (a64-ldr-w 18 16 +mb-unexp+))
      (emit (a64-add-w-imm 18 18 1))
      (emit (a64-str-w 18 16 +mb-unexp+))
      (emit (a64-str-w 17 16 +mb-unexp-esr+))
      (emit (a64-b 0)))))

;; EL0t entry (Part 3):
;;   A) LDAXR W0,[X1] -> STLXR W2,W3,[X1] (no ERET) -> must succeed (W2==0)
;;   B) LDAXR W0,[X1] -> SVC #0x20 -> ERET -> STLXR W2,W3,[X1] -> must fail (W2==1)
(defun emit-el0-entry ()
  (setq *cursor* +el0-entry+)
  (emit-imm64 10 +el0-mb+)
  (emit-imm64 1 (+ +el0-mb+ +mb0-excl-word+))
  ;; Baseline exclusive pair (no ERET)
  (emit (a64-ldaxr-w 0 1))
  (emit-imm64 3 +excl-ok-val+)
  (emit (a64-stlxr-w 2 3 1))
  (emit (a64-str-w 0 10 +mb0-ok-old+))
  (emit (a64-str-w 2 10 +mb0-ok-st+))
  (emit (a64-ldr-w 4 1 0))
  (emit (a64-str-w 4 10 +mb0-ok-mem+))
  ;; Exclusive pair broken by SVC #0x20 -> ERET
  (emit (a64-ldaxr-w 0 1))
  (emit (a64-svc #x20))
  (emit-imm64 3 +excl-bad-val+)
  (emit (a64-stlxr-w 2 3 1))
  (emit (a64-str-w 0 10 +mb0-eret-old+))
  (emit (a64-str-w 2 10 +mb0-eret-st+))
  (emit (a64-ldr-w 4 1 0))
  (emit (a64-str-w 4 10 +mb0-eret-mem+))
  (emit (a64-dsb-sy))
  (emit-imm64 8 +done-val+)
  (emit (a64-str-w 8 10 +mb0-done+))
  (emit (a64-b 0)))

(defun check (label got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" label got want))
  (format t "ok ~A~%" label))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (w32-mmio #x700F0000 1)
  (dotimes (i 24)
    (emit-at (+ +el1-mb+ (* i 4)) 0)
    (emit-at (+ +el0-mb+ (* i 4)) 0))
  (emit-at (+ +el0-mb+ +mb0-excl-word+) +excl-init+)

  (build-page-tables)
  (emit-el3-stub)
  (emit-vbar-el2)
  (emit-el1-entry)
  (emit-vbar-el1)
  (emit-el0-entry)

  ;; Release CCPLEX core 0 from TZRAM (EL3 -> NS EL1h -> EL0t)
  (w32-mmio (+ +pmc+ #x30) (logior #x100 0))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 15))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 14))
  (w32-mmio (+ +flow+ #x40) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0)
        (advanced nil))
    (loop while (and (< steps 4000)
                     (/= (dev-dma-read32 (+ +el0-mb+ +mb0-done+)) +done-val+))
          do (ccplex-step)
             (incf steps)
             (when (and (not advanced)
                        (= (dev-dma-read32 (+ +el1-mb+ +mb-arm-cntv+)) 1))
               (soc-advance 10)
               (setq advanced t))))

  (check "Part 1 SPSel EL1t +0x000 (SP_EL0, SPSR=4) vs EL1h +0x200 (SP_EL1, SPSR=5)"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-el1t-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1t-esr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1t-spsr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1t-sp+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1h-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1h-esr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1h-spsr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1h-sp+)))
         (list 1 +esr-brk-101+ 4 +sp0+
               1 +esr-brk-102+ 5 +sp1+))
  (check "Part 2 HCR_EL2.IMO=1 physical IRQ CNTV PPI 27 -> EL2 +0x480 despite PSTATE.I=1"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-el2-irq-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el2-iar+)))
         (list 1 27))
  (check "Part 3 Exclusive monitor: LDAXR->STLXR succeeds (0), across SVC+ERET fails (1)"
         (list (dev-dma-read32 (+ +el0-mb+ +mb0-ok-old+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-ok-st+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-ok-mem+))
               (dev-dma-read32 (+ +el1-mb+ +mb-svc20-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-svc20-esr+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-eret-old+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-eret-st+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-eret-mem+)))
         (list +excl-init+ 0 +excl-ok-val+
               1 +esr-svc-20+
               +excl-ok-val+ 1 +excl-ok-val+))
  (check "Zero unexpected faults, done, unmapped == 0"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-unexp+))
               (dev-dma-read32 (+ +el1-mb+ +mb-unexp-esr+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-done+))
               *soc-unmapped*)
         (list 0 0 +done-val+ 0))
  (format t "nx_ccplex_horizon_spsel_excl_imo: all passed~%"))

(run-test)
