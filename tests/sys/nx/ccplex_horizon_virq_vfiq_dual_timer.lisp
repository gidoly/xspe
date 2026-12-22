;;;; ccplex_horizon_virq_vfiq_dual_timer.lisp - Slice 204 Horizon OS Hypervisor
;;;; virtual interrupt injection (HCR_EL2.IMO+VI vIRQ / FMO+VF vFIQ to NS EL1
;;;; +0x280/+0x300) and dual timer (CNTP PPI 30 + CNTV PPI 27) scheduling.
;;;; Live Core 0 Secure EL3 -> NS EL2h (VBAR_EL2 1-insn stub + handler at +0x800)
;;;; -> NS EL1h (4 KiB split MMU, TTBR0_EL1 ASID=1, VBAR_EL1 1-insn stubs for
;;;; +0x280 IRQ, +0x300 FIQ, +0x400 Lower-EL Sync -> handlers at +0x800+):
;;;;   Part 1 (Virtual IRQ HCR_EL2.IMO=1, VI=1): EL1h unmasks PSTATE.I=0 and
;;;;     issues HVC #0x1 -> EL2 sets HCR_EL2=#x80000090 (RW|VI|IMO) and ERETs ->
;;;;     EL1h immediately takes vIRQ at VBAR_EL1+0x280, records count, calls
;;;;     HVC #0x2 so EL2 clears VI=0, IMO=0, and ERETs cleanly.
;;;;   Part 2 (Virtual FIQ HCR_EL2.FMO=1, VF=1): EL1h unmasks PSTATE.F=0 and
;;;;     issues HVC #0x3 -> EL2 sets HCR_EL2=#x80000048 (RW|VF|FMO) and ERETs ->
;;;;     EL1h immediately takes vFIQ at VBAR_EL1+0x300, records count, calls
;;;;     HVC #0x4 so EL2 clears VF=0, FMO=0, and ERETs cleanly.
;;;;   Part 3 (Dual Timer CNTP PPI 30 + CNTV PPI 27): With SYSCTR enabled and
;;;;     GICv2 Group 1 NS PPIs 27 & 30 enabled, EL1h arms CNTP_TVAL_EL0=40 +
;;;;     CNTP_CTL_EL0=1 and CNTV_TVAL_EL0=80 + CNTV_CTL_EL0=1, unmasks PSTATE.I=0,
;;;;     and (soc-advance 10) fires both -> EL1h +0x280 receives BOTH
;;;;     GICC_IAR==30 (CNTP) and GICC_IAR==27 (CNTV), disables each timer,
;;;;     writes GICC_EOIR, and finishes with zero unexpected faults and
;;;;     *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-ccplex-horizon-virq-vfiq-dual-timer
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-horizon-virq-vfiq-dual-timer)

;; SoC MMIO physical bases
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)

;; Identity-mapped 4 KiB split MMU DRAM layout (ASID=1)
;; Collision-free 64-entry TLB slots across all active EL1 pages:
;;   idx 16: +el1-entry+   (0x80010000)
;;   idx 20: +vbar-el1-pa+ (0x80014000)
;;   idx 26: +sp1+         (0x8001A000)
;;   idx 32: +el1-mb+      (0x80020000)
;; EL2/EL3 run in physical space (MMU off):
;;   +sp3+         = 0x80018000
;;   +sp2+         = 0x8001C000
;;   +vbar-el2-pa+ = 0x80050000
;;   +el2-entry+   = 0x80052000
(defconstant +el1-entry+    #x80010000)
(defconstant +vbar-el1-pa+  #x80014000)
(defconstant +sp3+          #x80018000)
(defconstant +sp1+          #x8001A000)
(defconstant +sp2+          #x8001C000)
(defconstant +el1-mb+       #x80020000)
(defconstant +pt-l1+        #x80040000)
(defconstant +pt-l2+        #x80041000)
(defconstant +pt-l3-el1+    #x80042000)
(defconstant +vbar-el2-pa+  #x80050000)
(defconstant +el2-entry+    #x80052000)
(defconstant +sp0+          #x80213000)

;; Page-table descriptors (T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, IPS=0)
(defconstant +tcr-base+     #x0000000080190019)
(defconstant +pte-table+    #x3)
(defconstant +pte-el1-attr+ #x703) ; AF=1, SH=3, AP=00 (EL1 RW)
(defconstant +sctlr-base+   #x01005) ; M(0) | C(2) | I(12)
(defconstant +asid-1+       1)

;; SCR_EL3 / HCR_EL2 control values
(defconstant +scr-ns-hce-rw+ #x501)      ; RW(10) | HCE(8) | NS(0)
(defconstant +hcr-rw+        #x80000000) ; RW(31)
(defconstant +hcr-rw-vi-imo+ #x80000090) ; RW(31) | VI(7) | IMO(4)
(defconstant +hcr-rw-vf-fmo+ #x80000048) ; RW(31) | VF(6) | FMO(3)

;; Expected ESR values for HVC #1..#4 (EC=0x16, IL=1 << 25)
(defconstant +esr-hvc-1+ #x5A000001)
(defconstant +esr-hvc-2+ #x5A000002)
(defconstant +esr-hvc-3+ #x5A000003)
(defconstant +esr-hvc-4+ #x5A000004)

(defconstant +done-val+ #xC0204D0E)

;; Shared mailbox layout (+el1-mb+)
(defconstant +mb-unexp+      #x00)
(defconstant +mb-unexp-esr+  #x04)
(defconstant +mb-phase+      #x08)
(defconstant +mb-hvc-cnt+    #x0C)
(defconstant +mb-virq-cnt+   #x10)
(defconstant +mb-vfiq-cnt+   #x14)
(defconstant +mb-arm-timers+ #x18)
(defconstant +mb-cntp-cnt+   #x1C)
(defconstant +mb-cntp-iar+   #x20)
(defconstant +mb-cntv-cnt+   #x24)
(defconstant +mb-cntv-iar+   #x28)
(defconstant +mb-done+       #x2C)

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
(defun a64-hvc (imm16)           (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)         (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)      (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)      (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm) (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)         (logior #x91000000 (ash rn 5) 31))
(defun a64-ldr-w (rt rn off)     (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)     (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-cmp-w-imm (rn imm)    (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-movz (rd imm16 hw)    (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)    (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-msr-daifset (imm4)    (logior #xD50340DF (ash (logand imm4 #xF) 8)))
(defun a64-msr-daifclr (imm4)    (logior #xD50340FF (ash (logand imm4 #xF) 8)))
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

(defun emit-cmp-eq-branch (reg want tmp)
  (emit-imm64 tmp want)
  (emit (logior #xEB00001F (ash tmp 16) (ash reg 5))) ; CMP xreg, xtmp
  (let ((br-pos *cursor*))
    (emit 0)
    br-pos))

;; 4 KiB L1 -> L2 -> L3 identity-mapped page table for EL1 pages
(defun build-page-tables ()
  (dotimes (i 512)
    (w64-dma (+ +pt-l1+ (* i 8)) 0)
    (w64-dma (+ +pt-l2+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-el1+ (* i 8)) 0))
  (w64-dma (+ +pt-l1+ (* 2 8)) (logior +pt-l2+ +pte-table+))
  (w64-dma (+ +pt-l2+ (* 0 8)) (logior +pt-l3-el1+ +pte-table+))
  (loop for idx from 16 to 47
        for pa = (+ #x80000000 (* idx #x1000))
        do (w64-dma (+ +pt-l3-el1+ (* idx 8)) (logior pa +pte-el1-attr+)))
  ;; Map VA #x80030000 (L3[48]) -> PA +gicc+ (#x50042000) so EL1h IRQ handler can read GICC_IAR/EOIR
  (w64-dma (+ +pt-l3-el1+ (* 48 8)) (logior +gicc+ +pte-el1-attr+)))

;; Secure EL3 stub: configure GICv2 Group 1 NS for PPI 27 & 30, drop to NS EL2h
(defun emit-el3-stub ()
  (setq *cursor* +tzram+)
  (emit-imm64 0 +sp3+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 19200000)                ; CNTFRQ_EL0 = 19.2 MHz
  (emit (a64-msr 3 3 14 0 0 0))
  ;; Configure GICv2 Distributor & CPU Interface for Group 1 NS PPI 27 (CNTV) & PPI 30 (CNTP)
  (emit-imm64 8 +gicd+)
  (emit-imm64 9 #xFFFFFFFF)
  (emit (a64-str-w 9 8 #x080))           ; GICD_IGROUPR0 = all Group 1 NS
  (emit-imm64 9 3)
  (emit (a64-str-w 9 8 #x000))           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm64 9 (logior (ash 1 27) (ash 1 30)))
  (emit (a64-str-w 9 8 #x100))           ; GICD_ISENABLER0 = PPI 27 | PPI 30
  (emit-imm64 8 +gicc+)
  (emit-imm64 9 #xFF)
  (emit (a64-str-w 9 8 #x004))           ; GICC_PMR = 0xFF
  (emit-imm64 9 3)
  (emit (a64-str-w 9 8 #x000))           ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Install VBAR_EL2, SCR_EL3 = RW | HCE | NS, drop to NS EL2h
  (emit-imm64 0 +vbar-el2-pa+)
  (emit (a64-msr 3 4 12 0 0 0))          ; VBAR_EL2
  (emit-imm64 0 +scr-ns-hce-rw+)         ; SCR_EL3.RW=1 | HCE=1 | NS=1
  (emit (a64-msr 3 6 1 1 0 0))
  (emit-imm64 0 #x3C9)                   ; SPSR_EL3: EL2h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-imm64 0 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; NS EL2h entry: set SP_EL2, HCR_EL2 = RW, drop to NS EL1h
(defun emit-el2-entry ()
  (setq *cursor* +el2-entry+)
  (emit-imm64 0 +sp2+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +hcr-rw+)                ; HCR_EL2.RW=1 (IMO=0, FMO=0, VI=0, VF=0)
  (emit (a64-msr 3 4 1 1 0 0))
  (emit-imm64 0 3)                       ; CNTHCTL_EL2: EL1PCEN=1 | EL1PCTEN=1
  (emit (a64-msr 3 4 14 1 0 0))
  (emit-imm64 0 #x3C5)                   ; SPSR_EL2: EL1h, DAIF masked
  (emit (a64-msr 3 4 4 0 0 0))
  (emit-imm64 0 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; VBAR_EL2: 1-insn stub at +0x400 (Lower-EL AArch64 Sync) -> handler at +0x800
;; Dispatches HVC #1..#4 to set/clear HCR_EL2.IMO+VI and FMO+VF.
(defun emit-vbar-el2 ()
  (emit-at (+ +vbar-el2-pa+ #x400) (a64-b (ash #x400 -2)))
  (setq *cursor* (+ +vbar-el2-pa+ #x800))
  (emit-imm64 26 +el1-mb+)
  (emit (a64-mrs 3 4 5 2 0 25))          ; X25 = ESR_EL2
  (let ((b1 (emit-cmp-eq-branch 25 +esr-hvc-1+ 27))
        (b2 (emit-cmp-eq-branch 25 +esr-hvc-2+ 27))
        (b3 (emit-cmp-eq-branch 25 +esr-hvc-3+ 27))
        (b4 (emit-cmp-eq-branch 25 +esr-hvc-4+ 27)))
    ;; Unexpected EL2 exception
    (emit (a64-ldr-w 28 26 +mb-unexp+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-str-w 28 26 +mb-unexp+))
    (emit (a64-str-w 25 26 +mb-unexp-esr+))
    (emit (a64-b 0))
    ;; HVC #1: set HCR_EL2 = RW | VI | IMO
    (let ((l1 *cursor*))
      (emit-at b1 (a64-b-eq (ash (- l1 b1) -2)))
      (emit-imm64 28 +hcr-rw-vi-imo+)
      (emit (a64-msr 3 4 1 1 0 28))
      (emit (a64-ldr-w 28 26 +mb-hvc-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-str-w 28 26 +mb-hvc-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; HVC #2: clear VI=0, IMO=0
    (let ((l2 *cursor*))
      (emit-at b2 (a64-b-eq (ash (- l2 b2) -2)))
      (emit-imm64 28 +hcr-rw+)
      (emit (a64-msr 3 4 1 1 0 28))
      (emit (a64-ldr-w 28 26 +mb-hvc-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-str-w 28 26 +mb-hvc-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; HVC #3: set HCR_EL2 = RW | VF | FMO
    (let ((l3 *cursor*))
      (emit-at b3 (a64-b-eq (ash (- l3 b3) -2)))
      (emit-imm64 28 +hcr-rw-vf-fmo+)
      (emit (a64-msr 3 4 1 1 0 28))
      (emit (a64-ldr-w 28 26 +mb-hvc-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-str-w 28 26 +mb-hvc-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; HVC #4: clear VF=0, FMO=0
    (let ((l4 *cursor*))
      (emit-at b4 (a64-b-eq (ash (- l4 b4) -2)))
      (emit-imm64 28 +hcr-rw+)
      (emit (a64-msr 3 4 1 1 0 28))
      (emit (a64-ldr-w 28 26 +mb-hvc-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-str-w 28 26 +mb-hvc-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))))

;; NS EL1h entry: enable 4 KiB split MMU, run Parts 1, 2, 3
(defun emit-el1-entry ()
  (setq *cursor* +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +sp0+)
  (emit (a64-msr 3 0 4 1 0 0))           ; SP_EL0
  (emit-imm64 0 +vbar-el1-pa+)
  (emit (a64-msr 3 0 12 0 0 0))          ; VBAR_EL1
  ;; Configure and enable 4 KiB split MMU (TTBR0_EL1 ASID=1)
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

  ;; Part 1: Virtual IRQ (HCR_EL2.IMO=1, VI=1) -> VBAR_EL1+0x280
  (emit-imm64 16 +el1-mb+)
  (emit-imm64 1 1)
  (emit (a64-str-w 1 16 +mb-phase+))
  (emit (a64-msr-daifclr 2))             ; PSTATE.I = 0
  (emit (a64-hvc 1))                     ; EL2 sets HCR_EL2.IMO=1, VI=1 and ERETs
  (let ((spin1 *cursor*))
    (emit (a64-ldr-w 2 16 +mb-virq-cnt+))
    (emit (a64-cmp-w-imm 2 1))
    (emit (a64-b-ne (ash (- spin1 *cursor*) -2))))
  (emit (a64-msr-daifset 3))             ; mask I and F before Part 2

  ;; Part 2: Virtual FIQ (HCR_EL2.FMO=1, VF=1) -> VBAR_EL1+0x300
  (emit-imm64 1 2)
  (emit (a64-str-w 1 16 +mb-phase+))
  (emit (a64-msr-daifclr 1))             ; PSTATE.F = 0
  (emit (a64-hvc 3))                     ; EL2 sets HCR_EL2.FMO=1, VF=1 and ERETs
  (let ((spin2 *cursor*))
    (emit (a64-ldr-w 2 16 +mb-vfiq-cnt+))
    (emit (a64-cmp-w-imm 2 1))
    (emit (a64-b-ne (ash (- spin2 *cursor*) -2))))
  (emit (a64-msr-daifset 3))             ; mask I and F before Part 3

  ;; Part 3: Dual Timer CNTP PPI 30 (TVAL=40) + CNTV PPI 27 (TVAL=80)
  (emit-imm64 1 3)
  (emit (a64-str-w 1 16 +mb-phase+))
  (emit-imm64 1 40)
  (emit (a64-msr 3 3 14 2 0 1))          ; CNTP_TVAL_EL0 = 40
  (emit-imm64 1 1)
  (emit (a64-msr 3 3 14 2 1 1))          ; CNTP_CTL_EL0 = 1 (ENABLE=1, IMASK=0)
  (emit-imm64 1 80)
  (emit (a64-msr 3 3 14 3 0 1))          ; CNTV_TVAL_EL0 = 80
  (emit-imm64 1 1)
  (emit (a64-msr 3 3 14 3 1 1))          ; CNTV_CTL_EL0 = 1 (ENABLE=1, IMASK=0)
  (emit (a64-dsb-sy))
  (emit (a64-str-w 1 16 +mb-arm-timers+))
  (emit (a64-msr-daifclr 2))             ; PSTATE.I = 0
  (let ((spin3 *cursor*))
    (emit (a64-ldr-w 2 16 +mb-cntp-cnt+))
    (emit (a64-cmp-w-imm 2 1))
    (emit (a64-b-ne (ash (- spin3 *cursor*) -2)))
    (emit (a64-ldr-w 2 16 +mb-cntv-cnt+))
    (emit (a64-cmp-w-imm 2 1))
    (emit (a64-b-ne (ash (- spin3 *cursor*) -2))))
  (emit (a64-dsb-sy))
  (emit-imm64 8 +done-val+)
  (emit (a64-str-w 8 16 +mb-done+))
  (emit (a64-b 0)))

;; VBAR_EL1: 1-insn stubs for +0x280 IRQ, +0x300 FIQ, +0x400 Lower-EL Sync
;; routing to handlers at +0x800, +0x8C0, +0x940.
(defun emit-vbar-el1 ()
  (emit-at (+ +vbar-el1-pa+ #x280) (a64-b (ash #x580 -2)))
  (emit-at (+ +vbar-el1-pa+ #x300) (a64-b (ash #x5C0 -2)))
  (emit-at (+ +vbar-el1-pa+ #x400) (a64-b (ash #x540 -2)))

  ;; +0x800: EL1h IRQ handler (Part 1 vIRQ, Part 3 CNTP PPI 30 & CNTV PPI 27)
  (setq *cursor* (+ +vbar-el1-pa+ #x800))
  (emit-imm64 20 +el1-mb+)
  (emit (a64-ldr-w 21 20 +mb-phase+))
  (emit (a64-cmp-w-imm 21 1))
  (let ((b-phys *cursor*))
    (emit 0)
    ;; Phase 1: virtual IRQ
    (emit (a64-ldr-w 22 20 +mb-virq-cnt+))
    (emit (a64-add-w-imm 22 22 1))
    (emit (a64-str-w 22 20 +mb-virq-cnt+))
    (emit (a64-hvc 2))                   ; EL2 clears VI=0, IMO=0
    (emit (a64-isb))
    (emit (a64-eret))
    ;; Phase 3: physical timer IRQ (CNTP 30 / CNTV 27)
    (let ((phys *cursor*))
      (emit-at b-phys (a64-b-ne (ash (- phys b-phys) -2)))
      (emit-imm64 21 #x80030000)         ; mapped VA for GICC (#x50042000)
      (emit (a64-ldr-w 22 21 #x00C))     ; W22 = GICC_IAR
      (emit (a64-cmp-w-imm 22 30))
      (let ((b-not-30 *cursor*))
        (emit 0)
        ;; PPI 30: CNTP
        (emit (a64-msr 3 3 14 2 1 31))   ; CNTP_CTL_EL0 = 0
        (emit (a64-ldr-w 23 20 +mb-cntp-cnt+))
        (emit (a64-add-w-imm 23 23 1))
        (emit (a64-str-w 23 20 +mb-cntp-cnt+))
        (emit (a64-str-w 22 20 +mb-cntp-iar+))
        (emit (a64-str-w 22 21 #x010))   ; GICC_EOIR = W22
        (emit (a64-isb))
        (emit (a64-eret))
        (let ((chk-27 *cursor*))
          (emit-at b-not-30 (a64-b-ne (ash (- chk-27 b-not-30) -2)))
          (emit (a64-cmp-w-imm 22 27))
          (let ((b-bad *cursor*))
            (emit 0)
            ;; PPI 27: CNTV
            (emit (a64-msr 3 3 14 3 1 31)) ; CNTV_CTL_EL0 = 0
            (emit (a64-ldr-w 23 20 +mb-cntv-cnt+))
            (emit (a64-add-w-imm 23 23 1))
            (emit (a64-str-w 23 20 +mb-cntv-cnt+))
            (emit (a64-str-w 22 20 +mb-cntv-iar+))
            (emit (a64-str-w 22 21 #x010)) ; GICC_EOIR = W22
            (emit (a64-isb))
            (emit (a64-eret))
            (let ((bad *cursor*))
              (emit-at b-bad (a64-b-ne (ash (- bad b-bad) -2)))
              (emit (a64-ldr-w 23 20 +mb-unexp+))
              (emit (a64-add-w-imm 23 23 1))
              (emit (a64-str-w 23 20 +mb-unexp+))
              (emit (a64-str-w 22 20 +mb-unexp-esr+))
              (emit (a64-b 0))))))))

  ;; +0x8C0: EL1h FIQ handler (Part 2 vFIQ)
  (setq *cursor* (+ +vbar-el1-pa+ #x8C0))
  (emit-imm64 20 +el1-mb+)
  (emit (a64-ldr-w 22 20 +mb-vfiq-cnt+))
  (emit (a64-add-w-imm 22 22 1))
  (emit (a64-str-w 22 20 +mb-vfiq-cnt+))
  (emit (a64-hvc 4))                     ; EL2 clears VF=0, FMO=0
  (emit (a64-isb))
  (emit (a64-eret))

  ;; +0x940: Lower-EL Sync stub handler (unexpected)
  (setq *cursor* (+ +vbar-el1-pa+ #x940))
  (emit-imm64 20 +el1-mb+)
  (emit (a64-mrs 3 0 5 2 0 21))          ; ESR_EL1
  (emit (a64-ldr-w 22 20 +mb-unexp+))
  (emit (a64-add-w-imm 22 22 1))
  (emit (a64-str-w 22 20 +mb-unexp+))
  (emit (a64-str-w 21 20 +mb-unexp-esr+))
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
    (emit-at (+ +el1-mb+ (* i 4)) 0))

  (build-page-tables)
  (emit-el3-stub)
  (emit-el2-entry)
  (emit-vbar-el2)
  (emit-el1-entry)
  (emit-vbar-el1)

  ;; Release CCPLEX core 0 from TZRAM (EL3 -> NS EL2h -> NS EL1h)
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
                     (/= (dev-dma-read32 (+ +el1-mb+ +mb-done+)) +done-val+))
          do (ccplex-step)
             (incf steps)
             (when (and (not advanced)
                        (= (dev-dma-read32 (+ +el1-mb+ +mb-arm-timers+)) 1))
               (soc-advance 10)
               (setq advanced t))))

  (check "Part 1 Virtual IRQ HCR_EL2.IMO+VI -> NS EL1h +0x280 (cleared via HVC #2)"
         (dev-dma-read32 (+ +el1-mb+ +mb-virq-cnt+))
         1)
  (check "Part 2 Virtual FIQ HCR_EL2.FMO+VF -> NS EL1h +0x300 (cleared via HVC #4)"
         (dev-dma-read32 (+ +el1-mb+ +mb-vfiq-cnt+))
         1)
  (check "Part 3 Dual Timer CNTP PPI 30 + CNTV PPI 27 -> NS EL1h +0x280"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-cntp-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-cntp-iar+))
               (dev-dma-read32 (+ +el1-mb+ +mb-cntv-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-cntv-iar+)))
         (list 1 30 1 27))
  (check "HVC count, zero unexpected faults, done, unmapped == 0"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-hvc-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-unexp+))
               (dev-dma-read32 (+ +el1-mb+ +mb-unexp-esr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-done+))
               *soc-unmapped*)
         (list 4 0 0 +done-val+ 0))
  (format t "nx_ccplex_horizon_virq_vfiq_dual_timer: all passed~%"))

(run-test)
