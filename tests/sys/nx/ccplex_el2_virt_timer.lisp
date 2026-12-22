;;;; ccplex_el2_virt_timer.lisp - Slice 108 EL2 virtualization, CNTVOFF_EL2
;;;; virtual timer offset, CNTHP hypervisor physical timer (PPI 26),
;;;; HCR_EL2.IMO IRQ routing, HCR_EL2.VI virtual IRQ injection, ISR_EL1
;;;; reflection, CNTHCTL_EL2 trapping, and HVC #imm (EC=0x16) across
;;;; EL3 -> EL2h -> EL1h -> EL0t on T210 CCPLEX Core 0:
;;;;   1. Core 0 boots Secure EL3 (TZRAM), enables SysCtr0, sets SCR_EL3 =
;;;;      RW(10)|HCE(8)|NS(0) = 0x501 and HCR_EL2 = RW(31)|IMO(4)|FMO(3) =
;;;;      0x80000018, configures GIC-400 (all Grp1 NS; PPI 26 CNTHP and
;;;;      PPI 27 CNTV enabled), and ERETs to NS EL2h.
;;;;   2. NS EL2h writes CNTVOFF_EL2 = 1000, clears CNTHCTL_EL2 = 0 to trap
;;;;      NS EL1h CNTPCT_EL0 reads, arms CNTHP_TVAL_EL2 = 200 (PPI 26), and
;;;;      ERETs to NS EL1h with PSTATE.I = 1 masked.
;;;;   3. NS EL1h MRS CNTPCT_EL0 traps to VBAR_EL2+0x400 (EC=0x18); EL2h sets
;;;;      CNTHCTL_EL2 = 3 and ERETs to retry MRS CNTPCT_EL0. NS EL1h checks
;;;;      CNTPCT_EL0 - CNTVCT_EL0 == 1000 and arms CNTV_TVAL_EL0 = 500 (PPI 27).
;;;;   4. Harness advances SysCtr0 by 20 us (384 ticks >= 200, < 500). CNTHP
;;;;      PPI 26 overrides EL1h PSTATE.I = 1 via HCR_EL2.IMO and preempts to
;;;;      VBAR_EL2+0x480 (IAR=26, SPSR_EL2.M=5). EL2h disables CNTHP, writes
;;;;      EOIR=26, injects HCR_EL2.VI=1, and ERETs to NS EL1h.
;;;;   5. NS EL1h sees ISR_EL1.I == 1 while PSTATE.I == 1, then unmasks I
;;;;      (DAIFClr #2) and takes virtual IRQ to VBAR_EL1+0x280. The EL1h
;;;;      handler executes HVC #0x44 -> VBAR_EL2+0x400 (EC=0x16, ISS=0x44),
;;;;      which clears HCR_EL2.VI and ERETs back through EL1h.
;;;;   6. NS EL1h ERETs to NS EL0t with PSTATE.I = 1 masked. Harness advances
;;;;      SysCtr0 by 25 us (480 more ticks). CNTV PPI 27 overrides EL0t
;;;;      PSTATE.I = 1 via HCR_EL2.IMO and preempts to VBAR_EL2+0x480 (IAR=27,
;;;;      SPSR_EL2.M=0). EL2h disables CNTV, writes EOIR=27, and ERETs to EL0t.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-el2-virt-timer
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-el2-virt-timer)

;; SoC MMIO physical bases
(defconstant +gicd+    #x50041000)
(defconstant +gicc+    #x50042000)
(defconstant +car+     #x60006000)
(defconstant +flow+    #x60007000)
(defconstant +sb+      #x6000C000)
(defconstant +pmc+     #x7000E400)
(defconstant +sysctr0+ #x700F0000)
(defconstant +tzram+   #x7C010000)

;; DRAM layout (PA)
(defconstant +el2-entry+ #x80010000)
(defconstant +el1-entry+ #x80011000)
(defconstant +el0-entry+ #x80012000)
(defconstant +vbar2+     #x80014000)
(defconstant +vbar1+     #x80015000)
(defconstant +sp3+       #x80018000)
(defconstant +sp2+       #x80019000)
(defconstant +sp1+       #x8001A000)
(defconstant +sp0+       #x8001B000)
(defconstant +shared+    #x80020000)

;; Shared mailbox offsets from +shared+
(defconstant +mb-el2-cur+       #x00)
(defconstant +mb-el1-cur+       #x04)
(defconstant +mb-trap-cnt+      #x08)
(defconstant +mb-trap-ec+       #x0C)
(defconstant +mb-cnt-diff+      #x10)
(defconstant +mb-ready-cnthp+   #x14)
(defconstant +mb-cnthp-cnt+     #x18)
(defconstant +mb-cnthp-iar+     #x1C)
(defconstant +mb-cnthp-spsr-m+  #x20)
(defconstant +mb-isr-el1+       #x24)
(defconstant +mb-virq-cnt+      #x28)
(defconstant +mb-hvc-cnt+       #x2C)
(defconstant +mb-hvc-ec+        #x30)
(defconstant +mb-hvc-iss+       #x34)
(defconstant +mb-el0-ready+     #x38)
(defconstant +mb-cntv-cnt+      #x3C)
(defconstant +mb-cntv-iar+      #x40)
(defconstant +mb-cntv-spsr-m+   #x44)
(defconstant +mb-el0-cur+       #x48)
(defconstant +mb-done+          #x4C)

(defconstant +cntvoff-val+      1000)
(defconstant +hcr-base+         #x80000018) ; RW(31) | IMO(4) | FMO(3)
(defconstant +hcr-vi+           #x80000098) ; RW(31) | VI(7) | IMO(4) | FMO(3)
(defconstant +done-sentinel+    #xC0108D0E)

;; --- Minimal AArch64 assembler helpers -------------------------------------
(defparameter *cursor* 0)
(defun emit (w) (dev-dma-write32 *cursor* (logand w #xFFFFFFFF)) (incf *cursor* 4))
(defun emit-at (addr w) (dev-dma-write32 addr (logand w #xFFFFFFFF)))
(defun w32-mmio (addr v) (soc-write addr 4 (logand v #xFFFFFFFF)))

(defun a64-nop ()                #xD503201F)
(defun a64-dsb-sy ()             #xD5033F9F)
(defun a64-isb ()                #xD5033FDF)
(defun a64-eret ()               #xD69F03E0)
(defun a64-hvc (imm16)           (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-daifclr (imm)         (logior #xD50340FF (ash (logand imm #xF) 8)))
(defun a64-b (off-words)         (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-cbz-w (rt off-words)  (logior #x34000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-cmp-w-imm (rn imm)    (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b-eq (off-words)      (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm) (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-x (rd rn rm)      (logior #xCB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-and-w-imm-f (rd rn)   (logior #x12000C00 (ash rn 5) rd)) ; and wd, wn, #0xF
(defun a64-lsr-w (rd rn sh)      (logior #x53007C00 (ash (logand sh #x1F) 16) (ash rn 5) rd))
(defun a64-and-w-16b (rd rn)     (logior #x12003C00 (ash rn 5) rd)) ; and wd, wn, #0xFFFF
(defun a64-mov-x-sp (rd)         (logior #x91000000 (ash 31 5) rd))
(defun a64-mov-sp-x (rn)         (logior #x91000000 (ash rn 5) 31))
(defun a64-ldr-w (rt rn off)     (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)     (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-movz-w (rd imm16 hw)  (logior #x52800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk-w (rd imm16 hw)  (logior #x72800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))

;; System registers (verified against src/isa/arm/a64/sreg.lisp)
(defun a64-msr-scr-el3 (rt)       (logior #xD51E1100 rt))
(defun a64-msr-hcr-el2 (rt)       (logior #xD51C1100 rt))
(defun a64-msr-vbar-el3 (rt)      (logior #xD51EC000 rt))
(defun a64-msr-vbar-el2 (rt)      (logior #xD51CC000 rt))
(defun a64-msr-vbar-el1 (rt)      (logior #xD518C000 rt))
(defun a64-msr-elr-el3 (rt)       (logior #xD51E4020 rt))
(defun a64-msr-elr-el2 (rt)       (logior #xD51C4020 rt))
(defun a64-msr-elr-el1 (rt)       (logior #xD5184020 rt))
(defun a64-msr-spsr-el3 (rt)      (logior #xD51E4000 rt))
(defun a64-msr-spsr-el2 (rt)      (logior #xD51C4000 rt))
(defun a64-mrs-spsr-el2 (rt)      (logior #xD53C4000 rt))
(defun a64-msr-spsr-el1 (rt)      (logior #xD5184000 rt))
(defun a64-mrs-esr-el2 (rt)       (logior #xD53C5200 rt))
(defun a64-msr-sp-el2 (rt)        (logior #xD51E4100 rt)) ; (3 6 4 1 0)
(defun a64-msr-sp-el1 (rt)        (logior #xD51C4100 rt)) ; (3 4 4 1 0)
(defun a64-msr-sp-el0 (rt)        (logior #xD5184100 rt)) ; (3 0 4 1 0)
(defun a64-mrs-currentel (rt)     (logior #xD5384240 rt))
(defun a64-mrs-isr-el1 (rt)       (logior #xD538C100 rt))
(defun a64-mrs-cntpct-el0 (rt)    (logior #xD53BE020 rt))
(defun a64-mrs-cntvct-el0 (rt)    (logior #xD53BE040 rt))
(defun a64-msr-cntvoff-el2 (rt)   (logior #xD51CE060 rt))
(defun a64-msr-cnthctl-el2 (rt)   (logior #xD51CE100 rt))
(defun a64-msr-cnthp-tval-el2 (rt) (logior #xD51CE200 rt))
(defun a64-msr-cnthp-ctl-el2 (rt) (logior #xD51CE220 rt))
(defun a64-msr-cntv-tval-el0 (rt) (logior #xD51BE300 rt))
(defun a64-msr-cntv-ctl-el0 (rt)  (logior #xD51BE320 rt))

(defun emit-mov32 (rd val)
  (emit (a64-movz-w rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (unless (= hi 0)
      (emit (a64-movk-w rd hi 1)))))

(defun emit-w32 (base off val)
  (emit-mov32 14 base)
  (emit-mov32 15 val)
  (emit (a64-str-w 15 14 off)))

(defun emit-inc-mb (off)
  (emit-mov32 14 +shared+)
  (emit (a64-ldr-w 15 14 off))
  (emit (a64-add-w-imm 15 15 1))
  (emit (a64-str-w 15 14 off)))

(defun emit-store-mb (off reg)
  (emit-mov32 14 +shared+)
  (emit (a64-str-w reg 14 off)))

;; --- Code emission ---------------------------------------------------------
(defun emit-el3-boot ()
  (setq *cursor* +tzram+)
  (emit-mov32 0 +sp3+)
  (emit (a64-mov-sp-x 0))
  (emit-mov32 0 +sp2+)
  (emit (a64-msr-sp-el2 0))
  (emit-mov32 0 +sp1+)
  (emit (a64-msr-sp-el1 0))
  (emit-mov32 0 +vbar2+)
  (emit (a64-msr-vbar-el2 0))
  (emit-mov32 0 +vbar1+)
  (emit (a64-msr-vbar-el1 0))
  ;; SCR_EL3 = RW(10) | HCE(8) | NS(0) = 0x501
  (emit-mov32 0 #x501)
  (emit (a64-msr-scr-el3 0))
  ;; HCR_EL2 = RW(31) | IMO(4) | FMO(3) = 0x80000018
  (emit-mov32 0 +hcr-base+)
  (emit (a64-msr-hcr-el2 0))
  (emit (a64-isb))
  ;; Enable SysCtr0 for generic timers (CNTP/CNTV/CNTHP)
  (emit-w32 +sysctr0+ #x00 1)
  ;; Configure GIC-400: Core 0 banked GICD_IGROUPR0 = all Grp1 NS
  (emit-w32 +gicd+ #x080 #xFFFFFFFF)
  (emit-w32 +gicd+ #x084 #xFFFFFFFF)
  ;; Enable PPI 26 (CNTHP) and PPI 27 (CNTV)
  (emit-w32 +gicd+ #x100 #x0C000000)
  (emit-w32 +gicd+ #x000 3)    ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-w32 +gicc+ #x004 #xF8) ; GICC_PMR
  (emit-w32 +gicc+ #x000 3)    ; GICC_CTLR = EnableGrp0 | EnableGrp1 (Secure view)
  (emit (a64-dsb-sy))
  ;; ERET to NS EL2h (SPSR_EL3 = 0x3C9, DAIF masked)
  (emit-mov32 0 #x3C9)
  (emit (a64-msr-spsr-el3 0))
  (emit-mov32 0 +el2-entry+)
  (emit (a64-msr-elr-el3 0))
  (emit (a64-eret)))

(defun emit-el2-entry ()
  (setq *cursor* +el2-entry+)
  (emit (a64-mrs-currentel 0))
  (emit-store-mb +mb-el2-cur+ 0)
  ;; CNTVOFF_EL2 = 1000
  (emit-mov32 0 +cntvoff-val+)
  (emit (a64-msr-cntvoff-el2 0))
  ;; CNTHCTL_EL2 = 0 (trap EL1h CNTPCT_EL0 / CNTP_* accesses to EL2)
  (emit-mov32 0 0)
  (emit (a64-msr-cnthctl-el2 0))
  ;; Arm CNTHP (PPI 26) for 200 ticks ahead
  (emit-mov32 0 200)
  (emit (a64-msr-cnthp-tval-el2 0))
  (emit-mov32 0 1)
  (emit (a64-msr-cnthp-ctl-el2 0))
  (emit (a64-isb))
  ;; Drop to NS EL1h with PSTATE.I = 1 masked (SPSR_EL2 = 0x3C5)
  (emit-mov32 0 #x3C5)
  (emit (a64-msr-spsr-el2 0))
  (emit-mov32 0 +el1-entry+)
  (emit (a64-msr-elr-el2 0))
  (emit (a64-eret)))

(defun emit-vbar2 ()
  ;; Branch from vector slots (+0x400, +0x480) to spacious handlers (+0x800, +0x900)
  (emit-at (+ +vbar2+ #x400) (a64-b (ash #x400 -2)))
  (emit-at (+ +vbar2+ #x480) (a64-b (ash #x480 -2)))
  ;; Lower EL AArch64 sync handler at VBAR_EL2 + 0x800: EC=0x18 (CNTHCTL trap) or EC=0x16 (HVC)
  (setq *cursor* (+ +vbar2+ #x800))
  (emit (a64-mrs-esr-el2 1))
  (emit (a64-lsr-w 2 1 26))
  (emit (a64-cmp-w-imm 2 #x18))
  (let ((b-not-sys (a64-b-eq 0)) ; placeholder patched below
        (patch-sys *cursor*))
    (emit b-not-sys)
    ;; Not 0x18 -> check 0x16 (HVC)
    (emit (a64-cmp-w-imm 2 #x16))
    (let ((patch-end-hvc *cursor*))
      (emit (a64-b-eq 0))
      (emit (a64-eret))
      ;; HVC handler: record EC/ISS, clear HCR_EL2.VI, ERET
      (let ((hvc-lbl *cursor*))
        (emit-at patch-end-hvc (a64-b-eq (ash (- hvc-lbl patch-end-hvc) -2)))
        (emit-inc-mb +mb-hvc-cnt+)
        (emit-store-mb +mb-hvc-ec+ 2)
        (emit (a64-and-w-16b 3 1))
        (emit-store-mb +mb-hvc-iss+ 3)
        (emit-mov32 4 +hcr-base+)
        (emit (a64-msr-hcr-el2 4))
        (emit (a64-isb))
        (emit (a64-eret))))
    ;; Sysreg trap handler (CNTHCTL_EL2): enable EL1PCTEN|EL1PCEN (3), retry
    (let ((sys-lbl *cursor*))
      (emit-at patch-sys (a64-b-eq (ash (- sys-lbl patch-sys) -2)))
      (emit-inc-mb +mb-trap-cnt+)
      (emit-store-mb +mb-trap-ec+ 2)
      (emit-mov32 4 3)
      (emit (a64-msr-cnthctl-el2 4))
      (emit (a64-isb))
      (emit (a64-eret))))

  ;; Lower EL AArch64 IRQ handler at VBAR_EL2 + 0x900: PPI 26 (CNTHP) or PPI 27 (CNTV)
  (setq *cursor* (+ +vbar2+ #x900))
  (emit-mov32 10 +gicc+)
  (emit (a64-ldr-w 1 10 #x0C)) ; GICC_IAR
  (emit (a64-mrs-spsr-el2 3))
  (emit (a64-and-w-imm-f 3 3)) ; SPSR_EL2.M
  (emit (a64-cmp-w-imm 1 26))
  (let ((patch-26 *cursor*))
    (emit (a64-b-eq 0))
    ;; Check PPI 27 (CNTV)
    (emit (a64-cmp-w-imm 1 27))
    (let ((patch-27 *cursor*))
      (emit (a64-b-eq 0))
      (emit (a64-str-w 1 10 #x10))
      (emit (a64-eret))
      ;; PPI 27 handler
      (let ((lbl27 *cursor*))
        (emit-at patch-27 (a64-b-eq (ash (- lbl27 patch-27) -2)))
        (emit-mov32 4 0)
        (emit (a64-msr-cntv-ctl-el0 4))
        (emit (a64-str-w 1 10 #x10)) ; GICC_EOIR = 27
        (emit-inc-mb +mb-cntv-cnt+)
        (emit-store-mb +mb-cntv-iar+ 1)
        (emit-store-mb +mb-cntv-spsr-m+ 3)
        (emit (a64-eret))))
    ;; PPI 26 handler: disable CNTHP, EOIR, inject virtual IRQ (HCR_EL2.VI = 1)
    (let ((lbl26 *cursor*))
      (emit-at patch-26 (a64-b-eq (ash (- lbl26 patch-26) -2)))
      (emit-mov32 4 0)
      (emit (a64-msr-cnthp-ctl-el2 4))
      (emit (a64-str-w 1 10 #x10)) ; GICC_EOIR = 26
      (emit-inc-mb +mb-cnthp-cnt+)
      (emit-store-mb +mb-cnthp-iar+ 1)
      (emit-store-mb +mb-cnthp-spsr-m+ 3)
      (emit-mov32 4 +hcr-vi+)
      (emit (a64-msr-hcr-el2 4))
      (emit (a64-isb))
      (emit (a64-eret)))))

(defun emit-vbar1 ()
  ;; Current EL with SPx IRQ (VBAR_EL1 + 0x280): virtual IRQ injected by EL2
  (setq *cursor* (+ +vbar1+ #x280))
  (emit-inc-mb +mb-virq-cnt+)
  (emit (a64-hvc #x44)) ; request EL2 to clear HCR_EL2.VI
  (emit (a64-eret)))

(defun emit-el1-entry ()
  (setq *cursor* +el1-entry+)
  (emit (a64-mrs-currentel 0))
  (emit-store-mb +mb-el1-cur+ 0)
  ;; Traps to EL2 on first try (CNTHCTL_EL2.EL1PCTEN == 0), retries and succeeds
  (emit (a64-mrs-cntpct-el0 1))
  (emit (a64-mrs-cntvct-el0 2))
  (emit (a64-sub-x 3 1 2))
  (emit-store-mb +mb-cnt-diff+ 3)
  ;; Arm CNTV (PPI 27) for 500 virtual ticks ahead (uses CNTVCT_EL0)
  (emit-mov32 0 500)
  (emit (a64-msr-cntv-tval-el0 0))
  (emit-mov32 0 1)
  (emit (a64-msr-cntv-ctl-el0 0))
  ;; Signal ready for CNTHP while PSTATE.I = 1 remains masked
  (emit-w32 +shared+ +mb-ready-cnthp+ 1)
  (let ((loop-cnthp *cursor*))
    (emit-mov32 14 +shared+)
    (emit (a64-ldr-w 15 14 +mb-cnthp-cnt+))
    (emit (a64-cbz-w 15 (ash (- loop-cnthp *cursor*) -2))))
  ;; Back from EL2 after CNTHP: HCR_EL2.VI is set, PSTATE.I is still 1
  (emit (a64-mrs-isr-el1 4))
  (emit-store-mb +mb-isr-el1+ 4)
  ;; Unmask I (DAIFClr #2) -> immediately takes virtual IRQ to VBAR_EL1+0x280
  (emit (a64-daifclr 2))
  (emit (a64-isb))
  ;; Drop to NS EL0t with PSTATE.I = 1 masked (SPSR_EL1 = 0x3C0)
  (emit-mov32 0 +sp0+)
  (emit (a64-msr-sp-el0 0))
  (emit-mov32 0 #x3C0)
  (emit (a64-msr-spsr-el1 0))
  (emit-mov32 0 +el0-entry+)
  (emit (a64-msr-elr-el1 0))
  (emit (a64-eret)))

(defun emit-el0-entry ()
  (setq *cursor* +el0-entry+)
  ;; Note: CurrentEL is EL1+ only in ARMv8-A (EL0 verified by SPSR_EL2.M == 0 on CNTV preemption)
  (emit-w32 +shared+ +mb-el0-ready+ 1)
  (let ((loop-cntv *cursor*))
    (emit-mov32 14 +shared+)
    (emit (a64-ldr-w 15 14 +mb-cntv-cnt+))
    (emit (a64-cbz-w 15 (ash (- loop-cntv *cursor*) -2))))
  (emit-w32 +shared+ +mb-done+ +done-sentinel+)
  (emit (a64-b 0)))

;; --- Test harness ----------------------------------------------------------
(defun mb (off) (dev-dma-read32 (+ +shared+ off)))

(defun check (label got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" label got want))
  (format t "ok ~A~%" label))

(defun run-until-mb (off want max-steps)
  (let ((i 0))
    (loop while (and (< i max-steps) (/= (mb off) want)) do
      (ccplex-step)
      (incf i))
    (unless (= (mb off) want)
      (error "TIMEOUT after ~D steps (mb[~X]=#x~X want #x~X cnthp=~D iar=~D isr=#x~X virq=~D hvc=~D)"
             max-steps off (mb off) want (mb #x18) (mb #x1C) (mb #x24) (mb #x28) (mb #x2C)))))

(defun test-el2-virt-timer ()
  (soc-reset)
  (ccplex-reset)
  ;; Clear shared mailbox and vectors
  (dotimes (i 64) (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  (emit-el3-boot)
  (emit-el2-entry)
  (emit-vbar2)
  (emit-vbar1)
  (emit-el1-entry)
  (emit-el0-entry)
  ;; Enable SysCtr0 and advance 100 us (1920 ticks > CNTVOFF_EL2=1000) before boot
  (w32-mmio +sysctr0+ 1)
  (soc-advance 100)
  ;; Power Core 0 (CRAIL=0, C0NC=15, CE0=14) and release at TZRAM
  (w32-mmio (+ +pmc+ #x30) (logior #x100 0))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 15))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 14))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  ;; Phase 1-2: run until EL1h traps CNTPCT_EL0, reads CNTVCT_EL0, arms CNTV, signals ready
  (run-until-mb +mb-ready-cnthp+ 1 1000)
  (check "EL2h/EL1h privilege transition and CNTHCTL_EL2 trap (EC=0x18)"
         (list (mb +mb-el2-cur+) (mb +mb-el1-cur+) (mb +mb-trap-cnt+) (mb +mb-trap-ec+))
         '(8 4 1 #x18))
  (check "CNTVCT_EL0 reflects CNTVOFF_EL2 = 1000 offset"
         (mb +mb-cnt-diff+)
         +cntvoff-val+)
  ;; Phase 3: advance 20 us (384 ticks >= 200 CNTHP, < 500 CNTV)
  (soc-advance 20)
  (run-until-mb +mb-el0-ready+ 1 1000)
  (check "CNTHP PPI 26 routed to EL2h via HCR_EL2.IMO over EL1h PSTATE.I=1"
         (list (mb +mb-cnthp-cnt+) (mb +mb-cnthp-iar+) (mb +mb-cnthp-spsr-m+))
         '(1 26 5))
  ;; Phase 4: ISR_EL1.I reflected virtual IRQ and HVC #0x44 cleared HCR_EL2.VI
  (check "ISR_EL1.I=1 virtual IRQ delivery and HVC #0x44 (EC=0x16) clear"
         (list (mb +mb-isr-el1+) (mb +mb-virq-cnt+) (mb +mb-hvc-cnt+) (mb +mb-hvc-ec+) (mb +mb-hvc-iss+))
         '(#x80 1 1 #x16 #x44))
  ;; Phase 5: advance 25 us (480 more ticks; total ~864 >= 500 CNTV) while in EL0t
  (soc-advance 25)
  (run-until-mb +mb-done+ +done-sentinel+ 1000)
  (check "CNTV PPI 27 preempts NS EL0t (SPSR_EL2.M=0) to EL2h via HCR_EL2.IMO"
         (list (mb +mb-el0-cur+) (mb +mb-cntv-cnt+) (mb +mb-cntv-iar+) (mb +mb-cntv-spsr-m+))
         '(0 1 27 0))
  (check "no unmapped SoC accesses" *soc-unmapped* 0))

(test-el2-virt-timer)
(format t "nx_ccplex_el2_virt_timer: all passed~%")
