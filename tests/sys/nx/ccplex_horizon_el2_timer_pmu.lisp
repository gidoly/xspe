;;;; ccplex_horizon_el2_timer_pmu.lisp - Slice 173: Live Horizon AArch64
;;;;   Cortex-A57 Hypervisor Timer & Counter Virtualization + PMU Cycle Counter:
;;;;   - Host enables SYSCTR0_CNTCR=1 (#x700F0000) so CNTPCT/CNTVCT/CNTHP tick.
;;;;   - Secure EL3 (+tzram-c0+ = #x7C010000):
;;;;     - Sets CNTFRQ_EL0=19200000, SCR_EL3=#x501 (RW|HCE|NS), HCR_EL2=#x80000000 (RW).
;;;;     - Configures GICv2 Group 1 IRQ delivery for PPI 26 (CNTHP).
;;;;     - Records CurrentEL (12), ERETs to NS EL2h (SPSR=#x9, DAIF clear).
;;;;   - NS EL2h (+el2-entry-pa+ = #x80001000):
;;;;     - Installs VBAR_EL2 (+vbar-el2-pa+):
;;;;       - +0x200: unexpected EL2 sync -> records ESR_EL2 to +off-el2-bad-esr+, parks.
;;;;       - +0x280: EL2h IRQ -> reads GICC_IAR (expects PPI 26), reads CNTHP_CTL_EL2
;;;;         (ISTATUS=1), disables CNTHP_CTL_EL2=2, writes GICC_EOIR, increments
;;;;         +off-hp-irq-cnt+, ERETs.
;;;;       - +0x400: Lower EL AArch64 Sync -> handles CNTHCTL_EL2 traps (EC=#x18):
;;;;         trap 1 clears EL1PCTEN trap by setting CNTHCTL_EL2=2;
;;;;         trap 2 clears EL1PCEN trap by setting CNTHCTL_EL2=3; ERETs.
;;;;     - Programs CNTVOFF_EL2 = +cntvoff-val+ (#x1000), reads back CNTVOFF_EL2,
;;;;       brackets CNTVCT_EL0 between two CNTPCT_EL0 reads to prove
;;;;       CNTVCT_EL0 == CNTPCT_EL0 - CNTVOFF_EL2.
;;;;     - Arms CNTHP_TVAL_EL2=4, CNTHP_CTL_EL2=1 and waits for PPI 26 IRQ.
;;;;     - Sets CNTHCTL_EL2=0 (EL1PCTEN=0, EL1PCEN=0) to trap NS EL1 physical
;;;;       counter & timer accesses to EL2, records CurrentEL (8), ERETs to NS EL1h.
;;;;   - NS EL1h (+el1-boot-pa+ = #x80011000):
;;;;     - Installs VBAR_EL1 (+vbar-el1-pa+) catching unexpected faults.
;;;;     - Reads CNTPCT_EL0 -> traps to EL2 (trap 1, EC=#x18), resumes after EL2 enables EL1PCTEN.
;;;;     - Reads CNTP_CTL_EL0 -> traps to EL2 (trap 2, EC=#x18), resumes after EL2 enables EL1PCEN.
;;;;     - Sets CNTKCTL_EL1=2 (EL0VCTEN=1).
;;;;     - Configures PMU: PMUSERENR_EL0=1 (EN=1), PMCNTENSET_EL0=#x80000000,
;;;;       PMCR_EL0=5 (E=1|C=1), reads back all three.
;;;;     - Records CurrentEL (4), ERETs to NS EL0t (SPSR=0).
;;;;   - NS EL0t (+el0-code-pa+ = #x80015000, x19..x22; EL1/EL2 handlers use x10..x14):
;;;;     - Never executes MRS CurrentEL at EL0; records 0 to +off-el0-cur+.
;;;;     - Reads CNTVCT_EL0 (no trap) and PMCCNTR_EL0 twice across a short loop,
;;;;       confirming monotonic counter growth from EL0.
;;;;     - Writes +done-mark+ and parks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun wrap64 (x)
  (logand x #xFFFFFFFFFFFFFFFF))

(defconstant +all+             #xFFFFFFFF)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C000)
(defconstant +pmc-base+        #x7000E400)
(defconstant +sysctr0-cntcr+   #x700F0000)
(defconstant +gicd+            #x50041000)
(defconstant +gicc+            #x50042000)

;; TZRAM boot entry (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)

;; EL2 pages (identity PA)
(defconstant +el2-entry-pa+    #x80001000)
(defconstant +vbar-el2-pa+     #x80002000)
(defconstant +sp-el2-top+      #x80004000)

;; EL1 / EL0 / shared mailbox pages (identity PA)
(defconstant +shared-pa+       #x80010000)
(defconstant +el1-boot-pa+     #x80011000)
(defconstant +vbar-el1-pa+     #x80012000)
(defconstant +sp-el1-top+      #x80014000)
(defconstant +el0-code-pa+     #x80015000)
(defconstant +el0-stk-top+     #x80017000)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +cntvoff-val+     #x0000000000001000)
(defconstant +scr-el3-ns+      #x00000501)         ; RW | HCE | NS
(defconstant +hcr-el2-rw-imo+  #x80000010)         ; RW=1 | IMO=1 (unmask & route physical IRQ to EL2)
(defconstant +cntkctl-el0vct+  #x00000002)         ; EL0VCTEN=1
(defconstant +pmcr-init+       #x00000005)         ; E=1 | C=1 (reset PMCCNTR)
(defconstant +pmcr-expect+     #x41013001)         ; A57 IMP/IDCODE/N | E=1 (C is WO/RAZ)
(defconstant +pmcnten-cyccnt+  #x80000000)         ; bit 31 = cycle counter
(defconstant +spsr-el2h-unmk+  #x00000009)         ; EL2h, DAIF clear
(defconstant +spsr-el1h-unmk+  #x00000005)         ; EL1h, DAIF clear
(defconstant +spsr-el0t-unmk+  #x00000000)         ; EL0t, DAIF clear
(defconstant +done-mark+       #xD1730000)

;; Shared RAM mailbox offsets (8-byte aligned for 64-bit slots)
(defconstant +off-el3-cur+       #x00)
(defconstant +off-el2-cur+       #x04)
(defconstant +off-el1-cur+       #x08)
(defconstant +off-el0-cur+       #x0C)
(defconstant +off-cntvoff-rd+    #x10) ; 64-bit
(defconstant +off-cntpct-1+      #x18) ; 64-bit
(defconstant +off-cntvct-el2+    #x20) ; 64-bit
(defconstant +off-cntpct-2+      #x28) ; 64-bit
(defconstant +off-hp-irq-cnt+    #x30)
(defconstant +off-hp-intid+      #x34)
(defconstant +off-hp-ctl+        #x38)
(defconstant +off-el2-trap-cnt+  #x3C)
(defconstant +off-el2-trap-esr1+ #x40)
(defconstant +off-el2-trap-esr2+ #x44)
(defconstant +off-el2-bad-esr+   #x48)
(defconstant +off-el1-fcnt+      #x4C)
(defconstant +off-el1-esr+       #x50)
(defconstant +off-pmcr-rd+       #x54)
(defconstant +off-pmcnten-rd+    #x58)
(defconstant +off-pmuserenr-rd+  #x5C)
(defconstant +off-el0-cntvct+    #x60) ; 64-bit
(defconstant +off-pmccntr-1+     #x68) ; 64-bit
(defconstant +off-pmccntr-2+     #x70) ; 64-bit
(defconstant +off-done+          #x78)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun w64 (pa v)
  (declare (type u64 pa v))
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

(defun r64 (pa)
  (declare (type u64 pa))
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-subw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x51000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-cmpw-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-beq (off-words)
  (declare (type integer off-words))
  (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-bne (off-words)
  (declare (type integer off-words))
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))

;; System register encoders (verified against src/isa/arm/a64/sreg.lisp)
(defun a64-mrs-currentel (rt)       (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)          (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-scr-el3 (rt)         (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)        (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)         (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-hcr-el2 (rt)         (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-vbar-el2 (rt)        (declare (type u32 rt)) (logior #xD51CC000 rt))
(defun a64-msr-spsr-el2 (rt)        (declare (type u32 rt)) (logior #xD51C4000 rt))
(defun a64-msr-elr-el2 (rt)         (declare (type u32 rt)) (logior #xD51C4020 rt))
(defun a64-mrs-esr-el2 (rt)         (declare (type u32 rt)) (logior #xD53C5200 rt))
(defun a64-msr-vbar-el1 (rt)        (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)        (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)         (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)         (declare (type u32 rt)) (logior #xD5385200 rt))

;; Generic timer & counter virtualization
(defun a64-msr-cntfrq-el0 (rt)      (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-mrs-cntpct-el0 (rt)      (declare (type u32 rt)) (logior #xD53BE020 rt))
(defun a64-mrs-cntvct-el0 (rt)      (declare (type u32 rt)) (logior #xD53BE040 rt))
(defun a64-msr-cntvoff-el2 (rt)     (declare (type u32 rt)) (logior #xD51CE060 rt))
(defun a64-mrs-cntvoff-el2 (rt)     (declare (type u32 rt)) (logior #xD53CE060 rt))
(defun a64-msr-cnthctl-el2 (rt)     (declare (type u32 rt)) (logior #xD51CE100 rt))
(defun a64-msr-cnthp-tval-el2 (rt)  (declare (type u32 rt)) (logior #xD51CE200 rt))
(defun a64-msr-cnthp-ctl-el2 (rt)   (declare (type u32 rt)) (logior #xD51CE220 rt))
(defun a64-mrs-cnthp-ctl-el2 (rt)   (declare (type u32 rt)) (logior #xD53CE220 rt))
(defun a64-msr-cntkctl-el1 (rt)     (declare (type u32 rt)) (logior #xD518E100 rt))
(defun a64-mrs-cntp-ctl-el0 (rt)    (declare (type u32 rt)) (logior #xD53BE220 rt))

;; PMU cycle counter
(defun a64-msr-pmcr-el0 (rt)        (declare (type u32 rt)) (logior #xD51B9C00 rt))
(defun a64-mrs-pmcr-el0 (rt)        (declare (type u32 rt)) (logior #xD53B9C00 rt))
(defun a64-msr-pmcntenset-el0 (rt)  (declare (type u32 rt)) (logior #xD51B9C20 rt))
(defun a64-mrs-pmcntenset-el0 (rt)  (declare (type u32 rt)) (logior #xD53B9C20 rt))
(defun a64-mrs-pmccntr-el0 (rt)     (declare (type u32 rt)) (logior #xD53B9D00 rt))
(defun a64-msr-pmuserenr-el0 (rt)   (declare (type u32 rt)) (logior #xD51B9E00 rt))
(defun a64-mrs-pmuserenr-el0 (rt)   (declare (type u32 rt)) (logior #xD53B9E00 rt))

(defconstant +insn-nop+             #xD503201F)
(defconstant +insn-isb+             #xD5033FDF)
(defconstant +insn-eret+            #xD69F03E0)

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
  (when (/= (logand (ash val -16) #xFFFF) 0)
    (emit (a64-movk rd (logand (ash val -16) #xFFFF) 1))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (dolist (hw '(1 2 3))
    (let ((chunk (logand (ash val (* -16 hw)) #xFFFF)))
      (when (/= chunk 0)
        (emit (a64-movk rd chunk hw))))))

(defun assemble-el3 ()
  (emit-at +tzram-c0+)
  ;; CNTFRQ_EL0 = 19.2 MHz
  (emit-imm32 10 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 10))
  ;; HCR_EL2.RW = 1 | IMO = 1 (physical IRQ unmasked & routed to EL2), SCR_EL3 = RW | HCE | NS
  (emit-imm32 10 +hcr-el2-rw-imo+)
  (emit (a64-msr-hcr-el2 10))
  (emit-imm32 10 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 10))
  (emit +insn-isb+)
  ;; Configure GICv2 Distributor: Group 1, enable PPI 26 (CNTHP)
  (emit-imm64 10 +gicd+)
  (emit-imm32 11 #xFFFFFFFF)
  (emit (a64-strw 11 10 #x080)) ; GICD_IGROUPR0
  (emit (a64-strw 11 10 #x084)) ; GICD_IGROUPR1
  (emit (a64-strw 11 10 #x088)) ; GICD_IGROUPR2
  (emit (a64-strw 11 10 #x08C)) ; GICD_IGROUPR3
  (emit-imm32 11 #x04000000)    ; bit 26 = PPI 26 (CNTHP)
  (emit (a64-strw 11 10 #x100)) ; GICD_ISENABLER0
  (emit-imm32 11 #x00000003)
  (emit (a64-strw 11 10 #x000)) ; GICD_CTLR = EnableGrp0 | EnableGrp1
  ;; Configure GICv2 CPU interface: PMR=#xFF, EnableGrp0|EnableGrp1
  (emit-imm64 10 +gicc+)
  (emit-imm32 11 #x000000FF)
  (emit (a64-strw 11 10 #x004)) ; GICC_PMR
  (emit-imm32 11 #x00000003)
  (emit (a64-strw 11 10 #x000)) ; GICC_CTLR
  ;; Record EL3 CurrentEL (12)
  (emit-imm64 10 +shared-pa+)
  (emit (a64-mrs-currentel 11))
  (emit (a64-strw 11 10 +off-el3-cur+))
  ;; ERET to NS EL2h (DAIF unmasked so PPI 26 IRQ can fire)
  (emit-imm32 10 +spsr-el2h-unmk+)
  (emit (a64-msr-spsr-el3 10))
  (emit-imm64 10 +el2-entry-pa+)
  (emit (a64-msr-elr-el3 10))
  (emit +insn-eret+))

(defun assemble-vbar-el2 ()
  ;; +0x200: unexpected EL2h Sync
  (emit-at (+ +vbar-el2-pa+ #x200))
  (emit-imm64 10 +shared-pa+)
  (emit (a64-mrs-esr-el2 11))
  (emit (a64-strw 11 10 +off-el2-bad-esr+))
  (emit (a64-b 0))

  ;; +0x280: EL2h IRQ (GICv2 PPI 26 = CNTHP)
  (emit-at (+ +vbar-el2-pa+ #x280))
  (emit-imm64 10 +shared-pa+)
  (emit-imm64 12 +gicc+)
  (emit (a64-ldrw 11 12 #x00C)) ; GICC_IAR
  (emit (a64-strw 11 10 +off-hp-intid+))
  (emit (a64-mrs-cnthp-ctl-el2 13))
  (emit (a64-strw 13 10 +off-hp-ctl+))
  ;; Disable & mask CNTHP so it stops asserting PPI 26
  (emit-imm32 13 2)
  (emit (a64-msr-cnthp-ctl-el2 13))
  (emit +insn-isb+)
  (emit (a64-strw 11 12 #x010)) ; GICC_EOIR
  (emit (a64-ldrw 13 10 +off-hp-irq-cnt+))
  (emit (a64-addw-imm 13 13 1))
  (emit (a64-strw 13 10 +off-hp-irq-cnt+))
  (emit +insn-eret+)

  ;; +0x400: Lower EL AArch64 Sync (CNTHCTL_EL2 traps from NS EL1)
  (emit-at (+ +vbar-el2-pa+ #x400))
  (emit-imm64 10 +shared-pa+)
  (emit (a64-mrs-esr-el2 11))
  (emit (a64-ldrw 12 10 +off-el2-trap-cnt+))
  (emit (a64-addw-imm 12 12 1))
  (emit (a64-strw 12 10 +off-el2-trap-cnt+))
  ;; Trap 1 -> allow EL1PCTEN (CNTHCTL_EL2 = 2); Trap 2 -> allow both (CNTHCTL_EL2 = 3)
  (emit (a64-cmpw-imm 12 1))
  (let ((b-trap2 *emit-pc*))
    (emit 0) ; placeholder B.NE trap2
    (emit (a64-strw 11 10 +off-el2-trap-esr1+))
    (emit-imm32 13 2) ; EL1PCTEN=1, EL1PCEN=0
    (emit (a64-msr-cnthctl-el2 13))
    (emit +insn-isb+)
    (emit +insn-eret+)
    (let ((trap2-pc *emit-pc*))
      (w32 b-trap2 (a64-bne (ash (- trap2-pc b-trap2) -2))))
    (emit (a64-cmpw-imm 12 2))
    (let ((b-bad *emit-pc*))
      (emit 0) ; placeholder B.NE bad
      (emit (a64-strw 11 10 +off-el2-trap-esr2+))
      (emit-imm32 13 3) ; EL1PCTEN=1, EL1PCEN=1
      (emit (a64-msr-cnthctl-el2 13))
      (emit +insn-isb+)
      (emit +insn-eret+)
      (let ((bad-pc *emit-pc*))
        (w32 b-bad (a64-bne (ash (- bad-pc b-bad) -2))))
      (emit (a64-strw 11 10 +off-el2-bad-esr+))
      (emit (a64-b 0)))))

(defun assemble-el2-entry ()
  (emit-at +el2-entry-pa+)
  (emit-imm64 10 +sp-el2-top+)
  (emit (a64-mov-sp 10))
  (emit-imm64 10 +vbar-el2-pa+)
  (emit (a64-msr-vbar-el2 10))
  (emit +insn-isb+)
  (emit-imm64 10 +shared-pa+)
  ;; Record EL2 CurrentEL (8)
  (emit (a64-mrs-currentel 11))
  (emit (a64-strw 11 10 +off-el2-cur+))
  ;; Test 1: CNTVOFF_EL2 subtraction (bracket CNTVCT_EL0 between CNTPCT_EL0 reads)
  (emit-imm64 11 +cntvoff-val+)
  (emit (a64-msr-cntvoff-el2 11))
  (emit +insn-isb+)
  (emit (a64-mrs-cntvoff-el2 11))
  (emit (a64-strx 11 10 +off-cntvoff-rd+))
  (emit (a64-mrs-cntpct-el0 11))
  (emit (a64-mrs-cntvct-el0 12))
  (emit (a64-mrs-cntpct-el0 13))
  (emit (a64-strx 11 10 +off-cntpct-1+))
  (emit (a64-strx 12 10 +off-cntvct-el2+))
  (emit (a64-strx 13 10 +off-cntpct-2+))
  ;; Test 2: CNTHP hypervisor physical timer -> GICv2 PPI 26
  (emit-imm32 11 4)
  (emit (a64-msr-cnthp-tval-el2 11))
  (emit-imm32 11 1) ; ENABLE=1, IMASK=0
  (emit (a64-msr-cnthp-ctl-el2 11))
  (emit +insn-isb+)
  ;; Wait bounded iterations for PPI 26 IRQ handler to fire
  (emit-imm32 14 256)
  (let ((wait-pc *emit-pc*))
    (emit (a64-ldrw 11 10 +off-hp-irq-cnt+))
    (emit (a64-cmpw-imm 11 1))
    (let ((b-done *emit-pc*))
      (emit 0) ; placeholder B.EQ after-wait
      (emit (a64-subw-imm 14 14 1))
      (emit (a64-cmpw-imm 14 0))
      (emit (a64-bne (ash (- wait-pc *emit-pc*) -2)))
      (let ((after-wait *emit-pc*))
        (w32 b-done (a64-beq (ash (- after-wait b-done) -2))))))
  ;; Test 3: Set CNTHCTL_EL2 = 0 (EL1PCTEN=0, EL1PCEN=0) to trap NS EL1
  (emit-imm32 11 0)
  (emit (a64-msr-cnthctl-el2 11))
  (emit +insn-isb+)
  ;; ERET to NS EL1h
  (emit-imm32 10 +spsr-el1h-unmk+)
  (emit (a64-msr-spsr-el2 10))
  (emit-imm64 10 +el1-boot-pa+)
  (emit (a64-msr-elr-el2 10))
  (emit +insn-eret+))

(defun assemble-vbar-el1 ()
  (dolist (off '(#x000 #x200 #x400))
    (emit-at (+ +vbar-el1-pa+ off))
    (emit-imm64 10 +shared-pa+)
    (emit (a64-mrs-esr-el1 11))
    (emit (a64-strw 11 10 +off-el1-esr+))
    (emit (a64-ldrw 11 10 +off-el1-fcnt+))
    (emit (a64-addw-imm 11 11 1))
    (emit (a64-strw 11 10 +off-el1-fcnt+))
    (emit (a64-b 0))))

(defun assemble-el1-boot ()
  (emit-at +el1-boot-pa+)
  (emit-imm64 10 +sp-el1-top+)
  (emit (a64-mov-sp 10))
  (emit-imm64 10 +vbar-el1-pa+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +el0-stk-top+)
  (emit (a64-msr-sp-el0 10))
  (emit +insn-isb+)
  (emit-imm64 10 +shared-pa+)
  ;; Record EL1 CurrentEL (4)
  (emit (a64-mrs-currentel 11))
  (emit (a64-strw 11 10 +off-el1-cur+))
  ;; Trap 1: MRS CNTPCT_EL0 while CNTHCTL_EL2.EL1PCTEN=0 -> traps to EL2
  (emit (a64-mrs-cntpct-el0 11))
  ;; Trap 2: MRS CNTP_CTL_EL0 while CNTHCTL_EL2.EL1PCEN=0 -> traps to EL2
  (emit (a64-mrs-cntp-ctl-el0 11))
  ;; Allow EL0 read of CNTVCT_EL0
  (emit-imm32 11 +cntkctl-el0vct+)
  (emit (a64-msr-cntkctl-el1 11))
  ;; Test 4: Configure PMU cycle counter & allow EL0 access
  (emit-imm32 11 1)
  (emit (a64-msr-pmuserenr-el0 11))
  (emit-imm32 11 +pmcnten-cyccnt+)
  (emit (a64-msr-pmcntenset-el0 11))
  (emit-imm32 11 +pmcr-init+)
  (emit (a64-msr-pmcr-el0 11))
  (emit +insn-isb+)
  (emit (a64-mrs-pmcr-el0 11))
  (emit (a64-strw 11 10 +off-pmcr-rd+))
  (emit (a64-mrs-pmcntenset-el0 11))
  (emit (a64-strw 11 10 +off-pmcnten-rd+))
  (emit (a64-mrs-pmuserenr-el0 11))
  (emit (a64-strw 11 10 +off-pmuserenr-rd+))
  ;; ERET to NS EL0t
  (emit-imm32 10 +spsr-el0t-unmk+)
  (emit (a64-msr-spsr-el1 10))
  (emit-imm64 10 +el0-code-pa+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-eret+))

(defun assemble-el0 ()
  ;; EL0t uses x19..x22 only; never executes MRS CurrentEL at EL0
  (emit-at +el0-code-pa+)
  (emit-imm64 19 +shared-pa+)
  (emit-imm32 20 0)
  (emit (a64-strw 20 19 +off-el0-cur+))
  ;; Read CNTVCT_EL0 without trapping
  (emit (a64-mrs-cntvct-el0 20))
  (emit (a64-strx 20 19 +off-el0-cntvct+))
  ;; Read PMCCNTR_EL0 twice across a short loop
  (emit (a64-mrs-pmccntr-el0 20))
  (emit (a64-strx 20 19 +off-pmccntr-1+))
  (emit-imm32 22 16)
  (let ((loop-pc *emit-pc*))
    (emit +insn-nop+)
    (emit (a64-subw-imm 22 22 1))
    (emit (a64-cmpw-imm 22 0))
    (emit (a64-bne (ash (- loop-pc *emit-pc*) -2))))
  (emit (a64-mrs-pmccntr-el0 21))
  (emit (a64-strx 21 19 +off-pmccntr-2+))
  ;; Write completion marker and park
  (emit-imm32 20 +done-mark+)
  (emit (a64-strw 20 19 +off-done+))
  (emit (a64-b 0)))

(defun test-horizon-el2-timer-pmu ()
  (sys.nx.soc:soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  ;; Enable system counter so CNTPCT/CNTVCT/CNTHP advance
  (w32 +sysctr0-cntcr+ 1)
  ;; Zero shared mailbox
  (dotimes (i 32)
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (assemble-el3)
  (assemble-vbar-el2)
  (assemble-el2-entry)
  (assemble-vbar-el1)
  (assemble-el1-boot)
  (assemble-el0)

  ;; Power on Core 0 at +tzram-c0+ (Secure EL3: CRAIL=0, C0NC=15, CE0=14)
  (w32 (+ +pmc-base+ #x30) (logior #x100 0))
  (w32 (+ +pmc-base+ #x30) (logior #x100 15))
  (w32 (+ +pmc-base+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 5000)
                     (= (r32 (+ +shared-pa+ +off-done+)) 0))
          do (ccplex-step)
             (sys.nx.soc::soc-advance 1)
             (setq steps (+ steps 1))))

  (when (/= (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
    (format t "DIAG el=(~D ~D ~D ~D) hp=(cnt=~D id=~D ctl=~X) traps=(cnt=~D esr1=~X esr2=~X bad=~X) el1=(cnt=~D esr=~X) pm=(~X ~X ~X) c=(~X ~X)~%"
            (r32 (+ +shared-pa+ +off-el3-cur+))
            (r32 (+ +shared-pa+ +off-el2-cur+))
            (r32 (+ +shared-pa+ +off-el1-cur+))
            (r32 (+ +shared-pa+ +off-el0-cur+))
            (r32 (+ +shared-pa+ +off-hp-irq-cnt+))
            (r32 (+ +shared-pa+ +off-hp-intid+))
            (r32 (+ +shared-pa+ +off-hp-ctl+))
            (r32 (+ +shared-pa+ +off-el2-trap-cnt+))
            (r32 (+ +shared-pa+ +off-el2-trap-esr1+))
            (r32 (+ +shared-pa+ +off-el2-trap-esr2+))
            (r32 (+ +shared-pa+ +off-el2-bad-esr+))
            (r32 (+ +shared-pa+ +off-el1-fcnt+))
            (r32 (+ +shared-pa+ +off-el1-esr+))
            (r32 (+ +shared-pa+ +off-pmcr-rd+))
            (r32 (+ +shared-pa+ +off-pmcnten-rd+))
            (r32 (+ +shared-pa+ +off-pmuserenr-rd+))
            (r64 (+ +shared-pa+ +off-pmccntr-1+))
            (r64 (+ +shared-pa+ +off-pmccntr-2+))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL2=8, EL1=4, EL0=0)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el2-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+))
               (r32 (+ +shared-pa+ +off-el0-cur+)))
         '(12 8 4 0))
  (check "CNTVOFF_EL2 readback"
         (r64 (+ +shared-pa+ +off-cntvoff-rd+)) +cntvoff-val+)
  (let* ((p1 (r64 (+ +shared-pa+ +off-cntpct-1+)))
         (v  (r64 (+ +shared-pa+ +off-cntvct-el2+)))
         (p2 (r64 (+ +shared-pa+ +off-cntpct-2+)))
         (reconstructed (wrap64 (+ v +cntvoff-val+)))
         (span (wrap64 (- p2 p1)))
         (off  (wrap64 (- reconstructed p1))))
    (check "CNTVCT_EL0 subtracts CNTVOFF_EL2 (bracketed by CNTPCT_EL0)"
           (and (<= off span) (< span 100000)) t))
  (check "CNTHP timer fires GICv2 PPI 26 (cnt=1, intid=26, ISTATUS=1)"
         (list (r32 (+ +shared-pa+ +off-hp-irq-cnt+))
               (r32 (+ +shared-pa+ +off-hp-intid+))
               (logand (r32 (+ +shared-pa+ +off-hp-ctl+)) 4))
         '(1 26 4))
  (check "CNTHCTL_EL2 traps EL1PCTEN and EL1PCEN to EL2 (cnt=2, EC=#x18)"
         (list (r32 (+ +shared-pa+ +off-el2-trap-cnt+))
               (ash (r32 (+ +shared-pa+ +off-el2-trap-esr1+)) -26)
               (ash (r32 (+ +shared-pa+ +off-el2-trap-esr2+)) -26))
         '(2 #x18 #x18))
  (check "PMU control regs (PMCR_EL0, PMCNTENSET_EL0, PMUSERENR_EL0)"
         (list (r32 (+ +shared-pa+ +off-pmcr-rd+))
               (r32 (+ +shared-pa+ +off-pmcnten-rd+))
               (r32 (+ +shared-pa+ +off-pmuserenr-rd+)))
         (list +pmcr-expect+ +pmcnten-cyccnt+ 1))
  (let ((c1 (r64 (+ +shared-pa+ +off-pmccntr-1+)))
        (c2 (r64 (+ +shared-pa+ +off-pmccntr-2+))))
    (check "PMCCNTR_EL0 advances monotonically from EL0"
           (and (> c1 0) (> c2 c1)) t))
  (check "zero unexpected EL2 faults"
         (r32 (+ +shared-pa+ +off-el2-bad-esr+)) 0)
  (check "zero unexpected EL1 faults"
         (list (r32 (+ +shared-pa+ +off-el1-fcnt+))
               (r32 (+ +shared-pa+ +off-el1-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el2-timer-pmu)
(format t "nx_ccplex_horizon_el2_timer_pmu: all passed~%")
