;;;; Switch/NX LLE Slice 260:
;;;; Grand Milestone — Unified 4-Core SMP Cold-Boot EL2 Hypervisor & System Suite
;;;; (BPMP -> CCPLEX EL3 -> EL2h -> EL1h -> EL0t), combining Slices 256-259:
;;;;
;;;;   1) EL2h Hypervisor Timer (CNTHP PPI 26 via VBAR_EL2+0x280) + Per-Core CNTVOFF_EL2:
;;;;      - EL3 (all 4 cores): CNTFRQ_EL0, CNTHCTL_EL2=3, CNTKCTL_EL1=3,
;;;;        GICD_IGROUPR0=#xFFFFFFFF, GICD_ISENABLER0=#x04000000 (PPI 26),
;;;;        GICC_PMR=#xFF, GICC_CTLR=#x0B. Core 0 enables GICD_CTLR=3, SYSCTR,
;;;;        and wakes Cores 1..3.
;;;;      - EL2h (all 4 cores): HCR_EL2 = #x80000010 (RW | IMO), arm
;;;;        CNTHP_TVAL_EL2 = 16 + core_id * 8, CNTHP_CTL_EL2 = 1, unmask IRQ,
;;;;        handle PPI 26 in VBAR_EL2+0x280 (GICC_IAR=26 FIRST, CTL=5, count=1,
;;;;        disable timer, GICC_EOIR), re-mask IRQ, and program distinct per-core
;;;;        CNTVOFF_EL2 = (core_id + 1) * #x1000 (#x1000, #x2000, #x3000, #x4000).
;;;;   2) EL2 Hypervisor Trap Suite + Virtual IRQ/FIQ Injection:
;;;;      - EL2h enables HCR_EL2 = #xC4082018 (RW | TRVM | TVM | TSC | TWI | IMO | FMO)
;;;;        and CPTR_EL2 = #x400 (TFP) before dropping to EL1h (D/A/I/F masked).
;;;;      - EL1h triggers WFI (EC=#x01), SMC #0x60 (EC=#x17), MRS FPCR (EC=#x07,
;;;;        clears TFP & retries), MSR/MRS CONTEXTIDR_EL1 (EC=#x18), then HVC #0x60
;;;;        clears TRVM/TVM/TSC/TWI (keeping RW | IMO | FMO = #x80000018).
;;;;      - EL1h verifies CNTPCT_EL0 - CNTVCT_EL0 matches per-core CNTVOFF_EL2.
;;;;      - EL1h injects live Virtual IRQ (HVC #0x61 sets VI, DAIFClr #2 ->
;;;;        VBAR_EL1+0x280 -> HVC #0x62 clears VI) and Virtual FIQ (HVC #0x63 sets
;;;;        VF, DAIFClr #1 -> VBAR_EL1+0x300 -> HVC #0x64 clears VF) on all 4 cores.
;;;;   3) Stage-1 L3 MMU + AT S1E1R/S1E0R/S1E0W PAR_EL1 + SCTLR_EL1.A/SA Recovery:
;;;;      - L3 page tables: AP=00 (#x703) EL1 RW, AP=01 (#x743) EL0/shared RW,
;;;;        AP=11 (#x7C3) RO, Device-nGnRnE (#x707) GIC/PMC/SYSCTR.
;;;;      - Verify AT S1E1R VA_MAP (F=0, PA=PA_MAP, Attr=#xFF), live LDR VA_MAP,
;;;;        AT S1E0R VA_RO (F=0, PA=PA_RO), AT S1E0W VA_RO (#x81F), AT S1E1R VA_UNMAP
;;;;        (#x80F), plus live SCTLR_EL1.A (ESR_EL1=#x96000021, FAR_EL1=VA_UNALIGN)
;;;;        and SCTLR_EL1.SA (ESR_EL1=#x9A000000) recovery in VBAR_EL1+0x200.
;;;;   4) Clean EL0t drop (no MPIDR_EL1 read in EL0) -> SVC #0x7F completion,
;;;;      Core 0 stamps PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2600000, zero unexpected
;;;;      faults, zero unmapped SoC accesses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-el2-hypervisor-grand-milestone-slice260
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-el2-hypervisor-grand-milestone-slice260)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn (format t "FAIL ~A: got ~S want ~S~%" label got want)
             (error "slice260 check failed"))))

;; Physical MMIO bases (Tegra X1)
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +sysctr+        #x700F0000)
(defconstant +tzram+         #x7C010000)

;; CCPLEX layout (TZRAM / DRAM, 4 KiB aligned)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011800)
(defconstant +sp3-base+      #x7C016800)
(defconstant +el1-entry+     #x80012000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-irq-el1h+  #x80014800)
(defconstant +el1-fiq-el1h+  #x80014900)
(defconstant +el1-sync-spx+  #x80014A00)
(defconstant +el1-sync-el0t+ #x80014C00)
(defconstant +el1-unexp+     #x80015000)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-irq-el2h+  #x80050800)
(defconstant +el2-sync-low+  #x80050A00)
(defconstant +el2-unexp+     #x80051000)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Stage-1 L3 page tables (4 KiB aligned, inside EL1 RW DRAM)
(defconstant +pt-l1+         #x80080000)
(defconstant +pt-l2-dev+     #x80081000)
(defconstant +pt-l3-pmc+     #x80082000) ; covers #x70000000..#x701FFFFF (PMC + SYSCTR)
(defconstant +pt-l2-dram+    #x80083000)
(defconstant +pt-l3-d0+      #x80084000)
(defconstant +pt-l3-d1+      #x80085000)
(defconstant +pt-l3-gic+     #x80086000) ; covers #x50000000..#x501FFFFF (GICD + GICC)

;; Stage-1 PTE & sysreg constants
(defconstant +pte-table+     #x3)
(defconstant +pte-el1-rw+    #x703)              ; AttrIndx=0 Normal WB, AP=00
(defconstant +pte-el1-dev+   #x707)              ; AttrIndx=1 Device-nGnRnE, AP=00
(defconstant +pte-el0-rw+    #x743)              ; AttrIndx=0 Normal WB, AP=01
(defconstant +pte-ro+        #x7C3)              ; AttrIndx=0 Normal WB, AP=11
(defconstant +tcr-val+       #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005)         ; M=1, C=1, I=1
(defconstant +sctlr-on-a-sa+ #x0000100F)         ; M=1, A=1, C=1, SA=1, I=1

;; Stage-1 AT/PAR_EL1 test VAs & backing PAs
(defconstant +va-map+        #x80220000) ; L3[#x20] -> +pa-map+ (AP=01 RW)
(defconstant +va-ro+         #x80221000) ; L3[#x21] -> +pa-ro+  (AP=11 RO)
(defconstant +va-unmap+      #x80222000) ; L3[#x22] -> 0 (unmapped)
(defconstant +pa-map+        #x80230000)
(defconstant +pa-ro+         #x80231000)
(defconstant +va-unalign+    (+ +va-map+ 3))
(defconstant +map-magic+     #xA2600001)
(defconstant +ro-magic+      #xB2600002)

;; Expected PAR_EL1 / ESR_EL1 values
(defconstant +par-perm-l3+   #x81F)      ; F=1, RES1(11), FST=#x0F (L3 permission fault)
(defconstant +par-trans-l3+  #x80F)      ; F=1, RES1(11), FST=#x07 (L3 translation fault)
(defconstant +esr-align-dab+ #x96000021) ; EC=#x25, IL=1, WnR=0, DFSC=#x21
(defconstant +esr-sp-align+  #x9A000000) ; EC=#x26, IL=1, ISS=0

;; EL2 HCR / CPTR / HVC / trap constants
(defconstant +hcr-el2-cnthp+ #x80000010) ; RW(31) | IMO(4)
(defconstant +hcr-el2-traps+ #xC4082018) ; RW(31) | TRVM(30) | TVM(26) | TSC(19) | TWI(13) | IMO(4) | FMO(3)
(defconstant +hcr-el2-run+   #x80000018) ; RW(31) | IMO(4) | FMO(3)
(defconstant +hcr-vi-bit+    #x80)       ; VI(7)
(defconstant +hcr-vf-bit+    #x40)       ; VF(6)
(defconstant +cptr-tfp+      #x00000400) ; TFP(10)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN(21:20) = 11

(defconstant +trap-imm+       #x60)
(defconstant +hvc-clr-traps+  #x60)
(defconstant +hvc-set-vi+     #x61)
(defconstant +hvc-clr-vi+     #x62)
(defconstant +hvc-set-vf+     #x63)
(defconstant +hvc-clr-vf+     #x64)

(defconstant +esr-twi+        #x07E00000) ; EC=#x01, IL=1, ISS=#x1E00000
(defconstant +esr-tfp+        #x1FE00000) ; EC=#x07, IL=1, ISS=#x1E00000
(defconstant +esr-tsc+        #x5E000060) ; EC=#x17, IL=1, ISS=#x0000060
(defconstant +esr-tvm+        #x62323520) ; EC=#x18, IL=1, MSR CONTEXTIDR_EL1, X9
(defconstant +esr-trvm+       #x62323521) ; EC=#x18, IL=1, MRS X9, CONTEXTIDR_EL1
(defconstant +esr-hvc-clr+    #x5A000060) ; EC=#x16, IL=1, HVC #0x60
(defconstant +esr-hvc-set-vi+ #x5A000061) ; EC=#x16, IL=1, HVC #0x61
(defconstant +esr-hvc-clr-vi+ #x5A000062) ; EC=#x16, IL=1, HVC #0x62
(defconstant +esr-hvc-set-vf+ #x5A000063) ; EC=#x16, IL=1, HVC #0x63
(defconstant +esr-hvc-clr-vf+ #x5A000064) ; EC=#x16, IL=1, HVC #0x64

;; Boot / timer / completion constants
(defconstant +scr-el3-init+  #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2600004)
(defconstant +done-mark+     #xD2600000)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F)
(defconstant +ppi-cnthp+     26)
(defconstant +isenabler0+    #x04000000) ; 1 << 26 (PPI 26 CNTHP)

;; Shared mailbox offsets relative to +shared+ (#x80020000, all < #x400)
(defconstant +mb-el3-cur+         #x000) ; 4 x u32
(defconstant +mb-el2-cur+         #x010) ; 4 x u32
(defconstant +mb-el1-cur+         #x020) ; 4 x u32
(defconstant +mb-el0-seen+        #x030) ; 4 x u32
(defconstant +mb-el0-spsr+        #x040) ; 4 x u32
(defconstant +mb-done-esr+        #x050) ; 4 x u32
(defconstant +mb-unexp-cnt+       #x060) ; u32
(defconstant +mb-unexp-esr+       #x064) ; u32
(defconstant +mb-done-cnt+        #x068) ; u32
(defconstant +mb-done-flag+       #x06C) ; u32
;; Barriers
(defconstant +mb-bar-cnthp+       #x070) ; u32
(defconstant +mb-bar-traps+       #x074) ; u32
(defconstant +mb-bar-virq+        #x078) ; u32
(defconstant +mb-bar-vfiq+        #x07C) ; u32
(defconstant +mb-bar-at+          #x080) ; u32
(defconstant +mb-bar-align+       #x084) ; u32
;; CNTHP & CNTVOFF_EL2
(defconstant +mb-cnthp-cnt+       #x090) ; 4 x u32
(defconstant +mb-cnthp-iar+       #x0A0) ; 4 x u32
(defconstant +mb-cnthp-ctl+       #x0B0) ; 4 x u32
(defconstant +mb-cntvoff-exp+     #x0C0) ; 4 x u32
(defconstant +mb-cntv-delta64+    #x0D0) ; 4 x u64 (.. #x0EF)
;; EL2 traps
(defconstant +mb-twi-cnt+         #x0F0) ; 4 x u32
(defconstant +mb-twi-esr+         #x100) ; 4 x u32
(defconstant +mb-tsc-cnt+         #x110) ; 4 x u32
(defconstant +mb-tsc-esr+         #x120) ; 4 x u32
(defconstant +mb-tfp-cnt+         #x130) ; 4 x u32
(defconstant +mb-tfp-esr+         #x140) ; 4 x u32
(defconstant +mb-tvm-cnt+         #x150) ; 4 x u32
(defconstant +mb-tvm-esr+         #x160) ; 4 x u32
(defconstant +mb-trvm-cnt+        #x170) ; 4 x u32
(defconstant +mb-trvm-esr+        #x180) ; 4 x u32
(defconstant +mb-hvc-clr-cnt+     #x190) ; 4 x u32
(defconstant +mb-hvc-clr-esr+     #x1A0) ; 4 x u32
;; vIRQ / vFIQ
(defconstant +mb-virq-cnt+        #x1B0) ; 4 x u32
(defconstant +mb-vfiq-cnt+        #x1C0) ; 4 x u32
(defconstant +mb-hvc-set-vi+      #x1D0) ; 4 x u32
(defconstant +mb-hvc-clr-vi+      #x1E0) ; 4 x u32
(defconstant +mb-hvc-set-vf+      #x1F0) ; 4 x u32
(defconstant +mb-hvc-clr-vf+      #x200) ; 4 x u32
(defconstant +mb-hcr-after+       #x210) ; 4 x u32
;; Stage-1 AT/PAR_EL1 & alignment faults
(defconstant +mb-va-map-rd+       #x220) ; 4 x u32
(defconstant +mb-align-cnt+       #x230) ; 4 x u32
(defconstant +mb-align-esr+       #x240) ; 4 x u32
(defconstant +mb-sa-cnt+          #x250) ; 4 x u32
(defconstant +mb-sa-esr+          #x260) ; 4 x u32
(defconstant +mb-par-s1e1r-map+   #x270) ; 4 x u64 (.. #x28F)
(defconstant +mb-par-s1e0r-ro+    #x290) ; 4 x u64 (.. #x2AF)
(defconstant +mb-par-s1e0w-ro+    #x2B0) ; 4 x u64 (.. #x2CF)
(defconstant +mb-par-s1e1r-unmap+ #x2D0) ; 4 x u64 (.. #x2EF)
(defconstant +mb-align-far+       #x2F0) ; 4 x u64 (.. #x30F)

;; Low-level SoC helpers
(defconstant +arm-b-self+ #xEAFFFFFE)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa (logand v #xFFFFFFFF) +all+))

(defun w64 (pa v)
  (declare (type u64 pa) (type u64 v))
  (w32 pa (logand v #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash v -32) #xFFFFFFFF)))

(defun r32 (pa)
  (declare (type u32 pa))
  (logand (soc-read32 pa) #xFFFFFFFF))

(defun r64 (pa)
  (declare (type u32 pa))
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

(defun r32-range (base n)
  (let ((acc nil))
    (dotimes (i n (nreverse acc))
      (push (r32 (+ base (* i 4))) acc))))

;; ARM32 (BPMP) helpers
(defun arm-ldr (rd rn off)
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 helpers
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-wfi ()                 #xD503207F)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-hvc (imm16)            (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)            (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-daifset (imm)          (logior #xD50340DF (ash (logand imm #xF) 8)))
(defun a64-daifclr (imm)          (logior #xD50340FF (ash (logand imm #xF) 8)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-x (rd rn rm)       (logior #xCB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x-reg (rd rn rm)   (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-bic-x-reg (rd rn rm)   (logior #x8A200000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsl-x-imm (rd rn sh)
  (logior #xD3400000 (ash (logand (- 64 sh) 63) 16) (ash (logand (- 63 sh) 63) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w-reg (rn rm)      (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)       (logior #xF9400000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)       (logior #xF9000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-at-s1e1r (rt) (logior #xD5087800 (logand rt 31))) ; SYS #0, c7, c8, #0, Xt
(defun a64-at-s1e0r (rt) (logior #xD5087840 (logand rt 31))) ; SYS #0, c7, c8, #2, Xt
(defun a64-at-s1e0w (rt) (logior #xD5087860 (logand rt 31))) ; SYS #0, c7, c8, #3, Xt
(defun a64-tlbi-vmalle1 () #xD508871F)                        ; SYS #0, c8, c7, #0, XZR

(defvar *emit-pc* 0)
(declaim (type u32 *emit-pc*))

(defun emit-at (addr)
  (declare (type u32 addr))
  (setq *emit-pc* addr))

(defun patch32 (addr insn)
  (declare (type u32 addr insn))
  (w32 addr insn))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (let ((h0 (logand val #xFFFF))
        (h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd h0 0))
    (when (/= h1 0) (emit (a64-movk rd h1 1)))
    (when (/= h2 0) (emit (a64-movk rd h2 2)))
    (when (/= h3 0) (emit (a64-movk rd h3 3)))))

(defun emit-wait-eq (base-reg off val)
  (declare (type u32 base-reg off val))
  (let ((lbl *emit-pc*))
    (emit (a64-ldrw 9 base-reg off))
    (emit (a64-cmp-w-imm 9 val))
    (emit (a64-b-ne (ash (- lbl *emit-pc*) -2)))))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (declare (type u32 addr-reg val-reg status-reg))
  (let ((lbl *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- lbl *emit-pc*) -2)))))

(defun emit-barrier (mb-off)
  (emit (a64-dsb-ish))
  (emit-imm32 24 (+ +shared+ mb-off))
  (emit-atomic-inc 24 25 26)
  (emit-wait-eq 20 mb-off 4))

(defun emit-bpmp-store-lit (addr-idx val-idx)
  (declare (type u32 addr-idx val-idx))
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 0 (* 4 val-idx)))
  (emit (arm-str 2 1 0)))

(defun put-bpmp-lits (vals)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* 4 i)) v)
      (setq i (+ i 1)))))

(defun emit-vec-branch (base off target)
  (let ((pc (+ base off)))
    (w32 pc (a64-b (ash (- target pc) -2)))))

(defun emit-unexp-handler (addr esr-op1)
  (emit-at addr)
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit (a64-mrs 3 esr-op1 5 2 0 25))
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

;; Helper for VBAR_EL2+0x400 trap cases (clobbers only X9..X11; preserves X14/X19..X22)
(defun emit-el2-trap-case (esr-want mb-cnt mb-esr &key (advance-elr t) (clear-tfp nil)
                                                      (set-hcr-run nil) (hcr-or 0) (hcr-bic 0)
                                                      (save-hcr nil))
  (emit-imm32 10 esr-want)
  (emit (a64-cmp-w-reg 9 10))
  (let ((b-skip *emit-pc*))
    (emit 0)
    (when mb-esr
      (emit (a64-strw 9 21 mb-esr)))
    (emit (a64-ldrw 10 21 mb-cnt))
    (emit (a64-add-w-imm 10 10 1))
    (emit (a64-strw 10 21 mb-cnt))
    (when clear-tfp
      (emit-imm32 10 0)
      (emit (a64-msr 3 4 1 1 2 10)))                    ; CPTR_EL2 = 0
    (when set-hcr-run
      (emit-imm64 10 +hcr-el2-run+)
      (emit (a64-msr 3 4 1 1 0 10)))                    ; HCR_EL2 = RW | IMO | FMO
    (when (/= hcr-or 0)
      (emit (a64-mrs 3 4 1 1 0 10))
      (emit-imm32 11 hcr-or)
      (emit (a64-orr-x-reg 10 10 11))
      (emit (a64-msr 3 4 1 1 0 10)))
    (when (/= hcr-bic 0)
      (emit (a64-mrs 3 4 1 1 0 10))
      (emit-imm32 11 hcr-bic)
      (emit (a64-bic-x-reg 10 10 11))
      (emit (a64-msr 3 4 1 1 0 10))
      (when save-hcr
        (emit (a64-strw 10 21 +mb-hcr-after+))))
    (when advance-elr
      (emit (a64-mrs 3 4 4 0 1 10))                     ; X10 = ELR_EL2
      (emit (a64-add-x-imm 10 10 4))
      (emit (a64-msr 3 4 4 0 1 10)))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-skip (a64-b-ne (ash (- lbl b-skip) -2))))))

;; Stage-1 L3 translation tables (4 KiB granule, TCR_EL1 T0SZ=25)
(defun build-stage1-tables ()
  (dolist (tbl (list +pt-l1+ +pt-l2-dev+ +pt-l3-pmc+ +pt-l2-dram+ +pt-l3-d0+ +pt-l3-d1+ +pt-l3-gic+))
    (dotimes (i 1024) (w32 (+ tbl (* i 4)) 0)))
  ;; L1[1]: #x40000000..#x7FFFFFFF (Device MMIO) -> L2 table
  (w64 (+ +pt-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  ;; L1[2]: #x80000000..#xBFFFFFFF (DRAM) -> L2 table
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))
  ;; GIC (#x50041000 GICD, #x50042000 GICC): L2[128] -> L3[#x41, #x42], Device-nGnRnE (#x707)
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* #x41 8)) (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* #x42 8)) (logior +gicc+ +pte-el1-dev+))
  ;; PMC (#x7000E000) & SYSCTR (#x700F0000): L2[384] -> L3[#x0E, #xF0], Device-nGnRnE (#x707)
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* #x0E 8)) (logior #x7000E000 +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* #xF0 8)) (logior +sysctr+ +pte-el1-dev+))
  ;; DRAM L2[0] = #x80000000..#x801FFFFF, L2[1] = #x80200000..#x803FFFFF
  (w64 (+ +pt-l2-dram+ (* 0 8)) (logior +pt-l3-d0+ +pte-table+))
  (w64 (+ +pt-l2-dram+ (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
  ;; L3 d0: EL1 RW (#x703, AP=00) everywhere, except +shared+ (#x80020000) = EL0 RW (#x743)
  (dotimes (i 512)
    (w64 (+ +pt-l3-d0+ (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+)))
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))
  ;; L3 d1: EL0 RW (#x743, AP=01) everywhere, with overrides for VA_MAP, VA_RO, VA_UNMAP
  (dotimes (i 512)
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+)))
  (w64 (+ +pt-l3-d1+ (* #x20 8)) (logior +pa-map+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d1+ (* #x21 8)) (logior +pa-ro+  +pte-ro+))
  (w64 (+ +pt-l3-d1+ (* #x22 8)) 0))

;; Stage 1: BPMP ARM7TDMI live code in IRAM
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +pmc+ #x050)                  ; 0: PMC_SCRATCH0
                       +boot-seed+                      ; 1: boot seed
                       (+ +flow+ #x40)                  ; 2: FLOW_CTLR_RAM_REPAIR
                       1                                ; 3: 1
                       +pmc-toggle+                     ; 4: PMC_PWRGATE_TOGGLE
                       #x100                            ; 5: CRAIL (0)
                       #x10F                            ; 6: C0NC (15)
                       #x10E                            ; 7: CE0 (14)
                       (+ +sb+ #x30)                    ; 8: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)               ; 9: TZRAM | 1
                       (+ +sb+ #x34)                    ; 10: SB_AA64_RESET_HIGH
                       0                                ; 11: 0
                       (+ +car+ #x454)                  ; 12: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 13: release Core 0
                       (+ +flow+ #x04)                  ; 14: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 15: HALT mode 2
  (emit-at +iram-code+)
  (emit #xE3A00101)
  (emit #xE3800801)
  (emit #xE3800C08)
  (emit-bpmp-store-lit 0 1)
  (emit-bpmp-store-lit 2 3)
  (emit-bpmp-store-lit 4 5)
  (emit-bpmp-store-lit 4 6)
  (emit-bpmp-store-lit 4 7)
  (emit-bpmp-store-lit 8 9)
  (emit-bpmp-store-lit 10 11)
  (emit-bpmp-store-lit 12 13)
  (emit-bpmp-store-lit 14 15)
  (emit +arm-b-self+))

;; Stage 2a: 4-Core CCPLEX EL3 -> EL2h with GIC-400 PPI 26 & SysCtr0 setup
(defun emit-ccplex-el3 ()
  (emit-unexp-handler +el3-unexp+ 6)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-at +tzram+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp3-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el3-cur+))                   ; CurrentEL = 12
  (emit-imm32 9 +vbar-el3+)
  (emit (a64-msr 3 6 12 0 0 9))                         ; VBAR_EL3
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit-imm32 9 19200000)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0 = 19.2 MHz
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1 = 3
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | FIQ | NS
  ;; Core 0 configures shared GICD_CTLR=3, enables SYSCTR, and wakes Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR = EnableGrp0 | EnableGrp1
    (emit-imm32 11 +sysctr+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 11 0))                            ; SYSCTR.EN = 1
    (emit-imm32 11 +pmc-toggle+)
    (emit-imm32 9 #x109) (emit (a64-strw 9 11 0))       ; CE1
    (emit-imm32 9 #x10A) (emit (a64-strw 9 11 0))       ; CE2
    (emit-imm32 9 #x10B) (emit (a64-strw 9 11 0))       ; CE3
    (emit-imm32 11 (+ +sb+ #x30))
    (emit-imm32 9 +tzram+) (emit (a64-strw 9 11 0))
    (emit-imm32 9 0)       (emit (a64-strw 9 11 4))
    (emit-imm32 11 (+ +car+ #x454))
    (emit-imm32 9 +rel-sec-mask+) (emit (a64-strw 9 11 0))
    (emit (a64-dsb-ish))
    (let ((lbl *emit-pc*)) (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  ;; Banked per-core GICD PPI 26 (CNTHP) + GICC enable on ALL 4 cores
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))                           ; GICD_IGROUPR0 = #xFFFFFFFF (Grp1 NS)
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 = #x04000000 (PPI 26)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR = #xFF
  (emit-imm32 9 #x0B)
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR = #x0B
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 2b: 4-Core CCPLEX EL2h (CNTHP PPI 26 IRQ, CNTVOFF_EL2, HCR/CPTR traps, VI/VF HVC)
(defun emit-ccplex-el2 ()
  (emit-unexp-handler +el2-unexp+ 4)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-vec-branch +vbar-el2+ #x280 +el2-irq-el2h+)
  (emit-vec-branch +vbar-el2+ #x400 +el2-sync-low+)

  ;; EL2h IRQ Handler (VBAR_EL2 + 0x280): expects INTID 26 (CNTHP)
  ;; Clobbers only X10..X13 so X9/X19..X22 stay intact.
  (emit-at +el2-irq-el2h+)
  (emit-imm32 10 +gicc+)
  (emit (a64-ldrw 11 10 #x00C))                         ; W11 = GICC_IAR (read FIRST!)
  (emit (a64-mrs 3 4 14 2 1 12))                        ; W12 = CNTHP_CTL_EL2 (expect 5)
  (emit (a64-strw 11 21 +mb-cnthp-iar+))
  (emit (a64-strw 12 21 +mb-cnthp-ctl+))
  (emit (a64-ldrw 13 21 +mb-cnthp-cnt+))
  (emit (a64-add-w-imm 13 13 1))
  (emit (a64-strw 13 21 +mb-cnthp-cnt+))
  (emit-imm32 13 0)
  (emit (a64-msr 3 4 14 2 1 13))                        ; CNTHP_CTL_EL2 = 0 (disable)
  (emit (a64-dsb-ish))
  (emit (a64-strw 11 10 #x010))                         ; GICC_EOIR = W11
  (emit (a64-isb))
  (emit (a64-eret))

  ;; Lower-EL AArch64 Synchronous Handler (VBAR_EL2 + 0x400)
  (emit-at +el2-sync-low+)
  (emit (a64-mrs 3 4 5 2 0 9))                          ; W9 = ESR_EL2
  (emit-el2-trap-case +esr-twi+        +mb-twi-cnt+     +mb-twi-esr+     :advance-elr t)
  (emit-el2-trap-case +esr-tsc+        +mb-tsc-cnt+     +mb-tsc-esr+     :advance-elr t)
  (emit-el2-trap-case +esr-tfp+        +mb-tfp-cnt+     +mb-tfp-esr+     :advance-elr nil :clear-tfp t)
  (emit-el2-trap-case +esr-tvm+        +mb-tvm-cnt+     +mb-tvm-esr+     :advance-elr t)
  (emit-el2-trap-case +esr-trvm+       +mb-trvm-cnt+    +mb-trvm-esr+    :advance-elr t)
  (emit-el2-trap-case +esr-hvc-clr+    +mb-hvc-clr-cnt+ +mb-hvc-clr-esr+ :advance-elr nil :set-hcr-run t)
  (emit-el2-trap-case +esr-hvc-set-vi+ +mb-hvc-set-vi+  nil              :advance-elr nil :hcr-or +hcr-vi-bit+)
  (emit-el2-trap-case +esr-hvc-clr-vi+ +mb-hvc-clr-vi+  nil              :advance-elr nil :hcr-bic +hcr-vi-bit+)
  (emit-el2-trap-case +esr-hvc-set-vf+ +mb-hvc-set-vf+  nil              :advance-elr nil :hcr-or +hcr-vf-bit+)
  (emit-el2-trap-case +esr-hvc-clr-vf+ +mb-hvc-clr-vf+  nil              :advance-elr nil :hcr-bic +hcr-vf-bit+ :save-hcr t)
  (emit (a64-b (ash (- +el2-unexp+ *emit-pc*) -2)))

  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))                     ; X21 = +shared+ + 4 * core_id
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))                         ; VBAR_EL2
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  ;; Phase 1: HCR_EL2 = RW | IMO (#x80000010), fire CNTHP (PPI 26) across all 4 cores
  (emit-imm64 9 +hcr-el2-cnthp+)
  (emit (a64-msr 3 4 1 1 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit (a64-lsl-x-imm 9 19 3))
  (emit (a64-add-x-imm 9 9 16))
  (emit (a64-msr 3 4 14 2 0 9))                         ; CNTHP_TVAL_EL2 = 16 + core_id * 8
  (emit-imm32 9 1)
  (emit (a64-msr 3 4 14 2 1 9))                         ; CNTHP_CTL_EL2 = 1
  (emit (a64-isb))
  (emit (a64-daifclr 2))
  (emit-wait-eq 21 +mb-cnthp-cnt+ 1)
  (emit (a64-daifset 2))
  (emit-barrier +mb-bar-cnthp+)
  ;; Program distinct per-core CNTVOFF_EL2 = (core_id + 1) * #x1000
  (emit (a64-add-x-imm 9 19 1))
  (emit (a64-lsl-x-imm 9 9 12))
  (emit (a64-msr 3 4 14 0 3 9))                         ; CNTVOFF_EL2
  (emit (a64-strw 9 21 +mb-cntvoff-exp+))
  ;; Phase 2: enable HCR_EL2 trap suite + CPTR_EL2.TFP before dropping to EL1h
  (emit-imm32 9 +cptr-tfp+)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = TFP
  (emit-imm64 9 +hcr-el2-traps+)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2 = RW|TRVM|TVM|TSC|TWI|IMO|FMO
  (emit (a64-isb))
  ;; Drop to EL1h (D/A/I/F masked via SPSR_EL2)
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 3: 4-Core EL0t (+el0-entry+, X19 = core_id, never read MPIDR_EL1 in EL0)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +mb-el0-seen+))
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core EL1h (traps -> CNTVOFF -> vIRQ/vFIQ -> L3 MMU/AT/align -> EL0t)
(defun emit-ccplex-el1 ()
  (emit-unexp-handler +el1-unexp+ 0)
  (dolist (off '(#x000 #x080 #x100 #x180 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x200 +el1-sync-spx+)
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq-el1h+)
  (emit-vec-branch +vbar-el1+ #x300 +el1-fiq-el1h+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)

  ;; EL1h Virtual IRQ Handler (VBAR_EL1 + 0x280)
  (emit-at +el1-irq-el1h+)
  (emit (a64-ldrw 14 21 +mb-virq-cnt+))
  (emit (a64-add-w-imm 14 14 1))
  (emit (a64-strw 14 21 +mb-virq-cnt+))
  (emit (a64-dsb-ish))
  (emit (a64-hvc +hvc-clr-vi+))
  (emit (a64-isb))
  (emit (a64-eret))

  ;; EL1h Virtual FIQ Handler (VBAR_EL1 + 0x300)
  (emit-at +el1-fiq-el1h+)
  (emit (a64-ldrw 14 21 +mb-vfiq-cnt+))
  (emit (a64-add-w-imm 14 14 1))
  (emit (a64-strw 14 21 +mb-vfiq-cnt+))
  (emit (a64-dsb-ish))
  (emit (a64-hvc +hvc-clr-vf+))
  (emit (a64-isb))
  (emit (a64-eret))

  ;; Current-EL SPx Synchronous Handler (VBAR_EL1 + 0x200): A/SA alignment faults
  (emit-at +el1-sync-spx+)
  (emit (a64-mrs 3 0 5 2 0 9))                          ; W9 = ESR_EL1
  ;; Case 1: SCTLR_EL1.A Data Abort (EC=#x25, IL=1, DFSC=#x21)
  (emit-imm32 10 +esr-align-dab+)
  (emit (a64-cmp-w-reg 9 10))
  (let ((b-not-align *emit-pc*))
    (emit 0)
    (emit (a64-strw 9 21 +mb-align-esr+))
    (emit (a64-mrs 3 0 6 0 0 10))                       ; X10 = FAR_EL1
    (emit (a64-strx 10 22 +mb-align-far+))
    (emit (a64-ldrw 10 21 +mb-align-cnt+))
    (emit (a64-add-w-imm 10 10 1))
    (emit (a64-strw 10 21 +mb-align-cnt+))
    (emit (a64-mrs 3 0 4 0 1 10))                       ; X10 = ELR_EL1
    (emit (a64-add-x-imm 10 10 4))
    (emit (a64-msr 3 0 4 0 1 10))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-not-align (a64-b-ne (ash (- lbl b-not-align) -2)))))
  ;; Case 2: SCTLR_EL1.SA SP Alignment Fault (EC=#x26, IL=1)
  (emit-imm32 10 +esr-sp-align+)
  (emit (a64-cmp-w-reg 9 10))
  (let ((b-not-sa *emit-pc*))
    (emit 0)
    (emit (a64-strw 9 21 +mb-sa-esr+))
    (emit (a64-ldrw 10 21 +mb-sa-cnt+))
    (emit (a64-add-w-imm 10 10 1))
    (emit (a64-strw 10 21 +mb-sa-cnt+))
    (emit (a64-mrs 3 0 4 0 1 10))                       ; X10 = ELR_EL1
    (emit (a64-add-x-imm 10 10 4))
    (emit (a64-msr 3 0 4 0 1 10))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-not-sa (a64-b-ne (ash (- lbl b-not-sa) -2)))))
  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2)))

  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))                     ; X21 = +shared+ + 4 * core_id
  (emit (a64-add-x-lsl 22 20 19 3))                     ; X22 = +shared+ + 8 * core_id
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1
  ;; Enable EL1 FP access so CPTR_EL2.TFP traps to EL2 instead of EL1
  (emit-imm32 9 +cpacr-fpen+)
  (emit (a64-msr 3 0 1 0 2 9))                          ; CPACR_EL1.FPEN = 3
  (emit (a64-isb))

  ;; 2a) EL2 Hypervisor Trap Suite
  (emit (a64-wfi))                                      ; TWI -> EC=#x01
  (emit (a64-smc +trap-imm+))                           ; TSC -> EC=#x17
  (emit (a64-mrs 3 3 4 4 0 9))                          ; TFP -> EC=#x07 (clear & retry)
  (emit (a64-msr 3 0 13 0 1 9))                         ; TVM -> EC=#x18 (CONTEXTIDR_EL1)
  (emit (a64-mrs 3 0 13 0 1 9))                         ; TRVM -> EC=#x18 (CONTEXTIDR_EL1)
  (emit (a64-hvc +hvc-clr-traps+))                      ; clear TRVM/TVM/TSC/TWI, keep RW|IMO|FMO
  (emit-barrier +mb-bar-traps+)

  ;; 2b) Verify CNTPCT_EL0 - CNTVCT_EL0 matches per-core CNTVOFF_EL2
  (emit (a64-mrs 3 3 14 0 1 9))                         ; X9  = CNTPCT_EL0
  (emit (a64-mrs 3 3 14 0 2 10))                        ; X10 = CNTVCT_EL0
  (emit (a64-sub-x 11 9 10))                            ; X11 = CNTPCT - CNTVCT
  (emit (a64-strx 11 22 +mb-cntv-delta64+))

  ;; 2c) Live EL2 -> EL1 Virtual IRQ & Virtual FIQ injection
  (emit (a64-hvc +hvc-set-vi+))
  (emit (a64-daifclr 2))
  (emit (a64-isb))
  (emit (a64-daifset 2))
  (emit-wait-eq 21 +mb-virq-cnt+ 1)
  (emit-barrier +mb-bar-virq+)

  (emit (a64-hvc +hvc-set-vf+))
  (emit (a64-daifclr 1))
  (emit (a64-isb))
  (emit (a64-daifset 1))
  (emit-wait-eq 21 +mb-vfiq-cnt+ 1)
  (emit-barrier +mb-bar-vfiq+)

  ;; 3a) Enable Stage-1 L3 MMU & run AT/PAR_EL1 checks
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))                         ; MAIR_EL1
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))                          ; TCR_EL1
  (emit-imm32 9 +pt-l1+)
  (emit (a64-msr 3 0 2 0 0 9))                          ; TTBR0_EL1
  (emit (a64-tlbi-vmalle1))
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 9))                          ; SCTLR_EL1 = M | C | I
  (emit (a64-isb))

  (emit-imm32 10 +va-map+)
  (emit (a64-at-s1e1r 10))
  (emit (a64-isb))
  (emit (a64-mrs 3 0 7 4 0 9))                          ; PAR_EL1
  (emit (a64-strx 9 22 +mb-par-s1e1r-map+))
  (emit (a64-ldrw 9 10 0))                              ; live read from VA_MAP
  (emit (a64-strw 9 21 +mb-va-map-rd+))

  (emit-imm32 10 +va-ro+)
  (emit (a64-at-s1e0r 10))
  (emit (a64-isb))
  (emit (a64-mrs 3 0 7 4 0 9))
  (emit (a64-strx 9 22 +mb-par-s1e0r-ro+))

  (emit (a64-at-s1e0w 10))
  (emit (a64-isb))
  (emit (a64-mrs 3 0 7 4 0 9))
  (emit (a64-strx 9 22 +mb-par-s1e0w-ro+))

  (emit-imm32 10 +va-unmap+)
  (emit (a64-at-s1e1r 10))
  (emit (a64-isb))
  (emit (a64-mrs 3 0 7 4 0 9))
  (emit (a64-strx 9 22 +mb-par-s1e1r-unmap+))

  (emit-barrier +mb-bar-at+)

  ;; 3b) Live SCTLR_EL1.A and SCTLR_EL1.SA alignment fault recovery
  (emit-imm32 9 +sctlr-on-a-sa+)
  (emit (a64-msr 3 0 1 0 0 9))                          ; SCTLR_EL1 = M | A | C | SA | I
  (emit (a64-isb))

  (emit-imm32 10 +va-unalign+)
  (emit (a64-ldrx 9 10 0))                              ; EC=#x25, DFSC=#x21; skipped

  (emit (a64-add-x-imm 14 31 0))                        ; X14 = aligned SP
  (emit (a64-add-x-imm 15 14 8))                        ; X15 = SP + 8 (misaligned)
  (emit (a64-mov-sp-x 15))
  (emit (a64-ldrx 9 31 0))                              ; EC=#x26; skipped
  (emit (a64-mov-sp-x 14))                              ; restore aligned SP

  (emit-imm32 9 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))

  (emit-barrier +mb-bar-align+)

  ;; 4) Drop cleanly to EL0t (X19 carries core_id; never read MPIDR_EL1 in EL0)
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; EL0t Synchronous Handler (VBAR_EL1 + 0x400): expects SVC #0x7F
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 9))                          ; W9 = ESR_EL1
  (emit-imm32 10 +esr-svc-done+)
  (emit (a64-cmp-w-reg 9 10))
  (let ((b-unexp *emit-pc*))
    (emit 0)
    (emit (a64-strw 9 21 +mb-done-esr+))
    (emit (a64-mrs 3 0 4 0 0 10))                       ; SPSR_EL1
    (emit (a64-strw 10 21 +mb-el0-spsr+))
    (emit (a64-dsb-ish))
    (emit-imm32 24 (+ +shared+ +mb-done-cnt+))
    (emit-atomic-inc 24 25 26)
    (emit-wait-eq 20 +mb-done-cnt+ 4)
    ;; Core 0 stamps PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2600000
    (emit (a64-cmp-w-imm 19 0))
    (let ((b-done-sec *emit-pc*))
      (emit 0)
      (emit-imm32 11 +pmc+)
      (emit-imm32 12 4)
      (emit (a64-strw 12 11 #x05C))                     ; PMC_SCRATCH3 = 4
      (emit-imm32 12 +done-mark+)
      (emit (a64-strw 12 11 #x060))                     ; PMC_SCRATCH4 = #xD2600000
      (emit-imm32 12 1)
      (emit (a64-strw 12 20 +mb-done-flag+))
      (let ((lbl *emit-pc*)) (patch32 b-done-sec (a64-b-ne (ash (- lbl b-done-sec) -2)))))
    (emit (a64-b 0))
    (let ((lbl *emit-pc*)) (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2)))))

  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2))))

(defun run-test ()
  (soc-reset)
  (setq sys.nx.soc::*soc-unmapped* 0)
  (dotimes (i 256) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  ;; Seed backing pages & build Stage-1 L3 page tables
  (w32 +pa-map+ +map-magic+)
  (w32 +pa-ro+  +ro-magic+)
  (build-stage1-tables)

  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 800000)

  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h -> EL1h -> EL0t and returned via SVC #0x7F"
         (list (r32-range (+ +shared+ +mb-el3-cur+) 4)
               (r32-range (+ +shared+ +mb-el2-cur+) 4)
               (r32-range (+ +shared+ +mb-el1-cur+) 4)
               (r32-range (+ +shared+ +mb-el0-seen+) 4)
               (mapcar (lambda (s) (logand s #x0FFFFFFF))
                       (r32-range (+ +shared+ +mb-el0-spsr+) 4))
               (r32-range (+ +shared+ +mb-done-esr+) 4))
         (list '(12 12 12 12) '(8 8 8 8) '(4 4 4 4) '(1 1 1 1)
               '(0 0 0 0)
               (list +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+)))

  (let ((cntvoff-ok t))
    (dotimes (c 4)
      (let* ((exp (* (+ c 1) #x1000))
             (got-exp (r32 (+ +shared+ +mb-cntvoff-exp+ (* c 4))))
             (delta (r64 (+ +shared+ +mb-cntv-delta64+ (* c 8)))))
        (unless (and (= got-exp exp)
                     (<= (abs (- delta exp)) 4))
          (setq cntvoff-ok nil))))
    (check "Per-core CNTHP (PPI 26, IAR=26, CTL=5, count=1) and CNTVOFF_EL2 delta matched"
           (list (r32-range (+ +shared+ +mb-cnthp-iar+) 4)
                 (r32-range (+ +shared+ +mb-cnthp-ctl+) 4)
                 (r32-range (+ +shared+ +mb-cnthp-cnt+) 4)
                 cntvoff-ok)
           (list (list +ppi-cnthp+ +ppi-cnthp+ +ppi-cnthp+ +ppi-cnthp+)
                 '(5 5 5 5)
                 '(1 1 1 1)
                 t)))

  (check "All 4 cores trapped HCR_EL2 TWI/TSC/TVM/TRVM, CPTR_EL2.TFP, and HVC #0x60"
         (list (r32-range (+ +shared+ +mb-twi-cnt+) 4)
               (r32-range (+ +shared+ +mb-twi-esr+) 4)
               (r32-range (+ +shared+ +mb-tsc-cnt+) 4)
               (r32-range (+ +shared+ +mb-tsc-esr+) 4)
               (r32-range (+ +shared+ +mb-tfp-cnt+) 4)
               (r32-range (+ +shared+ +mb-tfp-esr+) 4)
               (r32-range (+ +shared+ +mb-tvm-cnt+) 4)
               (r32-range (+ +shared+ +mb-tvm-esr+) 4)
               (r32-range (+ +shared+ +mb-trvm-cnt+) 4)
               (r32-range (+ +shared+ +mb-trvm-esr+) 4)
               (r32-range (+ +shared+ +mb-hvc-clr-cnt+) 4)
               (r32-range (+ +shared+ +mb-hvc-clr-esr+) 4))
         (list '(1 1 1 1) (list +esr-twi+ +esr-twi+ +esr-twi+ +esr-twi+)
               '(1 1 1 1) (list +esr-tsc+ +esr-tsc+ +esr-tsc+ +esr-tsc+)
               '(1 1 1 1) (list +esr-tfp+ +esr-tfp+ +esr-tfp+ +esr-tfp+)
               '(1 1 1 1) (list +esr-tvm+ +esr-tvm+ +esr-tvm+ +esr-tvm+)
               '(1 1 1 1) (list +esr-trvm+ +esr-trvm+ +esr-trvm+ +esr-trvm+)
               '(1 1 1 1) (list +esr-hvc-clr+ +esr-hvc-clr+ +esr-hvc-clr+ +esr-hvc-clr+)))

  (check "EL2 -> EL1 virtual IRQ (VI) and virtual FIQ (VF) injected once and cleared on all 4 cores"
         (list (r32-range (+ +shared+ +mb-hvc-set-vi+) 4)
               (r32-range (+ +shared+ +mb-virq-cnt+) 4)
               (r32-range (+ +shared+ +mb-hvc-clr-vi+) 4)
               (r32-range (+ +shared+ +mb-hvc-set-vf+) 4)
               (r32-range (+ +shared+ +mb-vfiq-cnt+) 4)
               (r32-range (+ +shared+ +mb-hvc-clr-vf+) 4)
               (r32-range (+ +shared+ +mb-hcr-after+) 4))
         (list '(1 1 1 1) '(1 1 1 1) '(1 1 1 1)
               '(1 1 1 1) '(1 1 1 1) '(1 1 1 1)
               (list +hcr-el2-run+ +hcr-el2-run+ +hcr-el2-run+ +hcr-el2-run+)))

  (let ((at-ok t))
    (dotimes (c 4)
      (let ((p-map   (r64 (+ +shared+ +mb-par-s1e1r-map+   (* c 8))))
            (p-ro-r  (r64 (+ +shared+ +mb-par-s1e0r-ro+    (* c 8))))
            (p-ro-w  (r64 (+ +shared+ +mb-par-s1e0w-ro+    (* c 8))))
            (p-unmap (r64 (+ +shared+ +mb-par-s1e1r-unmap+ (* c 8))))
            (rd-map  (r32 (+ +shared+ +mb-va-map-rd+       (* c 4)))))
        (unless (and (= (logand p-map #xFFFFFFFFF001) +pa-map+)
                     (= (ash p-map -56) #xFF)
                     (= rd-map +map-magic+)
                     (= (logand p-ro-r #xFFFFFFFFF001) +pa-ro+)
                     (= (ash p-ro-r -56) #xFF)
                     (= (logand p-ro-w #xFFF) +par-perm-l3+)
                     (= (logand p-unmap #xFFF) +par-trans-l3+))
          (setq at-ok nil))))
    (check "All 4 cores passed Stage-1 L3 AT S1E1R/S1E0R/S1E0W and PAR_EL1 checks"
           at-ok t))

  (let ((align-ok t))
    (dotimes (c 4)
      (unless (and (= (r32 (+ +shared+ +mb-align-cnt+ (* c 4))) 1)
                   (= (r32 (+ +shared+ +mb-align-esr+ (* c 4))) +esr-align-dab+)
                   (= (r64 (+ +shared+ +mb-align-far+ (* c 8))) +va-unalign+)
                   (= (r32 (+ +shared+ +mb-sa-cnt+ (* c 4))) 1)
                   (= (r32 (+ +shared+ +mb-sa-esr+ (* c 4))) +esr-sp-align+))
        (setq align-ok nil)))
    (check "All 4 cores recovered from SCTLR_EL1.A (DFSC=#x21) and SA (EC=#x26) faults"
           align-ok t))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               sys.nx.soc::*soc-unmapped*)
         (list 1 4 +done-mark+ 0 0))

  (format t "nx_coldboot_smp4_el2_hypervisor_grand_milestone_slice260: all passed~%"))

(run-test)
