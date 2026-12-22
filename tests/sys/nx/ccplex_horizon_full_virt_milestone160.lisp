;;;; ccplex_horizon_full_virt_milestone160.lisp - Slice 160: Horizon Kernel
;;;;   Full Cortex-A57 4-Level SecMon/Hypervisor/Horizon Milestone:
;;;;   3-Regime MMU Stack (EL3 + EL2 + EL1/EL0) + HCR_EL2.IMO/VI Virtual IRQ
;;;;   + SCR_EL3.FIQ Group 0 FIQ + HCR_EL2.AMO/VSE Virtual SError:
;;;;   - Secure EL3 (+tzram-c0+ = #x7C010000):
;;;;     - Enables EL3 Stage-1 MMU (TTBR0_EL3, TCR_EL3, MAIR_EL3, TLBI ALLE3,
;;;;       SCTLR_EL3=#x1005) mapping TZRAM, remapped mailbox #x00C06000 ->
;;;;       +shared-pa+, and GICD/GICC/TMR1 MMIO (unique TLB slots).
;;;;     - Configures GICv2 (GICD_IGROUPR0..3=#xFFFFFFFF, GICD_CTLR=#x3,
;;;;       GICC_PMR=#xFF, GICC_CTLR=#xB EnableGrp0|EnableGrp1|FIQEn).
;;;;     - Installs VBAR_EL3:
;;;;       - +0x400 SMC #1: switches SPI 0 to Secure Group 0
;;;;         (GICD_IGROUPR1=#xFFFFFFFE), el3-smc-cnt++, ERET.
;;;;       - +0x500 Secure Group 0 FIQ: reads GICC_IAR == 32, acks TMR1_PCR,
;;;;         writes GICC_EOIR, el3-fiq-cnt++, ERET.
;;;;     - Sets CNTFRQ_EL0=19200000, SCR_EL3=#x505 (RW|HCE|FIQ|NS), ERETs to
;;;;       NS EL2h (#x3C9).
;;;;   - NS EL2h:
;;;;     - Enables EL2 Stage-1 MMU (TTBR0_EL2, SCTLR_EL2=#x1005) mapping EL2
;;;;       code/vectors/stack, remapped mailbox #x00807000 -> +shared-pa+,
;;;;       and LIC0/GICD/GICC/TMR1 MMIO (unique TLB slots).
;;;;     - Enables LIC0 + GICv2 SPI 0 (INTID=32, TMR1), installs VBAR_EL2:
;;;;       - +0x480 physical Group 1 IRQ (IMO=1): reads GICC_IAR == 32, acks
;;;;         TMR1_PCR, writes GICC_EOIR, el2-pirq-cnt++, sets HCR_EL2.VI=1
;;;;         (#x800000B0), ERET.
;;;;       - +0x400 HVC #1 clears VI (#x80000030), HVC #2 sets VSE (#x80000130),
;;;;         HVC #3 clears VSE (#x80000030), el2-hvc-cnt++, ERET.
;;;;     - Sets HCR_EL2=#x80000030 (RW|AMO|IMO), ERETs to NS EL1h (SPSR=#x5).
;;;;   - NS EL1h:
;;;;     - Enables EL1/EL0 split MMU (TTBR0_EL1 ASID=1 + TTBR1_EL1, unique TLB
;;;;       slots including +va-el1-tmr+ -> PA +tmr+).
;;;;     - Installs VBAR_EL1:
;;;;       - +0x280 & +0x480 Virtual IRQ: el1-virq-cnt++, HVC #1, ERET.
;;;;       - +0x380 & +0x580 Virtual SError: el1-vse-cnt++, HVC #3, ERET.
;;;;       - +0x400 SVC #1 arms TMR1 (Group 1 -> EL2 IMO -> EL1 VI);
;;;;         SVC #2 calls HVC #2 (-> EL1 VSE);
;;;;         SVC #3 calls SMC #1 (SPI 0 -> Group 0) + re-arms TMR1 (-> EL3 FIQ).
;;;;     - Drops to NS EL0t (SPSR_EL1=0, TPIDRRO_EL0=#xC0001600).
;;;;   - NS EL0t (x19..x21, handlers use x10..x15):
;;;;     - SVC #1 -> spins until el1-virq-cnt == 1.
;;;;     - SVC #2 -> spins until el1-vse-cnt == 1.
;;;;     - SVC #3 -> spins until el3-fiq-cnt == 1.
;;;;     - Writes #xD1600000 and parks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +grp0-spi0+       #xFFFFFFFE) ; INTID 32 (SPI 0) Group 0, others Group 1
(defconstant +lic+             #x60004000)
(defconstant +tmr+             #x60005000)
(defconstant +gicd+            #x50041000)
(defconstant +gicc+            #x50042000)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C000)
(defconstant +pmc-base+        #x7000E400)

;; TZRAM layout (Secure EL3, #x7C010000..#x7C013FFF)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +el3-smc-pa+      #x7C010800)
(defconstant +vbar-el3-pa+     #x7C011000)
(defconstant +el3-pfiq-pa+     #x7C012000)
(defconstant +sp-el3-page-pa+  #x7C013000)
(defconstant +sp-el3-c0+       #x7C013800)

;; Physical DRAM layout (unique 4 KiB pages / TLB slots)
(defconstant +el2-boot-pa+     #x80008000)
(defconstant +el2-sync-pa+     #x80008800)
(defconstant +el2-pirq-pa+     #x80008C00)
(defconstant +vbar-el2-pa+     #x8000A000)
(defconstant +sp-el2-page-pa+  #x8000B000)
(defconstant +sp-el2-pa+       #x8000B800)

(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-high-pa+     #x80010400)
(defconstant +el1-sync-pa+     #x80010800)
(defconstant +el1-virq-pa+     #x80011000)
(defconstant +el1-vse-pa+      #x80012000)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-page-pa+  #x80016000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

;; EL0 backing pages
(defconstant +el0-code-pa+     #x80032000)
(defconstant +el0-stk-pa+      #x80034000)

;; EL1 Split Stage-1 MMU page tables (4 KiB granule, T0SZ=25, T1SZ=25, AS=0)
(defconstant +pt0-l1+          #x80040000)
(defconstant +pt0-l2-lo+       #x80041000)
(defconstant +pt0-l3-lo+       #x80042000)
(defconstant +pt0-l2-id+       #x80043000)
(defconstant +pt0-l3-id+       #x80044000)
(defconstant +pt1-l1+          #x80060000)
(defconstant +pt1-l2+          #x80061000)
(defconstant +pt1-l3+          #x80062000)
(defconstant +ttbr0-asid1+     #x0001000080040000)

;; EL2 Stage-1 MMU page tables (4 KiB granule, T0SZ=25, PS=4 44-bit)
(defconstant +pt2-l1+          #x80050000)
(defconstant +pt2-l2-alias+    #x80051000)
(defconstant +pt2-l3-alias+    #x80052000)
(defconstant +pt2-l2-id+       #x80053000)
(defconstant +pt2-l3-id+       #x80054000)
(defconstant +pt2-l2-mmio+     #x80055000)
(defconstant +pt2-l3-gic+      #x80056000)
(defconstant +pt2-l3-tmr+      #x80057000)

;; Secure EL3 Stage-1 MMU page tables (4 KiB granule, T0SZ=25, PS=4 44-bit)
(defconstant +pt3-l1+          #x80070000)
(defconstant +pt3-l2-alias+    #x80071000)
(defconstant +pt3-l3-alias+    #x80072000)
(defconstant +pt3-l2-id+       #x80073000)
(defconstant +pt3-l3-id+       #x80074000)
(defconstant +pt3-l3-gic+      #x80075000)
(defconstant +pt3-l3-tmr+      #x80076000)

;; Virtual addresses (unique TLB slots (va >> 12) & #x3F within each regime)
;; EL3: #x01 GICD, #x02 GICC, #x05 TMR, #x06 shared, #x10..#x13 TZRAM
(defconstant +va-el3-shared+   #x0000000000C06000)

;; EL2: #x01 GICD, #x02 GICC, #x04 LIC, #x05 TMR, #x07 shared, #x08/#x0A/#x0B EL2
(defconstant +va-el2-shared+   #x0000000000807000)

;; EL1/EL0: #x02 code, #x04 sp, #x05 TMR, #x0F shared-el0,
;;          #x10 high/sync, #x11 virq, #x12 vse, #x14 vbar, #x16 sp-el1, #x20 shared
(defconstant +va-el1-tmr+      #xFFFFFFFF80005000)
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-sync+     #xFFFFFFFF80010800)
(defconstant +va-el1-virq+     #xFFFFFFFF80011000)
(defconstant +va-el1-vse+      #xFFFFFFFF80012000)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x000000000040F000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1, AttrIndx=0)
(defconstant +pte-table+         #x003)
(defconstant +pte-priv-rw+       #x703)
(defconstant +pte-priv-ro+       #x783)
(defconstant +pte-el0-rw-ng+     #xF43)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-el3-val+     #x0000000000040019) ; PS=4 (44-bit), TG0=4K, T0SZ=25
(defconstant +tcr-el2-val+     #x0000000000040019) ; PS=4 (44-bit), TG0=4K, T0SZ=25
(defconstant +tcr-el1-val+     #x0000000080190019) ; T1SZ=25, TG1=4K, T0SZ=25, TG0=4K
(defconstant +mair-el3-val+    #x00000000000000FF) ; Attr0=#xFF (Normal WBWA)
(defconstant +mair-el2-val+    #x00000000000000FF) ; Attr0=#xFF (Normal WBWA)
(defconstant +mair-el1-val+    #x00000000000000FF) ; Attr0=#xFF (Normal WBWA)
(defconstant +sctlr-on+        #x00001005)         ; M=1 | C=1 | I=1
(defconstant +scr-el3-fiq+     #x00000505)         ; RW | HCE | FIQ | NS
(defconstant +hcr-el2-base+    #x80000030)         ; RW | AMO | IMO
(defconstant +hcr-el2-vi+      #x800000B0)         ; RW | AMO | IMO | VI
(defconstant +hcr-el2-vse+     #x80000130)         ; RW | AMO | IMO | VSE
(defconstant +spsr-el2h+       #x000003C9)         ; EL2h, DAIF masked
(defconstant +spsr-el1h-unmk+  #x00000005)         ; EL1h, I=0, F=0, A=0
(defconstant +spsr-el0t-unmk+  #x00000000)         ; EL0t, I=0, F=0, A=0
(defconstant +gicc-ctlr-fiqen+ #x0000000B)         ; EnableGrp0 | EnableGrp1 | FIQEn

;; Timer / GIC constants
(defconstant +tmr1-intid+      32)
(defconstant +tmr1-oneshot-50+ (logior (ash 1 31) 50))
(defconstant +tmr1-w1c+        (ash 1 30))

;; Sentinels
(defconstant +tpidrro-tag+     #xC0001600)
(defconstant +done-mark+       #xD1600000)

;; Shared RAM mailbox offsets
(defconstant +off-el3-cur+       #x00)
(defconstant +off-el2-cur+       #x04)
(defconstant +off-el1-cur+       #x08)
(defconstant +off-el0-cur+       #x0C)
(defconstant +off-el0-tpidrro+   #x10)
(defconstant +off-tmr-req+       #x14)
(defconstant +off-el2-pirq-cnt+  #x18)
(defconstant +off-pirq-intid+    #x1C)
(defconstant +off-el1-virq-cnt+  #x20)
(defconstant +off-el1-vse-cnt+   #x24)
(defconstant +off-el2-hvc-cnt+   #x28)
(defconstant +off-hvc-esr+       #x2C)
(defconstant +off-svc-cnt+       #x30)
(defconstant +off-svc-esr+       #x34)
(defconstant +off-el3-smc-cnt+   #x38)
(defconstant +off-smc-esr+       #x3C)
(defconstant +off-el3-fiq-cnt+   #x40)
(defconstant +off-fiq-intid+     #x44)
(defconstant +off-fault-cnt+     #x48)
(defconstant +off-fault-esr+     #x4C)
(defconstant +off-done+          #x50)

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
(defun a64-lsr-w-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
(defun a64-uxth-w (rd rn)
  (declare (type u32 rd rn))
  (logior #x53003C00 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)
  (declare (type integer off-words))
  (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)
  (declare (type integer off-words))
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-svc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-hvc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defun a64-msr-cntfrq-el0 (rt)   (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-tpidrro-el0 (rt)  (declare (type u32 rt)) (logior #xD51BD060 rt))
(defun a64-mrs-tpidrro-el0 (rt)  (declare (type u32 rt)) (logior #xD53BD060 rt))
(defun a64-mrs-currentel (rt)    (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)       (declare (type u32 rt)) (logior #xD5184100 rt))

(defun a64-msr-sctlr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E1000 rt))
(defun a64-msr-scr-el3 (rt)      (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-ttbr0-el3 (rt)    (declare (type u32 rt)) (logior #xD51E2000 rt))
(defun a64-msr-tcr-el3 (rt)      (declare (type u32 rt)) (logior #xD51E2040 rt))
(defun a64-msr-mair-el3 (rt)     (declare (type u32 rt)) (logior #xD51EA200 rt))
(defun a64-msr-vbar-el3 (rt)     (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-spsr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)      (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-mrs-esr-el3 (rt)      (declare (type u32 rt)) (logior #xD53E5200 rt))

(defun a64-msr-hcr-el2 (rt)      (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-sctlr-el2 (rt)    (declare (type u32 rt)) (logior #xD51C1000 rt))
(defun a64-msr-ttbr0-el2 (rt)    (declare (type u32 rt)) (logior #xD51C2000 rt))
(defun a64-msr-tcr-el2 (rt)      (declare (type u32 rt)) (logior #xD51C2040 rt))
(defun a64-msr-mair-el2 (rt)     (declare (type u32 rt)) (logior #xD51CA200 rt))
(defun a64-msr-vbar-el2 (rt)     (declare (type u32 rt)) (logior #xD51CC000 rt))
(defun a64-msr-spsr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C4000 rt))
(defun a64-msr-elr-el2 (rt)      (declare (type u32 rt)) (logior #xD51C4020 rt))
(defun a64-mrs-esr-el2 (rt)      (declare (type u32 rt)) (logior #xD53C5200 rt))

(defun a64-msr-vbar-el1 (rt)     (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)      (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)      (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)     (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)    (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)    (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)      (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)    (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-tlbi-alle3+   #xD50E871F)
(defconstant +insn-tlbi-alle2+   #xD50C871F)
(defconstant +insn-dsb-ish+      #xD5033B9F)
(defconstant +insn-isb+          #xD5033FDF)
(defconstant +insn-eret+         #xD69F03E0)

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

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (declare (type u32 w1 w2 w3))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun patch-b-eq (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-eq (ash (- target-pa branch-pa) -2))))

(defun patch-b-ne (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-ne (ash (- target-pa branch-pa) -2))))

(defun emit-fault-park (shared-va esr-insn)
  (declare (type u64 shared-va) (type u32 esr-insn))
  (emit-imm64 10 shared-va)
  (emit (a64-ldrw 11 10 +off-fault-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-fault-cnt+))
  (emit esr-insn)
  (emit (a64-strw 11 10 +off-fault-esr+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun build-page-tables ()
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt3-l1+       (* i 8)) 0)
    (w64 (+ +pt3-l2-alias+ (* i 8)) 0)
    (w64 (+ +pt3-l3-alias+ (* i 8)) 0)
    (w64 (+ +pt3-l2-id+    (* i 8)) 0)
    (w64 (+ +pt3-l3-id+    (* i 8)) 0)
    (w64 (+ +pt3-l3-gic+   (* i 8)) 0)
    (w64 (+ +pt3-l3-tmr+   (* i 8)) 0)
    (w64 (+ +pt2-l1+       (* i 8)) 0)
    (w64 (+ +pt2-l2-alias+ (* i 8)) 0)
    (w64 (+ +pt2-l3-alias+ (* i 8)) 0)
    (w64 (+ +pt2-l2-id+    (* i 8)) 0)
    (w64 (+ +pt2-l3-id+    (* i 8)) 0)
    (w64 (+ +pt2-l2-mmio+  (* i 8)) 0)
    (w64 (+ +pt2-l3-gic+   (* i 8)) 0)
    (w64 (+ +pt2-l3-tmr+   (* i 8)) 0)
    (w64 (+ +pt0-l1+       (* i 8)) 0)
    (w64 (+ +pt0-l2-lo+    (* i 8)) 0)
    (w64 (+ +pt0-l3-lo+    (* i 8)) 0)
    (w64 (+ +pt0-l2-id+    (* i 8)) 0)
    (w64 (+ +pt0-l3-id+    (* i 8)) 0)
    (w64 (+ +pt1-l1+       (* i 8)) 0)
    (w64 (+ +pt1-l2+       (* i 8)) 0)
    (w64 (+ +pt1-l3+       (* i 8)) 0))

  ;; TTBR0_EL3 (T0SZ=25): remapped mailbox #x00C06000 -> +shared-pa+ (slot #x06)
  (w64 (+ +pt3-l1+       (* 0 8))     (logior +pt3-l2-alias+ +pte-table+))
  (w64 (+ +pt3-l2-alias+ (* 6 8))     (logior +pt3-l3-alias+ +pte-table+))
  (w64 (+ +pt3-l3-alias+ (* 6 8))     (logior +shared-pa+    +pte-priv-rw+))
  ;; TTBR0_EL3 identity maps: GICD/GICC, TMR1, and TZRAM (#x7C010000..#x7C013FFF)
  (w64 (+ +pt3-l1+       (* 1 8))     (logior +pt3-l2-id+    +pte-table+))
  (w64 (+ +pt3-l2-id+    (* #x80 8))  (logior +pt3-l3-gic+   +pte-table+))
  (w64 (+ +pt3-l3-gic+   (* #x41 8))  (logior +gicd+         +pte-priv-rw+))
  (w64 (+ +pt3-l3-gic+   (* #x42 8))  (logior +gicc+         +pte-priv-rw+))
  (w64 (+ +pt3-l2-id+    (* #x100 8)) (logior +pt3-l3-tmr+   +pte-table+))
  (w64 (+ +pt3-l3-tmr+   (* #x05 8))  (logior +tmr+          +pte-priv-rw+))
  (w64 (+ +pt3-l2-id+    (* #x1E0 8)) (logior +pt3-l3-id+    +pte-table+))
  (w64 (+ +pt3-l3-id+    (* #x10 8))  (logior +tzram-c0+     +pte-priv-ro+))
  (w64 (+ +pt3-l3-id+    (* #x11 8))  (logior +vbar-el3-pa+  +pte-priv-ro+))
  (w64 (+ +pt3-l3-id+    (* #x12 8))  (logior +el3-pfiq-pa+  +pte-priv-ro+))
  (w64 (+ +pt3-l3-id+    (* #x13 8))  (logior +sp-el3-page-pa+ +pte-priv-rw+))

  ;; TTBR0_EL2 (T0SZ=25): remapped mailbox #x00807000 -> +shared-pa+ (slot #x07)
  (w64 (+ +pt2-l1+       (* 0 8))     (logior +pt2-l2-alias+ +pte-table+))
  (w64 (+ +pt2-l2-alias+ (* 4 8))     (logior +pt2-l3-alias+ +pte-table+))
  (w64 (+ +pt2-l3-alias+ (* 7 8))     (logior +shared-pa+    +pte-priv-rw+))
  ;; TTBR0_EL2 identity maps: GICD/GICC, LIC0/TMR1
  (w64 (+ +pt2-l1+       (* 1 8))     (logior +pt2-l2-mmio+  +pte-table+))
  (w64 (+ +pt2-l2-mmio+  (* #x80 8))  (logior +pt2-l3-gic+   +pte-table+))
  (w64 (+ +pt2-l3-gic+   (* #x41 8))  (logior +gicd+         +pte-priv-rw+))
  (w64 (+ +pt2-l3-gic+   (* #x42 8))  (logior +gicc+         +pte-priv-rw+))
  (w64 (+ +pt2-l2-mmio+  (* #x100 8)) (logior +pt2-l3-tmr+   +pte-table+))
  (w64 (+ +pt2-l3-tmr+   (* #x04 8))  (logior +lic+          +pte-priv-rw+))
  (w64 (+ +pt2-l3-tmr+   (* #x05 8))  (logior +tmr+          +pte-priv-rw+))
  ;; TTBR0_EL2 identity maps for EL2 code, VBAR_EL2, and SP_EL2 stack
  (w64 (+ +pt2-l1+       (* 2 8))     (logior +pt2-l2-id+    +pte-table+))
  (w64 (+ +pt2-l2-id+    (* 0 8))     (logior +pt2-l3-id+    +pte-table+))
  (w64 (+ +pt2-l3-id+    (* #x08 8))  (logior +el2-boot-pa+  +pte-priv-ro+))
  (w64 (+ +pt2-l3-id+    (* #x0A 8))  (logior +vbar-el2-pa+  +pte-priv-ro+))
  (w64 (+ +pt2-l3-id+    (* #x0B 8))  (logior +sp-el2-page-pa+ +pte-priv-rw+))

  ;; TTBR0_EL1 (ASID=1): EL0 code, stack, and shared mailbox (slots #x02, #x04, #x0F)
  (w64 (+ +pt0-l1+       (* 0 8))     (logior +pt0-l2-lo+    +pte-table+))
  (w64 (+ +pt0-l2-lo+    (* 2 8))     (logior +pt0-l3-lo+    +pte-table+))
  (w64 (+ +pt0-l3-lo+    (* 2 8))     (logior +el0-code-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+    (* 4 8))     (logior +el0-stk-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+    (* #x0F 8))  (logior +shared-pa+    +pte-el0-rw-ng+))
  ;; TTBR0_EL1 identity stub for enabling EL1 MMU before jumping to TTBR1
  (w64 (+ +pt0-l1+       (* 2 8))     (logior +pt0-l2-id+    +pte-table+))
  (w64 (+ +pt0-l2-id+    (* 0 8))     (logior +pt0-l3-id+    +pte-table+))
  (w64 (+ +pt0-l3-id+    (* #x10 8))  (logior +el1-boot-pa+  +pte-priv-ro+))

  ;; TTBR1_EL1 (T1SZ=25): kernel high VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+       (* #x1FE 8)) (logior +pt1-l2+      +pte-table+))
  (w64 (+ +pt1-l2+       (* 0 8))     (logior +pt1-l3+      +pte-table+))
  (w64 (+ +pt1-l3+       (* #x05 8))  (logior +tmr+         +pte-priv-rw+))
  (w64 (+ +pt1-l3+       (* #x10 8))  (logior +el1-boot-pa+ +pte-priv-ro+))
  (w64 (+ +pt1-l3+       (* #x11 8))  (logior +el1-virq-pa+ +pte-priv-ro+))
  (w64 (+ +pt1-l3+       (* #x12 8))  (logior +el1-vse-pa+  +pte-priv-ro+))
  (w64 (+ +pt1-l3+       (* #x14 8))  (logior +vbar-el1-pa+ +pte-priv-ro+))
  (w64 (+ +pt1-l3+       (* #x16 8))  (logior +sp-el1-page-pa+ +pte-priv-rw+))
  (w64 (+ +pt1-l3+       (* #x20 8))  (logior +shared-pa+   +pte-priv-rw+)))

(defun emit-el3 ()
  ;; Core 0 Secure EL3 entry at +tzram-c0+
  (emit-at +tzram-c0+)
  (emit-imm64 10 +sp-el3-c0+)
  (emit (a64-mov-sp 10))
  (emit-imm64 10 +shared-pa+)
  (emit (a64-mrs-currentel 11))
  (emit (a64-strw 11 10 +off-el3-cur+))

  ;; Enable Secure EL3 Stage-1 MMU (TTBR0_EL3, TCR_EL3, MAIR_EL3, TLBI ALLE3)
  (emit-imm64 0 +mair-el3-val+)
  (emit (a64-msr-mair-el3 0))
  (emit-imm64 0 +tcr-el3-val+)
  (emit (a64-msr-tcr-el3 0))
  (emit-imm64 0 +pt3-l1+)
  (emit (a64-msr-ttbr0-el3 0))
  (emit +insn-dsb-ish+)
  (emit +insn-tlbi-alle3+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)

  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el3 0))
  (emit +insn-isb+)

  ;; Configure GICv2 Group 1 (Non-Secure) initially; AckCtl=0, FIQEn=1
  (emit-imm64 10 +gicd+)
  (emit-imm32 11 +all+)
  (emit (a64-strw 11 10 #x080)) ; GICD_IGROUPR0
  (emit (a64-strw 11 10 #x084)) ; GICD_IGROUPR1
  (emit (a64-strw 11 10 #x088)) ; GICD_IGROUPR2
  (emit (a64-strw 11 10 #x08C)) ; GICD_IGROUPR3
  (emit-imm32 11 #x3)
  (emit (a64-strw 11 10 #x000)) ; GICD_CTLR = EnableGrp0 | EnableGrp1

  (emit-imm64 10 +gicc+)
  (emit-imm32 11 #xFF)
  (emit (a64-strw 11 10 #x004)) ; GICC_PMR = #xFF
  (emit-imm32 11 +gicc-ctlr-fiqen+)
  (emit (a64-strw 11 10 #x000)) ; GICC_CTLR = EnableGrp0 | EnableGrp1 | FIQEn

  ;; Install VBAR_EL3, timer frequency, SCR_EL3=#x505 (RW|HCE|FIQ|NS), ERET to EL2h
  (emit-imm64 10 +vbar-el3-pa+)
  (emit (a64-msr-vbar-el3 10))
  (emit-imm32 10 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 10))
  (emit-imm32 10 +scr-el3-fiq+)
  (emit (a64-msr-scr-el3 10))
  (emit-imm32 10 +spsr-el2h+)
  (emit (a64-msr-spsr-el3 10))
  (emit-imm64 10 +el2-boot-pa+)
  (emit (a64-msr-elr-el3 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL3: slot 8 (+0x400) -> SMC #1; slot 10 (+0x500) -> Group 0 FIQ
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el3-pa+ (* slot #x80)))
    (cond
      ((= slot 8)
       (emit-imm64 10 +el3-smc-pa+)
       (emit (a64-br 10)))
      ((= slot 10)
       (emit-imm64 10 +el3-pfiq-pa+)
       (emit (a64-br 10)))
      (t
       (emit-fault-park +va-el3-shared+ (a64-mrs-esr-el3 11)))))

  ;; Secure EL3 SMC #1 handler: switch SPI 0 (INTID=32) to Secure Group 0
  (emit-at +el3-smc-pa+)
  (let ((b-not-smc 0))
    (declare (type u64 b-not-smc))
    (emit (a64-mrs-esr-el3 10))
    (emit-imm64 12 +va-el3-shared+)
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x17))
    (setq b-not-smc *emit-pc*)
    (emit (a64-b-ne 0))

    (emit (a64-strw 10 12 +off-smc-esr+))
    (emit-imm64 13 +gicd+)
    (emit-imm32 14 +grp0-spi0+)
    (emit (a64-strw 14 13 #x084)) ; GICD_IGROUPR1: SPI 0 -> Secure Group 0
    (emit (a64-ldrw 14 12 +off-el3-smc-cnt+))
    (emit (a64-addw-imm 14 14 1))
    (emit (a64-strw 14 12 +off-el3-smc-cnt+))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    (patch-b-ne b-not-smc *emit-pc*)
    (emit-fault-park +va-el3-shared+ (a64-mrs-esr-el3 11)))

  ;; Secure EL3 Group 0 FIQ handler (FIQEn=1, SCR_EL3.FIQ=1)
  (emit-at +el3-pfiq-pa+)
  (let ((b-spurious 0))
    (declare (type u64 b-spurious))
    (emit-imm64 10 +gicc+)
    (emit (a64-ldrw 11 10 #x00C)) ; GICC_IAR
    (emit (a64-cmp-w-imm 11 1023))
    (setq b-spurious *emit-pc*)
    (emit (a64-b-eq 0))

    (emit-imm64 12 +va-el3-shared+)
    (emit (a64-strw 11 12 +off-fiq-intid+))

    ;; Ack TMR1_PCR bit 30 (W1C) and write GICC_EOIR (+0x010)
    (emit-imm64 13 +tmr+)
    (emit-imm32 14 +tmr1-w1c+)
    (emit (a64-strw 14 13 #x04))
    (emit (a64-strw 11 10 #x010)) ; GICC_EOIR

    (emit (a64-ldrw 14 12 +off-el3-fiq-cnt+))
    (emit (a64-addw-imm 14 14 1))
    (emit (a64-strw 14 12 +off-el3-fiq-cnt+))
    (emit +insn-dsb-ish+)

    (patch-b-eq b-spurious *emit-pc*)
    (emit +insn-eret+)))

(defun emit-el2 ()
  ;; NS EL2h entry at +el2-boot-pa+
  (emit-at +el2-boot-pa+)
  (emit-imm64 10 +sp-el2-pa+)
  (emit (a64-mov-sp 10))
  (emit-imm64 10 +shared-pa+)
  (emit (a64-mrs-currentel 11))
  (emit (a64-strw 11 10 +off-el2-cur+))

  ;; Enable EL2 Stage-1 MMU (TTBR0_EL2, TCR_EL2, MAIR_EL2, TLBI ALLE2)
  (emit-imm64 0 +mair-el2-val+)
  (emit (a64-msr-mair-el2 0))
  (emit-imm64 0 +tcr-el2-val+)
  (emit (a64-msr-tcr-el2 0))
  (emit-imm64 0 +pt2-l1+)
  (emit (a64-msr-ttbr0-el2 0))
  (emit +insn-dsb-ish+)
  (emit +insn-tlbi-alle2+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)

  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el2 0))
  (emit +insn-isb+)

  ;; Install VBAR_EL2
  (emit-imm64 10 +vbar-el2-pa+)
  (emit (a64-msr-vbar-el2 10))

  ;; Enable LIC0 + GICv2 SPI 0 (INTID=32, TMR1)
  (emit-imm64 10 +lic+)
  (emit-imm32 11 1)
  (emit (a64-strw 11 10 #x024)) ; ICTLR0 IER_SET bit 0 (TMR1)
  (emit-imm64 10 +gicd+)
  (emit-imm32 11 1)
  (emit (a64-strw 11 10 #x104)) ; GICD_ISENABLER1 bit 0 (SPI 32)
  (emit (a64-strw 11 10 #x820)) ; GICD_ITARGETSR[32] -> core 0
  (emit-imm32 11 #x40)
  (emit (a64-strw 11 10 #x420)) ; GICD_IPRIORITYR[32] = #x40

  ;; Set HCR_EL2 = RW | AMO | IMO (#x80000030) and ERET to NS EL1h (I=0, F=0, A=0)
  (emit-imm32 10 +hcr-el2-base+)
  (emit (a64-msr-hcr-el2 10))
  (emit-imm32 10 +spsr-el1h-unmk+)
  (emit (a64-msr-spsr-el2 10))
  (emit-imm64 10 +el1-boot-pa+)
  (emit (a64-msr-elr-el2 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL2: slot 8 (+0x400) -> HVC; slot 9 (+0x480) -> physical Group 1 IRQ
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el2-pa+ (* slot #x80)))
    (cond
      ((= slot 8)
       (emit-imm64 10 +el2-sync-pa+)
       (emit (a64-br 10)))
      ((= slot 9)
       (emit-imm64 10 +el2-pirq-pa+)
       (emit (a64-br 10)))
      (t
       (emit-fault-park +va-el2-shared+ (a64-mrs-esr-el2 11)))))

  ;; EL2 physical Group 1 IRQ handler (HCR_EL2.IMO=1): inject Virtual IRQ (VI=1)
  (emit-at +el2-pirq-pa+)
  (let ((b-spurious 0))
    (declare (type u64 b-spurious))
    (emit-imm64 10 +gicc+)
    (emit (a64-ldrw 11 10 #x00C)) ; GICC_IAR
    (emit (a64-cmp-w-imm 11 1023))
    (setq b-spurious *emit-pc*)
    (emit (a64-b-eq 0))

    (emit-imm64 12 +va-el2-shared+)
    (emit (a64-strw 11 12 +off-pirq-intid+))

    ;; Ack TMR1_PCR bit 30 (W1C) and write GICC_EOIR
    (emit-imm64 13 +tmr+)
    (emit-imm32 14 +tmr1-w1c+)
    (emit (a64-strw 14 13 #x04))
    (emit (a64-strw 11 10 #x010)) ; GICC_EOIR

    (emit (a64-ldrw 14 12 +off-el2-pirq-cnt+))
    (emit (a64-addw-imm 14 14 1))
    (emit (a64-strw 14 12 +off-el2-pirq-cnt+))

    ;; Inject Virtual IRQ (HCR_EL2 = RW | AMO | IMO | VI = #x800000B0)
    (emit-imm32 14 +hcr-el2-vi+)
    (emit (a64-msr-hcr-el2 14))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)

    (patch-b-eq b-spurious *emit-pc*)
    (emit +insn-eret+))

  ;; EL2 sync handler: HVC #1 clears VI, HVC #2 sets VSE, HVC #3 clears VSE
  (emit-at +el2-sync-pa+)
  (let ((b-not-hvc 0) (b-not-1 0) (b-not-2 0) (b-not-3 0))
    (declare (type u64 b-not-hvc b-not-1 b-not-2 b-not-3))
    (emit (a64-mrs-esr-el2 11))
    (emit (a64-lsr-w-26 12 11))
    (emit (a64-cmp-w-imm 12 #x16))
    (setq b-not-hvc *emit-pc*)
    (emit (a64-b-ne 0))

    (emit-imm64 10 +va-el2-shared+)
    (emit (a64-strw 11 10 +off-hvc-esr+))
    (emit (a64-ldrw 13 10 +off-el2-hvc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 10 +off-el2-hvc-cnt+))

    (emit (a64-uxth-w 14 11))
    (emit (a64-cmp-w-imm 14 1))
    (setq b-not-1 *emit-pc*)
    (emit (a64-b-ne 0))
    ;; HVC #1: clear HCR_EL2.VI=0 -> #x80000030
    (emit-imm32 15 +hcr-el2-base+)
    (emit (a64-msr-hcr-el2 15))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    (patch-b-ne b-not-1 *emit-pc*)
    (emit (a64-cmp-w-imm 14 2))
    (setq b-not-2 *emit-pc*)
    (emit (a64-b-ne 0))
    ;; HVC #2: set HCR_EL2.VSE=1 -> #x80000130
    (emit-imm32 15 +hcr-el2-vse+)
    (emit (a64-msr-hcr-el2 15))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    (patch-b-ne b-not-2 *emit-pc*)
    (emit (a64-cmp-w-imm 14 3))
    (setq b-not-3 *emit-pc*)
    (emit (a64-b-ne 0))
    ;; HVC #3: clear HCR_EL2.VSE=0 -> #x80000030
    (emit-imm32 15 +hcr-el2-base+)
    (emit (a64-msr-hcr-el2 15))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    (patch-b-ne b-not-hvc *emit-pc*)
    (patch-b-ne b-not-3 *emit-pc*)
    (emit-fault-park +va-el2-shared+ (a64-mrs-esr-el2 11))))

(defun emit-el1 ()
  ;; Identity boot stub: record CurrentEL, enable split MMU, jump to TTBR1 high VA
  (emit-at +el1-boot-pa+)
  (emit (a64-mrs-currentel 10))
  (emit-imm32 11 +shared-pa+)
  (emit (a64-strw 10 11 +off-el1-cur+))
  (emit-imm64 0 +mair-el1-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-el1-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm64 0 +ttbr0-asid1+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 5 +va-el1-high+)
  (emit (a64-br 5))

  ;; High-VA EL1h setup: install VBAR_EL1/SP_EL1, drop to NS EL0t (I=0, F=0, A=0)
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit-imm64 10 +va-el0-sp+)
  (emit (a64-msr-sp-el0 10))
  (emit-imm32 10 +tpidrro-tag+)
  (emit (a64-msr-tpidrro-el0 10))
  (emit-imm32 10 +spsr-el0t-unmk+)
  (emit (a64-msr-spsr-el1 10))
  (emit-imm64 10 +va-el0-code+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL1:
  ;;   slot 5 (+0x280) & slot 9  (+0x480) -> Virtual IRQ (+va-el1-virq+)
  ;;   slot 7 (+0x380) & slot 11 (+0x580) -> Virtual SError (+va-el1-vse+)
  ;;   slot 8 (+0x400)                    -> Sync SVC (+va-el1-sync+)
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (cond
      ((or (= slot 5) (= slot 9))
       (emit-imm64 10 +va-el1-virq+)
       (emit (a64-br 10)))
      ((or (= slot 7) (= slot 11))
       (emit-imm64 10 +va-el1-vse+)
       (emit (a64-br 10)))
      ((= slot 8)
       (emit-imm64 10 +va-el1-sync+)
       (emit (a64-br 10)))
      (t
       (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11)))))

  ;; EL1 Virtual IRQ handler: increment el1-virq-cnt, call HVC #1 to clear VI
  (emit-at +el1-virq-pa+)
  (emit-imm64 10 +va-shared+)
  (emit (a64-ldrw 11 10 +off-el1-virq-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-el1-virq-cnt+))
  (emit +insn-dsb-ish+)
  (emit (a64-hvc 1))
  (emit +insn-eret+)

  ;; EL1 Virtual SError handler: increment el1-vse-cnt, call HVC #3 to clear VSE
  (emit-at +el1-vse-pa+)
  (emit-imm64 10 +va-shared+)
  (emit (a64-ldrw 11 10 +off-el1-vse-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-el1-vse-cnt+))
  (emit +insn-dsb-ish+)
  (emit (a64-hvc 3))
  (emit +insn-eret+)

  ;; High-VA EL1 synchronous SVC handler (x10..x15 only)
  (emit-at +el1-sync-pa+)
  (let ((b-not-svc 0) (b-not-1 0) (b-not-2 0) (b-not-3 0))
    (declare (type u64 b-not-svc b-not-1 b-not-2 b-not-3))
    (emit (a64-mrs-esr-el1 10))
    (emit-imm64 12 +va-shared+)
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x15))
    (setq b-not-svc *emit-pc*)
    (emit (a64-b-ne 0))

    (emit (a64-strw 10 12 +off-svc-esr+))
    (emit (a64-ldrw 13 12 +off-svc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-cnt+))

    (emit (a64-uxth-w 14 10))
    (emit (a64-cmp-w-imm 14 1))
    (setq b-not-1 *emit-pc*)
    (emit (a64-b-ne 0))
    ;; SVC #1: arm TMR1 one-shot (Group 1 -> EL2 IMO -> EL1 VI)
    (emit-imm64 13 +va-el1-tmr+)
    (emit-imm32 15 +tmr1-oneshot-50+)
    (emit (a64-strw 15 13 #x00))
    (emit-imm32 15 1)
    (emit (a64-strw 15 12 +off-tmr-req+))
    (emit +insn-dsb-ish+)
    (emit +insn-eret+)

    (patch-b-ne b-not-1 *emit-pc*)
    (emit (a64-cmp-w-imm 14 2))
    (setq b-not-2 *emit-pc*)
    (emit (a64-b-ne 0))
    ;; SVC #2: call HVC #2 to inject Virtual SError (HCR_EL2.VSE=1)
    (emit (a64-hvc 2))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    (patch-b-ne b-not-2 *emit-pc*)
    (emit (a64-cmp-w-imm 14 3))
    (setq b-not-3 *emit-pc*)
    (emit (a64-b-ne 0))
    ;; SVC #3: call SMC #1 (SPI 0 -> Secure Group 0) + re-arm TMR1 (-> EL3 FIQ)
    (emit (a64-smc 1))
    (emit-imm64 12 +va-shared+)
    (emit-imm64 13 +va-el1-tmr+)
    (emit-imm32 15 +tmr1-oneshot-50+)
    (emit (a64-strw 15 13 #x00))
    (emit-imm32 15 2)
    (emit (a64-strw 15 12 +off-tmr-req+))
    (emit +insn-dsb-ish+)
    (emit +insn-eret+)

    (patch-b-ne b-not-svc *emit-pc*)
    (patch-b-ne b-not-3 *emit-pc*)
    (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

(defun emit-el0 ()
  ;; EL0 uses x19..x21; EL1/EL2/EL3 handlers use x10..x15
  (emit-at +el0-code-pa+)
  (let ((spin-virq 0) (spin-vse 0) (spin-fiq 0))
    (declare (type u64 spin-virq spin-vse spin-fiq))
    (emit-imm64 19 +va-el0-shared+)
    (emit-imm32 20 0)
    (emit (a64-strw 20 19 +off-el0-cur+))
    (emit (a64-mrs-tpidrro-el0 20))
    (emit (a64-strw 20 19 +off-el0-tpidrro+))

    ;; Phase 1: SVC #1 -> TMR1 Group 1 -> EL2 IMO -> EL1 VI -> EL0
    (emit (a64-svc 1))
    (setq spin-virq *emit-pc*)
    (emit (a64-ldrw 21 19 +off-el1-virq-cnt+))
    (emit (a64-cmp-w-imm 21 1))
    (emit (a64-b-ne (ash (- spin-virq *emit-pc*) -2)))

    ;; Phase 2: SVC #2 -> HVC #2 -> HCR_EL2.AMO/VSE Virtual SError -> EL1 -> EL0
    (emit (a64-svc 2))
    (setq spin-vse *emit-pc*)
    (emit (a64-ldrw 21 19 +off-el1-vse-cnt+))
    (emit (a64-cmp-w-imm 21 1))
    (emit (a64-b-ne (ash (- spin-vse *emit-pc*) -2)))

    ;; Phase 3: SVC #3 -> SMC #1 (Group 0) + TMR1 -> SCR_EL3.FIQ Secure EL3 FIQ
    (emit (a64-svc 3))
    (setq spin-fiq *emit-pc*)
    (emit (a64-ldrw 21 19 +off-el3-fiq-cnt+))
    (emit (a64-cmp-w-imm 21 1))
    (emit (a64-b-ne (ash (- spin-fiq *emit-pc*) -2)))

    ;; Success marker and park
    (emit-imm32 20 +done-mark+)
    (emit (a64-strw 20 19 +off-done+))
    (emit +insn-dsb-ish+)
    (emit (a64-b 0))))

(defun test-horizon-full-virt-milestone160 ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (build-page-tables)
  (emit-el3)
  (emit-el2)
  (emit-el1)
  (emit-el0)

  ;; Power on Core 0 at +tzram-c0+ (Secure EL3: CRAIL=0, C0NC=15, CE0=14)
  (w32 (+ +pmc-base+ #x30) (logior #x100 0))
  (w32 (+ +pmc-base+ #x30) (logior #x100 15))
  (w32 (+ +pmc-base+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0)
        (tmr-fired 0))
    (declare (type u32 steps tmr-fired))
    (loop while (and (< steps 20000)
                     (= (r32 (+ +shared-pa+ +off-done+)) 0))
          do (ccplex-step)
             (let ((req (r32 (+ +shared-pa+ +off-tmr-req+))))
               (declare (type u32 req))
               (when (and (= tmr-fired 0) (= req 1))
                 (soc-advance 100)
                 (sys.nx.soc::soc-irqs)
                 (setq tmr-fired 1))
               (when (and (= tmr-fired 1) (= req 2))
                 (soc-advance 100)
                 (sys.nx.soc::soc-irqs)
                 (setq tmr-fired 2)))
             (setq steps (+ steps 1))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL2=8, EL1=4, EL0=0)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el2-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+))
               (r32 (+ +shared-pa+ +off-el0-cur+)))
         '(12 8 4 0))
  (check "EL0 TPIDRRO_EL0 (#xC0001600)"
         (r32 (+ +shared-pa+ +off-el0-tpidrro+)) +tpidrro-tag+)
  (check "HCR_EL2.IMO routed TMR1 physical IRQ to EL2 (cnt=1, INTID=32)"
         (list (r32 (+ +shared-pa+ +off-el2-pirq-cnt+))
               (r32 (+ +shared-pa+ +off-pirq-intid+)))
         (list 1 +tmr1-intid+))
  (check "HCR_EL2.VI injected Virtual IRQ into EL1 (cnt=1)"
         (r32 (+ +shared-pa+ +off-el1-virq-cnt+)) 1)
  (check "HCR_EL2.AMO/VSE injected Virtual SError into EL1 (cnt=1)"
         (r32 (+ +shared-pa+ +off-el1-vse-cnt+)) 1)
  (check "EL3 SMC #1 switched SPI 0 to Secure Group 0 (cnt=1, EC=#x17)"
         (list (r32 (+ +shared-pa+ +off-el3-smc-cnt+))
               (ash (r32 (+ +shared-pa+ +off-smc-esr+)) -26))
         '(1 #x17))
  (check "SCR_EL3.FIQ routed Group 0 TMR1 FIQ to EL3 (cnt=1, INTID=32)"
         (list (r32 (+ +shared-pa+ +off-el3-fiq-cnt+))
               (r32 (+ +shared-pa+ +off-fiq-intid+)))
         (list 1 +tmr1-intid+))
  (check "SVC and HVC counts (svc=3, hvc=3)"
         (list (r32 (+ +shared-pa+ +off-svc-cnt+))
               (r32 (+ +shared-pa+ +off-el2-hvc-cnt+)))
         '(3 3))
  (check "GIC IRQ and FIQ lines deasserted on core 0"
         (list (gic-irq *gic* 0) (gic-fiq *gic* 0))
         '(0 0))
  (check "zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-full-virt-milestone160)
(format t "nx_ccplex_horizon_full_virt_milestone160: all passed~%")
