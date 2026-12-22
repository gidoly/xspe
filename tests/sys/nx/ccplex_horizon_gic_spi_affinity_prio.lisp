;;;; ccplex_horizon_gic_spi_affinity_prio.lisp - Slice 207: Tegra X1 Dual-Core
;;;;   GICv2 SPI Affinity Routing (GICD_ITARGETSR Core 0 vs Core 1),
;;;;   Software-Pending SPIs (GICD_ISPENDR/ICPENDR), and Priority Masking
;;;;   (GICD_IPRIORITYR vs GICC_PMR).
;;;;   - Core 0 & Core 1 boot in Secure EL3 (SecMon) at TZRAM:
;;;;     - Core 0 at +tzram-c0+ (#x7C010000), Core 1 at +tzram-c1+ (#x7C010400)
;;;;     - Core 0 configures GICD_IGROUPR0/1 = #xFFFFFFFF (Group 1 NS),
;;;;       GICD_CTLR = 3, GICC_PMR = #xFF, GICC_CTLR = 3; Core 1 configures
;;;;       banked GICD_IGROUPR0, GICC_PMR, GICC_CTLR; both ERET to NS EL1h.
;;;;   - NS EL1h:
;;;;     - 4 KiB split MMU (T0SZ=25, T1SZ=25, AS=0, ASID=1) with unique
;;;;       collision-free 64-entry TLB slots:
;;;;       #x10 (boot/high code), #x14 (VBAR_EL1 + handler at +0x800),
;;;;       #x17 (C0 SP_EL1), #x18 (C1 SP_EL1), #x20 (shared RAM),
;;;;       #x21 (GICD #x50041000), #x22 (GICC #x50042000).
;;;;     - VBAR_EL1 +0x280 is a 1-instruction relative branch stub to +0x800.
;;;;   - Part 1 (SPI 40 -> Core 1 only): GICD_ITARGETSR byte 40 = #x02. Core 0
;;;;     pends SPI 40 via GICD_ISPENDR1; verify Core 1 takes IAR 40, Core 0
;;;;     takes 0.
;;;;   - Part 2 (SPI 41 -> Core 0 only): GICD_ITARGETSR byte 41 = #x01. Core 1
;;;;     pends SPI 41 via GICD_ISPENDR1; verify Core 0 takes IAR 41, Core 1
;;;;     does not take 41.
;;;;   - Part 3 (GICC_PMR priority masking): SPI 42 priority #x80, target Core 0.
;;;;     Core 0 sets GICC_PMR = #x40, pends SPI 42 via GICD_ISPENDR1, verifies
;;;;     SPI 42 stays masked and pending, then lowers GICC_PMR = #xF0 and
;;;;     verifies SPI 42 immediately fires on Core 0 (IAR 42).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+            #xFFFFFFFF)
(defconstant +car+            #x60006000)
(defconstant +flow+           #x60007000)
(defconstant +sb+             #x6000C000)
(defconstant +pmc+            #x7000E400)
(defconstant +gicd+           #x50041000)
(defconstant +gicc+           #x50042000)

;; TZRAM layout
(defconstant +tzram-c0+       #x7C010000)
(defconstant +tzram-c1+       #x7C010400)
(defconstant +vbar-el3+       #x7C011000)
(defconstant +sp-el3-c0+      #x7C013000)
(defconstant +sp-el3-c1+      #x7C014000)

;; Physical DRAM layout
(defconstant +el1-c0-boot+    #x80010000)
(defconstant +el1-c1-boot+    #x80010400)
(defconstant +el1-c0-high+    #x80010800)
(defconstant +el1-c1-high+    #x80010A00)
(defconstant +vbar-el1-pa+    #x80014000)
(defconstant +el1-irq-pa+     (+ +vbar-el1-pa+ #x800))
(defconstant +sp-el1-c0-pa+   #x80017800)
(defconstant +sp-el1-c1-pa+   #x80018800)
(defconstant +shared-pa+      #x80020000)

;; 4 KiB-granule Stage-1 page tables
(defconstant +pt0-l1+         #x80040000)
(defconstant +pt0-l2-id+      #x80043000)
(defconstant +pt0-l3-id+      #x80044000)
(defconstant +pt1-l1+         #x80048000)
(defconstant +pt1-l2+         #x80049000)
(defconstant +pt1-l3+         #x8004A000)

;; Virtual addresses (unique (va >> 12) & #x3F slots: #x10, #x14, #x17, #x18, #x20, #x21, #x22)
(defconstant +va-el1-c0-high+ #xFFFFFFFF80010800)
(defconstant +va-el1-c1-high+ #xFFFFFFFF80010A00)
(defconstant +va-vbar-el1+    #xFFFFFFFF80014000)
(defconstant +va-sp-el1-c0+   #xFFFFFFFF80017800)
(defconstant +va-sp-el1-c1+   #xFFFFFFFF80018800)
(defconstant +va-shared+      #xFFFFFFFF80020000)
(defconstant +va-gicd+        #xFFFFFFFF80021000)
(defconstant +va-gicc+        #xFFFFFFFF80022000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+      #x003)
(defconstant +pte-el1-rw+     #x703) ; AttrIndx=0 Normal WB, AP=00, nG=0
(defconstant +pte-el1-ro+     #x783) ; AttrIndx=0 Normal WB, AP=10, nG=0
(defconstant +pte-el1-dev+    #x707) ; AttrIndx=1 Device-nGnRnE, AP=00, nG=0

;; Shared ASID-tagged TTBR0_EL1 (8-bit ASID=1 in [55:48] with TCR_EL1.AS=0)
(defconstant +ttbr0-a+        #x0001000080040000)

;; System register constants
(defconstant +cntfrq-19m2+    19200000)
(defconstant +tcr-val+        #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=0
(defconstant +mair-val+       #x00000000000000FF) ; AttrIndx0 = Normal WB, AttrIndx1 = Device-nGnRnE
(defconstant +sctlr-on+       #x00001005)         ; M=1, C=1, I=1
(defconstant +scr-el3-ns+     #x00000501)         ; NS=1, HCE=1, RW=1
(defconstant +hcr-el2-rw+     #x80000000)         ; RW=1

;; SPI IDs and completion markers
(defconstant +spi-40+         40)
(defconstant +spi-41+         41)
(defconstant +spi-42+         42)
(defconstant +spi-en-mask+    #x00000700)         ; bits 8, 9, 10 in GICD_ISENABLER1
(defconstant +spi-40-bit+     #x00000100)
(defconstant +spi-41-bit+     #x00000200)
(defconstant +spi-42-bit+     #x00000400)
(defconstant +done-c0+        #xCAFE2070)
(defconstant +done-c1+        #xCAFE2071)

;; Shared RAM offsets at +shared-pa+ / +va-shared+
(defconstant +off-c0-done+           #x00)
(defconstant +off-c1-done+           #x04)
(defconstant +off-fault-cnt+         #x08)
(defconstant +off-fault-esr+         #x0C)
(defconstant +off-gic-ready+         #x10)
(defconstant +off-c1-ready+          #x14)
(defconstant +off-p2-go+             #x18)
(defconstant +off-c0-irq-cnt+        #x1C)
(defconstant +off-c1-irq-cnt+        #x20)
(defconstant +off-c1-spi40-cnt+      #x24)
(defconstant +off-c1-spi40-iar+      #x28)
(defconstant +off-c0-spi41-cnt+      #x2C)
(defconstant +off-c0-spi41-iar+      #x30)
(defconstant +off-c0-spi42-cnt+      #x34)
(defconstant +off-c0-spi42-iar+      #x38)
(defconstant +off-p1-c0-cnt+         #x3C)
(defconstant +off-p2-c1-cnt+         #x40)
(defconstant +off-p3-masked-cnt+     #x44)
(defconstant +off-p3-pend-masked+    #x48)
(defconstant +off-p3-unmasked-cnt+   #x4C)
(defconstant +off-c0-unexp-iar+      #x50)
(defconstant +off-c1-unexp-iar+      #x54)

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
(defun a64-subw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x51000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-ff (rd rn)
  (declare (type u32 rd rn))
  (logior #x12001C00 (ash rn 5) rd))
(defun a64-and-w-3ff (rd rn)
  (declare (type u32 rd rn))
  (logior #x12002400 (ash rn 5) rd))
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
(defun a64-cbnz-w (rt off-words)
  (declare (type u32 rt) (type integer off-words))
  (logior #x35000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-stlr-w (rt rn)
  (declare (type u32 rt rn))
  (logior #x889FFC00 (ash rn 5) rt))
(defun a64-msr-cntfrq-el0 (rt) (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-vbar-el3 (rt)   (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-vbar-el1 (rt)   (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-scr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-hcr-el2 (rt)    (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-spsr-el3 (rt)   (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-mrs-esr-el1 (rt)    (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-mrs-mpidr-el1 (rt)  (declare (type u32 rt)) (logior #xD53800A0 rt))
(defun a64-msr-mair-el1 (rt)   (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)  (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)  (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)    (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)  (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-dsb-ish+      #xD5033B9F)
(defconstant +insn-isb+          #xD5033FDF)
(defconstant +insn-eret+         #xD69F03E0)
(defconstant +insn-wfi+          #xD503207F)
(defconstant +insn-daifclr-irq+  #xD50342FF)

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
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun emit-wait-eq (base-reg off val)
  (declare (type u32 base-reg off val))
  (let ((lbl *emit-pc*))
    (emit (a64-ldrw 9 base-reg off))
    (emit (a64-cmp-w-imm 9 val))
    (emit (a64-b-ne (ash (- lbl *emit-pc*) -2)))))

(defun patch-b (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b (ash (- target-pa branch-pa) -2))))

(defun patch-b-eq (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-eq (ash (- target-pa branch-pa) -2))))

(defun patch-cbnz-w (branch-pa rt target-pa)
  (declare (type u64 branch-pa target-pa) (type u32 rt))
  (w32 branch-pa (a64-cbnz-w rt (ash (- target-pa branch-pa) -2))))

;; Build shared 4 KiB-granule Stage-1 translation tables (ASID=1 + kernel TTBR1)
(defun build-page-tables ()
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt0-l1+    (* i 8)) 0)
    (w64 (+ +pt0-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0-l3-id+ (* i 8)) 0)
    (w64 (+ +pt1-l1+    (* i 8)) 0)
    (w64 (+ +pt1-l2+    (* i 8)) 0)
    (w64 (+ +pt1-l3+    (* i 8)) 0))
  ;; Temporary boot identity page at #x80010000 (EL1 RO, global, slot #x10)
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+   +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+   +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-c0-boot+ +pte-el1-ro+))
  ;; Kernel TTBR1_EL1 (T1SZ=25): VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+ +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+ +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-c0-boot+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x17 8))  (logior #x80017000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x18 8))  (logior #x80018000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x21 8))  (logior +gicd+        +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x22 8))  (logior +gicc+        +pte-el1-dev+)))

;; Secure EL3 (SecMon) entry: set timers, HCR_EL2.RW=1, SCR_EL3, GICv2 Group 1 NS
(defun emit-el3-secmon (entry-pa sp3-pa el1-pa is-core0)
  (declare (type u64 entry-pa sp3-pa el1-pa) (type boolean is-core0))
  (emit-at entry-pa)
  (emit-imm32 0 sp3-pa)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 0))
  (emit-imm32 0 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))           ; GICD_IGROUPR0 = #xFFFFFFFF (banked)
  (when is-core0
    (emit (a64-strw 9 8 #x084))         ; GICD_IGROUPR1 = #xFFFFFFFF (SPIs 32..63 Group 1 NS)
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000)))        ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))           ; GICC_PMR = #xFF (>= #x80 so NS can program PMR)
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))           ; GICC_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 0 +vbar-el3+)
  (emit (a64-msr-vbar-el3 0))
  (emit-imm32 0 #x3C5)                  ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 el1-pa)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

;; NS EL1h boot stub (identity PA/VA): enable split MMU with ASID=1, jump high
(defun emit-el1-boot (boot-pa high-va)
  (declare (type u64 boot-pa high-va))
  (emit-at boot-pa)
  (emit-imm64 0 +mair-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm64 0 +ttbr0-a+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 5 high-va)
  (emit (a64-br 5)))

;; NS EL1h vector table: 1-insn relative branch stub at +0x280 -> +0x800
(defun emit-el1-vectors ()
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (cond ((= slot 5)                   ; +0x280: Current EL with SPx IRQ
           (emit (a64-b (ash #x580 -2)))) ; 1-insn branch to +0x800
          (t
           (emit-imm64 10 +va-shared+)
           (emit (a64-ldrw 11 10 +off-fault-cnt+))
           (emit (a64-addw-imm 11 11 1))
           (emit (a64-strw 11 10 +off-fault-cnt+))
           (emit (a64-mrs-esr-el1 11))
           (emit (a64-strw 11 10 +off-fault-esr+))
           (emit +insn-dsb-ish+)
           (emit +insn-wfi+)))))

;; Shared EL1h IRQ handler at +vbar-el1-pa+ + #x800 (clobbers only x10..x15)
(defun emit-el1-irq-handler ()
  (let (br-c1 br-c0-41 br-c0-42 br-c0-done br-c1-40 lbl-c0-41 lbl-c0-42 lbl-c1
        lbl-c1-40 lbl-eoir)
    (emit-at +el1-irq-pa+)
    (emit-imm64 14 +va-shared+)
    (emit-imm64 15 +va-gicc+)
    (emit (a64-ldrw 11 15 #x00C))       ; w11 = GICC_IAR
    (emit (a64-and-w-3ff 12 11))        ; w12 = INTID
    (emit (a64-mrs-mpidr-el1 13))
    (emit (a64-and-w-ff 13 13))         ; w13 = Aff0 (0 or 1)
    (setq br-c1 *emit-pc*) (emit 0)     ; cbnz w13, lbl-c1

    ;; Core 0 IRQ path
    (emit (a64-ldrw 10 14 +off-c0-irq-cnt+))
    (emit (a64-addw-imm 10 10 1))
    (emit (a64-strw 10 14 +off-c0-irq-cnt+))
    (emit (a64-cmp-w-imm 12 +spi-41+))
    (setq br-c0-41 *emit-pc*) (emit 0)  ; b.eq lbl-c0-41
    (emit (a64-cmp-w-imm 12 +spi-42+))
    (setq br-c0-42 *emit-pc*) (emit 0)  ; b.eq lbl-c0-42
    (emit (a64-strw 12 14 +off-c0-unexp-iar+))
    (setq br-c0-done *emit-pc*) (emit 0) ; b lbl-eoir

    (setq lbl-c0-41 *emit-pc*)
    (emit (a64-strw 12 14 +off-c0-spi41-iar+))
    (emit (a64-ldrw 10 14 +off-c0-spi41-cnt+))
    (emit (a64-addw-imm 10 10 1))
    (emit (a64-strw 10 14 +off-c0-spi41-cnt+))
    (emit (a64-b 0))                    ; patched below
    (let ((br-41-eoir (- *emit-pc* 4)))

      (setq lbl-c0-42 *emit-pc*)
      (emit (a64-strw 12 14 +off-c0-spi42-iar+))
      (emit (a64-ldrw 10 14 +off-c0-spi42-cnt+))
      (emit (a64-addw-imm 10 10 1))
      (emit (a64-strw 10 14 +off-c0-spi42-cnt+))
      (let ((br-42-eoir *emit-pc*))
        (emit 0)

        ;; Core 1 IRQ path
        (setq lbl-c1 *emit-pc*)
        (emit (a64-ldrw 10 14 +off-c1-irq-cnt+))
        (emit (a64-addw-imm 10 10 1))
        (emit (a64-strw 10 14 +off-c1-irq-cnt+))
        (emit (a64-cmp-w-imm 12 +spi-40+))
        (setq br-c1-40 *emit-pc*) (emit 0) ; b.eq lbl-c1-40
        (emit (a64-strw 12 14 +off-c1-unexp-iar+))
        (let ((br-c1-unexp-eoir *emit-pc*))
          (emit 0)

          (setq lbl-c1-40 *emit-pc*)
          (emit (a64-strw 12 14 +off-c1-spi40-iar+))
          (emit (a64-ldrw 10 14 +off-c1-spi40-cnt+))
          (emit (a64-addw-imm 10 10 1))
          (emit (a64-strw 10 14 +off-c1-spi40-cnt+))

          (setq lbl-eoir *emit-pc*)
          (emit (a64-strw 11 15 #x010)) ; GICC_EOIR
          (emit +insn-dsb-ish+)
          (emit +insn-eret+)

          (patch-cbnz-w br-c1 13 lbl-c1)
          (patch-b-eq br-c0-41 lbl-c0-41)
          (patch-b-eq br-c0-42 lbl-c0-42)
          (patch-b br-c0-done lbl-eoir)
          (patch-b br-41-eoir lbl-eoir)
          (patch-b br-42-eoir lbl-eoir)
          (patch-b-eq br-c1-40 lbl-c1-40)
          (patch-b br-c1-unexp-eoir lbl-eoir))))))

;; Core 0 NS EL1h: configure SPIs 40/41/42, run Parts 1 & 3, verify Part 2
(defun emit-el1-core0 ()
  (let (lbl-delay)
    (emit-at +el1-c0-high+)
    (emit-imm64 0 +va-vbar-el1+)
    (emit (a64-msr-vbar-el1 0))
    (emit-imm64 0 +va-sp-el1-c0+)
    (emit (a64-mov-sp 0))
    (emit-imm64 20 +va-shared+)
    (emit-imm64 21 +va-gicd+)
    (emit-imm64 22 +va-gicc+)

    ;; Configure SPIs 40, 41, 42 (NS view: #x20 -> #x90, #x80 -> #xC0)
    (emit-imm32 9 #x00802020)
    (emit (a64-strw 9 21 #x428))        ; GICD_IPRIORITYR[40..43]
    (emit-imm32 9 #x00010102)
    (emit (a64-strw 9 21 #x828))        ; GICD_ITARGETSR[40..43]: 40->C1, 41->C0, 42->C0
    (emit-imm32 9 +spi-en-mask+)
    (emit (a64-strw 9 21 #x104))        ; GICD_ISENABLER1
    (emit-imm32 9 1)
    (emit (a64-strw 9 21 #x000))        ; GICD_CTLR NS EnableGrp1
    (emit-imm32 9 #xF0)
    (emit (a64-strw 9 22 #x004))        ; GICC_PMR = #xF0 (NS stored #xF8)
    (emit-imm32 9 1)
    (emit (a64-strw 9 22 #x000))        ; GICC_CTLR NS EnableGrp1
    (emit +insn-dsb-ish+)

    ;; Signal GIC ready to Core 1 and unmask IRQ
    (emit-imm64 8 (+ +va-shared+ +off-gic-ready+))
    (emit-imm32 9 1)
    (emit (a64-stlr-w 9 8))
    (emit +insn-daifclr-irq+)
    (emit +insn-isb+)

    ;; Part 1: wait for Core 1 ready, pend SPI 40 (targeted at Core 1 ONLY)
    (emit-wait-eq 20 +off-c1-ready+ 1)
    (emit-imm32 9 +spi-40-bit+)
    (emit (a64-strw 9 21 #x204))        ; GICD_ISPENDR1 = bit 8 (SPI 40)
    (emit-wait-eq 20 +off-c1-spi40-cnt+ 1)
    (emit (a64-ldrw 9 20 +off-c0-irq-cnt+))
    (emit (a64-strw 9 20 +off-p1-c0-cnt+))

    ;; Part 2: tell Core 1 to pend SPI 41 (targeted at Core 0 ONLY)
    (emit-imm64 8 (+ +va-shared+ +off-p2-go+))
    (emit-imm32 9 1)
    (emit (a64-stlr-w 9 8))
    (emit-wait-eq 20 +off-c0-spi41-cnt+ 1)
    (let ((wait-c1 *emit-pc*))
      (emit (a64-ldrw 9 20 +off-c1-done+))
      (emit (logior #x34000000 (ash (logand (ash (- wait-c1 *emit-pc*) -2) #x7FFFF) 5) 9))) ; CBZ W9, wait-c1

    ;; Part 3: set GICC_PMR = #x40 (NS stored #xA0), pend SPI 42 (prio #x80 -> #xC0)
    (emit-imm32 9 #x40)
    (emit (a64-strw 9 22 #x004))        ; GICC_PMR = #x40
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit-imm32 9 +spi-42-bit+)
    (emit (a64-strw 9 21 #x204))        ; GICD_ISPENDR1 = bit 10 (SPI 42)
    (emit-imm32 9 64)
    (setq lbl-delay *emit-pc*)
    (emit (a64-subw-imm 9 9 1))
    (emit (a64-cbnz-w 9 (ash (- lbl-delay *emit-pc*) -2)))
    ;; Confirm SPI 42 was masked and still pending
    (emit (a64-ldrw 9 20 +off-c0-spi42-cnt+))
    (emit (a64-strw 9 20 +off-p3-masked-cnt+))
    (emit (a64-ldrw 9 21 #x204))        ; read GICD_ISPENDR1
    (emit (a64-strw 9 20 +off-p3-pend-masked+))
    ;; Lower GICC_PMR = #xF0 (NS stored #xF8) -> SPI 42 fires immediately
    (emit-imm32 9 #xF0)
    (emit (a64-strw 9 22 #x004))        ; GICC_PMR = #xF0
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit-wait-eq 20 +off-c0-spi42-cnt+ 1)
    (emit (a64-ldrw 9 20 +off-c0-spi42-cnt+))
    (emit (a64-strw 9 20 +off-p3-unmasked-cnt+))

    ;; Done
    (emit-imm32 9 +done-c0+)
    (emit (a64-strw 9 20 +off-c0-done+))
    (emit +insn-dsb-ish+)
    (emit (a64-b 0))))

;; Core 1 NS EL1h: wait for GIC ready, take SPI 40, pend SPI 41 for Core 0
(defun emit-el1-core1 ()
  (emit-at +el1-c1-high+)
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit-imm64 0 +va-sp-el1-c1+)
  (emit (a64-mov-sp 0))
  (emit-imm64 20 +va-shared+)
  (emit-imm64 21 +va-gicd+)
  (emit-imm64 22 +va-gicc+)

  (emit-wait-eq 20 +off-gic-ready+ 1)
  (emit-imm32 9 #xF0)
  (emit (a64-strw 9 22 #x004))          ; GICC_PMR = #xF0 (NS stored #xF8)
  (emit-imm32 9 1)
  (emit (a64-strw 9 22 #x000))          ; GICC_CTLR NS EnableGrp1
  (emit +insn-dsb-ish+)
  (emit +insn-daifclr-irq+)
  (emit +insn-isb+)

  ;; Ready for Part 1 (SPI 40 targeted at Core 1)
  (emit-imm64 8 (+ +va-shared+ +off-c1-ready+))
  (emit-imm32 9 1)
  (emit (a64-stlr-w 9 8))

  ;; Part 2: wait for go signal, pend SPI 41 (targeted at Core 0 ONLY)
  (emit-wait-eq 20 +off-p2-go+ 1)
  (emit-imm32 9 +spi-41-bit+)
  (emit (a64-strw 9 21 #x204))          ; GICD_ISPENDR1 = bit 9 (SPI 41)
  (emit-wait-eq 20 +off-c0-spi41-cnt+ 1)
  (emit (a64-ldrw 9 20 +off-c1-irq-cnt+))
  (emit (a64-strw 9 20 +off-p2-c1-cnt+))

  ;; Done
  (emit-imm32 9 +done-c1+)
  (emit (a64-strw 9 20 +off-c1-done+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun test-horizon-gic-spi-affinity-prio ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  (dotimes (i 24)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))

  (build-page-tables)
  (emit-el3-secmon +tzram-c0+ +sp-el3-c0+ +el1-c0-boot+ t)
  (emit-el3-secmon +tzram-c1+ +sp-el3-c1+ +el1-c1-boot+ nil)
  (emit-el1-boot +el1-c0-boot+ +va-el1-c0-high+)
  (emit-el1-boot +el1-c1-boot+ +va-el1-c1-high+)
  (emit-el1-vectors)
  (emit-el1-irq-handler)
  (emit-el1-core0)
  (emit-el1-core1)

  ;; Power on Core 0 at +tzram-c0+ (CRAIL -> C0NC -> CE0)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Let Core 0 finish EL3 GICD setup, then release Core 1 (CE1 = part 9)
  (dotimes (i 60)
    (declare (type u32 i))
    (ccplex-step))
  (w32 (+ +sb+ #x230) +tzram-c1+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +pmc+ #x30) (logior #x100 9))
  (w32 (+ +car+ #x454) (logior 2 (ash 1 17) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 6000)
                     (or (/= (r32 (+ +shared-pa+ +off-c0-done+)) +done-c0+)
                         (/= (r32 (+ +shared-pa+ +off-c1-done+)) +done-c1+)))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  (check "Part 1: SPI 40 routed to Core 1 only"
         (list (r32 (+ +shared-pa+ +off-c1-spi40-cnt+))
               (r32 (+ +shared-pa+ +off-c1-spi40-iar+))
               (r32 (+ +shared-pa+ +off-p1-c0-cnt+)))
         (list 1 +spi-40+ 0))

  (check "Part 2: SPI 41 routed to Core 0 only"
         (list (r32 (+ +shared-pa+ +off-c0-spi41-cnt+))
               (r32 (+ +shared-pa+ +off-c0-spi41-iar+))
               (r32 (+ +shared-pa+ +off-p2-c1-cnt+)))
         (list 1 +spi-41+ 1))

  (check "Part 3: GICC_PMR masked SPI 42 at #x40 then fired at #xF0"
         (list (r32 (+ +shared-pa+ +off-p3-masked-cnt+))
               (logand (r32 (+ +shared-pa+ +off-p3-pend-masked+)) +spi-42-bit+)
               (r32 (+ +shared-pa+ +off-p3-unmasked-cnt+))
               (r32 (+ +shared-pa+ +off-c0-spi42-iar+)))
         (list 0 +spi-42-bit+ 1 +spi-42+))

  (check "per-core IRQ counts and zero unexpected IARs"
         (list (r32 (+ +shared-pa+ +off-c0-irq-cnt+))
               (r32 (+ +shared-pa+ +off-c1-irq-cnt+))
               (r32 (+ +shared-pa+ +off-c0-unexp-iar+))
               (r32 (+ +shared-pa+ +off-c1-unexp-iar+)))
         (list 2 1 0 0))

  (check "both cores completed with zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-c0-done+))
               (r32 (+ +shared-pa+ +off-c1-done+))
               (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         (list +done-c0+ +done-c1+ 0 0))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-gic-spi-affinity-prio)
(format t "nx_ccplex_horizon_gic_spi_affinity_prio: all passed~%")
