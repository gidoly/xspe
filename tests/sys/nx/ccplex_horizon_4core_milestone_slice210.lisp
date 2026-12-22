;;;; ccplex_horizon_4core_milestone_slice210.lisp - Slice 210 Grand Milestone:
;;;;   Unified Tegra X1 4-Core SMP Horizon OS Milestone (Slices 206-209):
;;;;   - All 4 CCPLEX cores (0..3) boot Secure EL3 (SecMon) at TZRAM:
;;;;     - C0 #x7C010000, C1 #x7C010400, C2 #x7C010800, C3 #x7C010C00
;;;;     - Core 0 configures GICD_IGROUPR0/1 = #xFFFFFFFF and GICD_CTLR = 3;
;;;;       all 4 cores configure banked GICD_IGROUPR0, GICC_PMR = #xFF,
;;;;       GICC_CTLR = 3, install VBAR_EL3, and ERET to NS EL1h.
;;;;   - NS EL1h:
;;;;     - 4 KiB split MMU (T0SZ=25, T1SZ=25, AS=1, TTBR0_EL1 ASID=#x0210)
;;;;       with collision-free 64-entry TLB slots ((va >> 12) & #x3F):
;;;;       #x00 (target nG=1), #x01 (global nG=0), #x04 (L3 table rewritten in
;;;;       place), #x10 (boot/high code), #x14 (VBAR_EL1 + IRQ handler at +0x800),
;;;;       #x16..#x19 (C0..C3 SP_EL1), #x20 (shared RAM), #x21 (GICD), #x22 (GICC).
;;;;     - VBAR_EL1 +0x280 is a 1-instruction relative branch stub to +0x800,
;;;;       where the shared IRQ handler dispatches by MPIDR_EL1[1:0] and IAR.
;;;;     - Every core enables banked GICD_ISENABLER0 = SGI 3 | SGI 4 | PPI 27.
;;;;   - Stage 1 (TPIDR_EL1 + 16-bit ASID TLBI ASIDE1IS 4-Core Shootdown):
;;;;     All 4 cores record unique TPIDR_EL1 = #xC0000210 + c. Cores 1..3 warm
;;;;     nG=1 VA #x00400000 (#x11110210) and global nG=0 VA #x00401000 (#x610B0210).
;;;;     Core 0 remaps L3[0] (#x22220210) and L3[1] (#xDEAD0210) in place without
;;;;     rewriting TTBR0_EL1, runs DSB ISHST + TLBI ASIDE1IS (#x0210) + DSB ISH +
;;;;     ISB + SEV -> Cores 1..3 all observe #x22220210 on nG=1 and cached
;;;;     #x610B0210 on nG=0.
;;;;   - Stage 2 (GICv2 SGI Filters 01/10 + SPI 44 Core-3 + GICC_PMR Masking):
;;;;     Core 0 broadcasts SGI 3 (filter=01, Cores 1..3 take #x003, Core 0 takes 0);
;;;;     Core 2 self-sends SGI 4 (filter=10, Core 2 takes #x804);
;;;;     Core 0 routes SPI 44 -> Core 3 (GICC_IAR == 44);
;;;;     Core 0 masks SPI 42 (prio #x80) with GICC_PMR = #x40, verifies pending
;;;;     and unserviced, then lowers GICC_PMR = #xF0 -> fires (GICC_IAR == 42).
;;;;   - Stage 3 (4-Core Simultaneous CNTV PPI 27 + Atomic LDAXR/STLXR Barrier):
;;;;     All 4 cores arm CNTV_TVAL_EL0 = 40, (soc-advance 10) fires PPI 27 on all
;;;;     4 cores (GICC_IAR == 27), then all 4 cores run 8 atomic increments each
;;;;     -> sum == 32, zero unexpected IARs/faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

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
(defconstant +sysctr+         #x700F0000)
(defconstant +gicd+           #x50041000)
(defconstant +gicc+           #x50042000)

;; TZRAM layout (distinct EL3 entry and stack per core)
(defconstant +tzram-c0+       #x7C010000)
(defconstant +tzram-c1+       #x7C010400)
(defconstant +tzram-c2+       #x7C010800)
(defconstant +tzram-c3+       #x7C010C00)
(defconstant +vbar-el3+       #x7C011000)
(defconstant +sp-el3-c0+      #x7C013000)
(defconstant +sp-el3-c1+      #x7C014000)
(defconstant +sp-el3-c2+      #x7C015000)
(defconstant +sp-el3-c3+      #x7C016000)

;; Physical DRAM layout (all EL1 boot/high code fits inside 4 KiB page #x80010000, slot #x10)
(defconstant +el1-c0-boot+    #x80010000)
(defconstant +el1-c1-boot+    #x80010060)
(defconstant +el1-c2-boot+    #x800100C0)
(defconstant +el1-c3-boot+    #x80010120)
(defconstant +el1-c0-high+    #x80010180)
(defconstant +el1-c1-high+    #x80010600)
(defconstant +el1-c2-high+    #x80010900)
(defconstant +el1-c3-high+    #x80010C00)
(defconstant +vbar-el1-pa+    #x80014000)
(defconstant +el1-irq-pa+     (+ +vbar-el1-pa+ #x800))
(defconstant +sp-el1-c0-pa+   #x80016800)
(defconstant +sp-el1-c1-pa+   #x80017800)
(defconstant +sp-el1-c2-pa+   #x80018800)
(defconstant +sp-el1-c3-pa+   #x80019800)
(defconstant +shared-pa+      #x80020000)

;; 4 KiB-granule Stage-1 page tables
(defconstant +pt0-l1+         #x80040000)
(defconstant +pt0-l2-id+      #x80041000)
(defconstant +pt0-l3-id+      #x80042000)
(defconstant +pt0-l2-lo+      #x80043000)
(defconstant +pt0-l3-lo+      #x80044000)
(defconstant +pt1-l1+         #x80048000)
(defconstant +pt1-l2+         #x80049000)
(defconstant +pt1-l3+         #x8004A000)

;; Target and global data physical pages for Stage 1
(defconstant +pa-target+      #x80240000)
(defconstant +pa-global+      #x80241000)
(defconstant +pa-target-new+  #x80242000)
(defconstant +pa-decoy+       #x80243000)

;; Virtual addresses (unique (va >> 12) & #x3F slots:
;;   #x00, #x01, #x04, #x10, #x14, #x16..#x19, #x20, #x21, #x22)
(defconstant +va-target+      #x00400000)
(defconstant +va-global+      #x00401000)
(defconstant +va-el1-c0-high+ #xFFFFFFFF80010180)
(defconstant +va-el1-c1-high+ #xFFFFFFFF80010600)
(defconstant +va-el1-c2-high+ #xFFFFFFFF80010900)
(defconstant +va-el1-c3-high+ #xFFFFFFFF80010C00)
(defconstant +va-vbar-el1+    #xFFFFFFFF80014000)
(defconstant +va-sp-el1-c0+   #xFFFFFFFF80016800)
(defconstant +va-sp-el1-c1+   #xFFFFFFFF80017800)
(defconstant +va-sp-el1-c2+   #xFFFFFFFF80018800)
(defconstant +va-sp-el1-c3+   #xFFFFFFFF80019800)
(defconstant +va-shared+      #xFFFFFFFF80020000)
(defconstant +va-gicd+        #xFFFFFFFF80021000)
(defconstant +va-gicc+        #xFFFFFFFF80022000)
(defconstant +va-pt0-l3-lo+   #xFFFFFFFF80044000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+      #x003)
(defconstant +pte-el1-g+      #x703) ; AttrIndx=0 Normal WB, AP=00, nG=0 (global)
(defconstant +pte-el1-ng+     #xF03) ; AttrIndx=0 Normal WB, AP=00, nG=1 (non-global)
(defconstant +pte-el1-ro+     #x783) ; AttrIndx=0 Normal WB, AP=10, nG=0
(defconstant +pte-el1-dev+    #x707) ; AttrIndx=1 Device-nGnRnE, AP=00, nG=0

;; 16-bit ASID #x0210 in TTBR0_EL1[63:48] with TCR_EL1.AS=1
(defconstant +asid+           #x0210)
(defconstant +ttbr0-a+        (logior (ash +asid+ 48) +pt0-l1+))

;; System register constants
(defconstant +cntfrq-19m2+    19200000)
(defconstant +tcr-val+        #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1
(defconstant +mair-val+       #x00000000000000FF) ; AttrIndx0 = Normal WB, AttrIndx1 = Device-nGnRnE
(defconstant +sctlr-on+       #x00001005)         ; M=1, C=1, I=1
(defconstant +scr-el3-ns+     #x00000501)         ; NS=1, SMD=1, RW=1
(defconstant +hcr-el2-rw+     #x80000000)         ; RW=1

;; Payloads, interrupt IDs, SGI commands, and completion markers
(defconstant +tpidr-base+     #xC0000210)
(defconstant +val-old+        #x11110210)
(defconstant +val-new+        #x22220210)
(defconstant +val-global+     #x610B0210)
(defconstant +val-decoy+      #xDEAD0210)
(defconstant +iar-sgi3+       #x003)              ; INTID=3, CPUID=0
(defconstant +iar-sgi4+       #x804)              ; INTID=4, CPUID=2
(defconstant +spi-42+         42)
(defconstant +spi-44+         44)
(defconstant +spi-42-bit+     #x00000400)         ; bit 10 in GICD_ISENABLER1/ISPENDR1
(defconstant +spi-44-bit+     #x00001000)         ; bit 12 in GICD_ISENABLER1/ISPENDR1
(defconstant +spi-en-mask+    #x00001400)         ; SPI 42 | SPI 44
(defconstant +sgir-bcast-3+   #x01008003)         ; (1 << 24) | (1 << 15) | 3 (all-except-self)
(defconstant +sgir-self-4+    #x02008004)         ; (2 << 24) | (1 << 15) | 4 (self-only)
(defconstant +ppi-cntv+       27)
(defconstant +banked-en-mask+ #x08000018)         ; SGI 3 | SGI 4 | PPI 27
(defconstant +cntv-tval+      40)
(defconstant +done-c0+        #xCAFE2100)
(defconstant +done-c1+        #xCAFE2101)
(defconstant +done-c2+        #xCAFE2102)
(defconstant +done-c3+        #xCAFE2103)

;; Shared RAM offsets at +shared-pa+ / +va-shared+ (64 words = #x100 bytes)
(defconstant +off-c0-done+         #x00)
(defconstant +off-c1-done+         #x04)
(defconstant +off-c2-done+         #x08)
(defconstant +off-c3-done+         #x0C)
(defconstant +off-fault-cnt+       #x10)
(defconstant +off-fault-esr+       #x14)
(defconstant +off-warm-cnt+        #x18)
(defconstant +off-sd-done+         #x1C)
(defconstant +off-gic-ready+       #x20)
(defconstant +off-c1-ready+        #x24)
(defconstant +off-c2-ready+        #x28)
(defconstant +off-c3-ready+        #x2C)
(defconstant +off-sgi3-ack-cnt+    #x30)
(defconstant +off-p1-c0-irq-cnt+   #x34)
(defconstant +off-p2-go+           #x38)
(defconstant +off-p2-done+         #x3C)
(defconstant +off-p3-masked-cnt+   #x40)
(defconstant +off-p3-pend-masked+  #x44)
(defconstant +off-p3-unmasked-cnt+ #x48)
(defconstant +off-p3-go+           #x4C)
(defconstant +off-timers-armed+    #x50)
(defconstant +off-atomic-sum+      #x54)
(defconstant +off-unexp-iar+       #x58)
(defconstant +off-unexp-iar-cnt+   #x5C)
(defconstant +off-c0-tpidr+        #x60)
(defconstant +off-c1-tpidr+        #x64)
(defconstant +off-c2-tpidr+        #x68)
(defconstant +off-c3-tpidr+        #x6C)
(defconstant +off-c1-warm-ng+      #x70)
(defconstant +off-c2-warm-ng+      #x74)
(defconstant +off-c3-warm-ng+      #x78)
(defconstant +off-c1-warm-g+       #x7C)
(defconstant +off-c2-warm-g+       #x80)
(defconstant +off-c3-warm-g+       #x84)
(defconstant +off-c1-after-ng+     #x88)
(defconstant +off-c2-after-ng+     #x8C)
(defconstant +off-c3-after-ng+     #x90)
(defconstant +off-c1-after-g+      #x94)
(defconstant +off-c2-after-g+      #x98)
(defconstant +off-c3-after-g+      #x9C)
(defconstant +off-c0-irq-cnt+      #xA0)
(defconstant +off-c1-irq-cnt+      #xA4)
(defconstant +off-c2-irq-cnt+      #xA8)
(defconstant +off-c3-irq-cnt+      #xAC)
(defconstant +off-c1-sgi3-cnt+     #xB0)
(defconstant +off-c1-sgi3-iar+     #xB4)
(defconstant +off-c2-sgi3-cnt+     #xB8)
(defconstant +off-c2-sgi3-iar+     #xBC)
(defconstant +off-c3-sgi3-cnt+     #xC0)
(defconstant +off-c3-sgi3-iar+     #xC4)
(defconstant +off-c2-sgi4-cnt+     #xC8)
(defconstant +off-c2-sgi4-iar+     #xCC)
(defconstant +off-c3-spi44-cnt+    #xD0)
(defconstant +off-c3-spi44-iar+    #xD4)
(defconstant +off-c0-spi42-cnt+    #xD8)
(defconstant +off-c0-spi42-iar+    #xDC)
(defconstant +off-c0-cntv-cnt+     #xE0)
(defconstant +off-c0-cntv-iar+     #xE4)
(defconstant +off-c1-cntv-cnt+     #xE8)
(defconstant +off-c1-cntv-iar+     #xEC)
(defconstant +off-c2-cntv-cnt+     #xF0)
(defconstant +off-c2-cntv-iar+     #xF4)
(defconstant +off-c3-cntv-cnt+     #xF8)
(defconstant +off-c3-cntv-iar+     #xFC)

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
(defun a64-and-w-3 (rd rn)
  (declare (type u32 rd rn))
  (logior #x12000400 (ash rn 5) rd))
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
(defun a64-strx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-stlr-w (rt rn)
  (declare (type u32 rt rn))
  (logior #x889FFC00 (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)
  (declare (type u32 rt rn))
  (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)
  (declare (type u32 rs rt rn))
  (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-tlbi-aside1is (rt)    (declare (type u32 rt)) (logior #xD5088340 rt))
(defun a64-msr-cntfrq-el0 (rt)   (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-cntv-tval-el0 (rt)(declare (type u32 rt)) (logior #xD51BE300 rt))
(defun a64-msr-cntv-ctl-el0 (rt) (declare (type u32 rt)) (logior #xD51BE320 rt))
(defun a64-msr-tpidr-el1 (rt)    (declare (type u32 rt)) (logior #xD518D080 rt))
(defun a64-mrs-tpidr-el1 (rt)    (declare (type u32 rt)) (logior #xD538D080 rt))
(defun a64-msr-vbar-el3 (rt)     (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-vbar-el1 (rt)     (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-scr-el3 (rt)      (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-hcr-el2 (rt)      (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-spsr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)      (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-mrs-esr-el1 (rt)      (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-mrs-mpidr-el1 (rt)    (declare (type u32 rt)) (logior #xD53800A0 rt))
(defun a64-msr-mair-el1 (rt)     (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)    (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)    (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)      (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)    (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-dsb-ishst+    #xD5033A9F)
(defconstant +insn-dsb-ish+      #xD5033B9F)
(defconstant +insn-isb+          #xD5033FDF)
(defconstant +insn-eret+         #xD69F03E0)
(defconstant +insn-wfi+          #xD503207F)
(defconstant +insn-sev+          #xD503209F)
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

(defun emit-inc-word (base-reg off)
  (declare (type u32 base-reg off))
  (emit (a64-ldrw 10 base-reg off))
  (emit (a64-addw-imm 10 10 1))
  (emit (a64-strw 10 base-reg off)))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (declare (type u32 addr-reg val-reg status-reg))
  (let ((lbl *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-addw-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- lbl *emit-pc*) -2)))))

(defun emit-atomic-inc-loop (off count)
  (declare (type u32 off count))
  (emit-imm64 8 (+ +va-shared+ off))
  (emit-imm32 6 count)
  (let ((lbl *emit-pc*))
    (emit-atomic-inc 8 9 7)
    (emit (a64-subw-imm 6 6 1))
    (emit (a64-cbnz-w 6 (ash (- lbl *emit-pc*) -2)))))

(defun patch-b (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b (ash (- target-pa branch-pa) -2))))

(defun patch-b-eq (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-eq (ash (- target-pa branch-pa) -2))))

;; Build shared 4 KiB-granule Stage-1 translation tables (16-bit ASID=#x0210 + kernel TTBR1)
(defun build-page-tables ()
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt0-l1+    (* i 8)) 0)
    (w64 (+ +pt0-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0-l3-id+ (* i 8)) 0)
    (w64 (+ +pt0-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt1-l1+    (* i 8)) 0)
    (w64 (+ +pt1-l2+    (* i 8)) 0)
    (w64 (+ +pt1-l3+    (* i 8)) 0))
  ;; TTBR0_EL1 low VA: #x00400000 -> PA-target (nG=1), #x00401000 -> PA-global (nG=0)
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+ +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+ +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 0 8))    (logior +pa-target+ +pte-el1-ng+))
  (w64 (+ +pt0-l3-lo+ (* 1 8))    (logior +pa-global+ +pte-el1-g+))
  ;; Temporary boot identity page at #x80010000 (EL1 RO, global, slot #x10)
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+   +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+   +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-c0-boot+ +pte-el1-ro+))
  ;; Kernel TTBR1_EL1 (T1SZ=25): VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+ +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+ +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-c0-boot+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8))  (logior #x80016000    +pte-el1-g+))
  (w64 (+ +pt1-l3+ (* #x17 8))  (logior #x80017000    +pte-el1-g+))
  (w64 (+ +pt1-l3+ (* #x18 8))  (logior #x80018000    +pte-el1-g+))
  (w64 (+ +pt1-l3+ (* #x19 8))  (logior #x80019000    +pte-el1-g+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-g+))
  (w64 (+ +pt1-l3+ (* #x21 8))  (logior +gicd+        +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x22 8))  (logior +gicc+        +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x44 8))  (logior +pt0-l3-lo+   +pte-el1-g+)))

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
    (emit (a64-strw 9 8 #x084))         ; GICD_IGROUPR1 = #xFFFFFFFF
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000)))        ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))           ; GICC_PMR = #xFF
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

;; NS EL1h boot stub (identity PA/VA): enable split MMU with AS=1, ASID=#x0210, jump high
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
           (emit-inc-word 10 +off-fault-cnt+)
           (emit (a64-mrs-esr-el1 11))
           (emit (a64-strw 11 10 +off-fault-esr+))
           (emit +insn-dsb-ish+)
           (emit +insn-wfi+)))))

;; Shared EL1h IRQ handler at +vbar-el1-pa+ + #x800 (clobbers only x10..x15)
(defun emit-el1-irq-handler ()
  (let (br-c1 br-c2 br-c3
        br-c0-42 br-c0-27 br-c0-u1 br-c0-u2
        br-c1-s3 br-c1-27 br-c1-u1 br-c1-u2
        br-c2-s3 br-c2-s4 br-c2-27 br-c2-u1 br-c2-u2 br-c2-u3
        br-c3-s3 br-c3-44 br-c3-27 br-c3-u1 br-c3-u2 br-c3-u3
        lbl-c1 lbl-c2 lbl-c3
        lbl-c0-42 lbl-c0-27
        lbl-c1-s3 lbl-c1-27
        lbl-c2-s3 lbl-c2-s4 lbl-c2-27
        lbl-c3-s3 lbl-c3-44 lbl-c3-27
        lbl-unexp lbl-eoir)
    (emit-at +el1-irq-pa+)
    (emit-imm64 14 +va-shared+)
    (emit-imm64 15 +va-gicc+)
    (emit (a64-ldrw 11 15 #x00C))       ; w11 = GICC_IAR
    (emit (a64-mrs-mpidr-el1 13))
    (emit (a64-and-w-3 13 13))          ; w13 = Aff0 (0..3)
    (emit (a64-cmp-w-imm 13 1))
    (setq br-c1 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 13 2))
    (setq br-c2 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 13 3))
    (setq br-c3 *emit-pc*) (emit 0)

    ;; Core 0: SPI 42 or CNTV PPI 27
    (emit-inc-word 14 +off-c0-irq-cnt+)
    (emit (a64-cmp-w-imm 11 +spi-42+))
    (setq br-c0-42 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 11 +ppi-cntv+))
    (setq br-c0-27 *emit-pc*) (emit 0)
    (setq br-c0-u1 *emit-pc*) (emit 0)
    (setq lbl-c0-42 *emit-pc*)
    (emit-inc-word 14 +off-c0-spi42-cnt+)
    (emit (a64-strw 11 14 +off-c0-spi42-iar+))
    (setq br-c0-u2 *emit-pc*) (emit 0)
    (setq lbl-c0-27 *emit-pc*)
    (emit-inc-word 14 +off-c0-cntv-cnt+)
    (emit (a64-strw 11 14 +off-c0-cntv-iar+))
    (emit (a64-msr-cntv-ctl-el0 31))
    (let ((b *emit-pc*)) (emit 0)
      (setq br-c0-u2 (list br-c0-u2 b)))

    ;; Core 1: SGI 3 (#x003) or CNTV PPI 27
    (setq lbl-c1 *emit-pc*)
    (emit-inc-word 14 +off-c1-irq-cnt+)
    (emit (a64-cmp-w-imm 11 +iar-sgi3+))
    (setq br-c1-s3 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 11 +ppi-cntv+))
    (setq br-c1-27 *emit-pc*) (emit 0)
    (setq br-c1-u1 *emit-pc*) (emit 0)
    (setq lbl-c1-s3 *emit-pc*)
    (emit-inc-word 14 +off-c1-sgi3-cnt+)
    (emit (a64-strw 11 14 +off-c1-sgi3-iar+))
    (setq br-c1-u2 *emit-pc*) (emit 0)
    (setq lbl-c1-27 *emit-pc*)
    (emit-inc-word 14 +off-c1-cntv-cnt+)
    (emit (a64-strw 11 14 +off-c1-cntv-iar+))
    (emit (a64-msr-cntv-ctl-el0 31))
    (let ((b *emit-pc*)) (emit 0)
      (setq br-c1-u2 (list br-c1-u2 b)))

    ;; Core 2: SGI 3 (#x003), SGI 4 (#x804), or CNTV PPI 27
    (setq lbl-c2 *emit-pc*)
    (emit-inc-word 14 +off-c2-irq-cnt+)
    (emit (a64-cmp-w-imm 11 +iar-sgi3+))
    (setq br-c2-s3 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 11 +iar-sgi4+))
    (setq br-c2-s4 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 11 +ppi-cntv+))
    (setq br-c2-27 *emit-pc*) (emit 0)
    (setq br-c2-u1 *emit-pc*) (emit 0)
    (setq lbl-c2-s3 *emit-pc*)
    (emit-inc-word 14 +off-c2-sgi3-cnt+)
    (emit (a64-strw 11 14 +off-c2-sgi3-iar+))
    (setq br-c2-u2 *emit-pc*) (emit 0)
    (setq lbl-c2-s4 *emit-pc*)
    (emit-inc-word 14 +off-c2-sgi4-cnt+)
    (emit (a64-strw 11 14 +off-c2-sgi4-iar+))
    (setq br-c2-u3 *emit-pc*) (emit 0)
    (setq lbl-c2-27 *emit-pc*)
    (emit-inc-word 14 +off-c2-cntv-cnt+)
    (emit (a64-strw 11 14 +off-c2-cntv-iar+))
    (emit (a64-msr-cntv-ctl-el0 31))
    (let ((b *emit-pc*)) (emit 0)
      (setq br-c2-u3 (list br-c2-u3 b)))

    ;; Core 3: SGI 3 (#x003), SPI 44, or CNTV PPI 27
    (setq lbl-c3 *emit-pc*)
    (emit-inc-word 14 +off-c3-irq-cnt+)
    (emit (a64-cmp-w-imm 11 +iar-sgi3+))
    (setq br-c3-s3 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 11 +spi-44+))
    (setq br-c3-44 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 11 +ppi-cntv+))
    (setq br-c3-27 *emit-pc*) (emit 0)
    (setq br-c3-u1 *emit-pc*) (emit 0)
    (setq lbl-c3-s3 *emit-pc*)
    (emit-inc-word 14 +off-c3-sgi3-cnt+)
    (emit (a64-strw 11 14 +off-c3-sgi3-iar+))
    (setq br-c3-u2 *emit-pc*) (emit 0)
    (setq lbl-c3-44 *emit-pc*)
    (emit-inc-word 14 +off-c3-spi44-cnt+)
    (emit (a64-strw 11 14 +off-c3-spi44-iar+))
    (setq br-c3-u3 *emit-pc*) (emit 0)
    (setq lbl-c3-27 *emit-pc*)
    (emit-inc-word 14 +off-c3-cntv-cnt+)
    (emit (a64-strw 11 14 +off-c3-cntv-iar+))
    (emit (a64-msr-cntv-ctl-el0 31))
    (let ((b *emit-pc*)) (emit 0)
      (setq br-c3-u3 (list br-c3-u3 b)))

    ;; Unexpected IAR sink
    (setq lbl-unexp *emit-pc*)
    (emit-inc-word 14 +off-unexp-iar-cnt+)
    (emit (a64-strw 11 14 +off-unexp-iar+))

    ;; Write GICC_EOIR, barrier, ERET
    (setq lbl-eoir *emit-pc*)
    (emit (a64-strw 11 15 #x010))       ; GICC_EOIR = IAR
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    ;; Patch core dispatch branches
    (patch-b-eq br-c1 lbl-c1)
    (patch-b-eq br-c2 lbl-c2)
    (patch-b-eq br-c3 lbl-c3)
    ;; Patch Core 0
    (patch-b-eq br-c0-42 lbl-c0-42)
    (patch-b-eq br-c0-27 lbl-c0-27)
    (patch-b br-c0-u1 lbl-unexp)
    (patch-b (car br-c0-u2) lbl-eoir)
    (patch-b (cadr br-c0-u2) lbl-eoir)
    ;; Patch Core 1
    (patch-b-eq br-c1-s3 lbl-c1-s3)
    (patch-b-eq br-c1-27 lbl-c1-27)
    (patch-b br-c1-u1 lbl-unexp)
    (patch-b (car br-c1-u2) lbl-eoir)
    (patch-b (cadr br-c1-u2) lbl-eoir)
    ;; Patch Core 2
    (patch-b-eq br-c2-s3 lbl-c2-s3)
    (patch-b-eq br-c2-s4 lbl-c2-s4)
    (patch-b-eq br-c2-27 lbl-c2-27)
    (patch-b br-c2-u1 lbl-unexp)
    (patch-b br-c2-u2 lbl-eoir)
    (patch-b (car br-c2-u3) lbl-eoir)
    (patch-b (cadr br-c2-u3) lbl-eoir)
    ;; Patch Core 3
    (patch-b-eq br-c3-s3 lbl-c3-s3)
    (patch-b-eq br-c3-44 lbl-c3-44)
    (patch-b-eq br-c3-27 lbl-c3-27)
    (patch-b br-c3-u1 lbl-unexp)
    (patch-b br-c3-u2 lbl-eoir)
    (patch-b (car br-c3-u3) lbl-eoir)
    (patch-b (cadr br-c3-u3) lbl-eoir)))

;; Common EL1h prologue: SP_EL1, VBAR_EL1, x20=shared, x21=GICD, x22=GICC, TPIDR_EL1
(defun emit-core-prologue (sp-va tpidr-val tpidr-off)
  (declare (type u64 sp-va) (type u32 tpidr-val tpidr-off))
  (emit-imm64 0 sp-va)
  (emit (a64-mov-sp 0))
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit-imm64 20 +va-shared+)
  (emit-imm64 21 +va-gicd+)
  (emit-imm64 22 +va-gicc+)
  (emit-imm32 1 tpidr-val)
  (emit (a64-msr-tpidr-el1 1))
  (emit (a64-mrs-tpidr-el1 2))
  (emit (a64-strw 2 20 tpidr-off)))

;; Common secondary Stage 1 + Stage 2 GIC setup
(defun emit-sec-stage1-and-gic (warm-ng-off warm-g-off after-ng-off after-g-off ready-off)
  (declare (type u32 warm-ng-off warm-g-off after-ng-off after-g-off ready-off))
  ;; Stage 1: warm TLB on nG=1 (#x00400000) and global nG=0 (#x00401000)
  (emit-imm64 23 +va-target+)
  (emit-imm64 24 +va-global+)
  (emit (a64-ldrw 1 23 0))
  (emit (a64-strw 1 20 warm-ng-off))
  (emit (a64-ldrw 1 24 0))
  (emit (a64-strw 1 20 warm-g-off))
  (emit +insn-dsb-ish+)
  (emit-imm64 8 (+ +va-shared+ +off-warm-cnt+))
  (emit-atomic-inc 8 9 7)
  (emit-wait-eq 20 +off-sd-done+ 1)
  (emit +insn-isb+)
  (emit (a64-ldrw 1 23 0))
  (emit (a64-strw 1 20 after-ng-off))
  (emit (a64-ldrw 1 24 0))
  (emit (a64-strw 1 20 after-g-off))
  ;; Stage 2: wait for Core 0 GICD setup, enable banked SGI 3 | SGI 4 | PPI 27
  (emit-wait-eq 20 +off-gic-ready+ 1)
  (emit-imm32 9 +banked-en-mask+)
  (emit (a64-strw 9 21 #x100))          ; GICD_ISENABLER0 (banked)
  (emit-imm32 9 #xF0)
  (emit (a64-strw 9 22 #x004))          ; GICC_PMR = #xF0
  (emit-imm32 9 1)
  (emit (a64-strw 9 22 #x000))          ; GICC_CTLR NS EnableGrp1
  (emit +insn-dsb-ish+)
  (emit +insn-daifclr-irq+)
  (emit +insn-isb+)
  (emit-imm64 8 (+ +va-shared+ ready-off))
  (emit-imm32 9 1)
  (emit (a64-stlr-w 9 8)))

;; Common Stage 3: wait p3_go, arm CNTV_TVAL_EL0=40, wait tick, 8x atomic inc, done
(defun emit-stage3-and-finish (cntv-cnt-off done-off done-val)
  (declare (type u32 cntv-cnt-off done-off done-val))
  (emit-wait-eq 20 +off-p3-go+ 1)
  (emit-imm32 9 +cntv-tval+)
  (emit (a64-msr-cntv-tval-el0 9))
  (emit-imm32 9 1)
  (emit (a64-msr-cntv-ctl-el0 9))
  (emit +insn-isb+)
  (emit-imm64 8 (+ +va-shared+ +off-timers-armed+))
  (emit-atomic-inc 8 9 7)
  (emit-wait-eq 20 cntv-cnt-off 1)
  (emit-atomic-inc-loop +off-atomic-sum+ 8)
  (emit-imm32 9 done-val)
  (emit (a64-strw 9 20 done-off))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

;; Core 0 NS EL1h: drive Stages 1, 2, 3
(defun emit-el1-core0 ()
  (let (lbl-delay)
    (emit-at +el1-c0-high+)
    (emit-core-prologue +va-sp-el1-c0+ +tpidr-base+ +off-c0-tpidr+)

    ;; Stage 1: wait warm_cnt==3, remap L3[0]/L3[1] in place, TLBI ASIDE1IS, SEV
    (emit-wait-eq 20 +off-warm-cnt+ 3)
    (emit-imm64 8 +va-pt0-l3-lo+)
    (emit-imm64 9 (logior +pa-target-new+ +pte-el1-ng+))
    (emit (a64-strx 9 8 0))
    (emit-imm64 9 (logior +pa-decoy+ +pte-el1-g+))
    (emit (a64-strx 9 8 8))
    (emit +insn-dsb-ishst+)
    (emit-imm64 3 (ash +asid+ 48))
    (emit (a64-tlbi-aside1is 3))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +off-sd-done+))
    (emit +insn-dsb-ish+)
    (emit +insn-sev+)

    ;; Stage 2: configure SPI 42 (prio #x80 -> Core 0), SPI 44 (prio #x20 -> Core 3), banked SGI 3/4 + PPI 27
    (emit-imm32 9 #x00800000)
    (emit (a64-strw 9 21 #x428))        ; GICD_IPRIORITYR[40..43]: SPI 42 = #x80
    (emit-imm32 9 #x00000020)
    (emit (a64-strw 9 21 #x42C))        ; GICD_IPRIORITYR[44..47]: SPI 44 = #x20
    (emit-imm32 9 #x00010000)
    (emit (a64-strw 9 21 #x828))        ; GICD_ITARGETSR[40..43]: SPI 42 -> Core 0
    (emit-imm32 9 #x00000008)
    (emit (a64-strw 9 21 #x82C))        ; GICD_ITARGETSR[44..47]: SPI 44 -> Core 3
    (emit-imm32 9 +spi-en-mask+)
    (emit (a64-strw 9 21 #x104))        ; GICD_ISENABLER1 (SPI 42 | SPI 44)
    (emit-imm32 9 +banked-en-mask+)
    (emit (a64-strw 9 21 #x100))        ; GICD_ISENABLER0 (SGI 3 | SGI 4 | PPI 27)
    (emit-imm32 9 1)
    (emit (a64-strw 9 21 #x000))        ; GICD_CTLR NS EnableGrp1
    (emit-imm32 9 #xF0)
    (emit (a64-strw 9 22 #x004))        ; GICC_PMR = #xF0
    (emit-imm32 9 1)
    (emit (a64-strw 9 22 #x000))        ; GICC_CTLR NS EnableGrp1
    (emit +insn-dsb-ish+)
    (emit-imm64 8 (+ +va-shared+ +off-gic-ready+))
    (emit-imm32 9 1)
    (emit (a64-stlr-w 9 8))
    (emit +insn-daifclr-irq+)
    (emit +insn-isb+)

    ;; Wait for Cores 1..3 ready, broadcast SGI 3 (filter=01 all-except-self)
    (emit-wait-eq 20 +off-c1-ready+ 1)
    (emit-wait-eq 20 +off-c2-ready+ 1)
    (emit-wait-eq 20 +off-c3-ready+ 1)
    (emit-imm32 9 +sgir-bcast-3+)
    (emit (a64-strw 9 21 #xF00))        ; GICD_SGIR = (1 << 24) | (1 << 15) | 3
    (emit +insn-dsb-ish+)
    (emit-wait-eq 20 +off-sgi3-ack-cnt+ 3)
    (emit (a64-ldrw 9 20 +off-c0-irq-cnt+))
    (emit (a64-strw 9 20 +off-p1-c0-irq-cnt+))

    ;; Signal Core 2 to self-send SGI 4 (filter=10), wait p2_done
    (emit-imm64 8 (+ +va-shared+ +off-p2-go+))
    (emit-imm32 9 1)
    (emit (a64-stlr-w 9 8))
    (emit-wait-eq 20 +off-p2-done+ 1)

    ;; Pend SPI 44 (targeted at Core 3 ONLY)
    (emit-imm32 9 +spi-44-bit+)
    (emit (a64-strw 9 21 #x204))        ; GICD_ISPENDR1 = bit 12 (SPI 44)
    (emit +insn-dsb-ish+)
    (emit-wait-eq 20 +off-c3-spi44-cnt+ 1)

    ;; Mask SPI 42 (prio #x80) with GICC_PMR = #x40, confirm masked+pending, then unmask #xF0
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
    (emit (a64-ldrw 9 20 +off-c0-spi42-cnt+))
    (emit (a64-strw 9 20 +off-p3-masked-cnt+))
    (emit (a64-ldrw 9 21 #x204))        ; read GICD_ISPENDR1
    (emit (a64-strw 9 20 +off-p3-pend-masked+))
    (emit-imm32 9 #xF0)
    (emit (a64-strw 9 22 #x004))        ; GICC_PMR = #xF0
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit-wait-eq 20 +off-c0-spi42-cnt+ 1)
    (emit (a64-ldrw 9 20 +off-c0-spi42-cnt+))
    (emit (a64-strw 9 20 +off-p3-unmasked-cnt+))

    ;; Stage 3: release all 4 cores for simultaneous CNTV PPI 27 + atomic barrier
    (emit-imm64 8 (+ +va-shared+ +off-p3-go+))
    (emit-imm32 9 1)
    (emit (a64-stlr-w 9 8))
    (emit-stage3-and-finish +off-c0-cntv-cnt+ +off-c0-done+ +done-c0+)))

;; Core 1 NS EL1h
(defun emit-el1-core1 ()
  (emit-at +el1-c1-high+)
  (emit-core-prologue +va-sp-el1-c1+ (+ +tpidr-base+ 1) +off-c1-tpidr+)
  (emit-sec-stage1-and-gic +off-c1-warm-ng+ +off-c1-warm-g+
                           +off-c1-after-ng+ +off-c1-after-g+ +off-c1-ready+)
  (emit-wait-eq 20 +off-c1-sgi3-cnt+ 1)
  (emit-imm64 8 (+ +va-shared+ +off-sgi3-ack-cnt+))
  (emit-atomic-inc 8 9 7)
  (emit-stage3-and-finish +off-c1-cntv-cnt+ +off-c1-done+ +done-c1+))

;; Core 2 NS EL1h
(defun emit-el1-core2 ()
  (emit-at +el1-c2-high+)
  (emit-core-prologue +va-sp-el1-c2+ (+ +tpidr-base+ 2) +off-c2-tpidr+)
  (emit-sec-stage1-and-gic +off-c2-warm-ng+ +off-c2-warm-g+
                           +off-c2-after-ng+ +off-c2-after-g+ +off-c2-ready+)
  (emit-wait-eq 20 +off-c2-sgi3-cnt+ 1)
  (emit-imm64 8 (+ +va-shared+ +off-sgi3-ack-cnt+))
  (emit-atomic-inc 8 9 7)
  (emit-wait-eq 20 +off-p2-go+ 1)
  (emit-imm32 9 +sgir-self-4+)
  (emit (a64-strw 9 21 #xF00))          ; GICD_SGIR = (2 << 24) | (1 << 15) | 4
  (emit +insn-dsb-ish+)
  (emit-wait-eq 20 +off-c2-sgi4-cnt+ 1)
  (emit-imm64 8 (+ +va-shared+ +off-p2-done+))
  (emit-imm32 9 1)
  (emit (a64-stlr-w 9 8))
  (emit-stage3-and-finish +off-c2-cntv-cnt+ +off-c2-done+ +done-c2+))

;; Core 3 NS EL1h
(defun emit-el1-core3 ()
  (emit-at +el1-c3-high+)
  (emit-core-prologue +va-sp-el1-c3+ (+ +tpidr-base+ 3) +off-c3-tpidr+)
  (emit-sec-stage1-and-gic +off-c3-warm-ng+ +off-c3-warm-g+
                           +off-c3-after-ng+ +off-c3-after-g+ +off-c3-ready+)
  (emit-wait-eq 20 +off-c3-sgi3-cnt+ 1)
  (emit-imm64 8 (+ +va-shared+ +off-sgi3-ack-cnt+))
  (emit-atomic-inc 8 9 7)
  (emit-wait-eq 20 +off-c3-spi44-cnt+ 1)
  (emit-stage3-and-finish +off-c3-cntv-cnt+ +off-c3-done+ +done-c3+))

(defun release-secondary (entry-pa pmc-part core-idx)
  (declare (type u64 entry-pa) (type u32 pmc-part core-idx))
  (w32 (+ +sb+ #x230) entry-pa)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +pmc+ #x30) (logior #x100 pmc-part))
  (w32 (+ +car+ #x454) (logior (ash 1 core-idx) (ash 1 (+ 16 core-idx)) (ash 1 29)))
  (ccplex-step))

(defun test-horizon-4core-milestone-slice210 ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (w32 +sysctr+ 1)

  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (w32 +pa-target+ +val-old+)
  (w32 +pa-global+ +val-global+)
  (w32 +pa-target-new+ +val-new+)
  (w32 +pa-decoy+ +val-decoy+)

  (build-page-tables)
  (emit-el3-secmon +tzram-c0+ +sp-el3-c0+ +el1-c0-boot+ t)
  (emit-el3-secmon +tzram-c1+ +sp-el3-c1+ +el1-c1-boot+ nil)
  (emit-el3-secmon +tzram-c2+ +sp-el3-c2+ +el1-c2-boot+ nil)
  (emit-el3-secmon +tzram-c3+ +sp-el3-c3+ +el1-c3-boot+ nil)
  (emit-el1-boot +el1-c0-boot+ +va-el1-c0-high+)
  (emit-el1-boot +el1-c1-boot+ +va-el1-c1-high+)
  (emit-el1-boot +el1-c2-boot+ +va-el1-c2-high+)
  (emit-el1-boot +el1-c3-boot+ +va-el1-c3-high+)
  (emit-el1-vectors)
  (emit-el1-irq-handler)
  (emit-el1-core0)
  (emit-el1-core1)
  (emit-el1-core2)
  (emit-el1-core3)

  ;; Power on Core 0 at +tzram-c0+ (CRAIL -> C0NC -> CE0)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Let Core 0 finish EL3 GICD setup, then release Cores 1, 2, 3 (CE1..CE3 = 9..11)
  (dotimes (i 60)
    (declare (type u32 i))
    (ccplex-step))
  (release-secondary +tzram-c1+ 9 1)
  (release-secondary +tzram-c2+ 10 2)
  (release-secondary +tzram-c3+ 11 3)

  ;; Run until all 4 cores finish Stages 1 & 2 and arm CNTV PPI 27
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 20000)
                     (/= (r32 (+ +shared-pa+ +off-timers-armed+)) 4))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  ;; Advance SYSCTR by 10 us (192 ticks >= 40) so all 4 CNTV PPI 27 fire together
  (soc-advance 10)

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 10000)
                     (or (/= (r32 (+ +shared-pa+ +off-c0-done+)) +done-c0+)
                         (/= (r32 (+ +shared-pa+ +off-c1-done+)) +done-c1+)
                         (/= (r32 (+ +shared-pa+ +off-c2-done+)) +done-c2+)
                         (/= (r32 (+ +shared-pa+ +off-c3-done+)) +done-c3+)))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  (check "Stage 1: TPIDR_EL1 TLS and 4-core TLBI ASIDE1IS shootdown"
         (list (r32 (+ +shared-pa+ +off-c0-tpidr+))
               (r32 (+ +shared-pa+ +off-c1-tpidr+))
               (r32 (+ +shared-pa+ +off-c2-tpidr+))
               (r32 (+ +shared-pa+ +off-c3-tpidr+))
               (r32 (+ +shared-pa+ +off-warm-cnt+))
               (r32 (+ +shared-pa+ +off-sd-done+))
               (r32 (+ +shared-pa+ +off-c1-warm-ng+))
               (r32 (+ +shared-pa+ +off-c2-warm-ng+))
               (r32 (+ +shared-pa+ +off-c3-warm-ng+))
               (r32 (+ +shared-pa+ +off-c1-warm-g+))
               (r32 (+ +shared-pa+ +off-c2-warm-g+))
               (r32 (+ +shared-pa+ +off-c3-warm-g+))
               (r32 (+ +shared-pa+ +off-c1-after-ng+))
               (r32 (+ +shared-pa+ +off-c2-after-ng+))
               (r32 (+ +shared-pa+ +off-c3-after-ng+))
               (r32 (+ +shared-pa+ +off-c1-after-g+))
               (r32 (+ +shared-pa+ +off-c2-after-g+))
               (r32 (+ +shared-pa+ +off-c3-after-g+)))
         (list +tpidr-base+ (+ +tpidr-base+ 1) (+ +tpidr-base+ 2) (+ +tpidr-base+ 3)
               3 1
               +val-old+ +val-old+ +val-old+
               +val-global+ +val-global+ +val-global+
               +val-new+ +val-new+ +val-new+
               +val-global+ +val-global+ +val-global+))

  (check "Stage 2: GICv2 SGI filters 01/10, SPI 44 Core 3, GICC_PMR SPI 42"
         (list (r32 (+ +shared-pa+ +off-sgi3-ack-cnt+))
               (r32 (+ +shared-pa+ +off-p1-c0-irq-cnt+))
               (r32 (+ +shared-pa+ +off-c1-sgi3-iar+))
               (r32 (+ +shared-pa+ +off-c2-sgi3-iar+))
               (r32 (+ +shared-pa+ +off-c3-sgi3-iar+))
               (r32 (+ +shared-pa+ +off-c2-sgi4-cnt+))
               (r32 (+ +shared-pa+ +off-c2-sgi4-iar+))
               (r32 (+ +shared-pa+ +off-c3-spi44-cnt+))
               (r32 (+ +shared-pa+ +off-c3-spi44-iar+))
               (r32 (+ +shared-pa+ +off-p3-masked-cnt+))
               (logand (r32 (+ +shared-pa+ +off-p3-pend-masked+)) +spi-42-bit+)
               (r32 (+ +shared-pa+ +off-p3-unmasked-cnt+))
               (r32 (+ +shared-pa+ +off-c0-spi42-iar+)))
         (list 3 0
               +iar-sgi3+ +iar-sgi3+ +iar-sgi3+
               1 +iar-sgi4+
               1 +spi-44+
               0 +spi-42-bit+ 1 +spi-42+))

  (check "Stage 3: 4-core CNTV PPI 27 and atomic barrier sum == 32"
         (list (r32 (+ +shared-pa+ +off-timers-armed+))
               (r32 (+ +shared-pa+ +off-c0-cntv-cnt+))
               (r32 (+ +shared-pa+ +off-c1-cntv-cnt+))
               (r32 (+ +shared-pa+ +off-c2-cntv-cnt+))
               (r32 (+ +shared-pa+ +off-c3-cntv-cnt+))
               (r32 (+ +shared-pa+ +off-c0-cntv-iar+))
               (r32 (+ +shared-pa+ +off-c1-cntv-iar+))
               (r32 (+ +shared-pa+ +off-c2-cntv-iar+))
               (r32 (+ +shared-pa+ +off-c3-cntv-iar+))
               (r32 (+ +shared-pa+ +off-c0-irq-cnt+))
               (r32 (+ +shared-pa+ +off-c1-irq-cnt+))
               (r32 (+ +shared-pa+ +off-c2-irq-cnt+))
               (r32 (+ +shared-pa+ +off-c3-irq-cnt+))
               (r32 (+ +shared-pa+ +off-atomic-sum+))
               (r32 (+ +shared-pa+ +off-unexp-iar-cnt+))
               (r32 (+ +shared-pa+ +off-unexp-iar+)))
         (list 4 1 1 1 1
               +ppi-cntv+ +ppi-cntv+ +ppi-cntv+ +ppi-cntv+
               2 2 3 3
               32 0 0))

  (check "all 4 cores completed with zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-c0-done+))
               (r32 (+ +shared-pa+ +off-c1-done+))
               (r32 (+ +shared-pa+ +off-c2-done+))
               (r32 (+ +shared-pa+ +off-c3-done+))
               (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         (list +done-c0+ +done-c1+ +done-c2+ +done-c3+ 0 0))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-4core-milestone-slice210)
(format t "nx_ccplex_horizon_4core_milestone_slice210: all passed~%")
