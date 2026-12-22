;;;; ccplex_horizon_4core_tlbi_aside1is_cntv.lisp - Slice 209: Tegra X1 4-Core SMP
;;;;   Horizon OS Cross-Core TLBI ASIDE1IS 4-Core Shootdown, Per-Core TPIDR_EL1
;;;;   Kernel TLS, and 4-Core Simultaneous CNTV PPI 27 Scheduler Ticks.
;;;;   - All 4 CCPLEX cores (0..3) boot Secure EL3 (SecMon) at TZRAM:
;;;;     - C0 #x7C010000, C1 #x7C010400, C2 #x7C010800, C3 #x7C010C00
;;;;     - Core 0 configures GICD_IGROUPR0/1 = #xFFFFFFFF and GICD_CTLR = 3;
;;;;       all 4 cores configure banked GICD_IGROUPR0, GICC_PMR = #xFF,
;;;;       GICC_CTLR = 3, install VBAR_EL3, and ERET to NS EL1h.
;;;;   - NS EL1h:
;;;;     - 4 KiB split MMU (T0SZ=25, T1SZ=25, AS=1, TTBR0_EL1 ASID=#x0209)
;;;;       with collision-free 64-entry TLB slots ((va >> 12) & #x3F):
;;;;       #x00 (target nG=1), #x01 (global nG=0), #x04 (L3 table rewritten in
;;;;       place), #x10 (boot/high code), #x14 (VBAR_EL1 + IRQ handler at +0x800),
;;;;       #x16..#x19 (C0..C3 SP_EL1), #x20 (shared RAM), #x21 (GICD), #x22 (GICC).
;;;;     - VBAR_EL1 +0x280 is a 1-instruction relative branch stub to +0x800.
;;;;   - Part 1 (Per-Core TPIDR_EL1 Kernel TLS):
;;;;     Each core c sets TPIDR_EL1 = #xC0000209 + c, reads it back, and stores
;;;;     it to its per-core slot in shared RAM.
;;;;   - Part 2 (4-Core Simultaneous TLBI ASIDE1IS Broadcast Shootdown):
;;;;     Cores 1, 2, 3 warm their TLBs by reading nG=1 VA #x00400000 (#x11110209)
;;;;     and global nG=0 VA #x00401000 (#x610B0209), then signal ready. Core 0
;;;;     remaps L3[0] to #x22220209 and L3[1] to #xDEAD0209 in place without
;;;;     writing TTBR0_EL1, runs DSB ISHST + TLBI ASIDE1IS (#x0209) + DSB ISH +
;;;;     ISB, and signals shootdown_done=1 + SEV. Cores 1, 2, 3 re-read both VAs:
;;;;     all three must see #x22220209 and cached global #x610B0209.
;;;;   - Part 3 (4-Core Simultaneous CNTV PPI 27 Scheduler Ticks):
;;;;     All 4 cores enable banked GICD_ISENABLER0 bit 27, arm CNTV_TVAL_EL0 = 40,
;;;;     CNTV_CTL_EL0 = 1, unmask IRQ, and signal timers_armed (count == 4).
;;;;     Driver calls (soc-advance 10) -> all 4 cores take live CNTV PPI 27
;;;;     (GICC_IAR == 27), disable CNTV_CTL_EL0, write GICC_EOIR, and complete.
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
(defconstant +el1-c1-boot+    #x80010080)
(defconstant +el1-c2-boot+    #x80010100)
(defconstant +el1-c3-boot+    #x80010180)
(defconstant +el1-c0-high+    #x80010200)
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

;; Target and global data physical pages for Part 2
(defconstant +pa-target+      #x80240000)
(defconstant +pa-global+      #x80241000)
(defconstant +pa-target-new+  #x80242000)
(defconstant +pa-decoy+       #x80243000)

;; Virtual addresses (unique (va >> 12) & #x3F slots:
;;   #x00, #x01, #x04, #x10, #x14, #x16..#x19, #x20, #x21, #x22)
(defconstant +va-target+      #x00400000)
(defconstant +va-global+      #x00401000)
(defconstant +va-el1-c0-high+ #xFFFFFFFF80010200)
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

;; 16-bit ASID #x0209 in TTBR0_EL1[63:48] with TCR_EL1.AS=1
(defconstant +asid+           #x0209)
(defconstant +ttbr0-a+        (logior (ash +asid+ 48) +pt0-l1+))

;; System register constants
(defconstant +cntfrq-19m2+    19200000)
(defconstant +tcr-val+        #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1
(defconstant +mair-val+       #x00000000000000FF) ; AttrIndx0 = Normal WB, AttrIndx1 = Device-nGnRnE
(defconstant +sctlr-on+       #x00001005)         ; M=1, C=1, I=1
(defconstant +scr-el3-ns+     #x00000501)         ; NS=1, SMD=1, RW=1
(defconstant +hcr-el2-rw+     #x80000000)         ; RW=1

;; Payloads, PPI ID, and completion markers
(defconstant +tpidr-base+     #xC0000209)
(defconstant +val-old+        #x11110209)
(defconstant +val-new+        #x22220209)
(defconstant +val-global+     #x610B0209)
(defconstant +val-decoy+      #xDEAD0209)
(defconstant +ppi-cntv+       27)
(defconstant +ppi-cntv-bit+   #x08000000)
(defconstant +cntv-tval+      40)
(defconstant +done-c0+        #xCAFE2090)
(defconstant +done-c1+        #xCAFE2091)
(defconstant +done-c2+        #xCAFE2092)
(defconstant +done-c3+        #xCAFE2093)

;; Shared RAM offsets at +shared-pa+ / +va-shared+ (40 words = #xA0 bytes)
(defconstant +off-c0-done+      #x00)
(defconstant +off-c1-done+      #x04)
(defconstant +off-c2-done+      #x08)
(defconstant +off-c3-done+      #x0C)
(defconstant +off-fault-cnt+    #x10)
(defconstant +off-fault-esr+    #x14)
(defconstant +off-warm-cnt+     #x18)
(defconstant +off-sd-done+      #x1C)
(defconstant +off-timers-armed+ #x20)
(defconstant +off-c0-tpidr+     #x24)
(defconstant +off-c1-tpidr+     #x28)
(defconstant +off-c2-tpidr+     #x2C)
(defconstant +off-c3-tpidr+     #x30)
(defconstant +off-c1-warm-ng+   #x34)
(defconstant +off-c2-warm-ng+   #x38)
(defconstant +off-c3-warm-ng+   #x3C)
(defconstant +off-c1-warm-g+    #x40)
(defconstant +off-c2-warm-g+    #x44)
(defconstant +off-c3-warm-g+    #x48)
(defconstant +off-c1-after-ng+  #x4C)
(defconstant +off-c2-after-ng+  #x50)
(defconstant +off-c3-after-ng+  #x54)
(defconstant +off-c1-after-g+   #x58)
(defconstant +off-c2-after-g+   #x5C)
(defconstant +off-c3-after-g+   #x60)
(defconstant +off-c0-irq-cnt+   #x64)
(defconstant +off-c1-irq-cnt+   #x68)
(defconstant +off-c2-irq-cnt+   #x6C)
(defconstant +off-c3-irq-cnt+   #x70)
(defconstant +off-c0-cntv-iar+  #x74)
(defconstant +off-c1-cntv-iar+  #x78)
(defconstant +off-c2-cntv-iar+  #x7C)
(defconstant +off-c3-cntv-iar+  #x80)
(defconstant +off-c0-cntv-cnt+  #x84)
(defconstant +off-c1-cntv-cnt+  #x88)
(defconstant +off-c2-cntv-cnt+  #x8C)
(defconstant +off-c3-cntv-cnt+  #x90)
(defconstant +off-unexp-iar+    #x94)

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

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (declare (type u32 addr-reg val-reg status-reg))
  (let ((lbl *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-addw-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- lbl *emit-pc*) -2)))))

(defun patch-b (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b (ash (- target-pa branch-pa) -2))))

(defun patch-b-eq (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-eq (ash (- target-pa branch-pa) -2))))

;; Build shared 4 KiB-granule Stage-1 translation tables (16-bit ASID=#x0209 + kernel TTBR1)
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

;; NS EL1h boot stub (identity PA/VA): enable split MMU with AS=1, ASID=#x0209, jump high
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
  (let (br-c1 br-c2 br-c3 br-e0 br-e1 br-e2 lbl-c1 lbl-c2 lbl-c3 lbl-ok lbl-eoir)
    (emit-at +el1-irq-pa+)
    (emit-imm64 14 +va-shared+)
    (emit-imm64 15 +va-gicc+)
    (emit (a64-ldrw 11 15 #x00C))       ; w11 = GICC_IAR
    (emit (a64-mrs-mpidr-el1 13))
    (emit (a64-and-w-3 13 13))          ; w13 = Aff0 (0..3)
    (emit (a64-cmp-w-imm 11 +ppi-cntv+))
    (setq lbl-ok *emit-pc*)
    ;; If IAR != 27, record unexpected IAR and still EOIR
    (let ((br-ok *emit-pc*))
      (emit 0)
      (emit (a64-strw 11 14 +off-unexp-iar+))
      (setq lbl-ok *emit-pc*)
      (patch-b-eq br-ok lbl-ok))
    (emit (a64-cmp-w-imm 13 1))
    (setq br-c1 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 13 2))
    (setq br-c2 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 13 3))
    (setq br-c3 *emit-pc*) (emit 0)

    ;; Core 0
    (emit (a64-ldrw 10 14 +off-c0-irq-cnt+))
    (emit (a64-addw-imm 10 10 1))
    (emit (a64-strw 10 14 +off-c0-irq-cnt+))
    (emit (a64-strw 11 14 +off-c0-cntv-iar+))
    (emit (a64-ldrw 10 14 +off-c0-cntv-cnt+))
    (emit (a64-addw-imm 10 10 1))
    (emit (a64-strw 10 14 +off-c0-cntv-cnt+))
    (setq br-e0 *emit-pc*) (emit 0)

    ;; Core 1
    (setq lbl-c1 *emit-pc*)
    (emit (a64-ldrw 10 14 +off-c1-irq-cnt+))
    (emit (a64-addw-imm 10 10 1))
    (emit (a64-strw 10 14 +off-c1-irq-cnt+))
    (emit (a64-strw 11 14 +off-c1-cntv-iar+))
    (emit (a64-ldrw 10 14 +off-c1-cntv-cnt+))
    (emit (a64-addw-imm 10 10 1))
    (emit (a64-strw 10 14 +off-c1-cntv-cnt+))
    (setq br-e1 *emit-pc*) (emit 0)

    ;; Core 2
    (setq lbl-c2 *emit-pc*)
    (emit (a64-ldrw 10 14 +off-c2-irq-cnt+))
    (emit (a64-addw-imm 10 10 1))
    (emit (a64-strw 10 14 +off-c2-irq-cnt+))
    (emit (a64-strw 11 14 +off-c2-cntv-iar+))
    (emit (a64-ldrw 10 14 +off-c2-cntv-cnt+))
    (emit (a64-addw-imm 10 10 1))
    (emit (a64-strw 10 14 +off-c2-cntv-cnt+))
    (setq br-e2 *emit-pc*) (emit 0)

    ;; Core 3
    (setq lbl-c3 *emit-pc*)
    (emit (a64-ldrw 10 14 +off-c3-irq-cnt+))
    (emit (a64-addw-imm 10 10 1))
    (emit (a64-strw 10 14 +off-c3-irq-cnt+))
    (emit (a64-strw 11 14 +off-c3-cntv-iar+))
    (emit (a64-ldrw 10 14 +off-c3-cntv-cnt+))
    (emit (a64-addw-imm 10 10 1))
    (emit (a64-strw 10 14 +off-c3-cntv-cnt+))

    ;; Disable CNTV_CTL_EL0, write GICC_EOIR, ERET
    (setq lbl-eoir *emit-pc*)
    (emit (a64-msr-cntv-ctl-el0 31))
    (emit (a64-strw 11 15 #x010))       ; GICC_EOIR = IAR
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    (patch-b-eq br-c1 lbl-c1)
    (patch-b-eq br-c2 lbl-c2)
    (patch-b-eq br-c3 lbl-c3)
    (patch-b br-e0 lbl-eoir)
    (patch-b br-e1 lbl-eoir)
    (patch-b br-e2 lbl-eoir)))

;; Common EL1h prologue: SP_EL1, VBAR_EL1, x20 = +va-shared+, TPIDR_EL1 = #xC0000209 + core
(defun emit-core-prologue (sp-va tpidr-val tpidr-off)
  (declare (type u64 sp-va) (type u32 tpidr-val tpidr-off))
  (emit-imm64 0 sp-va)
  (emit (a64-mov-sp 0))
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit-imm64 20 +va-shared+)
  (emit-imm32 1 tpidr-val)
  (emit (a64-msr-tpidr-el1 1))
  (emit (a64-mrs-tpidr-el1 2))
  (emit (a64-strw 2 20 tpidr-off)))

;; Common Part 3: enable banked PPI 27, arm CNTV_TVAL_EL0=40, unmask IRQ, wait for tick
(defun emit-cntv-arm-and-finish (cntv-cnt-off done-off done-val)
  (declare (type u32 cntv-cnt-off done-off done-val))
  (emit-imm64 8 +va-gicd+)
  (emit-imm32 9 +ppi-cntv-bit+)
  (emit (a64-strw 9 8 #x100))           ; GICD_ISENABLER0 = bit 27 (banked)
  (emit-imm32 9 +cntv-tval+)
  (emit (a64-msr-cntv-tval-el0 9))
  (emit-imm32 9 1)
  (emit (a64-msr-cntv-ctl-el0 9))
  (emit +insn-isb+)
  (emit +insn-daifclr-irq+)
  (emit-imm64 8 (+ +va-shared+ +off-timers-armed+))
  (emit-atomic-inc 8 9 7)
  (emit-wait-eq 20 cntv-cnt-off 1)
  (emit-imm32 9 done-val)
  (emit (a64-strw 9 20 done-off))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

;; Core 0 NS EL1h: TPIDR_EL1, wait warm_cnt==3, remap L3, TLBI ASIDE1IS, SEV, CNTV
(defun emit-el1-core0 ()
  (emit-at +el1-c0-high+)
  (emit-core-prologue +va-sp-el1-c0+ +tpidr-base+ +off-c0-tpidr+)
  (emit-wait-eq 20 +off-warm-cnt+ 3)
  ;; Rewrite L3[0] (nG=1 -> +pa-target-new+) and L3[1] (nG=0 -> +pa-decoy+) in place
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
  (emit-cntv-arm-and-finish +off-c0-cntv-cnt+ +off-c0-done+ +done-c0+))

;; Secondary Core (1..3) NS EL1h: TPIDR_EL1, warm TLB, wait shootdown, re-read, CNTV
(defun emit-el1-secondary (high-pa sp-va core-id tpidr-off warm-ng-off warm-g-off
                           after-ng-off after-g-off cntv-cnt-off done-off done-val)
  (declare (type u64 high-pa sp-va)
           (type u32 core-id tpidr-off warm-ng-off warm-g-off
                 after-ng-off after-g-off cntv-cnt-off done-off done-val))
  (emit-at high-pa)
  (emit-core-prologue sp-va (+ +tpidr-base+ core-id) tpidr-off)
  (emit-imm64 21 +va-target+)
  (emit-imm64 22 +va-global+)
  ;; Warm TLB on both VAs
  (emit (a64-ldrw 1 21 0))
  (emit (a64-strw 1 20 warm-ng-off))
  (emit (a64-ldrw 1 22 0))
  (emit (a64-strw 1 20 warm-g-off))
  (emit +insn-dsb-ish+)
  ;; Signal warm ready
  (emit-imm64 8 (+ +va-shared+ +off-warm-cnt+))
  (emit-atomic-inc 8 9 7)
  ;; Wait for Core 0 TLBI ASIDE1IS shootdown
  (emit-wait-eq 20 +off-sd-done+ 1)
  (emit +insn-isb+)
  ;; Re-read both VAs after broadcast invalidation
  (emit (a64-ldrw 1 21 0))
  (emit (a64-strw 1 20 after-ng-off))
  (emit (a64-ldrw 1 22 0))
  (emit (a64-strw 1 20 after-g-off))
  ;; Part 3: arm CNTV PPI 27 and finish
  (emit-cntv-arm-and-finish cntv-cnt-off done-off done-val))

(defun release-secondary (entry-pa pmc-part core-idx)
  (declare (type u64 entry-pa) (type u32 pmc-part core-idx))
  (w32 (+ +sb+ #x230) entry-pa)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +pmc+ #x30) (logior #x100 pmc-part))
  (w32 (+ +car+ #x454) (logior (ash 1 core-idx) (ash 1 (+ 16 core-idx)) (ash 1 29)))
  (ccplex-step))

(defun test-horizon-4core-tlbi-aside1is-cntv ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (w32 +sysctr+ 1)

  (dotimes (i 40)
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
  (emit-el1-secondary +el1-c1-high+ +va-sp-el1-c1+ 1 +off-c1-tpidr+
                      +off-c1-warm-ng+ +off-c1-warm-g+
                      +off-c1-after-ng+ +off-c1-after-g+
                      +off-c1-cntv-cnt+ +off-c1-done+ +done-c1+)
  (emit-el1-secondary +el1-c2-high+ +va-sp-el1-c2+ 2 +off-c2-tpidr+
                      +off-c2-warm-ng+ +off-c2-warm-g+
                      +off-c2-after-ng+ +off-c2-after-g+
                      +off-c2-cntv-cnt+ +off-c2-done+ +done-c2+)
  (emit-el1-secondary +el1-c3-high+ +va-sp-el1-c3+ 3 +off-c3-tpidr+
                      +off-c3-warm-ng+ +off-c3-warm-g+
                      +off-c3-after-ng+ +off-c3-after-g+
                      +off-c3-cntv-cnt+ +off-c3-done+ +done-c3+)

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

  ;; Run until all 4 cores finish Parts 1 & 2 and arm CNTV timers
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 10000)
                     (/= (r32 (+ +shared-pa+ +off-timers-armed+)) 4))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  ;; Advance SYSCTR by 10 us (192 ticks >= 40) so all 4 CNTV PPI 27 fire together
  (soc-advance 10)

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 6000)
                     (or (/= (r32 (+ +shared-pa+ +off-c0-done+)) +done-c0+)
                         (/= (r32 (+ +shared-pa+ +off-c1-done+)) +done-c1+)
                         (/= (r32 (+ +shared-pa+ +off-c2-done+)) +done-c2+)
                         (/= (r32 (+ +shared-pa+ +off-c3-done+)) +done-c3+)))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  (check "Part 1: per-core TPIDR_EL1 kernel TLS values"
         (list (r32 (+ +shared-pa+ +off-c0-tpidr+))
               (r32 (+ +shared-pa+ +off-c1-tpidr+))
               (r32 (+ +shared-pa+ +off-c2-tpidr+))
               (r32 (+ +shared-pa+ +off-c3-tpidr+)))
         (list +tpidr-base+ (+ +tpidr-base+ 1) (+ +tpidr-base+ 2) (+ +tpidr-base+ 3)))

  (check "Part 2: 4-core TLBI ASIDE1IS shootdown and global nG=0 preservation"
         (list (r32 (+ +shared-pa+ +off-warm-cnt+))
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
         (list 3 1
               +val-old+ +val-old+ +val-old+
               +val-global+ +val-global+ +val-global+
               +val-new+ +val-new+ +val-new+
               +val-global+ +val-global+ +val-global+))

  (check "Part 3: 4-core simultaneous CNTV PPI 27 scheduler ticks"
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
               (r32 (+ +shared-pa+ +off-unexp-iar+)))
         (list 4 1 1 1 1
               +ppi-cntv+ +ppi-cntv+ +ppi-cntv+ +ppi-cntv+
               1 1 1 1 0))

  (check "all 4 cores completed with zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-c0-done+))
               (r32 (+ +shared-pa+ +off-c1-done+))
               (r32 (+ +shared-pa+ +off-c2-done+))
               (r32 (+ +shared-pa+ +off-c3-done+))
               (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         (list +done-c0+ +done-c1+ +done-c2+ +done-c3+ 0 0))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-4core-tlbi-aside1is-cntv)
(format t "nx_ccplex_horizon_4core_tlbi_aside1is_cntv: all passed~%")
