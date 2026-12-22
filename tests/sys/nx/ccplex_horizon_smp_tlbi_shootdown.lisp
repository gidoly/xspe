;;;; ccplex_horizon_smp_tlbi_shootdown.lisp - Slice 193: Horizon Kernel
;;;;   Live Dual-Core SMP Cross-Core TLBI VAE1IS Shootdown,
;;;;   LDAXR/STLXR Spinlock, Atomic Contention Counter, and GICv2 SGI Wakeup.
;;;;   - Core 0 & Core 1 boot in Secure EL3 (SecMon) at TZRAM:
;;;;     - Core 0 at +tzram-c0+ (#x7C010000), Core 1 at +tzram-c1+ (#x7C010400)
;;;;     - Both set CNTFRQ_EL0=19200000, HCR_EL2.RW=1 (#x80000000),
;;;;       SCR_EL3=#x501, configure GICv2 Group 1 banked registers
;;;;       (GICD_IGROUPR0=#xFFFFFFFF, GICD_CTLR=#x3, GICC_PMR=#xFF,
;;;;       GICC_CTLR=#x3), install VBAR_EL3, and ERET to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enable 4 KiB-granule split MMU (T0SZ=25, T1SZ=25, AS=0, ASID=1)
;;;;       with collision-free 64-entry TLB slots ((va >> 12) & #x3F):
;;;;       - EL0 slots: 0 (target VA #x00400000), 1 (C0 code), 2 (C1 code),
;;;;         3 (C0 stack), 4 (C1 stack), 5 (shared RAM alias)
;;;;       - EL1 slots: #x06 (+pt0-l3-lo+), #x10 (boot/high code),
;;;;         #x14 (VBAR_EL1 + handlers at +0x800/+0xA00), #x17 (C0 SP_EL1),
;;;;         #x18 (C1 SP_EL1), #x20 (shared RAM), #x21 (GICD), #x22 (GICC)
;;;;     - Vector slots (+0x280, +0x400, +0x480) are tiny branch stubs (<= 5
;;;;       instructions); full SVC and IRQ handlers live at +vbar-el1-pa+ + #x800
;;;;       and +vbar-el1-pa+ + #xA00 so no slot ever overflows 128 bytes.
;;;;     - Both cores enable banked SGI #2 in GICD_ISENABLER0, set GICC_PMR=#xFF
;;;;       and GICC_CTLR=3, then ERET to EL0t with IRQ unmasked.
;;;;   - Core 1 EL0t:
;;;;     1. Reads VA #x00400000 (+page-old+, #x11110193) to warm local TLB.
;;;;     2. Signals ready using STLR.
;;;;     3. Waits for Core 0's GICv2 SGI #2 IRQ (GICC_IAR == 2, GICC_EOIR).
;;;;     4. Re-reads VA #x00400000 — must observe #x22220193 (+page-new+), NOT
;;;;        stale #x11110193 from Core 1's TLB.
;;;;     5. Performs 16 LDAXR/STLXR increments on shared atomic counter, done.
;;;;   - Core 0 EL0t:
;;;;     1. Waits for Core 1's ready flag.
;;;;     2. Issues SVC #x04 -> EL1h acquires LDAXR/STLXR spinlock, updates
;;;;        L3[0] PTE for VA #x00400000 to +page-new+ (#x22220193), executes
;;;;        DSB ISHST + TLBI VAE1IS + DSB ISH + ISB, releases spinlock with
;;;;        STLR, sends GICv2 SGI #2 to Core 1 via GICD_SGIR, and ERETs.
;;;;     3. Performs 16 LDAXR/STLXR increments on shared atomic counter, done.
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

;; TZRAM layout (keep +tzram-c1+ well clear of Core 0 EL3 entry)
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
;; Full handlers well past the 16 x 128B vector table (+0x800 and +0xA00)
(defconstant +el1-svc-pa+     (+ +vbar-el1-pa+ #x800))
(defconstant +el1-irq-pa+     (+ +vbar-el1-pa+ #xA00))
(defconstant +sp-el1-c0-pa+   #x80017800)
(defconstant +sp-el1-c1-pa+   #x80018800)
(defconstant +shared-pa+      #x80020000)

;; Backing physical pages for target VA and EL0 code/stacks
(defconstant +page-old+       #x80030000)
(defconstant +el0-c0-code-pa+ #x80031000)
(defconstant +el0-c1-code-pa+ #x80032000)
(defconstant +el0-c0-stk-pa+  #x80033000)
(defconstant +el0-c1-stk-pa+  #x80034000)
(defconstant +page-new+       #x80035000)

;; 4 KiB-granule Stage-1 page tables (+pt0-l3-lo+ at #x80046000 -> TLB slot #x06)
(defconstant +pt0-l1+         #x80040000)
(defconstant +pt0-l2-lo+      #x80041000)
(defconstant +pt0-l2-id+      #x80043000)
(defconstant +pt0-l3-id+      #x80044000)
(defconstant +pt0-l3-lo+      #x80046000)
(defconstant +pt1-l1+         #x80048000)
(defconstant +pt1-l2+         #x80049000)
(defconstant +pt1-l3+         #x8004A000)

;; Virtual addresses (unique (va >> 12) & #x3F slots across EL0 & EL1)
;; EL1 slots: #x06, #x10, #x14, #x17, #x18, #x20, #x21, #x22
(defconstant +va-el1-c0-high+ #xFFFFFFFF80010800)
(defconstant +va-el1-c1-high+ #xFFFFFFFF80010A00)
(defconstant +va-vbar-el1+    #xFFFFFFFF80014000)
(defconstant +va-el1-svc+     (+ +va-vbar-el1+ #x800))
(defconstant +va-el1-irq+     (+ +va-vbar-el1+ #xA00))
(defconstant +va-sp-el1-c0+   #xFFFFFFFF80017800)
(defconstant +va-sp-el1-c1+   #xFFFFFFFF80018800)
(defconstant +va-shared+      #xFFFFFFFF80020000)
(defconstant +va-gicd+        #xFFFFFFFF80021000)
(defconstant +va-gicc+        #xFFFFFFFF80022000)
(defconstant +va-pt0-l3-lo+   #xFFFFFFFF80046000)

;; EL0 slots: 0, 1, 2, 3, 4, 5
(defconstant +va-target+      #x0000000000400000)
(defconstant +va-el0-c0-code+ #x0000000000401000)
(defconstant +va-el0-c1-code+ #x0000000000402000)
(defconstant +va-el0-c0-sp+   #x0000000000403F00)
(defconstant +va-el0-c1-sp+   #x0000000000404F00)
(defconstant +va-el0-shared+  #x0000000000405000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+      #x003)
(defconstant +pte-el1-rw+     #x703) ; AttrIndx=0 Normal WB, AP=00, nG=0
(defconstant +pte-el1-ro+     #x783) ; AttrIndx=0 Normal WB, AP=10, nG=0
(defconstant +pte-el1-dev+    #x707) ; AttrIndx=1 Device-nGnRnE, AP=00, nG=0
(defconstant +pte-el0-rw-ng+  #xF43) ; AttrIndx=0 Normal WB, AP=01, nG=1

;; Shared ASID-tagged TTBR0_EL1 (8-bit ASID=1 in [55:48] with TCR_EL1.AS=0)
(defconstant +asid-a+         1)
(defconstant +ttbr0-a+        #x0001000080040000)

;; System register constants
(defconstant +cntfrq-19m2+    19200000)
(defconstant +tcr-val+        #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=0
(defconstant +mair-val+       #x00000000000000FF) ; AttrIndx0 = Normal WB, AttrIndx1 = Device-nGnRnE
(defconstant +sctlr-on+       #x00001005)         ; M=1, C=1, I=1
(defconstant +scr-el3-ns+     #x00000501)         ; NS=1, HCE=1, RW=1
(defconstant +hcr-el2-rw+     #x80000000)         ; RW=1

;; GICv2 interrupt IDs and test constants
(defconstant +sgi-2+          2)
(defconstant +val-old+        #x11110193)
(defconstant +val-new+        #x22220193)
(defconstant +atomic-iters+   16)
(defconstant +done-c0+        #xCAFE1930)
(defconstant +done-c1+        #xCAFE1931)

;; Shared RAM offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-c0-done+    #x00)
(defconstant +off-c1-done+    #x04)
(defconstant +off-fault-cnt+  #x08)
(defconstant +off-fault-esr+  #x0C)
(defconstant +off-c1-ready+   #x10)
(defconstant +off-c1-warm+    #x14)
(defconstant +off-c1-after+   #x18)
(defconstant +off-spinlock+   #x1C)
(defconstant +off-c0-svc4+    #x20)
(defconstant +off-c1-sgi2+    #x24)
(defconstant +off-sgi2-iar+   #x28)
(defconstant +off-atomic-cnt+ #x2C)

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
(defun a64-and-w-3ff (rd rn)
  (declare (type u32 rd rn))
  (logior #x12002400 (ash rn 5) rd))
(defun a64-and-w-ffff (rd rn)
  (declare (type u32 rd rn))
  (logior #x12003C00 (ash rn 5) rd))
(defun a64-lsr-w-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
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
(defun a64-cbz-w (rt off-words)
  (declare (type u32 rt) (type integer off-words))
  (logior #x34000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-cbnz-w (rt off-words)
  (declare (type u32 rt) (type integer off-words))
  (logior #x35000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-svc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)
  (declare (type u32 rt rn))
  (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)
  (declare (type u32 rs rt rn))
  (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-stlr-w (rt rn)
  (declare (type u32 rt rn))
  (logior #x889FFC00 (ash rn 5) rt))
(defun a64-msr-cntfrq-el0 (rt) (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-sp-el0 (rt)     (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-vbar-el3 (rt)   (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-vbar-el1 (rt)   (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-scr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-hcr-el2 (rt)    (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-spsr-el3 (rt)   (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-spsr-el1 (rt)   (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)    (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)   (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)  (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)  (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)    (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)  (declare (type u32 rt)) (logior #xD5181000 rt))
;; TLBI VAE1IS: op0=1 op1=0 CRn=8 CRm=3 op2=1
(defun a64-tlbi-vae1is (rt)    (declare (type u32 rt)) (logior #xD5088320 rt))

(defconstant +insn-dsb-ishst+ #xD5033A9F)
(defconstant +insn-dsb-ish+   #xD5033B9F)
(defconstant +insn-isb+       #xD5033FDF)
(defconstant +insn-eret+      #xD69F03E0)
(defconstant +insn-wfi+       #xD503207F)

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

(defun patch-b-ne (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-ne (ash (- target-pa branch-pa) -2))))

;; Build shared 4 KiB-granule Stage-1 translation tables (ASID=1 + kernel TTBR1)
(defun build-page-tables ()
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt0-l1+    (* i 8)) 0)
    (w64 (+ +pt0-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0-l3-id+ (* i 8)) 0)
    (w64 (+ +pt1-l1+    (* i 8)) 0)
    (w64 (+ +pt1-l2+    (* i 8)) 0)
    (w64 (+ +pt1-l3+    (* i 8)) 0))
  ;; Shared TTBR0_EL1 (ASID=1, nG=1): target page + EL0 code/stacks/shared (slots 0..5)
  (w64 (+ +pt0-l1+    (* 0 8)) (logior +pt0-l2-lo+    +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8)) (logior +pt0-l3-lo+    +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 0 8)) (logior +page-old+       +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 1 8)) (logior +el0-c0-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 2 8)) (logior +el0-c1-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 3 8)) (logior +el0-c0-stk-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8)) (logior +el0-c1-stk-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8)) (logior +shared-pa+      +pte-el0-rw-ng+))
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
  (w64 (+ +pt1-l3+ (* #x22 8))  (logior +gicc+        +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x46 8))  (logior +pt0-l3-lo+   +pte-el1-rw+)))

;; Secure EL3 (SecMon) entry: set timers, HCR_EL2.RW=1, SCR_EL3, GICv2 Group 1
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
  ;; Configure banked GICv2 Group 1 Non-Secure on each core
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))           ; GICD_IGROUPR0 = #xFFFFFFFF (banked)
  (when is-core0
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

;; NS EL1h vector table: tiny stubs (<= 5 insns) branching to +0x800/+0xA00
(defun emit-el1-vectors ()
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (cond ((= slot 8)                   ; +0x400: Lower EL AArch64 Sync (SVC)
           (emit-imm64 10 +va-el1-svc+)
           (emit (a64-br 10)))
          ((or (= slot 5) (= slot 9))   ; +0x280 / +0x480: IRQ
           (emit-imm64 10 +va-el1-irq+)
           (emit (a64-br 10)))
          (t
           (emit-imm64 10 +va-shared+)
           (emit (a64-ldrw 11 10 +off-fault-cnt+))
           (emit (a64-addw-imm 11 11 1))
           (emit (a64-strw 11 10 +off-fault-cnt+))
           (emit (a64-mrs-esr-el1 11))
           (emit (a64-strw 11 10 +off-fault-esr+))
           (emit +insn-dsb-ish+)
           (emit +insn-wfi+)))))

;; Shared EL1 high-half setup -> enable banked SGI #2 -> ERET to EL0t
(defun emit-el1-core-to-el0 (pa sp-el1-va sp-el0-va el0-entry-va)
  (declare (type u64 pa sp-el1-va sp-el0-va el0-entry-va))
  (emit-at pa)
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit-imm64 0 sp-el1-va)
  (emit (a64-mov-sp 0))
  ;; Enable banked SGI #2 and ensure Group 1 Non-Secure on this core
  (emit-imm64 8 +va-gicd+)
  (emit-imm32 9 (ash 1 +sgi-2+))
  (emit (a64-strw 9 8 #x100))           ; GICD_ISENABLER0
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm64 8 +va-gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))           ; GICC_PMR = #xFF
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))           ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Drop to EL0t with IRQ unmasked (SPSR_EL1 = 0)
  (emit-imm64 0 sp-el0-va)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 0)
  (emit (a64-msr-spsr-el1 0))
  (emit-imm64 0 el0-entry-va)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit +insn-eret+))

;; Full EL1 SVC handler at +vbar-el1-pa+ + #x800 (clobbers only x10..x15)
;; Handles SVC #x04: spinlock -> remap L3[0] -> DSB ISHST -> TLBI VAE1IS ->
;;                   DSB ISH -> ISB -> STLR unlock -> send GICv2 SGI #2
(defun emit-el1-svc-handler ()
  (let (br-bad-ec br-svc4 lbl-fault lbl-svc4 lbl-lock)
    (emit-at +el1-svc-pa+)
    (emit-imm64 14 +va-shared+)
    (emit-imm64 15 +va-gicd+)
    (emit (a64-mrs-esr-el1 11))
    (emit (a64-lsr-w-26 12 11))
    (emit (a64-cmp-w-imm 12 #x15))      ; EC = SVC from AArch64
    (setq br-bad-ec *emit-pc*) (emit 0)
    (emit (a64-and-w-ffff 12 11))       ; w12 = ISS
    (emit (a64-cmp-w-imm 12 #x04))
    (setq br-svc4 *emit-pc*) (emit 0)
    ;; Unexpected exception/SVC -> record fault and park
    (setq lbl-fault *emit-pc*)
    (emit (a64-ldrw 12 14 +off-fault-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 14 +off-fault-cnt+))
    (emit (a64-strw 11 14 +off-fault-esr+))
    (emit +insn-dsb-ish+)
    (emit +insn-wfi+)
    ;; SVC #x04 (Core 0): acquire spinlock via LDAXR/STLXR
    (setq lbl-svc4 *emit-pc*)
    (emit-imm64 10 (+ +va-shared+ +off-spinlock+))
    (setq lbl-lock *emit-pc*)
    (emit (a64-ldaxr-w 11 10))
    (emit (a64-cbnz-w 11 (ash (- lbl-lock *emit-pc*) -2)))
    (emit-imm32 12 1)
    (emit (a64-stlxr-w 13 12 10))
    (emit (a64-cbnz-w 13 (ash (- lbl-lock *emit-pc*) -2)))
    ;; Remap L3[0] for VA #x00400000 from +page-old+ to +page-new+
    (emit-imm64 12 +va-pt0-l3-lo+)
    (emit-imm64 13 (logior +page-new+ +pte-el0-rw-ng+))
    (emit (a64-strx 13 12 0))
    (emit +insn-dsb-ishst+)
    ;; Broadcast TLBI VAE1IS for (ASID=1, VA=#x00400000) to Core 1
    (emit-imm64 13 (logior (ash +asid-a+ 48) (ash +va-target+ -12)))
    (emit (a64-tlbi-vae1is 13))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    ;; Release spinlock with STLR
    (emit-imm32 12 0)
    (emit (a64-stlr-w 12 10))
    ;; Record SVC #x04 handled
    (emit (a64-ldrw 12 14 +off-c0-svc4+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 14 +off-c0-svc4+))
    ;; Send GICv2 SGI #2 to Core 1 (TargetList = 1 << 1)
    (emit-imm32 13 (logior (ash 2 16) +sgi-2+))
    (emit (a64-strw 13 15 #xF00))       ; GICD_SGIR
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)
    (patch-b-ne br-bad-ec lbl-fault)
    (patch-b-eq br-svc4 lbl-svc4)))

;; Full EL1 IRQ handler at +vbar-el1-pa+ + #xA00 (clobbers only x10..x15)
(defun emit-el1-irq-handler ()
  (let (br-spurious br-not-sgi2 lbl-eoir lbl-done)
    (emit-at +el1-irq-pa+)
    (emit-imm64 10 +va-gicc+)
    (emit-imm64 14 +va-shared+)
    (emit (a64-ldrw 11 10 #x00C))       ; w11 = GICC_IAR
    (emit (a64-cmp-w-imm 11 1023))      ; spurious check: == 1023
    (setq br-spurious *emit-pc*) (emit 0)
    (emit (a64-and-w-3ff 12 11))        ; w12 = INTID (bits 9:0)
    (emit (a64-cmp-w-imm 12 +sgi-2+))
    (setq br-not-sgi2 *emit-pc*) (emit 0)
    ;; SGI #2 received on Core 1: record raw GICC_IAR (expect 2 from Core 0)
    (emit (a64-strw 11 14 +off-sgi2-iar+))
    (emit (a64-ldrw 13 14 +off-c1-sgi2+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 14 +off-c1-sgi2+))
    (setq lbl-eoir *emit-pc*)
    (emit (a64-strw 11 10 #x010))       ; GICC_EOIR
    (emit +insn-dsb-ish+)
    (setq lbl-done *emit-pc*)
    (emit +insn-eret+)
    (patch-b-eq br-spurious lbl-done)
    (patch-b-ne br-not-sgi2 lbl-eoir)))

;; Emit +atomic-iters+ LDAXR/STLXR increments on shared counter in EL0
;; Clobbers x1, x2, x4, x19
(defun emit-atomic-inc-loop ()
  (let (lbl-loop lbl-retry)
    (emit-imm64 19 (+ +va-el0-shared+ +off-atomic-cnt+))
    (emit-imm32 4 +atomic-iters+)
    (setq lbl-loop *emit-pc*)
    (setq lbl-retry *emit-pc*)
    (emit (a64-ldaxr-w 1 19))
    (emit (a64-addw-imm 1 1 1))
    (emit (a64-stlxr-w 2 1 19))
    (emit (a64-cbnz-w 2 (ash (- lbl-retry *emit-pc*) -2)))
    (emit (a64-subw-imm 4 4 1))
    (emit (a64-cbnz-w 4 (ash (- lbl-loop *emit-pc*) -2)))))

;; Core 0 EL0t: wait for Core 1 ready -> SVC #x04 -> atomic counter -> done
(defun emit-el0-c0 ()
  (emit-at +el0-c0-code-pa+)
  (emit-imm64 20 +va-el0-shared+)
  (emit-wait-eq 20 +off-c1-ready+ 1)
  (emit (a64-svc #x04))
  (emit-atomic-inc-loop)
  (emit-imm32 3 +done-c0+)
  (emit (a64-strw 3 20 +off-c0-done+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

;; Core 1 EL0t: warm TLB -> STLR ready -> wait SGI #2 -> re-read VA -> atomic -> done
(defun emit-el0-c1 ()
  (let (lbl-wait-sgi)
    (emit-at +el0-c1-code-pa+)
    (emit-imm64 20 +va-el0-shared+)
    (emit-imm64 21 +va-target+)
    ;; Warm Core 1 TLB with VA #x00400000 -> +page-old+ (#x11110193)
    (emit (a64-ldrw 1 21 0))
    (emit (a64-strw 1 20 +off-c1-warm+))
    ;; Signal ready using STLR
    (emit-imm64 19 (+ +va-el0-shared+ +off-c1-ready+))
    (emit-imm32 3 1)
    (emit (a64-stlr-w 3 19))
    ;; Spin (no WFI) until GICv2 SGI #2 IRQ handler increments +off-c1-sgi2+
    (setq lbl-wait-sgi *emit-pc*)
    (emit (a64-ldrw 9 20 +off-c1-sgi2+))
    (emit (a64-cbz-w 9 (ash (- lbl-wait-sgi *emit-pc*) -2)))
    ;; Re-read VA #x00400000: must see +page-new+ (#x22220193), NOT stale #x11110193
    (emit (a64-ldrw 1 21 0))
    (emit (a64-strw 1 20 +off-c1-after+))
    ;; Contended LDAXR/STLXR atomic counter increments
    (emit-atomic-inc-loop)
    (emit-imm32 3 +done-c1+)
    (emit (a64-strw 3 20 +off-c1-done+))
    (emit +insn-dsb-ish+)
    (emit (a64-b 0))))

(defun test-horizon-smp-tlbi-shootdown ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  ;; Clear shared mailbox and seed backing pages
  (dotimes (i 24)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (w32 +page-old+ +val-old+)
  (w32 +page-new+ +val-new+)

  (build-page-tables)
  (emit-el3-secmon +tzram-c0+ +sp-el3-c0+ +el1-c0-boot+ t)
  (emit-el3-secmon +tzram-c1+ +sp-el3-c1+ +el1-c1-boot+ nil)
  (emit-el1-boot +el1-c0-boot+ +va-el1-c0-high+)
  (emit-el1-boot +el1-c1-boot+ +va-el1-c1-high+)
  (emit-el1-vectors)
  (emit-el1-core-to-el0 +el1-c0-high+ +va-sp-el1-c0+ +va-el0-c0-sp+ +va-el0-c0-code+)
  (emit-el1-core-to-el0 +el1-c1-high+ +va-sp-el1-c1+ +va-el0-c1-sp+ +va-el0-c1-code+)
  (emit-el1-svc-handler)
  (emit-el1-irq-handler)
  (emit-el0-c0)
  (emit-el0-c1)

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

  (check "Core 1 warmed TLB with old page and signalled ready via STLR"
         (list (r32 (+ +shared-pa+ +off-c1-warm+))
               (r32 (+ +shared-pa+ +off-c1-ready+)))
         (list +val-old+ 1))

  (check "Core 0 SVC #x04 remapped page under spinlock and issued GICv2 SGI 2"
         (list (r32 (+ +shared-pa+ +off-c0-svc4+))
               (r32 (+ +shared-pa+ +off-spinlock+))
               (r32 (+ +shared-pa+ +off-c1-sgi2+))
               (r32 (+ +shared-pa+ +off-sgi2-iar+)))
         (list 1 0 1 2))

  (check "Core 1 observed new page after cross-core TLBI VAE1IS broadcast"
         (r32 (+ +shared-pa+ +off-c1-after+))
         +val-new+)

  (check "LDAXR/STLXR atomic counter matches both cores"
         (r32 (+ +shared-pa+ +off-atomic-cnt+))
         (* 2 +atomic-iters+))

  (check "both cores completed with zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-c0-done+))
               (r32 (+ +shared-pa+ +off-c1-done+))
               (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         (list +done-c0+ +done-c1+ 0 0))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-smp-tlbi-shootdown)
(format t "nx_ccplex_horizon_smp_tlbi_shootdown: all passed~%")
