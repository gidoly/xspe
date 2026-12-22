;;;; ccplex_horizon_4core_asid_broadcast.lisp - Slice 136: Horizon Kernel
;;;;   Live 4-Core SMP Per-Core Private ASID (1..4) Isolation + GICv2 SGI Broadcast.
;;;;   - All 4 CCPLEX cores (0..3) boot in Secure EL3 (SecMon) at TZRAM:
;;;;     - PMC partitions CE0/CE1/CE2/CE3 (0, 9, 10, 11) and CAR reset bits 0..3.
;;;;     - Each sets CNTFRQ_EL0=19200000, HCR_EL2.RW=1 (#x80000000),
;;;;       SCR_EL3=#x501, configures GICv2 Group 1 banked registers
;;;;       (GICD_IGROUPR0=#xFFFFFFFF, GICD_CTLR=#x3 on Core 0, GICC_PMR=#xFF,
;;;;       GICC_CTLR=#x3), installs VBAR_EL3, and ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enable 4 KiB-granule split MMU (T0SZ=25, T1SZ=25, AS=0) with
;;;;       collision-free 64-entry TLB slots ((va >> 12) & 0x3F):
;;;;       - EL0 slots: 1 (private per-core VA #x00401000, nG=1), 2 (C0 code),
;;;;         3 (C1..C3 code), 4 (per-core EL0 stack), 5 (shared EL0 mailbox).
;;;;       - EL1 slots: #x10 (boot/high/svc/irq), #x14 (VBAR_EL1),
;;;;         #x16..#x19 (C0..C3 SP_EL1), #x20 (shared RAM), #x21 (GICD),
;;;;         #x22 (GICC).
;;;;     - 4 distinct per-core TTBR0_EL1 L1..L3 page tables with ASID=1,2,3,4
;;;;       that all map the exact same user VA #x00401000 (nG=1) to 4 different
;;;;       physical pages seeded with #x10100000, #x20200000, #x30300000,
;;;;       #x40400000.
;;;;     - Drop all 4 cores to EL0t (SPSR_EL1=0, IRQ unmasked, distinct SP_EL0
;;;;       physical backing and TPIDRRO_EL0=0..3).
;;;;   - Per-core EL0 execution:
;;;;     1. Read private VA #x00401000, record seed, write back
;;;;        (seed | (core_id + 1)), and increment shared LDAXR/STLXR barrier.
;;;;     2. Cores 1..3 spin on their per-core SGI #3 counter (no WFI).
;;;;     3. Core 0 waits for barrier == 4, issues SVC #3 -> Core 0 EL1 sends
;;;;        GICv2 SGI #3 broadcast (TargetListFilter=01: (1 << 24) | 3) to
;;;;        Cores 1..3 and returns via ERET without unmasking IRQ in EL1.
;;;;     4. Cores 1..3 each receive SGI #3 in EL1 IRQ handler (spurious check
;;;;        CMP w11, #1023; B.EQ, EOIR with full w11), return to EL0, re-read
;;;;        private VA #x00401000, and mark done.
;;;;     5. Core 0 waits for all 3 secondary done flags, re-reads private VA
;;;;        #x00401000, and marks Core 0 done.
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

;; TZRAM layout (distinct EL3 entry & stack per core)
(defconstant +tzram-c0+       #x7C010000)
(defconstant +tzram-c1+       #x7C010400)
(defconstant +tzram-c2+       #x7C010800)
(defconstant +tzram-c3+       #x7C010C00)
(defconstant +vbar-el3+       #x7C011000)
(defconstant +sp-el3-c0+      #x7C013000)
(defconstant +sp-el3-c1+      #x7C014000)
(defconstant +sp-el3-c2+      #x7C015000)
(defconstant +sp-el3-c3+      #x7C016000)

;; Physical DRAM layout (all EL1 code shares 4 KiB page #x80010000, slot #x10)
(defconstant +el1-c0-boot+    #x80010000)
(defconstant +el1-c1-boot+    #x80010100)
(defconstant +el1-c2-boot+    #x80010200)
(defconstant +el1-c3-boot+    #x80010300)
(defconstant +el1-c0-high+    #x80010400)
(defconstant +el1-c1-high+    #x80010500)
(defconstant +el1-c2-high+    #x80010600)
(defconstant +el1-c3-high+    #x80010700)
(defconstant +el1-svc-pa+     #x80010800)
(defconstant +el1-irq-pa+     #x80010A00)
(defconstant +vbar-el1-pa+    #x80014000)
(defconstant +sp-el1-c0-pa+   #x80016800)
(defconstant +sp-el1-c1-pa+   #x80017800)
(defconstant +sp-el1-c2-pa+   #x80018800)
(defconstant +sp-el1-c3-pa+   #x80019800)
(defconstant +shared-pa+      #x80020000)

;; EL0 backing physical pages (4 distinct private data pages + code + 4 stacks)
(defconstant +priv-pa-c0+     #x80030000)
(defconstant +priv-pa-c1+     #x80031000)
(defconstant +priv-pa-c2+     #x80032000)
(defconstant +priv-pa-c3+     #x80033000)
(defconstant +el0-c0-code-pa+ #x80034000)
(defconstant +el0-sec-code-pa+ #x80035000)
(defconstant +el0-stk-c0-pa+  #x80036000)
(defconstant +el0-stk-c1-pa+  #x80037000)
(defconstant +el0-stk-c2-pa+  #x80038000)
(defconstant +el0-stk-c3-pa+  #x80039000)

;; Per-core TTBR0 base addresses (spaced by #x8000: L1, L2-lo, L3-lo, L2-id, L3-id)
(defconstant +pt0-c0-base+    #x80040000)
(defconstant +pt0-c1-base+    #x80048000)
(defconstant +pt0-c2-base+    #x80050000)
(defconstant +pt0-c3-base+    #x80058000)
(defconstant +pt0-off-l1+     #x0000)
(defconstant +pt0-off-l2-lo+  #x1000)
(defconstant +pt0-off-l3-lo+  #x2000)
(defconstant +pt0-off-l2-id+  #x3000)
(defconstant +pt0-off-l3-id+  #x4000)

;; Shared kernel TTBR1 page tables
(defconstant +pt1-l1+         #x80060000)
(defconstant +pt1-l2+         #x80061000)
(defconstant +pt1-l3+         #x80062000)

;; ASID-tagged TTBR0_EL1 values (ASID = 1, 2, 3, 4 in bits [55:48], AS=0)
(defconstant +ttbr0-c0+       #x0001000080040000)
(defconstant +ttbr0-c1+       #x0002000080048000)
(defconstant +ttbr0-c2+       #x0003000080050000)
(defconstant +ttbr0-c3+       #x0004000080058000)

;; Virtual addresses (unique (va >> 12) & 0x3F slots across EL0 & EL1)
;; EL1 slots: #x10, #x14, #x16, #x17, #x18, #x19, #x20, #x21, #x22
(defconstant +va-el1-c0-high+ #xFFFFFFFF80010400)
(defconstant +va-el1-c1-high+ #xFFFFFFFF80010500)
(defconstant +va-el1-c2-high+ #xFFFFFFFF80010600)
(defconstant +va-el1-c3-high+ #xFFFFFFFF80010700)
(defconstant +va-el1-svc+     #xFFFFFFFF80010800)
(defconstant +va-el1-irq+     #xFFFFFFFF80010A00)
(defconstant +va-vbar-el1+    #xFFFFFFFF80014000)
(defconstant +va-sp-el1-c0+   #xFFFFFFFF80016800)
(defconstant +va-sp-el1-c1+   #xFFFFFFFF80017800)
(defconstant +va-sp-el1-c2+   #xFFFFFFFF80018800)
(defconstant +va-sp-el1-c3+   #xFFFFFFFF80019800)
(defconstant +va-shared+      #xFFFFFFFF80020000)
(defconstant +va-gicd+        #xFFFFFFFF80021000)
(defconstant +va-gicc+        #xFFFFFFFF80022000)

;; EL0 slots: 1 (private VA, nG=1), 2 (C0 code), 3 (C1..C3 code), 4 (stack), 5 (shared)
(defconstant +va-el0-priv+    #x0000000000401000)
(defconstant +va-el0-c0-code+ #x0000000000402000)
(defconstant +va-el0-sec-code+ #x0000000000403000)
(defconstant +va-el0-sp+      #x0000000000404F00)
(defconstant +va-el0-shared+  #x0000000000405000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+      #x003)
(defconstant +pte-el1-rw+     #x703) ; AttrIndx=0 Normal WB, AP=00, nG=0
(defconstant +pte-el1-ro+     #x783) ; AttrIndx=0 Normal WB, AP=10, nG=0
(defconstant +pte-el1-dev+    #x707) ; AttrIndx=1 Device-nGnRnE, AP=00, nG=0
(defconstant +pte-el0-rw-ng+  #xF43) ; AttrIndx=0 Normal WB, AP=01, nG=1

;; System register constants
(defconstant +cntfrq-19m2+    19200000)
(defconstant +tcr-val+        #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=0
(defconstant +mair-val+       #x00000000000000FF) ; AttrIndx0=WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+       #x00001005)         ; M=1, C=1, I=1
(defconstant +scr-el3-ns+     #x00000501)         ; NS=1, HCE=1, RW=1
(defconstant +hcr-el2-rw+     #x80000000)         ; RW=1

;; GICv2 SGI #3 broadcast (TargetListFilter=01: all CPUs except self)
(defconstant +sgi-3+          3)
(defconstant +sgir-bcast-3+   (logior (ash 1 24) 3))

;; Private page initial seeds & expected updated values
(defconstant +seed-c0+        #x10100000)
(defconstant +seed-c1+        #x20200000)
(defconstant +seed-c2+        #x30300000)
(defconstant +seed-c3+        #x40400000)
(defconstant +done-base+      #xCAFE1360)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-barrier+    #x00) ; LDAXR/STLXR counter (reaches 4)
(defconstant +off-c0-svc3+    #x04) ; Core 0 SVC #3 count (want 1)
(defconstant +off-fault-cnt+  #x08) ; unexpected fault count (want 0)
(defconstant +off-fault-esr+  #x0C) ; unexpected fault ESR (want 0)
(defconstant +off-sgi3-cnt+   #x10) ; u32[4]: per-core SGI #3 received count
(defconstant +off-sgi3-iar+   #x20) ; u32[4]: per-core SGI #3 GICC_IAR
(defconstant +off-done+       #x30) ; u32[4]: per-core done markers
(defconstant +off-seed-read+  #x40) ; u32[4]: initial EL0 read of #x00401000
(defconstant +off-re-read+    #x50) ; u32[4]: post-SGI EL0 re-read of #x00401000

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
(defun a64-addx-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-addx-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-w-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)
  (declare (type u32 rd rn))
  (logior #x12000400 (ash rn 5) rd))
(defun a64-and-w-3ff (rd rn)
  (declare (type u32 rd rn))
  (logior #x12002400 (ash rn 5) rd))
(defun a64-and-w-ffff (rd rn)
  (declare (type u32 rd rn))
  (logior #x12003C00 (ash rn 5) rd))
(defun a64-lsl-w-2 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531E7400 (ash rn 5) rd))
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
(defun a64-strw-reg (rt rn rm)
  (declare (type u32 rt rn rm))
  (logior #xB8206800 (ash rm 16) (ash rn 5) rt))
(defun a64-ldrw-reg (rt rn rm)
  (declare (type u32 rt rn rm))
  (logior #xB8606800 (ash rm 16) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)
  (declare (type u32 rt rn))
  (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)
  (declare (type u32 rs rt rn))
  (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs-mpidr (rt)         (declare (type u32 rt)) (logior #xD53800A0 rt))
(defun a64-msr-cntfrq-el0 (rt)    (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-tpidrro-el0 (rt)   (declare (type u32 rt)) (logior #xD51BD060 rt))
(defun a64-mrs-tpidrro-el0 (rt)   (declare (type u32 rt)) (logior #xD53BD060 rt))
(defun a64-msr-sp-el0 (rt)        (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-vbar-el3 (rt)      (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-vbar-el1 (rt)      (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-scr-el3 (rt)       (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-hcr-el2 (rt)       (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-spsr-el3 (rt)      (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)       (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-spsr-el1 (rt)      (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)       (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)       (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)      (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)     (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)     (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)       (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)     (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-dsb-ish+ #xD5033B9F)
(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)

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
  (emit-imm32 8 val)
  (let ((lbl *emit-pc*))
    (emit (a64-ldrw 9 base-reg off))
    (emit #x6B08013F)                   ; cmp w9, w8 (SUBS wzr, w9, w8)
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

;; Build one core's private TTBR0 L1..L3 tables (ASID=1..4, VA #x00401000 nG=1)
(defun build-core-ttbr0 (base priv-pa stk-pa)
  (declare (type u64 base priv-pa stk-pa))
  (let ((l1    (+ base +pt0-off-l1+))
        (l2-lo (+ base +pt0-off-l2-lo+))
        (l3-lo (+ base +pt0-off-l3-lo+))
        (l2-id (+ base +pt0-off-l2-id+))
        (l3-id (+ base +pt0-off-l3-id+)))
    (declare (type u64 l1 l2-lo l3-lo l2-id l3-id))
    (dotimes (i 512)
      (declare (type u32 i))
      (w64 (+ l1    (* i 8)) 0)
      (w64 (+ l2-lo (* i 8)) 0)
      (w64 (+ l3-lo (* i 8)) 0)
      (w64 (+ l2-id (* i 8)) 0)
      (w64 (+ l3-id (* i 8)) 0))
    (w64 (+ l1    (* 0 8)) (logior l2-lo +pte-table+))
    (w64 (+ l2-lo (* 2 8)) (logior l3-lo +pte-table+))
    (w64 (+ l3-lo (* 1 8)) (logior priv-pa          +pte-el0-rw-ng+))
    (w64 (+ l3-lo (* 2 8)) (logior +el0-c0-code-pa+  +pte-el0-rw-ng+))
    (w64 (+ l3-lo (* 3 8)) (logior +el0-sec-code-pa+ +pte-el0-rw-ng+))
    (w64 (+ l3-lo (* 4 8)) (logior stk-pa            +pte-el0-rw-ng+))
    (w64 (+ l3-lo (* 5 8)) (logior +shared-pa+       +pte-el0-rw-ng+))
    ;; Temporary identity boot page at #x80010000 (EL1 RO, global, slot #x10)
    (w64 (+ l1    (* 2 8))    (logior l2-id         +pte-table+))
    (w64 (+ l2-id (* 0 8))    (logior l3-id         +pte-table+))
    (w64 (+ l3-id (* #x10 8)) (logior +el1-c0-boot+ +pte-el1-ro+))))

;; Build all 4 per-core TTBR0 tables plus shared kernel TTBR1
(defun build-page-tables ()
  (build-core-ttbr0 +pt0-c0-base+ +priv-pa-c0+ +el0-stk-c0-pa+)
  (build-core-ttbr0 +pt0-c1-base+ +priv-pa-c1+ +el0-stk-c1-pa+)
  (build-core-ttbr0 +pt0-c2-base+ +priv-pa-c2+ +el0-stk-c2-pa+)
  (build-core-ttbr0 +pt0-c3-base+ +priv-pa-c3+ +el0-stk-c3-pa+)
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt1-l1+ (* i 8)) 0)
    (w64 (+ +pt1-l2+ (* i 8)) 0)
    (w64 (+ +pt1-l3+ (* i 8)) 0))
  ;; Kernel TTBR1_EL1 (T1SZ=25): VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+      +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+      +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-c0-boot+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8))  (logior #x80016000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x17 8))  (logior #x80017000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x18 8))  (logior #x80018000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x19 8))  (logior #x80019000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x21 8))  (logior +gicd+        +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x22 8))  (logior +gicc+        +pte-el1-dev+)))

;; Secure EL3 (SecMon) entry: timers, HCR_EL2.RW=1, SCR_EL3, GICv2 Group 1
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
  (emit (a64-strw 9 8 #x080))           ; GICD_IGROUPR0 = 0xFFFFFFFF (banked)
  (when is-core0
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000)))        ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))           ; GICC_PMR = 0xFF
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

;; NS EL1h boot stub (identity PA/VA): enable split MMU with per-core ASID TTBR0
(defun emit-el1-boot (boot-pa ttbr0-val high-va)
  (declare (type u64 boot-pa ttbr0-val high-va))
  (emit-at boot-pa)
  (emit-imm64 0 +mair-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm64 0 ttbr0-val)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 5 high-va)
  (emit (a64-br 5)))

;; NS EL1h vector table: dispatch lower-EL sync (+0x400) and IRQ (+0x280/+0x480)
(defun emit-el1-vectors ()
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (cond ((= slot 8)                   ; +0x400: Lower-EL AArch64 Synchronous (SVC)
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

;; Shared EL1 high-half setup -> drop to EL0t with IRQ unmasked
(defun emit-el1-core-to-el0 (pa sp-el1-va core-id el0-entry-va)
  (declare (type u64 pa sp-el1-va el0-entry-va) (type u32 core-id))
  (emit-at pa)
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit-imm64 0 sp-el1-va)
  (emit (a64-mov-sp 0))
  ;; Enable banked SGI #3 on this core
  (emit-imm64 8 +va-gicd+)
  (emit-imm32 9 (ash 1 +sgi-3+))
  (emit (a64-strw 9 8 #x100))           ; GICD_ISENABLER0
  (emit-imm64 8 +va-gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))           ; GICC_PMR = 0xFF
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))           ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Prepare EL0 thread state and ERET to EL0t (SPSR_EL1=0, DAIF unmasked)
  (emit-imm32 0 core-id)
  (emit (a64-msr-tpidrro-el0 0))
  (emit-imm64 0 +va-el0-sp+)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 0)
  (emit (a64-msr-spsr-el1 0))
  (emit-imm64 0 el0-entry-va)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit +insn-eret+))

;; Shared EL1 SVC handler (clobbers only x10..x15; never unmasks IRQ before ERET)
(defun emit-el1-svc-handler ()
  (let (br-bad-ec br-svc3 lbl-fault lbl-svc3)
    (emit-at +el1-svc-pa+)
    (emit-imm64 14 +va-shared+)
    (emit-imm64 15 +va-gicd+)
    (emit (a64-mrs-esr-el1 11))
    (emit (a64-lsr-w-26 12 11))
    (emit (a64-cmp-w-imm 12 #x15))      ; EC = SVC from AArch64
    (setq br-bad-ec *emit-pc*) (emit 0)
    (emit (a64-and-w-ffff 12 11))       ; w12 = ISS
    (emit (a64-cmp-w-imm 12 3))
    (setq br-svc3 *emit-pc*) (emit 0)
    ;; Unexpected exception/SVC -> record fault and park
    (setq lbl-fault *emit-pc*)
    (emit (a64-ldrw 12 14 +off-fault-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 14 +off-fault-cnt+))
    (emit (a64-strw 11 14 +off-fault-esr+))
    (emit +insn-dsb-ish+)
    (emit +insn-wfi+)
    ;; SVC #3 (Core 0): GICv2 SGI #3 broadcast to all other CPUs (1..3), ERET
    (setq lbl-svc3 *emit-pc*)
    (emit (a64-ldrw 12 14 +off-c0-svc3+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 14 +off-c0-svc3+))
    (emit-imm32 13 +sgir-bcast-3+)
    (emit (a64-strw 13 15 #xF00))       ; GICD_SGIR
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)
    (patch-b-ne br-bad-ec lbl-fault)
    (patch-b-eq br-svc3 lbl-svc3)))

;; Shared EL1 IRQ handler (clobbers only x10..x15; spurious check == 1023)
(defun emit-el1-irq-handler ()
  (let (br-spurious br-not-sgi3 lbl-eoir lbl-done)
    (emit-at +el1-irq-pa+)
    (emit-imm64 10 +va-gicc+)
    (emit-imm64 14 +va-shared+)
    (emit (a64-ldrw 11 10 #x00C))       ; w11 = GICC_IAR
    (emit (a64-cmp-w-imm 11 1023))      ; spurious check: == 1023
    (setq br-spurious *emit-pc*) (emit 0)
    (emit (a64-and-w-3ff 12 11))        ; w12 = INTID (bits 9:0)
    (emit (a64-cmp-w-imm 12 +sgi-3+))
    (setq br-not-sgi3 *emit-pc*) (emit 0)
    ;; Record SGI #3 IAR and increment per-core counter indexed by MPIDR_EL1[1:0]
    (emit (a64-mrs-mpidr 12))
    (emit (a64-and-w-3 12 12))
    (emit (a64-lsl-w-2 13 12))          ; x13 = core_id * 4 (zero-extended)
    (emit (a64-addx-imm 15 14 +off-sgi3-iar+))
    (emit (a64-strw-reg 11 15 13))
    (emit (a64-addx-imm 15 14 +off-sgi3-cnt+))
    (emit (a64-ldrw-reg 12 15 13))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw-reg 12 15 13))
    ;; EOIR with full GICC_IAR value
    (setq lbl-eoir *emit-pc*)
    (emit (a64-strw 11 10 #x010))       ; GICC_EOIR
    (emit +insn-dsb-ish+)
    (setq lbl-done *emit-pc*)
    (emit +insn-eret+)
    (patch-b-eq br-spurious lbl-done)
    (patch-b-ne br-not-sgi3 lbl-eoir)))

;; Emit EL0 private-VA touch + LDAXR/STLXR barrier increment
;; Expects x20 = +va-el0-shared+, x21 = +va-el0-priv+; sets w4 = core_id, w5 = core_id * 4
(defun emit-el0-touch-and-barrier ()
  (emit (a64-mrs-tpidrro-el0 4))
  (emit (a64-lsl-w-2 5 4))              ; x5 = core_id * 4 (zero-extended)
  (emit (a64-ldrw 1 21 0))              ; read private VA #x00401000
  (emit (a64-addx-imm 19 20 +off-seed-read+))
  (emit (a64-strw-reg 1 19 5))
  (emit (a64-addw-imm 6 4 1))           ; w6 = core_id + 1
  (emit (a64-orr-w-reg 1 1 6))          ; w1 = seed | (core_id + 1)
  (emit (a64-strw 1 21 0))              ; write back to private VA #x00401000
  (emit +insn-dsb-ish+)
  (emit-imm64 19 (+ +va-el0-shared+ +off-barrier+))
  (let ((lbl-inc *emit-pc*))
    (emit (a64-ldaxr-w 1 19))
    (emit (a64-addw-imm 1 1 1))
    (emit (a64-stlxr-w 2 1 19))
    (emit (a64-cbnz-w 2 (ash (- lbl-inc *emit-pc*) -2))))
  (emit +insn-dsb-ish+))

;; Core 0 EL0 code: touch private VA, barrier==4, SVC #3 broadcast, wait 1..3 done, re-read, done
(defun emit-el0-c0 ()
  (emit-at +el0-c0-code-pa+)
  (emit-imm64 20 +va-el0-shared+)
  (emit-imm64 21 +va-el0-priv+)
  (emit-el0-touch-and-barrier)
  (emit-wait-eq 20 +off-barrier+ 4)
  (emit (a64-svc 3))
  (emit-wait-eq 20 (+ +off-done+ 4)  (+ +done-base+ 1))
  (emit-wait-eq 20 (+ +off-done+ 8)  (+ +done-base+ 2))
  (emit-wait-eq 20 (+ +off-done+ 12) (+ +done-base+ 3))
  (emit (a64-ldrw 1 21 0))
  (emit (a64-strw 1 20 +off-re-read+))
  (emit-imm32 1 +done-base+)
  (emit (a64-strw 1 20 +off-done+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

;; Cores 1..3 EL0 code: touch private VA, barrier++, spin SGI #3 (no WFI), re-read, done
(defun emit-el0-sec ()
  (emit-at +el0-sec-code-pa+)
  (emit-imm64 20 +va-el0-shared+)
  (emit-imm64 21 +va-el0-priv+)
  (emit-el0-touch-and-barrier)
  (emit (a64-addx-imm 22 20 +off-sgi3-cnt+))
  (emit (a64-addx-reg 22 22 5))
  (emit-wait-eq 22 0 1)
  (emit (a64-ldrw 1 21 0))
  (emit (a64-addx-imm 19 20 +off-re-read+))
  (emit (a64-strw-reg 1 19 5))
  (emit-imm32 1 +done-base+)
  (emit (a64-orr-w-reg 1 1 4))          ; done marker = +done-base+ | core_id
  (emit (a64-addx-imm 19 20 +off-done+))
  (emit (a64-strw-reg 1 19 5))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun test-horizon-4core-asid-broadcast ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (w32 #x700F0000 1)

  ;; Clear shared mailbox
  (dotimes (i 28)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))

  ;; Seed the 4 distinct private physical pages mapped at the same VA #x00401000
  (w32 +priv-pa-c0+ +seed-c0+)
  (w32 +priv-pa-c1+ +seed-c1+)
  (w32 +priv-pa-c2+ +seed-c2+)
  (w32 +priv-pa-c3+ +seed-c3+)

  (build-page-tables)
  (emit-el3-secmon +tzram-c0+ +sp-el3-c0+ +el1-c0-boot+ t)
  (emit-el3-secmon +tzram-c1+ +sp-el3-c1+ +el1-c1-boot+ nil)
  (emit-el3-secmon +tzram-c2+ +sp-el3-c2+ +el1-c2-boot+ nil)
  (emit-el3-secmon +tzram-c3+ +sp-el3-c3+ +el1-c3-boot+ nil)
  (emit-el1-boot +el1-c0-boot+ +ttbr0-c0+ +va-el1-c0-high+)
  (emit-el1-boot +el1-c1-boot+ +ttbr0-c1+ +va-el1-c1-high+)
  (emit-el1-boot +el1-c2-boot+ +ttbr0-c2+ +va-el1-c2-high+)
  (emit-el1-boot +el1-c3-boot+ +ttbr0-c3+ +va-el1-c3-high+)
  (emit-el1-vectors)
  (emit-el1-core-to-el0 +el1-c0-high+ +va-sp-el1-c0+ 0 +va-el0-c0-code+)
  (emit-el1-core-to-el0 +el1-c1-high+ +va-sp-el1-c1+ 1 +va-el0-sec-code+)
  (emit-el1-core-to-el0 +el1-c2-high+ +va-sp-el1-c2+ 2 +va-el0-sec-code+)
  (emit-el1-core-to-el0 +el1-c3-high+ +va-sp-el1-c3+ 3 +va-el0-sec-code+)
  (emit-el1-svc-handler)
  (emit-el1-irq-handler)
  (emit-el0-c0)
  (emit-el0-sec)

  ;; Power on Core 0 at +tzram-c0+ (Secure EL3: CRAIL=0, C0NC=15, CE0=14)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Let Core 0 finish EL3 GICD setup, then release Cores 1..3 (CE1=9, CE2=10, CE3=11)
  (dotimes (i 60)
    (declare (type u32 i))
    (ccplex-step))

  (w32 (+ +sb+ #x230) +tzram-c1+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +pmc+ #x30) (logior #x100 9))
  (w32 (+ +car+ #x454) (logior 2 (ash 1 17) (ash 1 29)))
  (ccplex-step)

  (w32 (+ +sb+ #x230) +tzram-c2+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +pmc+ #x30) (logior #x100 10))
  (w32 (+ +car+ #x454) (logior 4 (ash 1 18) (ash 1 29)))
  (ccplex-step)

  (w32 (+ +sb+ #x230) +tzram-c3+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +pmc+ #x30) (logior #x100 11))
  (w32 (+ +car+ #x454) (logior 8 (ash 1 19) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 16000)
                     (or (/= (r32 (+ +shared-pa+ +off-done+))      (+ +done-base+ 0))
                         (/= (r32 (+ +shared-pa+ +off-done+ 4))  (+ +done-base+ 1))
                         (/= (r32 (+ +shared-pa+ +off-done+ 8))  (+ +done-base+ 2))
                         (/= (r32 (+ +shared-pa+ +off-done+ 12)) (+ +done-base+ 3))))
          do (ccplex-step)
             (soc-advance 1)
             (setq steps (+ steps 1))))

  (check "per-core private physical pages updated with zero cross-core bleed"
         (list (r32 +priv-pa-c0+)
               (r32 +priv-pa-c1+)
               (r32 +priv-pa-c2+)
               (r32 +priv-pa-c3+))
         (list (logior +seed-c0+ 1)
               (logior +seed-c1+ 2)
               (logior +seed-c2+ 3)
               (logior +seed-c3+ 4)))

  (check "per-core EL0 initial and post-SGI reads of VA #x00401000 match"
         (list (r32 (+ +shared-pa+ +off-seed-read+))
               (r32 (+ +shared-pa+ +off-seed-read+ 4))
               (r32 (+ +shared-pa+ +off-seed-read+ 8))
               (r32 (+ +shared-pa+ +off-seed-read+ 12))
               (r32 (+ +shared-pa+ +off-re-read+))
               (r32 (+ +shared-pa+ +off-re-read+ 4))
               (r32 (+ +shared-pa+ +off-re-read+ 8))
               (r32 (+ +shared-pa+ +off-re-read+ 12)))
         (list +seed-c0+ +seed-c1+ +seed-c2+ +seed-c3+
               (logior +seed-c0+ 1)
               (logior +seed-c1+ 2)
               (logior +seed-c2+ 3)
               (logior +seed-c3+ 4)))

  (check "barrier reached 4, Core 0 SVC #3 == 1, and SGI #3 broadcast received on Cores 1..3"
         (list (r32 (+ +shared-pa+ +off-barrier+))
               (r32 (+ +shared-pa+ +off-c0-svc3+))
               (r32 (+ +shared-pa+ +off-sgi3-cnt+))
               (r32 (+ +shared-pa+ +off-sgi3-cnt+ 4))
               (r32 (+ +shared-pa+ +off-sgi3-cnt+ 8))
               (r32 (+ +shared-pa+ +off-sgi3-cnt+ 12)))
         (list 4 1 0 1 1 1))

  (check "all 4 cores completed with zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-done+))
               (r32 (+ +shared-pa+ +off-done+ 4))
               (r32 (+ +shared-pa+ +off-done+ 8))
               (r32 (+ +shared-pa+ +off-done+ 12))
               (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         (list (+ +done-base+ 0)
               (+ +done-base+ 1)
               (+ +done-base+ 2)
               (+ +done-base+ 3)
               0 0))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-4core-asid-broadcast)
(format t "nx_ccplex_horizon_4core_asid_broadcast: all passed~%")
