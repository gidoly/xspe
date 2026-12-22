;;;; bpmp_horizon_4core_el0_cold_boot.lisp - Milestone Slice 150: Full Coupled
;;;;   BPMP (ARM7TDMI) -> 4-Core CCPLEX Secure EL3 SecMon -> NS EL1h Split-MMU
;;;;   (ASID 1..4) -> 4-Core NS EL0t Userland + GICv2 SGI Broadcast + SE Keyslot
;;;;   Lock Cold-Boot Chain.
;;;;   - Stage 1 (BPMP ARM7TDMI at IRAM #x40010000): acquires RES_SEMA bit 0,
;;;;     writes handoff magic #xB1500001 into IRAM mailbox #x40020000, runs
;;;;     FLOW_CTLR_RAM_REPAIR, powers up CRAIL/C0NC/CE0, programs
;;;;     SB_AA64_RESET_LOW/HIGH to #x7C010000 | 1, releases CCPLEX Core 0 via
;;;;     CAR RST_CPUG_CMPLX_CLR, polls IRAM mailbox #x40020004 until all 4
;;;;     CCPLEX EL0 cores complete (#xD1500000), writes #xB150D00E to #x40020008,
;;;;     releases RES_SEMA bit 0, and halts via FLOW_CTLR_HALT_COP_EVENTS.
;;;;   - Stage 2 (4-Core CCPLEX Secure EL3 SecMon):
;;;;     - Core 0 (#x7C010000): reads BPMP handoff magic, sticky-locks SE
;;;;       keyslot 0 (#x7C), sets up GICv2 (GICD_IGROUPR0..3=#xFFFFFFFF,
;;;;       GICD_CTLR=#x3, GICC_PMR=#xFF, GICC_CTLR=#x3), installs VBAR_EL3
;;;;       (SMC #1: x0 ^= #xE3150000, smc-cnt++, ERET), powers up Cores 1..3
;;;;       pointing to shared +tzram-sec+ (#x7C010400) via SB_AA64_RESET_LOW +
;;;;       PMC + CAR, sets CNTFRQ_EL0=19200000, HCR_EL2.RW=1, SCR_EL3=#x501,
;;;;       and ERETs to NS EL1h.
;;;;     - Cores 1..3 (+tzram-sec+): read MPIDR_EL1[1:0] (zero
;;;;       SB_AA64_RESET_LOW race), select per-core SP_EL3 & EL1 boot entry,
;;;;       enable banked GICD_IGROUPR0 / GICC_PMR / GICC_CTLR, set CNTFRQ_EL0,
;;;;       HCR_EL2.RW=1, SCR_EL3=#x501, and ERET to NS EL1h.
;;;;   - Stage 3 (4-Core NS EL1h Horizon Kernel): each core enables 4 KiB-granule
;;;;     split MMU with 4 distinct per-core TTBR0 tables (ASID=1..4) all mapping
;;;;     the same user VA #x00401000 (nG=1) to 4 different private physical
;;;;     pages, plus shared TTBR1 kernel & IRAM/GICD/GICC mappings (unique
;;;;     (va >> 12) & #x3F TLB slots), enables banked SGI #3, and drops to
;;;;     NS EL0t (SPSR_EL1=0, IRQ unmasked, distinct SP_EL0,
;;;;     TPIDRRO_EL0=#xC1500000 | core_id).
;;;;   - Stage 4 (4-Core NS EL0t Userland): each core updates its private VA
;;;;     #x00401000 (seed | (core_id + 1)) and increments shared LDAXR/STLXR
;;;;     barrier. Core 0 waits for barrier==4, issues SVC #1 (nests SMC #1 to
;;;;     EL3 -> #xE3151500), issues SVC #2 (broadcasts GICv2 SGI #3
;;;;     TargetListFilter=01 to Cores 1..3), waits for Cores 1..3 done, re-reads
;;;;     private VA #x00401000, issues SVC #3 (writes #xD1500000 to IRAM
;;;;     mailbox #x40020004 to release BPMP), and parks. Cores 1..3 wait for
;;;;     SGI #3 IRQ (CMP w11, #1023; B.EQ, EOIR), re-read private VA #x00401000,
;;;;     write per-core done, and park.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-bpmp-horizon-4core-el0-cold-boot
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-bpmp-horizon-4core-el0-cold-boot)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +iram-code+       #x40010000)
(defconstant +iram-lit+        #x40010800)
(defconstant +iram-mbox+       #x40020000)
(defconstant +gicd+            #x50041000)
(defconstant +gicc+            #x50042000)
(defconstant +res-sema+        #x60001000)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C200)
(defconstant +pmc+             #x7000E400)
(defconstant +se+              #x70012000)

;; TZRAM layout (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +tzram-sec+       #x7C010400)
(defconstant +vbar-el3+        #x7C011000)
(defconstant +el3-smc-handler+ #x7C012000)
(defconstant +sp-el3-c0+       #x7C013000)

;; Physical DRAM layout (EL1 code shares 4 KiB page #x80010000, slot #x10)
(defconstant +el1-c0-boot+     #x80010000)
(defconstant +el1-c1-boot+     #x80010100)
(defconstant +el1-c2-boot+     #x80010200)
(defconstant +el1-c3-boot+     #x80010300)
(defconstant +el1-c0-high+     #x80010400)
(defconstant +el1-c1-high+     #x80010500)
(defconstant +el1-c2-high+     #x80010600)
(defconstant +el1-c3-high+     #x80010700)
(defconstant +el1-svc-pa+      #x80010800)
(defconstant +el1-irq-pa+      #x80010B00)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-c0-pa+    #x80016800)
(defconstant +sp-el1-c1-pa+    #x80017800)
(defconstant +sp-el1-c2-pa+    #x80018800)
(defconstant +sp-el1-c3-pa+    #x80019800)
(defconstant +shared-pa+       #x80020000)

;; EL0 backing physical pages (4 distinct private data pages + code + 4 stacks)
(defconstant +priv-pa-c0+      #x80030000)
(defconstant +priv-pa-c1+      #x80031000)
(defconstant +priv-pa-c2+      #x80032000)
(defconstant +priv-pa-c3+      #x80033000)
(defconstant +el0-c0-code-pa+  #x80034000)
(defconstant +el0-sec-code-pa+ #x80035000)
(defconstant +el0-stk-c0-pa+   #x80036000)
(defconstant +el0-stk-c1-pa+   #x80037000)
(defconstant +el0-stk-c2-pa+   #x80038000)
(defconstant +el0-stk-c3-pa+   #x80039000)

;; Per-core TTBR0 base addresses (spaced by #x8000: L1, L2-lo, L3-lo, L2-id, L3-id)
(defconstant +pt0-c0-base+     #x80040000)
(defconstant +pt0-c1-base+     #x80048000)
(defconstant +pt0-c2-base+     #x80050000)
(defconstant +pt0-c3-base+     #x80058000)
(defconstant +pt0-off-l1+      #x0000)
(defconstant +pt0-off-l2-lo+   #x1000)
(defconstant +pt0-off-l3-lo+   #x2000)
(defconstant +pt0-off-l2-id+   #x3000)
(defconstant +pt0-off-l3-id+   #x4000)

;; Shared kernel TTBR1 page tables
(defconstant +pt1-l1+          #x80060000)
(defconstant +pt1-l2+          #x80061000)
(defconstant +pt1-l3+          #x80062000)

;; ASID-tagged TTBR0_EL1 values (ASID = 1, 2, 3, 4 in bits [55:48], AS=0)
(defconstant +ttbr0-c0+        #x0001000080040000)
(defconstant +ttbr0-c1+        #x0002000080048000)
(defconstant +ttbr0-c2+        #x0003000080050000)
(defconstant +ttbr0-c3+        #x0004000080058000)

;; Virtual addresses (unique (va >> 12) & #x3F TLB slots:
;;   EL0: #x01 (private VA, nG=1), #x02 (C0 code), #x03 (C1..C3 code),
;;        #x04 (per-core EL0 stack), #x05 (shared RAM)
;;   EL1: #x10 (boot/high/svc/irq), #x14 (VBAR_EL1),
;;        #x16..#x19 (C0..C3 SP_EL1),
;;        #x20 (shared), #x21 (GICD), #x22 (GICC), #x23 (IRAM mbox))
(defconstant +va-el1-c0-high+  #xFFFFFFFF80010400)
(defconstant +va-el1-c1-high+  #xFFFFFFFF80010500)
(defconstant +va-el1-c2-high+  #xFFFFFFFF80010600)
(defconstant +va-el1-c3-high+  #xFFFFFFFF80010700)
(defconstant +va-el1-svc+      #xFFFFFFFF80010800)
(defconstant +va-el1-irq+      #xFFFFFFFF80010B00)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1-c0+    #xFFFFFFFF80016800)
(defconstant +va-sp-el1-c1+    #xFFFFFFFF80017800)
(defconstant +va-sp-el1-c2+    #xFFFFFFFF80018800)
(defconstant +va-sp-el1-c3+    #xFFFFFFFF80019800)
(defconstant +va-shared+       #xFFFFFFFF80020000)
(defconstant +va-gicd+         #xFFFFFFFF80021000)
(defconstant +va-gicc+         #xFFFFFFFF80022000)
(defconstant +va-iram-mbox+    #xFFFFFFFF80023000)

(defconstant +va-el0-priv+     #x0000000000401000)
(defconstant +va-el0-c0-code+  #x0000000000402000)
(defconstant +va-el0-sec-code+ #x0000000000403000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+       #x003)
(defconstant +pte-el1-rw+      #x703)
(defconstant +pte-el1-ro+      #x783)
(defconstant +pte-el1-dev+     #x707)
(defconstant +pte-el0-rw-ng+   #xF43)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-val+         #x0000000080190019)
(defconstant +mair-val+        #x00000000000000FF)
(defconstant +sctlr-on+        #x00001005)
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)

;; Device constants
(defconstant +se-kta0+         #x284)     ; SE_CRYPTO_KEYTABLE_ACCESS[0]
(defconstant +sgi-3+           3)
(defconstant +sgir-bcast-3+    (logior (ash 1 24) 3))

;; Protocol magics & private page seeds
(defconstant +bpmp-handoff+    #xB1500001)
(defconstant +bpmp-done+       #xB150D00E)
(defconstant +el0-done+        #xD1500000)
(defconstant +smc-arg+         #x00001500)
(defconstant +smc-xor-key+     #xE3150000)
(defconstant +smc-expect+      #xE3151500)
(defconstant +tpidrro-tag+     #xC1500000)
(defconstant +done-base+       #xCAFE1500)
(defconstant +fail-mark+       #xBAD15000)
(defconstant +seed-c0+         #x10100000)
(defconstant +seed-c1+         #x20200000)
(defconstant +seed-c2+         #x30300000)
(defconstant +seed-c3+         #x40400000)

;; Shared RAM offsets (+shared-pa+ / +va-shared+ / +va-el0-shared+)
(defconstant +off-barrier+     #x00)
(defconstant +off-svc-cnt+     #x04)
(defconstant +off-smc-cnt+     #x08)
(defconstant +off-smc-reply+   #x0C)
(defconstant +off-el3-handoff+ #x10)
(defconstant +off-se-lock1+    #x14)
(defconstant +off-se-lock2+    #x18)
(defconstant +off-esr-el3+     #x1C)
(defconstant +off-esr-el1+     #x20)
(defconstant +off-fault-cnt+   #x24)
(defconstant +off-fault-esr+   #x28)
(defconstant +off-el0-cur+     #x2C)
(defconstant +off-sgi3-cnt+    #x30) ; u32[4]
(defconstant +off-sgi3-iar+    #x40) ; u32[4]
(defconstant +off-done+        #x50) ; u32[4]
(defconstant +off-seed-read+   #x60) ; u32[4]
(defconstant +off-re-read+     #x70) ; u32[4]
(defconstant +off-tpidrro+     #x80) ; u32[4]
(defconstant +off-el3-cur+     #x90) ; u32[4]
(defconstant +off-el1-cur+     #xA0) ; u32[4]

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun w64 (pa v)
  (declare (type u64 pa v))
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

;; ARM7TDMI instruction encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-cmp (rn rm)
  (declare (type u32 rn rm))
  (logior #xE1500000 (ash rn 16) rm))
(defun arm-b-ne-to (from target)
  (declare (type u64 from target))
  (logior #x1A000000 (logand (ash (- target (+ from 8)) -2) #xFFFFFF)))

(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))
(defun a64-addw-imm (rd rn imm12)
  (declare (type u32 rd rn imm12))
  (logior #x11000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-addx-imm (rd rn imm12)
  (declare (type u32 rd rn imm12))
  (logior #x91000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-addx-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-and-w-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x0A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)
  (declare (type u32 rd rn))
  (logior #x12000400 (ash rn 5) rd))
(defun a64-and-w-3ff (rd rn)
  (declare (type u32 rd rn))
  (logior #x12002400 (ash rn 5) rd))
(defun a64-and-w-ffff (rd rn)
  (declare (type u32 rd rn))
  (logior #x12003C00 (ash rn 5) rd))
(defun a64-orr-w-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-w-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x4A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsl-w-imm (rd rn shift)
  (declare (type u32 rd rn shift))
  (logior #x53000000
          (ash (logand (- 32 shift) #x3F) 16)
          (ash (logand (- 31 shift) #x3F) 10)
          (ash rn 5)
          rd))
(defun a64-lsr-w-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm12)
  (declare (type u32 rn imm12))
  (logior #x7100001F (ash (logand imm12 #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w-reg (rn rm)
  (declare (type u32 rn rm))
  (logior #x6B00001F (ash rm 16) (ash rn 5)))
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
(defun a64-smc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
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

(defun a64-mrs-mpidr (rt)       (declare (type u32 rt)) (logior #xD53800A0 rt))
(defun a64-msr-cntfrq-el0 (rt)  (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD51BD060 rt))
(defun a64-mrs-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD53BD060 rt))
(defun a64-mrs-currentel (rt)   (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)      (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-vbar-el3 (rt)    (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-scr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-mrs-esr-el3 (rt)     (declare (type u32 rt)) (logior #xD53E5200 rt))
(defun a64-msr-hcr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-vbar-el1 (rt)    (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)     (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)    (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181000 rt))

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

(defun emit-mmio-w32 (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 13 val)
  (emit (a64-strw 13 base-reg off)))

(defun emit-wait-eq (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 8 val)
  (let ((lbl *emit-pc*))
    (declare (type u64 lbl))
    (emit (a64-ldrw 9 base-reg off))
    (emit (a64-cmp-w-reg 9 8))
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

(defun emit-fault-park (shared-addr is-va esr-insn)
  (declare (type u64 shared-addr) (type boolean is-va) (type u32 esr-insn))
  (if is-va
      (emit-imm64 10 shared-addr)
      (emit-imm32 10 (logand shared-addr +all+)))
  (emit (a64-ldrw 11 10 +off-fault-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-fault-cnt+))
  (emit esr-insn)
  (emit (a64-strw 11 10 +off-fault-esr+))
  (emit +insn-dsb-ish+)
  (emit +insn-wfi+)
  (emit (a64-b -1)))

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

;; Stage 1: BPMP ARM7TDMI bootloader in IRAM
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +res-sema+ #x04)              ; 0: SHRD_SMP_SET
                       (+ +res-sema+ #x08)              ; 1: SHRD_SMP_CLR
                       1                                ; 2: semaphore bit 0
                       +iram-mbox+                      ; 3: IRAM mbox +0 (handoff)
                       +bpmp-handoff+                   ; 4: #xB1500001
                       (+ +flow+ #x40)                  ; 5: FLOW_CTLR_RAM_REPAIR
                       (+ +pmc+ #x30)                   ; 6: PMC_PWRGATE_TOGGLE
                       #x100                            ; 7: CRAIL
                       #x10F                            ; 8: C0NC
                       #x10E                            ; 9: CE0
                       (+ +sb+ #x30)                    ; 10: SB_AA64_RESET_LOW
                       (logior +tzram-c0+ 1)            ; 11: TZRAM | 1
                       (+ +sb+ #x34)                    ; 12: SB_AA64_RESET_HIGH
                       0                                ; 13: 0
                       (+ +car+ #x454)                  ; 14: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 15: release CPU0
                       (+ +iram-mbox+ #x04)             ; 16: IRAM mbox +4 (EL0 done)
                       +el0-done+                       ; 17: #xD1500000
                       (+ +iram-mbox+ #x08)             ; 18: IRAM mbox +8 (BPMP done)
                       +bpmp-done+                      ; 19: #xB150D00E
                       (+ +flow+ #x04)                  ; 20: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 21: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800)
  (emit #xE3A00101)                     ; MOV R0, #0x40000000
  (emit #xE3800801)                     ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                     ; ORR R0, R0, #0x00000800
  ;; Acquire RES_SEMA bit 0 and publish handoff magic
  (emit-bpmp-store-lit 0 2)             ; SHRD_SMP_SET = 1
  (emit-bpmp-store-lit 3 4)             ; *#x40020000 = #xB1500001
  ;; Power up CCPLEX Core 0 and release from reset
  (emit-bpmp-store-lit 5 2)             ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-bpmp-store-lit 6 7)             ; power on CRAIL
  (emit-bpmp-store-lit 6 8)             ; power on C0NC
  (emit-bpmp-store-lit 6 9)             ; power on CE0
  (emit-bpmp-store-lit 10 11)           ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-bpmp-store-lit 12 13)           ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 14 15)           ; CAR RST_CPUG_CMPLX_CLR = release CPU0
  ;; Poll IRAM mailbox +4 until 4-core EL0 completion magic (#xD1500000)
  (emit (arm-ldr 1 0 (* 4 16)))         ; R1 = #x40020004
  (emit (arm-ldr 3 0 (* 4 17)))         ; R3 = #xD1500000
  (let ((poll-pc *emit-pc*))
    (declare (type u64 poll-pc))
    (emit (arm-ldr 2 1 0))              ; R2 = *#x40020004
    (emit (arm-cmp 2 3))                ; CMP R2, R3
    (emit (arm-b-ne-to *emit-pc* poll-pc)))
  ;; Write BPMP completion marker, release RES_SEMA bit 0, halt COP, park
  (emit-bpmp-store-lit 18 19)           ; *#x40020008 = #xB150D00E
  (emit-bpmp-store-lit 1 2)             ; SHRD_SMP_CLR = 1
  (emit-bpmp-store-lit 20 21)           ; FLOW_CTLR_HALT_COP_EVENTS = #x40000000
  (emit +arm-b-self+))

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
    (w64 (+ l1    (* 2 8))    (logior l2-id        +pte-table+))
    (w64 (+ l2-id (* 0 8))    (logior l3-id        +pte-table+))
    (w64 (+ l3-id (* #x10 8)) (logior +el1-c0-boot+ +pte-el1-ro+))))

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
  ;; Shared kernel TTBR1_EL1 (T1SZ=25): VA #xFFFFFFFF_80000000 is L1[#x1FE]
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
  (w64 (+ +pt1-l3+ (* #x22 8))  (logior +gicc+        +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x23 8))  (logior +iram-mbox+   +pte-el1-dev+)))

;; Stage 2: 4-core CCPLEX Secure EL3 SecMon
(defun emit-el3 ()
  ;; Core 0 EL3 entry at +tzram-c0+
  (emit-at +tzram-c0+)
  (emit-imm32 10 +sp-el3-c0+)
  (emit (a64-mov-sp 10))
  (emit-imm32 23 +shared-pa+)
  (emit (a64-mrs-currentel 10))
  (emit (a64-strw 10 23 +off-el3-cur+))
  ;; Read BPMP handoff magic from IRAM mailbox #x40020000
  (emit-imm32 10 +iram-mbox+)
  (emit (a64-ldrw 11 10 0))
  (emit (a64-strw 11 23 +off-el3-handoff+))
  ;; Sticky-lock SE keyslot 0 to #x7C and verify sticky write #x7F
  (emit-imm32 19 +se+)
  (emit-mmio-w32 19 +se-kta0+ #x7C)
  (emit (a64-ldrw 11 19 +se-kta0+))
  (emit (a64-strw 11 23 +off-se-lock1+))
  (emit-mmio-w32 19 +se-kta0+ #x7F)
  (emit (a64-ldrw 11 19 +se-kta0+))
  (emit (a64-strw 11 23 +off-se-lock2+))
  ;; Install VBAR_EL3
  (emit-imm32 10 +vbar-el3+)
  (emit (a64-msr-vbar-el3 10))
  ;; Configure GICv2 Secure distributor/CPU interface: Group 1, CTLR=3, PMR=#xFF
  (emit-imm32 21 +gicd+)
  (emit-imm32 22 +gicc+)
  (emit-mmio-w32 21 #x080 #xFFFFFFFF)
  (emit-mmio-w32 21 #x084 #xFFFFFFFF)
  (emit-mmio-w32 21 #x088 #xFFFFFFFF)
  (emit-mmio-w32 21 #x08C #xFFFFFFFF)
  (emit-mmio-w32 21 #x000 #x00000003)
  (emit-mmio-w32 22 #x004 #x000000FF)
  (emit-mmio-w32 22 #x000 #x00000003)
  ;; Release Cores 1..3 using shared +tzram-sec+ (zero SB_AA64_RESET_LOW race)
  (emit-imm32 11 +sb+)
  (emit-mmio-w32 11 #x30 +tzram-sec+)
  (emit-mmio-w32 11 #x34 0)
  (emit-imm32 12 +pmc+)
  (dolist (part '(9 10 11))
    (emit-mmio-w32 12 #x30 (logior #x100 part)))
  (emit-imm32 12 +car+)
  (emit-mmio-w32 12 #x454 (logior #xE (ash #xE 16)))
  ;; CNTFRQ_EL0, HCR_EL2.RW=1, SCR_EL3=#x501, ERET to NS EL1h
  (emit-imm32 10 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 10))
  (emit-imm32 10 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 10))
  (emit-imm32 10 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 10))
  (emit-imm32 10 +spsr-el1h+)
  (emit (a64-msr-spsr-el3 10))
  (emit-imm32 10 +el1-c0-boot+)
  (emit (a64-msr-elr-el3 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; Shared Cores 1..3 EL3 entry at +tzram-sec+: dispatch by MPIDR_EL1[1:0]
  (emit-at +tzram-sec+)
  (emit (a64-mrs-mpidr 10))
  (emit (a64-and-w-3 10 10))            ; w10 = core_id (1..3)
  (emit (a64-lsl-w-imm 11 10 12))       ; x11 = core_id * #x1000
  (emit-imm32 12 +sp-el3-c0+)
  (emit (a64-addx-reg 12 12 11))
  (emit (a64-mov-sp 12))
  ;; Record CurrentEL (12) per core
  (emit-imm32 23 +shared-pa+)
  (emit (a64-addx-imm 14 23 +off-el3-cur+))
  (emit (a64-lsl-w-imm 15 10 2))        ; x15 = core_id * 4
  (emit (a64-mrs-currentel 12))
  (emit (a64-strw-reg 12 14 15))
  ;; Enable banked GICv2 Group 1 CPU interface
  (emit-imm32 21 +gicd+)
  (emit-imm32 22 +gicc+)
  (emit-mmio-w32 21 #x080 #xFFFFFFFF)
  (emit-mmio-w32 22 #x004 #x000000FF)
  (emit-mmio-w32 22 #x000 #x00000003)
  (emit-imm32 12 +vbar-el3+)
  (emit (a64-msr-vbar-el3 12))
  (emit-imm32 12 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 12))
  (emit-imm32 12 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 12))
  (emit-imm32 12 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 12))
  (emit-imm32 12 +spsr-el1h+)
  (emit (a64-msr-spsr-el3 12))
  ;; ELR_EL3 = +el1-c0-boot+ + (core_id * #x100)
  (emit (a64-lsl-w-imm 11 10 8))
  (emit-imm32 12 +el1-c0-boot+)
  (emit (a64-addx-reg 12 12 11))
  (emit (a64-msr-elr-el3 12))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL3: slot 8 (+0x400) -> SMC handler
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el3+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm32 10 +el3-smc-handler+)
          (emit (a64-br 10)))
        (emit-fault-park +shared-pa+ nil (a64-mrs-esr-el3 11))))

  ;; EL3 SMC handler (EC == #x17, SMC #1 returns x0 ^ #xE3150000)
  (emit-at +el3-smc-handler+)
  (let ((b-bad-ec 0) (b-bad-imm 0))
    (declare (type u64 b-bad-ec b-bad-imm))
    (emit (a64-mrs-esr-el3 10))
    (emit-imm32 12 +shared-pa+)
    (emit (a64-strw 10 12 +off-esr-el3+))
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x17))
    (setq b-bad-ec *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm32 13 #xFFFF)
    (emit (a64-and-w-reg 11 10 13))
    (emit (a64-cmp-w-imm 11 1))
    (setq b-bad-imm *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm32 13 +smc-xor-key+)
    (emit (a64-eor-w-reg 0 0 13))
    (emit (a64-ldrw 13 12 +off-smc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-smc-cnt+))
    (emit +insn-eret+)
    (let ((bad-pa *emit-pc*))
      (declare (type u64 bad-pa))
      (patch-b-ne b-bad-ec bad-pa)
      (patch-b-ne b-bad-imm bad-pa)
      (emit-fault-park +shared-pa+ nil (a64-mrs-esr-el3 11)))))

;; Stage 3: NS EL1h boot stub (identity PA/VA) enabling split MMU with ASID 1..4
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

;; High-VA EL1 init -> enable banked SGI #3 -> drop to NS EL0t (IRQ unmasked)
(defun emit-el1-core-to-el0 (pa sp-el1-va core-id el0-entry-va)
  (declare (type u64 pa sp-el1-va el0-entry-va) (type u32 core-id))
  (emit-at pa)
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit-imm64 0 sp-el1-va)
  (emit (a64-mov-sp 0))
  (emit-imm64 12 +va-shared+)
  (emit (a64-mrs-currentel 0))
  (emit (a64-strw 0 12 (+ +off-el1-cur+ (* core-id 4))))
  ;; Enable banked SGI #3 on this core
  (emit-imm64 8 +va-gicd+)
  (emit-imm32 9 (ash 1 +sgi-3+))
  (emit (a64-strw 9 8 #x100))
  (emit-imm64 8 +va-gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))
  ;; Drop to NS EL0t (SPSR_EL1=0, IRQ unmasked)
  (emit-imm32 0 (logior +tpidrro-tag+ core-id))
  (emit (a64-msr-tpidrro-el0 0))
  (emit-imm64 0 +va-el0-sp+)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 +spsr-el0t+)
  (emit (a64-msr-spsr-el1 0))
  (emit-imm64 0 el0-entry-va)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el1-vectors-and-handlers ()
  ;; VBAR_EL1: slot 8 (+0x400) -> SVC; slots 5 (+0x280) & 9 (+0x480) -> IRQ
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (cond ((= slot 8)
           (emit-imm64 10 +va-el1-svc+)
           (emit (a64-br 10)))
          ((or (= slot 5) (= slot 9))
           (emit-imm64 11 +va-el1-irq+)
           (emit (a64-br 11)))
          (t
           (emit-fault-park +va-shared+ t (a64-mrs-esr-el1 11)))))

  ;; High-VA EL1 SVC handler (EC == #x15; never unmask IRQ before ERET)
  (emit-at +el1-svc-pa+)
  (let ((b-bad-ec 0) (b-not-1 0) (b-not-2 0) (b-not-3 0)
        (b-done-1 0) (b-done-2 0))
    (declare (type u64 b-bad-ec b-not-1 b-not-2 b-not-3 b-done-1 b-done-2))
    (emit (a64-mrs-esr-el1 10))
    (emit-imm64 12 +va-shared+)
    (emit (a64-strw 10 12 +off-esr-el1+))
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x15))
    (setq b-bad-ec *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-and-w-ffff 11 10))

    ;; SVC #1: nest SMC #1 to EL3 SecMon (preserves x0 return value)
    (emit (a64-cmp-w-imm 11 1))
    (setq b-not-1 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-smc 1))
    (emit-imm64 12 +va-shared+)
    (emit (a64-ldrw 13 12 +off-svc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-cnt+))
    (setq b-done-1 *emit-pc*)
    (emit (a64-b 0))

    ;; SVC #2: broadcast GICv2 SGI #3 (TargetListFilter=01) to Cores 1..3
    (patch-b-ne b-not-1 *emit-pc*)
    (emit (a64-cmp-w-imm 11 2))
    (setq b-not-2 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm64 15 +va-gicd+)
    (emit-imm32 13 +sgir-bcast-3+)
    (emit (a64-strw 13 15 #xF00))       ; GICD_SGIR
    (emit (a64-ldrw 13 12 +off-svc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-cnt+))
    (emit-imm32 0 0)
    (setq b-done-2 *emit-pc*)
    (emit (a64-b 0))

    ;; SVC #3: write EL0 done magic (w0) to IRAM mailbox #x40020004 for BPMP
    (patch-b-ne b-not-2 *emit-pc*)
    (emit (a64-cmp-w-imm 11 3))
    (setq b-not-3 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm64 15 +va-iram-mbox+)
    (emit (a64-strw 0 15 #x04))
    (emit (a64-ldrw 13 12 +off-svc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-cnt+))
    (emit-imm32 0 0)

    (let ((eret-pa *emit-pc*))
      (declare (type u64 eret-pa))
      (patch-b b-done-1 eret-pa)
      (patch-b b-done-2 eret-pa)
      (emit +insn-dsb-ish+)
      (emit +insn-isb+)
      (emit +insn-eret+))

    (let ((bad-pa *emit-pc*))
      (declare (type u64 bad-pa))
      (patch-b-ne b-bad-ec bad-pa)
      (patch-b-ne b-not-3 bad-pa)
      (emit-fault-park +va-shared+ t (a64-mrs-esr-el1 11))))

  ;; High-VA EL1 IRQ handler (clobbers only x10..x15; spurious check == 1023)
  (emit-at +el1-irq-pa+)
  (let (br-spurious br-not-sgi3 lbl-eoir lbl-done)
    (emit-imm64 10 +va-gicc+)
    (emit-imm64 14 +va-shared+)
    (emit (a64-ldrw 11 10 #x00C))       ; w11 = GICC_IAR
    (emit (a64-cmp-w-imm 11 1023))      ; spurious check: == 1023
    (setq br-spurious *emit-pc*) (emit 0)
    (emit (a64-and-w-3ff 12 11))        ; w12 = INTID
    (emit (a64-cmp-w-imm 12 +sgi-3+))
    (setq br-not-sgi3 *emit-pc*) (emit 0)
    ;; Record SGI #3 IAR and increment per-core counter indexed by MPIDR_EL1[1:0]
    (emit (a64-mrs-mpidr 12))
    (emit (a64-and-w-3 12 12))
    (emit (a64-lsl-w-imm 13 12 2))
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

;; Stage 4: EL0 private-VA touch + TPIDRRO_EL0 record + LDAXR/STLXR barrier
;; Expects x20 = +va-el0-shared+, x21 = +va-el0-priv+; sets w7 = core_id, x5 = core_id * 4
(defun emit-el0-touch-and-barrier ()
  (emit (a64-mrs-tpidrro-el0 4))
  (emit (a64-and-w-3 7 4))              ; w7 = core_id (0..3)
  (emit (a64-lsl-w-imm 5 7 2))          ; x5 = core_id * 4 (zero-extended)
  (emit (a64-addx-imm 19 20 +off-tpidrro+))
  (emit (a64-strw-reg 4 19 5))          ; record TPIDRRO_EL0
  (emit (a64-ldrw 1 21 0))              ; read private VA #x00401000
  (emit (a64-addx-imm 19 20 +off-seed-read+))
  (emit (a64-strw-reg 1 19 5))
  (emit (a64-addw-imm 6 7 1))           ; w6 = core_id + 1
  (emit (a64-orr-w-reg 1 1 6))          ; w1 = seed | (core_id + 1)
  (emit (a64-strw 1 21 0))              ; write back private VA #x00401000
  (emit +insn-dsb-ish+)
  (emit-imm64 19 (+ +va-el0-shared+ +off-barrier+))
  (let ((lbl-inc *emit-pc*))
    (declare (type u64 lbl-inc))
    (emit (a64-ldaxr-w 1 19))
    (emit (a64-addw-imm 1 1 1))
    (emit (a64-stlxr-w 2 1 19))
    (emit (a64-cbnz-w 2 (ash (- lbl-inc *emit-pc*) -2))))
  (emit +insn-dsb-ish+))

(defun emit-el0-c0 ()
  (emit-at +el0-c0-code-pa+)
  (let ((b-fail 0))
    (declare (type u64 b-fail))
    (emit-imm64 20 +va-el0-shared+)
    (emit-imm64 21 +va-el0-priv+)
    (emit-imm32 10 0)
    (emit (a64-strw 10 20 +off-el0-cur+))
    (emit-el0-touch-and-barrier)
    (emit-wait-eq 20 +off-barrier+ 4)
    ;; SVC #1 -> EL1 -> SMC #1 -> EL3 -> verify x0 == #xE3151500
    (emit-imm32 0 +smc-arg+)
    (emit (a64-svc 1))
    (emit (a64-strw 0 20 +off-smc-reply+))
    (emit-imm32 1 +smc-expect+)
    (emit (a64-cmp-w-reg 0 1))
    (setq b-fail *emit-pc*)
    (emit (a64-b-ne 0))
    ;; SVC #2 -> broadcast GICv2 SGI #3 to Cores 1..3
    (emit (a64-svc 2))
    ;; Wait for Cores 1..3 done (uses emit-imm32 + cmp w9, w8)
    (emit-wait-eq 20 (+ +off-done+ 4)  (+ +done-base+ 1))
    (emit-wait-eq 20 (+ +off-done+ 8)  (+ +done-base+ 2))
    (emit-wait-eq 20 (+ +off-done+ 12) (+ +done-base+ 3))
    ;; Re-read private VA #x00401000
    (emit (a64-ldrw 1 21 0))
    (emit (a64-strw 1 20 +off-re-read+))
    ;; SVC #3 -> write #xD1500000 to IRAM mailbox #x40020004 to release BPMP
    (emit-imm32 0 +el0-done+)
    (emit (a64-svc 3))
    (emit-imm32 1 +done-base+)
    (emit (a64-strw 1 20 +off-done+))
    (emit +insn-dsb-ish+)
    (emit (a64-b 0))
    ;; Failure path
    (patch-b-ne b-fail *emit-pc*)
    (emit-imm32 1 +fail-mark+)
    (emit (a64-strw 1 20 +off-done+))
    (emit (a64-b 0))))

(defun emit-el0-sec ()
  (emit-at +el0-sec-code-pa+)
  (emit-imm64 20 +va-el0-shared+)
  (emit-imm64 21 +va-el0-priv+)
  (emit-el0-touch-and-barrier)
  ;; Wait for SGI #3 IRQ (no WFI)
  (emit (a64-addx-imm 22 20 +off-sgi3-cnt+))
  (emit (a64-addx-reg 22 22 5))
  (emit-wait-eq 22 0 1)
  ;; Re-read private VA #x00401000 (proving zero cross-core ASID bleed)
  (emit (a64-ldrw 1 21 0))
  (emit (a64-addx-imm 19 20 +off-re-read+))
  (emit (a64-strw-reg 1 19 5))
  ;; Write per-core done marker (+done-base+ | core_id)
  (emit-imm32 1 +done-base+)
  (emit (a64-orr-w-reg 1 1 7))
  (emit (a64-addx-imm 19 20 +off-done+))
  (emit (a64-strw-reg 1 19 5))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (dotimes (i 48)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (dotimes (i 4)
    (declare (type u32 i))
    (w32 (+ +iram-mbox+ (* i 4)) 0))
  (w32 +priv-pa-c0+ +seed-c0+)
  (w32 +priv-pa-c1+ +seed-c1+)
  (w32 +priv-pa-c2+ +seed-c2+)
  (w32 +priv-pa-c3+ +seed-c3+)
  (build-page-tables)
  (emit-bpmp-program)
  (emit-el3)
  (emit-el1-boot +el1-c0-boot+ +ttbr0-c0+ +va-el1-c0-high+)
  (emit-el1-boot +el1-c1-boot+ +ttbr0-c1+ +va-el1-c1-high+)
  (emit-el1-boot +el1-c2-boot+ +ttbr0-c2+ +va-el1-c2-high+)
  (emit-el1-boot +el1-c3-boot+ +ttbr0-c3+ +va-el1-c3-high+)
  (emit-el1-vectors-and-handlers)
  (emit-el1-core-to-el0 +el1-c0-high+ +va-sp-el1-c0+ 0 +va-el0-c0-code+)
  (emit-el1-core-to-el0 +el1-c1-high+ +va-sp-el1-c1+ 1 +va-el0-sec-code+)
  (emit-el1-core-to-el0 +el1-c2-high+ +va-sp-el1-c2+ 2 +va-el0-sec-code+)
  (emit-el1-core-to-el0 +el1-c3-high+ +va-sp-el1-c3+ 3 +va-el0-sec-code+)
  (emit-el0-c0)
  (emit-el0-sec)
  (bpmp-reset +iram-code+)
  ;; Coupled bounded stepping loop: BPMP + 4-core CCPLEX until ALL complete
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 20000)
                     (not (and (= (r32 (+ +iram-mbox+ #x08)) +bpmp-done+)
                               (= (sys.nx.soc::flow-cop-halted-p) 1)
                               (= (r32 (+ +shared-pa+ +off-done+))      (+ +done-base+ 0))
                               (= (r32 (+ +shared-pa+ +off-done+ 4))  (+ +done-base+ 1))
                               (= (r32 (+ +shared-pa+ +off-done+ 8))  (+ +done-base+ 2))
                               (= (r32 (+ +shared-pa+ +off-done+ 12)) (+ +done-base+ 3)))))
          do (sys.nx.bpmp:bpmp-sync-lines)
             (when (= (sys.nx.soc::flow-cop-halted-p) 0)
               (isa.a32::arm-step-of isa.a32::arm7tdmi sys.nx.bpmp::*bpmp*))
             (sys.nx.ccplex::ccplex-step)
             (sys.nx.soc::soc-advance 1)
             (setq steps (+ steps 1))))
  (check "BPMP handoff magic, RES_SEMA, and completion marker matched"
         (list (r32 +iram-mbox+)
               (r32 (+ +shared-pa+ +off-el3-handoff+))
               (r32 (+ +iram-mbox+ #x04))
               (r32 (+ +iram-mbox+ #x08))
               (r32 +res-sema+)
               (sys.nx.soc::flow-cop-halted-p))
         (list +bpmp-handoff+ +bpmp-handoff+ +el0-done+ +bpmp-done+ 0 1))
  (check "all 4 cores visited EL3 (12), EL1 (4), and EL0 (0)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el3-cur+ 4))
               (r32 (+ +shared-pa+ +off-el3-cur+ 8))
               (r32 (+ +shared-pa+ +off-el3-cur+ 12))
               (r32 (+ +shared-pa+ +off-el1-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+ 4))
               (r32 (+ +shared-pa+ +off-el1-cur+ 8))
               (r32 (+ +shared-pa+ +off-el1-cur+ 12))
               (r32 (+ +shared-pa+ +off-el0-cur+))
               (sys.nx.ccplex::a64-el (aref sys.nx.ccplex::*ccplex* 0))
               (sys.nx.ccplex::a64-el (aref sys.nx.ccplex::*ccplex* 1))
               (sys.nx.ccplex::a64-el (aref sys.nx.ccplex::*ccplex* 2))
               (sys.nx.ccplex::a64-el (aref sys.nx.ccplex::*ccplex* 3)))
         '(12 12 12 12 4 4 4 4 0 0 0 0 0))
  (check "SE keyslot 0 sticky lock (#x7C) persisted"
         (list (r32 (+ +shared-pa+ +off-se-lock1+))
               (r32 (+ +shared-pa+ +off-se-lock2+))
               (r32 (+ +se+ +se-kta0+)))
         '(#x7C #x7C #x7C))
  (check "SVC/SMC counts, ECs, and nested SMC reply matched"
         (list (r32 (+ +shared-pa+ +off-svc-cnt+))
               (r32 (+ +shared-pa+ +off-smc-cnt+))
               (logand (ash (r32 (+ +shared-pa+ +off-esr-el1+)) -26) #x3F)
               (logand (ash (r32 (+ +shared-pa+ +off-esr-el3+)) -26) #x3F)
               (r32 (+ +shared-pa+ +off-smc-reply+)))
         (list 3 1 #x15 #x17 +smc-expect+))
  (check "per-core private ASID physical pages and re-reads isolated"
         (list (r32 +priv-pa-c0+)
               (r32 +priv-pa-c1+)
               (r32 +priv-pa-c2+)
               (r32 +priv-pa-c3+)
               (r32 (+ +shared-pa+ +off-seed-read+))
               (r32 (+ +shared-pa+ +off-seed-read+ 4))
               (r32 (+ +shared-pa+ +off-seed-read+ 8))
               (r32 (+ +shared-pa+ +off-seed-read+ 12))
               (r32 (+ +shared-pa+ +off-re-read+))
               (r32 (+ +shared-pa+ +off-re-read+ 4))
               (r32 (+ +shared-pa+ +off-re-read+ 8))
               (r32 (+ +shared-pa+ +off-re-read+ 12)))
         (list (logior +seed-c0+ 1)
               (logior +seed-c1+ 2)
               (logior +seed-c2+ 3)
               (logior +seed-c3+ 4)
               +seed-c0+ +seed-c1+ +seed-c2+ +seed-c3+
               (logior +seed-c0+ 1)
               (logior +seed-c1+ 2)
               (logior +seed-c2+ 3)
               (logior +seed-c3+ 4)))
  (check "barrier == 4, TPIDRRO_EL0 tags, and SGI #3 counts (0 1 1 1)"
         (list (r32 (+ +shared-pa+ +off-barrier+))
               (r32 (+ +shared-pa+ +off-sgi3-cnt+))
               (r32 (+ +shared-pa+ +off-sgi3-cnt+ 4))
               (r32 (+ +shared-pa+ +off-sgi3-cnt+ 8))
               (r32 (+ +shared-pa+ +off-sgi3-cnt+ 12))
               (r32 (+ +shared-pa+ +off-tpidrro+))
               (r32 (+ +shared-pa+ +off-tpidrro+ 4))
               (r32 (+ +shared-pa+ +off-tpidrro+ 8))
               (r32 (+ +shared-pa+ +off-tpidrro+ 12)))
         (list 4 0 1 1 1
               (logior +tpidrro-tag+ 0)
               (logior +tpidrro-tag+ 1)
               (logior +tpidrro-tag+ 2)
               (logior +tpidrro-tag+ 3)))
  (check "all 4 cores done, zero unexpected faults, and gic-irq == 0"
         (list (r32 (+ +shared-pa+ +off-done+))
               (r32 (+ +shared-pa+ +off-done+ 4))
               (r32 (+ +shared-pa+ +off-done+ 8))
               (r32 (+ +shared-pa+ +off-done+ 12))
               (r32 (+ +shared-pa+ +off-fault-cnt+))
               (dev.irq.gic:gic-irq sys.nx.soc::*gic* 0))
         (list (+ +done-base+ 0)
               (+ +done-base+ 1)
               (+ +done-base+ 2)
               (+ +done-base+ 3)
               0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(run-test)
(format t "nx_bpmp_horizon_4core_el0_cold_boot: all passed~%")
