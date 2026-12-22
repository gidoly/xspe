;;;; ccplex_horizon_el3_el2_el1_mmu_stack.lisp - Slice 155: Horizon Kernel
;;;;   Live Cortex-A57 Full 3-Regime MMU Stack: Secure EL3 Stage-1 MMU
;;;;   (TTBR0_EL3/TCR_EL3/MAIR_EL3/SCTLR_EL3 + AT S1E3R + TLBI ALLE3)
;;;;   + NS EL2 Stage-1 MMU (TTBR0_EL2/SCTLR_EL2 + AT S1E2R + TLBI ALLE2)
;;;;   + NS EL1/EL0 Split MMU with Nested SVC -> HVC and SVC -> SMC.
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Builds 4 KiB-granule TTBR0_EL3 tables (T0SZ=25, PS=4 44-bit,
;;;;       MAIR_EL3=#xFF) identity-mapping TZRAM (#x7C010000..#x7C013FFF) plus
;;;;       remapped EL3 aliases #x00C09000 -> PA #x7C012000 (TZRAM secret
;;;;       #xE3155000) and #x00C02000 -> PA #x80020000 (shared mailbox).
;;;;     - Runs TLBI ALLE3 (#xD50E871F), enables SCTLR_EL3.M=1 (#x1005), runs
;;;;       AT S1E3R #x00C09000 -> verifies PAR_EL1 (F=0, PA=#x7C012000, NS=0).
;;;;     - Installs VBAR_EL3 (+0x400 SMC handler EC=#x17 running under live EL3
;;;;       MMU: reads #x00C09000 via EL3 VA, XORs with x0, increments smc-cnt,
;;;;       ERETs).
;;;;     - Sets CNTFRQ_EL0=19200000, SCR_EL3=#x501, ERETs to NS EL2h (#x3C9).
;;;;   - NS EL2h:
;;;;     - Enables EL2 Stage-1 MMU (TTBR0_EL2, SCTLR_EL2.M=1) with remapped
;;;;       #x00809000 -> PA #x80039000 (#xE2155000) and #x00802000 -> PA
;;;;       #x80020000, runs AT S1E2R, installs VBAR_EL2 (+0x400 HVC handler
;;;;       EC=#x16 under live EL2 MMU), sets HCR_EL2.RW=1, ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables split MMU (TTBR0_EL1 ASID=1 + TTBR1_EL1, unique TLB slots),
;;;;       installs VBAR_EL1 (SVC #1 -> nests HVC #0x22 into MMU-enabled EL2;
;;;;       SVC #2 -> nests SMC #0x33 into MMU-enabled EL3), drops to NS EL0t
;;;;       (TPIDRRO_EL0=#xC0001550).
;;;;   - NS EL0t (x19..x21, handlers use x10..x15):
;;;;     - Calls SVC #1 (x0=#x00000155) -> EL1 -> HVC #0x22 -> EL2 returns
;;;;       #xE2155155.
;;;;     - Calls SVC #2 (x0=#x00000255) -> EL1 -> SMC #0x33 -> EL3 returns
;;;;       #xE3155255.
;;;;     - Verifies both replies, writes #xD1550000, parks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C000)
(defconstant +pmc-base+        #x7000E400)

;; TZRAM layout (Secure EL3, #x7C010000..#x7C013FFF)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +el3-smc-pa+      #x7C010800)
(defconstant +vbar-el3-pa+     #x7C011000)
(defconstant +el3-secret-pa+   #x7C012000)
(defconstant +sp-el3-page-pa+  #x7C013000)
(defconstant +sp-el3-c0+       #x7C013800)

;; Physical DRAM layout (unique 4 KiB pages / TLB slots)
(defconstant +el2-boot-pa+     #x80008000)
(defconstant +el2-hvc-pa+      #x80008800)
(defconstant +vbar-el2-pa+     #x8000A000)
(defconstant +sp-el2-page-pa+  #x8000B000)
(defconstant +sp-el2-pa+       #x8000B800)

(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-high-pa+     #x80010400)
(defconstant +el1-sync-pa+     #x80010800)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-page-pa+  #x80016000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

;; EL0 backing pages and EL2 secret page
(defconstant +el0-code-pa+     #x80032000)
(defconstant +el0-stk-pa+      #x80034000)
(defconstant +el2-secret-pa+   #x80039000)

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

;; Secure EL3 Stage-1 MMU page tables (4 KiB granule, T0SZ=25, PS=4 44-bit)
(defconstant +pt3-l1+          #x80070000)
(defconstant +pt3-l2-alias+    #x80071000)
(defconstant +pt3-l3-alias+    #x80072000)
(defconstant +pt3-l2-id+       #x80073000)
(defconstant +pt3-l3-id+       #x80074000)

;; Virtual addresses
(defconstant +va-el3-shared+   #x0000000000C02000)
(defconstant +va-el3-secret+   #x0000000000C09000)

(defconstant +va-el2-shared+   #x0000000000802000)
(defconstant +va-el2-secret+   #x0000000000809000)

(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-sync+     #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)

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
(defconstant +scr-el3-ns+      #x00000501)         ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000)         ; RW=1
(defconstant +spsr-el2h+       #x000003C9)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)

;; Expected PAR_EL1 values (RES1 bit 11, SH=3 bits 8:7, Attr=#xFF bits 63:56)
;; AT S1E3R #x00C09000 -> PA #x7C012000 (NS=0 Secure)
(defconstant +par-s1e3r-want+  #xFF0000007C012980)
;; AT S1E2R #x00809000 -> PA #x80039000 (NS=1 Non-secure)
(defconstant +par-s1e2r-want+  #xFF00000080039B80)

;; Test values & sentinels
(defconstant +el3-secret-seed+ #xE3155000)
(defconstant +el2-secret-seed+ #xE2155000)
(defconstant +el0-arg-hvc+     #x00000155)
(defconstant +el0-arg-smc+     #x00000255)
(defconstant +hvc-reply+       #xE2155155)
(defconstant +smc-reply+       #xE3155255)
(defconstant +tpidrro-tag+     #xC0001550)
(defconstant +done-mark+       #xD1550000)
(defconstant +fail-mark+       #xBAD15500)

;; Shared RAM mailbox offsets
(defconstant +off-el3-cur+       #x00)
(defconstant +off-el2-cur+       #x04)
(defconstant +off-el1-cur+       #x08)
(defconstant +off-el0-cur+       #x0C)
(defconstant +off-el0-tpidrro+   #x10)
(defconstant +off-par-s1e3r+     #x18) ; u64
(defconstant +off-par-s1e2r+     #x20) ; u64
(defconstant +off-smc-cnt+       #x28)
(defconstant +off-smc-esr+       #x2C)
(defconstant +off-smc-secret+    #x30)
(defconstant +off-hvc-cnt+       #x34)
(defconstant +off-hvc-esr+       #x38)
(defconstant +off-hvc-secret+    #x3C)
(defconstant +off-svc-cnt+       #x40)
(defconstant +off-svc-esr+       #x44)
(defconstant +off-svc1-ret+      #x48)
(defconstant +off-svc2-ret+      #x4C)
(defconstant +off-fault-cnt+     #x50)
(defconstant +off-fault-esr+     #x54)
(defconstant +off-done+          #x58)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun r64 (pa)
  (declare (type u64 pa))
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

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
(defun a64-eor-w (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x4A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-w-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
(defun a64-uxth-w (rd rn)
  (declare (type u32 rd rn))
  (logior #x53003C00 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w (rn rm)
  (declare (type u32 rn rm))
  (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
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
(defun a64-strx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))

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
(defun a64-mrs-par-el1 (rt)      (declare (type u32 rt)) (logior #xD5387400 rt))
(defun a64-msr-mair-el1 (rt)     (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)    (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)    (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)      (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)    (declare (type u32 rt)) (logior #xD5181000 rt))

(defun a64-at-s1e3r (rt)         (declare (type u32 rt)) (logior #xD50E7800 rt))
(defun a64-at-s1e2r (rt)         (declare (type u32 rt)) (logior #xD50C7800 rt))

(defconstant +insn-tlbi-alle3+   #xD50E871F)
(defconstant +insn-tlbi-alle2+   #xD50C871F)
(defconstant +insn-wfi+          #xD503207F)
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
  (emit +insn-wfi+)
  (emit (a64-b -1)))

(defun build-page-tables ()
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt3-l1+       (* i 8)) 0)
    (w64 (+ +pt3-l2-alias+ (* i 8)) 0)
    (w64 (+ +pt3-l3-alias+ (* i 8)) 0)
    (w64 (+ +pt3-l2-id+    (* i 8)) 0)
    (w64 (+ +pt3-l3-id+    (* i 8)) 0)
    (w64 (+ +pt2-l1+       (* i 8)) 0)
    (w64 (+ +pt2-l2-alias+ (* i 8)) 0)
    (w64 (+ +pt2-l3-alias+ (* i 8)) 0)
    (w64 (+ +pt2-l2-id+    (* i 8)) 0)
    (w64 (+ +pt2-l3-id+    (* i 8)) 0)
    (w64 (+ +pt0-l1+       (* i 8)) 0)
    (w64 (+ +pt0-l2-lo+    (* i 8)) 0)
    (w64 (+ +pt0-l3-lo+    (* i 8)) 0)
    (w64 (+ +pt0-l2-id+    (* i 8)) 0)
    (w64 (+ +pt0-l3-id+    (* i 8)) 0)
    (w64 (+ +pt1-l1+       (* i 8)) 0)
    (w64 (+ +pt1-l2+       (* i 8)) 0)
    (w64 (+ +pt1-l3+       (* i 8)) 0))

  ;; TTBR0_EL3 (T0SZ=25): remapped aliases #x00C02000 -> +shared-pa+,
  ;; #x00C09000 -> +el3-secret-pa+ (TZRAM secret page)
  (w64 (+ +pt3-l1+       (* 0 8))     (logior +pt3-l2-alias+ +pte-table+))
  (w64 (+ +pt3-l2-alias+ (* 6 8))     (logior +pt3-l3-alias+ +pte-table+))
  (w64 (+ +pt3-l3-alias+ (* 2 8))     (logior +shared-pa+     +pte-priv-rw+))
  (w64 (+ +pt3-l3-alias+ (* 9 8))     (logior +el3-secret-pa+ +pte-priv-rw+))
  ;; TTBR0_EL3 identity maps for TZRAM (#x7C010000..#x7C013FFF)
  ;; L1[1], L2[#x1E0], L3[#x10..#x13]
  (w64 (+ +pt3-l1+       (* 1 8))     (logior +pt3-l2-id+     +pte-table+))
  (w64 (+ +pt3-l2-id+    (* #x1E0 8)) (logior +pt3-l3-id+     +pte-table+))
  (w64 (+ +pt3-l3-id+    (* #x10 8))  (logior +tzram-c0+      +pte-priv-ro+))
  (w64 (+ +pt3-l3-id+    (* #x11 8))  (logior +vbar-el3-pa+   +pte-priv-ro+))
  (w64 (+ +pt3-l3-id+    (* #x12 8))  (logior +el3-secret-pa+ +pte-priv-rw+))
  (w64 (+ +pt3-l3-id+    (* #x13 8))  (logior +sp-el3-page-pa+ +pte-priv-rw+))

  ;; TTBR0_EL2 (T0SZ=25): remapped aliases #x00802000 -> +shared-pa+,
  ;; #x00809000 -> +el2-secret-pa+
  (w64 (+ +pt2-l1+       (* 0 8))     (logior +pt2-l2-alias+ +pte-table+))
  (w64 (+ +pt2-l2-alias+ (* 4 8))     (logior +pt2-l3-alias+ +pte-table+))
  (w64 (+ +pt2-l3-alias+ (* 2 8))     (logior +shared-pa+    +pte-priv-rw+))
  (w64 (+ +pt2-l3-alias+ (* 9 8))     (logior +el2-secret-pa+ +pte-priv-rw+))
  ;; TTBR0_EL2 identity maps for EL2 code, VBAR_EL2, and SP_EL2 stack
  (w64 (+ +pt2-l1+       (* 2 8))     (logior +pt2-l2-id+    +pte-table+))
  (w64 (+ +pt2-l2-id+    (* 0 8))     (logior +pt2-l3-id+    +pte-table+))
  (w64 (+ +pt2-l3-id+    (* #x08 8))  (logior +el2-boot-pa+  +pte-priv-ro+))
  (w64 (+ +pt2-l3-id+    (* #x0A 8))  (logior +vbar-el2-pa+  +pte-priv-ro+))
  (w64 (+ +pt2-l3-id+    (* #x0B 8))  (logior +sp-el2-page-pa+ +pte-priv-rw+))

  ;; TTBR0_EL1 (ASID=1): EL0 code, stack, and shared mailbox
  (w64 (+ +pt0-l1+       (* 0 8))     (logior +pt0-l2-lo+    +pte-table+))
  (w64 (+ +pt0-l2-lo+    (* 2 8))     (logior +pt0-l3-lo+    +pte-table+))
  (w64 (+ +pt0-l3-lo+    (* 2 8))     (logior +el0-code-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+    (* 4 8))     (logior +el0-stk-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+    (* 5 8))     (logior +shared-pa+    +pte-el0-rw-ng+))
  ;; TTBR0_EL1 identity stub for enabling EL1 MMU before jumping to TTBR1
  (w64 (+ +pt0-l1+       (* 2 8))     (logior +pt0-l2-id+    +pte-table+))
  (w64 (+ +pt0-l2-id+    (* 0 8))     (logior +pt0-l3-id+    +pte-table+))
  (w64 (+ +pt0-l3-id+    (* #x10 8))  (logior +el1-boot-pa+  +pte-priv-ro+))

  ;; TTBR1_EL1 (T1SZ=25): kernel high VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+       (* #x1FE 8)) (logior +pt1-l2+      +pte-table+))
  (w64 (+ +pt1-l2+       (* 0 8))     (logior +pt1-l3+      +pte-table+))
  (w64 (+ +pt1-l3+       (* #x10 8))  (logior +el1-boot-pa+ +pte-priv-ro+))
  (w64 (+ +pt1-l3+       (* #x14 8))  (logior +vbar-el1-pa+ +pte-priv-ro+))
  (w64 (+ +pt1-l3+       (* #x16 8))  (logior +sp-el1-page-pa+ +pte-priv-rw+))
  (w64 (+ +pt1-l3+       (* #x20 8))  (logior +shared-pa+   +pte-priv-rw+)))

(defun emit-el3 ()
  ;; Seed Secure EL3 TZRAM secret page (read via EL3 VA alias #x00C09000)
  (w32 +el3-secret-pa+ +el3-secret-seed+)

  (emit-at +tzram-c0+)
  (emit-imm32 10 +sp-el3-c0+)
  (emit (a64-mov-sp 10))
  (emit (a64-mrs-currentel 10))
  (emit-imm32 23 +shared-pa+)
  (emit (a64-strw 10 23 +off-el3-cur+))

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

  ;; Live Secure EL3 Stage-1 probe via AT S1E3R #x00C09000 -> PA #x7C012000 (NS=0)
  (emit-imm64 10 +va-el3-secret+)
  (emit (a64-at-s1e3r 10))
  (emit +insn-isb+)
  (emit (a64-mrs-par-el1 11))
  (emit-imm64 12 +va-el3-shared+)
  (emit (a64-strx 11 12 +off-par-s1e3r+))

  ;; Install VBAR_EL3, configure timer and SCR_EL3=#x501, ERET to NS EL2h
  (emit-imm64 10 +vbar-el3-pa+)
  (emit (a64-msr-vbar-el3 10))
  (emit-imm32 10 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 10))
  (emit-imm32 10 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 10))
  (emit-imm32 10 +spsr-el2h+)
  (emit (a64-msr-spsr-el3 10))
  (emit-imm32 10 +el2-boot-pa+)
  (emit (a64-msr-elr-el3 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL3: slot 8 (+0x400) -> SMC handler; all others fault-park
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el3-pa+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm64 10 +el3-smc-pa+)
          (emit (a64-br 10)))
        (emit-fault-park +va-el3-shared+ (a64-mrs-esr-el3 11))))

  ;; Secure EL3 SMC handler running under live EL3 Stage-1 MMU (x10..x15 only)
  (emit-at +el3-smc-pa+)
  (let ((b-not-smc 0))
    (declare (type u64 b-not-smc))
    (emit (a64-mrs-esr-el3 10))
    (emit-imm64 12 +va-el3-shared+)
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x17))
    (setq b-not-smc *emit-pc*)
    (emit (a64-b-ne 0))
    ;; SMC #0x33: read EL3 VA alias #x00C09000, XOR with x0, record & ERET
    (emit (a64-strw 10 12 +off-smc-esr+))
    (emit (a64-ldrw 13 12 +off-smc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-smc-cnt+))
    (emit-imm64 14 +va-el3-secret+)
    (emit (a64-ldrw 15 14 0))
    (emit (a64-strw 15 12 +off-smc-secret+))
    (emit (a64-eor-w 0 0 15))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    ;; Unexpected EL3 fault
    (patch-b-ne b-not-smc *emit-pc*)
    (emit-fault-park +va-el3-shared+ (a64-mrs-esr-el3 11))))

(defun emit-el2 ()
  ;; NS EL2h entry: record CurrentEL, enable EL2 Stage-1 MMU, test AT S1E2R,
  ;; install VBAR_EL2, set HCR_EL2.RW=1, and ERET to NS EL1h.
  (emit-at +el2-boot-pa+)
  (emit (a64-mrs-currentel 10))
  (emit-imm32 11 +shared-pa+)
  (emit (a64-strw 10 11 +off-el2-cur+))
  (emit-imm32 10 +sp-el2-pa+)
  (emit (a64-mov-sp 10))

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

  ;; Live EL2 Stage-1 translation probe via AT S1E2R #x00809000 -> PA #x80039000
  (emit-imm64 10 +va-el2-secret+)
  (emit (a64-at-s1e2r 10))
  (emit +insn-isb+)
  (emit (a64-mrs-par-el1 11))
  (emit-imm64 12 +va-el2-shared+)
  (emit (a64-strx 11 12 +off-par-s1e2r+))

  (emit-imm64 10 +vbar-el2-pa+)
  (emit (a64-msr-vbar-el2 10))
  (emit-imm32 10 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 10))
  (emit-imm32 10 +spsr-el1h+)
  (emit (a64-msr-spsr-el2 10))
  (emit-imm64 10 +el1-boot-pa+)
  (emit (a64-msr-elr-el2 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL2: slot 8 (+0x400) -> HVC handler; all others fault-park
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el2-pa+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm64 10 +el2-hvc-pa+)
          (emit (a64-br 10)))
        (emit-fault-park +va-el2-shared+ (a64-mrs-esr-el2 11))))

  ;; EL2 HVC handler running under live EL2 Stage-1 MMU (x10..x15 only)
  (emit-at +el2-hvc-pa+)
  (let ((b-not-hvc 0))
    (declare (type u64 b-not-hvc))
    (emit (a64-mrs-esr-el2 10))
    (emit-imm64 12 +va-el2-shared+)
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x16))
    (setq b-not-hvc *emit-pc*)
    (emit (a64-b-ne 0))
    ;; HVC #0x22: read EL2 VA alias #x00809000, XOR with x0, record & ERET
    (emit (a64-strw 10 12 +off-hvc-esr+))
    (emit (a64-ldrw 13 12 +off-hvc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-hvc-cnt+))
    (emit-imm64 14 +va-el2-secret+)
    (emit (a64-ldrw 15 14 0))
    (emit (a64-strw 15 12 +off-hvc-secret+))
    (emit (a64-eor-w 0 0 15))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    ;; Unexpected EL2 fault
    (patch-b-ne b-not-hvc *emit-pc*)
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

  ;; High-VA EL1h setup: install VBAR_EL1/SP_EL1, drop to NS EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit-imm64 10 +va-el0-sp+)
  (emit (a64-msr-sp-el0 10))
  (emit-imm32 10 +tpidrro-tag+)
  (emit (a64-msr-tpidrro-el0 10))
  (emit-imm32 10 +spsr-el0t+)
  (emit (a64-msr-spsr-el1 10))
  (emit-imm64 10 +va-el0-code+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL1: slot 8 (+0x400) -> sync handler; all others fault-park
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm64 10 +va-el1-sync+)
          (emit (a64-br 10)))
        (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

  ;; High-VA EL1 synchronous handler (never unmask IRQ before ERET)
  (emit-at +el1-sync-pa+)
  (let ((b-not-svc 0) (b-not-1 0) (b-not-2 0))
    (declare (type u64 b-not-svc b-not-1 b-not-2))
    (emit (a64-mrs-esr-el1 10))
    (emit-imm64 12 +va-shared+)
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x15))
    (setq b-not-svc *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Record SVC count & ESR
    (emit (a64-strw 10 12 +off-svc-esr+))
    (emit (a64-ldrw 13 12 +off-svc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-cnt+))

    ;; Dispatch SVC imm16 (x10[15:0])
    (emit (a64-uxth-w 14 10))
    (emit (a64-cmp-w-imm 14 1))
    (setq b-not-1 *emit-pc*)
    (emit (a64-b-ne 0))
    ;; SVC #1 -> nest HVC #0x22 into MMU-enabled NS EL2
    (emit (a64-hvc #x22))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    (patch-b-ne b-not-1 *emit-pc*)
    (emit (a64-cmp-w-imm 14 2))
    (setq b-not-2 *emit-pc*)
    (emit (a64-b-ne 0))
    ;; SVC #2 -> nest SMC #0x33 into MMU-enabled Secure EL3
    (emit (a64-smc #x33))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    ;; Unexpected EL1 fault / unknown SVC
    (patch-b-ne b-not-svc *emit-pc*)
    (patch-b-ne b-not-2 *emit-pc*)
    (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

(defun emit-el0 ()
  ;; Seed EL2 secret physical page (read via EL2 VA alias #x00809000)
  (w32 +el2-secret-pa+ +el2-secret-seed+)

  ;; EL0 uses x19..x21; EL1/EL2/EL3 handlers use x10..x15
  (emit-at +el0-code-pa+)
  (let ((b-fail-1 0) (b-fail-2 0))
    (declare (type u64 b-fail-1 b-fail-2))
    (emit-imm64 19 +va-el0-shared+)
    (emit-imm32 10 0)
    (emit (a64-strw 10 19 +off-el0-cur+))
    (emit (a64-mrs-tpidrro-el0 10))
    (emit (a64-strw 10 19 +off-el0-tpidrro+))

    ;; Call SVC #1 (x0=#x00000155) -> EL1 -> HVC #0x22 -> EL2 returns #xE2155155
    (emit-imm32 0 +el0-arg-hvc+)
    (emit (a64-svc 1))
    (emit (a64-strw 0 19 +off-svc1-ret+))
    (emit-imm32 20 +hvc-reply+)
    (emit (a64-cmp-w 0 20))
    (setq b-fail-1 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Call SVC #2 (x0=#x00000255) -> EL1 -> SMC #0x33 -> EL3 returns #xE3155255
    (emit-imm32 0 +el0-arg-smc+)
    (emit (a64-svc 2))
    (emit (a64-strw 0 19 +off-svc2-ret+))
    (emit-imm32 21 +smc-reply+)
    (emit (a64-cmp-w 0 21))
    (setq b-fail-2 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Success marker and park
    (emit-imm32 10 +done-mark+)
    (emit (a64-strw 10 19 +off-done+))
    (emit (a64-b 0))

    ;; Failure marker and park
    (patch-b-ne b-fail-1 *emit-pc*)
    (patch-b-ne b-fail-2 *emit-pc*)
    (emit-imm32 10 +fail-mark+)
    (emit (a64-strw 10 19 +off-done+))
    (emit (a64-b 0))))

(defun test-horizon-el3-el2-el1-mmu-stack ()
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

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 20000)
                     (= (r32 (+ +shared-pa+ +off-done+)) 0))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL2=8, EL1=4, EL0=0)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el2-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+))
               (r32 (+ +shared-pa+ +off-el0-cur+)))
         '(12 8 4 0))
  (check "EL0 TPIDRRO_EL0 (#xC0001550)"
         (r32 (+ +shared-pa+ +off-el0-tpidrro+)) +tpidrro-tag+)
  (check "EL3 AT S1E3R PAR_EL1 (F=0, PA=#x7C012000, NS=0, Attr=#xFF)"
         (r64 (+ +shared-pa+ +off-par-s1e3r+)) +par-s1e3r-want+)
  (check "EL2 AT S1E2R PAR_EL1 (F=0, PA=#x80039000, NS=1, Attr=#xFF)"
         (r64 (+ +shared-pa+ +off-par-s1e2r+)) +par-s1e2r-want+)
  (check "HVC #0x22 under live EL2 MMU (cnt=1, EC=#x16, secret=#xE2155000)"
         (list (r32 (+ +shared-pa+ +off-hvc-cnt+))
               (ash (r32 (+ +shared-pa+ +off-hvc-esr+)) -26)
               (r32 (+ +shared-pa+ +off-hvc-secret+)))
         (list 1 #x16 +el2-secret-seed+))
  (check "SMC #0x33 under live EL3 MMU (cnt=1, EC=#x17, secret=#xE3155000)"
         (list (r32 (+ +shared-pa+ +off-smc-cnt+))
               (ash (r32 (+ +shared-pa+ +off-smc-esr+)) -26)
               (r32 (+ +shared-pa+ +off-smc-secret+)))
         (list 1 #x17 +el3-secret-seed+))
  (check "nested SVC->HVC and SVC->SMC dispatch (svc-cnt=2, replies)"
         (list (r32 (+ +shared-pa+ +off-svc-cnt+))
               (ash (r32 (+ +shared-pa+ +off-svc-esr+)) -26)
               (r32 (+ +shared-pa+ +off-svc1-ret+))
               (r32 (+ +shared-pa+ +off-svc2-ret+)))
         (list 2 #x15 +hvc-reply+ +smc-reply+))
  (check "zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el3-el2-el1-mmu-stack)
(format t "nx_ccplex_horizon_el3_el2_el1_mmu_stack: all passed~%")
