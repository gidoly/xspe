;;;; ccplex_horizon_asid_switch.lisp - Slice 132: Horizon Kernel Multi-Process
;;;;   ASID Context Switch (TTBR0_EL1 ASID 1 <-> ASID 2 + Per-Process
;;;;   TPIDRRO_EL0 + Remap + TLBI ASIDE1 + DSB ISH + ISB).
;;;;   - Core 0 boots in Secure EL3 (SecMon) at TZRAM (+tzram+ = #x7C010000):
;;;;     1. Sets CNTFRQ_EL0=19200000, HCR_EL2.RW=1 (#x80000000), SCR_EL3=#x501,
;;;;        installs VBAR_EL3, and ERETs to NS EL1h at +el1-entry+ (#x80010000).
;;;;   - NS EL1h (Horizon Kernel):
;;;;     1. Builds 4 KiB-granule translation tables (T0SZ=25, T1SZ=25, MAIR_EL1):
;;;;        - Process A (ASID=1 in TTBR0_EL1[63:48]) maps user VA #x00400000 (code RO,
;;;;          nG=1), #x00401000 (TLS/data RW, nG=1, init #xAAAA0001), #x00402000
;;;;          (stack RW, nG=1), plus temporary boot identity page at #x80010000.
;;;;        - Process B (ASID=2 in TTBR0_EL1[63:48]) maps the EXACT SAME user VAs
;;;;          #x00400000/#x00401000/#x00402000 (nG=1) to distinct physical pages
;;;;          (TLS/data init #xBBBB0002).
;;;;        - TTBR1_EL1 maps kernel high-half VA #xFFFFFFFF80000000 (L1[#x1FE])
;;;;          globally (nG=0), including +pt0a-l3-lo+ for direct PTE remapping.
;;;;     2. Enables SCTLR_EL1.M=1 (C=1, I=1), branches to high-half VA
;;;;        #xFFFFFFFF80010400, records high-half PC via ADR, installs VBAR_EL1,
;;;;        sets TPIDRRO_EL0=#x00401000, CPACR_EL1.FPEN=3, ERETs to Process A.
;;;;   - Process A (ASID=1) -> SVC #0x18 -> kernel saves A's context (ELR_EL1,
;;;;     SP_EL0, SPSR_EL1, x0..x3), switches TTBR0_EL1 to ASID=2 + ISB, updates
;;;;     TPIDRRO_EL0, ERETs to Process B at the exact same VA #x00400000.
;;;;   - Process B (ASID=2) reads #xBBBB0002 (no stale TLB collision with A),
;;;;     writes #xBBBB2222, invokes SVC #0x18 -> kernel switches back to ASID=1
;;;;     and restores Process A's context.
;;;;   - Process A (ASID=1) verifies #x00401000 still holds #xAAAA1111, invokes
;;;;     SVC #0x07 -> kernel remaps A's #x00401000 PTE to +proc-a-remap-pa+
;;;;     (#xCCCC3333), issues DSB ISH + TLBI ASIDE1 (ASID=1) + DSB ISH + ISB,
;;;;     reads #x00401000 to verify #xCCCC3333, records #xCAFE1320, halts.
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
(defconstant +tzram+          #x7C010000)
(defconstant +vbar-el3+       #x7C011000)
(defconstant +sp-el3+         #x7C013000)

;; Physical DRAM layout
(defconstant +el1-entry+      #x80010000)
(defconstant +el1-high-pa+    #x80010400)
(defconstant +vbar-el1-pa+    #x80014000)
(defconstant +sp-el1-pa+      #x80018000)
(defconstant +shared-pa+      #x80020000)

(defconstant +proc-a-code-pa+ #x80030000)
(defconstant +proc-a-tls-pa+  #x80031000)
(defconstant +proc-a-stk-pa+  #x80032000)
(defconstant +proc-b-code-pa+ #x80034000)
(defconstant +proc-b-tls-pa+  #x80035000)
(defconstant +proc-b-stk-pa+  #x80036000)
(defconstant +proc-a-remap-pa+ #x80038000)

;; 4 KiB-granule Stage-1 page tables
(defconstant +pt0a-l1+        #x80040000)
(defconstant +pt0a-l2-lo+     #x80041000)
(defconstant +pt0a-l3-lo+     #x80042000)
(defconstant +pt0a-l2-id+     #x80043000)
(defconstant +pt0a-l3-id+     #x80044000)
(defconstant +pt1-l1+         #x80048000)
(defconstant +pt1-l2+         #x80049000)
(defconstant +pt1-l3+         #x8004A000)
(defconstant +pt0b-l1+        #x80050000)
(defconstant +pt0b-l2-lo+     #x80051000)
(defconstant +pt0b-l3-lo+     #x80052000)

;; Virtual addresses
(defconstant +va-el1-high+    #xFFFFFFFF80010400)
(defconstant +va-vbar-el1+    #xFFFFFFFF80014000)
(defconstant +va-sp-el1+      #xFFFFFFFF80018000)
(defconstant +va-shared+      #xFFFFFFFF80020000)
(defconstant +va-pt0a-l3-lo+  #xFFFFFFFF80042000)
(defconstant +va-user-code+   #x0000000000400000)
(defconstant +va-user-tls+    #x0000000000401000)
(defconstant +va-user-sp+     #x0000000000403000)

;; Page-table descriptor attributes (4 KiB granule, AttrIndx=0 Normal WB, SH=3 IS, AF=1)
(defconstant +pte-table+      #x003)
(defconstant +pte-el1-rw+     #x703) ; AP=00 (EL1 RW, EL0 none), nG=0 (global)
(defconstant +pte-el1-ro+     #x783) ; AP=10 (EL1 RO, EL0 none), nG=0 (global)
(defconstant +pte-el0-rw-ng+  #xF43) ; AP=01 (EL1 RW, EL0 RW), nG=1 (ASID-tagged)
(defconstant +pte-el0-ro-ng+  #xFC3) ; AP=11 (EL1 RO, EL0 RO), nG=1 (ASID-tagged)

;; ASID-tagged TTBR0_EL1 values (8-bit ASID in [55:48] with TCR_EL1.AS=0)
(defconstant +asid-a+         1)
(defconstant +asid-b+         2)
(defconstant +ttbr0-a+        #x0001000080040000)
(defconstant +ttbr0-b+        #x0002000080050000)

;; System register constants
(defconstant +cntfrq-19m2+    19200000)
(defconstant +tcr-val+        #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=0 (8-bit)
(defconstant +mair-val+       #x00000000000000FF) ; AttrIndx0 = Normal WB RA/WA
(defconstant +sctlr-on+       #x00001005)         ; M=1, C=1, I=1
(defconstant +cpacr-fpen+     #x00300000)         ; FPEN=3
(defconstant +scr-el3-ns+     #x00000501)         ; NS=1, HCE=1, RW=1
(defconstant +hcr-el2-rw+     #x80000000)         ; RW=1

;; Expected protocol markers
(defconstant +proc-a-init+    #xAAAA0001)
(defconstant +proc-a-mark+    #xAAAA1111)
(defconstant +proc-b-init+    #xBBBB0002)
(defconstant +proc-b-mark+    #xBBBB2222)
(defconstant +proc-a-remapped+ #xCCCC3333)
(defconstant +done-mark+      #xCAFE1320)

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
(defun a64-adr (rd imm21)
  (declare (type u32 rd) (type integer imm21))
  (let* ((u (logand imm21 #x1FFFFF))
         (immlo (logand u 3))
         (immhi (ash u -2)))
    (logior #x10000000 (ash immlo 29) (ash immhi 5) rd)))
(defun a64-lsr-x (rd rn shift)
  (declare (type u32 rd rn shift))
  (logior #xD340FC00 (ash (logand shift #x3F) 16) (ash rn 5) rd))
(defun a64-and-x-imm16 (rd rn)
  (declare (type u32 rd rn))
  (logior #xD3403C00 (ash rn 5) rd)) ; UBFX Xd, Xn, #0, #16
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)
  (declare (type integer off-words))
  (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9400000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-svc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-msr-cntfrq-el0 (rt)  (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD51BD060 rt))
(defun a64-mrs-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD53BD060 rt))
(defun a64-msr-cpacr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181040 rt))
(defun a64-msr-vbar-el3 (rt)    (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-vbar-el1 (rt)    (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-scr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-hcr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-spsr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-spsr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-mrs-spsr-el1 (rt)    (declare (type u32 rt)) (logior #xD5384000 rt))
(defun a64-msr-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5384020 rt))
(defun a64-mrs-esr-el1 (rt)     (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-sp-el0 (rt)      (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-mrs-sp-el0 (rt)      (declare (type u32 rt)) (logior #xD5384100 rt))
(defun a64-msr-mair-el1 (rt)    (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-mrs-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5382000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181000 rt))
(defun a64-tlbi-aside1 (rt)     (declare (type u32 rt)) (logior #xD5088740 rt))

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

(defun patch-b-eq (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (let ((off (ash (- target-pa branch-pa) -2)))
    (w32 branch-pa (a64-b-eq off))))

;; Build 4 KiB-granule AArch64 translation tables for ASID=1, ASID=2, and TTBR1
(defun build-page-tables ()
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt0a-l1+    (* i 8)) 0)
    (w64 (+ +pt0a-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0a-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt0a-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0a-l3-id+ (* i 8)) 0)
    (w64 (+ +pt0b-l1+    (* i 8)) 0)
    (w64 (+ +pt0b-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0b-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt1-l1+     (* i 8)) 0)
    (w64 (+ +pt1-l2+     (* i 8)) 0)
    (w64 (+ +pt1-l3+     (* i 8)) 0))
  ;; Process A (ASID=1) TTBR0_EL1: VA #x00400000..#x00402FFF (nG=1)
  (w64 (+ +pt0a-l1+    (* 0 8)) (logior +pt0a-l2-lo+ +pte-table+))
  (w64 (+ +pt0a-l2-lo+ (* 2 8)) (logior +pt0a-l3-lo+ +pte-table+))
  (w64 (+ +pt0a-l3-lo+ (* 0 8)) (logior +proc-a-code-pa+ +pte-el0-ro-ng+))
  (w64 (+ +pt0a-l3-lo+ (* 1 8)) (logior +proc-a-tls-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0a-l3-lo+ (* 2 8)) (logior +proc-a-stk-pa+  +pte-el0-rw-ng+))
  ;; Process A temporary boot identity page at #x80010000 (EL1 RO, global)
  (w64 (+ +pt0a-l1+    (* 2 8))    (logior +pt0a-l2-id+ +pte-table+))
  (w64 (+ +pt0a-l2-id+ (* 0 8))    (logior +pt0a-l3-id+ +pte-table+))
  (w64 (+ +pt0a-l3-id+ (* #x10 8)) (logior +el1-entry+ +pte-el1-ro+))
  ;; Process B (ASID=2) TTBR0_EL1: EXACT SAME VA #x00400000..#x00402FFF (nG=1)
  (w64 (+ +pt0b-l1+    (* 0 8)) (logior +pt0b-l2-lo+ +pte-table+))
  (w64 (+ +pt0b-l2-lo+ (* 2 8)) (logior +pt0b-l3-lo+ +pte-table+))
  (w64 (+ +pt0b-l3-lo+ (* 0 8)) (logior +proc-b-code-pa+ +pte-el0-ro-ng+))
  (w64 (+ +pt0b-l3-lo+ (* 1 8)) (logior +proc-b-tls-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0b-l3-lo+ (* 2 8)) (logior +proc-b-stk-pa+  +pte-el0-rw-ng+))
  ;; Kernel TTBR1_EL1 (T1SZ=25): VA #xFFFFFFFF_80000000 is L1[#x1FE] (510)
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+ +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+ +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-entry+   +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x17 8))  (logior #x80017000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+))
  ;; Map Process A's L3 table into kernel high-half for live PTE remap
  (w64 (+ +pt1-l3+ (* #x42 8))  (logior +pt0a-l3-lo+  +pte-el1-rw+)))

;; Secure EL3 (SecMon) entry at +tzram+
(defun emit-el3-secmon ()
  (emit-at +tzram+)
  (emit-imm32 0 +sp-el3+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 0))
  (emit-imm32 0 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 +vbar-el3+)
  (emit (a64-msr-vbar-el3 0))
  (emit-imm32 0 #x3C5)                ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-entry+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

;; NS EL1h boot stub (identity PA/VA): enable split MMU with ASID=1, jump high
(defun emit-el1-boot ()
  (emit-at +el1-entry+)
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
  (emit-imm64 5 +va-el1-high+)
  (emit (a64-br 5)))

;; NS EL1h high-half Horizon kernel setup at VA +va-el1-high+
(defun emit-el1-high ()
  (emit-at +el1-high-pa+)
  (emit-imm64 20 +va-shared+)
  ;; Record actual executing high-half PC via ADR x1, .
  (emit (a64-adr 1 0))
  (emit (a64-strw 1 20 #x0C))
  (emit (a64-lsr-x 2 1 32))
  (emit (a64-strw 2 20 #x10))
  ;; Install high-half VBAR_EL1 and SP_EL1
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit-imm64 0 +va-sp-el1+)
  (emit (a64-mov-sp 0))
  ;; Configure TLS pointer & FP/SIMD access
  (emit-imm64 0 +va-user-tls+)
  (emit (a64-msr-tpidrro-el0 0))
  (emit-imm32 0 +cpacr-fpen+)
  (emit (a64-msr-cpacr-el1 0))
  ;; Drop to EL0t Process A (ASID=1) at VA #x00400000
  (emit-imm64 0 +va-user-sp+)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 #x3C0)                ; SPSR_EL1: EL0t, DAIF masked
  (emit (a64-msr-spsr-el1 0))
  (emit-imm64 0 +va-user-code+)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

;; NS EL1h vector table at VA +va-vbar-el1+ (PA +vbar-el1-pa+)
(defun emit-el1-vectors ()
  ;; +0x200: Current EL SPx sync (unexpected fault)
  (emit-at (+ +vbar-el1-pa+ #x200))
  (emit-imm64 20 +va-shared+)
  (emit (a64-ldrw 21 20 #x04))
  (emit (a64-addw-imm 21 21 1))
  (emit (a64-strw 21 20 #x04))
  (emit (a64-mrs-esr-el1 21))
  (emit (a64-strw 21 20 #x08))
  (emit +insn-wfi+)

  ;; +0x400: Lower-EL AArch64 sync (SVC #0x18 yield, SVC #0x07 exit)
  (emit-at (+ +vbar-el1-pa+ #x400))
  (emit-imm64 20 +va-shared+)
  (emit (a64-mrs-esr-el1 10))
  (emit (a64-and-x-imm16 10 10))
  (let ((b-yield 0) (b-exit 0) (b-b 0)
        (lbl-yield 0) (lbl-b 0) (lbl-exit 0))
    (emit (a64-cmp-w-imm 10 #x18))
    (setq b-yield *emit-pc*)
    (emit 0)
    (emit (a64-cmp-w-imm 10 #x07))
    (setq b-exit *emit-pc*)
    (emit 0)
    ;; Unexpected SVC -> record ISS and halt
    (emit (a64-strw 10 20 #x08))
    (emit +insn-wfi+)

    ;; lbl_yield (SVC #0x18)
    (setq lbl-yield *emit-pc*)
    (emit (a64-ldrw 11 20 #x20))      ; w11 = yield_count
    (emit (a64-cmp-w-imm 11 1))
    (setq b-b *emit-pc*)
    (emit 0)

    ;; yield_count == 0: Process A (ASID=1) -> Process B (ASID=2)
    (emit-imm32 12 1)
    (emit (a64-strw 12 20 #x20))      ; yield_count = 1
    (emit (a64-mrs-ttbr0-el1 12))
    (emit (a64-lsr-x 12 12 48))
    (emit (a64-strw 12 20 #x34))      ; asid_seen_first = 1
    (emit (a64-strw 0 20 #x14))       ; [shared+14] = A init read
    (emit (a64-mrs-tpidrro-el0 12))
    (emit (a64-strw 12 20 #x2C))      ; [shared+2C] = A TPIDRRO_EL0
    ;; Save Process A context (ELR_EL1, SP_EL0, SPSR_EL1, x0..x3)
    (emit (a64-mrs-elr-el1 12))
    (emit (a64-strx 12 20 #x40))
    (emit (a64-mrs-sp-el0 12))
    (emit (a64-strx 12 20 #x48))
    (emit (a64-mrs-spsr-el1 12))
    (emit (a64-strx 12 20 #x50))
    (emit (a64-strx 0 20 #x58))
    (emit (a64-strx 1 20 #x60))
    (emit (a64-strx 2 20 #x68))
    (emit (a64-strx 3 20 #x70))
    ;; Switch TTBR0_EL1 to Process B (ASID=2) + ISB
    (emit-imm64 12 +ttbr0-b+)
    (emit (a64-msr-ttbr0-el1 12))
    (emit +insn-isb+)
    ;; Set Process B TPIDRRO_EL0, SP_EL0, SPSR_EL1, ELR_EL1 -> same VA #x00400000
    (emit-imm64 12 +va-user-tls+)
    (emit (a64-msr-tpidrro-el0 12))
    (emit-imm64 12 +va-user-sp+)
    (emit (a64-msr-sp-el0 12))
    (emit-imm32 12 #x3C0)
    (emit (a64-msr-spsr-el1 12))
    (emit-imm64 12 +va-user-code+)
    (emit (a64-msr-elr-el1 12))
    (emit +insn-isb+)
    (emit +insn-eret+)

    ;; lbl_b (yield_count == 1): Process B (ASID=2) -> Process A (ASID=1)
    (setq lbl-b *emit-pc*)
    (emit-imm32 12 2)
    (emit (a64-strw 12 20 #x20))      ; yield_count = 2
    (emit (a64-mrs-ttbr0-el1 12))
    (emit (a64-lsr-x 12 12 48))
    (emit (a64-strw 12 20 #x38))      ; asid_seen_second = 2
    (emit (a64-strw 0 20 #x18))       ; [shared+18] = B init read
    (emit (a64-mrs-tpidrro-el0 12))
    (emit (a64-strw 12 20 #x30))      ; [shared+30] = B TPIDRRO_EL0
    ;; Save Process B context
    (emit (a64-mrs-elr-el1 12))
    (emit (a64-strx 12 20 #x80))
    (emit (a64-mrs-sp-el0 12))
    (emit (a64-strx 12 20 #x88))
    (emit (a64-mrs-spsr-el1 12))
    (emit (a64-strx 12 20 #x90))
    ;; Switch TTBR0_EL1 back to Process A (ASID=1) + ISB
    (emit-imm64 12 +ttbr0-a+)
    (emit (a64-msr-ttbr0-el1 12))
    (emit +insn-isb+)
    ;; Restore Process A context (ELR_EL1, SP_EL0, SPSR_EL1, x0..x3)
    (emit (a64-ldrx 12 20 #x40))
    (emit (a64-msr-elr-el1 12))
    (emit (a64-ldrx 12 20 #x48))
    (emit (a64-msr-sp-el0 12))
    (emit (a64-ldrx 12 20 #x50))
    (emit (a64-msr-spsr-el1 12))
    (emit-imm64 12 +va-user-tls+)
    (emit (a64-msr-tpidrro-el0 12))
    (emit (a64-ldrx 0 20 #x58))
    (emit (a64-ldrx 1 20 #x60))
    (emit (a64-ldrx 2 20 #x68))
    (emit (a64-ldrx 3 20 #x70))
    (emit +insn-isb+)
    (emit +insn-eret+)

    ;; lbl_exit (SVC #0x07): verify Process A preserved value, remap, TLBI ASIDE1
    (setq lbl-exit *emit-pc*)
    (emit-imm32 12 1)
    (emit (a64-strw 12 20 #x24))      ; exit_count = 1
    (emit (a64-mrs-ttbr0-el1 12))
    (emit (a64-lsr-x 12 12 48))
    (emit (a64-strw 12 20 #x3C))      ; asid_seen_third = 1
    (emit (a64-strw 0 20 #x1C))       ; [shared+1C] = A preserved read
    ;; Remap Process A's VA #x00401000 (L3[1]) to +proc-a-remap-pa+ (nG=1, EL0 RW)
    (emit-imm64 11 +va-pt0a-l3-lo+)
    (emit-imm64 12 (logior +proc-a-remap-pa+ +pte-el0-rw-ng+))
    (emit (a64-strx 12 11 8))
    ;; Invalidate TLB entries for ASID=1: DSB ISH, TLBI ASIDE1, DSB ISH, ISB
    (emit +insn-dsb-ish+)
    (emit-imm64 12 (ash +asid-a+ 48))
    (emit (a64-tlbi-aside1 12))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    ;; Read VA #x00401000 under ASID=1 -> must see #xCCCC3333 (remapped page!)
    (emit-imm64 11 +va-user-tls+)
    (emit (a64-ldrw 12 11 0))
    (emit (a64-strw 12 20 #x28))
    ;; Record completion marker and halt
    (emit-imm32 12 +done-mark+)
    (emit (a64-strw 12 20 #x00))
    (emit +insn-wfi+)

    (patch-b-eq b-yield lbl-yield)
    (patch-b-eq b-exit  lbl-exit)
    (patch-b-eq b-b     lbl-b)))

;; Process A (ASID=1) at VA #x00400000 (PA +proc-a-code-pa+)
(defun emit-proc-a ()
  (emit-at +proc-a-code-pa+)
  (emit (a64-mrs-tpidrro-el0 1))      ; x1 = #x00401000
  (emit (a64-ldrw 0 1 0))             ; w0 = #xAAAA0001
  (emit-imm32 2 +proc-a-mark+)
  (emit (a64-strw 2 1 0))             ; [0x00401000] = #xAAAA1111
  (emit (a64-svc #x18))               ; yield to Process B
  (emit (a64-ldrw 0 1 0))             ; re-read [0x00401000] -> must be #xAAAA1111
  (emit (a64-svc #x07))               ; exit process with w0
  (emit (a64-b 0)))

;; Process B (ASID=2) at EXACT SAME VA #x00400000 (PA +proc-b-code-pa+)
(defun emit-proc-b ()
  (emit-at +proc-b-code-pa+)
  (emit (a64-mrs-tpidrro-el0 1))      ; x1 = #x00401000
  (emit (a64-ldrw 0 1 0))             ; w0 = #xBBBB0002 (no stale TLB collision!)
  (emit-imm32 2 +proc-b-mark+)
  (emit (a64-strw 2 1 0))             ; [0x00401000] = #xBBBB2222
  (emit (a64-svc #x18))               ; yield back to Process A
  (emit (a64-b 0)))

(defun test-horizon-asid-switch ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  ;; Seed distinct physical pages mapped at identical user VA #x00401000
  (w32 +proc-a-tls-pa+   +proc-a-init+)
  (w32 +proc-b-tls-pa+   +proc-b-init+)
  (w32 +proc-a-remap-pa+ +proc-a-remapped+)

  (build-page-tables)
  (emit-el3-secmon)
  (emit-el1-boot)
  (emit-el1-high)
  (emit-el1-vectors)
  (emit-proc-a)
  (emit-proc-b)

  ;; Power on Core 0 at +tzram+ (Secure EL3)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 800) (/= (r32 +shared-pa+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  (check "completion marker set with zero unexpected EL1 faults"
         (list (r32 +shared-pa+) (r32 (+ +shared-pa+ #x04)) (r32 (+ +shared-pa+ #x08)))
         (list +done-mark+ 0 0))

  (check "kernel executed at high-half TTBR1 VA"
         (list (r32 (+ +shared-pa+ #x10)) (r32 (+ +shared-pa+ #x0C)))
         (list #xFFFFFFFF #x80010410))

  (check "ASID 1 and ASID 2 isolated at identical VA #x00400000/#x00401000"
         (list (r32 (+ +shared-pa+ #x14))
               (r32 (+ +shared-pa+ #x18))
               (r32 (+ +shared-pa+ #x1C))
               (r32 +proc-a-tls-pa+)
               (r32 +proc-b-tls-pa+))
         (list +proc-a-init+ +proc-b-init+ +proc-a-mark+ +proc-a-mark+ +proc-b-mark+))

  (check "ASID sequence, TPIDRRO_EL0, yield and exit counts match"
         (list (r32 (+ +shared-pa+ #x34))
               (r32 (+ +shared-pa+ #x38))
               (r32 (+ +shared-pa+ #x3C))
               (r32 (+ +shared-pa+ #x2C))
               (r32 (+ +shared-pa+ #x30))
               (r32 (+ +shared-pa+ #x20))
               (r32 (+ +shared-pa+ #x24)))
         (list +asid-a+ +asid-b+ +asid-a+ #x00401000 #x00401000 2 1))

  (check "TLBI ASIDE1 made remapped ASID 1 page visible"
         (r32 (+ +shared-pa+ #x28))
         +proc-a-remapped+)

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-asid-switch)
(format t "nx_ccplex_horizon_asid_switch: all passed~%")
