;;;; ccplex_horizon_demand_cow.lisp - Slice 133: Horizon Kernel Live EL0
;;;;   Demand-Paging & Copy-on-Write Fault Recovery (FAR_EL1/ESR_EL1 + TLBI VAE1
;;;;   + DSB ISH + ISB + ERET Retry without advancing ELR_EL1).
;;;;   - Core 0 boots in Secure EL3 (SecMon) at TZRAM (+tzram+ = #x7C010000):
;;;;     1. Sets CNTFRQ_EL0=19200000, HCR_EL2.RW=1 (#x80000000), SCR_EL3=#x501,
;;;;        installs VBAR_EL3, and ERETs to NS EL1h at +el1-entry+ (#x80010000).
;;;;   - NS EL1h (Horizon Kernel):
;;;;     1. Builds 4 KiB-granule split translation tables (T0SZ=25, T1SZ=25,
;;;;        MAIR_EL1, ASID=1 in TTBR0_EL1[55:48]):
;;;;        - VA #x00400000: EL0 user code (RO, nG=1) -> +proc-code-pa+
;;;;        - VA #x00401000: EL0 TLS/data  (RW, nG=1) -> +proc-tls-pa+
;;;;        - VA #x00402000: EL0 stack     (RW, nG=1) -> +proc-stk-pa+
;;;;        - VA #x00403000: UNMAPPED (L3[3] = 0) for demand-paging fault
;;;;        - VA #x00404000: EL0 RO (AP=11, nG=1) -> +cow-shared-pa+ (#xC000FFEE)
;;;;          for copy-on-write permission fault
;;;;        - TTBR1_EL1 maps kernel high-half VA #xFFFFFFFF80000000 (L1[#x1FE])
;;;;          globally (nG=0), including +pt0-l3-lo+, +cow-shared-pa+ (RO), and
;;;;          +cow-priv-pa+ (RW).
;;;;     2. Enables SCTLR_EL1.M=1 (C=1, I=1), branches to high-half VA
;;;;        #xFFFFFFFF80010400, records high-half PC via ADR, installs VBAR_EL1,
;;;;        sets TPIDRRO_EL0=#x00401000, CPACR_EL1.FPEN=3, ERETs to EL0t.
;;;;   - Scenario 1 (Demand-Paging on #x00403000): EL0t executes LDR w2, [x3]
;;;;     at unmapped VA #x00403000 -> Data Abort from Lower EL (EC=#x24,
;;;;     DFSC=#x07 Level-3 Translation Fault, WnR=0, FAR_EL1=#x00403000) ->
;;;;     kernel maps L3[3] to +demand-pa+ (pre-seeded #xD3A40001), executes
;;;;     DSB ISH + ISB, ERETs without advancing ELR_EL1 -> retry reads
;;;;     #xD3A40001.
;;;;   - Scenario 2 (Copy-on-Write on #x00404000): EL0t reads #xC000FFEE cleanly,
;;;;     then executes STR w4, [x5] (#x55667788) -> Data Abort from Lower EL
;;;;     (EC=#x24, DFSC=#x0F Level-3 Permission Fault, WnR=1,
;;;;     FAR_EL1=#x00404000) -> kernel copies +cow-shared-pa+ to +cow-priv-pa+,
;;;;     updates L3[4] to EL0 RW (AP=01), executes DSB ISH + TLBI VAE1 + DSB ISH
;;;;     + ISB, ERETs without advancing ELR_EL1 -> retry writes #x55667788 to
;;;;     private page while shared PA #x80037000 stays untouched (#xC000FFEE).
;;;;   - EL0t reads back #x55667788 and invokes SVC #0x07 (svcExitProcess).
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

(defconstant +proc-code-pa+   #x80030000)
(defconstant +proc-tls-pa+    #x80031000)
(defconstant +proc-stk-pa+    #x80032000)
(defconstant +demand-pa+      #x80036000)
(defconstant +cow-shared-pa+  #x80037000)
(defconstant +cow-priv-pa+    #x80038000)

;; 4 KiB-granule Stage-1 page tables
(defconstant +pt0-l1+         #x80040000)
(defconstant +pt0-l2-lo+      #x80041000)
(defconstant +pt0-l3-lo+      #x80042000)
(defconstant +pt0-l2-id+      #x80043000)
(defconstant +pt0-l3-id+      #x80044000)
(defconstant +pt1-l1+         #x80048000)
(defconstant +pt1-l2+         #x80049000)
(defconstant +pt1-l3+         #x8004A000)

;; Virtual addresses
(defconstant +va-el1-high+    #xFFFFFFFF80010400)
(defconstant +va-vbar-el1+    #xFFFFFFFF80014000)
(defconstant +va-sp-el1+      #xFFFFFFFF80018000)
(defconstant +va-shared+      #xFFFFFFFF80020000)
(defconstant +va-cow-shared+  #xFFFFFFFF80037000)
(defconstant +va-cow-priv+    #xFFFFFFFF80038000)
(defconstant +va-pt0-l3-lo+   #xFFFFFFFF80042000)

(defconstant +va-user-code+   #x0000000000400000)
(defconstant +va-user-tls+    #x0000000000401000)
(defconstant +va-user-sp+     #x0000000000402800)
(defconstant +va-user-demand+ #x0000000000403000)
(defconstant +va-user-cow+    #x0000000000404000)

;; Page-table descriptor attributes (4 KiB granule, AttrIndx=0 Normal WB, SH=3 IS, AF=1)
(defconstant +pte-table+      #x003)
(defconstant +pte-el1-rw+     #x703) ; AP=00 (EL1 RW, EL0 none), nG=0 (global)
(defconstant +pte-el1-ro+     #x783) ; AP=10 (EL1 RO, EL0 none), nG=0 (global)
(defconstant +pte-el0-rw-ng+  #xF43) ; AP=01 (EL1 RW, EL0 RW), nG=1 (ASID-tagged)
(defconstant +pte-el0-ro-ng+  #xFC3) ; AP=11 (EL1 RO, EL0 RO), nG=1 (ASID-tagged)

;; ASID-tagged TTBR0_EL1 value (8-bit ASID=1 in [55:48] with TCR_EL1.AS=0)
(defconstant +asid-a+         1)
(defconstant +ttbr0-a+        #x0001000080040000)

;; System register constants
(defconstant +cntfrq-19m2+    19200000)
(defconstant +tcr-val+        #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=0 (8-bit)
(defconstant +mair-val+       #x00000000000000FF) ; AttrIndx0 = Normal WB RA/WA
(defconstant +sctlr-on+       #x00001005)         ; M=1, C=1, I=1
(defconstant +cpacr-fpen+     #x00300000)         ; FPEN=3
(defconstant +scr-el3-ns+     #x00000501)         ; NS=1, HCE=1, RW=1
(defconstant +hcr-el2-rw+     #x80000000)         ; RW=1

;; Protocol markers & test payloads
(defconstant +demand-seed+    #xD3A40001)
(defconstant +cow-seed+       #xC000FFEE)
(defconstant +cow-write+      #x55667788)
(defconstant +done-mark+      #xCAFE1330)

;; Exception syndrome constants
(defconstant +ec-svc-a64+     #x15)
(defconstant +ec-dabt-lo+     #x24)
(defconstant +dfsc-trans-l3+  #x07)
(defconstant +dfsc-perm-l3+   #x0F)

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
(defun a64-ubfx-x (rd rn lsb width)
  (declare (type u32 rd rn lsb width))
  (let ((immr (logand lsb #x3F))
        (imms (logand (+ lsb width -1) #x3F)))
    (logior #xD3400000 (ash immr 16) (ash imms 10) (ash rn 5) rd)))
(defun a64-and-x-imm16 (rd rn)
  (declare (type u32 rd rn))
  (a64-ubfx-x rd rn 0 16))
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
(defun a64-b-ne (off-words)
  (declare (type integer off-words))
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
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
(defun a64-msr-cpacr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181040 rt))
(defun a64-msr-vbar-el3 (rt)    (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-vbar-el1 (rt)    (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-scr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-hcr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-spsr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-spsr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)     (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-mrs-far-el1 (rt)     (declare (type u32 rt)) (logior #xD5386000 rt))
(defun a64-msr-sp-el0 (rt)      (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-mair-el1 (rt)    (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181000 rt))
(defun a64-tlbi-vae1 (rt)       (declare (type u32 rt)) (logior #xD5088720 rt))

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

(defun patch-b-ne (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (let ((off (ash (- target-pa branch-pa) -2)))
    (w32 branch-pa (a64-b-ne off))))

;; Build 4 KiB-granule AArch64 translation tables for ASID=1 and kernel TTBR1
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
  ;; User Process (ASID=1) TTBR0_EL1
  (w64 (+ +pt0-l1+    (* 0 8)) (logior +pt0-l2-lo+ +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8)) (logior +pt0-l3-lo+ +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 0 8)) (logior +proc-code-pa+  +pte-el0-ro-ng+))
  (w64 (+ +pt0-l3-lo+ (* 1 8)) (logior +proc-tls-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 2 8)) (logior +proc-stk-pa+   +pte-el0-rw-ng+))
  ;; L3[3] (#x00403000) intentionally left 0 -> demand-paging L3 translation fault
  (w64 (+ +pt0-l3-lo+ (* 3 8)) 0)
  ;; L3[4] (#x00404000) initially EL0 RO -> copy-on-write L3 permission fault
  (w64 (+ +pt0-l3-lo+ (* 4 8)) (logior +cow-shared-pa+ +pte-el0-ro-ng+))
  ;; Temporary boot identity page at #x80010000 (EL1 RO, global)
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+ +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+ +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-entry+ +pte-el1-ro+))
  ;; Kernel TTBR1_EL1 (T1SZ=25): VA #xFFFFFFFF_80000000 is L1[#x1FE] (510)
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+ +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+ +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-entry+     +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+   +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x17 8))  (logior #x80017000      +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+     +pte-el1-rw+))
  ;; Map shared COW source (RO), private COW dest (RW), and user L3 table (RW)
  (w64 (+ +pt1-l3+ (* #x37 8))  (logior +cow-shared-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x38 8))  (logior +cow-priv-pa+   +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x42 8))  (logior +pt0-l3-lo+     +pte-el1-rw+)))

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
  ;; Drop to EL0t at VA #x00400000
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
  ;; +0x200: Current EL SPx sync (unexpected EL1 fault)
  (emit-at (+ +vbar-el1-pa+ #x200))
  (emit-imm64 20 +va-shared+)
  (emit (a64-ldrw 21 20 #x04))
  (emit (a64-addw-imm 21 21 1))
  (emit (a64-strw 21 20 #x04))
  (emit (a64-mrs-esr-el1 21))
  (emit (a64-strw 21 20 #x08))
  (emit +insn-wfi+)

  ;; +0x400: Lower-EL AArch64 sync (SVC #0x07 exit, Data Abort demand/COW)
  (emit-at (+ +vbar-el1-pa+ #x400))
  (emit-imm64 20 +va-shared+)
  (emit (a64-mrs-esr-el1 10))
  (emit (a64-ubfx-x 11 10 26 6))       ; x11 = EC
  (let ((b-svc 0) (b-dabt 0) (b-exit 0) (b-demand 0) (b-cow 0)
        (b-copy 0) (lbl-svc 0) (lbl-dabt 0) (lbl-demand 0) (lbl-cow 0)
        (lbl-copy 0) (lbl-unexp 0))
    (emit (a64-cmp-w-imm 11 +ec-svc-a64+))
    (setq b-svc *emit-pc*)
    (emit 0)
    (emit (a64-cmp-w-imm 11 +ec-dabt-lo+))
    (setq b-dabt *emit-pc*)
    (emit 0)

    ;; lbl_unexp: unexpected sync exception
    (setq lbl-unexp *emit-pc*)
    (emit (a64-ldrw 12 20 #x04))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 20 #x04))
    (emit (a64-strw 10 20 #x08))
    (emit +insn-wfi+)

    ;; lbl_svc: handle SVC #0x07 (svcExitProcess)
    (setq lbl-svc *emit-pc*)
    (emit (a64-and-x-imm16 12 10))
    (emit (a64-cmp-w-imm 12 #x07))
    (setq b-exit *emit-pc*)
    (emit 0)
    (emit (a64-ldrw 12 20 #x04))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 20 #x04))
    (emit (a64-strw 10 20 #x08))
    (emit +insn-wfi+)

    ;; lbl_dabt: Data Abort from Lower EL (EC=#x24)
    (setq lbl-dabt *emit-pc*)
    (emit (a64-ubfx-x 12 10 0 6))      ; w12 = DFSC
    (emit (a64-mrs-far-el1 13))        ; x13 = FAR_EL1
    (emit (a64-cmp-w-imm 12 +dfsc-trans-l3+))
    (setq b-demand *emit-pc*)
    (emit 0)
    (emit (a64-cmp-w-imm 12 +dfsc-perm-l3+))
    (setq b-cow *emit-pc*)
    (emit 0)
    (emit (a64-b (ash (- lbl-unexp *emit-pc*) -2)))

    ;; lbl_demand (DFSC=#x07): map L3[3] -> +demand-pa+ (EL0 RW, nG=1), ERET retry
    (setq lbl-demand *emit-pc*)
    (emit (a64-ldrw 14 20 #x14))
    (emit (a64-addw-imm 14 14 1))
    (emit (a64-strw 14 20 #x14))       ; demand_fault_count++
    (emit (a64-strw 10 20 #x18))       ; demand_esr
    (emit (a64-strw 13 20 #x1C))       ; demand_far
    (emit-imm64 14 +va-pt0-l3-lo+)
    (emit-imm64 15 (logior +demand-pa+ +pte-el0-rw-ng+))
    (emit (a64-strx 15 14 (* 3 8)))    ; L3[3] = demand page PTE
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)                 ; retry EL0 LDR at unchanged ELR_EL1

    ;; lbl_cow (DFSC=#x0F): copy shared page -> private PA, remap L3[4] RW, TLBI VAE1, ERET retry
    (setq lbl-cow *emit-pc*)
    (emit (a64-ldrw 14 20 #x20))
    (emit (a64-addw-imm 14 14 1))
    (emit (a64-strw 14 20 #x20))       ; cow_fault_count++
    (emit (a64-strw 10 20 #x24))       ; cow_esr
    (emit (a64-strw 13 20 #x28))       ; cow_far
    ;; Copy first 32 bytes (4 qwords) from shared RO page to private RW page
    (emit-imm64 14 +va-cow-shared+)
    (emit-imm64 15 +va-cow-priv+)
    (emit-imm32 16 4)
    (setq lbl-copy *emit-pc*)
    (emit (a64-ldrx 17 14 0))
    (emit (a64-strx 17 15 0))
    (emit (logior #x91000000 (ash 8 10) (ash 14 5) 14)) ; add x14, x14, #8
    (emit (logior #x91000000 (ash 8 10) (ash 15 5) 15)) ; add x15, x15, #8
    (emit (logior #x71000000 (ash 1 10) (ash 16 5) 16)) ; subs w16, w16, #1
    (setq b-copy *emit-pc*)
    (emit 0)
    ;; Update L3[4] to point to private COW PA with EL0 RW (AP=01, nG=1)
    (emit-imm64 14 +va-pt0-l3-lo+)
    (emit-imm64 15 (logior +cow-priv-pa+ +pte-el0-rw-ng+))
    (emit (a64-strx 15 14 (* 4 8)))    ; L3[4] = private RW page PTE
    (emit +insn-dsb-ish+)
    ;; TLBI VAE1 for ASID=1, VA=#x00404000: (ASID << 48) | (VA >> 12)
    (emit-imm64 14 (logior (ash +asid-a+ 48) (ash +va-user-cow+ -12)))
    (emit (a64-tlbi-vae1 14))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)                 ; retry EL0 STR at unchanged ELR_EL1

    ;; lbl_exit (SVC #0x07): record EL0 results and halt
    (let ((lbl-exit *emit-pc*))
      (emit-imm32 14 1)
      (emit (a64-strw 14 20 #x2C))     ; exit_count = 1
      (emit (a64-strw 2  20 #x30))     ; el0_demand_val
      (emit (a64-strw 6  20 #x34))     ; el0_cow_orig_val
      (emit (a64-strw 7  20 #x38))     ; el0_cow_new_val
      (emit-imm32 14 +done-mark+)
      (emit (a64-strw 14 20 #x00))     ; completion marker
      (emit +insn-wfi+)
      (patch-b-eq b-exit lbl-exit))

    (patch-b-eq b-svc    lbl-svc)
    (patch-b-eq b-dabt   lbl-dabt)
    (patch-b-eq b-demand lbl-demand)
    (patch-b-eq b-cow    lbl-cow)
    (patch-b-ne b-copy   lbl-copy)))

;; EL0t user process at VA #x00400000 (PA +proc-code-pa+)
(defun emit-proc-user ()
  (emit-at +proc-code-pa+)
  ;; Scenario 1: load from unmapped VA #x00403000 -> demand-page fault + ERET retry
  (emit-imm32 3 #x00403000)
  (emit (a64-ldrw 2 3 0))
  ;; Scenario 2: read RO shared VA #x00404000, store -> COW fault + ERET retry, read back
  (emit-imm32 5 #x00404000)
  (emit (a64-ldrw 6 5 0))
  (emit-imm32 4 +cow-write+)
  (emit (a64-strw 4 5 0))
  (emit (a64-ldrw 7 5 0))
  ;; Exit with results in w2, w6, w7
  (emit (a64-svc #x07))
  (emit (a64-b 0)))

(defun test-horizon-demand-cow ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  ;; Seed demand-page backing PA and shared COW PA
  (w32 +demand-pa+     +demand-seed+)
  (w32 +cow-shared-pa+ +cow-seed+)
  (w32 +cow-priv-pa+   0)

  (build-page-tables)
  (emit-el3-secmon)
  (emit-el1-boot)
  (emit-el1-high)
  (emit-el1-vectors)
  (emit-proc-user)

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

  (let ((d-esr (r32 (+ +shared-pa+ #x18)))
        (c-esr (r32 (+ +shared-pa+ #x24))))
    (declare (type u32 d-esr c-esr))
    (check "demand-page fault trapped L3 translation fault on #x00403000"
           (list (r32 (+ +shared-pa+ #x14))
                 (logand (ash d-esr -26) #x3F)
                 (logand d-esr #x3F)
                 (logand (ash d-esr -6) 1)
                 (r32 (+ +shared-pa+ #x1C)))
           (list 1 +ec-dabt-lo+ +dfsc-trans-l3+ 0 #x00403000))

    (check "COW fault trapped L3 permission write fault on #x00404000"
           (list (r32 (+ +shared-pa+ #x20))
                 (logand (ash c-esr -26) #x3F)
                 (logand c-esr #x3F)
                 (logand (ash c-esr -6) 1)
                 (r32 (+ +shared-pa+ #x28)))
           (list 1 +ec-dabt-lo+ +dfsc-perm-l3+ 1 #x00404000)))

  (check "EL0 ERET retries returned demand and COW values cleanly"
         (list (r32 (+ +shared-pa+ #x2C))
               (r32 (+ +shared-pa+ #x30))
               (r32 (+ +shared-pa+ #x34))
               (r32 (+ +shared-pa+ #x38)))
         (list 1 +demand-seed+ +cow-seed+ +cow-write+))

  (check "shared PA untouched and private COW PA holds written value"
         (list (r32 +cow-shared-pa+) (r32 +cow-priv-pa+))
         (list +cow-seed+ +cow-write+))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-demand-cow)
(format t "nx_ccplex_horizon_demand_cow: all passed~%")
