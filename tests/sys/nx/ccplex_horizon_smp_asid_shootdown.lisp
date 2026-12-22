;;;; ccplex_horizon_smp_asid_shootdown.lisp - Slice 134: Horizon Kernel
;;;;   Dual-Core SMP TLBI ASIDE1IS & TLBI VAE1IS Cross-Core TLB Shootdown
;;;;   Under Shared ASID=1 TTBR0_EL1.
;;;;   - Core 0 & Core 1 boot in Secure EL3 (SecMon) at TZRAM:
;;;;     - Core 0 at +tzram-c0+ (#x7C010000), Core 1 at +tzram-c1+ (#x7C010400)
;;;;     - Both set CNTFRQ_EL0=19200000, HCR_EL2.RW=1 (#x80000000),
;;;;       SCR_EL3=#x501, install VBAR_EL3, and ERET to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Shared 4 KiB-granule split translation tables (T0SZ=25, T1SZ=25,
;;;;       AS=0 8-bit ASID, shared TTBR0_EL1 with ASID=1):
;;;;       - VA #x00401000 (L3[1], nG=1, TLB slot 1) -> +page-a1+ (#x11110001)
;;;;       - VA #x00402000 (L3[2], nG=1, TLB slot 2) -> +page-b1+ (#x22220002)
;;;;       - +pt0-l3-lo+ placed at PA #x80045000 (TLB slot 5) to avoid colliding
;;;;         with test VA TLB slot 2.
;;;;       - TTBR1_EL1 maps kernel high-half VA #xFFFFFFFF80000000 (L1[#x1FE])
;;;;         globally (nG=0), including +shared-pa+ and +pt0-l3-lo+.
;;;;     - Both cores warm their local TLBs by reading #x00401000 and #x00402000,
;;;;       then synchronize at a shared RAM barrier (ready == 2).
;;;;     - Phase 1: Core 0 remaps L3[1] (#x00401000) to +page-a2+ (#x11119999)
;;;;       and executes TLBI VAE1IS (op1=0, crn=8, crm=3, op2=1,
;;;;       Xt = (1 << 48) | (#x00401000 >> 12)) + DSB ISH + ISB, leaving
;;;;       #x00402000 intact. Core 1 re-reads #x00401000 (#x11119999) and
;;;;       #x00402000 (#x22220002).
;;;;     - Phase 2: Core 0 remaps L3[2] (#x00402000) to +page-b2+ (#x22228888)
;;;;       and executes TLBI ASIDE1IS (op1=0, crn=8, crm=3, op2=2,
;;;;       Xt = (1 << 48)) + DSB ISH + ISB. Core 1 re-reads #x00402000
;;;;       (#x22228888).
;;;;     - Both cores write completion markers with zero unexpected faults and
;;;;       *soc-unmapped* == 0.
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
(defconstant +el1-c1-high+    #x80010C00)
(defconstant +vbar-el1-pa+    #x80014000)
(defconstant +sp-el1-c0-pa+   #x80017800)
(defconstant +sp-el1-c1-pa+   #x80018800)
(defconstant +shared-pa+      #x80020000)

;; Backing physical pages for test VAs
(defconstant +page-a1+        #x80031000)
(defconstant +page-b1+        #x80032000)
(defconstant +page-a2+        #x80033000)
(defconstant +page-b2+        #x80034000)

;; 4 KiB-granule Stage-1 page tables (+pt0-l3-lo+ at #x80045000 -> TLB slot 5)
(defconstant +pt0-l1+         #x80040000)
(defconstant +pt0-l2-lo+      #x80041000)
(defconstant +pt0-l2-id+      #x80043000)
(defconstant +pt0-l3-id+      #x80044000)
(defconstant +pt0-l3-lo+      #x80045000)
(defconstant +pt1-l1+         #x80048000)
(defconstant +pt1-l2+         #x80049000)
(defconstant +pt1-l3+         #x8004A000)

;; Virtual addresses
(defconstant +va-el1-c0-high+ #xFFFFFFFF80010800)
(defconstant +va-el1-c1-high+ #xFFFFFFFF80010C00)
(defconstant +va-vbar-el1+    #xFFFFFFFF80014000)
(defconstant +va-sp-el1-c0+   #xFFFFFFFF80017800)
(defconstant +va-sp-el1-c1+   #xFFFFFFFF80018800)
(defconstant +va-shared+      #xFFFFFFFF80020000)
(defconstant +va-pt0-l3-lo+   #xFFFFFFFF80045000)

(defconstant +va-page-a+      #x0000000000401000) ; L3[1], nG=1, TLB slot 1
(defconstant +va-page-b+      #x0000000000402000) ; L3[2], nG=1, TLB slot 2

;; Page-table descriptor attributes (4 KiB granule, AttrIndx=0 Normal WB, SH=3 IS, AF=1)
(defconstant +pte-table+      #x003)
(defconstant +pte-el1-rw+     #x703) ; AP=00 (EL1 RW, EL0 none), nG=0 (global)
(defconstant +pte-el1-ro+     #x783) ; AP=10 (EL1 RO, EL0 none), nG=0 (global)
(defconstant +pte-el0-rw-ng+  #xF43) ; AP=01 (EL1 RW, EL0 RW), nG=1 (ASID-tagged)

;; Shared ASID-tagged TTBR0_EL1 (8-bit ASID=1 in [55:48] with TCR_EL1.AS=0)
(defconstant +asid-a+         1)
(defconstant +ttbr0-a+        #x0001000080040000)

;; System register constants
(defconstant +cntfrq-19m2+    19200000)
(defconstant +tcr-val+        #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=0
(defconstant +mair-val+       #x00000000000000FF) ; AttrIndx0 = Normal WB RA/WA
(defconstant +sctlr-on+       #x00001005)         ; M=1, C=1, I=1
(defconstant +scr-el3-ns+     #x00000501)         ; NS=1, HCE=1, RW=1
(defconstant +hcr-el2-rw+     #x80000000)         ; RW=1

;; Protocol markers & test payloads
(defconstant +val-a1+         #x11110001)
(defconstant +val-b1+         #x22220002)
(defconstant +val-a2+         #x11119999)
(defconstant +val-b2+         #x22228888)
(defconstant +done-c0+        #xCAFE1340)
(defconstant +done-c1+        #xCAFE1341)

;; Shared RAM offsets at +shared-pa+ / +va-shared+
(defconstant +off-c0-done+    #x00)
(defconstant +off-c1-done+    #x04)
(defconstant +off-fault-cnt+  #x08)
(defconstant +off-fault-esr+  #x0C)
(defconstant +off-c0-ready+   #x10)
(defconstant +off-c1-ready+   #x14)
(defconstant +off-phase+      #x18)
(defconstant +off-c0-warm-a+  #x1C)
(defconstant +off-c0-warm-b+  #x20)
(defconstant +off-c1-warm-a+  #x24)
(defconstant +off-c1-warm-b+  #x28)
(defconstant +off-c1-p1-a+    #x2C)
(defconstant +off-c1-p1-b+    #x30)
(defconstant +off-c1-p1-done+ #x34)
(defconstant +off-c1-p2-b+    #x38)
(defconstant +off-c1-p2-done+ #x3C)
(defconstant +off-ready-sum+  #x40)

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
(defun a64-cmp-w-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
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
(defun a64-msr-cntfrq-el0 (rt)  (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-vbar-el3 (rt)    (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-vbar-el1 (rt)    (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-scr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-hcr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-spsr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-mrs-esr-el1 (rt)     (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)    (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181000 rt))
;; TLBI VAE1IS:   op0=1 op1=0 CRn=8 CRm=3 op2=1
(defun a64-tlbi-vae1is (rt)     (declare (type u32 rt)) (logior #xD5088320 rt))
;; TLBI ASIDE1IS: op0=1 op1=0 CRn=8 CRm=3 op2=2
(defun a64-tlbi-aside1is (rt)   (declare (type u32 rt)) (logior #xD5088340 rt))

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
  (let ((lbl *emit-pc*))
    (emit (a64-ldrw 9 base-reg off))
    (emit (a64-cmp-w-imm 9 val))
    (emit (a64-b-ne (ash (- lbl *emit-pc*) -2)))))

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
  ;; Shared TTBR0_EL1 (ASID=1): nG=1 pages at #x00401000 and #x00402000
  (w64 (+ +pt0-l1+    (* 0 8)) (logior +pt0-l2-lo+ +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8)) (logior +pt0-l3-lo+ +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 1 8)) (logior +page-a1+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 2 8)) (logior +page-b1+ +pte-el0-rw-ng+))
  ;; Temporary boot identity page at #x80010000 (EL1 RO, global)
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+ +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+ +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-c0-boot+ +pte-el1-ro+))
  ;; Kernel TTBR1_EL1 (T1SZ=25): VA #xFFFFFFFF_80000000 is L1[#x1FE] (510)
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+ +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+ +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-c0-boot+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x17 8))  (logior #x80017000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x18 8))  (logior #x80018000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x45 8))  (logior +pt0-l3-lo+   +pte-el1-rw+)))

;; Secure EL3 (SecMon) entry
(defun emit-el3-secmon (entry-pa sp3-pa el1-pa)
  (declare (type u64 entry-pa sp3-pa el1-pa))
  (emit-at entry-pa)
  (emit-imm32 0 sp3-pa)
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

;; NS EL1h vector table: any unexpected fault increments fault count & saves ESR
(defun emit-el1-vectors ()
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (emit-imm64 20 +va-shared+)
    (emit (a64-ldrw 21 20 +off-fault-cnt+))
    (emit (a64-addw-imm 21 21 1))
    (emit (a64-strw 21 20 +off-fault-cnt+))
    (emit (a64-mrs-esr-el1 21))
    (emit (a64-strw 21 20 +off-fault-esr+))
    (emit +insn-dsb-ish+)
    (emit +insn-wfi+)))

;; Core 0 high-half handler: warm TLB, sync barrier, VAE1IS, ASIDE1IS, done
(defun emit-el1-c0-high ()
  (emit-at +el1-c0-high+)
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit-imm64 0 +va-sp-el1-c0+)
  (emit (a64-mov-sp 0))
  (emit-imm64 20 +va-shared+)
  (emit-imm64 21 +va-page-a+)
  (emit-imm64 22 +va-page-b+)
  (emit-imm64 23 +va-pt0-l3-lo+)
  ;; Warm Core 0 local TLB
  (emit (a64-ldrw 1 21 0))
  (emit (a64-strw 1 20 +off-c0-warm-a+))
  (emit (a64-ldrw 2 22 0))
  (emit (a64-strw 2 20 +off-c0-warm-b+))
  ;; Barrier: ready = 2
  (emit-imm32 3 1)
  (emit (a64-strw 3 20 +off-c0-ready+))
  (emit +insn-dsb-ish+)
  (emit-wait-eq 20 +off-c1-ready+ 1)
  (emit-imm32 3 2)
  (emit (a64-strw 3 20 +off-ready-sum+))
  (emit +insn-dsb-ish+)
  ;; Phase 1: remap #x00401000 -> +page-a2+ and issue TLBI VAE1IS (ASID=1, VA=#x00401000)
  (emit-imm64 4 (logior +page-a2+ +pte-el0-rw-ng+))
  (emit (a64-strx 4 23 (* 1 8)))
  (emit +insn-dsb-ish+)
  (emit-imm64 4 (logior (ash +asid-a+ 48) (ash +va-page-a+ -12)))
  (emit (a64-tlbi-vae1is 4))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit-imm32 3 1)
  (emit (a64-strw 3 20 +off-phase+))
  (emit +insn-dsb-ish+)
  ;; Wait for Core 1 to verify Phase 1
  (emit-wait-eq 20 +off-c1-p1-done+ 1)
  ;; Phase 2: remap #x00402000 -> +page-b2+ and issue TLBI ASIDE1IS (ASID=1)
  (emit-imm64 4 (logior +page-b2+ +pte-el0-rw-ng+))
  (emit (a64-strx 4 23 (* 2 8)))
  (emit +insn-dsb-ish+)
  (emit-imm64 4 (ash +asid-a+ 48))
  (emit (a64-tlbi-aside1is 4))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit-imm32 3 2)
  (emit (a64-strw 3 20 +off-phase+))
  (emit +insn-dsb-ish+)
  ;; Wait for Core 1 to verify Phase 2, then mark Core 0 done
  (emit-wait-eq 20 +off-c1-p2-done+ 1)
  (emit-imm32 3 +done-c0+)
  (emit (a64-strw 3 20 +off-c0-done+))
  (emit +insn-dsb-ish+)
  (emit +insn-wfi+))

;; Core 1 high-half handler: warm TLB, sync barrier, verify VAE1IS & ASIDE1IS
(defun emit-el1-c1-high ()
  (emit-at +el1-c1-high+)
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit-imm64 0 +va-sp-el1-c1+)
  (emit (a64-mov-sp 0))
  (emit-imm64 20 +va-shared+)
  (emit-imm64 21 +va-page-a+)
  (emit-imm64 22 +va-page-b+)
  ;; Warm Core 1 local TLB
  (emit (a64-ldrw 1 21 0))
  (emit (a64-strw 1 20 +off-c1-warm-a+))
  (emit (a64-ldrw 2 22 0))
  (emit (a64-strw 2 20 +off-c1-warm-b+))
  ;; Barrier: ready == 2
  (emit-imm32 3 1)
  (emit (a64-strw 3 20 +off-c1-ready+))
  (emit +insn-dsb-ish+)
  (emit-wait-eq 20 +off-c0-ready+ 1)
  ;; Phase 1: wait for TLBI VAE1IS, re-read #x00401000 & #x00402000
  (emit-wait-eq 20 +off-phase+ 1)
  (emit (a64-ldrw 1 21 0))
  (emit (a64-strw 1 20 +off-c1-p1-a+))
  (emit (a64-ldrw 2 22 0))
  (emit (a64-strw 2 20 +off-c1-p1-b+))
  (emit-imm32 3 1)
  (emit (a64-strw 3 20 +off-c1-p1-done+))
  (emit +insn-dsb-ish+)
  ;; Phase 2: wait for TLBI ASIDE1IS, re-read #x00402000
  (emit-wait-eq 20 +off-phase+ 2)
  (emit (a64-ldrw 2 22 0))
  (emit (a64-strw 2 20 +off-c1-p2-b+))
  (emit-imm32 3 1)
  (emit (a64-strw 3 20 +off-c1-p2-done+))
  (emit-imm32 3 +done-c1+)
  (emit (a64-strw 3 20 +off-c1-done+))
  (emit +insn-dsb-ish+)
  (emit +insn-wfi+))

(defun test-horizon-smp-asid-shootdown ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  ;; Clear shared mailbox and seed backing pages
  (dotimes (i 24)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (w32 +page-a1+ +val-a1+)
  (w32 +page-b1+ +val-b1+)
  (w32 +page-a2+ +val-a2+)
  (w32 +page-b2+ +val-b2+)

  (build-page-tables)
  (emit-el3-secmon +tzram-c0+ +sp-el3-c0+ +el1-c0-boot+)
  (emit-el3-secmon +tzram-c1+ +sp-el3-c1+ +el1-c1-boot+)
  (emit-el1-boot +el1-c0-boot+ +va-el1-c0-high+)
  (emit-el1-boot +el1-c1-boot+ +va-el1-c1-high+)
  (emit-el1-vectors)
  (emit-el1-c0-high)
  (emit-el1-c1-high)

  ;; Power on Core 0 at +tzram-c0+ (Secure EL3)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Let Core 0 finish EL3 setup, then release Core 1 at +tzram-c1+ (CE1 = part 9)
  (dotimes (i 60)
    (declare (type u32 i))
    (ccplex-step))
  (w32 (+ +sb+ #x230) +tzram-c1+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +pmc+ #x30) (logior #x100 9))
  (w32 (+ +car+ #x454) (logior 2 (ash 1 17) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 4000)
                     (or (/= (r32 (+ +shared-pa+ +off-c0-done+)) +done-c0+)
                         (/= (r32 (+ +shared-pa+ +off-c1-done+)) +done-c1+)))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  (check "both cores warmed TLBs and passed shared RAM barrier"
         (list (r32 (+ +shared-pa+ +off-c0-warm-a+))
               (r32 (+ +shared-pa+ +off-c0-warm-b+))
               (r32 (+ +shared-pa+ +off-c1-warm-a+))
               (r32 (+ +shared-pa+ +off-c1-warm-b+))
               (r32 (+ +shared-pa+ +off-ready-sum+)))
         (list +val-a1+ +val-b1+ +val-a1+ +val-b1+ 2))

  (check "TLBI VAE1IS broadcast updated #x00401000 on Core 1 and kept #x00402000"
         (list (r32 (+ +shared-pa+ +off-c1-p1-a+))
               (r32 (+ +shared-pa+ +off-c1-p1-b+)))
         (list +val-a2+ +val-b1+))

  (check "TLBI ASIDE1IS broadcast updated #x00402000 on Core 1"
         (r32 (+ +shared-pa+ +off-c1-p2-b+))
         +val-b2+)

  (check "both cores completed with zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-c0-done+))
               (r32 (+ +shared-pa+ +off-c1-done+))
               (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         (list +done-c0+ +done-c1+ 0 0))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-smp-asid-shootdown)
(format t "nx_ccplex_horizon_smp_asid_shootdown: all passed~%")
