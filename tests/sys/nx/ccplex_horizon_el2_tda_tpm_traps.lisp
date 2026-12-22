;;;; ccplex_horizon_el2_tda_tpm_traps.lisp - Slice 184: Horizon Kernel
;;;;   MDCR_EL2.TDA (bit 9, #x200) — Trap Debug Sysreg Accesses to EL2 (EC=#x18).
;;;;   MDCR_EL2.TPM (bit 6, #x40)  — Trap PMU Sysreg Accesses to EL2 (EC=#x18).
;;;;   - Core 0 boots Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures CNTFRQ_EL0=19200000, HCR_EL2.RW=1, SCR_EL3=#x501.
;;;;     - ERETs to NS EL2h.
;;;;   - NS EL2h:
;;;;     - Installs VBAR_EL2 vector table (slot 8, +0x400 -> +el2-sync-pa+).
;;;;     - Arms MDCR_EL2 = #x240 (TDA=1 | TPM=1), MDSCR_EL1.MDE=1 (#x8000).
;;;;     - Enables PMCR_EL0.E=1/C=1 (#x5), PMCNTENSET_EL0=#x80000000, PMUSERENR_EL0=1.
;;;;       (EL2 accesses do NOT trap under MDCR_EL2.TDA/TPM.)
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1).
;;;;     - Installs VBAR_EL1 (every slot increments +off-el1-cnt+ and parks).
;;;;     - Executes MRS x10, MDSCR_EL1 -> traps to EL2 (EC=#x18, ESR=#x62240145).
;;;;       EL2 counts tda=1, clears TDA (keeps TPM=1), advances ELR_EL2+=4, ERETs.
;;;;     - Executes MRS x11, PMCR_EL0 -> traps to EL2 (EC=#x18, ESR=#x6230E579).
;;;;       EL2 counts tpm_el1=1, keeps TPM=1, advances ELR_EL2+=4, ERETs.
;;;;     - ERETs to NS EL0t.
;;;;   - NS EL0t:
;;;;     - Executes MRS x20, PMCCNTR_EL0 while MDCR_EL2.TPM=1 -> traps directly
;;;;       from EL0 to EL2 (EC=#x18, ESR=#x6230E69B).
;;;;       EL2 counts tpm_el0=1, clears MDCR_EL2.TPM=0, does NOT advance ELR_EL2,
;;;;       and ERETs so EL0 retries MRS x20, PMCCNTR_EL0 and succeeds (> 0).
;;;;     - Writes PMCCNTR_EL0 result and +done-mark+, then parks.
;;;;   - Verifies exact trap counts (tda=1, tpm_el1=1, tpm_el0=1), EC=#x18 ESRs,
;;;;     EL1 saw ZERO unexpected traps, and sys.nx.soc::*soc-unmapped* == 0.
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

;; TZRAM layout (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +sp-el3-c0+       #x7C013000)

;; Physical DRAM layout (NS EL2h, MMU off)
(defconstant +el2-boot-pa+     #x80008000)
(defconstant +el2-sync-pa+     #x80008800)
(defconstant +vbar-el2-pa+     #x8000C000)
(defconstant +sp-el2-pa+       #x8000E800)

;; Physical DRAM layout (EL1 code shares 4 KiB page #x80010000, slot #x10)
(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-high-pa+     #x80010400)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

;; EL0 backing physical pages
(defconstant +el0-code-pa+     #x80032000)
(defconstant +el0-stk-pa+      #x80034000)

;; Split Stage-1 MMU page tables (4 KiB granule, T0SZ=25, T1SZ=25, AS=0)
(defconstant +pt0-l1+          #x80040000)
(defconstant +pt0-l2-lo+       #x80041000)
(defconstant +pt0-l3-lo+       #x80042000)
(defconstant +pt0-l2-id+       #x80043000)
(defconstant +pt0-l3-id+       #x80044000)
(defconstant +pt1-l1+          #x80060000)
(defconstant +pt1-l2+          #x80061000)
(defconstant +pt1-l3+          #x80062000)
(defconstant +ttbr0-asid1+     #x0001000080040000)

;; Virtual addresses
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+       #x003)
(defconstant +pte-el1-rw+      #x703)
(defconstant +pte-el1-ro+      #x783)
(defconstant +pte-el0-rw-ng+   #xF43)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-val+         #x0000000080190019)
(defconstant +mair-val+        #x00000000000000FF)
(defconstant +sctlr-on+        #x00001005) ; M=1 | C=1 | I=1
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000) ; RW=1, TGE=0
(defconstant +mdcr-el2-tda-tpm+ #x00000240) ; TDA=1 (bit 9) | TPM=1 (bit 6)
(defconstant +mdcr-el2-tpm+    #x00000040) ; TPM=1 (bit 6)
(defconstant +mdscr-mde+       #x00008000) ; MDSCR_EL1.MDE (bit 15)
(defconstant +pmcr-en-rst+     #x00000005) ; E=1 | C=1
(defconstant +pmcnten-cy+      #x80000000) ; cycle counter enable
(defconstant +spsr-el2h+       #x000003C9)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)

;; Expected ESR_EL2 values (EC=#x18, IL=1 -> #x62000000 | ISS):
;;   MRS x10, MDSCR_EL1   (op0=2,op2=2,op1=0,crn=0,rt=10,crm=2,dir=1) -> #x62240145
;;   MRS x11, PMCR_EL0    (op0=3,op2=0,op1=3,crn=9,rt=11,crm=12,dir=1)-> #x6230E579
;;   MRS x20, PMCCNTR_EL0 (op0=3,op2=0,op1=3,crn=9,rt=20,crm=13,dir=1)-> #x6230E69B
(defconstant +want-tda-esr+     #x62240145)
(defconstant +want-tpm-el1-esr+ #x6230E579)
(defconstant +want-tpm-el0-esr+ #x6230E69B)

;; Sentinels
(defconstant +done-mark+       #xD1840000)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+     #x00)
(defconstant +off-el2-cur+     #x04)
(defconstant +off-el1-cur+     #x08)
(defconstant +off-mdcr-read+   #x0C)
(defconstant +off-tda-cnt+     #x10)
(defconstant +off-tda-esr+     #x14)
(defconstant +off-tda-elr+     #x18)
(defconstant +off-tpm-el1-cnt+ #x1C)
(defconstant +off-tpm-el1-esr+ #x20)
(defconstant +off-tpm-el1-elr+ #x24)
(defconstant +off-tpm-el0-cnt+ #x28)
(defconstant +off-tpm-el0-esr+ #x2C)
(defconstant +off-tpm-el0-elr+ #x30)
(defconstant +off-el1-cnt+     #x34)
(defconstant +off-el1-esr+     #x38)
(defconstant +off-el0-pmccntr+ #x3C)
(defconstant +off-fault-cnt+   #x40)
(defconstant +off-fault-esr+   #x44)
(defconstant +off-done+        #x48)

(defparameter *tda-elr-want* 0)
(defparameter *tpm-el1-elr-want* 0)
(defparameter *tpm-el0-elr-want* 0)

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
(defun a64-cmp-w-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w-reg (rn rm)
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
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defun a64-msr-cntfrq-el0 (rt)     (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-mrs-currentel (rt)      (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)         (declare (type u32 rt)) (logior #xD5184100 rt))

(defun a64-msr-scr-el3 (rt)        (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)       (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)        (declare (type u32 rt)) (logior #xD51E4020 rt))

(defun a64-msr-hcr-el2 (rt)        (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-mdcr-el2 (rt)       (declare (type u32 rt)) (logior #xD51C1120 rt))
(defun a64-mrs-mdcr-el2 (rt)       (declare (type u32 rt)) (logior #xD53C1120 rt))
(defun a64-msr-vbar-el2 (rt)       (declare (type u32 rt)) (logior #xD51CC000 rt))
(defun a64-msr-spsr-el2 (rt)       (declare (type u32 rt)) (logior #xD51C4000 rt))
(defun a64-msr-elr-el2 (rt)        (declare (type u32 rt)) (logior #xD51C4020 rt))
(defun a64-mrs-elr-el2 (rt)        (declare (type u32 rt)) (logior #xD53C4020 rt))
(defun a64-mrs-esr-el2 (rt)        (declare (type u32 rt)) (logior #xD53C5200 rt))

(defun a64-msr-mdscr-el1 (rt)      (declare (type u32 rt)) (logior #xD5100240 rt))
(defun a64-mrs-mdscr-el1 (rt)      (declare (type u32 rt)) (logior #xD5300240 rt))
(defun a64-msr-pmcr-el0 (rt)       (declare (type u32 rt)) (logior #xD51B9C00 rt))
(defun a64-mrs-pmcr-el0 (rt)       (declare (type u32 rt)) (logior #xD53B9C00 rt))
(defun a64-msr-pmcntenset-el0 (rt) (declare (type u32 rt)) (logior #xD51B9C20 rt))
(defun a64-msr-pmuserenr-el0 (rt)  (declare (type u32 rt)) (logior #xD51B9E00 rt))
(defun a64-mrs-pmccntr-el0 (rt)    (declare (type u32 rt)) (logior #xD53B9D00 rt))

(defun a64-msr-vbar-el1 (rt)       (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)       (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)        (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)        (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)       (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)      (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)      (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)        (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)      (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-wfi+     #xD503207F)
(defconstant +insn-dsb-ish+ #xD5033B9F)
(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)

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

(defun patch-b (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b (ash (- target-pa branch-pa) -2))))

(defun patch-b-ne (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-ne (ash (- target-pa branch-pa) -2))))

(defun emit-park-count (shared-va off-cnt off-esr esr-insn)
  (declare (type u64 shared-va) (type u32 off-cnt off-esr esr-insn))
  (emit-imm64 10 shared-va)
  (emit (a64-ldrw 11 10 off-cnt))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 off-cnt))
  (emit esr-insn)
  (emit (a64-strw 11 10 off-esr))
  (emit +insn-dsb-ish+)
  (emit +insn-wfi+)
  (emit (a64-b -1)))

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
  ;; TTBR0_EL1 (ASID=1): EL0 code, stack, shared, ID stub
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+  +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+  +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8))    (logior +el0-stk-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8))    (logior +shared-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+  +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+  +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot-pa+ +pte-el1-ro+))
  ;; TTBR1_EL1 (T1SZ=25): kernel high VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+      +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+      +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-boot-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8))  (logior #x80016000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+)))

(defun emit-el3 ()
  ;; Secure EL3 entry at +tzram-c0+
  (emit-at +tzram-c0+)
  (emit-imm32 10 +sp-el3-c0+)
  (emit (a64-mov-sp 10))
  (emit (a64-mrs-currentel 10))
  (emit-imm32 23 +shared-pa+)
  (emit (a64-strw 10 23 +off-el3-cur+))

  ;; Configure timer, HCR_EL2.RW=1 (TGE=0), SCR_EL3=#x501, and ERET to NS EL2h
  (emit-imm32 10 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 10))
  (emit-imm32 10 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 10))
  (emit-imm32 10 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 10))
  (emit-imm32 10 +spsr-el2h+)
  (emit (a64-msr-spsr-el3 10))
  (emit-imm32 10 +el2-boot-pa+)
  (emit (a64-msr-elr-el3 10))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el2 ()
  ;; NS EL2h entry (MMU off)
  (emit-at +el2-boot-pa+)
  (emit-imm32 10 +sp-el2-pa+)
  (emit (a64-mov-sp 10))
  (emit-imm32 12 +shared-pa+)
  (emit (a64-mrs-currentel 10))
  (emit (a64-strw 10 12 +off-el2-cur+))
  (emit-imm32 10 +vbar-el2-pa+)
  (emit (a64-msr-vbar-el2 10))

  ;; Arm MDCR_EL2 = #x240 (TDA=1 | TPM=1) and record readback
  (emit-imm32 10 +mdcr-el2-tda-tpm+)
  (emit (a64-msr-mdcr-el2 10))
  (emit +insn-isb+)
  (emit (a64-mrs-mdcr-el2 11))
  (emit (a64-strw 11 12 +off-mdcr-read+))

  ;; Configure MDSCR_EL1 and PMU at EL2 (EL2 accesses do not trap under TDA/TPM)
  (emit-imm32 10 +mdscr-mde+)
  (emit (a64-msr-mdscr-el1 10))
  (emit-imm32 10 +pmcr-en-rst+)
  (emit (a64-msr-pmcr-el0 10))
  (emit-imm32 10 +pmcnten-cy+)
  (emit (a64-msr-pmcntenset-el0 10))
  (emit-imm32 10 1)
  (emit (a64-msr-pmuserenr-el0 10))
  (emit +insn-isb+)

  ;; Drop to NS EL1h
  (emit-imm32 10 +spsr-el1h+)
  (emit (a64-msr-spsr-el2 10))
  (emit-imm32 10 +el1-boot-pa+)
  (emit (a64-msr-elr-el2 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL2 vector table at +vbar-el2-pa+
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el2-pa+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm32 10 +el2-sync-pa+)
          (emit (a64-br 10)))
        (emit-park-count +shared-pa+ +off-fault-cnt+ +off-fault-esr+ (a64-mrs-esr-el2 11))))

  ;; Unified EL2 synchronous sysreg trap handler (preserves x19, x20)
  (emit-at +el2-sync-pa+)
  (let ((b-not-tda 0)
        (b-not-tpm-el1 0)
        (b-not-tpm-el0 0)
        (b-ret-tda 0)
        (b-ret-tpm-el1 0))
    (declare (type u64 b-not-tda b-not-tpm-el1 b-not-tpm-el0 b-ret-tda b-ret-tpm-el1))
    (emit (a64-mrs-esr-el2 10))
    (emit-imm32 13 +shared-pa+)

    ;; Case 1: EL1 MRS x10, MDSCR_EL1 (EC=#x18, ESR=#x62240145)
    (emit-imm32 11 +want-tda-esr+)
    (emit (a64-cmp-w-reg 10 11))
    (setq b-not-tda *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ldrw 12 13 +off-tda-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 13 +off-tda-cnt+))
    (emit (a64-strw 10 13 +off-tda-esr+))
    (emit (a64-mrs-elr-el2 14))
    (emit (a64-strw 14 13 +off-tda-elr+))
    ;; Advance ELR_EL2 += 4 and clear TDA (keep TPM=1)
    (emit (a64-addx-imm 14 14 4))
    (emit (a64-msr-elr-el2 14))
    (emit-imm32 14 +mdcr-el2-tpm+)
    (emit (a64-msr-mdcr-el2 14))
    (setq b-ret-tda *emit-pc*)
    (emit (a64-b 0))

    ;; Case 2: EL1 MRS x11, PMCR_EL0 (EC=#x18, ESR=#x6230E579)
    (patch-b-ne b-not-tda *emit-pc*)
    (emit-imm32 11 +want-tpm-el1-esr+)
    (emit (a64-cmp-w-reg 10 11))
    (setq b-not-tpm-el1 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ldrw 12 13 +off-tpm-el1-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 13 +off-tpm-el1-cnt+))
    (emit (a64-strw 10 13 +off-tpm-el1-esr+))
    (emit (a64-mrs-elr-el2 14))
    (emit (a64-strw 14 13 +off-tpm-el1-elr+))
    ;; Advance ELR_EL2 += 4; keep MDCR_EL2.TPM=1 armed for EL0
    (emit (a64-addx-imm 14 14 4))
    (emit (a64-msr-elr-el2 14))
    (setq b-ret-tpm-el1 *emit-pc*)
    (emit (a64-b 0))

    ;; Case 3: EL0 MRS x20, PMCCNTR_EL0 (EC=#x18, ESR=#x6230E69B)
    (patch-b-ne b-not-tpm-el1 *emit-pc*)
    (emit-imm32 11 +want-tpm-el0-esr+)
    (emit (a64-cmp-w-reg 10 11))
    (setq b-not-tpm-el0 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ldrw 12 13 +off-tpm-el0-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 13 +off-tpm-el0-cnt+))
    (emit (a64-strw 10 13 +off-tpm-el0-esr+))
    (emit (a64-mrs-elr-el2 14))
    (emit (a64-strw 14 13 +off-tpm-el0-elr+))
    ;; Clear MDCR_EL2.TPM=0 and do NOT advance ELR_EL2 so EL0 retries
    (emit (a64-movz 14 0 0))
    (emit (a64-msr-mdcr-el2 14))

    (let ((ret-pa *emit-pc*))
      (declare (type u64 ret-pa))
      (patch-b b-ret-tda ret-pa)
      (patch-b b-ret-tpm-el1 ret-pa)
      (emit +insn-isb+)
      (emit +insn-eret+))

    (patch-b-ne b-not-tpm-el0 *emit-pc*)
    (emit-park-count +shared-pa+ +off-fault-cnt+ +off-fault-esr+ (a64-mrs-esr-el2 11))))

(defun emit-el1 ()
  ;; Identity boot stub: record CurrentEL, enable split MMU
  (emit-at +el1-boot-pa+)
  (emit (a64-mrs-currentel 10))
  (emit-imm32 11 +shared-pa+)
  (emit (a64-strw 10 11 +off-el1-cur+))
  (emit-imm64 0 +mair-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm64 0 +ttbr0-asid1+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 0 +va-el1-high+)
  (emit (a64-br 0))

  ;; High-VA EL1 setup: stack, VBAR_EL1, trigger TDA and TPM traps, drop to NS EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 0 +va-sp-el1+)
  (emit (a64-mov-sp 0))
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)

  ;; Trigger MDCR_EL2.TDA trap from NS EL1h
  (setq *tda-elr-want* (logand (+ +va-el1-high+ (- *emit-pc* +el1-high-pa+)) +all+))
  (emit (a64-mrs-mdscr-el1 10))

  ;; Trigger MDCR_EL2.TPM trap from NS EL1h
  (setq *tpm-el1-elr-want* (logand (+ +va-el1-high+ (- *emit-pc* +el1-high-pa+)) +all+))
  (emit (a64-mrs-pmcr-el0 11))

  (emit-imm64 0 +va-el0-sp+)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 +spsr-el0t+)
  (emit (a64-msr-spsr-el1 0))
  (emit-imm64 0 +va-el0-code+)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL1 vector table: every slot must remain untouched (el1_cnt == 0)
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (emit-park-count +va-shared+ +off-el1-cnt+ +off-el1-esr+ (a64-mrs-esr-el1 11))))

(defun emit-el0 ()
  (emit-at +el0-code-pa+)
  (emit-imm64 19 +va-el0-shared+)
  (emit (a64-movz 20 0 0))
  ;; Trigger MDCR_EL2.TPM trap directly from NS EL0t; EL2 clears TPM and retries
  (setq *tpm-el0-elr-want* (logand (+ +va-el0-code+ (- *emit-pc* +el0-code-pa+)) +all+))
  (emit (a64-mrs-pmccntr-el0 20))
  ;; Store retried PMCCNTR_EL0 and +done-mark+, then park
  (emit (a64-strw 20 19 +off-el0-pmccntr+))
  (emit-imm32 10 +done-mark+)
  (emit (a64-strw 10 19 +off-done+))
  (emit (a64-b 0)))

(defun test-horizon-el2-tda-tpm-traps ()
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
    (loop while (and (< steps 12000)
                     (= (r32 (+ +shared-pa+ +off-done+)) 0))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL2=8, EL1=4)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el2-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+)))
         '(12 8 4))
  (check "MDCR_EL2.TDA|TPM armed (#x240)"
         (r32 (+ +shared-pa+ +off-mdcr-read+))
         +mdcr-el2-tda-tpm+)
  (check "EL1->EL2 TDA trap on MDSCR_EL1 (EC=#x18, ESR=#x62240145)"
         (list (r32 (+ +shared-pa+ +off-tda-cnt+))
               (r32 (+ +shared-pa+ +off-tda-esr+))
               (r32 (+ +shared-pa+ +off-tda-elr+)))
         (list 1 +want-tda-esr+ *tda-elr-want*))
  (check "EL1->EL2 TPM trap on PMCR_EL0 (EC=#x18, ESR=#x6230E579)"
         (list (r32 (+ +shared-pa+ +off-tpm-el1-cnt+))
               (r32 (+ +shared-pa+ +off-tpm-el1-esr+))
               (r32 (+ +shared-pa+ +off-tpm-el1-elr+)))
         (list 1 +want-tpm-el1-esr+ *tpm-el1-elr-want*))
  (check "EL0->EL2 TPM trap on PMCCNTR_EL0 (EC=#x18, ESR=#x6230E69B)"
         (list (r32 (+ +shared-pa+ +off-tpm-el0-cnt+))
               (r32 (+ +shared-pa+ +off-tpm-el0-esr+))
               (r32 (+ +shared-pa+ +off-tpm-el0-elr+)))
         (list 1 +want-tpm-el0-esr+ *tpm-el0-elr-want*))
  (check "EL1 received ZERO unexpected traps (el1_cnt=0, el1_esr=0)"
         (list (r32 (+ +shared-pa+ +off-el1-cnt+))
               (r32 (+ +shared-pa+ +off-el1-esr+)))
         '(0 0))
  (check "EL0 retried MRS PMCCNTR_EL0 succeeded (pmccntr > 0)"
         (> (r32 (+ +shared-pa+ +off-el0-pmccntr+)) 0)
         t)
  (check "zero unexpected EL2 faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el2-tda-tpm-traps)
(format t "nx_ccplex_horizon_el2_tda_tpm_traps: all passed~%")
