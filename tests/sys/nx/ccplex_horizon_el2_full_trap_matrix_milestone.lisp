;;;; ccplex_horizon_el2_full_trap_matrix_milestone.lisp - Milestone Slice 190:
;;;;   Unified AArch64 EL2 Full Hypervisor Trap Matrix Milestone:
;;;;   Exercises ALL 10 HCR_EL2 trap controls (TID1, TID2, TID3, TIDCP, TACR,
;;;;   TSW, TPC, TPU, TTLB, TDZ) + VPIDR_EL2/VMPIDR_EL2 + Stage-2 MMU
;;;;   (HCR_EL2.VM=1) together in one deterministic EL3 -> NS EL2 -> NS EL1 run:
;;;;   - Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures CNTFRQ_EL0=19200000, ACTLR_EL3=#x7F, HCR_EL2.RW=1,
;;;;       SCR_EL3=#x501 (RW|HCE|NS), ERETs to NS EL2h.
;;;;   - NS EL2h (+el2-boot-pa+ = #x80008000, MMU off):
;;;;     - Installs VBAR_EL2 (+vbar-el2-pa+, slot 8 -> +el2-sync-pa+).
;;;;     - Sets ACTLR_EL2=#x7F, VPIDR_EL2=#x410FD034, VMPIDR_EL2=#x80000103.
;;;;     - Configures Stage-2 MMU (VTCR_EL2 4K granule, VTTBR_EL2 VMID=1),
;;;;       remapping guest IPA #x80030000 -> Host PA #x80050000 (with all
;;;;       Stage-1 page tables identity-mapped in Stage-2).
;;;;     - Arms ALL 10 trap bits + RW + VM in HCR_EL2 (#x93F70001):
;;;;       RW | VM | TDZ | TTLB | TPU | TPC | TSW | TACR | TIDCP | TID3 | TID2 | TID1
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h (4 KiB split Stage-1 MMU, TTBR0 ASID=1 + TTBR1):
;;;;     - Reads virtualized MIDR_EL1 (#x410FD034) and MPIDR_EL1 (#x80000103).
;;;;     - Executes one instruction per trap bit in exact order:
;;;;       1. MRS x10, AIDR_EL1         -> TID1  (EC=#x18, ESR=#x623E4141)
;;;;       2. MRS x11, CLIDR_EL1        -> TID2  (EC=#x18, ESR=#x62324161)
;;;;       3. MRS x12, ID_AA64PFR0_EL1  -> TID3  (EC=#x18, ESR=#x62300189)
;;;;       4. MRS x13, L2CTLR_EL1       -> TIDCP (EC=#x18, ESR=#x62346DA1)
;;;;       5. MRS x14, ACTLR_EL1        -> TACR  (EC=#x18, ESR=#x623205C1)
;;;;       6. DC CISW, x12 (x12=0)      -> TSW   (EC=#x18, ESR=#x62141D9C)
;;;;       7. DC CIVAC, x11             -> TPC   (EC=#x18, ESR=#x6212DD7C)
;;;;       8. IC IALLU                  -> TPU   (EC=#x18, ESR=#x62101FEA)
;;;;       9. TLBI VMALLE1              -> TTLB  (EC=#x18, ESR=#x621023EE)
;;;;      10. DC ZVA, x10 (Stage-2 IPA) -> TDZ   (EC=#x18, ESR=#x6212DD48)
;;;;     - Writes +done-mark+ and parks.
;;;;   - EL2 sync handler (scratch regs x16..x21 only so EL1 x9..x14 stay intact)
;;;;     counts all 10 traps (+ total), clears only each trapped bit in HCR_EL2,
;;;;     and ERETs without advancing ELR_EL2 so every instruction retries cleanly.
;;;;   - Verifies all 10 trap counts (total == 10), exact ESR/ELR per trap,
;;;;     virtualized MIDR/MPIDR, Host PA #x80050000 64-byte line zeroed by
;;;;     DC ZVA while guest IPA #x80030000 stays untouched, zero unexpected
;;;;     EL1/EL2 faults, and sys.nx.soc::*soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+                  #xFFFFFFFF)
(defconstant +car+                  #x60006000)
(defconstant +flow+                 #x60007000)
(defconstant +sb+                   #x6000C000)
(defconstant +pmc-base+             #x7000E400)

;; TZRAM layout (Secure EL3)
(defconstant +tzram-c0+             #x7C010000)
(defconstant +sp-el3-c0+            #x7C013000)

;; Physical DRAM layout (NS EL2h, MMU off)
(defconstant +el2-boot-pa+          #x80008000)
(defconstant +el2-sync-pa+          #x80008800)
(defconstant +vbar-el2-pa+          #x8000C000)
(defconstant +sp-el2-pa+            #x8000E800)

;; Physical DRAM layout (EL1 code shares 4 KiB page #x80010000)
(defconstant +el1-boot-pa+          #x80010000)
(defconstant +el1-high-pa+          #x80010400)
(defconstant +vbar-el1-pa+          #x80014000)
(defconstant +sp-el1-pa+            #x80016800)
(defconstant +shared-pa+            #x80020000)

;; Stage-2 remapped guest IPA -> Host PA
(defconstant +ipa-iso+              #x80030000)
(defconstant +pa-vm1-host+          #x80050000)

;; Split Stage-1 MMU page tables (4 KiB granule, T0SZ=25, T1SZ=25, AS=0)
(defconstant +pt0-l1+               #x80040000)
(defconstant +pt0-l2-lo+            #x80041000)
(defconstant +pt0-l3-lo+            #x80042000)
(defconstant +pt0-l2-id+            #x80043000)
(defconstant +pt0-l3-id+            #x80044000)
(defconstant +pt1-l1+               #x80060000)
(defconstant +pt1-l2+               #x80061000)
(defconstant +pt1-l3+               #x80062000)
(defconstant +ttbr0-asid1+          #x0001000080040000)

;; Stage-2 MMU page tables (4 KiB granule, VMID=1)
(defconstant +s2-l1+                #x80200000)
(defconstant +s2-l2+                #x80201000)
(defconstant +s2-l3+                #x80202000)
(defconstant +vttbr-vm1+            #x0001000080200000)

;; Virtual addresses
(defconstant +va-el1-high+          #xFFFFFFFF80010400)
(defconstant +va-vbar-el1+          #xFFFFFFFF80014000)
(defconstant +va-sp-el1+            #xFFFFFFFF80016800)
(defconstant +va-shared+            #xFFFFFFFF80020000)
(defconstant +va-iso+               #xFFFFFFFF80030000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+            #x003)
(defconstant +pte-el1-rw+           #x703)
(defconstant +pte-el1-ro+           #x783)
(defconstant +s2-rw+                #x7FF)

;; System register constants
(defconstant +cntfrq-19m2+          19200000)
(defconstant +actlr-impdef-en+      #x0000007F) ; enable L2CTLR/CPUACTLR below EL2/EL3
(defconstant +vtcr-el2-4k+          #x0000000000043059) ; PS=4, TG0=0(4K), SH0=3, SL0=1(L1), T0SZ=25
(defconstant +tcr-val+              #x0000000080190019)
(defconstant +mair-val+             #x00000000000000FF)
(defconstant +sctlr-on+             #x00001005) ; M=1 | C=1 | I=1
(defconstant +scr-el3-ns+           #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +virt-vpidr+           #x410FD034)
(defconstant +virt-vmpidr+          #x80000103)
(defconstant +spsr-el2h+            #x000003C9)
(defconstant +spsr-el1h+            #x000003C5)

;; HCR_EL2 trap-matrix progression (RW=1 | VM=1 kept throughout)
(defconstant +hcr-el2-rw+           #x80000000) ; EL3 bootstrap
(defconstant +hcr-base+             #x80000001) ; RW=1 | VM=1
(defconstant +hcr-all+              #x93F70001) ; + TDZ|TTLB|TPU|TPC|TSW|TACR|TIDCP|TID3|TID2|TID1
(defconstant +hcr-after-tid1+       #x93F60001) ; clear bit 16 (TID1)
(defconstant +hcr-after-tid2+       #x93F40001) ; clear bit 17 (TID2)
(defconstant +hcr-after-tid3+       #x93F00001) ; clear bit 18 (TID3)
(defconstant +hcr-after-tidcp+      #x93E00001) ; clear bit 20 (TIDCP)
(defconstant +hcr-after-tacr+       #x93C00001) ; clear bit 21 (TACR)
(defconstant +hcr-after-tsw+        #x93800001) ; clear bit 22 (TSW)
(defconstant +hcr-after-tpc+        #x93000001) ; clear bit 23 (TPC)
(defconstant +hcr-after-tpu+        #x92000001) ; clear bit 24 (TPU)
(defconstant +hcr-after-ttlb+       #x90000001) ; clear bit 25 (TTLB)
(defconstant +hcr-after-tdz+        #x80000001) ; clear bit 28 (TDZ)

;; Expected ESR_EL2 values (EC=#x18, IL=1 -> #x62000000 | ISS)
(defconstant +want-tid1-esr+        #x623E4141) ; MRS x10, AIDR_EL1
(defconstant +want-tid2-esr+        #x62324161) ; MRS x11, CLIDR_EL1
(defconstant +want-tid3-esr+        #x62300189) ; MRS x12, ID_AA64PFR0_EL1
(defconstant +want-tidcp-esr+       #x62346DA1) ; MRS x13, L2CTLR_EL1
(defconstant +want-tacr-esr+        #x623205C1) ; MRS x14, ACTLR_EL1
(defconstant +want-tsw-esr+         #x62141D9C) ; DC CISW, x12
(defconstant +want-tpc-esr+         #x6212DD7C) ; DC CIVAC, x11
(defconstant +want-tpu-esr+         #x62101FEA) ; IC IALLU
(defconstant +want-ttlb-esr+        #x621023EE) ; TLBI VMALLE1
(defconstant +want-tdz-esr+         #x6212DD48) ; DC ZVA, x10

;; Expected Cortex-A57 ID/cache values
(defconstant +want-aidr+            #x00000000)
(defconstant +want-clidr+           #x0A200023)

;; Sentinels
(defconstant +done-mark+            #xD1900000)
(defconstant +poison-val+           #xDEADBEEF)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+
(defconstant +off-el3-cur+          #x00)
(defconstant +off-el2-cur+          #x04)
(defconstant +off-el1-cur+          #x08)
(defconstant +off-hcr-read+         #x0C)
(defconstant +off-midr-read+        #x10)
(defconstant +off-mpidr-read+       #x14)
(defconstant +off-total-cnt+        #x18)
(defconstant +off-aidr-val+         #x1C)
(defconstant +off-clidr-val+        #x20)
(defconstant +off-ops-done+         #x24)
(defconstant +off-el1-cnt+          #x28)
(defconstant +off-el1-esr+          #x2C)
(defconstant +off-fault-cnt+        #x30)
(defconstant +off-fault-esr+        #x34)
(defconstant +off-done+             #x38)

;; Per-trap record array (10 * 12 bytes = #x78, starting at #x40)
(defconstant +off-tid1-cnt+         #x40)
(defconstant +off-tid1-esr+         #x44)
(defconstant +off-tid1-elr+         #x48)
(defconstant +off-tid2-cnt+         #x4C)
(defconstant +off-tid2-esr+         #x50)
(defconstant +off-tid2-elr+         #x54)
(defconstant +off-tid3-cnt+         #x58)
(defconstant +off-tid3-esr+         #x5C)
(defconstant +off-tid3-elr+         #x60)
(defconstant +off-tidcp-cnt+        #x64)
(defconstant +off-tidcp-esr+        #x68)
(defconstant +off-tidcp-elr+        #x6C)
(defconstant +off-tacr-cnt+         #x70)
(defconstant +off-tacr-esr+         #x74)
(defconstant +off-tacr-elr+         #x78)
(defconstant +off-tsw-cnt+          #x7C)
(defconstant +off-tsw-esr+          #x80)
(defconstant +off-tsw-elr+          #x84)
(defconstant +off-tpc-cnt+          #x88)
(defconstant +off-tpc-esr+          #x8C)
(defconstant +off-tpc-elr+          #x90)
(defconstant +off-tpu-cnt+          #x94)
(defconstant +off-tpu-esr+          #x98)
(defconstant +off-tpu-elr+          #x9C)
(defconstant +off-ttlb-cnt+         #xA0)
(defconstant +off-ttlb-esr+         #xA4)
(defconstant +off-ttlb-elr+         #xA8)
(defconstant +off-tdz-cnt+          #xAC)
(defconstant +off-tdz-esr+          #xB0)
(defconstant +off-tdz-elr+          #xB4)

(defparameter *elr-want* (make-array 10 :initial-element 0))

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
(defun a64-cmp-w-reg (rn rm)
  (declare (type u32 rn rm))
  (logior #x6B00001F (ash rm 16) (ash rn 5)))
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

(defun a64-msr-cntfrq-el0 (rt)       (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-mrs-currentel (rt)        (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-mrs-midr-el1 (rt)         (declare (type u32 rt)) (logior #xD5380000 rt))
(defun a64-mrs-mpidr-el1 (rt)        (declare (type u32 rt)) (logior #xD53800A0 rt))
(defun a64-mrs-aidr-el1 (rt)         (declare (type u32 rt)) (logior #xD53900E0 rt))
(defun a64-mrs-clidr-el1 (rt)        (declare (type u32 rt)) (logior #xD5390020 rt))
(defun a64-mrs-id-aa64pfr0-el1 (rt)  (declare (type u32 rt)) (logior #xD5380400 rt))
(defun a64-mrs-l2ctlr-el1 (rt)       (declare (type u32 rt)) (logior #xD539B040 rt))
(defun a64-mrs-actlr-el1 (rt)        (declare (type u32 rt)) (logior #xD5381020 rt))

(defun a64-msr-actlr-el3 (rt)        (declare (type u32 rt)) (logior #xD51E1020 rt))
(defun a64-msr-scr-el3 (rt)          (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)         (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)          (declare (type u32 rt)) (logior #xD51E4020 rt))

(defun a64-msr-actlr-el2 (rt)        (declare (type u32 rt)) (logior #xD51C1020 rt))
(defun a64-msr-vpidr-el2 (rt)        (declare (type u32 rt)) (logior #xD51C0000 rt))
(defun a64-msr-vmpidr-el2 (rt)       (declare (type u32 rt)) (logior #xD51C00A0 rt))
(defun a64-msr-vttbr-el2 (rt)        (declare (type u32 rt)) (logior #xD51C2100 rt))
(defun a64-msr-vtcr-el2 (rt)         (declare (type u32 rt)) (logior #xD51C2140 rt))
(defun a64-msr-hcr-el2 (rt)          (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-mrs-hcr-el2 (rt)          (declare (type u32 rt)) (logior #xD53C1100 rt))
(defun a64-msr-vbar-el2 (rt)         (declare (type u32 rt)) (logior #xD51CC000 rt))
(defun a64-msr-spsr-el2 (rt)         (declare (type u32 rt)) (logior #xD51C4000 rt))
(defun a64-msr-elr-el2 (rt)          (declare (type u32 rt)) (logior #xD51C4020 rt))
(defun a64-mrs-elr-el2 (rt)          (declare (type u32 rt)) (logior #xD53C4020 rt))
(defun a64-mrs-esr-el2 (rt)          (declare (type u32 rt)) (logior #xD53C5200 rt))

(defun a64-msr-vbar-el1 (rt)         (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-mrs-esr-el1 (rt)          (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)         (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)        (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)        (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)          (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)        (declare (type u32 rt)) (logior #xD5181000 rt))

(defun a64-dc-cisw (rt)              (declare (type u32 rt)) (logior #xD5087E40 rt))
(defun a64-dc-civac (rt)             (declare (type u32 rt)) (logior #xD50B7E20 rt))
(defun a64-dc-zva (rt)               (declare (type u32 rt)) (logior #xD50B7420 rt))
(defconstant +insn-ic-iallu+         #xD508751F)
(defconstant +insn-tlbi-vmalle1+     #xD508871F)
(defconstant +insn-tlbi-vmalls12e1is+ #xD50C83DF)
(defconstant +insn-dsb-ish+          #xD5033B9F)
(defconstant +insn-isb+              #xD5033FDF)
(defconstant +insn-eret+             #xD69F03E0)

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
  (dolist (hw '(1 2 3))
    (let ((chunk (logand (ash val (* -16 hw)) #xFFFF)))
      (when (/= chunk 0)
        (emit (a64-movk rd chunk hw))))))

(defun emit-park-count (base-va off-cnt off-esr mrs-esr-insn)
  (emit-imm64 9 base-va)
  (emit (a64-ldrw 10 9 off-cnt))
  (emit (a64-addw-imm 10 10 1))
  (emit (a64-strw 10 9 off-cnt))
  (emit mrs-esr-insn)
  (emit (a64-strw 11 9 off-esr))
  (emit (a64-b 0)))

(defun zero-page (pa)
  (declare (type u64 pa))
  (dotimes (i 1024)
    (declare (type u32 i))
    (w32 (+ pa (* i 4)) 0)))

(defun build-page-tables ()
  (dolist (tbl (list +pt0-l1+ +pt0-l2-lo+ +pt0-l3-lo+ +pt0-l2-id+ +pt0-l3-id+
                     +pt1-l1+ +pt1-l2+ +pt1-l3+
                     +s2-l1+ +s2-l2+ +s2-l3+))
    (zero-page tbl))

  ;; TTBR0 identity map for EL1 boot trampoline page #x80010000
  (w64 (+ +pt0-l1+ (* 2 8)) (logior +pt0-l2-id+ +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8)) (logior +pt0-l3-id+ +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot-pa+ +pte-el1-ro+))

  ;; TTBR1 high-half map for EL1 code/vectors/stack/shared mailbox/Stage-2 ISO page
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+ +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8)) (logior +pt1-l3+ +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8)) (logior +el1-boot-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8)) (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8)) (logior #x80016000 +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8)) (logior +shared-pa+ +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x30 8)) (logior +ipa-iso+ +pte-el1-rw+))

  ;; Stage-2 (VMID=1): L1[2] -> L2 -> L3 covering #x80000000..#x801FFFFF
  (w64 (+ +s2-l1+ (* 2 8)) (logior +s2-l2+ +pte-table+))
  (w64 (+ +s2-l2+ (* 0 8)) (logior +s2-l3+ +pte-table+))
  ;; Identity-map EL1 pages (#x10..#x20) and ALL Stage-1 page tables
  (loop for pg from #x10 to #x20 do
    (w64 (+ +s2-l3+ (* pg 8)) (logior #x80000000 (ash pg 12) +s2-rw+)))
  (dolist (pg '(#x40 #x41 #x42 #x43 #x44 #x60 #x61 #x62))
    (w64 (+ +s2-l3+ (* pg 8)) (logior #x80000000 (ash pg 12) +s2-rw+)))
  ;; Remap guest IPA #x80030000 -> Host PA #x80050000
  (w64 (+ +s2-l3+ (* #x30 8)) (logior +pa-vm1-host+ +s2-rw+)))

(defun emit-el3 ()
  (emit-at +tzram-c0+)
  (emit-imm64 0 +sp-el3-c0+)
  (emit (a64-mov-sp 0))
  (emit-imm64 9 +shared-pa+)
  (emit (a64-mrs-currentel 10))
  (emit (a64-strw 10 9 +off-el3-cur+))
  (emit-imm32 0 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 0))
  (emit-imm32 0 +actlr-impdef-en+)
  (emit (a64-msr-actlr-el3 0))
  (emit-imm32 0 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 +spsr-el2h+)
  (emit (a64-msr-spsr-el3 0))
  (emit-imm64 0 +el2-boot-pa+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el2-trap-branch (off-cnt off-esr off-elr next-hcr)
  ;; Increment per-trap counter and total counter, record ESR/ELR, clear trap bit, retry
  (emit (a64-ldrw 19 16 off-cnt))
  (emit (a64-addw-imm 19 19 1))
  (emit (a64-strw 19 16 off-cnt))
  (emit (a64-ldrw 19 16 +off-total-cnt+))
  (emit (a64-addw-imm 19 19 1))
  (emit (a64-strw 19 16 +off-total-cnt+))
  (emit (a64-strw 17 16 off-esr))
  (emit (a64-mrs-elr-el2 20))
  (emit (a64-strw 20 16 off-elr))
  (emit-imm32 21 next-hcr)
  (emit (a64-msr-hcr-el2 21))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el2 ()
  ;; NS EL2h entry: record CurrentEL, install VBAR_EL2, set ACTLR_EL2/VPIDR/VMPIDR/Stage-2/HCR_ALL
  (emit-at +el2-boot-pa+)
  (emit-imm64 0 +sp-el2-pa+)
  (emit (a64-mov-sp 0))
  (emit-imm64 9 +shared-pa+)
  (emit (a64-mrs-currentel 10))
  (emit (a64-strw 10 9 +off-el2-cur+))

  (emit-imm64 0 +vbar-el2-pa+)
  (emit (a64-msr-vbar-el2 0))

  (emit-imm32 0 +actlr-impdef-en+)
  (emit (a64-msr-actlr-el2 0))
  (emit-imm32 0 +virt-vpidr+)
  (emit (a64-msr-vpidr-el2 0))
  (emit-imm32 0 +virt-vmpidr+)
  (emit (a64-msr-vmpidr-el2 0))

  (emit-imm64 0 +vtcr-el2-4k+)
  (emit (a64-msr-vtcr-el2 0))
  (emit-imm64 0 +vttbr-vm1+)
  (emit (a64-msr-vttbr-el2 0))
  (emit +insn-isb+)

  (emit-imm32 0 +hcr-all+)
  (emit (a64-msr-hcr-el2 0))
  (emit +insn-isb+)
  (emit (a64-mrs-hcr-el2 10))
  (emit (a64-strw 10 9 +off-hcr-read+))
  (emit +insn-tlbi-vmalls12e1is+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)

  ;; Drop to NS EL1h
  (emit-imm32 0 +spsr-el1h+)
  (emit (a64-msr-spsr-el2 0))
  (emit-imm64 0 +el1-boot-pa+)
  (emit (a64-msr-elr-el2 0))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL2 vector table: slot 8 (Lower EL AArch64 sync) jumps to +el2-sync-pa+ using x16
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el2-pa+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm64 16 +el2-sync-pa+)
          (emit (a64-br 16)))
        (emit-park-count +shared-pa+ +off-fault-cnt+ +off-fault-esr+ (a64-mrs-esr-el2 11))))

  ;; EL2 sync handler: scratch regs x16..x21 only (preserves EL1 x9..x15)
  (emit-at +el2-sync-pa+)
  (emit-imm64 16 +shared-pa+)
  (emit (a64-mrs-esr-el2 17))
  (let ((table (list (list +want-tid1-esr+  +off-tid1-cnt+  +off-tid1-esr+  +off-tid1-elr+  +hcr-after-tid1+)
                     (list +want-tid2-esr+  +off-tid2-cnt+  +off-tid2-esr+  +off-tid2-elr+  +hcr-after-tid2+)
                     (list +want-tid3-esr+  +off-tid3-cnt+  +off-tid3-esr+  +off-tid3-elr+  +hcr-after-tid3+)
                     (list +want-tidcp-esr+ +off-tidcp-cnt+ +off-tidcp-esr+ +off-tidcp-elr+ +hcr-after-tidcp+)
                     (list +want-tacr-esr+  +off-tacr-cnt+  +off-tacr-esr+  +off-tacr-elr+  +hcr-after-tacr+)
                     (list +want-tsw-esr+   +off-tsw-cnt+   +off-tsw-esr+   +off-tsw-elr+   +hcr-after-tsw+)
                     (list +want-tpc-esr+   +off-tpc-cnt+   +off-tpc-esr+   +off-tpc-elr+   +hcr-after-tpc+)
                     (list +want-tpu-esr+   +off-tpu-cnt+   +off-tpu-esr+   +off-tpu-elr+   +hcr-after-tpu+)
                     (list +want-ttlb-esr+  +off-ttlb-cnt+  +off-ttlb-esr+  +off-ttlb-elr+  +hcr-after-ttlb+)
                     (list +want-tdz-esr+   +off-tdz-cnt+   +off-tdz-esr+   +off-tdz-elr+   +hcr-after-tdz+)))
        (branches nil))
    (dolist (entry table)
      (emit-imm32 18 (first entry))
      (emit (a64-cmp-w-reg 17 18))
      (push *emit-pc* branches)
      (emit (a64-b-eq 0)))
    (setq branches (nreverse branches))

    ;; Unexpected fault handler
    (emit (a64-ldrw 19 16 +off-fault-cnt+))
    (emit (a64-addw-imm 19 19 1))
    (emit (a64-strw 19 16 +off-fault-cnt+))
    (emit (a64-strw 17 16 +off-fault-esr+))
    (emit (a64-b 0))

    ;; Per-trap handlers
    (loop for entry in table
          for b-pa in branches do
      (w32 b-pa (a64-b-eq (ash (- *emit-pc* b-pa) -2)))
      (emit-el2-trap-branch (second entry) (third entry) (fourth entry) (fifth entry)))))

(defun record-elr (idx)
  (setf (aref *elr-want* idx)
        (logand (+ +va-el1-high+ (- *emit-pc* +el1-high-pa+)) +all+)))

(defun emit-el1 ()
  ;; Low-PA trampoline: enable split 4 KiB Stage-1 MMU and jump to high VA
  (emit-at +el1-boot-pa+)
  (emit-imm64 9 +shared-pa+)
  (emit (a64-mrs-currentel 10))
  (emit (a64-strw 10 9 +off-el1-cur+))
  (emit-imm64 0 +mair-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +ttbr0-asid1+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 0 +va-el1-high+)
  (emit (a64-br 0))

  ;; High-VA EL1: set SP_EL1, VBAR_EL1, read virtualized MIDR/MPIDR, trigger all 10 traps
  (emit-at +el1-high-pa+)
  (emit-imm64 0 +va-sp-el1+)
  (emit (a64-mov-sp 0))
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)

  (emit-imm64 9 +va-shared+)
  (emit (a64-mrs-midr-el1 10))
  (emit (a64-strw 10 9 +off-midr-read+))
  (emit (a64-mrs-mpidr-el1 10))
  (emit (a64-strw 10 9 +off-mpidr-read+))

  ;; 1. TID1: MRS x10, AIDR_EL1
  (emit-imm32 10 +poison-val+)
  (record-elr 0)
  (emit (a64-mrs-aidr-el1 10))
  (emit (a64-strw 10 9 +off-aidr-val+))

  ;; 2. TID2: MRS x11, CLIDR_EL1
  (record-elr 1)
  (emit (a64-mrs-clidr-el1 11))
  (emit (a64-strw 11 9 +off-clidr-val+))

  ;; 3. TID3: MRS x12, ID_AA64PFR0_EL1
  (record-elr 2)
  (emit (a64-mrs-id-aa64pfr0-el1 12))

  ;; 4. TIDCP: MRS x13, L2CTLR_EL1
  (record-elr 3)
  (emit (a64-mrs-l2ctlr-el1 13))

  ;; 5. TACR: MRS x14, ACTLR_EL1
  (record-elr 4)
  (emit (a64-mrs-actlr-el1 14))

  ;; 6. TSW: DC CISW, x12 (x12 = 0)
  (emit-imm32 12 0)
  (record-elr 5)
  (emit (a64-dc-cisw 12))

  ;; 7. TPC: DC CIVAC, x11 (x11 = +va-shared+)
  (emit-imm64 11 +va-shared+)
  (record-elr 6)
  (emit (a64-dc-civac 11))

  ;; 8. TPU: IC IALLU
  (record-elr 7)
  (emit +insn-ic-iallu+)
  (emit +insn-isb+)

  ;; 9. TTLB: TLBI VMALLE1
  (record-elr 8)
  (emit +insn-tlbi-vmalle1+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)

  ;; 10. TDZ: DC ZVA, x10 (Stage-2 remapped page +va-iso+ -> Host PA #x80050000)
  (emit-imm64 10 +va-iso+)
  (record-elr 9)
  (emit (a64-dc-zva 10))
  (emit +insn-dsb-ish+)

  (emit-imm32 10 1)
  (emit (a64-strw 10 9 +off-ops-done+))
  (emit-imm32 10 +done-mark+)
  (emit (a64-strw 10 9 +off-done+))
  (emit (a64-b 0))

  ;; VBAR_EL1 vector table: every slot must remain untouched (el1_cnt == 0)
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (emit-park-count +va-shared+ +off-el1-cnt+ +off-el1-esr+ (a64-mrs-esr-el1 11))))

(defun test-horizon-el2-full-trap-matrix-milestone ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 128)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  ;; Pre-seed AIDR mailbox word with poison so 0 proves the retried MRS wrote it
  (w32 (+ +shared-pa+ +off-aidr-val+) +poison-val+)
  ;; Pre-seed 64-byte cache line at BOTH guest IPA and Host PA with distinct sentinels
  (dotimes (i 16)
    (declare (type u32 i))
    (w32 (+ +ipa-iso+ (* i 4)) (logior #xA5A50000 i))
    (w32 (+ +pa-vm1-host+ (* i 4)) (logior #x5A5A0000 i)))

  (build-page-tables)
  (emit-el3)
  (emit-el2)
  (emit-el1)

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
    (loop while (and (< steps 30000)
                     (= (r32 (+ +shared-pa+ +off-done+)) 0))
          do (ccplex-step)
             (setq steps (+ steps 1)))
    (when (/= (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
      (format t "DIAG steps=~D el3=~D el2=~D el1=~D hcr=~X tot=~D ops=~D el1f=~D,~X flt=~D,~X~%"
              steps
              (r32 (+ +shared-pa+ +off-el3-cur+))
              (r32 (+ +shared-pa+ +off-el2-cur+))
              (r32 (+ +shared-pa+ +off-el1-cur+))
              (r32 (+ +shared-pa+ +off-hcr-read+))
              (r32 (+ +shared-pa+ +off-total-cnt+))
              (r32 (+ +shared-pa+ +off-ops-done+))
              (r32 (+ +shared-pa+ +off-el1-cnt+))
              (r32 (+ +shared-pa+ +off-el1-esr+))
              (r32 (+ +shared-pa+ +off-fault-cnt+))
              (r32 (+ +shared-pa+ +off-fault-esr+)))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL2=8, EL1=4)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el2-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+)))
         '(12 8 4))
  (check "HCR_EL2 armed with RW|VM + all 10 trap bits (#x93F70001)"
         (r32 (+ +shared-pa+ +off-hcr-read+))
         +hcr-all+)
  (check "virtualized MIDR_EL1/MPIDR_EL1 match VPIDR_EL2/VMPIDR_EL2"
         (list (r32 (+ +shared-pa+ +off-midr-read+))
               (r32 (+ +shared-pa+ +off-mpidr-read+)))
         (list +virt-vpidr+ +virt-vmpidr+))
  (check "total HCR_EL2 trap count == 10"
         (r32 (+ +shared-pa+ +off-total-cnt+)) 10)
  (check "all 10 HCR_EL2 traps fired with exact ESR_EL2 and ELR_EL2"
         (list (list (r32 (+ +shared-pa+ +off-tid1-cnt+))  (r32 (+ +shared-pa+ +off-tid1-esr+))  (r32 (+ +shared-pa+ +off-tid1-elr+)))
               (list (r32 (+ +shared-pa+ +off-tid2-cnt+))  (r32 (+ +shared-pa+ +off-tid2-esr+))  (r32 (+ +shared-pa+ +off-tid2-elr+)))
               (list (r32 (+ +shared-pa+ +off-tid3-cnt+))  (r32 (+ +shared-pa+ +off-tid3-esr+))  (r32 (+ +shared-pa+ +off-tid3-elr+)))
               (list (r32 (+ +shared-pa+ +off-tidcp-cnt+)) (r32 (+ +shared-pa+ +off-tidcp-esr+)) (r32 (+ +shared-pa+ +off-tidcp-elr+)))
               (list (r32 (+ +shared-pa+ +off-tacr-cnt+))  (r32 (+ +shared-pa+ +off-tacr-esr+))  (r32 (+ +shared-pa+ +off-tacr-elr+)))
               (list (r32 (+ +shared-pa+ +off-tsw-cnt+))   (r32 (+ +shared-pa+ +off-tsw-esr+))   (r32 (+ +shared-pa+ +off-tsw-elr+)))
               (list (r32 (+ +shared-pa+ +off-tpc-cnt+))   (r32 (+ +shared-pa+ +off-tpc-esr+))   (r32 (+ +shared-pa+ +off-tpc-elr+)))
               (list (r32 (+ +shared-pa+ +off-tpu-cnt+))   (r32 (+ +shared-pa+ +off-tpu-esr+))   (r32 (+ +shared-pa+ +off-tpu-elr+)))
               (list (r32 (+ +shared-pa+ +off-ttlb-cnt+))  (r32 (+ +shared-pa+ +off-ttlb-esr+))  (r32 (+ +shared-pa+ +off-ttlb-elr+)))
               (list (r32 (+ +shared-pa+ +off-tdz-cnt+))   (r32 (+ +shared-pa+ +off-tdz-esr+))   (r32 (+ +shared-pa+ +off-tdz-elr+))))
         (list (list 1 +want-tid1-esr+  (aref *elr-want* 0))
               (list 1 +want-tid2-esr+  (aref *elr-want* 1))
               (list 1 +want-tid3-esr+  (aref *elr-want* 2))
               (list 1 +want-tidcp-esr+ (aref *elr-want* 3))
               (list 1 +want-tacr-esr+  (aref *elr-want* 4))
               (list 1 +want-tsw-esr+   (aref *elr-want* 5))
               (list 1 +want-tpc-esr+   (aref *elr-want* 6))
               (list 1 +want-tpu-esr+   (aref *elr-want* 7))
               (list 1 +want-ttlb-esr+  (aref *elr-want* 8))
               (list 1 +want-tdz-esr+   (aref *elr-want* 9))))
  (check "retried AIDR_EL1 and CLIDR_EL1 returned real values"
         (list (r32 (+ +shared-pa+ +off-aidr-val+))
               (r32 (+ +shared-pa+ +off-clidr-val+)))
         (list +want-aidr+ +want-clidr+))
  (check "DC ZVA zeroed 64-byte line at Host PA #x80050000"
         (loop for i from 0 below 16 collect (r32 (+ +pa-vm1-host+ (* i 4))))
         (make-list 16 :initial-element 0))
  (check "guest IPA #x80030000 remained untouched by Stage-2 DC ZVA"
         (loop for i from 0 below 16 collect (r32 (+ +ipa-iso+ (* i 4))))
         (loop for i from 0 below 16 collect (logior #xA5A50000 i)))
  (check "retried operations completed cleanly"
         (r32 (+ +shared-pa+ +off-ops-done+)) 1)
  (check "EL1 received ZERO unexpected traps (el1_cnt=0, el1_esr=0)"
         (list (r32 (+ +shared-pa+ +off-el1-cnt+))
               (r32 (+ +shared-pa+ +off-el1-esr+)))
         '(0 0))
  (check "zero unexpected EL2 faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el2-full-trap-matrix-milestone)
(format t "nx_ccplex_horizon_el2_full_trap_matrix_milestone: all passed~%")
