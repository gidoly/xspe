;;;; ccplex_horizon_el2_vpidr_ttlb.lisp - Slice 186: Horizon Kernel
;;;;   VPIDR_EL2 / VMPIDR_EL2 Virtual CPU IDs & HCR_EL2.TTLB TLBI Trap to EL2.
;;;;   - Core 0 boots Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures CNTFRQ_EL0=19200000, HCR_EL2.RW=1, SCR_EL3=#x501.
;;;;     - ERETs to NS EL2h.
;;;;   - NS EL2h:
;;;;     - Installs VBAR_EL2 vector table (slot 8, +0x400 -> +el2-sync-pa+).
;;;;     - Sets VPIDR_EL2 = #x410FD034 (Cortex-A53 style virtual MIDR),
;;;;       VMPIDR_EL2 = #x80000103 (virtual MPIDR: Aff1=1, Aff0=3),
;;;;       and HCR_EL2 = #x82000000 (RW=1 | TTLB=1, bit 25).
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1).
;;;;     - Installs VBAR_EL1 (every slot increments +off-el1-cnt+ and parks).
;;;;     - Executes MRS MIDR_EL1 -> reads virtualized VPIDR_EL2 (#x410FD034).
;;;;     - Executes MRS MPIDR_EL1 -> reads virtualized VMPIDR_EL2 (#x80000103).
;;;;     - Executes TLBI VMALLE1 (#xD508871F) -> traps to EL2 (EC=#x18,
;;;;       ESR=#x621023EE). EL2 increments ttlb_cnt, clears HCR_EL2.TTLB=0,
;;;;       does NOT advance ELR_EL2, and ERETs so the retried TLBI VMALLE1
;;;;       executes cleanly!
;;;;     - Writes +done-mark+ and parks.
;;;;   - Verifies VPIDR_EL2/VMPIDR_EL2 reads, ttlb_cnt == 1, EC == #x18,
;;;;     exact ESR/ELR, zero unexpected EL1/EL2 faults, and
;;;;     sys.nx.soc::*soc-unmapped* == 0.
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

;; Physical DRAM layout (EL1 code shares 4 KiB page #x80010000)
(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-high-pa+     #x80010400)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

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

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+       #x003)
(defconstant +pte-el1-rw+      #x703)
(defconstant +pte-el1-ro+      #x783)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-val+         #x0000000080190019)
(defconstant +mair-val+        #x00000000000000FF)
(defconstant +sctlr-on+        #x00001005) ; M=1 | C=1 | I=1
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000) ; RW=1, TTLB=0
(defconstant +hcr-el2-rw-ttlb+ #x82000000) ; RW=1 | TTLB=1 (bit 25)
(defconstant +virt-vpidr+      #x410FD034)
(defconstant +virt-vmpidr+     #x80000103)
(defconstant +spsr-el2h+       #x000003C9)
(defconstant +spsr-el1h+       #x000003C5)

;; Expected ESR_EL2 for TLBI VMALLE1 (op0=1,op2=0,op1=0,crn=8,rt=31,crm=7,dir=0):
;;   EC=#x18, IL=1 -> #x62000000 | #x1023EE = #x621023EE
(defconstant +want-ttlb-esr+   #x621023EE)

;; Sentinels
(defconstant +done-mark+       #xD1860000)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+
(defconstant +off-el3-cur+     #x00)
(defconstant +off-el2-cur+     #x04)
(defconstant +off-el1-cur+     #x08)
(defconstant +off-hcr-read+    #x0C)
(defconstant +off-midr-read+   #x10)
(defconstant +off-mpidr-read+  #x14)
(defconstant +off-ttlb-cnt+    #x18)
(defconstant +off-ttlb-esr+    #x1C)
(defconstant +off-ttlb-elr+    #x20)
(defconstant +off-tlbi-done+   #x24)
(defconstant +off-el1-cnt+     #x28)
(defconstant +off-el1-esr+     #x2C)
(defconstant +off-fault-cnt+   #x30)
(defconstant +off-fault-esr+   #x34)
(defconstant +off-done+        #x38)

(defparameter *ttlb-elr-want* 0)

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

(defun a64-msr-cntfrq-el0 (rt) (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-mrs-currentel (rt)  (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-mrs-midr-el1 (rt)   (declare (type u32 rt)) (logior #xD5380000 rt))
(defun a64-mrs-mpidr-el1 (rt)  (declare (type u32 rt)) (logior #xD53800A0 rt))

(defun a64-msr-scr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)   (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4020 rt))

(defun a64-msr-vpidr-el2 (rt)  (declare (type u32 rt)) (logior #xD51C0000 rt))
(defun a64-msr-vmpidr-el2 (rt) (declare (type u32 rt)) (logior #xD51C00A0 rt))
(defun a64-msr-hcr-el2 (rt)    (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-mrs-hcr-el2 (rt)    (declare (type u32 rt)) (logior #xD53C1100 rt))
(defun a64-msr-vbar-el2 (rt)   (declare (type u32 rt)) (logior #xD51CC000 rt))
(defun a64-msr-spsr-el2 (rt)   (declare (type u32 rt)) (logior #xD51C4000 rt))
(defun a64-msr-elr-el2 (rt)    (declare (type u32 rt)) (logior #xD51C4020 rt))
(defun a64-mrs-elr-el2 (rt)    (declare (type u32 rt)) (logior #xD53C4020 rt))
(defun a64-mrs-esr-el2 (rt)    (declare (type u32 rt)) (logior #xD53C5200 rt))

(defun a64-msr-vbar-el1 (rt)   (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-mrs-esr-el1 (rt)    (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)   (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)  (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)  (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)    (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)  (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-tlbi-vmalle1+ #xD508871F)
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
  (when (/= (logand (ash val -16) #xFFFF) 0)
    (emit (a64-movk rd (logand (ash val -16) #xFFFF) 1))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (when (/= (logand (ash val -16) #xFFFF) 0)
    (emit (a64-movk rd (logand (ash val -16) #xFFFF) 1)))
  (when (/= (logand (ash val -32) #xFFFF) 0)
    (emit (a64-movk rd (logand (ash val -32) #xFFFF) 2)))
  (when (/= (logand (ash val -48) #xFFFF) 0)
    (emit (a64-movk rd (logand (ash val -48) #xFFFF) 3))))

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
  (zero-page +pt0-l1+) (zero-page +pt0-l2-lo+) (zero-page +pt0-l3-lo+)
  (zero-page +pt0-l2-id+) (zero-page +pt0-l3-id+)
  (zero-page +pt1-l1+) (zero-page +pt1-l2+) (zero-page +pt1-l3+)

  ;; TTBR0 identity map for EL1 boot trampoline page #x80010000
  (w64 (+ +pt0-l1+ (* 2 8)) (logior +pt0-l2-id+ +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8)) (logior +pt0-l3-id+ +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot-pa+ +pte-el1-ro+))

  ;; TTBR1 high-half map for EL1 code/vectors/stack/shared mailbox
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+ +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8)) (logior +pt1-l3+ +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8)) (logior +el1-boot-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8)) (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8)) (logior #x80016000 +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8)) (logior +shared-pa+ +pte-el1-rw+)))

(defun emit-el3 ()
  (emit-at +tzram-c0+)
  (emit-imm64 0 +sp-el3-c0+)
  (emit (a64-mov-sp 0))
  (emit-imm64 9 +shared-pa+)
  (emit (a64-mrs-currentel 10))
  (emit (a64-strw 10 9 +off-el3-cur+))
  (emit-imm32 0 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 0))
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

(defun emit-el2 ()
  ;; NS EL2h entry: record CurrentEL, set VBAR_EL2, VPIDR_EL2, VMPIDR_EL2, HCR_EL2=RW|TTLB
  (emit-at +el2-boot-pa+)
  (emit-imm64 0 +sp-el2-pa+)
  (emit (a64-mov-sp 0))
  (emit-imm64 9 +shared-pa+)
  (emit (a64-mrs-currentel 10))
  (emit (a64-strw 10 9 +off-el2-cur+))

  (emit-imm64 0 +vbar-el2-pa+)
  (emit (a64-msr-vbar-el2 0))

  (emit-imm32 0 +virt-vpidr+)
  (emit (a64-msr-vpidr-el2 0))
  (emit-imm32 0 +virt-vmpidr+)
  (emit (a64-msr-vmpidr-el2 0))

  (emit-imm32 0 +hcr-el2-rw-ttlb+)
  (emit (a64-msr-hcr-el2 0))
  (emit +insn-isb+)
  (emit (a64-mrs-hcr-el2 10))
  (emit (a64-strw 10 9 +off-hcr-read+))

  ;; Drop to NS EL1h
  (emit-imm32 0 +spsr-el1h+)
  (emit (a64-msr-spsr-el2 0))
  (emit-imm64 0 +el1-boot-pa+)
  (emit (a64-msr-elr-el2 0))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL2 vector table: default slots record fault; slot 8 (Lower EL AArch64 sync) jumps to +el2-sync-pa+
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el2-pa+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm64 15 +el2-sync-pa+)
          (emit (a64-br 15)))
        (emit-park-count +shared-pa+ +off-fault-cnt+ +off-fault-esr+ (a64-mrs-esr-el2 11))))

  ;; EL2 sync handler: expects EC=#x18 TLBI VMALLE1 trap (#x621023EE).
  ;; Use x16..x21 as scratch so EL1's live registers (x9 = +va-shared+, x10..) remain intact.
  (emit-at +el2-sync-pa+)
  (emit-imm64 16 +shared-pa+)
  (emit (a64-mrs-esr-el2 17))
  (emit-imm32 18 +want-ttlb-esr+)
  (emit (logior #x6B00001F (ash 18 16) (ash 17 5))) ; cmp w17, w18
  (let ((fault-off 0)
        (b-pc *emit-pc*))
    (emit (a64-b-ne 0)) ; patched below
    (emit (a64-ldrw 19 16 +off-ttlb-cnt+))
    (emit (a64-addw-imm 19 19 1))
    (emit (a64-strw 19 16 +off-ttlb-cnt+))
    (emit (a64-strw 17 16 +off-ttlb-esr+))
    (emit (a64-mrs-elr-el2 20))
    (emit (a64-strw 20 16 +off-ttlb-elr+))
    ;; Clear HCR_EL2.TTLB (keep RW=1) and ERET without advancing ELR_EL2 so TLBI retries cleanly
    (emit-imm32 21 +hcr-el2-rw+)
    (emit (a64-msr-hcr-el2 21))
    (emit +insn-isb+)
    (emit +insn-eret+)
    ;; Unexpected fault handler
    (setq fault-off (ash (- *emit-pc* b-pc) -2))
    (w32 b-pc (a64-b-ne fault-off))
    (emit (a64-ldrw 19 16 +off-fault-cnt+))
    (emit (a64-addw-imm 19 19 1))
    (emit (a64-strw 19 16 +off-fault-cnt+))
    (emit (a64-strw 17 16 +off-fault-esr+))
    (emit (a64-b 0))))

(defun emit-el1 ()
  ;; Low-PA trampoline: enable split 4 KiB MMU and jump to high VA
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

  ;; High-VA EL1: set SP_EL1, VBAR_EL1, read MIDR_EL1/MPIDR_EL1, trigger TLBI VMALLE1 trap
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

  ;; First execution traps to EL2 (TTLB=1); retried execution after EL2 clears TTLB succeeds
  (setq *ttlb-elr-want* (logand (+ +va-el1-high+ (- *emit-pc* +el1-high-pa+)) +all+))
  (emit +insn-tlbi-vmalle1+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)

  (emit-imm32 10 1)
  (emit (a64-strw 10 9 +off-tlbi-done+))
  (emit-imm32 10 +done-mark+)
  (emit (a64-strw 10 9 +off-done+))
  (emit (a64-b 0))

  ;; VBAR_EL1 vector table: every slot must remain untouched (el1_cnt == 0)
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (emit-park-count +va-shared+ +off-el1-cnt+ +off-el1-esr+ (a64-mrs-esr-el1 11))))

(defun test-horizon-el2-vpidr-ttlb ()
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
             (setq steps (+ steps 1)))
    (when (/= (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
      (format t "DIAG steps=~D el3=~D el2=~D el1=~D hcr=~X midr=~X mpidr=~X ttlb=~D,~X,~X tlbi_done=~D el1f=~D,~X flt=~D,~X want_esr=~X want_elr=~X~%"
              steps
              (r32 (+ +shared-pa+ +off-el3-cur+))
              (r32 (+ +shared-pa+ +off-el2-cur+))
              (r32 (+ +shared-pa+ +off-el1-cur+))
              (r32 (+ +shared-pa+ +off-hcr-read+))
              (r32 (+ +shared-pa+ +off-midr-read+))
              (r32 (+ +shared-pa+ +off-mpidr-read+))
              (r32 (+ +shared-pa+ +off-ttlb-cnt+))
              (r32 (+ +shared-pa+ +off-ttlb-esr+))
              (r32 (+ +shared-pa+ +off-ttlb-elr+))
              (r32 (+ +shared-pa+ +off-tlbi-done+))
              (r32 (+ +shared-pa+ +off-el1-cnt+))
              (r32 (+ +shared-pa+ +off-el1-esr+))
              (r32 (+ +shared-pa+ +off-fault-cnt+))
              (r32 (+ +shared-pa+ +off-fault-esr+))
              +want-ttlb-esr+
              *ttlb-elr-want*)))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL2=8, EL1=4)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el2-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+)))
         '(12 8 4))
  (check "HCR_EL2.RW|TTLB armed (#x82000000)"
         (r32 (+ +shared-pa+ +off-hcr-read+))
         +hcr-el2-rw-ttlb+)
  (check "NS EL1 MRS MIDR_EL1 returns VPIDR_EL2 (#x410FD034)"
         (r32 (+ +shared-pa+ +off-midr-read+))
         +virt-vpidr+)
  (check "NS EL1 MRS MPIDR_EL1 returns VMPIDR_EL2 (#x80000103)"
         (r32 (+ +shared-pa+ +off-mpidr-read+))
         +virt-vmpidr+)
  (check "NS EL1->EL2 TTLB trap on TLBI VMALLE1 (EC=#x18, ESR=#x621023EE)"
         (list (r32 (+ +shared-pa+ +off-ttlb-cnt+))
               (r32 (+ +shared-pa+ +off-ttlb-esr+))
               (r32 (+ +shared-pa+ +off-ttlb-elr+)))
         (list 1 +want-ttlb-esr+ *ttlb-elr-want*))
  (check "retried TLBI VMALLE1 completed cleanly"
         (r32 (+ +shared-pa+ +off-tlbi-done+)) 1)
  (check "EL1 received ZERO unexpected traps (el1_cnt=0, el1_esr=0)"
         (list (r32 (+ +shared-pa+ +off-el1-cnt+))
               (r32 (+ +shared-pa+ +off-el1-esr+)))
         '(0 0))
  (check "zero unexpected EL2 faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el2-vpidr-ttlb)
(format t "nx_ccplex_horizon_el2_vpidr_ttlb: all passed~%")
