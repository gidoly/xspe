;;;; ccplex_horizon_el0_wfi_jit_cntvct.lisp - Slice 147: Horizon Kernel
;;;;   Live EL0 SCTLR_EL1.nTWI/nTWE WFI/WFE Trap Recovery + DC/IC JIT
;;;;   Self-Modifying Code + CNTVCT_EL0 User Access.
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures HCR_EL2.RW=1, SCR_EL3=#x501, CNTFRQ_EL0=19200000.
;;;;     - SYSCTR0_CNTCR=1 enabled at #x700F0000.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots; includes RWX EL0 JIT buffer page at
;;;;       #x00403000 with UXN=0, AP=01).
;;;;     - Sets SCTLR_EL1 with nTWI=0 (bit 16), nTWE=0 (bit 18), UCI=1 (bit 26)
;;;;       so EL0 WFI/WFE trap to EL1 (EC == #x01) and EL0 DC CVAU succeeds.
;;;;     - Sets CNTKCTL_EL1 = #x2 (EL0VCTEN=1) so EL0 can read CNTVCT_EL0 and
;;;;       CNTFRQ_EL0 without trapping.
;;;;     - Installs VBAR_EL1 unified EL0 synchronous handler (slot 8, +0x400;
;;;;       IRQ stays masked before ERET):
;;;;       - EC == #x01 (trapped WFI/WFE): records ISS bit 0 (0=WFI, 1=WFE),
;;;;         increments wfi-trap-cnt or wfe-trap-cnt, advances ELR_EL1 += 4,
;;;;         returns via ERET.
;;;;       - EC == #x15 (SVC #1): increments svc-cnt, returns 0 in x0, ERET.
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0, TPIDRRO_EL0=#xC0001470).
;;;;   - NS EL0t:
;;;;     - Executes WFI -> traps to EL1 (EC == #x01, ISS[0]=0, wfi-trap-cnt=1).
;;;;     - Executes WFE (consumes event=1 set by ERET) then WFE -> traps to EL1
;;;;       (EC == #x01, ISS[0]=1, wfe-trap-cnt=1).
;;;;     - Reads CNTFRQ_EL0 (19200000) and CNTVCT_EL0 twice with a short delay
;;;;       loop while host calls soc-advance so t2 > t1.
;;;;     - JIT self-modifying code at #x00403000:
;;;;       - Writes MOVZ w0, #0x1470; RET; DC CVAU + DSB ISH + IC IVAU +
;;;;         DSB ISH + ISB; BLR -> expects w0 == #x1470.
;;;;       - Patches to MOVZ w0, #0x2470; RET; DC CVAU + DSB ISH + IC IVAU +
;;;;         DSB ISH + ISB; BLR -> expects w0 == #x2470.
;;;;     - Executes SVC #1, verifies return value 0, writes done marker
;;;;       #xD1470000, and parks.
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
(defconstant +sysctr0-cntcr+   #x700F0000)

;; TZRAM layout (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +sp-el3-c0+       #x7C013000)

;; Physical DRAM layout (EL1 code shares 4 KiB page #x80010000, slot #x10)
(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-high-pa+     #x80010400)
(defconstant +el1-sync-pa+     #x80010800)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

;; EL0 backing physical pages
(defconstant +el0-code-pa+     #x80032000)
(defconstant +el0-jit-pa+      #x80033000)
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

;; Virtual addresses (unique (va >> 12) & #x3F TLB slots:
;;   EL0: #x02 (code), #x03 (jit RWX), #x04 (stack), #x05 (shared)
;;   EL1: #x10 (boot/high/sync), #x14 (VBAR_EL1), #x16 (SP_EL1), #x20 (shared))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-sync+     #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-jit+      #x0000000000403000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
;; +pte-el0-rw-ng+ (#xF43): UXN=0, AP=01 (EL0 RW), nG=1, AF=1, SH=3 (RWX for EL0)
(defconstant +pte-table+       #x003)
(defconstant +pte-el1-rw+      #x703)
(defconstant +pte-el1-ro+      #x783)
(defconstant +pte-el0-rw-ng+   #xF43)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-val+         #x0000000080190019)
(defconstant +mair-val+        #x00000000000000FF)
(defconstant +sctlr-on-uci+    #x04001005) ; M=1 | C=1 | I=1 | UCI=1; nTWI=0, nTWE=0
(defconstant +cntkctl-el0vct+  #x00000002) ; EL0VCTEN=1
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)

;; Test values & sentinels
(defconstant +jit-val-1+       #x1470)
(defconstant +jit-val-2+       #x2470)
(defconstant +tpidrro-tag+     #xC0001470)
(defconstant +done-mark+       #xD1470000)
(defconstant +fail-mark+       #xBAD14700)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+       #x00)
(defconstant +off-el1-cur+       #x04)
(defconstant +off-el0-cur+       #x08)
(defconstant +off-wfi-cnt+       #x0C)
(defconstant +off-wfi-esr+       #x10)
(defconstant +off-wfi-ti+        #x14)
(defconstant +off-wfe-cnt+       #x18)
(defconstant +off-wfe-esr+       #x1C)
(defconstant +off-wfe-ti+        #x20)
(defconstant +off-cntfrq+        #x24)
(defconstant +off-cntvct-t1+     #x28) ; 64-bit
(defconstant +off-cntvct-t2+     #x30) ; 64-bit
(defconstant +off-jit-1+         #x38)
(defconstant +off-jit-2+         #x3C)
(defconstant +off-svc-cnt+       #x40)
(defconstant +off-svc-esr+       #x44)
(defconstant +off-svc-ret+       #x48)
(defconstant +off-el0-tpidrro+   #x4C)
(defconstant +off-fault-cnt+     #x50)
(defconstant +off-fault-esr+     #x54)
(defconstant +off-done+          #x58)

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

(defun r64 (pa)
  (declare (type u64 pa))
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

;; Minimal AArch64 instruction encoders
(defun a64-movz-w (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #x52800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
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
(defun a64-subsw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x71000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-addx-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x0A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-w-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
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
(defun a64-blr (rn)
  (declare (type u32 rn))
  (logior #xD63F0000 (ash rn 5)))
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

(defun a64-dc-cvau (rt)          (declare (type u32 rt)) (logior #xD50B7B20 rt))
(defun a64-ic-ivau (rt)          (declare (type u32 rt)) (logior #xD50B7520 rt))

(defun a64-msr-cntfrq-el0 (rt)   (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-mrs-cntfrq-el0 (rt)   (declare (type u32 rt)) (logior #xD53BE000 rt))
(defun a64-mrs-cntvct-el0 (rt)   (declare (type u32 rt)) (logior #xD53BE040 rt))
(defun a64-msr-cntkctl-el1 (rt)  (declare (type u32 rt)) (logior #xD518E100 rt))
(defun a64-msr-tpidrro-el0 (rt)  (declare (type u32 rt)) (logior #xD51BD060 rt))
(defun a64-mrs-tpidrro-el0 (rt)  (declare (type u32 rt)) (logior #xD53BD060 rt))
(defun a64-mrs-currentel (rt)    (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)       (declare (type u32 rt)) (logior #xD5184100 rt))

(defun a64-msr-scr-el3 (rt)      (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)      (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-hcr-el2 (rt)      (declare (type u32 rt)) (logior #xD51C1100 rt))

(defun a64-msr-vbar-el1 (rt)     (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)      (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-elr-el1 (rt)      (declare (type u32 rt)) (logior #xD5384020 rt))
(defun a64-mrs-esr-el1 (rt)      (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)     (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)    (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)    (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)      (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)    (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-wfe+     #xD503205F)
(defconstant +insn-wfi+     #xD503207F)
(defconstant +insn-dsb-ish+ #xD5033B9F)
(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-ret+     #xD65F03C0)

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
    (w64 (+ +pt0-l1+    (* i 8)) 0)
    (w64 (+ +pt0-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0-l3-id+ (* i 8)) 0)
    (w64 (+ +pt1-l1+    (* i 8)) 0)
    (w64 (+ +pt1-l2+    (* i 8)) 0)
    (w64 (+ +pt1-l3+    (* i 8)) 0))
  ;; TTBR0_EL1 (ASID=1): EL0 code/jit/stack/shared + temp EL1 identity page
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+  +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+  +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 3 8))    (logior +el0-jit-pa+  +pte-el0-rw-ng+))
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

  ;; Configure timer, HCR_EL2.RW=1, SCR_EL3=#x501, and ERET to NS EL1h
  (emit-imm32 10 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 10))
  (emit-imm32 10 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 10))
  (emit-imm32 10 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 10))
  (emit-imm32 10 +spsr-el1h+)
  (emit (a64-msr-spsr-el3 10))
  (emit-imm32 10 +el1-boot-pa+)
  (emit (a64-msr-elr-el3 10))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el1 ()
  ;; Identity boot stub: record CurrentEL, enable split MMU with nTWI=0/nTWE=0/UCI=1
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
  (emit-imm32 0 +sctlr-on-uci+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 5 +va-el1-high+)
  (emit (a64-br 5))

  ;; High-VA EL1h setup: install VBAR_EL1/SP_EL1, CNTKCTL_EL1.EL0VCTEN=1, drop to EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit-imm32 10 +cntkctl-el0vct+)
  (emit (a64-msr-cntkctl-el1 10))
  (emit +insn-isb+)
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

  ;; VBAR_EL1: slot 8 (+0x400) -> unified sync handler; all others fault-park
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm64 10 +va-el1-sync+)
          (emit (a64-br 10)))
        (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

  ;; Unified high-VA EL1 synchronous handler (never unmask IRQ before ERET)
  (emit-at +el1-sync-pa+)
  (let ((b-not-wfx 0) (b-not-wfi 0) (b-not-svc 0)
        (b-done-wfi 0) (b-done-wfe 0))
    (declare (type u64 b-not-wfx b-not-wfi b-not-svc b-done-wfi b-done-wfe))
    (emit (a64-mrs-esr-el1 10))
    (emit-imm64 12 +va-shared+)
    (emit (a64-lsr-w-26 11 10))

    ;; EC == #x01: trapped WFI (ISS[0]=0) or WFE (ISS[0]=1)
    (emit (a64-cmp-w-imm 11 #x01))
    (setq b-not-wfx *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm32 13 1)
    (emit (a64-and-w-reg 14 10 13))
    (emit (a64-cmp-w-imm 14 0))
    (setq b-not-wfi *emit-pc*)
    (emit (a64-b-ne 0))
    ;; WFI path: ISS[0] == 0
    (emit (a64-strw 10 12 +off-wfi-esr+))
    (emit (a64-strw 14 12 +off-wfi-ti+))
    (emit (a64-ldrw 13 12 +off-wfi-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-wfi-cnt+))
    (emit (a64-mrs-elr-el1 13))
    (emit (a64-addx-imm 13 13 4))
    (emit (a64-msr-elr-el1 13))
    (setq b-done-wfi *emit-pc*)
    (emit (a64-b 0))
    ;; WFE path: ISS[0] == 1
    (patch-b-ne b-not-wfi *emit-pc*)
    (emit (a64-strw 10 12 +off-wfe-esr+))
    (emit (a64-strw 14 12 +off-wfe-ti+))
    (emit (a64-ldrw 13 12 +off-wfe-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-wfe-cnt+))
    (emit (a64-mrs-elr-el1 13))
    (emit (a64-addx-imm 13 13 4))
    (emit (a64-msr-elr-el1 13))
    (setq b-done-wfe *emit-pc*)
    (emit (a64-b 0))

    ;; EC == #x15: SVC #1 -> record count, return 0 in x0
    (patch-b-ne b-not-wfx *emit-pc*)
    (emit (a64-cmp-w-imm 11 #x15))
    (setq b-not-svc *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-strw 10 12 +off-svc-esr+))
    (emit (a64-ldrw 13 12 +off-svc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-cnt+))
    (emit-imm32 0 0)

    ;; Common ERET exit
    (let ((eret-pa *emit-pc*))
      (declare (type u64 eret-pa))
      (patch-b b-done-wfi eret-pa)
      (patch-b b-done-wfe eret-pa)
      (emit +insn-dsb-ish+)
      (emit +insn-isb+)
      (emit +insn-eret+))

    ;; Unexpected EC -> fault-park
    (let ((bad-pa *emit-pc*))
      (declare (type u64 bad-pa))
      (patch-b-ne b-not-svc bad-pa)
      (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11)))))

(defun emit-el0 ()
  ;; x19 holds +va-el0-shared+ (preserved across sync handler)
  (emit-at +el0-code-pa+)
  (let ((b-fail 0))
    (declare (type u64 b-fail))
    (emit-imm64 19 +va-el0-shared+)
    ;; Record EL0 level (0) and TPIDRRO_EL0
    (emit-imm32 10 0)
    (emit (a64-strw 10 19 +off-el0-cur+))
    (emit (a64-mrs-tpidrro-el0 10))
    (emit (a64-strw 10 19 +off-el0-tpidrro+))

    ;; Trapped WFI (EC=#x01, ISS[0]=0), then WFE (consumes event=1 set by ERET)
    ;; followed by trapped WFE (EC=#x01, ISS[0]=1)
    (emit +insn-wfi+)
    (emit +insn-wfe+)
    (emit +insn-wfe+)

    ;; Read CNTFRQ_EL0 and CNTVCT_EL0 twice with delay loop so t2 > t1
    (emit (a64-mrs-cntfrq-el0 10))
    (emit (a64-strw 10 19 +off-cntfrq+))
    (emit (a64-mrs-cntvct-el0 10))
    (emit (a64-strx 10 19 +off-cntvct-t1+))
    (emit-imm32 10 64)
    (emit (a64-subsw-imm 10 10 1))
    (emit (a64-b-ne -1))
    (emit (a64-mrs-cntvct-el0 10))
    (emit (a64-strx 10 19 +off-cntvct-t2+))

    ;; EL0 JIT self-modifying code at +va-el0-jit+ (#x00403000)
    (emit-imm64 15 +va-el0-jit+)
    (emit-imm32 11 (a64-movz-w 0 +jit-val-1+ 0))
    (emit-imm32 12 +insn-ret+)
    (emit (a64-strw 11 15 0))
    (emit (a64-strw 12 15 4))
    (emit (a64-dc-cvau 15))
    (emit +insn-dsb-ish+)
    (emit (a64-ic-ivau 15))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit (a64-blr 15))
    (emit (a64-strw 0 19 +off-jit-1+))

    ;; Patch JIT buffer to MOVZ w0, #0x2470; RET and flush D/I caches
    (emit-imm32 11 (a64-movz-w 0 +jit-val-2+ 0))
    (emit (a64-strw 11 15 0))
    (emit (a64-dc-cvau 15))
    (emit +insn-dsb-ish+)
    (emit (a64-ic-ivau 15))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit (a64-blr 15))
    (emit (a64-strw 0 19 +off-jit-2+))

    ;; SVC #1 -> expect x0 == 0
    (emit (a64-svc 1))
    (emit (a64-strw 0 19 +off-svc-ret+))
    (emit (a64-cmp-w-imm 0 0))
    (setq b-fail *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Success marker and park
    (emit-imm32 10 +done-mark+)
    (emit (a64-strw 10 19 +off-done+))
    (emit (a64-b 0))

    ;; Failure marker and park
    (let ((fail-pa *emit-pc*))
      (declare (type u64 fail-pa))
      (patch-b-ne b-fail fail-pa)
      (emit-imm32 10 +fail-mark+)
      (emit (a64-strw 10 19 +off-done+))
      (emit (a64-b 0)))))

(defun test-horizon-el0-wfi-jit-cntvct ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  ;; Enable SYSCTR0 counter so CNTVCT_EL0 advances on soc-advance
  (w32 +sysctr0-cntcr+ 1)
  (build-page-tables)
  (emit-el3)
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
             (when (= (logand steps #x1F) 0)
               (sys.nx.soc::soc-advance 10))
             (setq steps (+ steps 1))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL1=4, EL0=0)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+))
               (r32 (+ +shared-pa+ +off-el0-cur+)))
         '(12 4 0))
  (check "EL0 WFI trap (EC=#x01, ISS[0]=0, wfi-trap-cnt=1)"
         (list (r32 (+ +shared-pa+ +off-wfi-cnt+))
               (ash (r32 (+ +shared-pa+ +off-wfi-esr+)) -26)
               (r32 (+ +shared-pa+ +off-wfi-ti+)))
         '(1 #x01 0))
  (check "EL0 WFE trap (EC=#x01, ISS[0]=1, wfe-trap-cnt=1)"
         (list (r32 (+ +shared-pa+ +off-wfe-cnt+))
               (ash (r32 (+ +shared-pa+ +off-wfe-esr+)) -26)
               (r32 (+ +shared-pa+ +off-wfe-ti+)))
         '(1 #x01 1))
  (check "EL0 CNTFRQ_EL0 == 19200000"
         (r32 (+ +shared-pa+ +off-cntfrq+)) +cntfrq-19m2+)
  (check "EL0 CNTVCT_EL0 monotonic (t2 > t1)"
         (> (r64 (+ +shared-pa+ +off-cntvct-t2+))
            (r64 (+ +shared-pa+ +off-cntvct-t1+)))
         t)
  (check "EL0 JIT self-modifying code (#x1470, #x2470)"
         (list (r32 (+ +shared-pa+ +off-jit-1+))
               (r32 (+ +shared-pa+ +off-jit-2+)))
         (list +jit-val-1+ +jit-val-2+))
  (check "SVC #1 dispatch (EC=#x15, svc-cnt=1, ret=0)"
         (list (r32 (+ +shared-pa+ +off-svc-cnt+))
               (ash (r32 (+ +shared-pa+ +off-svc-esr+)) -26)
               (r32 (+ +shared-pa+ +off-svc-ret+)))
         '(1 #x15 0))
  (check "TPIDRRO_EL0 preserved in EL0"
         (r32 (+ +shared-pa+ +off-el0-tpidrro+)) +tpidrro-tag+)
  (check "zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el0-wfi-jit-cntvct)
(format t "nx_ccplex_horizon_el0_wfi_jit_cntvct: all passed~%")
