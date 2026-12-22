;;;; ccplex_horizon_el0_uxn_tpidr_traps.lisp - Slice 148: Horizon Kernel
;;;;   Live EL0 UXN Instruction Abort (EC=#x20, IFSC=#x0F) + EL0
;;;;   MSR TPIDRRO_EL0 Write Trap (EC=#x00) + TPIDR_EL0 User R/W Recovery.
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures HCR_EL2.RW=1, SCR_EL3=#x501, CNTFRQ_EL0=19200000.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots).
;;;;     - Maps EL0 page #x00403000 initially with UXN=1 (bit 54) containing
;;;;       MOVZ w0, #0x1480; RET, and maps L3 table +pt0-l3-lo+ into TTBR1 at
;;;;       #xFFFFFFFF80021000 so EL1 can clear UXN on fault.
;;;;     - Installs VBAR_EL1 unified EL0 synchronous handler (slot 8, +0x400;
;;;;       IRQ stays masked before ERET):
;;;;       - EC == #x20 (Instruction Abort, IFSC == #x0F): verifies
;;;;         FAR_EL1 == #x00403000, clears UXN (bit 54) in L3[3], executes
;;;;         DSB ISH + TLBI VAE1 + DSB ISH + ISB, increments uxn-fault-cnt,
;;;;         leaves ELR_EL1 unchanged so ERET retries the fetch cleanly.
;;;;       - EC == #x00 (UNDEFINED from EL0 MSR TPIDRRO_EL0; verified in
;;;;         src/isa/arm/a64/sys.lisp:137 & el.lisp:206): records ESR_EL1,
;;;;         increments tpidrro-trap-cnt, advances ELR_EL1 += 4, ERET.
;;;;       - EC == #x15 (SVC #1): increments svc-cnt, returns 0 in x0, ERET.
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0, TPIDRRO_EL0=#xC0001480,
;;;;       TPIDR_EL0=0).
;;;;   - NS EL0t:
;;;;     - Writes and reads back TPIDR_EL0 = #x1480CAFE (no trap).
;;;;     - Attempts MSR TPIDRRO_EL0, #xBAD00000 -> traps to EL1 (EC=#x00,
;;;;       tpidrro-trap-cnt=1); TPIDRRO_EL0 remains #xC0001480.
;;;;     - Calls BLR to #x00403000 (initially UXN=1) -> EC=#x20, IFSC=#x0F,
;;;;       FAR_EL1=#x00403000 -> EL1 clears UXN + TLBI VAE1 + ERET retry ->
;;;;       returns w0 == #x1480 (uxn-fault-cnt=1).
;;;;     - Invokes SVC #1, verifies x0 == 0, writes #xD1480000, and parks.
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

;; Physical DRAM layout (EL1 code shares 4 KiB page #x80010000, slot #x10)
(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-high-pa+     #x80010400)
(defconstant +el1-sync-pa+     #x80010800)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

;; EL0 backing physical pages
(defconstant +el0-code-pa+     #x80032000)
(defconstant +el0-uxn-pa+      #x80033000)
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
;;   EL0: #x02 (code), #x03 (uxn target), #x04 (stack), #x05 (shared)
;;   EL1: #x10 (boot/high/sync), #x14 (VBAR_EL1), #x16 (SP_EL1),
;;        #x20 (shared), #x21 (TTBR0 L3 table alias))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-sync+     #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)
(defconstant +va-pt0-l3-lo+    #xFFFFFFFF80021000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-uxn+      #x0000000000403000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
;; +pte-el0-rw-ng+ (#xF43): UXN=0, AP=01 (EL0 RW), nG=1, AF=1, SH=3
;; +pte-el0-rw-ng-uxn+: same with UXN=1 (bit 54)
(defconstant +pte-table+       #x003)
(defconstant +pte-el1-rw+      #x703)
(defconstant +pte-el1-ro+      #x783)
(defconstant +pte-el0-rw-ng+   #xF43)
(defconstant +pte-el0-rw-ng-uxn+ #x0040000000000F43)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-val+         #x0000000080190019)
(defconstant +mair-val+        #x00000000000000FF)
(defconstant +sctlr-on+        #x00001005) ; M=1 | C=1 | I=1
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)

;; Test values & sentinels
(defconstant +uxn-ret-val+     #x1480)
(defconstant +tpidr-val+       #x1480CAFE)
(defconstant +tpidrro-tag+     #xC0001480)
(defconstant +tpidrro-bad+     #xBAD00000)
(defconstant +done-mark+       #xD1480000)
(defconstant +fail-mark+       #xBAD14800)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+       #x00)
(defconstant +off-el1-cur+       #x04)
(defconstant +off-el0-cur+       #x08)
(defconstant +off-el0-tpidr+     #x0C)
(defconstant +off-tpidrro-cnt+   #x10)
(defconstant +off-tpidrro-esr+   #x14)
(defconstant +off-el0-tpidrro+   #x18)
(defconstant +off-uxn-cnt+       #x1C)
(defconstant +off-uxn-esr+       #x20)
(defconstant +off-uxn-far+       #x24)
(defconstant +off-uxn-ret+       #x28)
(defconstant +off-svc-cnt+       #x2C)
(defconstant +off-svc-esr+       #x30)
(defconstant +off-svc-ret+       #x34)
(defconstant +off-fault-cnt+     #x38)
(defconstant +off-fault-esr+     #x3C)
(defconstant +off-done+          #x40)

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
(defun a64-cmp-x-reg (rn rm)
  (declare (type u32 rn rm))
  (logior #xEB00001F (ash rm 16) (ash rn 5)))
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

(defun a64-tlbi-vae1 (rt)         (declare (type u32 rt)) (logior #xD5088720 rt))

(defun a64-msr-cntfrq-el0 (rt)   (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-tpidr-el0 (rt)    (declare (type u32 rt)) (logior #xD51BD040 rt))
(defun a64-mrs-tpidr-el0 (rt)    (declare (type u32 rt)) (logior #xD53BD040 rt))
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
(defun a64-mrs-far-el1 (rt)      (declare (type u32 rt)) (logior #xD5386000 rt))
(defun a64-msr-mair-el1 (rt)     (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)    (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)    (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)      (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)    (declare (type u32 rt)) (logior #xD5181000 rt))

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
  ;; TTBR0_EL1 (ASID=1): EL0 code, UXN target (initially UXN=1), stack, shared, ID stub
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+  +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+  +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 3 8))    (logior +el0-uxn-pa+  +pte-el0-rw-ng-uxn+))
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
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x21 8))  (logior +pt0-l3-lo+   +pte-el1-rw+)))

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
  (emit-imm64 5 +va-el1-high+)
  (emit (a64-br 5))

  ;; High-VA EL1h setup: install VBAR_EL1/SP_EL1, TPIDRRO_EL0, TPIDR_EL0, drop to EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit-imm64 10 +va-el0-sp+)
  (emit (a64-msr-sp-el0 10))
  (emit-imm32 10 +tpidrro-tag+)
  (emit (a64-msr-tpidrro-el0 10))
  (emit-imm32 10 0)
  (emit (a64-msr-tpidr-el0 10))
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
  (let ((b-not-uxn 0) (b-bad-ifsc 0) (b-bad-far 0)
        (b-not-undef 0) (b-not-svc 0)
        (b-done-uxn 0) (b-done-undef 0))
    (declare (type u64 b-not-uxn b-bad-ifsc b-bad-far b-not-undef b-not-svc
                   b-done-uxn b-done-undef))
    (emit (a64-mrs-esr-el1 10))
    (emit-imm64 12 +va-shared+)
    (emit (a64-lsr-w-26 11 10))

    ;; EC == #x20: Instruction Abort from EL0 (expect IFSC=#x0F, FAR=#x00403000)
    (emit (a64-cmp-w-imm 11 #x20))
    (setq b-not-uxn *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm32 13 #x3F)
    (emit (a64-and-w-reg 14 10 13))
    (emit (a64-cmp-w-imm 14 #x0F))
    (setq b-bad-ifsc *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-mrs-far-el1 14))
    (emit-imm64 15 +va-el0-uxn+)
    (emit (a64-cmp-x-reg 14 15))
    (setq b-bad-far *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-strw 10 12 +off-uxn-esr+))
    (emit (a64-strw 14 12 +off-uxn-far+))
    (emit (a64-ldrw 13 12 +off-uxn-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-uxn-cnt+))
    ;; Clear UXN (bit 54) in L3[3] and invalidate TLB entry for ASID=1, VA=#x00403000
    (emit-imm64 14 +va-pt0-l3-lo+)
    (emit-imm64 15 (logior +el0-uxn-pa+ +pte-el0-rw-ng+))
    (emit (a64-strx 15 14 (* 3 8)))
    (emit +insn-dsb-ish+)
    (emit-imm64 14 (logior (ash 1 48) (ash +va-el0-uxn+ -12)))
    (emit (a64-tlbi-vae1 14))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    ;; Leave ELR_EL1 unchanged so ERET retries instruction fetch at #x00403000
    (setq b-done-uxn *emit-pc*)
    (emit (a64-b 0))

    ;; EC == #x00: UNDEFINED from EL0 MSR TPIDRRO_EL0 -> skip instruction
    (patch-b-ne b-not-uxn *emit-pc*)
    (emit (a64-cmp-w-imm 11 #x00))
    (setq b-not-undef *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-strw 10 12 +off-tpidrro-esr+))
    (emit (a64-ldrw 13 12 +off-tpidrro-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-tpidrro-cnt+))
    (emit (a64-mrs-elr-el1 13))
    (emit (a64-addx-imm 13 13 4))
    (emit (a64-msr-elr-el1 13))
    (setq b-done-undef *emit-pc*)
    (emit (a64-b 0))

    ;; EC == #x15: SVC #1 -> record count, return 0 in x0
    (patch-b-ne b-not-undef *emit-pc*)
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
      (patch-b b-done-uxn eret-pa)
      (patch-b b-done-undef eret-pa)
      (emit +insn-dsb-ish+)
      (emit +insn-isb+)
      (emit +insn-eret+))

    ;; Unexpected EC / IFSC / FAR -> fault-park
    (let ((bad-pa *emit-pc*))
      (declare (type u64 bad-pa))
      (patch-b-ne b-bad-ifsc bad-pa)
      (patch-b-ne b-bad-far bad-pa)
      (patch-b-ne b-not-svc bad-pa)
      (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11)))))

(defun emit-el0 ()
  ;; Pre-populate UXN-protected target page at #x00403000: MOVZ w0, #0x1480; RET
  (emit-at +el0-uxn-pa+)
  (emit (a64-movz-w 0 +uxn-ret-val+ 0))
  (emit +insn-ret+)

  ;; x19 holds +va-el0-shared+ (preserved across sync handler)
  (emit-at +el0-code-pa+)
  (let ((b-fail 0))
    (declare (type u64 b-fail))
    (emit-imm64 19 +va-el0-shared+)
    ;; Record EL0 level (0)
    (emit-imm32 10 0)
    (emit (a64-strw 10 19 +off-el0-cur+))

    ;; Write and read back TPIDR_EL0 = #x1480CAFE (no trap)
    (emit-imm32 10 +tpidr-val+)
    (emit (a64-msr-tpidr-el0 10))
    (emit (a64-mrs-tpidr-el0 11))
    (emit (a64-strw 11 19 +off-el0-tpidr+))

    ;; Attempt MSR TPIDRRO_EL0, #xBAD00000 -> traps to EL1 (EC=#x00), value unchanged
    (emit-imm32 0 +tpidrro-bad+)
    (emit (a64-msr-tpidrro-el0 0))
    (emit (a64-mrs-tpidrro-el0 10))
    (emit (a64-strw 10 19 +off-el0-tpidrro+))

    ;; Call BLR #x00403000 (initially UXN=1) -> EC=#x20 abort -> EL1 clears UXN & retries
    (emit-imm64 15 +va-el0-uxn+)
    (emit (a64-blr 15))
    (emit (a64-strw 0 19 +off-uxn-ret+))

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

(defun test-horizon-el0-uxn-tpidr-traps ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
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
             (setq steps (+ steps 1))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL1=4, EL0=0)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+))
               (r32 (+ +shared-pa+ +off-el0-cur+)))
         '(12 4 0))
  (check "EL0 TPIDR_EL0 user R/W (#x1480CAFE)"
         (r32 (+ +shared-pa+ +off-el0-tpidr+)) +tpidr-val+)
  (check "EL0 MSR TPIDRRO_EL0 trap (EC=#x00, tpidrro-trap-cnt=1, preserved)"
         (list (r32 (+ +shared-pa+ +off-tpidrro-cnt+))
               (ash (r32 (+ +shared-pa+ +off-tpidrro-esr+)) -26)
               (r32 (+ +shared-pa+ +off-el0-tpidrro+)))
         (list 1 #x00 +tpidrro-tag+))
  (check "EL0 UXN instruction abort recovery (EC=#x20, IFSC=#x0F, FAR=#x00403000, uxn-fault-cnt=1, w0=#x1480)"
         (list (r32 (+ +shared-pa+ +off-uxn-cnt+))
               (ash (r32 (+ +shared-pa+ +off-uxn-esr+)) -26)
               (logand (r32 (+ +shared-pa+ +off-uxn-esr+)) #x3F)
               (r32 (+ +shared-pa+ +off-uxn-far+))
               (r32 (+ +shared-pa+ +off-uxn-ret+)))
         (list 1 #x20 #x0F +va-el0-uxn+ +uxn-ret-val+))
  (check "SVC #1 dispatch (EC=#x15, svc-cnt=1, ret=0)"
         (list (r32 (+ +shared-pa+ +off-svc-cnt+))
               (ash (r32 (+ +shared-pa+ +off-svc-esr+)) -26)
               (r32 (+ +shared-pa+ +off-svc-ret+)))
         '(1 #x15 0))
  (check "zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el0-uxn-tpidr-traps)
(format t "nx_ccplex_horizon_el0_uxn_tpidr_traps: all passed~%")
