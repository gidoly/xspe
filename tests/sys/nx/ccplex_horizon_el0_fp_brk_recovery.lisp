;;;; ccplex_horizon_el0_fp_brk_recovery.lisp - Slice 146: Horizon Kernel
;;;;   Live EL0 Lazy CPACR_EL1.FPEN Trap + FPCR/FPSR Rounding + BRK #imm
;;;;   Debug Exception Recovery.
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures HCR_EL2.RW=1, SCR_EL3=#x501, CNTFRQ_EL0=19200000.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots).
;;;;     - Leaves CPACR_EL1.FPEN = 0 initially (traps FP/SIMD from EL0 with
;;;;       EC == #x07).
;;;;     - Installs VBAR_EL1 with unified EL0 synchronous exception handler
;;;;       (slot 8, +0x400; IRQ stays masked before ERET):
;;;;       - EC == #x07 (FP/SIMD trap): enables CPACR_EL1 = #x300000 (FPEN=3)
;;;;         + ISB, increments fpen-trap-cnt, leaves ELR_EL1 unchanged so ERET
;;;;         retries the faulting FP instruction.
;;;;       - EC == #x3C (BRK #imm from AArch64): records ISS (imm16), advances
;;;;         ELR_EL1 += 4, increments brk-cnt, returns via ERET.
;;;;       - EC == #x15 (SVC #1): increments svc-cnt, returns 0 in x0, ERET.
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0, TPIDRRO_EL0=#xC0001460).
;;;;   - NS EL0t:
;;;;     - Executes MSR FPCR, x0 with CPACR_EL1.FPEN=0 -> traps EC == #x07 ->
;;;;       EL1 lazily enables FPEN=3 and retries cleanly (fpen-trap-cnt == 1).
;;;;     - Tests IEEE-754 rounding modes (RN/RP/RM/RZ) on FADD 1.0f + 2^-24f
;;;;       and sticky FPSR flags (IXC, IXC|IOC, clear via MSR FPSR, XZR)
;;;;       using verified Slice 116 encodings.
;;;;     - Executes BRK #0x146 -> traps EC == #x3C -> EL1 records ISS == #x146,
;;;;       advances ELR_EL1 += 4, returns cleanly to EL0 (brk-cnt == 1).
;;;;     - Executes SVC #1, verifies return value 0, writes done marker
;;;;       #xD1460000, and parks.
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
;;   EL0: #x02 (code), #x04 (stack), #x05 (shared)
;;   EL1: #x10 (boot/high/sync), #x14 (VBAR_EL1), #x16 (SP_EL1), #x20 (shared))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-sync+     #xFFFFFFFF80010800)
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
(defconstant +sctlr-on+        #x00001005)
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)
(defconstant +cpacr-fpen-on+   #x00300000) ; FPEN = 0b11

;; IEEE-754 binary32 bit patterns & FPCR/FPSR bits (from Slice 116)
(defconstant +f32-zero+        #x00000000) ; +0.0f
(defconstant +f32-one+         #x3F800000) ; 1.0f
(defconstant +f32-one-ulp+     #x3F800001) ; 1.0f + 2^-23
(defconstant +f32-three+       #x40400000) ; 3.0f
(defconstant +f32-2m24+        #x33800000) ; 2^-24f (exact midpoint added to 1.0f)

(defconstant +fpcr-rn+         #x00000000)
(defconstant +fpcr-rp+         #x00400000)
(defconstant +fpcr-rm+         #x00800000)
(defconstant +fpcr-rz+         #x00C00000)

(defconstant +fpsr-ioc+        #x01)
(defconstant +fpsr-ixc+        #x10)

;; Test values & sentinels
(defconstant +brk-imm+         #x0146)
(defconstant +tpidrro-tag+     #xC0001460)
(defconstant +done-mark+       #xD1460000)
(defconstant +fail-mark+       #xBAD14600)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+       #x00)
(defconstant +off-el1-cur+       #x04)
(defconstant +off-el0-cur+       #x08)
(defconstant +off-fpen-cnt+      #x0C)
(defconstant +off-fpen-esr+      #x10)
(defconstant +off-brk-cnt+       #x14)
(defconstant +off-brk-esr+       #x18)
(defconstant +off-brk-iss+       #x1C)
(defconstant +off-svc-cnt+       #x20)
(defconstant +off-svc-esr+       #x24)
(defconstant +off-svc-ret+       #x28)
(defconstant +off-add-rn+        #x2C)
(defconstant +off-add-rp+        #x30)
(defconstant +off-add-rm+        #x34)
(defconstant +off-add-rz+        #x38)
(defconstant +off-fpsr-ixc+      #x3C)
(defconstant +off-fpsr-sticky+   #x40)
(defconstant +off-fpsr-clr+      #x44)
(defconstant +off-el0-tpidrro+   #x48)
(defconstant +off-fault-cnt+     #x4C)
(defconstant +off-fault-esr+     #x50)
(defconstant +off-done+          #x54)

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
(defun a64-svc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-brk (imm16)
  (declare (type u32 imm16))
  (logior #xD4200000 (ash (logand imm16 #xFFFF) 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defun a64-msr-cntfrq-el0 (rt)  (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD51BD060 rt))
(defun a64-mrs-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD53BD060 rt))
(defun a64-mrs-currentel (rt)   (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)      (declare (type u32 rt)) (logior #xD5184100 rt))

(defun a64-msr-scr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-hcr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C1100 rt))

(defun a64-msr-cpacr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181040 rt))
(defun a64-msr-vbar-el1 (rt)    (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5384020 rt))
(defun a64-mrs-esr-el1 (rt)     (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)    (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181000 rt))

;; FPCR / FPSR / Scalar FP encodings (verified from Slice 116)
(defun a64-msr-fpcr (rt)        (declare (type u32 rt)) (logior #xD51B4400 rt))
(defun a64-msr-fpsr (rt)        (declare (type u32 rt)) (logior #xD51B4420 rt))
(defun a64-mrs-fpsr (rt)        (declare (type u32 rt)) (logior #xD53B4420 rt))
(defun a64-fmov-s-w (sd wn)
  (declare (type u32 sd wn))
  (logior #x1E270000 (ash (logand wn 31) 5) (logand sd 31)))
(defun a64-fmov-w-s (wd sn)
  (declare (type u32 wd sn))
  (logior #x1E260000 (ash (logand sn 31) 5) (logand wd 31)))
(defun a64-fadd-s (sd sn sm)
  (declare (type u32 sd sn sm))
  (logior #x1E202800 (ash (logand sm 31) 16) (ash (logand sn 31) 5) (logand sd 31)))
(defun a64-fdiv-s (sd sn sm)
  (declare (type u32 sd sn sm))
  (logior #x1E201800 (ash (logand sm 31) 16) (ash (logand sn 31) 5) (logand sd 31)))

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

(defun emit-set-fpcr (val)
  (declare (type u32 val))
  (emit-imm32 0 val)
  (emit (a64-msr-fpcr 0))
  (emit +insn-isb+))

(defun emit-load-s (sd val)
  (declare (type u32 sd val))
  (emit-imm32 1 val)
  (emit (a64-fmov-s-w sd 1)))

(defun emit-store-s (sn off)
  (declare (type u32 sn off))
  (emit (a64-fmov-w-s 0 sn))
  (emit (a64-strw 0 19 off)))

(defun emit-store-fpsr (off)
  (declare (type u32 off))
  (emit (a64-mrs-fpsr 0))
  (emit (a64-strw 0 19 off)))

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
  ;; TTBR0_EL1 (ASID=1): EL0 code/stack/shared + temp EL1 identity page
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
  ;; Identity boot stub: record CurrentEL, enable split MMU, jump to high VA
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

  ;; High-VA EL1h setup: install VBAR_EL1/SP_EL1, keep CPACR_EL1.FPEN=0, drop to EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit-imm32 10 0)
  (emit (a64-msr-cpacr-el1 10))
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
  (let ((b-not-fp 0) (b-not-brk 0) (b-not-svc 0)
        (b-done-fp 0) (b-done-brk 0))
    (declare (type u64 b-not-fp b-not-brk b-not-svc b-done-fp b-done-brk))
    (emit (a64-mrs-esr-el1 10))
    (emit-imm64 12 +va-shared+)
    (emit (a64-lsr-w-26 11 10))

    ;; EC == #x07: FP/SIMD trap -> enable CPACR_EL1.FPEN=3, retry (ELR unchanged)
    (emit (a64-cmp-w-imm 11 #x07))
    (setq b-not-fp *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-strw 10 12 +off-fpen-esr+))
    (emit-imm32 13 +cpacr-fpen-on+)
    (emit (a64-msr-cpacr-el1 13))
    (emit +insn-isb+)
    (emit (a64-ldrw 13 12 +off-fpen-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-fpen-cnt+))
    (setq b-done-fp *emit-pc*)
    (emit (a64-b 0))

    ;; EC == #x3C: BRK #imm -> record ISS, advance ELR_EL1 += 4
    (patch-b-ne b-not-fp *emit-pc*)
    (emit (a64-cmp-w-imm 11 #x3C))
    (setq b-not-brk *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-strw 10 12 +off-brk-esr+))
    (emit-imm32 13 #xFFFF)
    (emit (a64-and-w-reg 14 10 13))
    (emit (a64-strw 14 12 +off-brk-iss+))
    (emit (a64-ldrw 13 12 +off-brk-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-brk-cnt+))
    (emit (a64-mrs-elr-el1 13))
    (emit (a64-addx-imm 13 13 4))
    (emit (a64-msr-elr-el1 13))
    (setq b-done-brk *emit-pc*)
    (emit (a64-b 0))

    ;; EC == #x15: SVC #1 -> record count, return 0 in x0
    (patch-b-ne b-not-brk *emit-pc*)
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
      (patch-b b-done-fp eret-pa)
      (patch-b b-done-brk eret-pa)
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

    ;; Trigger lazy CPACR_EL1.FPEN trap on MSR FPCR, x0 (retried after FPEN=3)
    (emit-set-fpcr +fpcr-rn+)

    ;; IEEE-754 rounding modes: FADD 1.0f + 2^-24f (exact midpoint)
    (emit-load-s 0 +f32-one+)
    (emit-load-s 1 +f32-2m24+)
    (emit (a64-fadd-s 2 0 1)) (emit-store-s 2 +off-add-rn+)
    (emit-set-fpcr +fpcr-rp+) (emit (a64-fadd-s 2 0 1)) (emit-store-s 2 +off-add-rp+)
    (emit-set-fpcr +fpcr-rm+) (emit (a64-fadd-s 2 0 1)) (emit-store-s 2 +off-add-rm+)
    (emit-set-fpcr +fpcr-rz+) (emit (a64-fadd-s 2 0 1)) (emit-store-s 2 +off-add-rz+)

    ;; Sticky FPSR flags: IXC (1.0f/3.0f), sticky IXC|IOC (0.0f/0.0f), clear
    (emit-set-fpcr +fpcr-rn+)
    (emit (a64-msr-fpsr 31))
    (emit-load-s 0 +f32-one+)
    (emit-load-s 1 +f32-three+)
    (emit (a64-fdiv-s 2 0 1))
    (emit-store-fpsr +off-fpsr-ixc+)
    (emit-load-s 0 +f32-zero+)
    (emit (a64-fdiv-s 2 0 0))
    (emit-store-fpsr +off-fpsr-sticky+)
    (emit (a64-msr-fpsr 31))
    (emit-store-fpsr +off-fpsr-clr+)

    ;; BRK #0x146 -> EC == #x3C, ISS == #x146, ELR_EL1 += 4
    (emit (a64-brk +brk-imm+))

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

(defun test-horizon-el0-fp-brk-recovery ()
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
  (check "lazy CPACR_EL1.FPEN trap (EC=#x07, fpen-trap-cnt=1)"
         (list (r32 (+ +shared-pa+ +off-fpen-cnt+))
               (ash (r32 (+ +shared-pa+ +off-fpen-esr+)) -26))
         '(1 #x07))
  (check "EL0 FADD rounding modes (RN/RP/RM/RZ)"
         (list (r32 (+ +shared-pa+ +off-add-rn+))
               (r32 (+ +shared-pa+ +off-add-rp+))
               (r32 (+ +shared-pa+ +off-add-rm+))
               (r32 (+ +shared-pa+ +off-add-rz+)))
         (list +f32-one+ +f32-one-ulp+ +f32-one+ +f32-one+))
  (check "EL0 sticky FPSR flags (IXC, IXC|IOC, clear)"
         (list (r32 (+ +shared-pa+ +off-fpsr-ixc+))
               (r32 (+ +shared-pa+ +off-fpsr-sticky+))
               (r32 (+ +shared-pa+ +off-fpsr-clr+)))
         (list +fpsr-ixc+ (logior +fpsr-ixc+ +fpsr-ioc+) 0))
  (check "BRK #0x146 recovery (EC=#x3C, ISS=#x146, brk-cnt=1)"
         (list (r32 (+ +shared-pa+ +off-brk-cnt+))
               (ash (r32 (+ +shared-pa+ +off-brk-esr+)) -26)
               (r32 (+ +shared-pa+ +off-brk-iss+)))
         (list 1 #x3C +brk-imm+))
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

(test-horizon-el0-fp-brk-recovery)
(format t "nx_ccplex_horizon_el0_fp_brk_recovery: all passed~%")
