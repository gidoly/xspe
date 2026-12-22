;;;; ccplex_horizon_el0_sw_step_debug.lisp - Slice 181: Horizon Kernel
;;;;   AArch64 Software Step Debug Exception (MDSCR_EL1.SS bit 0 +
;;;;   SPSR_EL1.SS bit 21 -> EC=#x32, ISS=#x01000022).
;;;;   - Core 0 boots Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures HCR_EL2.RW=1, SCR_EL3=#x501, CNTFRQ_EL0=19200000.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots).
;;;;     - Installs VBAR_EL1 unified EL0 synchronous handler (slot 8, +0x400).
;;;;     - Sets MDSCR_EL1.SS=1 (bit 0) and records MDSCR_EL1 readback.
;;;;     - Sets SPSR_EL1 = #x00200000 (EL0t | SS=1), ELR_EL1 = +va-el0-code+,
;;;;       and ERETs to NS EL0t.
;;;;   - NS EL0t:
;;;;     - Executes 3 stepped instructions:
;;;;       1) MOV x20, #10       -> EC=#x32, ELR_EL1 = pc+4  (re-arms SS=1)
;;;;       2) ADD x20, x20, #20  -> EC=#x32, ELR_EL1 = pc+8  (re-arms SS=1)
;;;;       3) ADD x20, x20, #30  -> EC=#x32, ELR_EL1 = pc+12 (clears SS=0)
;;;;     - Resumes normally, writes x20 == 60 and +done-mark+, and parks.
;;;;   - Verifies 3 Software Step traps (EC=#x32, ISS=#x01000022, SPSR_EL1.SS=0),
;;;;     all 3 ELR_EL1 addresses, x20 == 60, zero unexpected faults, and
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
(defconstant +sctlr-on+        #x00001005) ; M=1 | C=1 | I=1
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)
(defconstant +spsr-el0t-ss+    #x00200000) ; EL0t | PSTATE.SS=1 (bit 21)
(defconstant +mdscr-ss+        #x00000001) ; MDSCR_EL1.SS (bit 0)

;; Expected ESR_EL1 for Software Step from lower EL:
;;   EC=#x32 (bits 31:26) | IL=1 (bit 25) | ISS=#x01000022 (ISV=1, IFSC=#x22)
(defconstant +want-sw-step-esr+ #xCB000022)

;; Sentinels
(defconstant +done-mark+       #xD1810000)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+     #x00)
(defconstant +off-el1-cur+     #x04)
(defconstant +off-step-cnt+    #x08)
(defconstant +off-step-esr+    #x0C)
(defconstant +off-step-spsr+   #x10)
(defconstant +off-step-elr0+   #x14)
(defconstant +off-step-elr1+   #x18)
(defconstant +off-step-elr2+   #x1C)
(defconstant +off-el0-x20+     #x20)
(defconstant +off-fault-cnt+   #x24)
(defconstant +off-fault-esr+   #x28)
(defconstant +off-done+        #x2C)
(defconstant +off-mdscr-read+  #x30)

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
(defun a64-lsr-w-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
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

(defun a64-msr-cntfrq-el0 (rt)   (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-mrs-currentel (rt)    (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)       (declare (type u32 rt)) (logior #xD5184100 rt))

(defun a64-msr-scr-el3 (rt)      (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)      (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-hcr-el2 (rt)      (declare (type u32 rt)) (logior #xD51C1100 rt))

(defun a64-msr-mdscr-el1 (rt)    (declare (type u32 rt)) (logior #xD5100240 rt))
(defun a64-mrs-mdscr-el1 (rt)    (declare (type u32 rt)) (logior #xD5300240 rt))
(defun a64-msr-vbar-el1 (rt)     (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-mrs-spsr-el1 (rt)     (declare (type u32 rt)) (logior #xD5384000 rt))
(defun a64-msr-elr-el1 (rt)      (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-elr-el1 (rt)      (declare (type u32 rt)) (logior #xD5384020 rt))
(defun a64-mrs-esr-el1 (rt)      (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)     (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)    (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)    (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)      (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)    (declare (type u32 rt)) (logior #xD5181000 rt))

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

(defun patch-b-eq (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-eq (ash (- target-pa branch-pa) -2))))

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
  (emit-imm64 0 +va-el1-high+)
  (emit (a64-br 0))

  ;; High-VA EL1 setup: stack, VBAR_EL1, MDSCR_EL1.SS=1, drop to NS EL0t with SS=1
  (emit-at +el1-high-pa+)
  (emit-imm64 0 +va-sp-el1+)
  (emit (a64-mov-sp 0))
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)

  ;; Arm MDSCR_EL1.SS (bit 0) and record readback
  (emit-imm32 10 +mdscr-ss+)
  (emit (a64-msr-mdscr-el1 10))
  (emit +insn-isb+)
  (emit (a64-mrs-mdscr-el1 11))
  (emit-imm64 12 +va-shared+)
  (emit (a64-strw 11 12 +off-mdscr-read+))

  ;; Drop to NS EL0t with SPSR_EL1.SS = 1
  (emit-imm64 0 +va-el0-sp+)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 +spsr-el0t-ss+)
  (emit (a64-msr-spsr-el1 0))
  (emit-imm64 0 +va-el0-code+)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL1 vector table at +vbar-el1-pa+ (mapped at +va-vbar-el1+)
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm64 10 +va-el1-sync+)
          (emit (a64-br 10)))
        (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

  ;; Unified EL0 synchronous handler (preserves x19/x20)
  (emit-at +el1-sync-pa+)
  (let ((b-not-sw 0)
        (b-s0 0)
        (b-s1 0)
        (b-s2 0)
        (b-fault 0)
        (b-ret0 0)
        (b-ret1 0))
    (declare (type u64 b-not-sw b-s0 b-s1 b-s2 b-fault b-ret0 b-ret1))
    (emit (a64-mrs-esr-el1 10))
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x32))
    (setq b-not-sw *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Record step count, ESR_EL1, and saved SPSR_EL1
    (emit-imm64 13 +va-shared+)
    (emit (a64-ldrw 12 13 +off-step-cnt+))
    (emit (a64-addw-imm 14 12 1))
    (emit (a64-strw 14 13 +off-step-cnt+))
    (emit (a64-strw 10 13 +off-step-esr+))
    (emit (a64-mrs-spsr-el1 14))
    (emit (a64-strw 14 13 +off-step-spsr+))
    (emit (a64-mrs-elr-el1 15))

    ;; Dispatch on previous step count (0, 1, 2)
    (emit (a64-cmp-w-imm 12 0))
    (setq b-s0 *emit-pc*)
    (emit (a64-b-eq 0))
    (emit (a64-cmp-w-imm 12 1))
    (setq b-s1 *emit-pc*)
    (emit (a64-b-eq 0))
    (emit (a64-cmp-w-imm 12 2))
    (setq b-s2 *emit-pc*)
    (emit (a64-b-eq 0))
    (setq b-fault *emit-pc*)
    (emit (a64-b 0))

    ;; Step 0: save ELR_EL1, re-arm SPSR_EL1.SS = 1, ERET
    (let ((s0-pa *emit-pc*))
      (declare (type u64 s0-pa))
      (patch-b-eq b-s0 s0-pa)
      (emit (a64-strw 15 13 +off-step-elr0+))
      (emit-imm32 14 +spsr-el0t-ss+)
      (emit (a64-msr-spsr-el1 14))
      (setq b-ret0 *emit-pc*)
      (emit (a64-b 0)))

    ;; Step 1: save ELR_EL1, re-arm SPSR_EL1.SS = 1, ERET
    (let ((s1-pa *emit-pc*))
      (declare (type u64 s1-pa))
      (patch-b-eq b-s1 s1-pa)
      (emit (a64-strw 15 13 +off-step-elr1+))
      (emit-imm32 14 +spsr-el0t-ss+)
      (emit (a64-msr-spsr-el1 14))
      (setq b-ret1 *emit-pc*)
      (emit (a64-b 0)))

    ;; Step 2: save ELR_EL1, clear SPSR_EL1.SS = 0 so EL0 finishes normally
    (let ((s2-pa *emit-pc*))
      (declare (type u64 s2-pa))
      (patch-b-eq b-s2 s2-pa)
      (emit (a64-strw 15 13 +off-step-elr2+))
      (emit-imm32 14 +spsr-el0t+)
      (emit (a64-msr-spsr-el1 14)))

    (let ((ret-pa *emit-pc*))
      (declare (type u64 ret-pa))
      (patch-b b-ret0 ret-pa)
      (patch-b b-ret1 ret-pa)
      (emit +insn-isb+)
      (emit +insn-eret+))

    (let ((fault-pa *emit-pc*))
      (declare (type u64 fault-pa))
      (patch-b-ne b-not-sw fault-pa)
      (patch-b b-fault fault-pa)
      (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11)))))

(defun emit-el0 ()
  ;; Stepped sequence at +va-el0-code+:
  ;;   +0: MOV x20, #10        -> step 1 trap, ELR_EL1 = +4
  ;;   +4: ADD x20, x20, #20   -> step 2 trap, ELR_EL1 = +8
  ;;   +8: ADD x20, x20, #30   -> step 3 trap, ELR_EL1 = +12 (SS cleared)
  (emit-at +el0-code-pa+)
  (emit (a64-movz 20 10 0))
  (emit (a64-addx-imm 20 20 20))
  (emit (a64-addx-imm 20 20 30))

  ;; Normal completion after SS=0: store x20 (60) and +done-mark+, then park
  (emit-imm64 19 +va-el0-shared+)
  (emit (a64-strw 20 19 +off-el0-x20+))
  (emit-imm32 10 +done-mark+)
  (emit (a64-strw 10 19 +off-done+))
  (emit (a64-b 0)))

(defun test-horizon-el0-sw-step-debug ()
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
  (check "privilege levels visited (EL3=12, EL1=4)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+)))
         '(12 4))
  (check "MDSCR_EL1.SS armed (1)"
         (r32 (+ +shared-pa+ +off-mdscr-read+)) +mdscr-ss+)
  (check "3 Software Step traps (EC=#x32, ESR=#xCB000022, SPSR.SS=0)"
         (list (r32 (+ +shared-pa+ +off-step-cnt+))
               (r32 (+ +shared-pa+ +off-step-esr+))
               (logand (r32 (+ +shared-pa+ +off-step-spsr+)) #x200000))
         (list 3 +want-sw-step-esr+ 0))
  (check "ELR_EL1 sequence (+4, +8, +12)"
         (list (r32 (+ +shared-pa+ +off-step-elr0+))
               (r32 (+ +shared-pa+ +off-step-elr1+))
               (r32 (+ +shared-pa+ +off-step-elr2+)))
         (list (+ +va-el0-code+ 4)
               (+ +va-el0-code+ 8)
               (+ +va-el0-code+ 12)))
  (check "EL0 stepped result x20 == 60"
         (r32 (+ +shared-pa+ +off-el0-x20+)) 60)
  (check "zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el0-sw-step-debug)
(format t "nx_ccplex_horizon_el0_sw_step_debug: all passed~%")
