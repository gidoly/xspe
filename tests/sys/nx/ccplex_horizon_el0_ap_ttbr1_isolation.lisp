;;;; ccplex_horizon_el0_ap_ttbr1_isolation.lisp - Slice 149: Horizon Kernel
;;;;   Live EL0 Kernel-Only AP=00 Isolation Fault (EC=#x24, DFSC=#x0F, WnR=0),
;;;;   TTBR1 User-Access Fault (EC=#x24, DFSC=#x0F, WnR=0), and RO (AP=11)
;;;;   Write Protection Recovery (EC=#x24, DFSC=#x0F, WnR=1).
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures HCR_EL2.RW=1, SCR_EL3=#x501, CNTFRQ_EL0=19200000.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots):
;;;;       - #x00403000 mapped AP=00 (EL1 RW, EL0 no access), seeded #x5EC01490.
;;;;       - #x00406000 mapped AP=11 (EL1/EL0 RO), seeded #x00001490.
;;;;       - #xFFFFFFFF80020000 mapped in TTBR1 AP=00 (EL1 RW, EL0 no access).
;;;;     - Installs VBAR_EL1 unified EL0 synchronous handler (slot 8, +0x400;
;;;;       IRQ stays masked before ERET):
;;;;       - EC == #x24 (Data Abort from lower EL): records ESR_EL1 and 64-bit
;;;;         FAR_EL1 into per-fault slot indexed by dabort-cnt (0, 1, 2),
;;;;         increments dabort-cnt, advances ELR_EL1 += 4, ERET.
;;;;       - EC == #x15 (SVC #1): increments svc-cnt, returns 0 in x0, ERET.
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0, TPIDRRO_EL0=#xC0001490).
;;;;   - NS EL0t:
;;;;     - Fault 0: LDR w0, [#x00403000] (AP=00) -> EC=#x24, DFSC=#x0F, WnR=0,
;;;;       FAR=#x00403000, w0 stays #x11111111, backing page stays #x5EC01490.
;;;;     - Fault 1: LDR w1, [#xFFFFFFFF80020000] (TTBR1) -> EC=#x24, DFSC=#x0F,
;;;;       WnR=0, FAR=#xFFFFFFFF80020000, w1 stays #x22222222.
;;;;     - Read #x00406000 (AP=11 RO) succeeds (#x00001490), then Fault 2:
;;;;       STR w2, [#x00406000] (#xBAD01490) -> EC=#x24, DFSC=#x0F, WnR=1,
;;;;       FAR=#x00406000, backing page stays #x00001490.
;;;;     - Invokes SVC #1, verifies x0 == 0, writes #xD1490000, and parks.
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
(defconstant +el0-konly-pa+    #x80033000)
(defconstant +el0-stk-pa+      #x80034000)
(defconstant +el0-ro-pa+       #x80036000)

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
;;   EL0: #x02 (code), #x03 (AP=00 kernel-only), #x04 (stack),
;;        #x05 (shared), #x06 (AP=11 RO)
;;   EL1: #x10 (boot/high/sync), #x14 (VBAR_EL1), #x16 (SP_EL1),
;;        #x20 (shared / TTBR1 kernel-only target))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-sync+     #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-konly+    #x0000000000403000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)
(defconstant +va-el0-ro+       #x0000000000406000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
;;   AP[2:1] is bits [7:6]; nG is bit 11.
;;   +pte-el0-ap00-ng+ (#xF03): AP=00 (EL1 RW, EL0 no access), nG=1
;;   +pte-el0-rw-ng+   (#xF43): AP=01 (EL1/EL0 RW), nG=1
;;   +pte-el0-ro-ng+   (#xFC3): AP=11 (EL1/EL0 RO), nG=1
(defconstant +pte-table+       #x003)
(defconstant +pte-el1-rw+      #x703)
(defconstant +pte-el1-ro+      #x783)
(defconstant +pte-el0-ap00-ng+ #xF03)
(defconstant +pte-el0-rw-ng+   #xF43)
(defconstant +pte-el0-ro-ng+   #xFC3)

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
(defconstant +konly-seed+      #x5EC01490)
(defconstant +ro-seed+         #x00001490)
(defconstant +ro-bad-write+    #xBAD01490)
(defconstant +w0-sentinel+     #x11111111)
(defconstant +w1-sentinel+     #x22222222)
(defconstant +tpidrro-tag+     #xC0001490)
(defconstant +done-mark+       #xD1490000)
(defconstant +fail-mark+       #xBAD14900)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+       #x00)
(defconstant +off-el1-cur+       #x04)
(defconstant +off-el0-cur+       #x08)
(defconstant +off-el0-tpidrro+   #x0C)
(defconstant +off-dabort-cnt+    #x10)
(defconstant +off-dabort-esr-0+  #x14)
(defconstant +off-dabort-esr-1+  #x18)
(defconstant +off-dabort-esr-2+  #x1C)
(defconstant +off-dabort-far-0+  #x20) ; u64
(defconstant +off-dabort-far-1+  #x28) ; u64
(defconstant +off-dabort-far-2+  #x30) ; u64
(defconstant +off-el0-w0-after+  #x38)
(defconstant +off-el0-w1-after+  #x3C)
(defconstant +off-el0-ro-read+   #x40)
(defconstant +off-svc-cnt+       #x44)
(defconstant +off-svc-esr+       #x48)
(defconstant +off-svc-ret+       #x4C)
(defconstant +off-fault-cnt+     #x50)
(defconstant +off-fault-esr+     #x54)
(defconstant +off-done+          #x58)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun r64 (pa)
  (declare (type u64 pa))
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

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
(defun a64-b-ne (off-words)
  (declare (type integer off-words))
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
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

(defun a64-msr-cntfrq-el0 (rt)   (declare (type u32 rt)) (logior #xD51BE000 rt))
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
  ;; TTBR0_EL1 (ASID=1): EL0 code, AP=00 kernel-only, stack, shared, AP=11 RO, ID stub
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+   +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+   +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 3 8))    (logior +el0-konly-pa+ +pte-el0-ap00-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8))    (logior +el0-stk-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8))    (logior +shared-pa+    +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 6 8))    (logior +el0-ro-pa+    +pte-el0-ro-ng+))
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+   +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+   +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot-pa+  +pte-el1-ro+))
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
  (emit-imm64 5 +va-el1-high+)
  (emit (a64-br 5))

  ;; High-VA EL1h setup: install VBAR_EL1/SP_EL1, TPIDRRO_EL0, drop to EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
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
  (let ((b-not-dabort 0) (b-not-slot0 0) (b-not-slot1 0) (b-not-slot2 0)
        (b-rec-0 0) (b-rec-1 0) (b-not-svc 0) (b-done-dabort 0))
    (declare (type u64 b-not-dabort b-not-slot0 b-not-slot1 b-not-slot2
                   b-rec-0 b-rec-1 b-not-svc b-done-dabort))
    (emit (a64-mrs-esr-el1 10))
    (emit-imm64 12 +va-shared+)
    (emit (a64-lsr-w-26 11 10))

    ;; EC == #x24: Data Abort from lower EL
    (emit (a64-cmp-w-imm 11 #x24))
    (setq b-not-dabort *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-mrs-far-el1 14))
    (emit (a64-ldrw 13 12 +off-dabort-cnt+))

    ;; Slot 0
    (emit (a64-cmp-w-imm 13 0))
    (setq b-not-slot0 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-strw 10 12 +off-dabort-esr-0+))
    (emit (a64-strx 14 12 +off-dabort-far-0+))
    (setq b-rec-0 *emit-pc*)
    (emit (a64-b 0))

    ;; Slot 1
    (patch-b-ne b-not-slot0 *emit-pc*)
    (emit (a64-cmp-w-imm 13 1))
    (setq b-not-slot1 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-strw 10 12 +off-dabort-esr-1+))
    (emit (a64-strx 14 12 +off-dabort-far-1+))
    (setq b-rec-1 *emit-pc*)
    (emit (a64-b 0))

    ;; Slot 2
    (patch-b-ne b-not-slot1 *emit-pc*)
    (emit (a64-cmp-w-imm 13 2))
    (setq b-not-slot2 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-strw 10 12 +off-dabort-esr-2+))
    (emit (a64-strx 14 12 +off-dabort-far-2+))

    ;; Increment dabort-cnt and skip faulting instruction (ELR_EL1 += 4)
    (let ((inc-pa *emit-pc*))
      (declare (type u64 inc-pa))
      (patch-b b-rec-0 inc-pa)
      (patch-b b-rec-1 inc-pa)
      (emit (a64-addw-imm 13 13 1))
      (emit (a64-strw 13 12 +off-dabort-cnt+))
      (emit (a64-mrs-elr-el1 13))
      (emit (a64-addx-imm 13 13 4))
      (emit (a64-msr-elr-el1 13))
      (setq b-done-dabort *emit-pc*)
      (emit (a64-b 0)))

    ;; EC == #x15: SVC #1 -> record count, return 0 in x0
    (patch-b-ne b-not-dabort *emit-pc*)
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
      (patch-b b-done-dabort eret-pa)
      (emit +insn-dsb-ish+)
      (emit +insn-isb+)
      (emit +insn-eret+))

    ;; Unexpected EC or extra Data Abort -> fault-park
    (let ((bad-pa *emit-pc*))
      (declare (type u64 bad-pa))
      (patch-b-ne b-not-slot2 bad-pa)
      (patch-b-ne b-not-svc bad-pa)
      (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11)))))

(defun emit-el0 ()
  ;; Seed kernel-only (AP=00) and read-only (AP=11) backing pages
  (w32 +el0-konly-pa+ +konly-seed+)
  (w32 +el0-ro-pa+ +ro-seed+)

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

    ;; Fault 0: LDR w0, [#x00403000] (AP=00 kernel-only) -> trapped, w0 untouched
    (emit-imm32 0 +w0-sentinel+)
    (emit-imm64 15 +va-el0-konly+)
    (emit (a64-ldrw 0 15 0))
    (emit (a64-strw 0 19 +off-el0-w0-after+))

    ;; Fault 1: LDR w1, [#xFFFFFFFF80020000] (TTBR1 kernel VA) -> trapped, w1 untouched
    (emit-imm32 1 +w1-sentinel+)
    (emit-imm64 15 +va-shared+)
    (emit (a64-ldrw 1 15 0))
    (emit (a64-strw 1 19 +off-el0-w1-after+))

    ;; Read #x00406000 (AP=11 RO) succeeds, then Fault 2: STR w2, [#x00406000] -> trapped
    (emit-imm64 15 +va-el0-ro+)
    (emit (a64-ldrw 10 15 0))
    (emit (a64-strw 10 19 +off-el0-ro-read+))
    (emit-imm32 2 +ro-bad-write+)
    (emit (a64-strw 2 15 0))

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

(defun test-horizon-el0-ap-ttbr1-isolation ()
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
  (check "EL0 TPIDRRO_EL0 (#xC0001490)"
         (r32 (+ +shared-pa+ +off-el0-tpidrro+)) +tpidrro-tag+)
  (check "dabort-cnt == 3"
         (r32 (+ +shared-pa+ +off-dabort-cnt+)) 3)
  (let ((esr0 (r32 (+ +shared-pa+ +off-dabort-esr-0+)))
        (esr1 (r32 (+ +shared-pa+ +off-dabort-esr-1+)))
        (esr2 (r32 (+ +shared-pa+ +off-dabort-esr-2+))))
    (declare (type u32 esr0 esr1 esr2))
    (check "fault 0: EL0 AP=00 kernel-only read (EC=#x24, DFSC=#x0F, WnR=0, FAR=#x00403000, w0=#x11111111, seed preserved)"
           (list (ash esr0 -26)
                 (logand esr0 #x3F)
                 (logand (ash esr0 -6) 1)
                 (r64 (+ +shared-pa+ +off-dabort-far-0+))
                 (r32 (+ +shared-pa+ +off-el0-w0-after+))
                 (r32 +el0-konly-pa+))
           (list #x24 #x0F 0 +va-el0-konly+ +w0-sentinel+ +konly-seed+))
    (check "fault 1: EL0 TTBR1 read (EC=#x24, DFSC=#x0F, WnR=0, FAR=#xFFFFFFFF80020000, w1=#x22222222)"
           (list (ash esr1 -26)
                 (logand esr1 #x3F)
                 (logand (ash esr1 -6) 1)
                 (r64 (+ +shared-pa+ +off-dabort-far-1+))
                 (r32 (+ +shared-pa+ +off-el0-w1-after+)))
           (list #x24 #x0F 0 +va-shared+ +w1-sentinel+))
    (check "fault 2: EL0 AP=11 RO read ok + write trap (read=#x00001490, EC=#x24, DFSC=#x0F, WnR=1, FAR=#x00406000, backing=#x00001490)"
           (list (r32 (+ +shared-pa+ +off-el0-ro-read+))
                 (ash esr2 -26)
                 (logand esr2 #x3F)
                 (logand (ash esr2 -6) 1)
                 (r64 (+ +shared-pa+ +off-dabort-far-2+))
                 (r32 +el0-ro-pa+))
           (list +ro-seed+ #x24 #x0F 1 +va-el0-ro+ +ro-seed+)))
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

(test-horizon-el0-ap-ttbr1-isolation)
(format t "nx_ccplex_horizon_el0_ap_ttbr1_isolation: all passed~%")
