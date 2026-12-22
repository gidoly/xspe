;;;; ccplex_horizon_16k_granule_mmu.lisp - Slice 162: Live Horizon 16 KiB
;;;;   Translation Granule (TG0=10, TG1=01) Split MMU (TTBR0/TTBR1 L2/L3 +
;;;;   32 MiB L2 Block) & AT S1E0R / S1E1R (PAR_EL1):
;;;;   - Secure EL3 (+tzram-c0+ = #x7C010000): sets HCR_EL2.RW=1,
;;;;     SCR_EL3=#x501 (RW|HCE|NS), CNTFRQ_EL0=19200000, records EL3,
;;;;     ERETs to NS EL1h (SPSR=#x5).
;;;;   - NS EL1h:
;;;;     - Builds 16 KiB-granule (TG0=10, TG1=01, T0SZ=28, T1SZ=28 -> 36-bit VA
;;;;       starting at L2, stride=25 -> 32 MiB L2 blocks) split page tables
;;;;       (TTBR0_EL1 ASID=1 + TTBR1_EL1):
;;;;       - 16 KiB L3 pages for EL1 boot/high/VBAR/SP/shared and EL0
;;;;         code/stack/shared/data (all 16 KiB aligned).
;;;;       - 32 MiB L2 block at TTBR1 L2[65] (#xFFFFFFF082000000 -> #x82000000).
;;;;     - Installs VBAR_EL1 (SVC #1 handler + fault parking), executes
;;;;       AT S1E0R on +va-el0-data+ + #x2432, AT S1E1R on +va-shared+ + #x2432,
;;;;       and AT S1E1R on +va-el1-blk+ + #x2432, storing PAR_EL1 results.
;;;;     - Drops to NS EL0t (SPSR_EL1=0, TPIDRRO_EL0=#xC0001620).
;;;;   - NS EL0t (x19..x21, EL1 sync uses x10..x15):
;;;;     - Writes/reads across two distinct 4 KiB sub-offsets (+0x0000 and
;;;;       +0x3000) inside the single 16 KiB EL0 data page.
;;;;     - Invokes SVC #1, writes #xD1620000, and parks.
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

;; TZRAM boot entry (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)

;; 16 KiB-aligned physical pages
(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-high-pa+     #x80010400)
(defconstant +el1-sync-pa+     #x80010800)
(defconstant +vbar-el1-pa+     #x80020000)
(defconstant +sp-el1-page-pa+  #x80030000)
(defconstant +shared-pa+       #x80040000)
(defconstant +el0-code-pa+     #x80050000)
(defconstant +el0-stk-pa+      #x80060000)
(defconstant +el0-data-pa+     #x80070000)
;; 32 MiB-aligned physical block base
(defconstant +blk-pa-base+     #x82000000)

;; 16 KiB-aligned split Stage-1 page tables (T0SZ=28, T1SZ=28, TG0=10, TG1=01)
(defconstant +pt0-l2+          #x80100000)
(defconstant +pt0-l3+          #x80104000)
(defconstant +pt0-l3-id+       #x80108000)
(defconstant +pt1-l2+          #x8010C000)
(defconstant +pt1-l3+          #x80110000)
(defconstant +ttbr0-asid1+     #x0001000080100000)

;; Virtual addresses (36-bit VA for T0SZ=28 / T1SZ=28, start level L2)
(defconstant +va-el1-high+     #xFFFFFFF080010400)
(defconstant +va-el1-sync+     #xFFFFFFF080010800)
(defconstant +va-vbar-el1+     #xFFFFFFF080020000)
(defconstant +va-sp-el1+       #xFFFFFFF080032000)
(defconstant +va-shared+       #xFFFFFFF080040000)
(defconstant +va-el1-blk+      #xFFFFFFF082000000)

(defconstant +va-el0-code+     #x0000000000400000)
(defconstant +va-el0-sp+       #x0000000000412000)
(defconstant +va-el0-shared+   #x0000000000420000)
(defconstant +va-el0-data+     #x0000000000430000)

;; Sub-page probe offsets inside a single 16 KiB page
(defconstant +at-off+          #x2432)
(defconstant +at-page-off+     #x2000)
(defconstant +sub3-off+        #x3000)

;; Page-table descriptor attributes (16 KiB granule, SH=3 IS, AF=1, AttrIndx=0)
(defconstant +pte-table+       #x003)
(defconstant +pte-priv-rw+     #x703)
(defconstant +blk-priv-rw+     #x701)
(defconstant +pte-el0-rw-ng+   #xF43)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-el1-16k+     #x00000004401C801C) ; IPS=4, TG1=01(16K), T1SZ=28, TG0=10(16K), T0SZ=28
(defconstant +mair-el1-val+    #x00000000000000FF) ; Attr0=#xFF (Normal WBWA)
(defconstant +sctlr-on+        #x00001005)         ; M=1 | C=1 | I=1
(defconstant +scr-el3-ns+      #x00000501)         ; RW | HCE | NS
(defconstant +hcr-el2-rw+      #x80000000)         ; RW=1
(defconstant +spsr-el1h-unmk+  #x00000005)         ; EL1h, DAIF clear
(defconstant +spsr-el0t-unmk+  #x00000000)         ; EL0t, DAIF clear

;; Sentinels
(defconstant +tpidrro-tag+     #xC0001620)
(defconstant +sub0-val+        #x22334455)
(defconstant +sub3-val+        #x66778899)
(defconstant +done-mark+       #xD1620000)

;; Shared RAM mailbox offsets
(defconstant +off-el3-cur+     #x00)
(defconstant +off-el1-cur+     #x04)
(defconstant +off-el0-cur+     #x08)
(defconstant +off-el0-tpidrro+ #x0C)
(defconstant +off-svc-cnt+     #x10)
(defconstant +off-svc-esr+     #x14)
(defconstant +off-fault-cnt+   #x18)
(defconstant +off-fault-esr+   #x1C)
(defconstant +off-par-el0-lo+  #x20)
(defconstant +off-par-el0-hi+  #x24)
(defconstant +off-par-el1-lo+  #x28)
(defconstant +off-par-el1-hi+  #x2C)
(defconstant +off-par-blk-lo+  #x30)
(defconstant +off-par-blk-hi+  #x34)
(defconstant +off-sub0-rd+     #x38)
(defconstant +off-sub3-rd+     #x3C)
(defconstant +off-done+        #x40)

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
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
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
(defun a64-mrs-esr-el1 (rt)      (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)     (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)    (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)    (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)      (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)    (declare (type u32 rt)) (logior #xD5181000 rt))
(defun a64-at-s1e1r (rt)         (declare (type u32 rt)) (logior #xD5087800 rt))
(defun a64-at-s1e0r (rt)         (declare (type u32 rt)) (logior #xD5087840 rt))
(defun a64-mrs-par-el1 (rt)      (declare (type u32 rt)) (logior #xD5387400 rt))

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

(defun emit-fault-park (shared-va esr-insn)
  (declare (type u64 shared-va) (type u32 esr-insn))
  (emit-imm64 10 shared-va)
  (emit (a64-ldrw 11 10 +off-fault-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-fault-cnt+))
  (emit esr-insn)
  (emit (a64-strw 11 10 +off-fault-esr+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun build-page-tables ()
  ;; Clear the populated ranges of our 16 KiB L2/L3 tables
  (dotimes (i 72)
    (declare (type u32 i))
    (w64 (+ +pt0-l2+    (* i 8)) 0)
    (w64 (+ +pt0-l3-id+ (* i 8)) 0)
    (w64 (+ +pt1-l2+    (* i 8)) 0)
    (w64 (+ +pt1-l3+    (* i 8)) 0))
  (dotimes (i 16)
    (declare (type u32 i))
    (w64 (+ +pt0-l3+ (* (+ #x100 i) 8)) 0))

  ;; TTBR0 L2[0] -> +pt0-l3+ (VA #x00000000..#x01FFFFFF, 32 MiB)
  (w64 (+ +pt0-l2+ (* 0 8)) (logior +pt0-l3+ +pte-table+))
  ;; TTBR0 L2[64] -> +pt0-l3-id+ (VA #x80000000..#x81FFFFFF, 32 MiB)
  (w64 (+ +pt0-l2+ (* 64 8)) (logior +pt0-l3-id+ +pte-table+))

  ;; TTBR0 EL0 16 KiB L3 pages (indices #x100, #x104, #x108, #x10C)
  (w64 (+ +pt0-l3+ (* #x100 8)) (logior +el0-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3+ (* #x104 8)) (logior +el0-stk-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3+ (* #x108 8)) (logior +shared-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3+ (* #x10C 8)) (logior +el0-data-pa+ +pte-el0-rw-ng+))

  ;; TTBR0 identity 16 KiB L3 pages for EL1 boot trampoline (indices 4, 8, 12, 16)
  (w64 (+ +pt0-l3-id+ (* 4 8))  (logior +el1-boot-pa+    +pte-priv-rw+))
  (w64 (+ +pt0-l3-id+ (* 8 8))  (logior +vbar-el1-pa+    +pte-priv-rw+))
  (w64 (+ +pt0-l3-id+ (* 12 8)) (logior +sp-el1-page-pa+ +pte-priv-rw+))
  (w64 (+ +pt0-l3-id+ (* 16 8)) (logior +shared-pa+      +pte-priv-rw+))

  ;; TTBR1 L2[64] -> +pt1-l3+ (VA #xFFFFFFF080000000..#xFFFFFFF081FFFFFF)
  (w64 (+ +pt1-l2+ (* 64 8)) (logior +pt1-l3+ +pte-table+))
  ;; TTBR1 L2[65] -> 32 MiB block (#xFFFFFFF082000000 -> #x82000000)
  (w64 (+ +pt1-l2+ (* 65 8)) (logior +blk-pa-base+ +blk-priv-rw+))

  ;; TTBR1 EL1 16 KiB L3 pages (indices 4, 8, 12, 16)
  (w64 (+ +pt1-l3+ (* 4 8))  (logior +el1-boot-pa+    +pte-priv-rw+))
  (w64 (+ +pt1-l3+ (* 8 8))  (logior +vbar-el1-pa+    +pte-priv-rw+))
  (w64 (+ +pt1-l3+ (* 12 8)) (logior +sp-el1-page-pa+ +pte-priv-rw+))
  (w64 (+ +pt1-l3+ (* 16 8)) (logior +shared-pa+      +pte-priv-rw+)))

(defun emit-el3 ()
  (emit-at +tzram-c0+)
  ;; Record EL3 CurrentEL
  (emit-imm64 10 +shared-pa+)
  (emit (a64-mrs-currentel 11))
  (emit (a64-strw 11 10 +off-el3-cur+))
  ;; Configure CNTFRQ_EL0, HCR_EL2.RW=1, SCR_EL3=RW|HCE|NS
  (emit-imm32 11 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 11))
  (emit-imm64 11 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 11))
  (emit-imm32 11 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 11))
  ;; ERET to NS EL1h at +el1-boot-pa+
  (emit-imm32 11 +spsr-el1h-unmk+)
  (emit (a64-msr-spsr-el3 11))
  (emit-imm64 11 +el1-boot-pa+)
  (emit (a64-msr-elr-el3 11))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el1 ()
  ;; Low-VA boot trampoline: enable 16 KiB-granule split MMU and branch high
  (emit-at +el1-boot-pa+)
  (emit-imm64 10 +mair-el1-val+)
  (emit (a64-msr-mair-el1 10))
  (emit-imm64 10 +tcr-el1-16k+)
  (emit (a64-msr-tcr-el1 10))
  (emit-imm64 10 +ttbr0-asid1+)
  (emit (a64-msr-ttbr0-el1 10))
  (emit-imm64 10 +pt1-l2+)
  (emit (a64-msr-ttbr1-el1 10))
  (emit +insn-tlbi-vmalle1+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit-imm32 10 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 10))
  (emit +insn-isb+)
  (emit-imm64 10 +va-el1-high+)
  (emit (a64-br 10))

  ;; High-VA EL1h setup
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit +insn-isb+)

  ;; Record EL1 CurrentEL
  (emit-imm64 10 +va-shared+)
  (emit (a64-mrs-currentel 11))
  (emit (a64-strw 11 10 +off-el1-cur+))

  ;; AT S1E0R on +va-el0-data+ + #x2432 -> PAR_EL1
  (emit-imm64 12 (+ +va-el0-data+ +at-off+))
  (emit (a64-at-s1e0r 12))
  (emit (a64-mrs-par-el1 13))
  (emit (a64-strx 13 10 +off-par-el0-lo+))

  ;; AT S1E1R on +va-shared+ + #x2432 -> PAR_EL1
  (emit-imm64 12 (+ +va-shared+ +at-off+))
  (emit (a64-at-s1e1r 12))
  (emit (a64-mrs-par-el1 13))
  (emit (a64-strx 13 10 +off-par-el1-lo+))

  ;; AT S1E1R on 32 MiB L2 block +va-el1-blk+ + #x2432 -> PAR_EL1
  (emit-imm64 12 (+ +va-el1-blk+ +at-off+))
  (emit (a64-at-s1e1r 12))
  (emit (a64-mrs-par-el1 13))
  (emit (a64-strx 13 10 +off-par-blk-lo+))

  ;; Drop to NS EL0t
  (emit-imm64 10 +va-el0-sp+)
  (emit (a64-msr-sp-el0 10))
  (emit-imm64 10 +tpidrro-tag+)
  (emit (a64-msr-tpidrro-el0 10))
  (emit-imm32 10 +spsr-el0t-unmk+)
  (emit (a64-msr-spsr-el1 10))
  (emit-imm64 10 +va-el0-code+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; EL1 VBAR slots: +0x400 lower-EL AArch64 sync (SVC #1); all others fault-park
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm64 10 +va-el1-sync+)
          (emit (a64-br 10)))
        (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

  ;; EL1 SVC #1 handler (uses x10..x12)
  (emit-at +el1-sync-pa+)
  (emit-imm64 10 +va-shared+)
  (emit (a64-ldrw 11 10 +off-svc-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-svc-cnt+))
  (emit (a64-mrs-esr-el1 12))
  (emit (a64-strw 12 10 +off-svc-esr+))
  (emit +insn-eret+))

(defun emit-el0 ()
  ;; EL0 uses x19..x21; EL1 sync handler uses x10..x12
  (emit-at +el0-code-pa+)
  (emit-imm64 19 +va-el0-shared+)
  (emit-imm32 20 0)
  (emit (a64-strw 20 19 +off-el0-cur+))
  (emit (a64-mrs-tpidrro-el0 20))
  (emit (a64-strw 20 19 +off-el0-tpidrro+))

  ;; Write/read at +0x0000 inside the 16 KiB EL0 data page
  (emit-imm64 21 +va-el0-data+)
  (emit-imm32 20 +sub0-val+)
  (emit (a64-strw 20 21 0))
  (emit (a64-ldrw 20 21 0))
  (emit (a64-strw 20 19 +off-sub0-rd+))

  ;; Write/read at +0x3000 inside the SAME 16 KiB EL0 data page
  (emit-imm64 21 (+ +va-el0-data+ +sub3-off+))
  (emit-imm32 20 +sub3-val+)
  (emit (a64-strw 20 21 0))
  (emit (a64-ldrw 20 21 0))
  (emit (a64-strw 20 19 +off-sub3-rd+))

  ;; Invoke SVC #1
  (emit (a64-svc 1))

  ;; Success marker and park
  (emit-imm32 20 +done-mark+)
  (emit (a64-strw 20 19 +off-done+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun test-horizon-16k-granule-mmu ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (w32 +el0-data-pa+ 0)
  (w32 (+ +el0-data-pa+ +sub3-off+) 0)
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
    (loop while (and (< steps 5000)
                     (= (r32 (+ +shared-pa+ +off-done+)) 0))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  (let ((par-el0 (r64 (+ +shared-pa+ +off-par-el0-lo+)))
        (par-el1 (r64 (+ +shared-pa+ +off-par-el1-lo+)))
        (par-blk (r64 (+ +shared-pa+ +off-par-blk-lo+))))
    (declare (type u64 par-el0 par-el1 par-blk))
    (check "completion marker (+done-mark+)"
           (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
    (check "privilege levels visited (EL3=12, EL1=4, EL0=0)"
           (list (r32 (+ +shared-pa+ +off-el3-cur+))
                 (r32 (+ +shared-pa+ +off-el1-cur+))
                 (r32 (+ +shared-pa+ +off-el0-cur+)))
           '(12 4 0))
    (check "AT S1E0R PAR_EL1 (F=0, PA=+el0-data-pa+ + #x2000)"
           (list (logand par-el0 1)
                 (logand par-el0 #xFFFFFFFFF000))
           (list 0 (+ +el0-data-pa+ +at-page-off+)))
    (check "AT S1E1R PAR_EL1 (F=0, PA=+shared-pa+ + #x2000)"
           (list (logand par-el1 1)
                 (logand par-el1 #xFFFFFFFFF000))
           (list 0 (+ +shared-pa+ +at-page-off+)))
    (check "AT S1E1R 32 MiB block PAR_EL1 (F=0, PA=+blk-pa-base+ + #x2000)"
           (list (logand par-blk 1)
                 (logand par-blk #xFFFFFFFFF000))
           (list 0 (+ +blk-pa-base+ +at-page-off+)))
    (check "EL0 sub-page writes (+0x0000 and +0x3000) hit exact physical addresses"
           (list (r32 (+ +shared-pa+ +off-sub0-rd+))
                 (r32 +el0-data-pa+)
                 (r32 (+ +shared-pa+ +off-sub3-rd+))
                 (r32 (+ +el0-data-pa+ +sub3-off+)))
           (list +sub0-val+ +sub0-val+ +sub3-val+ +sub3-val+))
    (check "EL0 SVC #1 (cnt=1, EC=#x15, imm=1)"
           (list (r32 (+ +shared-pa+ +off-svc-cnt+))
                 (ash (r32 (+ +shared-pa+ +off-svc-esr+)) -26)
                 (logand (r32 (+ +shared-pa+ +off-svc-esr+)) #xFFFF))
           '(1 #x15 1))
    (check "EL0 TPIDRRO_EL0 (#xC0001620)"
           (r32 (+ +shared-pa+ +off-el0-tpidrro+)) +tpidrro-tag+)
    (check "zero unexpected faults"
           (list (r32 (+ +shared-pa+ +off-fault-cnt+))
                 (r32 (+ +shared-pa+ +off-fault-esr+)))
           '(0 0))
    (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0)))

(test-horizon-16k-granule-mmu)
(format t "nx_ccplex_horizon_16k_granule_mmu: all passed~%")
