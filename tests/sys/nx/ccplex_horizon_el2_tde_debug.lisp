;;;; ccplex_horizon_el2_tde_debug.lisp - Slice 183: Horizon Kernel
;;;;   MDCR_EL2.TDE (bit 8, #x100) — Trap Debug Exceptions to EL2.
;;;;   - Core 0 boots Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures CNTFRQ_EL0=19200000, HCR_EL2.RW=1, SCR_EL3=#x501.
;;;;     - ERETs to NS EL2h.
;;;;   - NS EL2h:
;;;;     - Installs VBAR_EL2 vector table (slot 8, +0x400 -> +el2-sync-pa+).
;;;;     - Arms MDCR_EL2.TDE=1 (#x100), MDSCR_EL1.MDE=1 (#x8000),
;;;;       DBGBVR0_EL1=+va-el0-bp-pc+ / DBGBCR0_EL1=#x1E5 (EL0, E=1),
;;;;       DBGWVR0_EL1=+va-el0-wp-addr+ / DBGWCR0_EL1=#x1F5 (EL0, Store, E=1).
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1).
;;;;     - Installs VBAR_EL1 (every slot increments +off-el1-cnt+ and parks).
;;;;     - ERETs to NS EL0t.
;;;;   - NS EL0t:
;;;;     - Hits HW Breakpoint at ADD x20, x20, #20 -> traps directly to EL2
;;;;       (EC=#x30, ESR_EL2=#xC2000022, ELR_EL2=+va-el0-bp-pc+).
;;;;       EL2 disables DBGBCR0_EL1 and ERETs back to EL0.
;;;;     - Hits HW Store Watchpoint at STR w22, [x19, #0x80] -> traps directly
;;;;       to EL2 (EC=#x34, ESR_EL2=#xD2000062, FAR_EL2=+va-el0-wp-addr+,
;;;;       ELR_EL2=+va-el0-wp-str+, pre-store memory == 0).
;;;;       EL2 disables DBGWCR0_EL1, sets MDSCR_EL1.SS=1, sets SPSR_EL2.SS=1,
;;;;       and ERETs back to EL0.
;;;;     - Retries STR w22, [x19, #0x80] (lands #x12345678), then traps
;;;;       directly to EL2 as Software Step (EC=#x32, ESR_EL2=#xCB000022,
;;;;       ELR_EL2=+va-el0-sw-pc+). EL2 clears MDSCR_EL1.SS=0 and ERETs.
;;;;     - Loads w21 from [x19, #0x80], stores x20 (60), x21 (#x12345678),
;;;;       and +done-mark+, then parks.
;;;;   - Verifies EL2 saw all 3 debug traps (bp=1, wp=1, ss=1), EL1 saw ZERO
;;;;     debug traps (el1_cnt=0), store landed cleanly, and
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

;; Virtual addresses (unique (va >> 12) & #x3F TLB slots:
;;   EL0: #x02 (code), #x04 (stack), #x05 (shared)
;;   EL1: #x10 (boot/high), #x14 (VBAR_EL1), #x16 (SP_EL1), #x20 (shared))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)

;; Breakpoint PC, Watchpoint VA, SW-step return PC
(defconstant +va-el0-bp-pc+    (+ +va-el0-code+ #x0C))
(defconstant +va-el0-wp-str+   (+ +va-el0-code+ #x1C))
(defconstant +va-el0-sw-pc+    (+ +va-el0-code+ #x20))
(defconstant +off-wp-data+     #x80)
(defconstant +va-el0-wp-addr+  (+ +va-el0-shared+ +off-wp-data+))
(defconstant +wp-magic+        #x12345678)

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
(defconstant +mdcr-el2-tde+    #x00000100) ; TDE=1 (bit 8)
(defconstant +spsr-el2h+       #x000003C9)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)
(defconstant +spsr-el0t-ss+    #x00200000) ; EL0t | PSTATE.SS (bit 21)
(defconstant +mdscr-mde+       #x00008000) ; MDSCR_EL1.MDE (bit 15)
(defconstant +mdscr-ss+        #x00000001) ; MDSCR_EL1.SS  (bit 0)
(defconstant +dbgbcr-el0-en+   #x000001E5) ; BAS=#xF<<5 | PMC=#b10<<1 | E=1
(defconstant +dbgwcr-el0-str+  #x000001F5) ; BAS=#xF<<5 | LSC=#b10<<3 | PAC=#b10<<1 | E=1

;; Expected ESR_EL2 values:
;;   HW BP:       EC=#x30 | IL=1 | ISS=#x22          -> #xC2000022
;;   HW WP Store: EC=#x34 | IL=1 | ISS=#x62 (WnR=1)  -> #xD2000062
;;   SW Step:     EC=#x32 | IL=1 | ISS=#x01000022    -> #xCB000022
(defconstant +want-bp-esr+     #xC2000022)
(defconstant +want-wp-str-esr+ #xD2000062)
(defconstant +want-ss-esr+     #xCB000022)

;; Sentinels
(defconstant +done-mark+       #xD1830000)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+     #x00)
(defconstant +off-el2-cur+     #x04)
(defconstant +off-el1-cur+     #x08)
(defconstant +off-mdcr-read+   #x0C)
(defconstant +off-mdscr-read+  #x10)
(defconstant +off-bp-cnt+      #x14)
(defconstant +off-bp-esr+      #x18)
(defconstant +off-bp-elr+      #x1C)
(defconstant +off-wp-cnt+      #x20)
(defconstant +off-wp-esr+      #x24)
(defconstant +off-wp-far+      #x28)
(defconstant +off-wp-elr+      #x2C)
(defconstant +off-wp-pre+      #x30)
(defconstant +off-ss-cnt+      #x34)
(defconstant +off-ss-esr+      #x38)
(defconstant +off-ss-elr+      #x3C)
(defconstant +off-el1-cnt+     #x40)
(defconstant +off-el1-esr+     #x44)
(defconstant +off-el0-x20+     #x48)
(defconstant +off-el0-x21+     #x4C)
(defconstant +off-fault-cnt+   #x50)
(defconstant +off-fault-esr+   #x54)
(defconstant +off-done+        #x58)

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
(defun a64-msr-mdcr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C1120 rt))
(defun a64-mrs-mdcr-el2 (rt)     (declare (type u32 rt)) (logior #xD53C1120 rt))
(defun a64-msr-vbar-el2 (rt)     (declare (type u32 rt)) (logior #xD51CC000 rt))
(defun a64-msr-spsr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C4000 rt))
(defun a64-msr-elr-el2 (rt)      (declare (type u32 rt)) (logior #xD51C4020 rt))
(defun a64-mrs-elr-el2 (rt)      (declare (type u32 rt)) (logior #xD53C4020 rt))
(defun a64-mrs-esr-el2 (rt)      (declare (type u32 rt)) (logior #xD53C5200 rt))
(defun a64-mrs-far-el2 (rt)      (declare (type u32 rt)) (logior #xD53C6000 rt))

(defun a64-msr-mdscr-el1 (rt)    (declare (type u32 rt)) (logior #xD5100240 rt))
(defun a64-mrs-mdscr-el1 (rt)    (declare (type u32 rt)) (logior #xD5300240 rt))
(defun a64-msr-dbgbvr0-el1 (rt)  (declare (type u32 rt)) (logior #xD5100080 rt))
(defun a64-msr-dbgbcr0-el1 (rt)  (declare (type u32 rt)) (logior #xD51000A0 rt))
(defun a64-msr-dbgwvr0-el1 (rt)  (declare (type u32 rt)) (logior #xD51000C0 rt))
(defun a64-msr-dbgwcr0-el1 (rt)  (declare (type u32 rt)) (logior #xD51000E0 rt))
(defun a64-msr-vbar-el1 (rt)     (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)      (declare (type u32 rt)) (logior #xD5184020 rt))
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

  ;; Enable MDCR_EL2.TDE (bit 8) and record readback
  (emit-imm32 10 +mdcr-el2-tde+)
  (emit (a64-msr-mdcr-el2 10))
  (emit +insn-isb+)
  (emit (a64-mrs-mdcr-el2 11))
  (emit (a64-strw 11 12 +off-mdcr-read+))

  ;; Arm MDSCR_EL1.MDE (bit 15) and record readback
  (emit-imm32 10 +mdscr-mde+)
  (emit (a64-msr-mdscr-el1 10))
  (emit +insn-isb+)
  (emit (a64-mrs-mdscr-el1 11))
  (emit (a64-strw 11 12 +off-mdscr-read+))

  ;; Arm HW Breakpoint 0 on +va-el0-bp-pc+ (EL0, E=1)
  (emit-imm64 10 +va-el0-bp-pc+)
  (emit (a64-msr-dbgbvr0-el1 10))
  (emit-imm32 10 +dbgbcr-el0-en+)
  (emit (a64-msr-dbgbcr0-el1 10))

  ;; Arm HW Watchpoint 0 on +va-el0-wp-addr+ (EL0, Store, BAS=#xF, E=1)
  (emit-imm64 10 +va-el0-wp-addr+)
  (emit (a64-msr-dbgwvr0-el1 10))
  (emit-imm32 10 +dbgwcr-el0-str+)
  (emit (a64-msr-dbgwcr0-el1 10))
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

  ;; Unified EL2 synchronous debug handler (preserves x19..x22)
  (emit-at +el2-sync-pa+)
  (let ((b-not-bp 0)
        (b-not-wp 0)
        (b-not-ss 0)
        (b-ret-bp 0)
        (b-ret-wp 0))
    (declare (type u64 b-not-bp b-not-wp b-not-ss b-ret-bp b-ret-wp))
    (emit (a64-mrs-esr-el2 10))
    (emit (a64-lsr-w-26 11 10))
    (emit-imm32 13 +shared-pa+)

    ;; EC == #x30 (HW Breakpoint)
    (emit (a64-cmp-w-imm 11 #x30))
    (setq b-not-bp *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ldrw 12 13 +off-bp-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 13 +off-bp-cnt+))
    (emit (a64-strw 10 13 +off-bp-esr+))
    (emit (a64-mrs-elr-el2 14))
    (emit (a64-strw 14 13 +off-bp-elr+))
    (emit (a64-movz 14 0 0))
    (emit (a64-msr-dbgbcr0-el1 14))
    (setq b-ret-bp *emit-pc*)
    (emit (a64-b 0))

    ;; EC == #x34 (HW Store Watchpoint)
    (patch-b-ne b-not-bp *emit-pc*)
    (emit (a64-cmp-w-imm 11 #x34))
    (setq b-not-wp *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ldrw 12 13 +off-wp-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 13 +off-wp-cnt+))
    (emit (a64-strw 10 13 +off-wp-esr+))
    (emit (a64-mrs-far-el2 14))
    (emit (a64-strw 14 13 +off-wp-far+))
    (emit (a64-mrs-elr-el2 14))
    (emit (a64-strw 14 13 +off-wp-elr+))
    ;; Verify watched word was NOT mutated prior to trapping
    (emit (a64-ldrw 14 13 +off-wp-data+))
    (emit (a64-strw 14 13 +off-wp-pre+))
    ;; Disable DBGWCR0_EL1 and arm MDSCR_EL1.SS=1 + SPSR_EL2.SS=1
    (emit (a64-movz 14 0 0))
    (emit (a64-msr-dbgwcr0-el1 14))
    (emit-imm32 14 +mdscr-ss+)
    (emit (a64-msr-mdscr-el1 14))
    (emit-imm32 14 +spsr-el0t-ss+)
    (emit (a64-msr-spsr-el2 14))
    (setq b-ret-wp *emit-pc*)
    (emit (a64-b 0))

    ;; EC == #x32 (Software Step)
    (patch-b-ne b-not-wp *emit-pc*)
    (emit (a64-cmp-w-imm 11 #x32))
    (setq b-not-ss *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ldrw 12 13 +off-ss-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 13 +off-ss-cnt+))
    (emit (a64-strw 10 13 +off-ss-esr+))
    (emit (a64-mrs-elr-el2 14))
    (emit (a64-strw 14 13 +off-ss-elr+))
    ;; Clear MDSCR_EL1.SS=0 so EL0 finishes cleanly
    (emit (a64-movz 14 0 0))
    (emit (a64-msr-mdscr-el1 14))

    (let ((ret-pa *emit-pc*))
      (declare (type u64 ret-pa))
      (patch-b b-ret-bp ret-pa)
      (patch-b b-ret-wp ret-pa)
      (emit +insn-isb+)
      (emit +insn-eret+))

    (patch-b-ne b-not-ss *emit-pc*)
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

  ;; High-VA EL1 setup: stack, VBAR_EL1, drop to NS EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 0 +va-sp-el1+)
  (emit (a64-mov-sp 0))
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)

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
  ;; +0x00: load x19 = +va-el0-shared+ (2 instructions = 8 bytes)
  (emit-at +el0-code-pa+)
  (emit-imm64 19 +va-el0-shared+)
  ;; +0x08: MOV x20, #10
  (emit (a64-movz 20 10 0))
  ;; +0x0C: ADD x20, x20, #20      <-- HW Breakpoint (+va-el0-bp-pc+)
  (emit (a64-addx-imm 20 20 20))
  ;; +0x10: ADD x20, x20, #30
  (emit (a64-addx-imm 20 20 30))
  ;; +0x14: load w22 = #x12345678 (2 instructions = 8 bytes)
  (emit-imm32 22 +wp-magic+)
  ;; +0x1C: STR w22, [x19, #0x80]  <-- HW Store Watchpoint (+va-el0-wp-str+)
  (emit (a64-strw 22 19 +off-wp-data+))
  ;; +0x20: LDR w21, [x19, #0x80]  <-- SW Step ELR (+va-el0-sw-pc+)
  (emit (a64-ldrw 21 19 +off-wp-data+))
  ;; Store results and +done-mark+, then park
  (emit (a64-strw 20 19 +off-el0-x20+))
  (emit (a64-strw 21 19 +off-el0-x21+))
  (emit-imm32 10 +done-mark+)
  (emit (a64-strw 10 19 +off-done+))
  (emit (a64-b 0)))

(defun test-horizon-el2-tde-debug ()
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
  (check "MDCR_EL2.TDE and MDSCR_EL1.MDE armed (#x100, #x8000)"
         (list (r32 (+ +shared-pa+ +off-mdcr-read+))
               (r32 (+ +shared-pa+ +off-mdscr-read+)))
         (list +mdcr-el2-tde+ +mdscr-mde+))
  (check "EL2 HW Breakpoint trap (EC=#x30, ESR=#xC2000022, ELR=+0x0C)"
         (list (r32 (+ +shared-pa+ +off-bp-cnt+))
               (r32 (+ +shared-pa+ +off-bp-esr+))
               (r32 (+ +shared-pa+ +off-bp-elr+)))
         (list 1 +want-bp-esr+ +va-el0-bp-pc+))
  (check "EL2 HW Store Watchpoint trap (EC=#x34, ESR=#xD2000062, pre=0)"
         (list (r32 (+ +shared-pa+ +off-wp-cnt+))
               (r32 (+ +shared-pa+ +off-wp-esr+))
               (r32 (+ +shared-pa+ +off-wp-far+))
               (r32 (+ +shared-pa+ +off-wp-elr+))
               (r32 (+ +shared-pa+ +off-wp-pre+)))
         (list 1 +want-wp-str-esr+ +va-el0-wp-addr+ +va-el0-wp-str+ 0))
  (check "EL2 SW Step trap (EC=#x32, ESR=#xCB000022, ELR=+0x20)"
         (list (r32 (+ +shared-pa+ +off-ss-cnt+))
               (r32 (+ +shared-pa+ +off-ss-esr+))
               (r32 (+ +shared-pa+ +off-ss-elr+)))
         (list 1 +want-ss-esr+ +va-el0-sw-pc+))
  (check "EL1 received ZERO debug traps (el1_cnt=0, el1_esr=0)"
         (list (r32 (+ +shared-pa+ +off-el1-cnt+))
               (r32 (+ +shared-pa+ +off-el1-esr+)))
         '(0 0))
  (check "EL0 results (x20=60, x21=#x12345678, mem=#x12345678)"
         (list (r32 (+ +shared-pa+ +off-el0-x20+))
               (r32 (+ +shared-pa+ +off-el0-x21+))
               (r32 (+ +shared-pa+ +off-wp-data+)))
         (list 60 +wp-magic+ +wp-magic+))
  (check "zero unexpected EL2 faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el2-tde-debug)
(format t "nx_ccplex_horizon_el2_tde_debug: all passed~%")
