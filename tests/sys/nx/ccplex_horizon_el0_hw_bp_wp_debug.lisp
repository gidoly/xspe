;;;; ccplex_horizon_el0_hw_bp_wp_debug.lisp - Slice 182: Horizon Kernel
;;;;   AArch64 Hardware Breakpoint (DBGBVR0_EL1/DBGBCR0_EL1, EC=#x30,
;;;;   ISS=#x22) and Hardware Watchpoint (DBGWVR0_EL1/DBGWCR0_EL1,
;;;;   EC=#x34, ISS=#x22 | (WnR << 6), FAR_EL1 = VA).
;;;;   - Core 0 boots Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures CNTFRQ_EL0=19200000, HCR_EL2.RW=1, SCR_EL3=#x501.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1).
;;;;     - Installs VBAR_EL1 unified EL0 synchronous handler (slot 8, +0x400).
;;;;     - Arms MDSCR_EL1.MDE=1 (bit 15), DBGBVR0_EL1=+va-el0-bp-pc+,
;;;;       DBGBCR0_EL1=#x1E5 (EL0, E=1), DBGWVR0_EL1=+va-el0-wp-addr+,
;;;;       DBGWCR0_EL1=#x1F5 (EL0, Store, BAS=#xF, E=1).
;;;;     - ERETs to NS EL0t.
;;;;   - NS EL0t:
;;;;     - Hits HW Breakpoint at ADD x20, x20, #20 -> EC=#x30, ESR=#xC2000022.
;;;;       EL1 clears DBGBCR0_EL1=0 and ERETs to execute it cleanly.
;;;;     - Hits HW Store Watchpoint at STR w22, [x19, #0x80] -> EC=#x34,
;;;;       ESR=#xD2000062, FAR_EL1=+va-el0-wp-addr+. EL1 verifies memory is
;;;;       still 0 (unmodified), switches DBGWCR0_EL1 to Load-only (#x1ED),
;;;;       and ERETs so the store completes.
;;;;     - Hits HW Load Watchpoint at LDR w21, [x19, #0x80] -> EC=#x34,
;;;;       ESR=#xD2000022, FAR_EL1=+va-el0-wp-addr+. EL1 clears DBGWCR0_EL1=0
;;;;       and ERETs so the load returns #x12345678.
;;;;     - Stores x20 (60), x21 (#x12345678), and +done-mark+, then parks.
;;;;   - Verifies BP/WP counts, ESRs, FARs, ELRs, pre-store 0, final results,
;;;;     zero unexpected faults, and sys.nx.soc::*soc-unmapped* == 0.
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

;; Breakpoint PC and Watchpoint VA
(defconstant +va-el0-bp-pc+    (+ +va-el0-code+ #x0C))
(defconstant +va-el0-wp-str+   (+ +va-el0-code+ #x1C))
(defconstant +va-el0-wp-ldr+   (+ +va-el0-code+ #x20))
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
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)
(defconstant +mdscr-mde+       #x00008000) ; MDSCR_EL1.MDE (bit 15)
(defconstant +dbgbcr-el0-en+   #x000001E5) ; BAS=#xF<<5 | PMC=#b10<<1 | E=1
(defconstant +dbgwcr-el0-str+  #x000001F5) ; BAS=#xF<<5 | LSC=#b10<<3 | PAC=#b10<<1 | E=1
(defconstant +dbgwcr-el0-ldr+  #x000001ED) ; BAS=#xF<<5 | LSC=#b01<<3 | PAC=#b10<<1 | E=1

;; Expected ESR_EL1 values:
;;   HW BP: EC=#x30 | IL=1 | ISS=#x22 -> #xC2000022
;;   HW WP Store: EC=#x34 | IL=1 | ISS=#x62 (WnR=1) -> #xD2000062
;;   HW WP Load:  EC=#x34 | IL=1 | ISS=#x22 (WnR=0) -> #xD2000022
(defconstant +want-bp-esr+     #xC2000022)
(defconstant +want-wp-str-esr+ #xD2000062)
(defconstant +want-wp-ldr-esr+ #xD2000022)

;; Sentinels
(defconstant +done-mark+       #xD1820000)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+     #x00)
(defconstant +off-el1-cur+     #x04)
(defconstant +off-mdscr-read+  #x08)
(defconstant +off-bp-cnt+      #x0C)
(defconstant +off-bp-esr+      #x10)
(defconstant +off-bp-elr+      #x14)
(defconstant +off-wp-w-cnt+    #x18)
(defconstant +off-wp-w-esr+    #x1C)
(defconstant +off-wp-w-far+    #x20)
(defconstant +off-wp-w-elr+    #x24)
(defconstant +off-wp-w-pre+    #x28)
(defconstant +off-wp-r-cnt+    #x2C)
(defconstant +off-wp-r-esr+    #x30)
(defconstant +off-wp-r-far+    #x34)
(defconstant +off-wp-r-elr+    #x38)
(defconstant +off-el0-x20+     #x3C)
(defconstant +off-el0-x21+     #x40)
(defconstant +off-fault-cnt+   #x44)
(defconstant +off-fault-esr+   #x48)
(defconstant +off-done+        #x4C)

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
(defun a64-ubfx-w-6-1 (rd rn)
  (declare (type u32 rd rn))
  (logior #x53061800 (ash rn 5) rd))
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
(defun a64-msr-dbgbvr0-el1 (rt)  (declare (type u32 rt)) (logior #xD5100080 rt))
(defun a64-msr-dbgbcr0-el1 (rt)  (declare (type u32 rt)) (logior #xD51000A0 rt))
(defun a64-msr-dbgwvr0-el1 (rt)  (declare (type u32 rt)) (logior #xD51000C0 rt))
(defun a64-msr-dbgwcr0-el1 (rt)  (declare (type u32 rt)) (logior #xD51000E0 rt))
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

  ;; High-VA EL1 setup: stack, VBAR_EL1, HW BP/WP debug regs, drop to NS EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 0 +va-sp-el1+)
  (emit (a64-mov-sp 0))
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)

  ;; Arm MDSCR_EL1.MDE (bit 15) and record readback
  (emit-imm32 10 +mdscr-mde+)
  (emit (a64-msr-mdscr-el1 10))
  (emit +insn-isb+)
  (emit (a64-mrs-mdscr-el1 11))
  (emit-imm64 12 +va-shared+)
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

  ;; Drop to NS EL0t
  (emit-imm64 0 +va-el0-sp+)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 +spsr-el0t+)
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

  ;; Unified EL0 synchronous handler (preserves x19..x22)
  (emit-at +el1-sync-pa+)
  (let ((b-not-bp 0)
        (b-not-wp 0)
        (b-wp-ldr 0)
        (b-ret-bp 0)
        (b-ret-wpw 0))
    (declare (type u64 b-not-bp b-not-wp b-wp-ldr b-ret-bp b-ret-wpw))
    (emit (a64-mrs-esr-el1 10))
    (emit (a64-lsr-w-26 11 10))
    (emit-imm64 13 +va-shared+)

    ;; Check EC == #x30 (HW Breakpoint)
    (emit (a64-cmp-w-imm 11 #x30))
    (setq b-not-bp *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ldrw 12 13 +off-bp-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 13 +off-bp-cnt+))
    (emit (a64-strw 10 13 +off-bp-esr+))
    (emit (a64-mrs-elr-el1 14))
    (emit (a64-strw 14 13 +off-bp-elr+))
    ;; Disable DBGBCR0_EL1 so ERET executes the instruction cleanly
    (emit (a64-movz 14 0 0))
    (emit (a64-msr-dbgbcr0-el1 14))
    (setq b-ret-bp *emit-pc*)
    (emit (a64-b 0))

    ;; Check EC == #x34 (HW Watchpoint)
    (patch-b-ne b-not-bp *emit-pc*)
    (emit (a64-cmp-w-imm 11 #x34))
    (setq b-not-wp *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ubfx-w-6-1 12 10)) ; WnR = ESR_EL1[6]
    (emit (a64-cmp-w-imm 12 0))
    (setq b-wp-ldr *emit-pc*)
    (emit (a64-b-eq 0))

    ;; Store Watchpoint (WnR == 1)
    (emit (a64-ldrw 12 13 +off-wp-w-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 13 +off-wp-w-cnt+))
    (emit (a64-strw 10 13 +off-wp-w-esr+))
    (emit (a64-mrs-far-el1 14))
    (emit (a64-strw 14 13 +off-wp-w-far+))
    (emit (a64-mrs-elr-el1 14))
    (emit (a64-strw 14 13 +off-wp-w-elr+))
    ;; Verify watched word was NOT mutated prior to trapping
    (emit (a64-ldrw 14 13 +off-wp-data+))
    (emit (a64-strw 14 13 +off-wp-w-pre+))
    ;; Re-arm DBGWCR0_EL1 as Load-only so retried STR completes, next LDR traps
    (emit-imm32 14 +dbgwcr-el0-ldr+)
    (emit (a64-msr-dbgwcr0-el1 14))
    (setq b-ret-wpw *emit-pc*)
    (emit (a64-b 0))

    ;; Load Watchpoint (WnR == 0)
    (patch-b-eq b-wp-ldr *emit-pc*)
    (emit (a64-ldrw 12 13 +off-wp-r-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 13 +off-wp-r-cnt+))
    (emit (a64-strw 10 13 +off-wp-r-esr+))
    (emit (a64-mrs-far-el1 14))
    (emit (a64-strw 14 13 +off-wp-r-far+))
    (emit (a64-mrs-elr-el1 14))
    (emit (a64-strw 14 13 +off-wp-r-elr+))
    ;; Disable DBGWCR0_EL1 so retried LDR completes cleanly
    (emit (a64-movz 14 0 0))
    (emit (a64-msr-dbgwcr0-el1 14))

    (let ((ret-pa *emit-pc*))
      (declare (type u64 ret-pa))
      (patch-b b-ret-bp ret-pa)
      (patch-b b-ret-wpw ret-pa)
      (emit +insn-isb+)
      (emit +insn-eret+))

    (patch-b-ne b-not-wp *emit-pc*)
    (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

(defun emit-el0 ()
  ;; +0x00: load x19 = +va-el0-shared+ (2 instructions = 8 bytes)
  (emit-at +el0-code-pa+)
  (emit-imm64 19 +va-el0-shared+)
  ;; +0x08: MOV x20, #10
  (emit (a64-movz 20 10 0))
  ;; +0x0C: ADD x20, x20, #20   <-- HW Breakpoint (+va-el0-bp-pc+)
  (emit (a64-addx-imm 20 20 20))
  ;; +0x10: ADD x20, x20, #30
  (emit (a64-addx-imm 20 20 30))
  ;; +0x14: load w22 = #x12345678 (2 instructions = 8 bytes)
  (emit-imm32 22 +wp-magic+)
  ;; +0x1C: STR w22, [x19, #0x80]  <-- HW Store Watchpoint (+va-el0-wp-str+)
  (emit (a64-strw 22 19 +off-wp-data+))
  ;; +0x20: LDR w21, [x19, #0x80]  <-- HW Load Watchpoint (+va-el0-wp-ldr+)
  (emit (a64-ldrw 21 19 +off-wp-data+))
  ;; Store results and +done-mark+, then park
  (emit (a64-strw 20 19 +off-el0-x20+))
  (emit (a64-strw 21 19 +off-el0-x21+))
  (emit-imm32 10 +done-mark+)
  (emit (a64-strw 10 19 +off-done+))
  (emit (a64-b 0)))

(defun test-horizon-el0-hw-bp-wp-debug ()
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
  (check "MDSCR_EL1.MDE armed (#x8000)"
         (r32 (+ +shared-pa+ +off-mdscr-read+)) +mdscr-mde+)
  (check "HW Breakpoint trap (EC=#x30, ESR=#xC2000022, ELR=+0x0C)"
         (list (r32 (+ +shared-pa+ +off-bp-cnt+))
               (r32 (+ +shared-pa+ +off-bp-esr+))
               (r32 (+ +shared-pa+ +off-bp-elr+)))
         (list 1 +want-bp-esr+ +va-el0-bp-pc+))
  (check "HW Store Watchpoint trap (EC=#x34, ESR=#xD2000062, pre=0)"
         (list (r32 (+ +shared-pa+ +off-wp-w-cnt+))
               (r32 (+ +shared-pa+ +off-wp-w-esr+))
               (r32 (+ +shared-pa+ +off-wp-w-far+))
               (r32 (+ +shared-pa+ +off-wp-w-elr+))
               (r32 (+ +shared-pa+ +off-wp-w-pre+)))
         (list 1 +want-wp-str-esr+ +va-el0-wp-addr+ +va-el0-wp-str+ 0))
  (check "HW Load Watchpoint trap (EC=#x34, ESR=#xD2000022)"
         (list (r32 (+ +shared-pa+ +off-wp-r-cnt+))
               (r32 (+ +shared-pa+ +off-wp-r-esr+))
               (r32 (+ +shared-pa+ +off-wp-r-far+))
               (r32 (+ +shared-pa+ +off-wp-r-elr+)))
         (list 1 +want-wp-ldr-esr+ +va-el0-wp-addr+ +va-el0-wp-ldr+))
  (check "EL0 results (x20=60, x21=#x12345678)"
         (list (r32 (+ +shared-pa+ +off-el0-x20+))
               (r32 (+ +shared-pa+ +off-el0-x21+)))
         (list 60 +wp-magic+))
  (check "zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el0-hw-bp-wp-debug)
(format t "nx_ccplex_horizon_el0_hw_bp_wp_debug: all passed~%")
