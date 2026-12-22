;;;; ccplex_horizon_smp_stage2_vmid.lisp - Slice 165: Live Horizon AArch64
;;;;   Dual-Core SMP Hypervisor Stage-2 VMID Isolation Milestone:
;;;;   - Core 0 (+tzram-c0+ = #x7C010000) & Core 1 (+tzram-c1+ = #x7C010400)
;;;;     boot in Secure EL3: set CNTFRQ_EL0=19200000, HCR_EL2.RW=1,
;;;;     SCR_EL3=#x501 (RW|HCE|NS), configure banked GICv2 Group 1, and ERET
;;;;     to NS EL2h (SPSR=#x9).
;;;;   - NS EL2h: each core installs VBAR_EL2 (+vbar-el2-pa+), programs
;;;;     VTCR_EL2 (4 KiB TG0=0, T0SZ=25, SL0=1, PS=4), and configures a
;;;;     DISTINCT Stage-2 table & VMID:
;;;;       * Core 0: VMID=1 (VTTBR_EL2 = (1<<48)|+s2-vm1-l1+), IPA #x80030000 -> Host PA #x80050000
;;;;       * Core 1: VMID=2 (VTTBR_EL2 = (2<<48)|+s2-vm2-l1+), IPA #x80030000 -> Host PA #x80060000
;;;;     Both set HCR_EL2=RW|VM (#x80000001), run TLBI VMALLS12E1IS, and ERET
;;;;     to NS EL1h (SPSR=#x5).
;;;;   - NS EL1h: installs VBAR_EL1 (+vbar-el1-pa+), enables banked SGI #1 &
;;;;     SGI #2 in GICD_ISENABLER0, enables IDENTICAL 4 KiB Stage-1 MMU
;;;;     (VA #x80030000 -> IPA #x80030000, plus GICv2 device mappings), and
;;;;     ERETs to NS EL0t (SPSR=0, IRQ unmasked).
;;;;   - NS EL0t:
;;;;     1. Core 0 writes #xCAFE0165 to VA #x80030000 (Host PA #x80050000);
;;;;        Core 1 writes #xBEEF0165 to the EXACT SAME VA #x80030000 (Host PA #x80060000).
;;;;     2. After a shared RAM barrier, both read back their own isolated values
;;;;        from VA #x80030000 while guest IPA #x80030000 stays 0.
;;;;     3. Core 0 issues SVC #1 -> EL1 HVC #1 -> EL2 live VMID switch
;;;;        (VMID=1 -> VMID=3, VTTBR_EL2 = (3<<48)|+s2-vm3-l1+) + TLBI VMALLS12E1IS
;;;;        broadcast across cores, then writes #xABCD0165 to VA #x80030000
;;;;        (Host PA #x80070000) and reads it back.
;;;;     4. Bidirectional GICv2 SGI IPI: Core 0 sends SGI #1 to Core 1 via
;;;;        SVC #2; Core 1 handles SGI #1, re-verifies VA #x80030000 is still
;;;;        #xBEEF0165, sends SGI #2 back to Core 0 via SVC #3, and parks.
;;;;        Core 0 handles SGI #2 and parks.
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
(defconstant +gicd+            #x50041000)
(defconstant +gicc+            #x50042000)

;; TZRAM boot entries (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +tzram-c1+        #x7C010400)

;; EL2 pages (identity PA, MMU off in EL2)
(defconstant +el2-c0-entry+    #x80001000)
(defconstant +el2-c1-entry+    #x80001400)
(defconstant +vbar-el2-pa+     #x80002000)
(defconstant +sp-el2-c0+       #x80004000)
(defconstant +sp-el2-c1+       #x80004800)
(defconstant +el2-sync-pa+     #x80005000)

;; Guest pages (VA == IPA in Stage-1; identity IPA == Host PA except +ipa-iso+)
(defconstant +shared-pa+       #x80010000)
(defconstant +el1-c0-boot+     #x80011000)
(defconstant +el1-c1-boot+     #x80011400)
(defconstant +vbar-el1-pa+     #x80012000)
(defconstant +el1-svc-pa+      #x80013000)
(defconstant +sp-el1-c0+       #x80013800)
(defconstant +sp-el1-c1+       #x80014000)
(defconstant +el1-irq-pa+      #x80014400)
(defconstant +el0-c0-code+     #x80015000)
(defconstant +el0-c1-code+     #x80015400)
(defconstant +el0-c0-stk+      #x80016000)
(defconstant +el0-c0-stk-top+  #x80016800)
(defconstant +el0-c1-stk-top+  #x80017000)

;; Stage-1 page tables (4 KiB granule, T0SZ=25 -> 39-bit VA, start level L1)
(defconstant +s1-l1+           #x80020000)
(defconstant +s1-l2-dev+       #x80021000)
(defconstant +s1-l3-dev+       #x80022000)
(defconstant +s1-l2-ram+       #x80023000)
(defconstant +s1-l3-ram+       #x80024000)

;; Shared guest IPA & distinct per-VMID Host PAs
(defconstant +ipa-iso+         #x80030000)
(defconstant +pa-vm1-host+     #x80050000)
(defconstant +pa-vm2-host+     #x80060000)
(defconstant +pa-vm3-host+     #x80070000)

;; Distinct Stage-2 page tables for VMID 1, VMID 2, and VMID 3
(defconstant +s2-vm1-l1+       #x80200000)
(defconstant +s2-vm1-l2+       #x80201000)
(defconstant +s2-vm1-l3+       #x80202000)
(defconstant +s2-vm2-l1+       #x80210000)
(defconstant +s2-vm2-l2+       #x80211000)
(defconstant +s2-vm2-l3+       #x80212000)
(defconstant +s2-vm3-l1+       #x80220000)
(defconstant +s2-vm3-l2+       #x80221000)
(defconstant +s2-vm3-l3+       #x80222000)
;; Shared Stage-2 L2/L3 tables mapping GICv2 MMIO (#x50041000/#x50042000)
(defconstant +s2-l2-dev+       #x80230000)
(defconstant +s2-l3-dev+       #x80231000)

;; VTTBR_EL2 values: VMID in bits [63:48] (8-bit VMID in [55:48]) | BADDR
(defconstant +vttbr-vm1+       #x0001000080200000)
(defconstant +vttbr-vm2+       #x0002000080210000)
(defconstant +vttbr-vm3+       #x0003000080220000)

;; Descriptor attributes (4 KiB granule)
(defconstant +pte-table+       #x003)
(defconstant +s1-priv-rw+      #x703) ; AF=1, SH=3, AP=00, AttrIndx=0 (Normal WB)
(defconstant +s1-priv-dev+     #x707) ; AF=1, SH=3, AP=00, AttrIndx=1 (Device)
(defconstant +s1-el0-rw+       #x743) ; AF=1, SH=3, AP=01, AttrIndx=0 (Normal WB)
(defconstant +s2-rw+           #x7FF) ; AF=1, SH=3, S2AP=11, MemAttr=#xF (Normal WB)
(defconstant +s2-dev-rw+       #x7C3) ; AF=1, SH=3, S2AP=11, MemAttr=#x0 (Device)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +scr-el3-ns+      #x00000501)         ; RW | HCE | NS
(defconstant +hcr-el2-rw+      #x80000000)         ; RW=1
(defconstant +hcr-el2-rw-vm+   #x80000001)         ; RW=1 | VM=1
(defconstant +vtcr-el2-4k+     #x0000000000043059) ; PS=4, TG0=0(4K), SH0=3, SL0=1(L1), T0SZ=25
(defconstant +tcr-el1-4k+      #x0000000400800019) ; IPS=4, EPD1=1, TG0=0(4K), T0SZ=25
(defconstant +mair-el1-val+    #x00000000000000FF) ; Attr0=#xFF (WBWA), Attr1=#x00 (Device)
(defconstant +sctlr-on+        #x00001005)         ; M=1 | C=1 | I=1
(defconstant +spsr-el2h-unmk+  #x00000009)         ; EL2h, DAIF clear
(defconstant +spsr-el1h-unmk+  #x00000005)         ; EL1h, DAIF clear
(defconstant +spsr-el0t-unmk+  #x00000000)         ; EL0t, DAIF clear

;; GICv2 SGI IDs
(defconstant +sgi-1+           1)
(defconstant +sgi-2+           2)

;; Sentinels
(defconstant +val-vm1+         #xCAFE0165)
(defconstant +val-vm2+         #xBEEF0165)
(defconstant +val-vm3+         #xABCD0165)
(defconstant +done-c0+         #xD1650000)
(defconstant +done-c1+         #xD1650001)

;; Shared RAM mailbox offsets
(defconstant +off-c0-el2-cur+  #x00)
(defconstant +off-c1-el2-cur+  #x04)
(defconstant +off-c0-el1-cur+  #x08)
(defconstant +off-c1-el1-cur+  #x0C)
(defconstant +off-c0-p1-rdy+   #x10)
(defconstant +off-c1-p1-rdy+   #x14)
(defconstant +off-c0-vm1-rd+   #x18)
(defconstant +off-c1-vm2-rd+   #x1C)
(defconstant +off-c0-vttbr-sw+ #x20)
(defconstant +off-c0-vm3-rd+   #x24)
(defconstant +off-c1-sgi1+     #x28)
(defconstant +off-c1-sgi1-iar+ #x2C)
(defconstant +off-c1-after-rd+ #x30)
(defconstant +off-c0-sgi2+     #x34)
(defconstant +off-c0-sgi2-iar+ #x38)
(defconstant +off-c0-done+     #x3C)
(defconstant +off-c1-done+     #x40)
(defconstant +off-el2-fcnt+    #x44)
(defconstant +off-el2-esr+     #x48)
(defconstant +off-el1-fcnt+    #x4C)
(defconstant +off-el1-esr+     #x50)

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
(defun a64-cmpw-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-lsrw-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
(defun a64-andw-ffff (rd rn)
  (declare (type u32 rd rn))
  (logior #x12003C00 (ash rn 5) rd))
(defun a64-andw-3ff (rd rn)
  (declare (type u32 rd rn))
  (logior #x12002400 (ash rn 5) rd))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)
  (declare (type integer off-words))
  (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)
  (declare (type integer off-words))
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defun a64-msr-cntfrq-el0 (rt) (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-mrs-currentel (rt)  (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)     (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-scr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)   (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-hcr-el2 (rt)    (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-vbar-el2 (rt)   (declare (type u32 rt)) (logior #xD51CC000 rt))
(defun a64-msr-vttbr-el2 (rt)  (declare (type u32 rt)) (logior #xD51C2100 rt))
(defun a64-msr-vtcr-el2 (rt)   (declare (type u32 rt)) (logior #xD51C2140 rt))
(defun a64-msr-spsr-el2 (rt)   (declare (type u32 rt)) (logior #xD51C4000 rt))
(defun a64-msr-elr-el2 (rt)    (declare (type u32 rt)) (logior #xD51C4020 rt))
(defun a64-mrs-esr-el2 (rt)    (declare (type u32 rt)) (logior #xD53C5200 rt))
(defun a64-msr-vbar-el1 (rt)   (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)   (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)    (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)   (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)  (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-tcr-el1 (rt)    (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)  (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-tlbi-vmalls12e1is+ #xD50C83DF)
(defconstant +insn-tlbi-vmalle1+      #xD508871F)
(defconstant +insn-dsb-ish+           #xD5033B9F)
(defconstant +insn-isb+               #xD5033FDF)
(defconstant +insn-eret+              #xD69F03E0)
(defconstant +insn-hvc-1+             #xD4000022)
(defconstant +insn-svc-1+             #xD4000021)
(defconstant +insn-svc-2+             #xD4000041)
(defconstant +insn-svc-3+             #xD4000061)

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

(defun patch-b-eq (at target)
  (declare (type u64 at target))
  (w32 at (a64-b-eq (ash (- target at) -2))))

(defun patch-b-ne (at target)
  (declare (type u64 at target))
  (w32 at (a64-b-ne (ash (- target at) -2))))

(defun emit-wait-eq (base-reg off want)
  "Spin until *(u32*)(base-reg + off) == want using x22."
  (declare (type u32 base-reg off want))
  (let ((lbl *emit-pc*))
    (emit (a64-ldrw 22 base-reg off))
    (emit (a64-cmpw-imm 22 want))
    (emit (a64-b-ne (ash (- lbl *emit-pc*) -2)))))

(defun clear-table (base)
  (declare (type u64 base))
  (dotimes (i 256)
    (declare (type u32 i))
    (w64 (+ base (* i 8)) 0)))

(defun build-s2-vm-tables (l1 l2 l3 host-pa)
  (declare (type u64 l1 l2 l3 host-pa))
  (clear-table l1)
  (clear-table l2)
  (clear-table l3)
  ;; L1[1] -> shared GICv2 device table; L1[2] -> VM RAM L2 -> L3
  (w64 (+ l1 (* 1 8)) (logior +s2-l2-dev+ +pte-table+))
  (w64 (+ l1 (* 2 8)) (logior l2 +pte-table+))
  (w64 (+ l2 (* 0 8)) (logior l3 +pte-table+))
  ;; Identity-map guest RAM & Stage-1 page tables (#x80010000..#x80024FFF)
  (loop for pg from #x10 to #x24 do
    (w64 (+ l3 (* pg 8)) (logior #x80000000 (ash pg 12) +s2-rw+)))
  ;; Remap shared guest IPA #x80030000 -> VM-specific host PA
  (w64 (+ l3 (* #x30 8)) (logior host-pa +s2-rw+)))

(defun build-tables ()
  (clear-table +s1-l1+)
  (clear-table +s1-l2-dev+)
  (clear-table +s1-l3-dev+)
  (clear-table +s1-l2-ram+)
  (clear-table +s1-l3-ram+)
  (clear-table +s2-l2-dev+)
  (clear-table +s2-l3-dev+)

  ;; Stage-1: L1[1] -> GICv2 device L2[#x80] -> L3[#x41/#x42]
  (w64 (+ +s1-l1+ (* 1 8)) (logior +s1-l2-dev+ +pte-table+))
  (w64 (+ +s1-l2-dev+ (* #x80 8)) (logior +s1-l3-dev+ +pte-table+))
  (w64 (+ +s1-l3-dev+ (* #x41 8)) (logior +gicd+ +s1-priv-dev+))
  (w64 (+ +s1-l3-dev+ (* #x42 8)) (logior +gicc+ +s1-priv-dev+))

  ;; Stage-1: L1[2] -> RAM L2[0] -> L3
  (w64 (+ +s1-l1+ (* 2 8)) (logior +s1-l2-ram+ +pte-table+))
  (w64 (+ +s1-l2-ram+ (* 0 8)) (logior +s1-l3-ram+ +pte-table+))
  (w64 (+ +s1-l3-ram+ (* #x10 8)) (logior +shared-pa+ +s1-el0-rw+))
  (w64 (+ +s1-l3-ram+ (* #x11 8)) (logior +el1-c0-boot+ +s1-priv-rw+))
  (w64 (+ +s1-l3-ram+ (* #x12 8)) (logior +vbar-el1-pa+ +s1-priv-rw+))
  (w64 (+ +s1-l3-ram+ (* #x13 8)) (logior +el1-svc-pa+ +s1-priv-rw+))
  (w64 (+ +s1-l3-ram+ (* #x14 8)) (logior #x80014000 +s1-priv-rw+))
  (w64 (+ +s1-l3-ram+ (* #x15 8)) (logior +el0-c0-code+ +s1-el0-rw+))
  (w64 (+ +s1-l3-ram+ (* #x16 8)) (logior +el0-c0-stk+ +s1-el0-rw+))
  ;; Both cores map the EXACT SAME VA #x80030000 -> IPA #x80030000 (EL0 RW)
  (w64 (+ +s1-l3-ram+ (* #x30 8)) (logior +ipa-iso+ +s1-el0-rw+))

  ;; Shared Stage-2 device L2[#x80] -> L3[#x41/#x42] for GICv2 MMIO
  (w64 (+ +s2-l2-dev+ (* #x80 8)) (logior +s2-l3-dev+ +pte-table+))
  (w64 (+ +s2-l3-dev+ (* #x41 8)) (logior +gicd+ +s2-dev-rw+))
  (w64 (+ +s2-l3-dev+ (* #x42 8)) (logior +gicc+ +s2-dev-rw+))

  ;; Three distinct Stage-2 tables for VMID 1, VMID 2, VMID 3
  (build-s2-vm-tables +s2-vm1-l1+ +s2-vm1-l2+ +s2-vm1-l3+ +pa-vm1-host+)
  (build-s2-vm-tables +s2-vm2-l1+ +s2-vm2-l2+ +s2-vm2-l3+ +pa-vm2-host+)
  (build-s2-vm-tables +s2-vm3-l1+ +s2-vm3-l2+ +s2-vm3-l3+ +pa-vm3-host+))

(defun emit-el3-core (entry-pa el2-entry-pa is-core0)
  (declare (type u64 entry-pa el2-entry-pa) (type boolean is-core0))
  (emit-at entry-pa)
  (emit-imm32 0 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 0))
  (emit-imm32 0 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 0))
  ;; Configure banked GICv2 Group 1 so NS EL1h can enable/send SGIs
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))           ; GICD_IGROUPR0 = 0xFFFFFFFF
  (when is-core0
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000)))        ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))           ; GICC_PMR = 0xFF
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))           ; GICC_CTLR = EnableGrp0 | EnableGrp1
  (emit +insn-isb+)
  ;; Drop to NS EL2h
  (emit-imm32 0 +spsr-el2h-unmk+)
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 el2-entry-pa)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-eret+))

(defun emit-el2-core (entry-pa sp-pa vttbr-val el2-off el1-entry-pa)
  (declare (type u64 entry-pa sp-pa vttbr-val el1-entry-pa) (type u32 el2-off))
  (emit-at entry-pa)
  (emit-imm32 0 sp-pa)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-el2-pa+)
  (emit (a64-msr-vbar-el2 0))
  ;; Record EL2 CurrentEL (= 8)
  (emit-imm32 1 +shared-pa+)
  (emit (a64-mrs-currentel 0))
  (emit (a64-strw 0 1 el2-off))
  ;; Configure per-core Stage-2 MMU with distinct VMID & table
  (emit-imm64 0 +vtcr-el2-4k+)
  (emit (a64-msr-vtcr-el2 0))
  (emit-imm64 0 vttbr-val)
  (emit (a64-msr-vttbr-el2 0))
  (emit-imm32 0 +hcr-el2-rw-vm+)
  (emit (a64-msr-hcr-el2 0))
  (emit +insn-dsb-ish+)
  (emit +insn-tlbi-vmalls12e1is+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  ;; Drop to NS EL1h
  (emit-imm32 0 +spsr-el1h-unmk+)
  (emit (a64-msr-spsr-el2 0))
  (emit-imm32 0 el1-entry-pa)
  (emit (a64-msr-elr-el2 0))
  (emit +insn-eret+))

(defun emit-el2-vectors-and-handler ()
  (let ((vec-addr (+ +vbar-el2-pa+ #x400))
        br-bad lbl-fault)
    (emit-at vec-addr)
    (emit (a64-b (ash (- +el2-sync-pa+ vec-addr) -2)))
    ;; EL2 sync handler (uses x10..x12): HVC #1 switches Core 0 VMID 1 -> 3
    (emit-at +el2-sync-pa+)
    (emit-imm32 10 +shared-pa+)
    (emit (a64-mrs-esr-el2 11))
    (emit (a64-lsrw-26 12 11))
    (emit (a64-cmpw-imm 12 #x16))       ; EC = HVC from AArch64
    (setq br-bad *emit-pc*) (emit 0)
    (emit-imm64 11 +vttbr-vm3+)
    (emit (a64-msr-vttbr-el2 11))
    (emit +insn-dsb-ish+)
    (emit +insn-tlbi-vmalls12e1is+)
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit-imm32 11 1)
    (emit (a64-strw 11 10 +off-c0-vttbr-sw+))
    (emit +insn-dsb-ish+)
    (emit +insn-eret+)
    (setq lbl-fault *emit-pc*)
    (emit (a64-ldrw 12 10 +off-el2-fcnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 10 +off-el2-fcnt+))
    (emit (a64-strw 11 10 +off-el2-esr+))
    (emit +insn-dsb-ish+)
    (emit (a64-b 0))
    (patch-b-ne br-bad lbl-fault)))

(defun emit-el1-core (entry-pa sp-pa el1-off el0-stk-top el0-entry-pa)
  (declare (type u64 entry-pa sp-pa el0-stk-top el0-entry-pa) (type u32 el1-off))
  (emit-at entry-pa)
  (emit-imm32 0 sp-pa)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-el1-pa+)
  (emit (a64-msr-vbar-el1 0))
  ;; Enable banked SGI #1 and SGI #2 in GICD_ISENABLER0
  (emit-imm32 1 +gicd+)
  (emit-imm32 0 (logior (ash 1 +sgi-1+) (ash 1 +sgi-2+)))
  (emit (a64-strw 0 1 #x100))
  ;; Record EL1 CurrentEL (= 4)
  (emit-imm32 1 +shared-pa+)
  (emit (a64-mrs-currentel 0))
  (emit (a64-strw 0 1 el1-off))
  ;; Enable identical Stage-1 MMU (4 KiB, TTBR0_EL1)
  (emit-imm64 0 +mair-el1-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-el1-4k+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm32 0 +s1-l1+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit +insn-dsb-ish+)
  (emit +insn-tlbi-vmalle1+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  ;; Drop to NS EL0t with IRQ unmasked
  (emit-imm32 0 el0-stk-top)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 +spsr-el0t-unmk+)
  (emit (a64-msr-spsr-el1 0))
  (emit-imm32 0 el0-entry-pa)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-eret+))

(defun emit-el1-vectors-and-handlers ()
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (cond ((= slot 8)                   ; +0x400: Lower-EL AArch64 Sync (SVC)
           (emit (a64-b (ash (- +el1-svc-pa+ *emit-pc*) -2))))
          ((or (= slot 5) (= slot 9))   ; +0x280 / +0x480: IRQ
           (emit (a64-b (ash (- +el1-irq-pa+ *emit-pc*) -2))))
          (t
           (emit-imm32 10 +shared-pa+)
           (emit (a64-ldrw 11 10 +off-el1-fcnt+))
           (emit (a64-addw-imm 11 11 1))
           (emit (a64-strw 11 10 +off-el1-fcnt+))
           (emit (a64-mrs-esr-el1 11))
           (emit (a64-strw 11 10 +off-el1-esr+))
           (emit +insn-dsb-ish+)
           (emit (a64-b 0)))))

  ;; EL1 SVC handler (uses x10..x14)
  (let (br-bad br-svc1 br-svc2 br-svc3 lbl-fault lbl-svc1 lbl-svc2 lbl-svc3)
    (emit-at +el1-svc-pa+)
    (emit-imm32 10 +shared-pa+)
    (emit-imm32 14 +gicd+)
    (emit (a64-mrs-esr-el1 11))
    (emit (a64-lsrw-26 12 11))
    (emit (a64-cmpw-imm 12 #x15))       ; EC = SVC from AArch64
    (setq br-bad *emit-pc*) (emit 0)
    (emit (a64-andw-ffff 12 11))
    (emit (a64-cmpw-imm 12 1))
    (setq br-svc1 *emit-pc*) (emit 0)
    (emit (a64-cmpw-imm 12 2))
    (setq br-svc2 *emit-pc*) (emit 0)
    (emit (a64-cmpw-imm 12 3))
    (setq br-svc3 *emit-pc*) (emit 0)
    ;; Unexpected sync exception
    (setq lbl-fault *emit-pc*)
    (emit (a64-ldrw 12 10 +off-el1-fcnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 10 +off-el1-fcnt+))
    (emit (a64-strw 11 10 +off-el1-esr+))
    (emit +insn-dsb-ish+)
    (emit (a64-b 0))
    ;; SVC #1 (Core 0): trap to EL2 for live VMID 1 -> 3 switch
    (setq lbl-svc1 *emit-pc*)
    (emit +insn-hvc-1+)
    (emit +insn-isb+)
    (emit +insn-eret+)
    ;; SVC #2 (Core 0): send GICv2 SGI #1 to Core 1
    (setq lbl-svc2 *emit-pc*)
    (emit-imm32 13 (logior (ash 2 16) +sgi-1+))
    (emit (a64-strw 13 14 #xF00))       ; GICD_SGIR
    (emit +insn-dsb-ish+)
    (emit +insn-eret+)
    ;; SVC #3 (Core 1): send GICv2 SGI #2 back to Core 0
    (setq lbl-svc3 *emit-pc*)
    (emit-imm32 13 (logior (ash 1 16) +sgi-2+))
    (emit (a64-strw 13 14 #xF00))       ; GICD_SGIR
    (emit +insn-dsb-ish+)
    (emit +insn-eret+)
    (patch-b-ne br-bad lbl-fault)
    (patch-b-eq br-svc1 lbl-svc1)
    (patch-b-eq br-svc2 lbl-svc2)
    (patch-b-eq br-svc3 lbl-svc3))

  ;; EL1 IRQ handler (uses x10..x14)
  (let (br-spur br-sgi1 br-sgi2 br-eoir1 br-eoir2 lbl-sgi1 lbl-sgi2 lbl-eoir lbl-done)
    (emit-at +el1-irq-pa+)
    (emit-imm32 10 +gicc+)
    (emit-imm32 14 +shared-pa+)
    (emit (a64-ldrw 11 10 #x00C))       ; GICC_IAR
    (emit (a64-cmpw-imm 11 1023))       ; spurious check
    (setq br-spur *emit-pc*) (emit 0)
    (emit (a64-andw-3ff 12 11))
    (emit (a64-cmpw-imm 12 +sgi-1+))
    (setq br-sgi1 *emit-pc*) (emit 0)
    (emit (a64-cmpw-imm 12 +sgi-2+))
    (setq br-sgi2 *emit-pc*) (emit 0)
    (setq br-eoir1 *emit-pc*) (emit 0)
    ;; SGI #1 on Core 1
    (setq lbl-sgi1 *emit-pc*)
    (emit (a64-strw 11 14 +off-c1-sgi1-iar+))
    (emit (a64-ldrw 13 14 +off-c1-sgi1+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 14 +off-c1-sgi1+))
    (setq br-eoir2 *emit-pc*) (emit 0)
    ;; SGI #2 on Core 0
    (setq lbl-sgi2 *emit-pc*)
    (emit (a64-strw 11 14 +off-c0-sgi2-iar+))
    (emit (a64-ldrw 13 14 +off-c0-sgi2+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 14 +off-c0-sgi2+))
    ;; EOIR & return
    (setq lbl-eoir *emit-pc*)
    (emit (a64-strw 11 10 #x010))       ; GICC_EOIR
    (emit +insn-dsb-ish+)
    (setq lbl-done *emit-pc*)
    (emit +insn-eret+)
    (patch-b-eq br-spur lbl-done)
    (patch-b-eq br-sgi1 lbl-sgi1)
    (patch-b-eq br-sgi2 lbl-sgi2)
    (patch-b-eq br-eoir1 lbl-eoir)
    (patch-b-eq br-eoir2 lbl-eoir)))

(defun emit-el0-c0 ()
  ;; Uses only x19..x22 (never MRS CurrentEL at EL0)
  (emit-at +el0-c0-code+)
  (emit-imm32 19 +shared-pa+)
  (emit-imm32 21 +ipa-iso+)
  ;; Phase 1: write VMID=1 value to shared VA/IPA #x80030000 (-> Host PA #x80050000)
  (emit-imm32 20 +val-vm1+)
  (emit (a64-strw 20 21 0))
  (emit +insn-dsb-ish+)
  (emit-imm32 20 1)
  (emit (a64-strw 20 19 +off-c0-p1-rdy+))
  (emit +insn-dsb-ish+)
  (emit-wait-eq 19 +off-c1-p1-rdy+ 1)
  ;; Read back our own isolated VMID=1 value
  (emit (a64-ldrw 20 21 0))
  (emit (a64-strw 20 19 +off-c0-vm1-rd+))
  ;; Phase 2: live VMID switch 1 -> 3 + TLBI VMALLS12E1IS via SVC #1 -> HVC #1
  (emit +insn-svc-1+)
  (emit-imm32 20 +val-vm3+)
  (emit (a64-strw 20 21 0))
  (emit (a64-ldrw 20 21 0))
  (emit (a64-strw 20 19 +off-c0-vm3-rd+))
  ;; Phase 3: send SGI #1 to Core 1 via SVC #2, wait for SGI #2 reply
  (emit +insn-svc-2+)
  (emit-wait-eq 19 +off-c0-sgi2+ 1)
  (emit-imm32 20 +done-c0+)
  (emit (a64-strw 20 19 +off-c0-done+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun emit-el0-c1 ()
  ;; Uses only x19..x22 (never MRS CurrentEL at EL0)
  (emit-at +el0-c1-code+)
  (emit-imm32 19 +shared-pa+)
  (emit-imm32 21 +ipa-iso+)
  ;; Phase 1: write VMID=2 value to exact same VA/IPA #x80030000 (-> Host PA #x80060000)
  (emit-imm32 20 +val-vm2+)
  (emit (a64-strw 20 21 0))
  (emit +insn-dsb-ish+)
  (emit-imm32 20 1)
  (emit (a64-strw 20 19 +off-c1-p1-rdy+))
  (emit +insn-dsb-ish+)
  (emit-wait-eq 19 +off-c0-p1-rdy+ 1)
  ;; Read back our own isolated VMID=2 value
  (emit (a64-ldrw 20 21 0))
  (emit (a64-strw 20 19 +off-c1-vm2-rd+))
  ;; Phase 3: wait for SGI #1 from Core 0, re-read VA #x80030000, reply with SGI #2
  (emit-wait-eq 19 +off-c1-sgi1+ 1)
  (emit (a64-ldrw 20 21 0))
  (emit (a64-strw 20 19 +off-c1-after-rd+))
  (emit +insn-svc-3+)
  (emit-imm32 20 +done-c1+)
  (emit (a64-strw 20 19 +off-c1-done+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun test-horizon-smp-stage2-vmid ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (w32 +ipa-iso+ 0)
  (w32 +pa-vm1-host+ 0)
  (w32 +pa-vm2-host+ 0)
  (w32 +pa-vm3-host+ 0)
  (build-tables)
  (emit-el3-core +tzram-c0+ +el2-c0-entry+ t)
  (emit-el3-core +tzram-c1+ +el2-c1-entry+ nil)
  (emit-el2-core +el2-c0-entry+ +sp-el2-c0+ +vttbr-vm1+ +off-c0-el2-cur+ +el1-c0-boot+)
  (emit-el2-core +el2-c1-entry+ +sp-el2-c1+ +vttbr-vm2+ +off-c1-el2-cur+ +el1-c1-boot+)
  (emit-el2-vectors-and-handler)
  (emit-el1-core +el1-c0-boot+ +sp-el1-c0+ +off-c0-el1-cur+ +el0-c0-stk-top+ +el0-c0-code+)
  (emit-el1-core +el1-c1-boot+ +sp-el1-c1+ +off-c1-el1-cur+ +el0-c1-stk-top+ +el0-c1-code+)
  (emit-el1-vectors-and-handlers)
  (emit-el0-c0)
  (emit-el0-c1)

  ;; Power on Core 0 at +tzram-c0+ (Secure EL3: CRAIL=0, C0NC=15, CE0=14)
  (w32 (+ +pmc-base+ #x30) (logior #x100 0))
  (w32 (+ +pmc-base+ #x30) (logior #x100 15))
  (w32 (+ +pmc-base+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Let Core 0 finish EL3 setup, then release Core 1 at +tzram-c1+ (CE1 = part 9)
  (dotimes (i 60)
    (declare (type u32 i))
    (ccplex-step))
  (w32 (+ +sb+ #x230) +tzram-c1+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +pmc-base+ #x30) (logior #x100 9))
  (w32 (+ +car+ #x454) (logior 2 (ash 1 17) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 6000)
                     (or (/= (r32 (+ +shared-pa+ +off-c0-done+)) +done-c0+)
                         (/= (r32 (+ +shared-pa+ +off-c1-done+)) +done-c1+)))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  (check "both cores completed EL2/EL1/EL0 execution"
         (list (r32 (+ +shared-pa+ +off-c0-el2-cur+))
               (r32 (+ +shared-pa+ +off-c1-el2-cur+))
               (r32 (+ +shared-pa+ +off-c0-el1-cur+))
               (r32 (+ +shared-pa+ +off-c1-el1-cur+))
               (r32 (+ +shared-pa+ +off-c0-done+))
               (r32 (+ +shared-pa+ +off-c1-done+)))
         (list 8 8 4 4 +done-c0+ +done-c1+))
  (check "dual-core Stage-2 VMID isolation on identical VA/IPA (guest IPA stays 0)"
         (list (r32 (+ +shared-pa+ +off-c0-vm1-rd+))
               (r32 (+ +shared-pa+ +off-c1-vm2-rd+))
               (r32 +pa-vm1-host+)
               (r32 +pa-vm2-host+)
               (r32 +ipa-iso+))
         (list +val-vm1+ +val-vm2+ +val-vm1+ +val-vm2+ 0))
  (check "Core 0 live VMID switch 1->3 + TLBI VMALLS12E1IS isolates VM3 & preserves VM1/VM2"
         (list (r32 (+ +shared-pa+ +off-c0-vttbr-sw+))
               (r32 (+ +shared-pa+ +off-c0-vm3-rd+))
               (r32 +pa-vm3-host+)
               (r32 (+ +shared-pa+ +off-c1-after-rd+)))
         (list 1 +val-vm3+ +val-vm3+ +val-vm2+))
  (check "bidirectional GICv2 SGI IPI (SGI #1 -> Core 1, SGI #2 -> Core 0)"
         (list (r32 (+ +shared-pa+ +off-c1-sgi1+))
               (logand (r32 (+ +shared-pa+ +off-c1-sgi1-iar+)) #x3FF)
               (r32 (+ +shared-pa+ +off-c0-sgi2+))
               (logand (r32 (+ +shared-pa+ +off-c0-sgi2-iar+)) #x3FF))
         (list 1 +sgi-1+ 1 +sgi-2+))
  (check "zero unexpected EL2 and EL1 faults"
         (list (r32 (+ +shared-pa+ +off-el2-fcnt+))
               (r32 (+ +shared-pa+ +off-el2-esr+))
               (r32 (+ +shared-pa+ +off-el1-fcnt+))
               (r32 (+ +shared-pa+ +off-el1-esr+)))
         '(0 0 0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-smp-stage2-vmid)
(format t "nx_ccplex_horizon_smp_stage2_vmid: all passed~%")
