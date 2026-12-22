;;;; ccplex_horizon_4core_stage2_vmid_milestone.lisp - Slice 180 (Grand Milestone):
;;;;   4-Core SMP Virtualized Horizon Milestone:
;;;;   - All 4 CCPLEX cores (0..3) boot Secure EL3 -> NS EL2h -> NS EL1h -> NS EL0t
;;;;     with distinct TZRAM EL3 reset vectors (+tzram-c0+..+tzram-c3+).
;;;;   - NS EL2h: 4 distinct Stage-2 page tables & VMIDs (VMID=1..4) mapping the
;;;;     EXACT SAME guest IPA #x80030000 to 4 distinct Host PAs:
;;;;       * Core 0: VMID=1 -> Host PA #x80050000
;;;;       * Core 1: VMID=2 -> Host PA #x80060000
;;;;       * Core 2: VMID=3 -> Host PA #x80070000
;;;;       * Core 3: VMID=4 -> Host PA #x80080000
;;;;     while sharing a single common Stage-2 mailbox/barrier page (+shared-pa+).
;;;;   - Core 0 also verifies CNTVOFF_EL2 subtraction and CNTHP_EL2 PPI 26 IRQ
;;;;     delivery in EL2h (with HCR_EL2.IMO=1, SYSCTR0_CNTCR=1, and host
;;;;     (sys.nx.soc::soc-advance 1) in the step loop), then clears IMO and enables
;;;;     Stage-2 (HCR_EL2=RW|VM) before dropping to NS EL1h.
;;;;   - NS EL1h: all 4 cores enable identical 4 KiB Stage-1 MMUs
;;;;     (VA #x80030000 -> IPA #x80030000, plus GICv2 MMIO), enable SGI #1 in
;;;;     banked GICD_ISENABLER0, and ERET to NS EL0t with IRQ unmasked.
;;;;   - NS EL0t (never executes MRS CurrentEL at EL0):
;;;;     1. Each core writes its per-VMID marker (#xC0180001..#xC0180004) to the
;;;;        exact same VA #x80030000 and reads it back.
;;;;     2. All 4 cores increment a shared LDAXR/STLXR atomic counter (0 -> 4).
;;;;     3. Each core computes CRC32CX over its 64-bit VMID marker and stores it.
;;;;     4. After a 4-core barrier on the atomic counter, Core 0 broadcasts
;;;;        GICv2 SGI #1 (TargetListFilter=1, all-except-self) via SVC #1;
;;;;        Cores 1..3 receive SGI #1, re-read VA #x80030000 to verify isolation,
;;;;        and all 4 cores park cleanly.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun wrap64 (x)
  (logand x #xFFFFFFFFFFFFFFFF))

(defun crc32c-u64 (val)
  "Reference AArch64 CRC32CX (Castagnoli poly #x82F63B78, seed 0, no pre/post invert)."
  (let ((crc 0))
    (dotimes (i 8)
      (setq crc (logxor crc (logand (ash val (* -8 i)) #xFF)))
      (dotimes (b 8)
        (if (/= (logand crc 1) 0)
            (setq crc (logxor (ash crc -1) #x82F63B78))
            (setq crc (ash crc -1)))))
    (logand crc #xFFFFFFFF)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C000)
(defconstant +pmc-base+        #x7000E400)
(defconstant +sysctr0-cntcr+   #x700F0000)
(defconstant +gicd+            #x50041000)
(defconstant +gicc+            #x50042000)

;; TZRAM boot entries (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +tzram-c1+        #x7C010200)
(defconstant +tzram-c2+        #x7C010400)
(defconstant +tzram-c3+        #x7C010600)

;; EL2 pages (identity PA, MMU off in EL2)
(defconstant +el2-c0-entry+    #x80001000)
(defconstant +el2-c1-entry+    #x80001200)
(defconstant +el2-c2-entry+    #x80001400)
(defconstant +el2-c3-entry+    #x80001600)
(defconstant +vbar-el2-pa+     #x80002000)
(defconstant +sp-el2-c0+       #x80004400)
(defconstant +sp-el2-c1+       #x80004800)
(defconstant +sp-el2-c2+       #x80004C00)
(defconstant +sp-el2-c3+       #x80005000)

;; Guest pages (VA == IPA in Stage-1; identity IPA == Host PA except +ipa-iso+)
(defconstant +shared-pa+       #x80010000)
(defconstant +el1-c0-boot+     #x80011000)
(defconstant +el1-c1-boot+     #x80011200)
(defconstant +el1-c2-boot+     #x80011400)
(defconstant +el1-c3-boot+     #x80011600)
(defconstant +vbar-el1-pa+     #x80012000)
(defconstant +el1-svc-pa+      #x80013000)
(defconstant +el1-irq-pa+      #x80013400)
(defconstant +el1-stk-page+    #x80014000)
(defconstant +sp-el1-c0+       #x80014400)
(defconstant +sp-el1-c1+       #x80014800)
(defconstant +sp-el1-c2+       #x80014C00)
(defconstant +sp-el1-c3+       #x80015000)
(defconstant +el0-code-pa+     #x80015000)
(defconstant +el0-stk-page+    #x80016000)
(defconstant +sp-el0-c0+       #x80016400)
(defconstant +sp-el0-c1+       #x80016800)
(defconstant +sp-el0-c2+       #x80016C00)
(defconstant +sp-el0-c3+       #x80017000)

;; Stage-1 page tables (4 KiB granule, T0SZ=25 -> 39-bit VA, start level L1)
(defconstant +s1-l1+           #x80020000)
(defconstant +s1-l2-dev+       #x80021000)
(defconstant +s1-l3-dev+       #x80022000)
(defconstant +s1-l2-ram+       #x80023000)
(defconstant +s1-l3-ram+       #x80024000)

;; Shared guest IPA & 4 distinct per-VMID Host PAs
(defconstant +ipa-iso+         #x80030000)
(defconstant +pa-vm1-host+     #x80050000)
(defconstant +pa-vm2-host+     #x80060000)
(defconstant +pa-vm3-host+     #x80070000)
(defconstant +pa-vm4-host+     #x80080000)

;; Distinct Stage-2 page tables for VMID 1..4
(defconstant +s2-vm1-l1+       #x80200000)
(defconstant +s2-vm1-l2+       #x80201000)
(defconstant +s2-vm1-l3+       #x80202000)
(defconstant +s2-vm2-l1+       #x80210000)
(defconstant +s2-vm2-l2+       #x80211000)
(defconstant +s2-vm2-l3+       #x80212000)
(defconstant +s2-vm3-l1+       #x80220000)
(defconstant +s2-vm3-l2+       #x80221000)
(defconstant +s2-vm3-l3+       #x80222000)
(defconstant +s2-vm4-l1+       #x80240000)
(defconstant +s2-vm4-l2+       #x80241000)
(defconstant +s2-vm4-l3+       #x80242000)
;; Shared Stage-2 L2/L3 tables mapping GICv2 MMIO (#x50041000/#x50042000)
(defconstant +s2-l2-dev+       #x80230000)
(defconstant +s2-l3-dev+       #x80231000)

;; VTTBR_EL2 values: VMID in bits [55:48] | BADDR
(defconstant +vttbr-vm1+       #x0001000080200000)
(defconstant +vttbr-vm2+       #x0002000080210000)
(defconstant +vttbr-vm3+       #x0003000080220000)
(defconstant +vttbr-vm4+       #x0004000080240000)

;; Descriptor attributes (4 KiB granule)
(defconstant +pte-table+       #x003)
(defconstant +s1-priv-rw+      #x703)
(defconstant +s1-priv-dev+     #x707)
(defconstant +s1-el0-rw+       #x743)
(defconstant +s2-rw+           #x7FF)
(defconstant +s2-dev-rw+       #x7C3)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +cntvoff-val+     #x0000000000001000)
(defconstant +scr-el3-ns+      #x00000501)         ; RW | HCE | NS
(defconstant +hcr-el2-rw+      #x80000000)         ; RW=1
(defconstant +hcr-el2-rw-imo+  #x80000010)         ; RW=1 | IMO=1 (for CNTHP PPI 26)
(defconstant +hcr-el2-rw-vm+   #x80000001)         ; RW=1 | VM=1 (Stage-2 on, IMO=0)
(defconstant +vtcr-el2-4k+     #x0000000000043059) ; PS=4, TG0=0(4K), SH0=3, SL0=1(L1), T0SZ=25
(defconstant +tcr-el1-4k+      #x0000000400800019) ; IPS=4, EPD1=1, TG0=0(4K), T0SZ=25
(defconstant +mair-el1-val+    #x00000000000000FF)
(defconstant +sctlr-on+        #x00001005)         ; M=1 | C=1 | I=1
(defconstant +spsr-el2h-unmk+  #x00000009)         ; EL2h, DAIF clear
(defconstant +spsr-el1h-unmk+  #x00000005)         ; EL1h, DAIF clear
(defconstant +spsr-el0t-unmk+  #x00000000)         ; EL0t, DAIF clear

;; GICv2 SGI & PPI
(defconstant +sgi-bcast+       1)
(defconstant +ppi-cnthp+       26)

;; Per-VMID markers & completion sentinels
(defconstant +val-vm1+         #xC0180001)
(defconstant +val-vm2+         #xC0180002)
(defconstant +val-vm3+         #xC0180003)
(defconstant +val-vm4+         #xC0180004)
(defconstant +done-base+       #xD1800000)

;; Shared RAM mailbox offsets (all within +shared-pa+ page)
(defconstant +off-el2-cur-base+   #x00) ; 4 x u32 (#x00..#x0F)
(defconstant +off-el1-cur-base+   #x10) ; 4 x u32 (#x10..#x1F)
(defconstant +off-vm-rd-base+     #x20) ; 4 x u32 (#x20..#x2F)
(defconstant +off-vm-after-base+  #x30) ; 4 x u32 (#x30..#x3F)
(defconstant +off-crc-base+       #x40) ; 4 x u32 (#x40..#x4F)
(defconstant +off-sgi-cnt-base+   #x50) ; 4 x u32 (#x50..#x5F)
(defconstant +off-sgi-iar-base+   #x60) ; 4 x u32 (#x60..#x6F)
(defconstant +off-done-base+      #x70) ; 4 x u32 (#x70..#x7F)
(defconstant +off-atomic-cnt+     #x80) ; u32 (shared LDAXR/STLXR counter 0->4)
(defconstant +off-cntvoff-rd+     #x88) ; u64
(defconstant +off-cntpct-1+       #x90) ; u64
(defconstant +off-cntvct-el2+     #x98) ; u64
(defconstant +off-cntpct-2+       #xA0) ; u64
(defconstant +off-hp-irq-cnt+     #xA8) ; u32
(defconstant +off-hp-intid+       #xAC) ; u32
(defconstant +off-hp-ctl+         #xB0) ; u32
(defconstant +off-el2-fcnt+       #xB4) ; u32
(defconstant +off-el2-esr+        #xB8) ; u32
(defconstant +off-el1-fcnt+       #xBC) ; u32
(defconstant +off-el1-esr+        #xC0) ; u32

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
(defun a64-addx-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-addx-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmpw-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-lsrw-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
(defun a64-lslw-2 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531E7400 (ash rn 5) rd))
(defun a64-andw-3 (rd rn)
  (declare (type u32 rd rn))
  (logior #x12000400 (ash rn 5) rd))
(defun a64-andw-ffff (rd rn)
  (declare (type u32 rd rn))
  (logior #x12003C00 (ash rn 5) rd))
(defun a64-andw-3ff (rd rn)
  (declare (type u32 rd rn))
  (logior #x12002400 (ash rn 5) rd))
(defun a64-cbnz (rt off-words)
  (declare (type u32 rt) (type integer off-words))
  (logior #x35000000 (ash (logand off-words #x7FFFF) 5) rt))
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
(defun a64-strx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)
  (declare (type u32 rt rn))
  (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)
  (declare (type u32 rs rt rn))
  (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-crc32cx (wd wn xm)
  (declare (type u32 wd wn xm))
  (logior #x9AC05C00 (ash xm 16) (ash wn 5) wd))

;; System register encoders
(defun a64-mrs-mpidr-el1 (rt)       (declare (type u32 rt)) (logior #xD53800A0 rt))
(defun a64-mrs-currentel (rt)       (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-cntfrq-el0 (rt)      (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-mrs-cntpct-el0 (rt)      (declare (type u32 rt)) (logior #xD53BE020 rt))
(defun a64-mrs-cntvct-el0 (rt)      (declare (type u32 rt)) (logior #xD53BE040 rt))
(defun a64-msr-cntvoff-el2 (rt)     (declare (type u32 rt)) (logior #xD51CE060 rt))
(defun a64-mrs-cntvoff-el2 (rt)     (declare (type u32 rt)) (logior #xD53CE060 rt))
(defun a64-msr-cnthp-tval-el2 (rt)  (declare (type u32 rt)) (logior #xD51CE200 rt))
(defun a64-msr-cnthp-ctl-el2 (rt)   (declare (type u32 rt)) (logior #xD51CE220 rt))
(defun a64-mrs-cnthp-ctl-el2 (rt)   (declare (type u32 rt)) (logior #xD53CE220 rt))
(defun a64-msr-sp-el0 (rt)          (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-scr-el3 (rt)         (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)        (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)         (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-hcr-el2 (rt)         (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-vbar-el2 (rt)        (declare (type u32 rt)) (logior #xD51CC000 rt))
(defun a64-msr-vttbr-el2 (rt)       (declare (type u32 rt)) (logior #xD51C2100 rt))
(defun a64-msr-vtcr-el2 (rt)        (declare (type u32 rt)) (logior #xD51C2140 rt))
(defun a64-msr-spsr-el2 (rt)        (declare (type u32 rt)) (logior #xD51C4000 rt))
(defun a64-msr-elr-el2 (rt)         (declare (type u32 rt)) (logior #xD51C4020 rt))
(defun a64-mrs-esr-el2 (rt)         (declare (type u32 rt)) (logior #xD53C5200 rt))
(defun a64-msr-vbar-el1 (rt)        (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)        (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)         (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)         (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)        (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)       (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-tcr-el1 (rt)         (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)       (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-tlbi-vmalls12e1is+ #xD50C83DF)
(defconstant +insn-tlbi-vmalle1+      #xD508871F)
(defconstant +insn-dsb-ish+           #xD5033B9F)
(defconstant +insn-isb+               #xD5033FDF)
(defconstant +insn-eret+              #xD69F03E0)
(defconstant +insn-svc-1+             #xD4000021)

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
  (dolist (hw '(1 2 3))
    (let ((chunk (logand (ash val (* -16 hw)) #xFFFF)))
      (when (/= chunk 0)
        (emit (a64-movk rd chunk hw))))))

(defun patch-b-eq (at target)
  (declare (type u64 at target))
  (w32 at (a64-b-eq (ash (- target at) -2))))

(defun patch-b-ne (at target)
  (declare (type u64 at target))
  (w32 at (a64-b-ne (ash (- target at) -2))))

(defun emit-wait-eq (base-reg off want)
  "Spin until *(u32*)(base-reg + off) == want using w22."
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
  (w64 (+ +s1-l3-ram+ (* #x14 8)) (logior +el1-stk-page+ +s1-priv-rw+))
  (w64 (+ +s1-l3-ram+ (* #x15 8)) (logior +el0-code-pa+ +s1-el0-rw+))
  (w64 (+ +s1-l3-ram+ (* #x16 8)) (logior +el0-stk-page+ +s1-el0-rw+))
  ;; All 4 cores map the EXACT SAME VA #x80030000 -> IPA #x80030000 (EL0 RW)
  (w64 (+ +s1-l3-ram+ (* #x30 8)) (logior +ipa-iso+ +s1-el0-rw+))

  ;; Shared Stage-2 device L2[#x80] -> L3[#x41/#x42] for GICv2 MMIO
  (w64 (+ +s2-l2-dev+ (* #x80 8)) (logior +s2-l3-dev+ +pte-table+))
  (w64 (+ +s2-l3-dev+ (* #x41 8)) (logior +gicd+ +s2-dev-rw+))
  (w64 (+ +s2-l3-dev+ (* #x42 8)) (logior +gicc+ +s2-dev-rw+))

  ;; Four distinct Stage-2 tables for VMID 1..4
  (build-s2-vm-tables +s2-vm1-l1+ +s2-vm1-l2+ +s2-vm1-l3+ +pa-vm1-host+)
  (build-s2-vm-tables +s2-vm2-l1+ +s2-vm2-l2+ +s2-vm2-l3+ +pa-vm2-host+)
  (build-s2-vm-tables +s2-vm3-l1+ +s2-vm3-l2+ +s2-vm3-l3+ +pa-vm3-host+)
  (build-s2-vm-tables +s2-vm4-l1+ +s2-vm4-l2+ +s2-vm4-l3+ +pa-vm4-host+))

(defun emit-el3-core (entry-pa el2-entry-pa is-core0)
  (declare (type u64 entry-pa el2-entry-pa) (type boolean is-core0))
  (emit-at entry-pa)
  (emit-imm32 0 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 0))
  (emit-imm32 0 (if is-core0 +hcr-el2-rw-imo+ +hcr-el2-rw+))
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 0))
  ;; Configure banked GICv2 Group 1 so NS EL2h (PPI 26) & NS EL1h (SGI #1) work
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))           ; GICD_IGROUPR0 = all Group 1
  (when is-core0
    (emit-imm32 9 (ash 1 +ppi-cnthp+))  ; Enable PPI 26 (CNTHP) on Core 0
    (emit (a64-strw 9 8 #x100))         ; GICD_ISENABLER0
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000)))        ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))           ; GICC_PMR = 0xFF
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))           ; GICC_CTLR = EnableGrp0 | EnableGrp1
  (emit +insn-isb+)
  ;; Drop to NS EL2h (DAIF unmasked)
  (emit-imm32 0 +spsr-el2h-unmk+)
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 el2-entry-pa)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-eret+))

(defun emit-el2-vectors ()
  ;; +0x200: unexpected EL2h Sync
  (emit-at (+ +vbar-el2-pa+ #x200))
  (emit-imm64 10 +shared-pa+)
  (emit (a64-ldrw 12 10 +off-el2-fcnt+))
  (emit (a64-addw-imm 12 12 1))
  (emit (a64-strw 12 10 +off-el2-fcnt+))
  (emit (a64-mrs-esr-el2 11))
  (emit (a64-strw 11 10 +off-el2-esr+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0))

  ;; +0x280: EL2h IRQ (Core 0 CNTHP PPI 26)
  (emit-at (+ +vbar-el2-pa+ #x280))
  (emit-imm64 10 +shared-pa+)
  (emit-imm64 12 +gicc+)
  (emit (a64-ldrw 11 12 #x00C))         ; GICC_IAR
  (emit (a64-strw 11 10 +off-hp-intid+))
  (emit (a64-mrs-cnthp-ctl-el2 13))
  (emit (a64-strw 13 10 +off-hp-ctl+))
  (emit-imm32 13 2)                     ; disable & mask CNTHP
  (emit (a64-msr-cnthp-ctl-el2 13))
  (emit +insn-isb+)
  (emit (a64-strw 11 12 #x010))         ; GICC_EOIR
  (emit (a64-ldrw 13 10 +off-hp-irq-cnt+))
  (emit (a64-addw-imm 13 13 1))
  (emit (a64-strw 13 10 +off-hp-irq-cnt+))
  (emit +insn-dsb-ish+)
  (emit +insn-eret+)

  ;; +0x400: unexpected Lower-EL AArch64 Sync
  (emit-at (+ +vbar-el2-pa+ #x400))
  (emit-imm64 10 +shared-pa+)
  (emit (a64-ldrw 12 10 +off-el2-fcnt+))
  (emit (a64-addw-imm 12 12 1))
  (emit (a64-strw 12 10 +off-el2-fcnt+))
  (emit (a64-mrs-esr-el2 11))
  (emit (a64-strw 11 10 +off-el2-esr+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun emit-el2-core (entry-pa sp-pa vttbr-val core-id el1-entry-pa do-timer)
  (declare (type u64 entry-pa sp-pa vttbr-val el1-entry-pa)
           (type u32 core-id)
           (type boolean do-timer))
  (emit-at entry-pa)
  (emit-imm32 0 sp-pa)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-el2-pa+)
  (emit (a64-msr-vbar-el2 0))
  (emit +insn-isb+)
  ;; Record EL2 CurrentEL (= 8)
  (emit-imm32 10 +shared-pa+)
  (emit (a64-mrs-currentel 0))
  (emit (a64-strw 0 10 (+ +off-el2-cur-base+ (* core-id 4))))
  (when do-timer
    ;; Core 0: verify CNTVOFF_EL2 subtraction
    (emit-imm64 11 +cntvoff-val+)
    (emit (a64-msr-cntvoff-el2 11))
    (emit +insn-isb+)
    (emit (a64-mrs-cntvoff-el2 11))
    (emit (a64-strx 11 10 +off-cntvoff-rd+))
    (emit (a64-mrs-cntpct-el0 11))
    (emit (a64-mrs-cntvct-el0 12))
    (emit (a64-mrs-cntpct-el0 13))
    (emit (a64-strx 11 10 +off-cntpct-1+))
    (emit (a64-strx 12 10 +off-cntvct-el2+))
    (emit (a64-strx 13 10 +off-cntpct-2+))
    ;; Arm CNTHP_EL2 -> GICv2 PPI 26 and wait for EL2h IRQ
    (emit-imm32 11 4)
    (emit (a64-msr-cnthp-tval-el2 11))
    (emit-imm32 11 1)
    (emit (a64-msr-cnthp-ctl-el2 11))
    (emit +insn-isb+)
    (let ((lbl *emit-pc*))
      (emit (a64-ldrw 11 10 +off-hp-irq-cnt+))
      (emit (a64-cmpw-imm 11 1))
      (emit (a64-b-ne (ash (- lbl *emit-pc*) -2)))))
  ;; Configure per-core Stage-2 MMU with distinct VMID & table (clears IMO=0)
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

  ;; EL1 SVC handler (uses x10..x14): SVC #1 broadcasts SGI #1 (TargetListFilter=1)
  (let (br-bad br-svc1 lbl-fault lbl-svc1)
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
    (setq lbl-fault *emit-pc*)
    (emit (a64-ldrw 12 10 +off-el1-fcnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 10 +off-el1-fcnt+))
    (emit (a64-strw 11 10 +off-el1-esr+))
    (emit +insn-dsb-ish+)
    (emit (a64-b 0))
    (setq lbl-svc1 *emit-pc*)
    (emit-imm32 13 (logior (ash 1 24) +sgi-bcast+)) ; TargetListFilter=1 (all-except-self)
    (emit (a64-strw 13 14 #xF00))       ; GICD_SGIR
    (emit +insn-dsb-ish+)
    (emit +insn-eret+)
    (patch-b-ne br-bad lbl-fault)
    (patch-b-eq br-svc1 lbl-svc1))

  ;; EL1 IRQ handler (uses x10..x15): records SGI #1 per core via MPIDR_EL1
  (let (br-spur br-not1 lbl-eoir lbl-done)
    (emit-at +el1-irq-pa+)
    (emit-imm32 10 +gicc+)
    (emit-imm32 14 +shared-pa+)
    (emit (a64-ldrw 11 10 #x00C))       ; GICC_IAR
    (emit (a64-cmpw-imm 11 1023))       ; spurious check
    (setq br-spur *emit-pc*) (emit 0)
    (emit (a64-andw-3ff 12 11))
    (emit (a64-cmpw-imm 12 +sgi-bcast+))
    (setq br-not1 *emit-pc*) (emit 0)
    (emit (a64-mrs-mpidr-el1 12))
    (emit (a64-andw-3 12 12))
    (emit (a64-lslw-2 12 12))           ; byte offset = core_id * 4
    (emit (a64-addx-reg 13 14 12))
    (emit (a64-strw 11 13 +off-sgi-iar-base+))
    (emit (a64-ldrw 15 13 +off-sgi-cnt-base+))
    (emit (a64-addw-imm 15 15 1))
    (emit (a64-strw 15 13 +off-sgi-cnt-base+))
    (setq lbl-eoir *emit-pc*)
    (emit (a64-strw 11 10 #x010))       ; GICC_EOIR
    (emit +insn-dsb-ish+)
    (setq lbl-done *emit-pc*)
    (emit +insn-eret+)
    (patch-b-eq br-spur lbl-done)
    (patch-b-ne br-not1 lbl-eoir)))

(defun emit-el1-core (entry-pa sp-pa core-id marker el0-stk-top)
  (declare (type u64 entry-pa sp-pa el0-stk-top) (type u32 core-id marker))
  (emit-at entry-pa)
  (emit-imm32 0 sp-pa)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-el1-pa+)
  (emit (a64-msr-vbar-el1 0))
  ;; Enable banked SGI #1 in GICD_ISENABLER0
  (emit-imm32 1 +gicd+)
  (emit-imm32 0 (ash 1 +sgi-bcast+))
  (emit (a64-strw 0 1 #x100))
  ;; Record EL1 CurrentEL (= 4)
  (emit-imm32 1 +shared-pa+)
  (emit (a64-mrs-currentel 0))
  (emit (a64-strw 0 1 (+ +off-el1-cur-base+ (* core-id 4))))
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
  ;; Pass core_id in x19, per-VMID marker in x20; drop to NS EL0t (IRQ unmasked)
  (emit-imm32 19 core-id)
  (emit-imm32 20 marker)
  (emit-imm32 0 el0-stk-top)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 +spsr-el0t-unmk+)
  (emit (a64-msr-spsr-el1 0))
  (emit-imm32 0 +el0-code-pa+)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-eret+))

(defun emit-el0-shared ()
  ;; Shared EL0t code for all 4 cores; uses x19..x26 (never MRS CurrentEL at EL0)
  ;; Entry: x19 = core_id (0..3), x20 = per-VMID marker (#xC0180001..#xC0180004)
  (emit-at +el0-code-pa+)
  (emit-imm32 21 +shared-pa+)
  (emit-imm32 23 +ipa-iso+)
  (emit (a64-lslw-2 24 19))             ; x24 = core_id * 4
  (emit (a64-addx-reg 25 21 24))        ; x25 = +shared-pa+ + core_id * 4

  ;; 1. Write distinct per-VMID marker to exact same VA/IPA #x80030000 and read back
  (emit (a64-strw 20 23 0))
  (emit +insn-dsb-ish+)
  (emit (a64-ldrw 26 23 0))
  (emit (a64-strw 26 25 +off-vm-rd-base+))

  ;; 2. Compute CRC32CX(seed=0, 64-bit zero-extended marker)
  (emit-imm32 26 0)
  (emit (a64-crc32cx 26 26 20))
  (emit (a64-strw 26 25 +off-crc-base+))

  ;; 3. Shared 4-core LDAXR/STLXR atomic counter (0 -> 4)
  (emit (a64-addx-imm 24 21 +off-atomic-cnt+))
  (let ((lbl *emit-pc*))
    (emit (a64-ldaxr-w 26 24))
    (emit (a64-addw-imm 26 26 1))
    (emit (a64-stlxr-w 22 26 24))
    (emit (a64-cbnz 22 (ash (- lbl *emit-pc*) -2))))
  (emit +insn-dsb-ish+)

  ;; 4. Barrier: wait until all 4 cores have incremented atomic counter to 4
  (emit-wait-eq 21 +off-atomic-cnt+ 4)

  ;; 5. Core 0 broadcasts GICv2 SGI #1 (TargetListFilter=1); Cores 1..3 wait for it
  (emit (a64-cmpw-imm 19 0))
  (let ((br-sec *emit-pc*) lbl-sec lbl-after)
    (emit 0)
    (emit +insn-svc-1+)
    (let ((br-end *emit-pc*))
      (emit 0)
      (setq lbl-sec *emit-pc*)
      (emit-wait-eq 25 +off-sgi-cnt-base+ 1)
      (setq lbl-after *emit-pc*)
      (w32 br-end (a64-b (ash (- lbl-after br-end) -2))))
    (patch-b-ne br-sec lbl-sec))

  ;; 6. Re-verify VA #x80030000 isolation after barrier & SGI broadcast, write done, park
  (emit (a64-ldrw 26 23 0))
  (emit (a64-strw 26 25 +off-vm-after-base+))
  (emit-imm32 26 +done-base+)
  (emit (a64-addx-reg 26 26 19))
  (emit (a64-strw 26 25 +off-done-base+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun test-horizon-4core-stage2-vmid-milestone ()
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
  (w32 +pa-vm4-host+ 0)
  ;; Enable system counter so CNTPCT/CNTVCT/CNTHP tick
  (w32 +sysctr0-cntcr+ 1)

  (build-tables)
  (emit-el3-core +tzram-c0+ +el2-c0-entry+ t)
  (emit-el3-core +tzram-c1+ +el2-c1-entry+ nil)
  (emit-el3-core +tzram-c2+ +el2-c2-entry+ nil)
  (emit-el3-core +tzram-c3+ +el2-c3-entry+ nil)
  (emit-el2-vectors)
  (emit-el2-core +el2-c0-entry+ +sp-el2-c0+ +vttbr-vm1+ 0 +el1-c0-boot+ t)
  (emit-el2-core +el2-c1-entry+ +sp-el2-c1+ +vttbr-vm2+ 1 +el1-c1-boot+ nil)
  (emit-el2-core +el2-c2-entry+ +sp-el2-c2+ +vttbr-vm3+ 2 +el1-c2-boot+ nil)
  (emit-el2-core +el2-c3-entry+ +sp-el2-c3+ +vttbr-vm4+ 3 +el1-c3-boot+ nil)
  (emit-el1-vectors-and-handlers)
  (emit-el1-core +el1-c0-boot+ +sp-el1-c0+ 0 +val-vm1+ +sp-el0-c0+)
  (emit-el1-core +el1-c1-boot+ +sp-el1-c1+ 1 +val-vm2+ +sp-el0-c1+)
  (emit-el1-core +el1-c2-boot+ +sp-el1-c2+ 2 +val-vm3+ +sp-el0-c2+)
  (emit-el1-core +el1-c3-boot+ +sp-el1-c3+ 3 +val-vm4+ +sp-el0-c3+)
  (emit-el0-shared)

  ;; Power on Core 0 at +tzram-c0+ (CRAIL=0, C0NC=15, CE0=14)
  (w32 (+ +pmc-base+ #x30) (logior #x100 0))
  (w32 (+ +pmc-base+ #x30) (logior #x100 15))
  (w32 (+ +pmc-base+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Release Cores 1..3 sequentially with distinct SB_AA64_RESET_LOW vectors
  (dotimes (i 60)
    (declare (type u32 i))
    (ccplex-step)
    (sys.nx.soc::soc-advance 1))
  (w32 (+ +sb+ #x230) +tzram-c1+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +pmc-base+ #x30) (logior #x100 9))
  (w32 (+ +car+ #x454) (logior 2 (ash 1 17) (ash 1 29)))
  (ccplex-step)
  (sys.nx.soc::soc-advance 1)

  (w32 (+ +sb+ #x230) +tzram-c2+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +pmc-base+ #x30) (logior #x100 10))
  (w32 (+ +car+ #x454) (logior 4 (ash 1 18) (ash 1 29)))
  (ccplex-step)
  (sys.nx.soc::soc-advance 1)

  (w32 (+ +sb+ #x230) +tzram-c3+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +pmc-base+ #x30) (logior #x100 11))
  (w32 (+ +car+ #x454) (logior 8 (ash 1 19) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 12000)
                     (or (/= (r32 (+ +shared-pa+ +off-done-base+))      +done-base+)
                         (/= (r32 (+ +shared-pa+ +off-done-base+ 4))  (+ +done-base+ 1))
                         (/= (r32 (+ +shared-pa+ +off-done-base+ 8))  (+ +done-base+ 2))
                         (/= (r32 (+ +shared-pa+ +off-done-base+ 12)) (+ +done-base+ 3))))
          do (ccplex-step)
             (sys.nx.soc::soc-advance 1)
             (setq steps (+ steps 1))))

  (check "all 4 cores completed EL2/EL1/EL0 execution"
         (list (r32 (+ +shared-pa+ +off-el2-cur-base+))
               (r32 (+ +shared-pa+ +off-el2-cur-base+ 4))
               (r32 (+ +shared-pa+ +off-el2-cur-base+ 8))
               (r32 (+ +shared-pa+ +off-el2-cur-base+ 12))
               (r32 (+ +shared-pa+ +off-el1-cur-base+))
               (r32 (+ +shared-pa+ +off-el1-cur-base+ 4))
               (r32 (+ +shared-pa+ +off-el1-cur-base+ 8))
               (r32 (+ +shared-pa+ +off-el1-cur-base+ 12))
               (r32 (+ +shared-pa+ +off-done-base+))
               (r32 (+ +shared-pa+ +off-done-base+ 4))
               (r32 (+ +shared-pa+ +off-done-base+ 8))
               (r32 (+ +shared-pa+ +off-done-base+ 12)))
         (list 8 8 8 8 4 4 4 4
               +done-base+ (+ +done-base+ 1) (+ +done-base+ 2) (+ +done-base+ 3)))
  (check "4-core Stage-2 VMID 1..4 isolation on identical VA/IPA (guest IPA stays 0)"
         (list (r32 (+ +shared-pa+ +off-vm-rd-base+))
               (r32 (+ +shared-pa+ +off-vm-rd-base+ 4))
               (r32 (+ +shared-pa+ +off-vm-rd-base+ 8))
               (r32 (+ +shared-pa+ +off-vm-rd-base+ 12))
               (r32 +pa-vm1-host+)
               (r32 +pa-vm2-host+)
               (r32 +pa-vm3-host+)
               (r32 +pa-vm4-host+)
               (r32 +ipa-iso+))
         (list +val-vm1+ +val-vm2+ +val-vm3+ +val-vm4+
               +val-vm1+ +val-vm2+ +val-vm3+ +val-vm4+ 0))
  (check "4-core Stage-2 isolation preserved after barrier & SGI broadcast"
         (list (r32 (+ +shared-pa+ +off-vm-after-base+))
               (r32 (+ +shared-pa+ +off-vm-after-base+ 4))
               (r32 (+ +shared-pa+ +off-vm-after-base+ 8))
               (r32 (+ +shared-pa+ +off-vm-after-base+ 12)))
         (list +val-vm1+ +val-vm2+ +val-vm3+ +val-vm4+))
  (check "Core 0 CNTVOFF_EL2 readback"
         (r64 (+ +shared-pa+ +off-cntvoff-rd+)) +cntvoff-val+)
  (let* ((p1 (r64 (+ +shared-pa+ +off-cntpct-1+)))
         (v  (r64 (+ +shared-pa+ +off-cntvct-el2+)))
         (p2 (r64 (+ +shared-pa+ +off-cntpct-2+)))
         (reconstructed (wrap64 (+ v +cntvoff-val+)))
         (span (wrap64 (- p2 p1)))
         (off  (wrap64 (- reconstructed p1))))
    (check "Core 0 CNTVCT_EL0 subtracts CNTVOFF_EL2 (bracketed by CNTPCT_EL0)"
           (and (<= off span) (< span 100000)) t))
  (check "Core 0 CNTHP timer fires GICv2 PPI 26 (cnt=1, intid=26, ISTATUS=1)"
         (list (r32 (+ +shared-pa+ +off-hp-irq-cnt+))
               (r32 (+ +shared-pa+ +off-hp-intid+))
               (logand (r32 (+ +shared-pa+ +off-hp-ctl+)) 4))
         '(1 26 4))
  (check "4-core shared LDAXR/STLXR atomic counter == 4"
         (r32 (+ +shared-pa+ +off-atomic-cnt+)) 4)
  (check "4-core EL0 CRC32CX checksums match Castagnoli CRC-32C"
         (list (r32 (+ +shared-pa+ +off-crc-base+))
               (r32 (+ +shared-pa+ +off-crc-base+ 4))
               (r32 (+ +shared-pa+ +off-crc-base+ 8))
               (r32 (+ +shared-pa+ +off-crc-base+ 12)))
         (list (crc32c-u64 +val-vm1+)
               (crc32c-u64 +val-vm2+)
               (crc32c-u64 +val-vm3+)
               (crc32c-u64 +val-vm4+)))
  (check "GICv2 SGI #1 broadcast (TargetListFilter=1) received by Cores 1..3 only"
         (list (r32 (+ +shared-pa+ +off-sgi-cnt-base+))
               (r32 (+ +shared-pa+ +off-sgi-cnt-base+ 4))
               (r32 (+ +shared-pa+ +off-sgi-cnt-base+ 8))
               (r32 (+ +shared-pa+ +off-sgi-cnt-base+ 12))
               (logand (r32 (+ +shared-pa+ +off-sgi-iar-base+ 4)) #x3FF)
               (logand (r32 (+ +shared-pa+ +off-sgi-iar-base+ 8)) #x3FF)
               (logand (r32 (+ +shared-pa+ +off-sgi-iar-base+ 12)) #x3FF))
         (list 0 1 1 1 +sgi-bcast+ +sgi-bcast+ +sgi-bcast+))
  (check "zero unexpected EL2 and EL1 faults"
         (list (r32 (+ +shared-pa+ +off-el2-fcnt+))
               (r32 (+ +shared-pa+ +off-el2-esr+))
               (r32 (+ +shared-pa+ +off-el1-fcnt+))
               (r32 (+ +shared-pa+ +off-el1-esr+)))
         '(0 0 0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-4core-stage2-vmid-milestone)
(format t "nx_ccplex_horizon_4core_stage2_vmid_milestone: all passed~%")
