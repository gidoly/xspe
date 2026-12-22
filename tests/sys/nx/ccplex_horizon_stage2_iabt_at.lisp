;;;; ccplex_horizon_stage2_iabt_at.lisp - Slice 164: Live Horizon AArch64 Stage-2
;;;;   Instruction Abort (XN=1), 2 MiB L2 Block Translation, & AT S12E0R/S12E1R:
;;;;   - Secure EL3 (+tzram-c0+ = #x7C010000): sets HCR_EL2.RW=1,
;;;;     SCR_EL3=#x501 (RW|HCE|NS), CNTFRQ_EL0=19200000, records EL3,
;;;;     ERETs to NS EL2h (SPSR=#x9).
;;;;   - NS EL2h (+el2-entry-pa+ = #x80001000):
;;;;     - Installs VBAR_EL2 (+vbar-el2-pa+) with sync handler dispatching:
;;;;       * EC=#x16 (HVC from EL1): runs AT S12E0R / AT S12E1R on remapped page,
;;;;         2 MiB block page, and EL1-only page; saves PAR_EL1 results to mailbox.
;;;;       * EC=#x20 (Stage-2 Instruction Abort from EL0): records ESR_EL2,
;;;;         FAR_EL2, HPFAR_EL2, clears XN (bit 54) in Stage-2 L3 PTE, runs
;;;;         TLBI VMALLS12E1, and ERETs back to EL0.
;;;;     - Programs VTCR_EL2 (4 KiB TG0=0, T0SZ=25, SL0=1, PS=4),
;;;;       VTTBR_EL2 (+s2-l1+), and HCR_EL2 = RW|VM (#x80000001).
;;;;     - Maps a 2 MiB Stage-2 L2 block (IPA #x80400000 -> Host PA #x80800000).
;;;;     - Records EL2 and ERETs to NS EL1h (SPSR=#x5).
;;;;   - NS EL1h (+el1-boot-pa+):
;;;;     - Enables 4 KiB Stage-1 MMU (TTBR0_EL1, VA -> IPA) including a 2 MiB
;;;;       Stage-1 L2 block at #x80400000, EL0 RW code page +va-iabt+ (#x80032000,
;;;;       initially XN=1 in Stage-2), remapped page +va-remap+ (#x80030000), and
;;;;       EL1-only page +va-priv+ (#x80031000).
;;;;     - Issues HVC #0 to EL2 to run AT S12E0R / AT S12E1R with both stages live.
;;;;     - Records EL1 and ERETs to NS EL0t (SPSR=0).
;;;;   - NS EL0t (+el0-code-pa+):
;;;;     - Writes/reads inside the 2 MiB Stage-2 block (+ipa-blk+ + #x12340),
;;;;       confirming host PA receives write while IPA stays 0.
;;;;     - Calls BL +ipa-iabt+ (initially XN=1 in Stage-2) -> Stage-2 Instruction
;;;;       Abort routed to EL2 (EC=#x20, IFSC=#x0F, FAR_EL2, HPFAR_EL2).
;;;;     - EL2 clears XN, runs TLBI VMALLS12E1, ERETs to EL0 -> executes code
;;;;       from Host PA #x80052000 (IPA #x80032000 stays 0) and returns.
;;;;     - Writes +done-mark+ and parks.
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

;; EL2 pages (identity PA, MMU off in EL2)
(defconstant +el2-entry-pa+    #x80001000)
(defconstant +vbar-el2-pa+     #x80002000)
(defconstant +sp-el2-top+      #x80004000)
(defconstant +el2-sync-pa+     #x80005000)

;; Guest pages (VA == IPA for Stage-1; identity in Stage-2 except test pages)
(defconstant +shared-pa+       #x80010000)
(defconstant +el1-boot-pa+     #x80011000)
(defconstant +vbar-el1-pa+     #x80012000)
(defconstant +sp-el1-top+      #x80014000)
(defconstant +el0-code-pa+     #x80015000)
(defconstant +el0-stk-pa+      #x80016000)
(defconstant +el0-stk-top+     #x80017000)

;; Stage-1 page tables (4 KiB granule, T0SZ=25 -> 39-bit VA, start level L1)
(defconstant +s1-l1+           #x80020000)
(defconstant +s1-l2+           #x80021000)
(defconstant +s1-l3+           #x80022000)

;; Remapped, EL1-only, and Stage-2 XN Instruction Abort pages
(defconstant +ipa-remap+       #x80030000)
(defconstant +pa-remap-host+   #x80050000)
(defconstant +ipa-priv+        #x80031000)
(defconstant +pa-priv-host+    #x80051000)
(defconstant +ipa-iabt+        #x80032000)
(defconstant +pa-iabt-host+    #x80052000)

;; 2 MiB Stage-2 L2 Block (IPA #x80400000 -> Host PA #x80800000)
(defconstant +ipa-blk+         #x80400000)
(defconstant +pa-blk-host+     #x80800000)
(defconstant +blk-off+         #x00012340)
(defconstant +blk-page-off+    #x00012000)

;; Stage-2 page tables (4 KiB granule, T0SZ=25, SL0=1 -> start level L1)
(defconstant +s2-l1+           #x80200000)
(defconstant +s2-l2+           #x80201000)
(defconstant +s2-l3+           #x80202000)

;; Descriptor attributes (4 KiB granule)
(defconstant +pte-table+       #x003)
(defconstant +s1-priv-rw+      #x703)              ; AF=1, SH=3, AP=00, AttrIndx=0
(defconstant +s1-el0-rw+       #x743)              ; AF=1, SH=3, AP=01, AttrIndx=0
(defconstant +s1-blk-el0-rw+   #x741)              ; L2 block: bit1=0, AF=1, SH=3, AP=01, AttrIndx=0
(defconstant +s2-rw+           #x7FF)              ; AF=1, SH=3, S2AP=11(RW), MemAttr=#xF(Normal WB)
(defconstant +s2-rw-xn+        #x00400000000007FF) ; S2 RW + XN=1 (bit 54)
(defconstant +s2-blk-rw+       #x7FD)              ; L2 block: bit1=0, AF=1, SH=3, S2AP=11, MemAttr=#xF

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +scr-el3-ns+      #x00000501)         ; RW | HCE | NS
(defconstant +hcr-el2-rw+      #x80000000)         ; RW=1
(defconstant +hcr-el2-rw-vm+   #x80000001)         ; RW=1 | VM=1
(defconstant +vtcr-el2-4k+     #x0000000000043059) ; PS=4, TG0=0(4K), SH0=3, SL0=1(L1), T0SZ=25
(defconstant +tcr-el1-4k+      #x0000000400800019) ; IPS=4, EPD1=1, TG0=0(4K), T0SZ=25
(defconstant +mair-el1-val+    #x00000000000000FF) ; Attr0=#xFF (Normal WBWA)
(defconstant +sctlr-on+        #x00001005)         ; M=1 | C=1 | I=1
(defconstant +spsr-el2h-unmk+  #x00000009)         ; EL2h, DAIF clear
(defconstant +spsr-el1h-unmk+  #x00000005)         ; EL1h, DAIF clear
(defconstant +spsr-el0t-unmk+  #x00000000)         ; EL0t, DAIF clear

;; Sentinels
(defconstant +blk-val+         #xB10C1640)
(defconstant +iabt-exec-val+   #xC0DE1641)
(defconstant +done-mark+       #xD1640000)

;; Shared RAM mailbox offsets
(defconstant +off-el3-cur+      #x00)
(defconstant +off-el2-cur+      #x04)
(defconstant +off-el1-cur+      #x08)
(defconstant +off-el0-cur+      #x0C)
(defconstant +off-blk-rd+       #x10)
(defconstant +off-iabt-exec+    #x14)
(defconstant +off-s2-fcnt+      #x18)
(defconstant +off-s2-esr+       #x1C)
(defconstant +off-s2-far-lo+    #x20)
(defconstant +off-s2-hpfar-lo+  #x28)
(defconstant +off-el1-fcnt+     #x30)
(defconstant +off-el1-esr+      #x34)
(defconstant +off-par-remap+    #x38)
(defconstant +off-par-blk+      #x40)
(defconstant +off-par-priv-e0+  #x48)
(defconstant +off-par-priv-e1+  #x50)
(defconstant +off-hvc-cnt+      #x58)
(defconstant +off-done+         #x5C)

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
(defun a64-lsrw-imm (rd rn shift)
  (declare (type u32 rd rn shift))
  (logior #x53007C00 (ash (logand shift 31) 16) (ash rn 5) rd))
(defun a64-cmpw-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-bl (off-words)
  (declare (type integer off-words))
  (logior #x94000000 (logand off-words #x3FFFFFF)))
(defun a64-bne (off-words)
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
(defun a64-mrs-far-el2 (rt)    (declare (type u32 rt)) (logior #xD53C6000 rt))
(defun a64-mrs-hpfar-el2 (rt)  (declare (type u32 rt)) (logior #xD53C6080 rt))
(defun a64-at-s12e1r (rt)      (declare (type u32 rt)) (logior #xD50C7880 rt))
(defun a64-at-s12e0r (rt)      (declare (type u32 rt)) (logior #xD50C78C0 rt))
(defun a64-mrs-par-el1 (rt)    (declare (type u32 rt)) (logior #xD5387400 rt))
(defun a64-msr-vbar-el1 (rt)   (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)   (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)    (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)   (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)  (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-tcr-el1 (rt)    (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)  (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-tlbi-vmalls12e1+ #xD50C87DF)
(defconstant +insn-tlbi-vmalle1+    #xD508871F)
(defconstant +insn-dsb-ish+         #xD5033B9F)
(defconstant +insn-isb+             #xD5033FDF)
(defconstant +insn-eret+            #xD69F03E0)
(defconstant +insn-ret+             #xD65F03C0)
(defconstant +insn-hvc-0+           #xD4000002)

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

(defun build-tables ()
  (dotimes (i 64)
    (declare (type u32 i))
    (w64 (+ +s1-l1+ (* i 8)) 0)
    (w64 (+ +s1-l2+ (* i 8)) 0)
    (w64 (+ +s1-l3+ (* i 8)) 0)
    (w64 (+ +s2-l1+ (* i 8)) 0)
    (w64 (+ +s2-l2+ (* i 8)) 0)
    (w64 (+ +s2-l3+ (* i 8)) 0))

  ;; Stage-1: 4 KiB granule, T0SZ=25 -> L1[2] -> L2[0] -> L3, L2[2] -> 2 MiB block
  (w64 (+ +s1-l1+ (* 2 8)) (logior +s1-l2+ +pte-table+))
  (w64 (+ +s1-l2+ (* 0 8)) (logior +s1-l3+ +pte-table+))
  (w64 (+ +s1-l2+ (* 2 8)) (logior +ipa-blk+ +s1-blk-el0-rw+))
  ;; Guest EL1 pages (identity VA == IPA)
  (w64 (+ +s1-l3+ (* #x10 8)) (logior +shared-pa+ +s1-el0-rw+))
  (w64 (+ +s1-l3+ (* #x11 8)) (logior +el1-boot-pa+ +s1-priv-rw+))
  (w64 (+ +s1-l3+ (* #x12 8)) (logior +vbar-el1-pa+ +s1-priv-rw+))
  (w64 (+ +s1-l3+ (* #x13 8)) (logior #x80013000 +s1-priv-rw+))
  ;; Guest EL0 pages (identity VA == IPA)
  (w64 (+ +s1-l3+ (* #x15 8)) (logior +el0-code-pa+ +s1-el0-rw+))
  (w64 (+ +s1-l3+ (* #x16 8)) (logior +el0-stk-pa+ +s1-el0-rw+))
  ;; Test pages in Stage-1
  (w64 (+ +s1-l3+ (* #x30 8)) (logior +ipa-remap+ +s1-el0-rw+))
  (w64 (+ +s1-l3+ (* #x31 8)) (logior +ipa-priv+ +s1-priv-rw+))
  (w64 (+ +s1-l3+ (* #x32 8)) (logior +ipa-iabt+ +s1-el0-rw+))

  ;; Stage-2: 4 KiB granule, T0SZ=25, SL0=1 -> L1[2] -> L2[0] -> L3, L2[2] -> 2 MiB block
  (w64 (+ +s2-l1+ (* 2 8)) (logior +s2-l2+ +pte-table+))
  (w64 (+ +s2-l2+ (* 0 8)) (logior +s2-l3+ +pte-table+))
  ;; 2 MiB Stage-2 L2 Block: IPA #x80400000 -> Host PA #x80800000 (RW)
  (w64 (+ +s2-l2+ (* 2 8)) (logior +pa-blk-host+ +s2-blk-rw+))
  ;; Identity map guest RAM & Stage-1 page tables (#x80010000..#x80022FFF)
  (loop for pg from #x10 to #x22 do
    (w64 (+ +s2-l3+ (* pg 8)) (logior #x80000000 (ash pg 12) +s2-rw+)))
  ;; Remap IPA #x80030000 -> Host PA #x80050000 (RW)
  (w64 (+ +s2-l3+ (* #x30 8)) (logior +pa-remap-host+ +s2-rw+))
  ;; EL1-only IPA #x80031000 -> Host PA #x80051000 (RW in S2; EL1-only in S1)
  (w64 (+ +s2-l3+ (* #x31 8)) (logior +pa-priv-host+ +s2-rw+))
  ;; Code page IPA #x80032000 -> Host PA #x80052000 (initially XN=1 in Stage-2)
  (w64 (+ +s2-l3+ (* #x32 8)) (logior +pa-iabt-host+ +s2-rw-xn+)))

(defun emit-el3 ()
  (emit-at +tzram-c0+)
  (emit-imm32 0 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 0))
  (emit-imm32 0 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 0))
  (emit +insn-isb+)
  ;; Record EL3 CurrentEL (= 12)
  (emit-imm32 1 +shared-pa+)
  (emit (a64-mrs-currentel 0))
  (emit (a64-strw 0 1 +off-el3-cur+))
  ;; Drop to NS EL2h
  (emit-imm32 0 +spsr-el2h-unmk+)
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el2-entry-pa+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-eret+))

(defun emit-el2 ()
  (emit-at +el2-entry-pa+)
  (emit-imm32 0 +sp-el2-top+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-el2-pa+)
  (emit (a64-msr-vbar-el2 0))
  ;; Record EL2 CurrentEL (= 8)
  (emit-imm32 1 +shared-pa+)
  (emit (a64-mrs-currentel 0))
  (emit (a64-strw 0 1 +off-el2-cur+))
  ;; Configure Stage-2 MMU (4 KiB, T0SZ=25, SL0=1, VM=1)
  (emit-imm64 0 +vtcr-el2-4k+)
  (emit (a64-msr-vtcr-el2 0))
  (emit-imm32 0 +s2-l1+)
  (emit (a64-msr-vttbr-el2 0))
  (emit-imm32 0 +hcr-el2-rw-vm+)
  (emit (a64-msr-hcr-el2 0))
  (emit +insn-dsb-ish+)
  (emit +insn-tlbi-vmalls12e1+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  ;; Drop to NS EL1h
  (emit-imm32 0 +spsr-el1h-unmk+)
  (emit (a64-msr-spsr-el2 0))
  (emit-imm32 0 +el1-boot-pa+)
  (emit (a64-msr-elr-el2 0))
  (emit +insn-eret+)

  ;; EL2 vector table: lower-EL AArch64 sync at offset +0x400
  (let ((vec-addr (+ +vbar-el2-pa+ #x400)))
    (emit-at vec-addr)
    (emit (a64-b (ash (- +el2-sync-pa+ vec-addr) -2))))

  ;; EL2 sync handler (uses x10..x12): dispatch HVC (EC=#x16) vs S2 IABT (EC=#x20)
  (emit-at +el2-sync-pa+)
  (emit-imm32 10 +shared-pa+)
  (emit (a64-mrs-esr-el2 11))
  (emit (a64-lsrw-imm 12 11 26))
  (emit (a64-cmpw-imm 12 #x16))
  (let ((bne-pc *emit-pc*))
    (emit 0) ; placeholder B.NE -> iabt-handler
    ;; --- HVC handler: run AT S12E0R / AT S12E1R with both stages active ---
    (emit (a64-ldrw 12 10 +off-hvc-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 10 +off-hvc-cnt+))
    ;; AT S12E0R +ipa-remap+ -> PA +pa-remap-host+
    (emit-imm32 12 +ipa-remap+)
    (emit (a64-at-s12e0r 12))
    (emit (a64-mrs-par-el1 12))
    (emit (a64-strx 12 10 +off-par-remap+))
    ;; AT S12E0R (+ipa-blk+ + +blk-off+) -> PA (+pa-blk-host+ + +blk-page-off+)
    (emit-imm32 12 (+ +ipa-blk+ +blk-off+))
    (emit (a64-at-s12e0r 12))
    (emit (a64-mrs-par-el1 12))
    (emit (a64-strx 12 10 +off-par-blk+))
    ;; AT S12E0R +ipa-priv+ -> Stage-1 permission fault (F=1, FST=#x0F)
    (emit-imm32 12 +ipa-priv+)
    (emit (a64-at-s12e0r 12))
    (emit (a64-mrs-par-el1 12))
    (emit (a64-strx 12 10 +off-par-priv-e0+))
    ;; AT S12E1R +ipa-priv+ -> PA +pa-priv-host+ (F=0)
    (emit-imm32 12 +ipa-priv+)
    (emit (a64-at-s12e1r 12))
    (emit (a64-mrs-par-el1 12))
    (emit (a64-strx 12 10 +off-par-priv-e1+))
    (emit +insn-eret+)

    ;; --- Stage-2 Instruction Abort handler ---
    (let ((iabt-pc *emit-pc*))
      (w32 bne-pc (a64-bne (ash (- iabt-pc bne-pc) -2)))
      (emit (a64-ldrw 12 10 +off-s2-fcnt+))
      (emit (a64-addw-imm 12 12 1))
      (emit (a64-strw 12 10 +off-s2-fcnt+))
      (emit (a64-strw 11 10 +off-s2-esr+))
      (emit (a64-mrs-far-el2 12))
      (emit (a64-strx 12 10 +off-s2-far-lo+))
      (emit (a64-mrs-hpfar-el2 12))
      (emit (a64-strx 12 10 +off-s2-hpfar-lo+))
      ;; Clear XN (bit 54) in Stage-2 L3 entry #x32
      (emit-imm32 10 (+ +s2-l3+ (* #x32 8)))
      (emit-imm32 11 (logior +pa-iabt-host+ +s2-rw+))
      (emit (a64-strx 11 10 0))
      (emit +insn-dsb-ish+)
      (emit +insn-tlbi-vmalls12e1+)
      (emit +insn-dsb-ish+)
      (emit +insn-isb+)
      (emit +insn-eret+))))

(defun emit-el1 ()
  (emit-at +el1-boot-pa+)
  (emit-imm32 0 +sp-el1-top+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-el1-pa+)
  (emit (a64-msr-vbar-el1 0))
  ;; Record EL1 CurrentEL (= 4)
  (emit-imm32 1 +shared-pa+)
  (emit (a64-mrs-currentel 0))
  (emit (a64-strw 0 1 +off-el1-cur+))
  ;; Enable Stage-1 MMU (4 KiB, TTBR0_EL1)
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
  ;; Ask EL2 to execute AT S12E0R / AT S12E1R with both stages active
  (emit +insn-hvc-0+)
  ;; Drop to NS EL0t
  (emit-imm32 0 +el0-stk-top+)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 +spsr-el0t-unmk+)
  (emit (a64-msr-spsr-el1 0))
  (emit-imm32 0 +el0-code-pa+)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-eret+)

  ;; EL1 unexpected sync fault handler at +0x400 (uses x10..x11)
  (emit-at (+ +vbar-el1-pa+ #x400))
  (emit-imm32 10 +shared-pa+)
  (emit (a64-ldrw 11 10 +off-el1-fcnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-el1-fcnt+))
  (emit (a64-mrs-esr-el1 11))
  (emit (a64-strw 11 10 +off-el1-esr+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun emit-el0 ()
  ;; Emit executable code ONLY at Host PA +pa-iabt-host+ (IPA +ipa-iabt+ stays 0)
  (emit-at +pa-iabt-host+)
  (emit-imm32 20 +iabt-exec-val+)
  (emit (a64-strw 20 19 +off-iabt-exec+))
  (emit +insn-ret+)

  (emit-at +el0-code-pa+)
  (emit-imm32 19 +shared-pa+)
  (emit-imm32 20 0)
  (emit (a64-strw 20 19 +off-el0-cur+))

  ;; 2 MiB Stage-2 L2 block write/read at (+ +ipa-blk+ +blk-off+)
  (emit-imm32 21 (+ +ipa-blk+ +blk-off+))
  (emit-imm32 20 +blk-val+)
  (emit (a64-strw 20 21 0))
  (emit (a64-ldrw 20 21 0))
  (emit (a64-strw 20 19 +off-blk-rd+))

  ;; Call code page +ipa-iabt+ (initially XN=1 in Stage-2 -> EL2 IABT EC=#x20)
  (let ((bl-pc *emit-pc*))
    (emit (a64-bl (ash (- +ipa-iabt+ bl-pc) -2))))

  ;; Completion marker and park
  (emit-imm32 20 +done-mark+)
  (emit (a64-strw 20 19 +off-done+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun test-horizon-stage2-iabt-at ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (w32 +ipa-iabt+ 0)
  (w32 +pa-iabt-host+ 0)
  (w32 (+ +ipa-blk+ +blk-off+) 0)
  (w32 (+ +pa-blk-host+ +blk-off+) 0)
  (build-tables)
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
    (loop while (and (< steps 5000)
                     (= (r32 (+ +shared-pa+ +off-done+)) 0))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL2=8, EL1=4, EL0=0)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el2-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+))
               (r32 (+ +shared-pa+ +off-el0-cur+)))
         '(12 8 4 0))
  (check "Stage-2 XN Instruction Abort routed to EL2 (cnt=1, EC=#x20, IFSC=#x0F)"
         (list (r32 (+ +shared-pa+ +off-s2-fcnt+))
               (ash (r32 (+ +shared-pa+ +off-s2-esr+)) -26)
               (logand (r32 (+ +shared-pa+ +off-s2-esr+)) #x3F))
         '(1 #x20 #x0F))
  (check "Stage-2 IABT FAR_EL2 and HPFAR_EL2 match faulting IPA"
         (list (r64 (+ +shared-pa+ +off-s2-far-lo+))
               (r64 (+ +shared-pa+ +off-s2-hpfar-lo+)))
         (list +ipa-iabt+ (ash (ash +ipa-iabt+ -12) 4)))
  (check "EL0 executes code page from Host PA after XN cleared (IPA stays 0)"
         (list (r32 (+ +shared-pa+ +off-iabt-exec+))
               (r32 +ipa-iabt+))
         (list +iabt-exec-val+ 0))
  (check "Stage-2 2 MiB L2 block write/read hits Host PA (IPA stays 0)"
         (list (r32 (+ +shared-pa+ +off-blk-rd+))
               (r32 (+ +pa-blk-host+ +blk-off+))
               (r32 (+ +ipa-blk+ +blk-off+)))
         (list +blk-val+ +blk-val+ 0))
  (let ((par-remap (r64 (+ +shared-pa+ +off-par-remap+)))
        (par-blk   (r64 (+ +shared-pa+ +off-par-blk+)))
        (par-e0    (r64 (+ +shared-pa+ +off-par-priv-e0+)))
        (par-e1    (r64 (+ +shared-pa+ +off-par-priv-e1+))))
    (check "AT S12E0R remapped page PAR_EL1 (F=0, Host PA)"
           (list (r32 (+ +shared-pa+ +off-hvc-cnt+))
                 (logand par-remap 1)
                 (logand par-remap #xFFFFFFFFF000))
           (list 1 0 +pa-remap-host+))
    (check "AT S12E0R 2 MiB block PAR_EL1 (F=0, Host PA)"
           (list (logand par-blk 1)
                 (logand par-blk #xFFFFFFFFF000))
           (list 0 (+ +pa-blk-host+ +blk-page-off+)))
    (check "AT S12E0R faults on EL1-only page (F=1, FST=#x0F), AT S12E1R succeeds"
           (list (logand par-e0 1)
                 (logand (ash par-e0 -1) #x3F)
                 (logand par-e1 1)
                 (logand par-e1 #xFFFFFFFFF000))
           (list 1 #x0F 0 +pa-priv-host+)))
  (check "zero unexpected EL1 faults"
         (list (r32 (+ +shared-pa+ +off-el1-fcnt+))
               (r32 (+ +shared-pa+ +off-el1-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-stage2-iabt-at)
(format t "nx_ccplex_horizon_stage2_iabt_at: all passed~%")
