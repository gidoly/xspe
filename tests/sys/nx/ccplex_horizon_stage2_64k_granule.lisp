;;;; ccplex_horizon_stage2_64k_granule.lisp - Slice 171: Live Horizon AArch64
;;;;   Stage-2 64 KiB Translation Granule (VTCR_EL2.TG0=#b01, SL0=1 -> L2/L3):
;;;;   - Secure EL3 (+tzram-c0+ = #x7C010000): sets HCR_EL2.RW=1,
;;;;     SCR_EL3=#x501 (RW|HCE|NS), CNTFRQ_EL0=19200000, records EL3,
;;;;     ERETs to NS EL2h (SPSR=#x9).
;;;;   - NS EL2h (+el2-entry-pa+ = #x80001000):
;;;;     - Installs VBAR_EL2 (+vbar-el2-pa+) with Stage-2 Data Abort handler.
;;;;     - Programs VTCR_EL2 (64 KiB TG0=1, T0SZ=22, SL0=1 -> start level L2,
;;;;       SH0=3, PS=4), VTTBR_EL2 (+s2-l2+), and HCR_EL2 = RW|VM (#x80000001).
;;;;     - Executes TLBI VMALLS12E1, records EL2, ERETs to NS EL1h (SPSR=#x5).
;;;;   - NS EL1h (+el1-boot-pa+):
;;;;     - Enables 4 KiB Stage-1 MMU (TTBR0_EL1, VA -> IPA) with remapped
;;;;       64 KiB data page sub-offsets (+0x0000 and +0xE000) and fault page.
;;;;     - Records EL1 and ERETs to NS EL0t (SPSR=0).
;;;;   - NS EL0t (+el0-code-pa+, x19..x22; EL1/EL2 handlers use x10..x12):
;;;;     - Writes/reads +ipa-remap+ + #x0000 and +ipa-remap+ + #xE000 (both inside
;;;;       one 64 KiB Stage-2 L3 page -> Host PA #x80080000), confirming both
;;;;       sub-page writes land in Host PA while both IPA offsets stay 0.
;;;;     - Writes +ipa-fault+ (initially RO S2AP=01 in Stage-2) -> Stage-2 Data
;;;;       Abort routed to EL2 (EC=#x24, WnR=1, FAR_EL2, HPFAR_EL2).
;;;;     - EL2 patches Stage-2 L3 PTE to RW (S2AP=11), runs TLBI VMALLS12E1,
;;;;       and ERETs back to EL0.
;;;;     - EL0 completes the write, reads it back, writes +done-mark+, parks.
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

;; Guest pages (inside 64 KiB Stage-2 L3[1] #x80010000..#x8001FFFF)
(defconstant +shared-pa+       #x80010000)
(defconstant +el1-boot-pa+     #x80011000)
(defconstant +vbar-el1-pa+     #x80012000)
(defconstant +sp-el1-top+      #x80014000)
(defconstant +el0-code-pa+     #x80015000)
(defconstant +el0-stk-pa+      #x80016000)
(defconstant +el0-stk-top+     #x80017000)

;; Stage-1 page tables (4 KiB granule, inside 64 KiB Stage-2 L3[2])
(defconstant +s1-l1+           #x80020000)
(defconstant +s1-l2+           #x80021000)
(defconstant +s1-l3+           #x80022000)

;; Remapped & Stage-2 fault 64 KiB pages (Stage-2 L3[4] and L3[5])
(defconstant +ipa-remap+       #x80040000)
(defconstant +pa-remap-host+   #x80080000)
(defconstant +sub-hi-off+      #xE000)
(defconstant +ipa-fault+       #x80050000)
(defconstant +pa-fault-host+   #x80090000)

;; Stage-2 page tables (64 KiB granule, T0SZ=22, SL0=1 -> start level L2)
(defconstant +s2-l2+           #x80200000)
(defconstant +s2-l3+           #x80210000)

;; Descriptor attributes
(defconstant +pte-table+       #x003)
(defconstant +s1-priv-rw+      #x703) ; AF=1, SH=3, AP=00, AttrIndx=0
(defconstant +s1-el0-rw+       #x743) ; AF=1, SH=3, AP=01, AttrIndx=0
(defconstant +s2-ro+           #x77F) ; AF=1, SH=3, S2AP=01(RO), MemAttr=#xF(Normal WB)
(defconstant +s2-rw+           #x7FF) ; AF=1, SH=3, S2AP=11(RW), MemAttr=#xF(Normal WB)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +scr-el3-ns+      #x00000501)         ; RW | HCE | NS
(defconstant +hcr-el2-rw+      #x80000000)         ; RW=1
(defconstant +hcr-el2-rw-vm+   #x80000001)         ; RW=1 | VM=1
(defconstant +vtcr-el2-64k+    #x0000000000047056) ; PS=4, TG0=1(64K), SH0=3, SL0=1(L2), T0SZ=22
(defconstant +tcr-el1-4k+      #x0000000400800019) ; IPS=4, EPD1=1, TG0=0(4K), T0SZ=25
(defconstant +mair-el1-val+    #x00000000000000FF) ; Attr0=#xFF (Normal WBWA)
(defconstant +sctlr-on+        #x00001005)         ; M=1 | C=1 | I=1
(defconstant +spsr-el2h-unmk+  #x00000009)         ; EL2h, DAIF clear
(defconstant +spsr-el1h-unmk+  #x00000005)         ; EL1h, DAIF clear
(defconstant +spsr-el0t-unmk+  #x00000000)         ; EL0t, DAIF clear

;; Sentinels
(defconstant +remap-lo-val+    #xA5A51710)
(defconstant +remap-hi-val+    #xC3C3171E)
(defconstant +fault-val+       #x5A5A1711)
(defconstant +done-mark+       #xD1710000)

;; Shared RAM mailbox offsets
(defconstant +off-el3-cur+     #x00)
(defconstant +off-el2-cur+     #x04)
(defconstant +off-el1-cur+     #x08)
(defconstant +off-el0-cur+     #x0C)
(defconstant +off-remap-lo-rd+ #x10)
(defconstant +off-remap-hi-rd+ #x14)
(defconstant +off-fault-rd+    #x18)
(defconstant +off-s2-fcnt+     #x1C)
(defconstant +off-s2-esr+      #x20)
(defconstant +off-s2-far-lo+   #x28)
(defconstant +off-s2-far-hi+   #x2C)
(defconstant +off-s2-hpfar-lo+ #x30)
(defconstant +off-s2-hpfar-hi+ #x34)
(defconstant +off-el1-fcnt+    #x38)
(defconstant +off-el1-esr+     #x3C)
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
  ;; Clear S1 and S2 table entries we touch
  (dotimes (i 128)
    (declare (type u32 i))
    (w64 (+ +s1-l1+ (* i 8)) 0)
    (w64 (+ +s1-l2+ (* i 8)) 0)
    (w64 (+ +s1-l3+ (* i 8)) 0)
    (w64 (+ +s2-l2+ (* i 8)) 0)
    (w64 (+ +s2-l3+ (* i 8)) 0))

  ;; Stage-1: 4 KiB granule, T0SZ=25 -> L1[2] -> L2[0] -> L3
  (w64 (+ +s1-l1+ (* 2 8)) (logior +s1-l2+ +pte-table+))
  (w64 (+ +s1-l2+ (* 0 8)) (logior +s1-l3+ +pte-table+))
  ;; Guest EL1 pages (identity VA == IPA)
  (w64 (+ +s1-l3+ (* #x10 8)) (logior +shared-pa+ +s1-el0-rw+))
  (w64 (+ +s1-l3+ (* #x11 8)) (logior +el1-boot-pa+ +s1-priv-rw+))
  (w64 (+ +s1-l3+ (* #x12 8)) (logior +vbar-el1-pa+ +s1-priv-rw+))
  (w64 (+ +s1-l3+ (* #x13 8)) (logior #x80013000 +s1-priv-rw+))
  ;; Guest EL0 pages (identity VA == IPA)
  (w64 (+ +s1-l3+ (* #x15 8)) (logior +el0-code-pa+ +s1-el0-rw+))
  (w64 (+ +s1-l3+ (* #x16 8)) (logior +el0-stk-pa+ +s1-el0-rw+))
  ;; Stage-1 maps both 4K sub-pages of the remapped 64K Stage-2 page + fault page
  (w64 (+ +s1-l3+ (* #x40 8)) (logior +ipa-remap+ +s1-el0-rw+))
  (w64 (+ +s1-l3+ (* #x4E 8)) (logior (+ +ipa-remap+ +sub-hi-off+) +s1-el0-rw+))
  (w64 (+ +s1-l3+ (* #x50 8)) (logior +ipa-fault+ +s1-el0-rw+))

  ;; Stage-2: 64 KiB granule, T0SZ=22, SL0=1 -> start level L2
  ;; L2[4] covers #x80000000..#x9FFFFFFF (512 MiB) -> L3 table at +s2-l3+
  (w64 (+ +s2-l2+ (* 4 8)) (logior +s2-l3+ +pte-table+))
  ;; L3[1]: identity map guest RAM (#x80010000..#x8001FFFF)
  (w64 (+ +s2-l3+ (* 1 8)) (logior #x80010000 +s2-rw+))
  ;; L3[2]: identity map Stage-1 page tables (#x80020000..#x8002FFFF)
  (w64 (+ +s2-l3+ (* 2 8)) (logior #x80020000 +s2-rw+))
  ;; L3[4]: remapped 64 KiB page IPA #x80040000 -> Host PA #x80080000 (RW)
  (w64 (+ +s2-l3+ (* 4 8)) (logior +pa-remap-host+ +s2-rw+))
  ;; L3[5]: initially RO 64 KiB page IPA #x80050000 -> Host PA #x80090000 (S2AP=01)
  (w64 (+ +s2-l3+ (* 5 8)) (logior +pa-fault-host+ +s2-ro+)))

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
  ;; Configure Stage-2 MMU (64 KiB TG0=1, T0SZ=22, SL0=1, VM=1)
  (emit-imm64 0 +vtcr-el2-64k+)
  (emit (a64-msr-vtcr-el2 0))
  (emit-imm32 0 +s2-l2+)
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

  ;; EL2 Stage-2 Data Abort handler (uses x10..x12)
  (emit-at +el2-sync-pa+)
  (emit-imm32 10 +shared-pa+)
  (emit (a64-ldrw 11 10 +off-s2-fcnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-s2-fcnt+))
  (emit (a64-mrs-esr-el2 11))
  (emit (a64-strw 11 10 +off-s2-esr+))
  (emit (a64-mrs-far-el2 11))
  (emit (a64-strx 11 10 +off-s2-far-lo+))
  (emit (a64-mrs-hpfar-el2 11))
  (emit (a64-strx 11 10 +off-s2-hpfar-lo+))
  ;; Patch Stage-2 L3 entry 5 from RO (+s2-ro+) to RW (+s2-rw+)
  (emit-imm32 10 (+ +s2-l3+ (* 5 8)))
  (emit-imm32 11 (logior +pa-fault-host+ +s2-rw+))
  (emit (a64-strx 11 10 0))
  (emit +insn-dsb-ish+)
  (emit +insn-tlbi-vmalls12e1+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit +insn-eret+))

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
  (emit-at +el0-code-pa+)
  (emit-imm32 19 +shared-pa+)
  (emit-imm32 20 0)
  (emit (a64-strw 20 19 +off-el0-cur+))

  ;; Write/read remapped 64 KiB Stage-2 page at +0x0000 and +0xE000
  (emit-imm32 21 +ipa-remap+)
  (emit-imm32 20 +remap-lo-val+)
  (emit (a64-strw 20 21 0))
  (emit (a64-ldrw 20 21 0))
  (emit (a64-strw 20 19 +off-remap-lo-rd+))

  (emit-imm32 22 (+ +ipa-remap+ +sub-hi-off+))
  (emit-imm32 20 +remap-hi-val+)
  (emit (a64-strw 20 22 0))
  (emit (a64-ldrw 20 22 0))
  (emit (a64-strw 20 19 +off-remap-hi-rd+))

  ;; Write/read initially-RO 64 KiB Stage-2 fault page: VA #x80050000 -> Host PA #x80090000
  ;; First store traps to EL2 (EC=#x24), EL2 upgrades PTE to RW and ERETs to retry
  (emit-imm32 21 +ipa-fault+)
  (emit-imm32 20 +fault-val+)
  (emit (a64-strw 20 21 0))
  (emit (a64-ldrw 20 21 0))
  (emit (a64-strw 20 19 +off-fault-rd+))

  ;; Completion marker and park
  (emit-imm32 20 +done-mark+)
  (emit (a64-strw 20 19 +off-done+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun test-horizon-stage2-64k-granule ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (w32 +ipa-remap+ 0)
  (w32 (+ +ipa-remap+ +sub-hi-off+) 0)
  (w32 +pa-remap-host+ 0)
  (w32 (+ +pa-remap-host+ +sub-hi-off+) 0)
  (w32 +ipa-fault+ 0)
  (w32 +pa-fault-host+ 0)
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

  (when (/= (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
    (format t "DIAG el=(~D ~D ~D ~D) remap=(~X ~X) s2=(cnt=~D esr=~X far=~X hpfar=~X) el1=(cnt=~D esr=~X)~%"
            (r32 (+ +shared-pa+ +off-el3-cur+))
            (r32 (+ +shared-pa+ +off-el2-cur+))
            (r32 (+ +shared-pa+ +off-el1-cur+))
            (r32 (+ +shared-pa+ +off-el0-cur+))
            (r32 (+ +shared-pa+ +off-remap-lo-rd+))
            (r32 (+ +shared-pa+ +off-remap-hi-rd+))
            (r32 (+ +shared-pa+ +off-s2-fcnt+))
            (r32 (+ +shared-pa+ +off-s2-esr+))
            (r64 (+ +shared-pa+ +off-s2-far-lo+))
            (r64 (+ +shared-pa+ +off-s2-hpfar-lo+))
            (r32 (+ +shared-pa+ +off-el1-fcnt+))
            (r32 (+ +shared-pa+ +off-el1-esr+))))
  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL2=8, EL1=4, EL0=0)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el2-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+))
               (r32 (+ +shared-pa+ +off-el0-cur+)))
         '(12 8 4 0))
  (check "64K Stage-2 remap +0x0000 (Host PA receives write, IPA stays 0)"
         (list (r32 (+ +shared-pa+ +off-remap-lo-rd+))
               (r32 +pa-remap-host+)
               (r32 +ipa-remap+))
         (list +remap-lo-val+ +remap-lo-val+ 0))
  (check "64K Stage-2 remap +0xE000 (Host PA receives write, IPA stays 0)"
         (list (r32 (+ +shared-pa+ +off-remap-hi-rd+))
               (r32 (+ +pa-remap-host+ +sub-hi-off+))
               (r32 (+ +ipa-remap+ +sub-hi-off+)))
         (list +remap-hi-val+ +remap-hi-val+ 0))
  (check "Stage-2 64K RO Data Abort routed to EL2 (cnt=1, EC=#x24, WnR=1)"
         (list (r32 (+ +shared-pa+ +off-s2-fcnt+))
               (ash (r32 (+ +shared-pa+ +off-s2-esr+)) -26)
               (logand (ash (r32 (+ +shared-pa+ +off-s2-esr+)) -6) 1))
         '(1 #x24 1))
  (check "Stage-2 fault FAR_EL2 and HPFAR_EL2 match faulting IPA"
         (list (r64 (+ +shared-pa+ +off-s2-far-lo+))
               (r64 (+ +shared-pa+ +off-s2-hpfar-lo+)))
         (list +ipa-fault+ (ash (ash +ipa-fault+ -12) 4)))
  (check "Stage-2 patched 64K write completes to host PA (IPA stays 0)"
         (list (r32 (+ +shared-pa+ +off-fault-rd+))
               (r32 +pa-fault-host+)
               (r32 +ipa-fault+))
         (list +fault-val+ +fault-val+ 0))
  (check "zero unexpected EL1 faults"
         (list (r32 (+ +shared-pa+ +off-el1-fcnt+))
               (r32 (+ +shared-pa+ +off-el1-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-stage2-64k-granule)
(format t "nx_ccplex_horizon_stage2_64k_granule: all passed~%")
