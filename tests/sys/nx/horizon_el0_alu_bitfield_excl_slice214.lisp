;;;; horizon_el0_alu_bitfield_excl_slice214.lisp - Slice 214: Horizon OS
;;;;   Live EL0t Integer ALU, Bitfield, Multi-Precision & Exclusive Pair Suite:
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures CNTFRQ_EL0=19200000, HCR_EL2.RW=1, SCR_EL3=#x501.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots).
;;;;     - Installs tiny 1-instruction B stubs in VBAR_EL1 (+va-vbar-el1+).
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0).
;;;;   - NS EL0t:
;;;;     - Part 1: Multi-precision & conditional ops (ADDS/ADCS, SUBS/SBCS,
;;;;       ADC/SBC flag preservation, CCMP/CCMN reg & imm, CSEL/CSINC/CSINV/CSNEG).
;;;;     - Part 2: Multiply/divide edge cases (UMULH/SMULH, SMADDL/UMADDL/MADD/MSUB,
;;;;       SDIV/UDIV normal + div-by-0 + INT64_MIN/-1 + INT32_MIN/-1).
;;;;     - Part 3: Bitfields & bit-reversal (SBFM/UBFM/BFM, EXTR 64/32,
;;;;       RBIT/REV/REV16/REV32, CLZ/CLS incl. 0 and -1).
;;;;     - Part 4: 128-bit exclusive pairs (LDXP+STXP succeed,
;;;;       LDAXP+CLREX+STLXP fail with memory untouched).
;;;;     - Part 5: Writes +done-mark+ (#xD2140000) and parks.
;;;;   - Verifies zero unexpected EL1 faults and *soc-unmapped* == 0.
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
(defconstant +el1-fault-pa+    #x80010800)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

;; EL0 backing physical pages
(defconstant +el0-code-pa+     #x80032000)
(defconstant +el0-data-pa+     #x80033000)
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
;;   EL0: #x02 (code), #x03 (data), #x04 (stack), #x05 (shared)
;;   EL1: #x10 (boot/high/fault), #x14 (VBAR_EL1), #x16 (SP_EL1), #x20 (shared))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-fault+    #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-data+     #x0000000000403000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+       #x003)
(defconstant +pte-el1-rw+      #x703)
(defconstant +pte-el1-ro+      #x783)
(defconstant +pte-el0-rw-ng+   #xF43)
(defconstant +pte-el0-ro-ng+   #xFC3)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-val+         #x0000000080190019)
(defconstant +mair-val+        #x00000000000000FF)
(defconstant +sctlr-on+        #x00001005)
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)
(defconstant +done-mark+       #xD2140000)

;; Condition codes
(defconstant +cond-eq+ 0)
(defconstant +cond-ne+ 1)
(defconstant +cond-lt+ 11)

;; Shared RAM mailbox (+shared-pa+ / +va-el0-shared+) offsets
;; Part 1: Multi-precision & Conditional Ops
(defconstant +off-p1-adds-lo+    #x000) ; u64
(defconstant +off-p1-adcs-hi+    #x008) ; u64
(defconstant +off-p1-adds-nzcv+  #x010) ; u32
(defconstant +off-p1-adcs-nzcv+  #x014) ; u32
(defconstant +off-p1-subs-lo+    #x018) ; u64
(defconstant +off-p1-sbcs-hi+    #x020) ; u64
(defconstant +off-p1-subs-nzcv+  #x028) ; u32
(defconstant +off-p1-sbcs-nzcv+  #x02C) ; u32
(defconstant +off-p1-adc-res+    #x030) ; u64
(defconstant +off-p1-adc-nzcv+   #x038) ; u32
(defconstant +off-p1-sbc-res+    #x040) ; u64
(defconstant +off-p1-sbc-nzcv+   #x048) ; u32
(defconstant +off-p1-ccmp-rt+    #x04C) ; u32
(defconstant +off-p1-ccmp-if+    #x050) ; u32
(defconstant +off-p1-ccmn-it+    #x054) ; u32
(defconstant +off-p1-ccmn-rf+    #x058) ; u32
(defconstant +off-p1-csel-eq+    #x060) ; u64
(defconstant +off-p1-csel-ne+    #x068) ; u64
(defconstant +off-p1-csinc-ne+   #x070) ; u64
(defconstant +off-p1-csinv-ne+   #x078) ; u64
(defconstant +off-p1-csneg-ne+   #x080) ; u64

;; Part 2: Multiply/Divide Edge Cases
(defconstant +off-p2-umulh+      #x090) ; u64
(defconstant +off-p2-smulh-neg+  #x098) ; u64
(defconstant +off-p2-smulh-min2+ #x0A0) ; u64
(defconstant +off-p2-smaddl+     #x0A8) ; u64
(defconstant +off-p2-umaddl+     #x0B0) ; u64
(defconstant +off-p2-madd+       #x0B8) ; u64
(defconstant +off-p2-msub+       #x0C0) ; u64
(defconstant +off-p2-sdiv-norm+  #x0C8) ; u64
(defconstant +off-p2-udiv-norm+  #x0D0) ; u64
(defconstant +off-p2-sdiv-zero+  #x0D8) ; u64
(defconstant +off-p2-udiv-zero+  #x0E0) ; u64
(defconstant +off-p2-sdiv-min64+ #x0E8) ; u64
(defconstant +off-p2-sdiv-min32+ #x0F0) ; u32

;; Part 3: Bitfields & Bit-Reversal
(defconstant +off-p3-sbfm64+     #x100) ; u64
(defconstant +off-p3-ubfm64+     #x108) ; u64
(defconstant +off-p3-bfm64+      #x110) ; u64
(defconstant +off-p3-sbfm32+     #x118) ; u32
(defconstant +off-p3-extr64+     #x120) ; u64
(defconstant +off-p3-extr32+     #x128) ; u32
(defconstant +off-p3-rbit64+     #x130) ; u64
(defconstant +off-p3-rev64+      #x138) ; u64
(defconstant +off-p3-rev32+      #x140) ; u32
(defconstant +off-p3-rev16-64+   #x148) ; u64
(defconstant +off-p3-rev32-64+   #x150) ; u64
(defconstant +off-p3-clz64-0+    #x158) ; u32
(defconstant +off-p3-clz64-v+    #x15C) ; u32
(defconstant +off-p3-clz32-0+    #x160) ; u32
(defconstant +off-p3-clz32-v+    #x164) ; u32
(defconstant +off-p3-cls64-0+    #x168) ; u32
(defconstant +off-p3-cls64-m1+   #x16C) ; u32
(defconstant +off-p3-cls64-v+    #x170) ; u32
(defconstant +off-p3-cls32-0+    #x174) ; u32
(defconstant +off-p3-cls32-m1+   #x178) ; u32

;; Part 4: 128-bit Exclusive Pairs (16-byte aligned buffer at #x1A0)
(defconstant +off-p4-excl-buf+   #x1A0) ; 16B (2 x u64)
(defconstant +off-p4-ldxp-lo+    #x1B0) ; u64
(defconstant +off-p4-ldxp-hi+    #x1B8) ; u64
(defconstant +off-p4-stxp-st+    #x1C0) ; u32
(defconstant +off-p4-ldaxp-lo+   #x1C8) ; u64
(defconstant +off-p4-ldaxp-hi+   #x1D0) ; u64
(defconstant +off-p4-stlxp-st+   #x1D8) ; u32

;; Bookkeeping
(defconstant +off-el3-cur+       #x280)
(defconstant +off-el1-cur+       #x284)
(defconstant +off-el0-cur+       #x288)
(defconstant +off-fault-cnt+     #x28C)
(defconstant +off-fault-esr+     #x290)
(defconstant +off-done+          #x294)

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

;; Minimal AArch64 integer, bitfield, exclusive & system encoders
;; (verified against src/isa/arm/a64/gen/enc.lisp)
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
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))

;; Multi-precision & conditional ALU encoders
(defun a64-adds-x (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #xAB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-subs-x (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #xEB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-adc-x (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x9A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-adcs-x (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #xBA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-sbc-x (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #xDA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-sbcs-x (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #xFA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-ccmp-reg-x (rn rm nzcv cond)
  (declare (type u32 rn rm nzcv cond))
  (logior #xFA400000 (ash rm 16) (ash cond 12) (ash rn 5) (logand nzcv 15)))
(defun a64-ccmp-imm-x (rn imm5 nzcv cond)
  (declare (type u32 rn imm5 nzcv cond))
  (logior #xFA400800 (ash (logand imm5 31) 16) (ash cond 12) (ash rn 5) (logand nzcv 15)))
(defun a64-ccmn-reg-x (rn rm nzcv cond)
  (declare (type u32 rn rm nzcv cond))
  (logior #xBA400000 (ash rm 16) (ash cond 12) (ash rn 5) (logand nzcv 15)))
(defun a64-ccmn-imm-x (rn imm5 nzcv cond)
  (declare (type u32 rn imm5 nzcv cond))
  (logior #xBA400800 (ash (logand imm5 31) 16) (ash cond 12) (ash rn 5) (logand nzcv 15)))
(defun a64-csel-x (rd rn rm cond)
  (declare (type u32 rd rn rm cond))
  (logior #x9A800000 (ash rm 16) (ash cond 12) (ash rn 5) rd))
(defun a64-csinc-x (rd rn rm cond)
  (declare (type u32 rd rn rm cond))
  (logior #x9A800400 (ash rm 16) (ash cond 12) (ash rn 5) rd))
(defun a64-csinv-x (rd rn rm cond)
  (declare (type u32 rd rn rm cond))
  (logior #xDA800000 (ash rm 16) (ash cond 12) (ash rn 5) rd))
(defun a64-csneg-x (rd rn rm cond)
  (declare (type u32 rd rn rm cond))
  (logior #xDA800400 (ash rm 16) (ash cond 12) (ash rn 5) rd))

;; Multiply / divide encoders
(defun a64-madd-x (rd rn rm ra)
  (declare (type u32 rd rn rm ra))
  (logior #x9B000000 (ash rm 16) (ash ra 10) (ash rn 5) rd))
(defun a64-msub-x (rd rn rm ra)
  (declare (type u32 rd rn rm ra))
  (logior #x9B008000 (ash rm 16) (ash ra 10) (ash rn 5) rd))
(defun a64-smaddl (rd rn rm ra)
  (declare (type u32 rd rn rm ra))
  (logior #x9B200000 (ash rm 16) (ash ra 10) (ash rn 5) rd))
(defun a64-umaddl (rd rn rm ra)
  (declare (type u32 rd rn rm ra))
  (logior #x9BA00000 (ash rm 16) (ash ra 10) (ash rn 5) rd))
(defun a64-smulh (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x9B407C00 (ash rm 16) (ash rn 5) rd))
(defun a64-umulh (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x9BC07C00 (ash rm 16) (ash rn 5) rd))
(defun a64-sdiv-w (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x1AC00C00 (ash rm 16) (ash rn 5) rd))
(defun a64-sdiv-x (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x9AC00C00 (ash rm 16) (ash rn 5) rd))
(defun a64-udiv-x (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x9AC00800 (ash rm 16) (ash rn 5) rd))

;; Bitfield & bit-reversal encoders
(defun a64-sbfm-w (rd rn immr imms)
  (declare (type u32 rd rn immr imms))
  (logior #x13000000 (ash (logand immr 63) 16) (ash (logand imms 63) 10) (ash rn 5) rd))
(defun a64-sbfm-x (rd rn immr imms)
  (declare (type u32 rd rn immr imms))
  (logior #x93400000 (ash (logand immr 63) 16) (ash (logand imms 63) 10) (ash rn 5) rd))
(defun a64-bfm-x (rd rn immr imms)
  (declare (type u32 rd rn immr imms))
  (logior #xB3400000 (ash (logand immr 63) 16) (ash (logand imms 63) 10) (ash rn 5) rd))
(defun a64-ubfm-x (rd rn immr imms)
  (declare (type u32 rd rn immr imms))
  (logior #xD3400000 (ash (logand immr 63) 16) (ash (logand imms 63) 10) (ash rn 5) rd))
(defun a64-extr-w (rd rn rm lsb)
  (declare (type u32 rd rn rm lsb))
  (logior #x13800000 (ash rm 16) (ash (logand lsb 63) 10) (ash rn 5) rd))
(defun a64-extr-x (rd rn rm lsb)
  (declare (type u32 rd rn rm lsb))
  (logior #x93C00000 (ash rm 16) (ash (logand lsb 63) 10) (ash rn 5) rd))
(defun a64-rbit-x (rd rn)
  (declare (type u32 rd rn))
  (logior #xDAC00000 (ash rn 5) rd))
(defun a64-rev-w (rd rn)
  (declare (type u32 rd rn))
  (logior #x5AC00800 (ash rn 5) rd))
(defun a64-rev-x (rd rn)
  (declare (type u32 rd rn))
  (logior #xDAC00C00 (ash rn 5) rd))
(defun a64-rev16-x (rd rn)
  (declare (type u32 rd rn))
  (logior #xDAC00400 (ash rn 5) rd))
(defun a64-rev32-x (rd rn)
  (declare (type u32 rd rn))
  (logior #xDAC00800 (ash rn 5) rd))
(defun a64-clz-w (rd rn)
  (declare (type u32 rd rn))
  (logior #x5AC01000 (ash rn 5) rd))
(defun a64-clz-x (rd rn)
  (declare (type u32 rd rn))
  (logior #xDAC01000 (ash rn 5) rd))
(defun a64-cls-w (rd rn)
  (declare (type u32 rd rn))
  (logior #x5AC01400 (ash rn 5) rd))
(defun a64-cls-x (rd rn)
  (declare (type u32 rd rn))
  (logior #xDAC01400 (ash rn 5) rd))

;; Exclusive pair encoders (64-bit pair = 128-bit)
(defun a64-ldxp-x (rt rt2 rn)
  (declare (type u32 rt rt2 rn))
  (logior #xC87F0000 (ash rt2 10) (ash rn 5) rt))
(defun a64-ldaxp-x (rt rt2 rn)
  (declare (type u32 rt rt2 rn))
  (logior #xC87F8000 (ash rt2 10) (ash rn 5) rt))
(defun a64-stxp-x (rs rt rt2 rn)
  (declare (type u32 rs rt rt2 rn))
  (logior #xC8200000 (ash rs 16) (ash rt2 10) (ash rn 5) rt))
(defun a64-stlxp-x (rs rt rt2 rn)
  (declare (type u32 rs rt rt2 rn))
  (logior #xC8208000 (ash rs 16) (ash rt2 10) (ash rn 5) rt))
(defun a64-clrex ()
  #xD5033F5F)

;; System register encoders
(defun a64-mrs-currentel (rt)   (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)      (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-cntfrq-el0 (rt)  (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-scr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-hcr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-vbar-el1 (rt)    (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)     (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)    (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181000 rt))
(defun a64-mrs-nzcv (rt)        (declare (type u32 rt)) (logior #xD53B4200 rt))
(defun a64-msr-nzcv (rt)        (declare (type u32 rt)) (logior #xD51B4200 rt))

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
  (dolist (hw '(1 2 3))
    (let ((chunk (logand (ash val (* -16 hw)) #xFFFF)))
      (when (/= chunk 0)
        (emit (a64-movk rd chunk hw))))))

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
  ;; TTBR0_EL1 (ASID=1): EL0 code/data/stack/shared + temp EL1 identity page
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+    +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+    +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 3 8))    (logior +el0-data-pa+  +pte-el0-ro-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8))    (logior +el0-stk-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8))    (logior +shared-pa+    +pte-el0-rw-ng+))
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+    +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+    +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot-pa+  +pte-el1-ro+))
  ;; TTBR1_EL1 (T1SZ=25): kernel high VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+      +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+      +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-boot-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8))  (logior #x80016000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+)))

(defun emit-el3 ()
  (emit-at +tzram-c0+)
  (emit-imm32 10 +sp-el3-c0+)
  (emit (a64-mov-sp 10))
  (emit (a64-mrs-currentel 10))
  (emit-imm32 23 +shared-pa+)
  (emit (a64-strw 10 23 +off-el3-cur+))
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

  ;; High-VA EL1h setup: install VBAR_EL1/SP_EL1, drop to EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit-imm64 10 +va-el0-sp+)
  (emit (a64-msr-sp-el0 10))
  (emit-imm32 10 +spsr-el0t+)
  (emit (a64-msr-spsr-el1 10))
  (emit-imm64 10 +va-el0-code+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; Tiny 1-instruction B stubs in VBAR_EL1 (all 16 slots branch to +va-el1-fault+)
  (dotimes (slot 16)
    (declare (type u32 slot))
    (let ((slot-va (+ +va-vbar-el1+ (* slot #x80))))
      (declare (type u64 slot-va))
      (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
      (emit (a64-b (ash (- +va-el1-fault+ slot-va) -2)))))

  ;; High-VA fault-park handler
  (emit-at +el1-fault-pa+)
  (emit-imm64 10 +va-shared+)
  (emit (a64-ldrw 11 10 +off-fault-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-fault-cnt+))
  (emit (a64-mrs-esr-el1 11))
  (emit (a64-strw 11 10 +off-fault-esr+))
  (emit +insn-dsb-ish+)
  (emit +insn-wfi+)
  (emit (a64-b -1)))

(defun emit-el0 ()
  (emit-at +el0-code-pa+)
  ;; x19 = EL0 shared mailbox VA
  (emit-imm64 19 +va-el0-shared+)
  ;; Record EL0 privilege level (0)
  (emit-imm32 20 0)
  (emit (a64-strw 20 19 +off-el0-cur+))

  ;; --------------------------------------------------------------------------
  ;; Part 1: Multi-precision & Conditional Ops
  ;; --------------------------------------------------------------------------
  ;; 128-bit add with carry: (1_00000002 : FFFFFFFFFFFFFFFF) + (3_00000004 : 1)
  (emit-imm64 0 #xFFFFFFFFFFFFFFFF)
  (emit-imm64 1 #x0000000100000002)
  (emit-imm64 2 #x0000000000000001)
  (emit-imm64 3 #x0000000300000004)
  (emit (a64-adds-x 4 0 2))
  (emit (a64-mrs-nzcv 6))
  (emit (a64-adcs-x 5 1 3))
  (emit (a64-mrs-nzcv 7))
  (emit (a64-strx 4 19 +off-p1-adds-lo+))
  (emit (a64-strx 5 19 +off-p1-adcs-hi+))
  (emit (a64-strw 6 19 +off-p1-adds-nzcv+))
  (emit (a64-strw 7 19 +off-p1-adcs-nzcv+))

  ;; 128-bit sub with borrow: (5 : 0) - (2 : 1)
  (emit-imm64 0 0)
  (emit-imm64 1 5)
  (emit-imm64 2 1)
  (emit-imm64 3 2)
  (emit (a64-subs-x 4 0 2))
  (emit (a64-mrs-nzcv 6))
  (emit (a64-sbcs-x 5 1 3))
  (emit (a64-mrs-nzcv 7))
  (emit (a64-strx 4 19 +off-p1-subs-lo+))
  (emit (a64-strx 5 19 +off-p1-sbcs-hi+))
  (emit (a64-strw 6 19 +off-p1-subs-nzcv+))
  (emit (a64-strw 7 19 +off-p1-sbcs-nzcv+))

  ;; ADC flag preservation (NZCV = #xA0000000, C=1)
  (emit-imm32 6 #xA0000000)
  (emit (a64-msr-nzcv 6))
  (emit-imm64 0 10)
  (emit-imm64 1 20)
  (emit (a64-adc-x 2 0 1))
  (emit (a64-mrs-nzcv 7))
  (emit (a64-strx 2 19 +off-p1-adc-res+))
  (emit (a64-strw 7 19 +off-p1-adc-nzcv+))

  ;; SBC flag preservation (NZCV = #x40000000, C=0)
  (emit-imm32 6 #x40000000)
  (emit (a64-msr-nzcv 6))
  (emit-imm64 0 10)
  (emit-imm64 1 3)
  (emit (a64-sbc-x 2 0 1))
  (emit (a64-mrs-nzcv 7))
  (emit (a64-strx 2 19 +off-p1-sbc-res+))
  (emit (a64-strw 7 19 +off-p1-sbc-nzcv+))

  ;; CCMP / CCMN (reg & imm, cond true & cond false)
  (emit-imm32 6 #x60000000) (emit (a64-msr-nzcv 6))
  (emit-imm64 0 10) (emit-imm64 1 10)
  (emit (a64-ccmp-reg-x 0 1 5 +cond-eq+))     ; true: 10-10=0 -> #x60000000
  (emit (a64-mrs-nzcv 7))
  (emit (a64-strw 7 19 +off-p1-ccmp-rt+))

  (emit-imm32 6 #x60000000) (emit (a64-msr-nzcv 6))
  (emit (a64-ccmp-imm-x 0 3 5 +cond-ne+))     ; false: nzcv=5 -> #x50000000
  (emit (a64-mrs-nzcv 7))
  (emit (a64-strw 7 19 +off-p1-ccmp-if+))

  (emit-imm32 6 #x60000000) (emit (a64-msr-nzcv 6))
  (emit-imm64 0 #xFFFFFFFFFFFFFFFB)           ; -5
  (emit (a64-ccmn-imm-x 0 5 3 +cond-eq+))     ; true: -5+5=0 -> #x60000000
  (emit (a64-mrs-nzcv 7))
  (emit (a64-strw 7 19 +off-p1-ccmn-it+))

  (emit-imm32 6 #x60000000) (emit (a64-msr-nzcv 6))
  (emit (a64-ccmn-reg-x 0 1 9 +cond-lt+))     ; false: nzcv=9 -> #x90000000
  (emit (a64-mrs-nzcv 7))
  (emit (a64-strw 7 19 +off-p1-ccmn-rf+))

  ;; CSEL / CSINC / CSINV / CSNEG (with Z=1 -> EQ true, NE false)
  (emit-imm32 6 #x40000000) (emit (a64-msr-nzcv 6))
  (emit-imm64 0 #x1234)
  (emit-imm64 1 #x0005)
  (emit (a64-csel-x  2 0 1 +cond-eq+)) (emit (a64-strx 2 19 +off-p1-csel-eq+))
  (emit (a64-csel-x  2 0 1 +cond-ne+)) (emit (a64-strx 2 19 +off-p1-csel-ne+))
  (emit (a64-csinc-x 2 0 1 +cond-ne+)) (emit (a64-strx 2 19 +off-p1-csinc-ne+))
  (emit (a64-csinv-x 2 0 1 +cond-ne+)) (emit (a64-strx 2 19 +off-p1-csinv-ne+))
  (emit (a64-csneg-x 2 0 1 +cond-ne+)) (emit (a64-strx 2 19 +off-p1-csneg-ne+))

  ;; --------------------------------------------------------------------------
  ;; Part 2: Multiply/Divide Edge Cases
  ;; --------------------------------------------------------------------------
  (emit-imm64 0 #xFFFFFFFFFFFFFFFF)
  (emit-imm64 1 #xFFFFFFFFFFFFFFFF)
  (emit (a64-umulh 2 0 1)) (emit (a64-strx 2 19 +off-p2-umulh+))
  (emit (a64-smulh 2 0 1)) (emit (a64-strx 2 19 +off-p2-smulh-neg+))

  (emit-imm64 0 #x8000000000000000)
  (emit-imm64 1 2)
  (emit (a64-smulh 2 0 1)) (emit (a64-strx 2 19 +off-p2-smulh-min2+))

  (emit-imm64 0 #xFFFFFFFF)
  (emit-imm64 1 50)
  (emit-imm64 2 100)
  (emit (a64-smaddl 3 0 1 2)) (emit (a64-strx 3 19 +off-p2-smaddl+))
  (emit-imm64 1 2)
  (emit (a64-umaddl 3 0 1 2)) (emit (a64-strx 3 19 +off-p2-umaddl+))

  (emit-imm64 0 6) (emit-imm64 1 9)
  (emit-imm64 2 7)   (emit (a64-madd-x 3 0 1 2)) (emit (a64-strx 3 19 +off-p2-madd+))
  (emit-imm64 2 100) (emit (a64-msub-x 3 0 1 2)) (emit (a64-strx 3 19 +off-p2-msub+))

  ;; SDIV / UDIV normal & div-by-0
  (emit-imm64 0 #xFFFFFFFFFFFFFF9C) ; -100
  (emit-imm64 1 7)
  (emit (a64-sdiv-x 2 0 1)) (emit (a64-strx 2 19 +off-p2-sdiv-norm+))
  (emit-imm64 0 100)
  (emit (a64-udiv-x 2 0 1)) (emit (a64-strx 2 19 +off-p2-udiv-norm+))

  (emit-imm64 0 12345) (emit-imm64 1 0)
  (emit (a64-sdiv-x 2 0 1)) (emit (a64-strx 2 19 +off-p2-sdiv-zero+))
  (emit (a64-udiv-x 2 0 1)) (emit (a64-strx 2 19 +off-p2-udiv-zero+))

  ;; INT64_MIN / -1 and INT32_MIN / -1 (must wrap without trapping!)
  (emit-imm64 0 #x8000000000000000)
  (emit-imm64 1 #xFFFFFFFFFFFFFFFF)
  (emit (a64-sdiv-x 2 0 1)) (emit (a64-strx 2 19 +off-p2-sdiv-min64+))

  (emit-imm32 0 #x80000000)
  (emit-imm32 1 #xFFFFFFFF)
  (emit (a64-sdiv-w 2 0 1)) (emit (a64-strw 2 19 +off-p2-sdiv-min32+))

  ;; --------------------------------------------------------------------------
  ;; Part 3: Bitfields & Bit-Reversal
  ;; --------------------------------------------------------------------------
  (emit-imm64 0 #x000000000000F0A5)
  (emit (a64-sbfm-x 1 0 4 15)) (emit (a64-strx 1 19 +off-p3-sbfm64+))
  (emit (a64-ubfm-x 1 0 4 15)) (emit (a64-strx 1 19 +off-p3-ubfm64+))

  (emit-imm64 1 #x1122334455667788)
  (emit-imm64 0 #x000000000000ABCD)
  (emit (a64-bfm-x  1 0 48 15)) (emit (a64-strx 1 19 +off-p3-bfm64+))

  (emit-imm32 0 #x00000080)
  (emit (a64-sbfm-w 1 0 0 7)) (emit (a64-strw 1 19 +off-p3-sbfm32+))

  (emit-imm64 0 #x1122334455667788)
  (emit-imm64 1 #xAABBCCDDEEFF0011)
  (emit (a64-extr-x 2 0 1 16)) (emit (a64-strx 2 19 +off-p3-extr64+))
  (emit-imm32 0 #x12345678)
  (emit (a64-extr-w 2 0 0 8))  (emit (a64-strw 2 19 +off-p3-extr32+))

  (emit-imm64 0 #x00000000000000F0)
  (emit (a64-rbit-x 1 0)) (emit (a64-strx 1 19 +off-p3-rbit64+))

  (emit-imm64 0 #x0102030405060708)
  (emit (a64-rev-x   1 0)) (emit (a64-strx 1 19 +off-p3-rev64+))
  (emit (a64-rev16-x 1 0)) (emit (a64-strx 1 19 +off-p3-rev16-64+))
  (emit (a64-rev32-x 1 0)) (emit (a64-strx 1 19 +off-p3-rev32-64+))
  (emit-imm32 0 #x01020304)
  (emit (a64-rev-w   1 0)) (emit (a64-strw 1 19 +off-p3-rev32+))

  (emit-imm64 0 0)
  (emit (a64-clz-x 1 0)) (emit (a64-strw 1 19 +off-p3-clz64-0+))
  (emit (a64-clz-w 1 0)) (emit (a64-strw 1 19 +off-p3-clz32-0+))
  (emit (a64-cls-x 1 0)) (emit (a64-strw 1 19 +off-p3-cls64-0+))
  (emit (a64-cls-w 1 0)) (emit (a64-strw 1 19 +off-p3-cls32-0+))

  (emit-imm64 0 #x0000000000000008)
  (emit (a64-clz-x 1 0)) (emit (a64-strw 1 19 +off-p3-clz64-v+))
  (emit (a64-cls-x 1 0)) (emit (a64-strw 1 19 +off-p3-cls64-v+))
  (emit-imm32 0 #x00010000)
  (emit (a64-clz-w 1 0)) (emit (a64-strw 1 19 +off-p3-clz32-v+))

  (emit-imm64 0 #xFFFFFFFFFFFFFFFF)
  (emit (a64-cls-x 1 0)) (emit (a64-strw 1 19 +off-p3-cls64-m1+))
  (emit (a64-cls-w 1 0)) (emit (a64-strw 1 19 +off-p3-cls32-m1+))

  ;; --------------------------------------------------------------------------
  ;; Part 4: 128-bit Exclusive Pairs (LDXP/STXP, LDAXP/CLREX/STLXP)
  ;; --------------------------------------------------------------------------
  (emit (a64-addx-imm 10 19 +off-p4-excl-buf+))
  ;; Uncontended LDXP + STXP -> status=0, memory updated
  (emit (a64-ldxp-x 0 1 10))
  (emit (a64-strx 0 19 +off-p4-ldxp-lo+))
  (emit (a64-strx 1 19 +off-p4-ldxp-hi+))
  (emit-imm64 2 #xAAAABBBBCCCCDDDD)
  (emit-imm64 3 #xEEEEFFFF00001111)
  (emit (a64-stxp-x 4 2 3 10))
  (emit (a64-strw 4 19 +off-p4-stxp-st+))

  ;; LDAXP + CLREX + STLXP -> status=1, memory untouched
  (emit (a64-ldaxp-x 0 1 10))
  (emit (a64-strx 0 19 +off-p4-ldaxp-lo+))
  (emit (a64-strx 1 19 +off-p4-ldaxp-hi+))
  (emit (a64-clrex))
  (emit-imm64 2 #xDEADBEEFDEADBEEF)
  (emit-imm64 3 #xCAFEBABECAFEBABE)
  (emit (a64-stlxp-x 4 2 3 10))
  (emit (a64-strw 4 19 +off-p4-stlxp-st+))

  ;; Completion marker and park
  (emit-imm32 20 +done-mark+)
  (emit (a64-strw 20 19 +off-done+))
  (emit (a64-b 0)))

(defun test-horizon-el0-alu-bitfield-excl-slice214 ()
  (sys.nx.soc:soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  ;; Zero shared mailbox page region (1024 bytes)
  (dotimes (i 256)
    (w32 (+ +shared-pa+ (* i 4)) 0))

  ;; Seed 128-bit exclusive pair buffer
  (w64 (+ +shared-pa+ +off-p4-excl-buf+)     #x1111222233334444)
  (w64 (+ +shared-pa+ +off-p4-excl-buf+ 8)   #x5555666677778888)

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
    (loop while (and (< steps 6000)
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
  (check "Part 1: 128-bit ADDS/ADCS & SUBS/SBCS with carry/borrow"
         (list (r64 (+ +shared-pa+ +off-p1-adds-lo+))
               (r64 (+ +shared-pa+ +off-p1-adcs-hi+))
               (r32 (+ +shared-pa+ +off-p1-adds-nzcv+))
               (r32 (+ +shared-pa+ +off-p1-adcs-nzcv+))
               (r64 (+ +shared-pa+ +off-p1-subs-lo+))
               (r64 (+ +shared-pa+ +off-p1-sbcs-hi+))
               (r32 (+ +shared-pa+ +off-p1-subs-nzcv+))
               (r32 (+ +shared-pa+ +off-p1-sbcs-nzcv+)))
         '(0 #x0000000400000007 #x60000000 0
           #xFFFFFFFFFFFFFFFF 2 #x80000000 #x20000000))
  (check "Part 1: ADC/SBC flag preservation"
         (list (r64 (+ +shared-pa+ +off-p1-adc-res+))
               (r32 (+ +shared-pa+ +off-p1-adc-nzcv+))
               (r64 (+ +shared-pa+ +off-p1-sbc-res+))
               (r32 (+ +shared-pa+ +off-p1-sbc-nzcv+)))
         '(31 #xA0000000 6 #x40000000))
  (check "Part 1: CCMP/CCMN (reg & imm) & CSEL/CSINC/CSINV/CSNEG"
         (list (r32 (+ +shared-pa+ +off-p1-ccmp-rt+))
               (r32 (+ +shared-pa+ +off-p1-ccmp-if+))
               (r32 (+ +shared-pa+ +off-p1-ccmn-it+))
               (r32 (+ +shared-pa+ +off-p1-ccmn-rf+))
               (r64 (+ +shared-pa+ +off-p1-csel-eq+))
               (r64 (+ +shared-pa+ +off-p1-csel-ne+))
               (r64 (+ +shared-pa+ +off-p1-csinc-ne+))
               (r64 (+ +shared-pa+ +off-p1-csinv-ne+))
               (r64 (+ +shared-pa+ +off-p1-csneg-ne+)))
         '(#x60000000 #x50000000 #x60000000 #x90000000
           #x1234 5 6 #xFFFFFFFFFFFFFFFA #xFFFFFFFFFFFFFFFB))
  (check "Part 2: UMULH/SMULH & SMADDL/UMADDL/MADD/MSUB"
         (list (r64 (+ +shared-pa+ +off-p2-umulh+))
               (r64 (+ +shared-pa+ +off-p2-smulh-neg+))
               (r64 (+ +shared-pa+ +off-p2-smulh-min2+))
               (r64 (+ +shared-pa+ +off-p2-smaddl+))
               (r64 (+ +shared-pa+ +off-p2-umaddl+))
               (r64 (+ +shared-pa+ +off-p2-madd+))
               (r64 (+ +shared-pa+ +off-p2-msub+)))
         '(#xFFFFFFFFFFFFFFFE 0 #xFFFFFFFFFFFFFFFF
           50 #x0000000200000062 61 46))
  (check "Part 2: SDIV/UDIV normal, div-by-0, INT64_MIN/-1 & INT32_MIN/-1"
         (list (r64 (+ +shared-pa+ +off-p2-sdiv-norm+))
               (r64 (+ +shared-pa+ +off-p2-udiv-norm+))
               (r64 (+ +shared-pa+ +off-p2-sdiv-zero+))
               (r64 (+ +shared-pa+ +off-p2-udiv-zero+))
               (r64 (+ +shared-pa+ +off-p2-sdiv-min64+))
               (r32 (+ +shared-pa+ +off-p2-sdiv-min32+)))
         '(#xFFFFFFFFFFFFFFF2 14 0 0 #x8000000000000000 #x80000000))
  (check "Part 3: SBFM/UBFM/BFM & EXTR (64/32)"
         (list (r64 (+ +shared-pa+ +off-p3-sbfm64+))
               (r64 (+ +shared-pa+ +off-p3-ubfm64+))
               (r64 (+ +shared-pa+ +off-p3-bfm64+))
               (r32 (+ +shared-pa+ +off-p3-sbfm32+))
               (r64 (+ +shared-pa+ +off-p3-extr64+))
               (r32 (+ +shared-pa+ +off-p3-extr32+)))
         '(#xFFFFFFFFFFFFFF0A #x0000000000000F0A #x11223344ABCD7788
           #xFFFFFF80 #x7788AABBCCDDEEFF #x78123456))
  (check "Part 3: RBIT/REV/REV16/REV32 & CLZ/CLS edge cases"
         (list (r64 (+ +shared-pa+ +off-p3-rbit64+))
               (r64 (+ +shared-pa+ +off-p3-rev64+))
               (r32 (+ +shared-pa+ +off-p3-rev32+))
               (r64 (+ +shared-pa+ +off-p3-rev16-64+))
               (r64 (+ +shared-pa+ +off-p3-rev32-64+))
               (r32 (+ +shared-pa+ +off-p3-clz64-0+))
               (r32 (+ +shared-pa+ +off-p3-clz64-v+))
               (r32 (+ +shared-pa+ +off-p3-clz32-0+))
               (r32 (+ +shared-pa+ +off-p3-clz32-v+))
               (r32 (+ +shared-pa+ +off-p3-cls64-0+))
               (r32 (+ +shared-pa+ +off-p3-cls64-m1+))
               (r32 (+ +shared-pa+ +off-p3-cls64-v+))
               (r32 (+ +shared-pa+ +off-p3-cls32-0+))
               (r32 (+ +shared-pa+ +off-p3-cls32-m1+)))
         '(#x0F00000000000000 #x0807060504030201 #x04030201
           #x0201040306050807 #x0403020108070605
           64 60 32 15 63 63 59 31 31))
  (check "Part 4: 128-bit LDXP+STXP succeed & LDAXP+CLREX+STLXP fail untouched"
         (list (r64 (+ +shared-pa+ +off-p4-ldxp-lo+))
               (r64 (+ +shared-pa+ +off-p4-ldxp-hi+))
               (r32 (+ +shared-pa+ +off-p4-stxp-st+))
               (r64 (+ +shared-pa+ +off-p4-ldaxp-lo+))
               (r64 (+ +shared-pa+ +off-p4-ldaxp-hi+))
               (r32 (+ +shared-pa+ +off-p4-stlxp-st+))
               (r64 (+ +shared-pa+ +off-p4-excl-buf+))
               (r64 (+ +shared-pa+ +off-p4-excl-buf+ 8)))
         '(#x1111222233334444 #x5555666677778888 0
           #xAAAABBBBCCCCDDDD #xEEEEFFFF00001111 1
           #xAAAABBBBCCCCDDDD #xEEEEFFFF00001111))
  (check "zero unexpected EL1 faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el0-alu-bitfield-excl-slice214)
(format t "nx_horizon_el0_alu_bitfield_excl_slice214: all passed~%")
