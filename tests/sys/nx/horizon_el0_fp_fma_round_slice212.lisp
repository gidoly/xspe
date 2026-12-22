;;;; horizon_el0_fp_fma_round_slice212.lisp - Slice 212: Horizon OS
;;;;   Live EL0t IEEE-754 FP64/FP32 FMA, FPCR Rounding Modes (RN/RP/RM/RZ),
;;;;   Directed FRINT*, FMAX/FMIN/FMAXNM/FMINNM, Conversions & FPSR Flags.
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures CNTFRQ_EL0=19200000, HCR_EL2.RW=1, SCR_EL3=#x501.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots).
;;;;     - Enables CPACR_EL1.FPEN=11 (#x300000) + ISB.
;;;;     - Installs tiny 1-instruction B stubs in VBAR_EL1 (+va-vbar-el1+).
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0).
;;;;   - NS EL0t:
;;;;     - Part 1: FMADD/FMSUB/FNMADD/FNMSUB in FP64 & FP32 including exact
;;;;       cancellation cases where fused rounding differs from FMUL+FADD.
;;;;     - Part 2: FPCR RMode (RN/RP/RM/RZ) via MSR/MRS FPCR with FDIV.D
;;;;       (1.0/3.0, -1.0/3.0) and FRINTI.D (1.5, -1.5).
;;;;     - Part 3: FRINTN/FRINTP/FRINTM/FRINTZ/FRINTA on +/-1.5 and +/-2.5.
;;;;     - Part 4: FMAX/FMIN/FMAXNM/FMINNM with QNaN and -0.0 vs +0.0.
;;;;     - Part 5: FCVT S<->D, SCVTF/UCVTF (32/64-bit), FCVTZS/FCVTZU
;;;;       including overflow/negative/NaN saturation.
;;;;     - Part 6: FPSR cumulative exception flags (IOC, DZC, OFC, UFC, IXC)
;;;;       individually and accumulated.
;;;;     - Writes +done-mark+ (#xD2120000) and parks.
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
(defconstant +cpacr-fpen-on+   #x00300000) ; FPEN = 0b11
(defconstant +done-mark+       #xD2120000)

;; FPCR RMode values (bits [23:22])
(defconstant +fpcr-rn+         #x00000000)
(defconstant +fpcr-rp+         #x00400000)
(defconstant +fpcr-rm+         #x00800000)
(defconstant +fpcr-rz+         #x00C00000)

;; IEEE-754 FP64 bit-pattern constants
(defconstant +d-pzero+         #x0000000000000000)
(defconstant +d-nzero+         #x8000000000000000)
(defconstant +d-one+           #x3FF0000000000000)
(defconstant +d-neg-one+       #xBFF0000000000000)
(defconstant +d-one-p-eps+     #x3FF0000000000001) ; 1.0 + 2^-52
(defconstant +d-one-m-eps+     #x3FEFFFFFFFFFFFFE) ; 1.0 - 2^-52
(defconstant +d-neg-2m104+     #xB970000000000000) ; -2^-104
(defconstant +d-pos-2m104+     #x3970000000000000) ; +2^-104
(defconstant +d-three+         #x4008000000000000)
(defconstant +d-neg-three+     #xC008000000000000)
(defconstant +d-two+           #x4000000000000000)
(defconstant +d-neg-two+       #xC000000000000000)
(defconstant +d-1p5+           #x3FF8000000000000)
(defconstant +d-n1p5+          #xBFF8000000000000)
(defconstant +d-2p5+           #x4004000000000000)
(defconstant +d-n2p5+          #xC004000000000000)
(defconstant +d-3p75+          #x400E000000000000)
(defconstant +d-n3p75+         #xC00E000000000000)
(defconstant +d-neg-42+        #xC045000000000000)
(defconstant +d-2p64+          #x43F0000000000000)
(defconstant +d-1e20+          #x4415AF1D78B58C40)
(defconstant +d-n1e20+         #xC415AF1D78B58C40)
(defconstant +d-1e308+         #x7FE1CCF385EBC8A0)
(defconstant +d-min-norm+      #x0010000000000000) ; 2^-1022
(defconstant +d-sub-third+     #x0005555555555555) ; 2^-1022 / 3.0
(defconstant +d-pinf+          #x7FF0000000000000)
(defconstant +d-qnan+          #x7FF8000000000000)
(defconstant +d-third-lo+      #x3FD5555555555555)
(defconstant +d-third-hi+      #x3FD5555555555556)
(defconstant +d-nthirt-hi+     #xBFD5555555555555)
(defconstant +d-nthirt-lo+     #xBFD5555555555556)

;; IEEE-754 FP32 bit-pattern constants
(defconstant +s-pzero+         #x00000000)
(defconstant +s-one+           #x3F800000)
(defconstant +s-neg-one+       #xBF800000)
(defconstant +s-one-p-eps+     #x3F800001) ; 1.0f + 2^-23
(defconstant +s-one-m-eps+     #x3F7FFFFE) ; 1.0f - 2^-23
(defconstant +s-neg-2m46+      #xA8800000) ; -2^-46
(defconstant +s-pos-2m46+      #x28800000) ; +2^-46
(defconstant +s-1p5+           #x3FC00000)
(defconstant +s-7+             #x40E00000)
(defconstant +s-neg-7+         #xC0E00000)

;; Shared RAM mailbox (+shared-pa+ / +va-el0-shared+) offsets
;; Part 1: FMA
(defconstant +off-fma-d-fmadd+     #x000)
(defconstant +off-fma-d-unfused+   #x008)
(defconstant +off-fma-d-fmsub+     #x010)
(defconstant +off-fma-d-fnmadd+    #x018)
(defconstant +off-fma-d-fnmsub+    #x020)
(defconstant +off-fma-s-fmadd+     #x028)
(defconstant +off-fma-s-unfused+   #x02C)
(defconstant +off-fma-s-fmsub+     #x030)
(defconstant +off-fma-s-fnmadd+    #x034)
(defconstant +off-fma-s-fnmsub+    #x038)

;; Part 2: FPCR rounding modes (4 modes x 4 u64 results + 4 u32 readbacks)
(defconstant +off-rm-base+         #x040) ; 4 modes * 32 bytes = #x080 (#x040..#x0BF)
(defconstant +off-fpcr-rb+         #x0C0) ; 4 * u32 (#x0C0..#x0CF)

;; Part 3: FRINT* (5 ops x 4 inputs x 8 bytes = #x0A0, #x0E0..#x17F)
(defconstant +off-frint-base+      #x0E0)

;; Part 4: FMAX/FMIN/FMAXNM/FMINNM (8 * u64 = #x040, #x180..#x1BF)
(defconstant +off-minmax-base+     #x180)

;; Part 5: Conversions (#x1C0..#x21F)
(defconstant +off-cvt-s2d+         #x1C0) ; u64
(defconstant +off-cvt-d2s+         #x1C8) ; u32
(defconstant +off-cvt-scvtf-dx+    #x1D0) ; u64
(defconstant +off-cvt-ucvtf-dx+    #x1D8) ; u64
(defconstant +off-cvt-scvtf-sw+    #x1E0) ; u32
(defconstant +off-cvt-ucvtf-sw+    #x1E4) ; u32
(defconstant +off-cvt-fcvtzs-xd+   #x1E8) ; u64
(defconstant +off-cvt-fcvtzu-xd+   #x1F0) ; u64
(defconstant +off-cvt-sat-s-pos+   #x1F8) ; u32
(defconstant +off-cvt-sat-s-neg+   #x1FC) ; u32
(defconstant +off-cvt-sat-s-nan+   #x200) ; u32
(defconstant +off-cvt-sat-u-neg+   #x204) ; u32
(defconstant +off-cvt-sat-u-pos+   #x208) ; u32

;; Part 6: FPSR cumulative exception flags (#x220..#x25F)
(defconstant +off-fpsr-clr+        #x220) ; u32
(defconstant +off-fpsr-dzc+        #x224) ; u32
(defconstant +off-fpsr-ioc+        #x228) ; u32
(defconstant +off-fpsr-ixc+        #x22C) ; u32
(defconstant +off-fpsr-ofc+        #x230) ; u32
(defconstant +off-fpsr-ufc+        #x234) ; u32
(defconstant +off-fpsr-cum+        #x238) ; u32
(defconstant +off-fpsr-div0-res+   #x240) ; u64
(defconstant +off-fpsr-inv-res+    #x248) ; u64
(defconstant +off-fpsr-ovf-res+    #x250) ; u64
(defconstant +off-fpsr-udf-res+    #x258) ; u64

;; Bookkeeping
(defconstant +off-el3-cur+         #x280)
(defconstant +off-el1-cur+         #x284)
(defconstant +off-el0-cur+         #x288)
(defconstant +off-fault-cnt+       #x28C)
(defconstant +off-fault-esr+       #x290)
(defconstant +off-done+            #x294)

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

;; Minimal AArch64 integer & system encoders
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
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))

;; System register encoders
(defun a64-mrs-currentel (rt)   (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)      (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-cntfrq-el0 (rt)  (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-scr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-hcr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-cpacr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181040 rt))
(defun a64-msr-vbar-el1 (rt)    (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)     (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)    (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181000 rt))
(defun a64-mrs-fpcr (rt)        (declare (type u32 rt)) (logior #xD53B4400 rt))
(defun a64-msr-fpcr (rt)        (declare (type u32 rt)) (logior #xD51B4400 rt))
(defun a64-mrs-fpsr (rt)        (declare (type u32 rt)) (logior #xD53B4420 rt))
(defun a64-msr-fpsr (rt)        (declare (type u32 rt)) (logior #xD51B4420 rt))

;; Scalar FP load/store & FMOV
(defun a64-str-d (dt rn off)
  (declare (type u32 dt rn off))
  (logior #xFD000000 (ash (ash off -3) 10) (ash rn 5) dt))
(defun a64-str-s (st rn off)
  (declare (type u32 st rn off))
  (logior #xBD000000 (ash (ash off -2) 10) (ash rn 5) st))
(defun a64-fmov-x2d (dd xn)
  (declare (type u32 dd xn))
  (logior #x9E670000 (ash xn 5) dd))
(defun a64-fmov-w2s (sd wn)
  (declare (type u32 sd wn))
  (logior #x1E270000 (ash wn 5) sd))

;; FP 3-source FMA (Rd = (+/-Ra) + (+/-Rn)*Rm)
(defun a64-fmadd-d (dd dn dm da)
  (declare (type u32 dd dn dm da))
  (logior #x1F400000 (ash dm 16) (ash da 10) (ash dn 5) dd))
(defun a64-fmsub-d (dd dn dm da)
  (declare (type u32 dd dn dm da))
  (logior #x1F408000 (ash dm 16) (ash da 10) (ash dn 5) dd))
(defun a64-fnmadd-d (dd dn dm da)
  (declare (type u32 dd dn dm da))
  (logior #x1F600000 (ash dm 16) (ash da 10) (ash dn 5) dd))
(defun a64-fnmsub-d (dd dn dm da)
  (declare (type u32 dd dn dm da))
  (logior #x1F608000 (ash dm 16) (ash da 10) (ash dn 5) dd))
(defun a64-fmadd-s (sd sn sm sa)
  (declare (type u32 sd sn sm sa))
  (logior #x1F000000 (ash sm 16) (ash sa 10) (ash sn 5) sd))
(defun a64-fmsub-s (sd sn sm sa)
  (declare (type u32 sd sn sm sa))
  (logior #x1F008000 (ash sm 16) (ash sa 10) (ash sn 5) sd))
(defun a64-fnmadd-s (sd sn sm sa)
  (declare (type u32 sd sn sm sa))
  (logior #x1F200000 (ash sm 16) (ash sa 10) (ash sn 5) sd))
(defun a64-fnmsub-s (sd sn sm sa)
  (declare (type u32 sd sn sm sa))
  (logior #x1F208000 (ash sm 16) (ash sa 10) (ash sn 5) sd))

;; FP 2-source
(defun a64-fmul-d (dd dn dm)
  (declare (type u32 dd dn dm))
  (logior #x1E600800 (ash dm 16) (ash dn 5) dd))
(defun a64-fdiv-d (dd dn dm)
  (declare (type u32 dd dn dm))
  (logior #x1E601800 (ash dm 16) (ash dn 5) dd))
(defun a64-fadd-d (dd dn dm)
  (declare (type u32 dd dn dm))
  (logior #x1E602800 (ash dm 16) (ash dn 5) dd))
(defun a64-fmax-d (dd dn dm)
  (declare (type u32 dd dn dm))
  (logior #x1E604800 (ash dm 16) (ash dn 5) dd))
(defun a64-fmin-d (dd dn dm)
  (declare (type u32 dd dn dm))
  (logior #x1E605800 (ash dm 16) (ash dn 5) dd))
(defun a64-fmaxnm-d (dd dn dm)
  (declare (type u32 dd dn dm))
  (logior #x1E606800 (ash dm 16) (ash dn 5) dd))
(defun a64-fminnm-d (dd dn dm)
  (declare (type u32 dd dn dm))
  (logior #x1E607800 (ash dm 16) (ash dn 5) dd))
(defun a64-fmul-s (sd sn sm)
  (declare (type u32 sd sn sm))
  (logior #x1E200800 (ash sm 16) (ash sn 5) sd))
(defun a64-fadd-s (sd sn sm)
  (declare (type u32 sd sn sm))
  (logior #x1E202800 (ash sm 16) (ash sn 5) sd))

;; FP 1-source (FCVT, FRINT*)
(defun a64-fcvt-d-s (dd sn)
  (declare (type u32 dd sn))
  (logior #x1E22C000 (ash sn 5) dd))
(defun a64-fcvt-s-d (sd dn)
  (declare (type u32 sd dn))
  (logior #x1E624000 (ash dn 5) sd))
(defun a64-frintn-d (dd dn) (declare (type u32 dd dn)) (logior #x1E644000 (ash dn 5) dd))
(defun a64-frintp-d (dd dn) (declare (type u32 dd dn)) (logior #x1E64C000 (ash dn 5) dd))
(defun a64-frintm-d (dd dn) (declare (type u32 dd dn)) (logior #x1E654000 (ash dn 5) dd))
(defun a64-frintz-d (dd dn) (declare (type u32 dd dn)) (logior #x1E65C000 (ash dn 5) dd))
(defun a64-frinta-d (dd dn) (declare (type u32 dd dn)) (logior #x1E664000 (ash dn 5) dd))
(defun a64-frinti-d (dd dn) (declare (type u32 dd dn)) (logior #x1E67C000 (ash dn 5) dd))

;; FP <-> integer conversions
(defun a64-scvtf-d-x (dd xn)  (declare (type u32 dd xn)) (logior #x9E620000 (ash xn 5) dd))
(defun a64-ucvtf-d-x (dd xn)  (declare (type u32 dd xn)) (logior #x9E630000 (ash xn 5) dd))
(defun a64-scvtf-s-w (sd wn)  (declare (type u32 sd wn)) (logior #x1E220000 (ash wn 5) sd))
(defun a64-ucvtf-s-w (sd wn)  (declare (type u32 sd wn)) (logior #x1E230000 (ash wn 5) sd))
(defun a64-fcvtzs-x-d (xd dn) (declare (type u32 xd dn)) (logior #x9E780000 (ash dn 5) xd))
(defun a64-fcvtzu-x-d (xd dn) (declare (type u32 xd dn)) (logior #x9E790000 (ash dn 5) xd))
(defun a64-fcvtzs-w-d (wd dn) (declare (type u32 wd dn)) (logior #x1E780000 (ash dn 5) wd))
(defun a64-fcvtzu-w-d (wd dn) (declare (type u32 wd dn)) (logior #x1E790000 (ash dn 5) wd))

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

(defun emit-load-d (dt val)
  (declare (type u32 dt) (type u64 val))
  (emit-imm64 10 val)
  (emit (a64-fmov-x2d dt 10)))

(defun emit-load-s (st val)
  (declare (type u32 st val))
  (emit-imm32 10 val)
  (emit (a64-fmov-w2s st 10)))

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

  ;; High-VA EL1h setup: install VBAR_EL1/SP_EL1, enable CPACR_EL1.FPEN=11, drop to EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit-imm32 10 +cpacr-fpen-on+)
  (emit (a64-msr-cpacr-el1 10))
  (emit +insn-isb+)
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
  ;; Record EL0 privilege level (0) without executing MRS CurrentEL at EL0
  (emit-imm32 20 0)
  (emit (a64-strw 20 19 +off-el0-cur+))

  ;; Ensure clean FPCR = 0 (RN), FPSR = 0
  (emit-imm32 10 +fpcr-rn+)
  (emit (a64-msr-fpcr 10))
  (emit-imm32 10 0)
  (emit (a64-msr-fpsr 10))

  ;; --------------------------------------------------------------------------
  ;; Part 1: IEEE-754 FMA (FMADD/FMSUB/FNMADD/FNMSUB) in FP64 & FP32
  ;; --------------------------------------------------------------------------
  (emit-load-d 0 +d-one-p-eps+)
  (emit-load-d 1 +d-one-m-eps+)
  (emit-load-d 2 +d-neg-one+)
  (emit-load-d 3 +d-one+)
  ;; FMADD.D: -1.0 + (1+2^-52)*(1-2^-52) = -2^-104 (exact)
  (emit (a64-fmadd-d 4 0 1 2))
  (emit (a64-str-d 4 19 +off-fma-d-fmadd+))
  ;; Unfused FMUL.D + FADD.D: +0.0
  (emit (a64-fmul-d 5 0 1))
  (emit (a64-fadd-d 5 5 2))
  (emit (a64-str-d 5 19 +off-fma-d-unfused+))
  ;; FMSUB.D: 1.0 - (1+2^-52)*(1-2^-52) = +2^-104
  (emit (a64-fmsub-d 6 0 1 3))
  (emit (a64-str-d 6 19 +off-fma-d-fmsub+))
  ;; FNMADD.D: -(-1.0 + (1+2^-52)*(1-2^-52)) = +2^-104
  (emit (a64-fnmadd-d 7 0 1 2))
  (emit (a64-str-d 7 19 +off-fma-d-fnmadd+))
  ;; FNMSUB.D: (1+2^-52)*(1-2^-52) - 1.0 = -2^-104
  (emit (a64-fnmsub-d 8 0 1 3))
  (emit (a64-str-d 8 19 +off-fma-d-fnmsub+))

  ;; FP32 exact cancellation: (1+2^-23)*(1-2^-23) - 1 = -2^-46
  (emit-load-s 0 +s-one-p-eps+)
  (emit-load-s 1 +s-one-m-eps+)
  (emit-load-s 2 +s-neg-one+)
  (emit-load-s 3 +s-one+)
  (emit (a64-fmadd-s 4 0 1 2))
  (emit (a64-str-s 4 19 +off-fma-s-fmadd+))
  (emit (a64-fmul-s 5 0 1))
  (emit (a64-fadd-s 5 5 2))
  (emit (a64-str-s 5 19 +off-fma-s-unfused+))
  (emit (a64-fmsub-s 6 0 1 3))
  (emit (a64-str-s 6 19 +off-fma-s-fmsub+))
  (emit (a64-fnmadd-s 7 0 1 2))
  (emit (a64-str-s 7 19 +off-fma-s-fnmadd+))
  (emit (a64-fnmsub-s 8 0 1 3))
  (emit (a64-str-s 8 19 +off-fma-s-fnmsub+))

  ;; --------------------------------------------------------------------------
  ;; Part 2: FPCR Rounding Modes (RN/RP/RM/RZ) with FDIV.D & FRINTI.D
  ;; --------------------------------------------------------------------------
  (emit-load-d 0 +d-one+)
  (emit-load-d 1 +d-neg-one+)
  (emit-load-d 2 +d-three+)
  (emit-load-d 3 +d-1p5+)
  (emit-load-d 4 +d-n1p5+)
  (let ((modes (list +fpcr-rn+ +fpcr-rp+ +fpcr-rm+ +fpcr-rz+)))
    (loop for fpcr-val in modes for idx from 0 do
      (let ((base (+ +off-rm-base+ (* idx 32))))
        (emit-imm32 10 fpcr-val)
        (emit (a64-msr-fpcr 10))
        (emit (a64-mrs-fpcr 11))
        (emit (a64-strw 11 19 (+ +off-fpcr-rb+ (* idx 4))))
        (emit (a64-fdiv-d 10 0 2))
        (emit (a64-str-d 10 19 base))
        (emit (a64-fdiv-d 11 1 2))
        (emit (a64-str-d 11 19 (+ base 8)))
        (emit (a64-frinti-d 12 3))
        (emit (a64-str-d 12 19 (+ base 16)))
        (emit (a64-frinti-d 13 4))
        (emit (a64-str-d 13 19 (+ base 24))))))
  ;; Restore FPCR to RN
  (emit-imm32 10 +fpcr-rn+)
  (emit (a64-msr-fpcr 10))

  ;; --------------------------------------------------------------------------
  ;; Part 3: Directed Rounding FRINTN/FRINTP/FRINTM/FRINTZ/FRINTA on +/-1.5, +/-2.5
  ;; --------------------------------------------------------------------------
  (emit-load-d 0 +d-1p5+)
  (emit-load-d 1 +d-n1p5+)
  (emit-load-d 2 +d-2p5+)
  (emit-load-d 3 +d-n2p5+)
  (let ((ops (list #'a64-frintn-d #'a64-frintp-d #'a64-frintm-d #'a64-frintz-d #'a64-frinta-d)))
    (loop for op in ops for oidx from 0 do
      (dotimes (i 4)
        (emit (funcall op (+ 4 i) i))
        (emit (a64-str-d (+ 4 i) 19 (+ +off-frint-base+ (* oidx 32) (* i 8)))))))

  ;; --------------------------------------------------------------------------
  ;; Part 4: FMAX / FMIN / FMAXNM / FMINNM with QNaN and -0.0 / +0.0
  ;; --------------------------------------------------------------------------
  (emit-load-d 0 +d-qnan+)
  (emit-load-d 1 +d-2p5+)
  (emit-load-d 2 +d-nzero+)
  (emit-load-d 3 +d-pzero+)
  (emit (a64-fmax-d 4 0 1))   (emit (a64-str-d 4 19 (+ +off-minmax-base+ 0)))
  (emit (a64-fmin-d 5 0 1))   (emit (a64-str-d 5 19 (+ +off-minmax-base+ 8)))
  (emit (a64-fmaxnm-d 6 0 1)) (emit (a64-str-d 6 19 (+ +off-minmax-base+ 16)))
  (emit (a64-fminnm-d 7 1 0)) (emit (a64-str-d 7 19 (+ +off-minmax-base+ 24)))
  (emit (a64-fmax-d 8 2 3))   (emit (a64-str-d 8 19 (+ +off-minmax-base+ 32)))
  (emit (a64-fmin-d 9 2 3))   (emit (a64-str-d 9 19 (+ +off-minmax-base+ 40)))
  (emit (a64-fmaxnm-d 10 2 3)) (emit (a64-str-d 10 19 (+ +off-minmax-base+ 48)))
  (emit (a64-fminnm-d 11 2 3)) (emit (a64-str-d 11 19 (+ +off-minmax-base+ 56)))

  ;; --------------------------------------------------------------------------
  ;; Part 5: Conversions (FCVT S<->D, SCVTF/UCVTF, FCVTZS/FCVTZU + saturation)
  ;; --------------------------------------------------------------------------
  (emit-load-s 0 +s-1p5+)
  (emit (a64-fcvt-d-s 1 0))
  (emit (a64-str-d 1 19 +off-cvt-s2d+))
  (emit (a64-fcvt-s-d 2 1))
  (emit (a64-str-s 2 19 +off-cvt-d2s+))

  (emit-imm64 10 #xFFFFFFFFFFFFFFD6) ; -42
  (emit (a64-scvtf-d-x 3 10))
  (emit (a64-str-d 3 19 +off-cvt-scvtf-dx+))
  (emit-imm64 10 #xFFFFFFFFFFFFFFFF) ; 2^64 - 1
  (emit (a64-ucvtf-d-x 4 10))
  (emit (a64-str-d 4 19 +off-cvt-ucvtf-dx+))

  (emit-imm32 10 #xFFFFFFF9) ; -7
  (emit (a64-scvtf-s-w 5 10))
  (emit (a64-str-s 5 19 +off-cvt-scvtf-sw+))
  (emit-imm32 10 7)
  (emit (a64-ucvtf-s-w 6 10))
  (emit (a64-str-s 6 19 +off-cvt-ucvtf-sw+))

  (emit-load-d 7 +d-n3p75+)
  (emit (a64-fcvtzs-x-d 11 7))
  (emit (a64-strx 11 19 +off-cvt-fcvtzs-xd+))
  (emit-load-d 8 +d-3p75+)
  (emit (a64-fcvtzu-x-d 12 8))
  (emit (a64-strx 12 19 +off-cvt-fcvtzu-xd+))

  ;; Saturation cases
  (emit-load-d 9 +d-1e20+)
  (emit (a64-fcvtzs-w-d 13 9))  (emit (a64-strw 13 19 +off-cvt-sat-s-pos+))
  (emit (a64-fcvtzu-w-d 14 9))  (emit (a64-strw 14 19 +off-cvt-sat-u-pos+))
  (emit-load-d 10 +d-n1e20+)
  (emit (a64-fcvtzs-w-d 15 10)) (emit (a64-strw 15 19 +off-cvt-sat-s-neg+))
  (emit-load-d 11 +d-qnan+)
  (emit (a64-fcvtzs-w-d 16 11)) (emit (a64-strw 16 19 +off-cvt-sat-s-nan+))
  (emit-load-d 12 +d-n1p5+)
  (emit (a64-fcvtzu-w-d 17 12)) (emit (a64-strw 17 19 +off-cvt-sat-u-neg+))

  ;; --------------------------------------------------------------------------
  ;; Part 6: FPSR cumulative exception flags (IOC, DZC, OFC, UFC, IXC)
  ;; --------------------------------------------------------------------------
  (emit-load-d 0 +d-one+)
  (emit-load-d 1 +d-pzero+)
  (emit-load-d 2 +d-three+)
  (emit-load-d 3 +d-1e308+)
  (emit-load-d 4 +d-min-norm+)

  ;; Clear FPSR -> 0
  (emit-imm32 10 0)
  (emit (a64-msr-fpsr 10))
  (emit (a64-mrs-fpsr 11))
  (emit (a64-strw 11 19 +off-fpsr-clr+))

  ;; DZC: 1.0 / 0.0 -> +Inf, FPSR = #x02
  (emit (a64-fdiv-d 5 0 1))
  (emit (a64-str-d 5 19 +off-fpsr-div0-res+))
  (emit (a64-mrs-fpsr 11))
  (emit (a64-strw 11 19 +off-fpsr-dzc+))

  ;; IOC: 0.0 / 0.0 -> QNaN, FPSR = #x01
  (emit-imm32 10 0) (emit (a64-msr-fpsr 10))
  (emit (a64-fdiv-d 6 1 1))
  (emit (a64-str-d 6 19 +off-fpsr-inv-res+))
  (emit (a64-mrs-fpsr 11))
  (emit (a64-strw 11 19 +off-fpsr-ioc+))

  ;; IXC: 1.0 / 3.0 -> inexact, FPSR = #x10
  (emit-imm32 10 0) (emit (a64-msr-fpsr 10))
  (emit (a64-fdiv-d 7 0 2))
  (emit (a64-mrs-fpsr 11))
  (emit (a64-strw 11 19 +off-fpsr-ixc+))

  ;; OFC | IXC: 1e308 * 1e308 -> +Inf, FPSR = #x14
  (emit-imm32 10 0) (emit (a64-msr-fpsr 10))
  (emit (a64-fmul-d 8 3 3))
  (emit (a64-str-d 8 19 +off-fpsr-ovf-res+))
  (emit (a64-mrs-fpsr 11))
  (emit (a64-strw 11 19 +off-fpsr-ofc+))

  ;; UFC | IXC: 2^-1022 / 3.0 -> subnormal, FPSR = #x18
  (emit-imm32 10 0) (emit (a64-msr-fpsr 10))
  (emit (a64-fdiv-d 9 4 2))
  (emit (a64-str-d 9 19 +off-fpsr-udf-res+))
  (emit (a64-mrs-fpsr 11))
  (emit (a64-strw 11 19 +off-fpsr-ufc+))

  ;; Cumulative: clear, then trigger DZC + IOC + IXC without clearing -> #x13
  (emit-imm32 10 0) (emit (a64-msr-fpsr 10))
  (emit (a64-fdiv-d 5 0 1))
  (emit (a64-fdiv-d 6 1 1))
  (emit (a64-fdiv-d 7 0 2))
  (emit (a64-mrs-fpsr 11))
  (emit (a64-strw 11 19 +off-fpsr-cum+))

  ;; Completion marker and park
  (emit-imm32 20 +done-mark+)
  (emit (a64-strw 20 19 +off-done+))
  (emit (a64-b 0)))

(defun test-horizon-el0-fp-fma-round-slice212 ()
  (sys.nx.soc:soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  ;; Zero shared mailbox page region
  (dotimes (i 192)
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
  (check "Part 1: FP64 FMADD/unfused/FMSUB/FNMADD/FNMSUB exact cancellation"
         (list (r64 (+ +shared-pa+ +off-fma-d-fmadd+))
               (r64 (+ +shared-pa+ +off-fma-d-unfused+))
               (r64 (+ +shared-pa+ +off-fma-d-fmsub+))
               (r64 (+ +shared-pa+ +off-fma-d-fnmadd+))
               (r64 (+ +shared-pa+ +off-fma-d-fnmsub+)))
         (list +d-neg-2m104+ +d-pzero+ +d-pos-2m104+ +d-pos-2m104+ +d-neg-2m104+))
  (check "Part 1: FP32 FMADD/unfused/FMSUB/FNMADD/FNMSUB exact cancellation"
         (list (r32 (+ +shared-pa+ +off-fma-s-fmadd+))
               (r32 (+ +shared-pa+ +off-fma-s-unfused+))
               (r32 (+ +shared-pa+ +off-fma-s-fmsub+))
               (r32 (+ +shared-pa+ +off-fma-s-fnmadd+))
               (r32 (+ +shared-pa+ +off-fma-s-fnmsub+)))
         (list +s-neg-2m46+ +s-pzero+ +s-pos-2m46+ +s-pos-2m46+ +s-neg-2m46+))
  (check "Part 2: FPCR RMode readback (RN/RP/RM/RZ)"
         (loop for i below 4 collect (r32 (+ +shared-pa+ +off-fpcr-rb+ (* i 4))))
         (list +fpcr-rn+ +fpcr-rp+ +fpcr-rm+ +fpcr-rz+))
  (check "Part 2: FDIV.D(1/3, -1/3) & FRINTI.D(1.5, -1.5) under RN/RP/RM/RZ"
         (loop for i below 4 collect
           (let ((b (+ +shared-pa+ +off-rm-base+ (* i 32))))
             (list (r64 b) (r64 (+ b 8)) (r64 (+ b 16)) (r64 (+ b 24)))))
         (list (list +d-third-lo+ +d-nthirt-hi+ +d-two+  +d-neg-two+)   ; RN
               (list +d-third-hi+ +d-nthirt-hi+ +d-two+  +d-neg-one+)   ; RP (+inf)
               (list +d-third-lo+ +d-nthirt-lo+ +d-one+  +d-neg-two+)   ; RM (-inf)
               (list +d-third-lo+ +d-nthirt-hi+ +d-one+  +d-neg-one+))) ; RZ (zero)
  (check "Part 3: FRINTN/P/M/Z/A on (+1.5, -1.5, +2.5, -2.5)"
         (loop for o below 5 collect
           (let ((b (+ +shared-pa+ +off-frint-base+ (* o 32))))
             (list (r64 b) (r64 (+ b 8)) (r64 (+ b 16)) (r64 (+ b 24)))))
         (list (list +d-two+ +d-neg-two+ +d-two+   +d-neg-two+)    ; FRINTN
               (list +d-two+ +d-neg-one+ +d-three+ +d-neg-two+)    ; FRINTP
               (list +d-one+ +d-neg-two+ +d-two+   +d-neg-three+)  ; FRINTM
               (list +d-one+ +d-neg-one+ +d-two+   +d-neg-two+)    ; FRINTZ
               (list +d-two+ +d-neg-two+ +d-three+ +d-neg-three+))); FRINTA
  (check "Part 4: FMAX/FMIN/FMAXNM/FMINNM with QNaN and -0.0/+0.0"
         (loop for i below 8 collect (r64 (+ +shared-pa+ +off-minmax-base+ (* i 8))))
         (list +d-qnan+ +d-qnan+ +d-2p5+ +d-2p5+
               +d-pzero+ +d-nzero+ +d-pzero+ +d-nzero+))
  (check "Part 5: FCVT S<->D, SCVTF/UCVTF, FCVTZS/FCVTZU & saturation"
         (list (r64 (+ +shared-pa+ +off-cvt-s2d+))
               (r32 (+ +shared-pa+ +off-cvt-d2s+))
               (r64 (+ +shared-pa+ +off-cvt-scvtf-dx+))
               (r64 (+ +shared-pa+ +off-cvt-ucvtf-dx+))
               (r32 (+ +shared-pa+ +off-cvt-scvtf-sw+))
               (r32 (+ +shared-pa+ +off-cvt-ucvtf-sw+))
               (r64 (+ +shared-pa+ +off-cvt-fcvtzs-xd+))
               (r64 (+ +shared-pa+ +off-cvt-fcvtzu-xd+))
               (r32 (+ +shared-pa+ +off-cvt-sat-s-pos+))
               (r32 (+ +shared-pa+ +off-cvt-sat-s-neg+))
               (r32 (+ +shared-pa+ +off-cvt-sat-s-nan+))
               (r32 (+ +shared-pa+ +off-cvt-sat-u-neg+))
               (r32 (+ +shared-pa+ +off-cvt-sat-u-pos+)))
         (list +d-1p5+ +s-1p5+ +d-neg-42+ +d-2p64+ +s-neg-7+ +s-7+
               #xFFFFFFFFFFFFFFFD 3
               #x7FFFFFFF #x80000000 0 0 #xFFFFFFFF))
  (check "Part 6: FPSR clear/DZC/IOC/IXC/OFC/UFC/cumulative & special results"
         (list (r32 (+ +shared-pa+ +off-fpsr-clr+))
               (r32 (+ +shared-pa+ +off-fpsr-dzc+))
               (r32 (+ +shared-pa+ +off-fpsr-ioc+))
               (r32 (+ +shared-pa+ +off-fpsr-ixc+))
               (r32 (+ +shared-pa+ +off-fpsr-ofc+))
               (r32 (+ +shared-pa+ +off-fpsr-ufc+))
               (r32 (+ +shared-pa+ +off-fpsr-cum+))
               (r64 (+ +shared-pa+ +off-fpsr-div0-res+))
               (r64 (+ +shared-pa+ +off-fpsr-inv-res+))
               (r64 (+ +shared-pa+ +off-fpsr-ovf-res+))
               (r64 (+ +shared-pa+ +off-fpsr-udf-res+)))
         (list 0 #x02 #x01 #x10 #x14 #x18 #x13
               +d-pinf+ +d-qnan+ +d-pinf+ +d-sub-third+))
  (check "zero unexpected EL1 faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el0-fp-fma-round-slice212)
(format t "nx_horizon_el0_fp_fma_round_slice212: all passed~%")
