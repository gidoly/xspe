;;;; Switch/NX LLE Grand Milestone Slice 255:
;;;; Unified 4-Core SMP Cold-Boot Grand Milestone combining Slices 251-254
;;;; (BPMP -> CCPLEX EL3 -> EL2h -> EL1h -> EL0t):
;;;;
;;;;   1) EL2 Stage-2 MMU (VTTBR_EL2, VTCR_EL2, HCR_EL2.VM=1) + Live Stage-2 RO Fault
;;;;      (ESR_EL2=#x9200004F, HPFAR_EL2=#x00800600) + HVC #0x55 TLBI Remap:
;;;;      - All 4 cores read +ipa-s2ro+ -> #x52520255, trap on store #xBAD00255,
;;;;        EL2 skips faulting store, backing PA +pa-s2ro+ intact.
;;;;      - Core 0 remaps +ipa-remap+ from +pa-old+ (#xAAAA0255) to +pa-new+ (#xBBBB0255)
;;;;        via HVC #0x55 + TLBI IPAS2E1IS / VMALLS12E1IS and reads #xBBBB0255.
;;;;   2) AArch64 Atomics, Exclusives, CLREX & 4-Core Contended Spinlock (under Stage-2 MMU):
;;;;      - All 4 cores verify LDAXP/STLXP 128-bit pair and CLREX cancellation (status 1).
;;;;      - 8-iteration 4-core contended spinlock: lock_cnt == 32, sum64 == 80, spinlock == 0.
;;;;   3) CPACR_EL1.FPEN Lazy Trap (EC=#x07) + Scalar FP64 (FADD/FMADD/FSQRT/FCVTMS)
;;;;      + FPCR/FPSR.IXC across all 4 cores.
;;;;   4) AArch64 64-bit Bitfield, Mul-High, Div-by-0, 128-bit Carry & CSEL/CCMP
;;;;      across all 4 cores (UBFX, RBIT, CLZ, UMULH, SDIV/div0, ADDS/ADCS, CSEL/CCMP).
;;;;   5) Clean EL0t drop (no MPIDR_EL1 read in EL0) -> SVC #0x7F completion,
;;;;      PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2550000, zero unexpected faults, zero unmapped SoC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-isa-el2-s2-grand-milestone-slice255
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-isa-el2-s2-grand-milestone-slice255)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn (format t "FAIL ~A: got ~S want ~S~%" label got want)
             (error "slice255 check failed"))))

;; Physical MMIO bases (Tegra X1)
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +tzram+         #x7C010000)

;; CCPLEX layout (TZRAM / DRAM, 4 KiB aligned)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011800)
(defconstant +sp3-base+      #x7C016800)
(defconstant +el1-entry+     #x80012000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-spx+  #x80014A00)
(defconstant +el1-sync-el0t+ #x80014B00)
(defconstant +el1-unexp+     #x80015000)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-sync-lo+   #x80050800)
(defconstant +el2-unexp+     #x80050B00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Stage-2 test IPAs & backing physical pages
(defconstant +ipa-s2ro+      #x80060000) ; L3[#x60]: S2AP=01 (RO) -> +pa-s2ro+
(defconstant +ipa-remap+     #x80061000) ; L3[#x61]: initially +pa-old+, remapped to +pa-new+
(defconstant +pa-s2ro+       #x80070000)
(defconstant +pa-old+        #x80071000)
(defconstant +pa-new+        #x80072000)

;; Stage-2 page tables (4 KiB granule, SL0=1 start at L1)
(defconstant +s2-l1+         #x80080000)
(defconstant +s2-l2+         #x80081000)
(defconstant +s2-l3+         #x80082000)
(defconstant +vtcr-val+      #x00020059) ; T0SZ=25, SL0=1, TG0=0 (4 KiB), PS=2 (40-bit)
(defconstant +hcr-el2-val+   #x80001001) ; RW(31) | DC(12) | VM(0)
(defconstant +s2-table+      #x3)
(defconstant +s2-dev-blk+    #x4C1)      ; Block(01), MemAttr=0 (Device), S2AP=11, AF=1
(defconstant +s2-norm-blk+   #x4FD)      ; Block(01), MemAttr=0xF (Normal), S2AP=11, AF=1
(defconstant +s2-norm-rw+    #x4FF)      ; Page(11),  MemAttr=0xF (Normal), S2AP=11 (RW), AF=1
(defconstant +s2-norm-ro+    #x47F)      ; Page(11),  MemAttr=0xF (Normal), S2AP=01 (RO), AF=1

;; Boot / completion constants
(defconstant +scr-el3-init+  #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2550004)
(defconstant +done-mark+     #xD2550000)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F)

;; 1) Stage-2 constants
(defconstant +s2ro-magic+    #x52520255)
(defconstant +s2ro-bad+      #xBAD00255)
(defconstant +old-magic+     #xAAAA0255)
(defconstant +new-magic+     #xBBBB0255)
(defconstant +esr-s2ro-dab+  #x9200004F) ; EC=#x24, IL=1, WnR=1, DFSC=#x0F
(defconstant +hpfar-s2ro+    #x00800600) ; IPA_S2RO >> 8
(defconstant +hvc-imm-remap+ #x55)
(defconstant +esr-hvc-remap+ #x5A000055) ; EC=#x16, IL=1, imm16=#x55

;; 2) Exclusives & spinlock stress constants
(defconstant +excl-p-lo-init+ #x1111111122222222)
(defconstant +excl-p-hi-init+ #x3333333344444444)
(defconstant +clrex-init+     #xCAFEBABEDEADBEEF)
(defconstant +clrex-bad+      #xBAD0BAD0BAD0BAD0)
(defconstant +stress-iters+   8)
(defconstant +want-lock-cnt+  32)        ; 4 * 8
(defconstant +want-sum64+     80)        ; 8 * (1+2+3+4)

;; 3) CPACR_EL1.FPEN trap & scalar FP64 constants
(defconstant +esr-fp-trap+    #x1FE00000) ; EC=#x07 | IL=1 | ISS=#x1E00000
(defconstant +cpacr-fpen-on+  #x00300000) ; FPEN = 0b11
(defconstant +fpcr-rmode-rz+  #x00C00000) ; RMode = 0b11 (round toward zero)
(defconstant +fpsr-ixc-bit+   #x00000010) ; IXC = bit 4
(defconstant +f64-3p5+        #x400C000000000000) ; 3.5
(defconstant +f64-neg-2p25+   #xC002000000000000) ; -2.25
(defconstant +f64-10p0+       #x4024000000000000) ; 10.0
(defconstant +f64-9p0+        #x4022000000000000) ; 9.0
(defconstant +f64-want-add+   #x3FF4000000000000) ; 3.5 + (-2.25) = 1.25
(defconstant +f64-want-madd+  #x4001000000000000) ; 3.5 * (-2.25) + 10.0 = 2.125
(defconstant +f64-want-sqrt+  #x4008000000000000) ; sqrt(9.0) = 3.0

;; 4) Bitfield, mul-high, div-by-0, 128-bit carry & cond constants
(defconstant +cond-eq+ 0)
(defconstant +bf-x1+          #xFEDCBA9876543210)
(defconstant +bf-clz-in+      #x0000FFFFFFFFFFFF)
(defconstant +mul-x5+         #x123456789ABCDEF0)
(defconstant +mul-x6+         #xFEDCBA9876543210)
(defconstant +div-num+        #xFFFFFFFFFFFFFFF6) ; -10 signed
(defconstant +div-den+        5)
(defconstant +add-lo1+        #xFFFFFFFFFFFFFF00)
(defconstant +add-hi1+        1)
(defconstant +add-lo2+        #x0000000000000200)
(defconstant +add-hi2+        2)
(defconstant +want-ubfx+      #x0000000000005432)
(defconstant +want-rbit+      #x084C2A6E195D3B7F)
(defconstant +want-clz+       16)
(defconstant +want-umulh+     #x121FA00AD77D7422)
(defconstant +want-sdiv+      #xFFFFFFFFFFFFFFFE)
(defconstant +want-add128-lo+ #x0000000000000100)
(defconstant +want-add128-hi+ 4)

;; Shared mailbox offsets relative to +shared+ (#x80020000)
(defconstant +mb-el3-cur+       #x000)
(defconstant +mb-el2-cur+       #x010)
(defconstant +mb-el1-cur+       #x020)
(defconstant +mb-el0-seen+      #x030)
(defconstant +mb-el0-spsr+      #x040)
(defconstant +mb-done-esr+      #x050)
(defconstant +mb-unexp-cnt+     #x060)
(defconstant +mb-unexp-esr+     #x064)
(defconstant +mb-done-cnt+      #x068)
(defconstant +mb-done-flag+     #x06C)
(defconstant +mb-s2ro-rd+       #x070) ; 4 words
(defconstant +mb-s2-esr+        #x080) ; 4 words
(defconstant +mb-s2-hpfar+      #x090) ; 4 words
(defconstant +mb-hvc-esr+       #x0A0)
(defconstant +mb-remap-before+  #x0A4)
(defconstant +mb-remap-after+   #x0A8)
(defconstant +mb-fp-trap-cnt+   #x0B0) ; 4 words
(defconstant +mb-fp-trap-esr+   #x0C0) ; 4 words
(defconstant +mb-fp-trap-cpacr+ #x0D0) ; 4 words
(defconstant +mb-fpcr-rt+       #x0E0) ; 4 words
(defconstant +mb-fpsr-ixc+      #x0F0) ; 4 words
;; Dedicated 128-byte lines for barriers, spinlock & accumulators
(defconstant +mb-bar-fault+     #x100)
(defconstant +mb-bar-stress+    #x180)
(defconstant +mb-bar-done+      #x200)
(defconstant +mb-spinlock+      #x280)
(defconstant +mb-lock-cnt+      #x300)
(defconstant +mb-sum64+         #x380)
;; Per-core result slots (stride #x100 = 256 bytes per core -> #x400..#x7FF)
(defconstant +mb-core-base+     #x400)
(defconstant +mb-core-stride+   #x100)
(defconstant +slot-pair+        #x00) ; 16 bytes (16-byte aligned)
(defconstant +slot-clrex+       #x10) ; 8 bytes
(defconstant +slot-st-pair+     #x18) ; 4 bytes
(defconstant +slot-st-clrex+    #x1C) ; 4 bytes
(defconstant +slot-fmov+        #x20) ; 8 bytes
(defconstant +slot-fadd+        #x28) ; 8 bytes
(defconstant +slot-fmadd+       #x30) ; 8 bytes
(defconstant +slot-fsqrt+       #x38) ; 8 bytes
(defconstant +slot-fcvtms-neg+  #x40) ; 4 bytes
(defconstant +slot-ubfx+        #x48) ; 8 bytes
(defconstant +slot-rbit+        #x50) ; 8 bytes
(defconstant +slot-clz+         #x58) ; 8 bytes
(defconstant +slot-umulh+       #x60) ; 8 bytes
(defconstant +slot-sdiv+        #x68) ; 8 bytes
(defconstant +slot-sdiv0+       #x70) ; 8 bytes
(defconstant +slot-add128-lo+   #x78) ; 8 bytes
(defconstant +slot-add128-hi+   #x80) ; 8 bytes
(defconstant +slot-csel-t+      #x88) ; 8 bytes
(defconstant +slot-ccmp-imm+    #x90) ; 8 bytes

;; Low-level SoC helpers
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa (logand v #xFFFFFFFF) +all+))

(defun w64 (pa v)
  (declare (type u64 pa) (type u64 v))
  (w32 pa (logand v #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash v -32) #xFFFFFFFF)))

(defun r32 (pa)
  (declare (type u32 pa))
  (logand (soc-read32 pa) #xFFFFFFFF))

(defun r64 (pa)
  (declare (type u32 pa))
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

(defun r32-range (base n)
  (let ((acc nil))
    (dotimes (i n (nreverse acc))
      (push (r32 (+ base (* i 4))) acc))))

;; ARM32 (BPMP) helpers
(defun arm-ldr (rd rn off)
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 helpers (reused from verified slices 251-254)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-clrex ()               #xD5033F5F)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-hvc (imm16)            (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-reg (rd rn rm)   (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-w-imm (rd rn im)   (logior #x51000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-lsr-w-imm (rd rn s)    (logior #x53007C00 (ash (logand s 31) 16) (ash rn 5) rd))
(defun a64-lsl-x-imm (rd rn s)
  (let ((immr (logand (- 64 s) 63))
        (imms (- 63 s)))
    (logior #xD3400000 (ash immr 16) (ash imms 10) (ash rn 5) rd)))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w-reg (rn rm)      (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)       (logior #xF9400000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)       (logior #xF9000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-ldaxr-x (rt rn)        (logior #xC85FFC00 (ash rn 5) rt))
(defun a64-stlxr-x (rs rt rn)     (logior #xC800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-ldaxp-x (rt rt2 rn)    (logior #xC87F8000 (ash rt2 10) (ash rn 5) rt))
(defun a64-stlxp-x (rs rt rt2 rn) (logior #xC8208000 (ash rs 16) (ash rt2 10) (ash rn 5) rt))
(defun a64-stlr-w (rt rn)         (logior #x889FFC00 (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-tlbi-ipas2e1is (rt)    (logior #xD50C8020 (logand rt 31)))
(defun a64-tlbi-vmalls12e1is ()   #xD50C83DF)

;; Scalar FP64 helpers (slice 252)
(defun a64-fmov-x2d (rd rn)       (logior #x9E670000 (ash rn 5) rd))
(defun a64-fmov-d2x (rd rn)       (logior #x9E660000 (ash rn 5) rd))
(defun a64-fadd-d (rd rn rm)      (logior #x1E602800 (ash rm 16) (ash rn 5) rd))
(defun a64-fmadd-d (rd rn rm ra)  (logior #x1F400000 (ash rm 16) (ash ra 10) (ash rn 5) rd))
(defun a64-fsqrt-d (rd rn)        (logior #x1E61C000 (ash rn 5) rd))
(defun a64-fcvtms-w-d (rd rn)     (logior #x1E700000 (ash rn 5) rd))

;; Bitfield, mul-high, div, extended carry & cond helpers (slice 253)
(defun a64-ubfm-x (rd rn immr imms)
  (logior #xD3400000 (ash (logand immr 63) 16) (ash (logand imms 63) 10) (ash rn 5) rd))
(defun a64-rbit-x (rd rn)         (logior #xDAC00000 (ash rn 5) rd))
(defun a64-clz-x (rd rn)          (logior #xDAC01000 (ash rn 5) rd))
(defun a64-umulh (rd rn rm)       (logior #x9BC07C00 (ash rm 16) (ash rn 5) rd))
(defun a64-sdiv-x (rd rn rm)      (logior #x9AC00C00 (ash rm 16) (ash rn 5) rd))
(defun a64-adds-x (rd rn rm)      (logior #xAB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-adcs-x (rd rn rm)      (logior #xBA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-subs-x (rd rn rm)      (logior #xEB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-csel-x (rd rn rm cond)
  (logior #x9A800000 (ash rm 16) (ash (logand cond 15) 12) (ash rn 5) rd))
(defun a64-ccmp-imm-x (rn imm5 nzcv cond)
  (logior #xFA400800 (ash (logand imm5 31) 16) (ash (logand cond 15) 12)
          (ash rn 5) (logand nzcv 15)))

(defvar *emit-pc* 0)
(declaim (type u32 *emit-pc*))

(defun emit-at (addr)
  (declare (type u32 addr))
  (setq *emit-pc* addr))

(defun patch32 (addr insn)
  (declare (type u32 addr insn))
  (w32 addr insn))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (let ((h0 (logand val #xFFFF))
        (h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd h0 0))
    (when (/= h1 0) (emit (a64-movk rd h1 1)))
    (when (/= h2 0) (emit (a64-movk rd h2 2)))
    (when (/= h3 0) (emit (a64-movk rd h3 3)))))

(defun emit-wait-eq (base-reg off val)
  (declare (type u32 base-reg off val))
  (let ((lbl *emit-pc*))
    (emit (a64-ldrw 9 base-reg off))
    (emit (a64-cmp-w-imm 9 val))
    (emit (a64-b-ne (ash (- lbl *emit-pc*) -2)))))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (declare (type u32 addr-reg val-reg status-reg))
  (let ((lbl *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- lbl *emit-pc*) -2)))))

(defun emit-barrier (mb-off)
  (emit (a64-dsb-ish))
  (emit-imm32 24 (+ +shared+ mb-off))
  (emit-atomic-inc 24 25 26)
  (emit-wait-eq 20 mb-off 4))

(defun emit-bpmp-store-lit (addr-idx val-idx)
  (declare (type u32 addr-idx val-idx))
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 0 (* 4 val-idx)))
  (emit (arm-str 2 1 0)))

(defun put-bpmp-lits (vals)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* 4 i)) v)
      (setq i (+ i 1)))))

(defun emit-vec-branch (base off target)
  (let ((pc (+ base off)))
    (w32 pc (a64-b (ash (- target pc) -2)))))

(defun emit-unexp-handler (addr esr-op1)
  (emit-at addr)
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit (a64-mrs 3 esr-op1 5 2 0 25))
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

;; Stage-2 translation tables (4 KiB granule, VTCR_EL2 T0SZ=25, SL0=1)
(defun build-stage2-tables ()
  (dotimes (i 1024) (w32 (+ +s2-l1+ (* i 4)) 0))
  (dotimes (i 1024) (w32 (+ +s2-l2+ (* i 4)) 0))
  (w64 (+ +s2-l1+ (* 1 8)) (logior #x40000000 +s2-dev-blk+))
  (w64 (+ +s2-l1+ (* 2 8)) (logior +s2-l2+ +s2-table+))
  (w64 (+ +s2-l2+ (* 0 8)) (logior +s2-l3+ +s2-table+))
  (w64 (+ +s2-l2+ (* 1 8)) (logior #x80200000 +s2-norm-blk+))
  (dotimes (i 512)
    (w64 (+ +s2-l3+ (* i 8)) (logior (+ #x80000000 (* i #x1000)) +s2-norm-rw+)))
  (w64 (+ +s2-l3+ (* #x60 8)) (logior +pa-s2ro+ +s2-norm-ro+))
  (w64 (+ +s2-l3+ (* #x61 8)) (logior +pa-old+ +s2-norm-rw+)))

;; Stage 1: BPMP ARM7TDMI live code in IRAM
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +pmc+ #x050)                  ; 0: PMC_SCRATCH0
                       +boot-seed+                      ; 1: boot seed
                       (+ +flow+ #x40)                  ; 2: FLOW_CTLR_RAM_REPAIR
                       1                                ; 3: 1
                       +pmc-toggle+                     ; 4: PMC_PWRGATE_TOGGLE
                       #x100                            ; 5: CRAIL (0)
                       #x10F                            ; 6: C0NC (15)
                       #x10E                            ; 7: CE0 (14)
                       (+ +sb+ #x30)                    ; 8: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)               ; 9: TZRAM | 1
                       (+ +sb+ #x34)                    ; 10: SB_AA64_RESET_HIGH
                       0                                ; 11: 0
                       (+ +car+ #x454)                  ; 12: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 13: release Core 0
                       (+ +flow+ #x04)                  ; 14: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 15: HALT mode 2
  (emit-at +iram-code+)
  (emit #xE3A00101)
  (emit #xE3800801)
  (emit #xE3800C08)
  (emit-bpmp-store-lit 0 1)
  (emit-bpmp-store-lit 2 3)
  (emit-bpmp-store-lit 4 5)
  (emit-bpmp-store-lit 4 6)
  (emit-bpmp-store-lit 4 7)
  (emit-bpmp-store-lit 8 9)
  (emit-bpmp-store-lit 10 11)
  (emit-bpmp-store-lit 12 13)
  (emit-bpmp-store-lit 14 15)
  (emit +arm-b-self+))

;; Stage 2a: 4-Core CCPLEX EL3 -> EL2h
(defun emit-ccplex-el3 ()
  (emit-unexp-handler +el3-unexp+ 6)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-at +tzram+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp3-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el3-cur+))                   ; CurrentEL = 12
  (emit-imm32 9 +vbar-el3+)
  (emit (a64-msr 3 6 12 0 0 9))                         ; VBAR_EL3
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | FIQ | NS
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 11 +pmc-toggle+)
    (emit-imm32 9 #x109) (emit (a64-strw 9 11 0))       ; CE1
    (emit-imm32 9 #x10A) (emit (a64-strw 9 11 0))       ; CE2
    (emit-imm32 9 #x10B) (emit (a64-strw 9 11 0))       ; CE3
    (emit-imm32 11 (+ +sb+ #x30))
    (emit-imm32 9 +tzram+) (emit (a64-strw 9 11 0))
    (emit-imm32 9 0)       (emit (a64-strw 9 11 4))
    (emit-imm32 11 (+ +car+ #x454))
    (emit-imm32 9 +rel-sec-mask+) (emit (a64-strw 9 11 0))
    (emit (a64-dsb-ish))
    (let ((lbl *emit-pc*)) (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 2b: 4-Core CCPLEX EL2h (Stage-2 MMU + RO Fault / HVC #0x55 TLBI Remap) -> EL1h
(defun emit-ccplex-el2 ()
  (emit-unexp-handler +el2-unexp+ 4)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-vec-branch +vbar-el2+ #x400 +el2-sync-lo+)

  (emit-at +el2-sync-lo+)
  (emit (a64-mrs 3 4 5 2 0 9))                          ; W9 = ESR_EL2
  ;; Case 1: Stage-2 RO permission fault (EC=#x24, IL=1, WnR=1, DFSC=#x0F)
  (emit-imm32 10 +esr-s2ro-dab+)
  (emit (a64-cmp-w-reg 9 10))
  (let ((b-not-s2 *emit-pc*))
    (emit 0)
    (emit (a64-strw 9 21 +mb-s2-esr+))
    (emit (a64-mrs 3 4 6 0 4 10))                       ; X10 = HPFAR_EL2
    (emit (a64-strw 10 21 +mb-s2-hpfar+))
    (emit (a64-mrs 3 4 4 0 1 10))                       ; X10 = ELR_EL2
    (emit (a64-add-x-imm 10 10 4))                      ; skip faulting store
    (emit (a64-msr 3 4 4 0 1 10))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-not-s2 (a64-b-ne (ash (- lbl b-not-s2) -2)))))
  ;; Case 2: HVC #0x55 remap + TLBI IPAS2E1IS / VMALLS12E1IS
  (emit-imm32 10 +esr-hvc-remap+)
  (emit (a64-cmp-w-reg 9 10))
  (let ((b-not-hvc *emit-pc*))
    (emit 0)
    (emit (a64-strw 9 20 +mb-hvc-esr+))
    (emit-imm32 11 (+ +s2-l3+ (* #x61 8)))
    (emit-imm64 12 (logior +pa-new+ +s2-norm-rw+))
    (emit (a64-strx 12 11 0))
    (emit (a64-dsb-ish))
    (emit-imm32 13 (ash +ipa-remap+ -12))
    (emit (a64-tlbi-ipas2e1is 13))
    (emit (a64-tlbi-vmalls12e1is))
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-not-hvc (a64-b-ne (ash (- lbl b-not-hvc) -2)))))
  (emit (a64-b (ash (- +el2-unexp+ *emit-pc*) -2)))

  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))                         ; VBAR_EL2
  (emit-imm64 9 +vtcr-val+)
  (emit (a64-msr 3 4 2 1 2 9))                          ; VTCR_EL2
  (emit-imm64 9 (logior (ash 1 48) +s2-l1+))
  (emit (a64-msr 3 4 2 1 0 9))                          ; VTTBR_EL2 (VMID=1)
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit-imm64 9 +hcr-el2-val+)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2 = RW | DC | VM
  (emit (a64-isb))
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 3: 4-Core EL0t (+el0-entry+, X19 = core_id, never read MPIDR_EL1 in EL0)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +mb-el0-seen+))
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core EL1h (Unified Grand Milestone Suite -> EL0t)
(defun emit-ccplex-el1 ()
  (emit-unexp-handler +el1-unexp+ 0)
  (dolist (off '(#x000 #x080 #x100 #x180 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x200 +el1-sync-spx+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)

  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1
  ;; X22 = per-core result slot base (+shared+ + +mb-core-base+ + core_id * 256)
  (emit-imm32 22 (+ +shared+ +mb-core-base+))
  (emit (a64-add-x-lsl 22 22 19 8))

  ;; ------------------------------------------------------------------------
  ;; 1) Stage-2 RO fault (all 4 cores) + HVC #0x55 TLBI remap (Core 0)
  ;; ------------------------------------------------------------------------
  (emit-imm32 10 +ipa-s2ro+)
  (emit (a64-ldrw 9 10 0))
  (emit (a64-strw 9 21 +mb-s2ro-rd+))
  (emit-imm32 11 +s2ro-bad+)
  (emit (a64-strw 11 10 0))                             ; traps to VBAR_EL2+0x400
  (emit-barrier +mb-bar-fault+)

  (emit (a64-cmp-w-imm 19 0))
  (let ((b-skip-remap *emit-pc*))
    (emit 0)
    (emit-imm32 10 +ipa-remap+)
    (emit (a64-ldrw 9 10 0))
    (emit (a64-strw 9 20 +mb-remap-before+))
    (emit (a64-hvc +hvc-imm-remap+))
    (emit-imm32 10 +ipa-remap+)
    (emit (a64-ldrw 9 10 0))
    (emit (a64-strw 9 20 +mb-remap-after+))
    (let ((lbl *emit-pc*)) (patch32 b-skip-remap (a64-b-ne (ash (- lbl b-skip-remap) -2)))))

  ;; ------------------------------------------------------------------------
  ;; 2) Exclusives (LDAXP/STLXP + CLREX) & 8-iter contended spinlock (under S2)
  ;; ------------------------------------------------------------------------
  (emit (a64-add-x-imm 24 22 +slot-pair+))
  (emit (a64-ldaxp-x 10 11 24))
  (emit (a64-add-w-imm 13 19 1))
  (emit (a64-add-x-reg 10 10 13))
  (emit (a64-lsl-x-imm 14 13 32))
  (emit (a64-add-x-reg 11 11 14))
  (emit (a64-stlxp-x 12 10 11 24))
  (emit (a64-strw 12 22 +slot-st-pair+))

  (emit (a64-add-x-imm 24 22 +slot-clrex+))
  (emit (a64-ldaxr-x 10 24))
  (emit (a64-clrex))
  (emit-imm64 11 +clrex-bad+)
  (emit (a64-stlxr-x 12 11 24))
  (emit (a64-strw 12 22 +slot-st-clrex+))

  (emit-barrier +mb-bar-stress+)

  (emit-imm32 23 (+ +shared+ +mb-spinlock+))
  (emit-imm32 24 (+ +shared+ +mb-lock-cnt+))
  (emit-imm32 25 (+ +shared+ +mb-sum64+))
  (emit (a64-add-w-imm 28 19 1))
  (emit-imm32 15 +stress-iters+)
  (let ((loop-lbl *emit-pc*))
    (let ((acq-lbl *emit-pc*))
      (emit (a64-ldaxr-w 9 23))
      (emit (a64-cbnz-w 9 (ash (- acq-lbl *emit-pc*) -2)))
      (emit-imm32 10 1)
      (emit (a64-stlxr-w 11 10 23))
      (emit (a64-cbnz-w 11 (ash (- acq-lbl *emit-pc*) -2))))
    (emit (a64-ldrw 9 24 0))
    (emit (a64-add-w-imm 9 9 1))
    (emit (a64-strw 9 24 0))
    (emit (a64-ldrx 9 25 0))
    (emit (a64-add-x-reg 9 9 28))
    (emit (a64-strx 9 25 0))
    (emit (a64-stlr-w 31 23))
    (emit (a64-sub-w-imm 15 15 1))
    (emit (a64-cbnz-w 15 (ash (- loop-lbl *emit-pc*) -2))))

  ;; ------------------------------------------------------------------------
  ;; 3) CPACR_EL1.FPEN lazy trap (EC=#x07) + scalar FP64 + FPCR/FPSR.IXC
  ;; ------------------------------------------------------------------------
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 1 0 2 9))                          ; CPACR_EL1 = 0
  (emit (a64-isb))
  (emit-imm64 1 +f64-3p5+)
  (emit (a64-fmov-x2d 1 1))                             ; TRAPS -> VBAR_EL1+0x200
  (emit (a64-fmov-d2x 0 1))
  (emit (a64-strx 0 22 +slot-fmov+))

  (emit-imm32 9 +fpcr-rmode-rz+)
  (emit (a64-msr 3 3 4 4 0 9))                          ; FPCR = RZ
  (emit (a64-mrs 3 3 4 4 0 10))
  (emit (a64-strw 10 21 +mb-fpcr-rt+))
  (emit-imm32 9 0)
  (emit (a64-msr 3 3 4 4 0 9))                          ; restore FPCR = 0
  (emit (a64-msr 3 3 4 4 1 9))                          ; clear FPSR = 0

  (emit-imm64 2 +f64-neg-2p25+) (emit (a64-fmov-x2d 2 2))
  (emit-imm64 3 +f64-10p0+)     (emit (a64-fmov-x2d 3 3))
  (emit-imm64 4 +f64-9p0+)      (emit (a64-fmov-x2d 4 4))
  (emit (a64-fadd-d 10 1 2))    (emit (a64-fmov-d2x 0 10)) (emit (a64-strx 0 22 +slot-fadd+))
  (emit (a64-fmadd-d 11 1 2 3)) (emit (a64-fmov-d2x 0 11)) (emit (a64-strx 0 22 +slot-fmadd+))
  (emit (a64-fsqrt-d 12 4))     (emit (a64-fmov-d2x 0 12)) (emit (a64-strx 0 22 +slot-fsqrt+))
  (emit (a64-fcvtms-w-d 13 2))  (emit (a64-strw 13 22 +slot-fcvtms-neg+))
  (emit (a64-mrs 3 3 4 4 1 10))                         ; FPSR.IXC must be set
  (emit (a64-strw 10 21 +mb-fpsr-ixc+))

  ;; ------------------------------------------------------------------------
  ;; 4) AArch64 64-bit Bitfield, Mul-High, Div-by-0, 128-bit Carry & CSEL/CCMP
  ;; ------------------------------------------------------------------------
  (emit-imm64 1 +bf-x1+)
  (emit-imm64 2 +bf-clz-in+)
  (emit (a64-ubfm-x 10 1 8 23)) (emit (a64-strx 10 22 +slot-ubfx+))
  (emit (a64-rbit-x 10 1))      (emit (a64-strx 10 22 +slot-rbit+))
  (emit (a64-clz-x 10 2))       (emit (a64-strx 10 22 +slot-clz+))

  (emit-imm64 5 +mul-x5+)
  (emit-imm64 6 +mul-x6+)
  (emit (a64-umulh 10 5 6))     (emit (a64-strx 10 22 +slot-umulh+))

  (emit-imm64 11 +div-num+)
  (emit-imm32 12 +div-den+)
  (emit (a64-sdiv-x 10 11 12))  (emit (a64-strx 10 22 +slot-sdiv+))
  (emit (a64-sdiv-x 10 11 31))  (emit (a64-strx 10 22 +slot-sdiv0+))

  (emit-imm64 1 +add-lo1+)
  (emit-imm64 2 +add-hi1+)
  (emit-imm64 3 +add-lo2+)
  (emit-imm64 4 +add-hi2+)
  (emit (a64-adds-x 10 1 3))    (emit (a64-strx 10 22 +slot-add128-lo+))
  (emit (a64-adcs-x 10 2 4))    (emit (a64-strx 10 22 +slot-add128-hi+))

  (emit-imm32 7 10)
  (emit-imm32 8 20)
  (emit (a64-subs-x 31 7 8))
  (emit (a64-csel-x 10 7 8 11)) (emit (a64-strx 10 22 +slot-csel-t+))     ; LT -> 10
  (emit (a64-ccmp-imm-x 7 10 #b0100 +cond-eq+))                           ; EQ fails -> Z=1
  (emit (a64-csel-x 10 7 8 +cond-eq+))
  (emit (a64-strx 10 22 +slot-ccmp-imm+))                                 ; 10

  (emit-barrier +mb-bar-done+)

  ;; ------------------------------------------------------------------------
  ;; 5) Clean drop to EL0t (X19 carries core_id; never read MPIDR_EL1 in EL0)
  ;; ------------------------------------------------------------------------
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; EL1h Synchronous Handler (VBAR_EL1+0x200): lazy CPACR_EL1.FPEN enable (EC=#x07)
  (emit-at +el1-sync-spx+)
  (emit (a64-mrs 3 0 5 2 0 9))
  (emit (a64-lsr-w-imm 10 9 26))
  (emit (a64-cmp-w-imm 10 #x07))
  (let ((b-unexp *emit-pc*))
    (emit 0)
    (emit (a64-strw 9 21 +mb-fp-trap-esr+))
    (emit (a64-ldrw 10 21 +mb-fp-trap-cnt+))
    (emit (a64-add-w-imm 10 10 1))
    (emit (a64-strw 10 21 +mb-fp-trap-cnt+))
    (emit-imm32 11 +cpacr-fpen-on+)
    (emit (a64-msr 3 0 1 0 2 11))
    (emit (a64-isb))
    (emit (a64-mrs 3 0 1 0 2 10))
    (emit (a64-strw 10 21 +mb-fp-trap-cpacr+))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2)))))
  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2)))

  ;; EL0t Synchronous Handler (VBAR_EL1+0x400): expects SVC #0x7F
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 9))
  (emit-imm32 10 +esr-svc-done+)
  (emit (a64-cmp-w-reg 9 10))
  (let ((b-unexp *emit-pc*))
    (emit 0)
    (emit (a64-strw 9 21 +mb-done-esr+))
    (emit (a64-mrs 3 0 4 0 0 10))
    (emit (a64-strw 10 21 +mb-el0-spsr+))
    (emit (a64-dsb-ish))
    (emit-imm32 24 (+ +shared+ +mb-done-cnt+))
    (emit-atomic-inc 24 25 26)
    (emit-wait-eq 20 +mb-done-cnt+ 4)
    (emit (a64-cmp-w-imm 19 0))
    (let ((b-done-sec *emit-pc*))
      (emit 0)
      (emit-imm32 11 +pmc+)
      (emit-imm32 12 4)
      (emit (a64-strw 12 11 #x05C))                     ; PMC_SCRATCH3 = 4
      (emit-imm32 12 +done-mark+)
      (emit (a64-strw 12 11 #x060))                     ; PMC_SCRATCH4 = #xD2550000
      (emit-imm32 12 1)
      (emit (a64-strw 12 20 +mb-done-flag+))
      (let ((lbl *emit-pc*)) (patch32 b-done-sec (a64-b-ne (ash (- lbl b-done-sec) -2)))))
    (emit (a64-b 0))
    (let ((lbl *emit-pc*)) (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2)))))
  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2))))

(defun core-slot (c off)
  (+ +shared+ +mb-core-base+ (* c +mb-core-stride+) off))

(defun run-test ()
  (soc-reset)
  (setq sys.nx.soc::*soc-unmapped* 0)
  (dotimes (i 1024) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD)
    (w64 (core-slot c +slot-pair+) +excl-p-lo-init+)
    (w64 (+ (core-slot c +slot-pair+) 8) +excl-p-hi-init+)
    (w64 (core-slot c +slot-clrex+) +clrex-init+))
  ;; Seed Stage-2 backing pages & build Stage-2 tables
  (w32 +pa-s2ro+ +s2ro-magic+)
  (w32 +pa-old+  +old-magic+)
  (w32 +pa-new+  +new-magic+)
  (build-stage2-tables)

  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 600000)

  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2 -> EL1h -> EL0t and returned via SVC #0x7F"
         (list (r32-range (+ +shared+ +mb-el3-cur+) 4)
               (r32-range (+ +shared+ +mb-el2-cur+) 4)
               (r32-range (+ +shared+ +mb-el1-cur+) 4)
               (r32-range (+ +shared+ +mb-el0-seen+) 4)
               (mapcar (lambda (s) (logand s #x0FFFFFFF))
                       (r32-range (+ +shared+ +mb-el0-spsr+) 4))
               (r32-range (+ +shared+ +mb-done-esr+) 4))
         (list '(12 12 12 12) '(8 8 8 8) '(4 4 4 4) '(1 1 1 1)
               '(0 0 0 0)
               (list +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+)))

  (check "All 4 cores hit Stage-2 RO fault (ESR_EL2/HPFAR_EL2) and Core 0 remapped via HVC #0x55"
         (list (r32-range (+ +shared+ +mb-s2ro-rd+) 4)
               (r32-range (+ +shared+ +mb-s2-esr+) 4)
               (r32-range (+ +shared+ +mb-s2-hpfar+) 4)
               (r32 +pa-s2ro+)
               (r32 (+ +shared+ +mb-hvc-esr+))
               (r32 (+ +shared+ +mb-remap-before+))
               (r32 (+ +shared+ +mb-remap-after+)))
         (list (list +s2ro-magic+ +s2ro-magic+ +s2ro-magic+ +s2ro-magic+)
               (list +esr-s2ro-dab+ +esr-s2ro-dab+ +esr-s2ro-dab+ +esr-s2ro-dab+)
               (list +hpfar-s2ro+ +hpfar-s2ro+ +hpfar-s2ro+ +hpfar-s2ro+)
               +s2ro-magic+
               +esr-hvc-remap+ +old-magic+ +new-magic+))

  (let ((excl-ok t))
    (dotimes (c 4)
      (let* ((d (+ c 1))
             (wlo (+ +excl-p-lo-init+ d))
             (whi (+ +excl-p-hi-init+ (ash d 32))))
        (unless (and (= (r32 (core-slot c +slot-st-pair+)) 0)
                     (= (r64 (core-slot c +slot-pair+)) wlo)
                     (= (r64 (+ (core-slot c +slot-pair+) 8)) whi)
                     (= (r32 (core-slot c +slot-st-clrex+)) 1)
                     (= (r64 (core-slot c +slot-clrex+)) +clrex-init+))
          (setq excl-ok nil))))
    (check "All 4 cores passed LDAXP/STLXP, CLREX, and 8-iter contended spinlock under Stage-2"
           (list excl-ok
                 (r32 (+ +shared+ +mb-lock-cnt+))
                 (r64 (+ +shared+ +mb-sum64+))
                 (r32 (+ +shared+ +mb-spinlock+)))
           (list t +want-lock-cnt+ +want-sum64+ 0)))

  (let ((fp-ok t))
    (dotimes (c 4)
      (unless (and (= (r32 (+ +shared+ +mb-fp-trap-cnt+ (* c 4))) 1)
                   (= (r32 (+ +shared+ +mb-fp-trap-esr+ (* c 4))) +esr-fp-trap+)
                   (= (r32 (+ +shared+ +mb-fp-trap-cpacr+ (* c 4))) +cpacr-fpen-on+)
                   (= (r32 (+ +shared+ +mb-fpcr-rt+ (* c 4))) +fpcr-rmode-rz+)
                   (/= (logand (r32 (+ +shared+ +mb-fpsr-ixc+ (* c 4))) +fpsr-ixc-bit+) 0)
                   (= (r64 (core-slot c +slot-fmov+)) +f64-3p5+)
                   (= (r64 (core-slot c +slot-fadd+)) +f64-want-add+)
                   (= (r64 (core-slot c +slot-fmadd+)) +f64-want-madd+)
                   (= (r64 (core-slot c +slot-fsqrt+)) +f64-want-sqrt+)
                   (= (r32 (core-slot c +slot-fcvtms-neg+)) #xFFFFFFFD))
        (setq fp-ok nil)))
    (check "All 4 cores passed CPACR_EL1.FPEN trap, scalar FP64, FPCR, and FPSR.IXC"
           fp-ok t))

  (let ((isa-ok t))
    (dotimes (c 4)
      (unless (and (= (r64 (core-slot c +slot-ubfx+)) +want-ubfx+)
                   (= (r64 (core-slot c +slot-rbit+)) +want-rbit+)
                   (= (r64 (core-slot c +slot-clz+)) +want-clz+)
                   (= (r64 (core-slot c +slot-umulh+)) +want-umulh+)
                   (= (r64 (core-slot c +slot-sdiv+)) +want-sdiv+)
                   (= (r64 (core-slot c +slot-sdiv0+)) 0)
                   (= (r64 (core-slot c +slot-add128-lo+)) +want-add128-lo+)
                   (= (r64 (core-slot c +slot-add128-hi+)) +want-add128-hi+)
                   (= (r64 (core-slot c +slot-csel-t+)) 10)
                   (= (r64 (core-slot c +slot-ccmp-imm+)) 10))
        (setq isa-ok nil)))
    (check "All 4 cores passed 64-bit UBFX/RBIT/CLZ/UMULH/SDIV/div0/ADCS/CSEL/CCMP"
           isa-ok t))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               sys.nx.soc::*soc-unmapped*)
         (list 1 4 +done-mark+ 0 0))

  (format t "nx_coldboot_smp4_isa_el2_s2_grand_milestone_slice255: all passed~%"))

(run-test)
