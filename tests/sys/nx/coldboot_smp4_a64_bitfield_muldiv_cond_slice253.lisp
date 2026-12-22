;;;; Switch/NX LLE Slice 253:
;;;; Live 4-Core SMP Cold-Boot AArch64 64-bit Bitfield, Mul/Div, Extended Carry
;;;; & Conditional Select/Compare Suite (BPMP -> CCPLEX EL3 -> EL2h -> EL1h -> EL0t):
;;;;
;;;;   1) 64-bit Bitfield & Bit-Manipulation Suite across All 4 Cores (EL1h):
;;;;      - UBFX (UBFM), SBFX (SBFM), BFI (BFM), EXTR, RBIT, REV, REV32, REV16, CLZ, CLS.
;;;;   2) 64-bit Multiply-High, Divide & Extended Carry Suite across All 4 Cores (EL1h):
;;;;      - UMULH, SMULH, MADD, MSUB, UDIV, SDIV (including divide-by-zero returning 0
;;;;        per ARMv8-A), ADDS/ADCS 128-bit add with carry, SUBS/SBCS 128-bit sub with borrow.
;;;;   3) 64-bit Conditional Select & Conditional Compare Suite across All 4 Cores (EL1h):
;;;;      - CSEL (true/false), CSINC, CSINV, CSNEG, CCMP (imm & reg), CCMN (imm).
;;;;   4) Clean EL0t drop (no MPIDR_EL1 read in EL0) -> SVC #0x7F completion,
;;;;      PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2530000, zero unexpected faults, zero unmapped SoC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-a64-bitfield-muldiv-cond-slice253
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-a64-bitfield-muldiv-cond-slice253)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn (format t "FAIL ~A: got ~S want ~S~%" label got want)
             (error "slice253 check failed"))))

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
(defconstant +el1-sync-el0t+ #x80014B00)
(defconstant +el1-unexp+     #x80015000)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050B00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Boot / completion constants
(defconstant +scr-el3-init+   #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +rel-sec-mask+   #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+      #xB2530004)
(defconstant +done-mark+      #xD2530000)
(defconstant +svc-imm-done+   #x7F)
(defconstant +esr-svc-done+   #x5600007F)

;; Condition codes
(defconstant +cond-eq+ 0)
(defconstant +cond-lt+ 11)
(defconstant +cond-gt+ 12)

;; Test operands
(defconstant +bf-x1+     #xFEDCBA9876543210)
(defconstant +bf-x2+     #x0123456789ABCDEF)
(defconstant +bf-clz-in+ #x0000FFFFFFFFFFFF)
(defconstant +bf-cls-in+ #xFFFF800000000000)
(defconstant +mul-x5+    #x123456789ABCDEF0)
(defconstant +mul-x6+    #xFEDCBA9876543210)
(defconstant +div-num+   #xFFFFFFFFFFFFFFF6) ; -10 signed / 2^64-10 unsigned
(defconstant +div-den+   5)
(defconstant +add-lo1+   #xFFFFFFFFFFFFFF00)
(defconstant +add-hi1+   1)
(defconstant +add-lo2+   #x0000000000000200)
(defconstant +add-hi2+   2)
(defconstant +sub-lo1+   #x0000000000000100)
(defconstant +sub-hi1+   5)
(defconstant +sub-lo2+   #x0000000000000200)
(defconstant +sub-hi2+   2)

;; Expected 64-bit results (verified in Python)
(defconstant +want-ubfx+      #x0000000000005432)
(defconstant +want-sbfx+      #xFFFFFFFFFFFFFFFE)
(defconstant +want-bfi+       #xFEDCBA987CDEF210)
(defconstant +want-extr+      #x32100123456789AB)
(defconstant +want-rbit+      #x084C2A6E195D3B7F)
(defconstant +want-rev+       #x1032547698BADCFE)
(defconstant +want-rev32+     #x98BADCFE10325476)
(defconstant +want-rev16+     #xDCFE98BA54761032)
(defconstant +want-clz+       16)
(defconstant +want-cls+       16)
(defconstant +want-umulh+     #x121FA00AD77D7422)
(defconstant +want-smulh+     #xFFEB49923CC09532)
(defconstant +want-madd+      177)
(defconstant +want-msub+      23)
(defconstant +want-udiv+      #x3333333333333331)
(defconstant +want-sdiv+      #xFFFFFFFFFFFFFFFE)
(defconstant +want-add128-lo+ #x0000000000000100)
(defconstant +want-add128-hi+ 4)
(defconstant +want-sub128-lo+ #xFFFFFFFFFFFFFF00)
(defconstant +want-sub128-hi+ 2)
(defconstant +want-csinv+     #xFFFFFFFFFFFFFFEB)
(defconstant +want-csneg+     #xFFFFFFFFFFFFFFEC)

;; Shared mailbox offsets relative to +shared+ (#x80020000)
(defconstant +mb-el3-cur+    #x000)
(defconstant +mb-el2-cur+    #x010)
(defconstant +mb-el1-cur+    #x020)
(defconstant +mb-el0-seen+   #x030)
(defconstant +mb-el0-spsr+   #x040)
(defconstant +mb-done-esr+   #x050)
(defconstant +mb-unexp-cnt+  #x060)
(defconstant +mb-unexp-esr+  #x064)
(defconstant +mb-done-cnt+   #x068)
(defconstant +mb-done-flag+  #x06C)
(defconstant +mb-bar-done+   #x100)

;; Per-core result slots (stride #x100 = 256 bytes per core)
(defconstant +mb-res-base+    #x400)
(defconstant +mb-res-stride+  #x100)
(defconstant +slot-ubfx+      #x00)
(defconstant +slot-sbfx+      #x08)
(defconstant +slot-bfi+       #x10)
(defconstant +slot-extr+      #x18)
(defconstant +slot-rbit+      #x20)
(defconstant +slot-rev+       #x28)
(defconstant +slot-rev32+     #x30)
(defconstant +slot-rev16+     #x38)
(defconstant +slot-clz+       #x40)
(defconstant +slot-cls+       #x48)
(defconstant +slot-umulh+     #x50)
(defconstant +slot-smulh+     #x58)
(defconstant +slot-madd+      #x60)
(defconstant +slot-msub+      #x68)
(defconstant +slot-udiv+      #x70)
(defconstant +slot-sdiv+      #x78)
(defconstant +slot-udiv0+     #x80)
(defconstant +slot-sdiv0+     #x88)
(defconstant +slot-add128-lo+ #x90)
(defconstant +slot-add128-hi+ #x98)
(defconstant +slot-sub128-lo+ #xA0)
(defconstant +slot-sub128-hi+ #xA8)
(defconstant +slot-csel-t+    #xB0)
(defconstant +slot-csel-f+    #xB8)
(defconstant +slot-csinc+     #xC0)
(defconstant +slot-csinv+     #xC8)
(defconstant +slot-csneg+     #xD0)
(defconstant +slot-ccmp-imm+  #xD8)
(defconstant +slot-ccmp-reg+  #xE0)
(defconstant +slot-ccmn-imm+  #xE8)

;; Low-level SoC helpers
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa (logand v #xFFFFFFFF) +all+))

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

;; AArch64 helpers (verified against src/isa/arm/a64/gen/enc.lisp)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-x (rd rm)          (logior #xAA0003E0 (ash rm 16) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)       (logior #xF9000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))

;; 64-bit Bitfield & Bit-Manipulation helpers (from src/isa/arm/a64/gen/enc.lisp)
(defun a64-ubfm-x (rd rn immr imms)
  (logior #xD3400000 (ash (logand immr 63) 16) (ash (logand imms 63) 10) (ash rn 5) rd))
(defun a64-sbfm-x (rd rn immr imms)
  (logior #x93400000 (ash (logand immr 63) 16) (ash (logand imms 63) 10) (ash rn 5) rd))
(defun a64-bfm-x (rd rn immr imms)
  (logior #xB3400000 (ash (logand immr 63) 16) (ash (logand imms 63) 10) (ash rn 5) rd))
(defun a64-extr-x (rd rn rm imms)
  (logior #x93C00000 (ash rm 16) (ash (logand imms 63) 10) (ash rn 5) rd))
(defun a64-rbit-x  (rd rn) (logior #xDAC00000 (ash rn 5) rd))
(defun a64-rev16-x (rd rn) (logior #xDAC00400 (ash rn 5) rd))
(defun a64-rev32-x (rd rn) (logior #xDAC00800 (ash rn 5) rd))
(defun a64-rev-x   (rd rn) (logior #xDAC00C00 (ash rn 5) rd))
(defun a64-clz-x   (rd rn) (logior #xDAC01000 (ash rn 5) rd))
(defun a64-cls-x   (rd rn) (logior #xDAC01400 (ash rn 5) rd))

;; 64-bit Multiply-High, Divide & Extended Carry helpers
(defun a64-umulh (rd rn rm)     (logior #x9BC07C00 (ash rm 16) (ash rn 5) rd))
(defun a64-smulh (rd rn rm)     (logior #x9B407C00 (ash rm 16) (ash rn 5) rd))
(defun a64-madd-x (rd rn rm ra) (logior #x9B000000 (ash rm 16) (ash ra 10) (ash rn 5) rd))
(defun a64-msub-x (rd rn rm ra) (logior #x9B008000 (ash rm 16) (ash ra 10) (ash rn 5) rd))
(defun a64-udiv-x (rd rn rm)    (logior #x9AC00800 (ash rm 16) (ash rn 5) rd))
(defun a64-sdiv-x (rd rn rm)    (logior #x9AC00C00 (ash rm 16) (ash rn 5) rd))
(defun a64-adds-x (rd rn rm)    (logior #xAB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-adcs-x (rd rn rm)    (logior #xBA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-subs-x (rd rn rm)    (logior #xEB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-sbcs-x (rd rn rm)    (logior #xFA000000 (ash rm 16) (ash rn 5) rd))

;; 64-bit Conditional Select & Conditional Compare helpers
(defun a64-csel-x (rd rn rm cond)
  (logior #x9A800000 (ash rm 16) (ash (logand cond 15) 12) (ash rn 5) rd))
(defun a64-csinc-x (rd rn rm cond)
  (logior #x9A800400 (ash rm 16) (ash (logand cond 15) 12) (ash rn 5) rd))
(defun a64-csinv-x (rd rn rm cond)
  (logior #xDA800000 (ash rm 16) (ash (logand cond 15) 12) (ash rn 5) rd))
(defun a64-csneg-x (rd rn rm cond)
  (logior #xDA800400 (ash rm 16) (ash (logand cond 15) 12) (ash rn 5) rd))
(defun a64-ccmp-imm-x (rn imm5 nzcv cond)
  (logior #xFA400800 (ash (logand imm5 31) 16) (ash (logand cond 15) 12)
          (ash rn 5) (logand nzcv 15)))
(defun a64-ccmp-reg-x (rn rm nzcv cond)
  (logior #xFA400000 (ash rm 16) (ash (logand cond 15) 12)
          (ash rn 5) (logand nzcv 15)))
(defun a64-ccmn-imm-x (rn imm5 nzcv cond)
  (logior #xBA400800 (ash (logand imm5 31) 16) (ash (logand cond 15) 12)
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
  ;; Core 0 wakes Cores 1..3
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

;; Stage 2b: 4-Core CCPLEX EL2h -> EL1h
(defun emit-ccplex-el2 ()
  (emit-unexp-handler +el2-unexp+ 4)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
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
  (emit (a64-movz 9 #x8000 1))
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2 = RW(31)
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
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

;; Stage 2c: 4-Core EL1h (Bitfield/Bit-Manip, MulH/Div/Carry, CondSel/CondCmp -> EL0t)
(defun emit-ccplex-el1 ()
  (emit-unexp-handler +el1-unexp+ 0)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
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

  ;; X22 = per-core result base (+shared+ + +mb-res-base+ + core_id * 256)
  (emit-imm32 22 (+ +shared+ +mb-res-base+))
  (emit (a64-add-x-lsl 22 22 19 8))

  ;; 1) 64-bit Bitfield & Bit-Manipulation Suite
  (emit-imm64 1 +bf-x1+)
  (emit-imm64 2 +bf-x2+)
  (emit-imm64 3 +bf-clz-in+)
  (emit-imm64 4 +bf-cls-in+)

  (emit (a64-ubfm-x 10 1 8 23))    (emit (a64-strx 10 22 +slot-ubfx+))   ; UBFX X10, X1, #8, #16
  (emit (a64-sbfm-x 10 1 56 63))   (emit (a64-strx 10 22 +slot-sbfx+))   ; SBFX X10, X1, #56, #8
  (emit (a64-mov-x 10 1))
  (emit (a64-bfm-x 10 2 52 15))    (emit (a64-strx 10 22 +slot-bfi+))    ; BFI  X10, X2, #12, #16
  (emit (a64-extr-x 10 1 2 16))    (emit (a64-strx 10 22 +slot-extr+))   ; EXTR X10, X1, X2, #16
  (emit (a64-rbit-x 10 1))         (emit (a64-strx 10 22 +slot-rbit+))   ; RBIT X10, X1
  (emit (a64-rev-x 10 1))          (emit (a64-strx 10 22 +slot-rev+))    ; REV  X10, X1
  (emit (a64-rev32-x 10 1))        (emit (a64-strx 10 22 +slot-rev32+))  ; REV32 X10, X1
  (emit (a64-rev16-x 10 1))        (emit (a64-strx 10 22 +slot-rev16+))  ; REV16 X10, X1
  (emit (a64-clz-x 10 3))          (emit (a64-strx 10 22 +slot-clz+))    ; CLZ  X10, X3
  (emit (a64-cls-x 10 4))          (emit (a64-strx 10 22 +slot-cls+))    ; CLS  X10, X4

  ;; 2) 64-bit Multiply-High, Divide & Extended Carry Suite
  (emit-imm64 5 +mul-x5+)
  (emit-imm64 6 +mul-x6+)
  (emit (a64-umulh 10 5 6))        (emit (a64-strx 10 22 +slot-umulh+))
  (emit (a64-smulh 10 5 6))        (emit (a64-strx 10 22 +slot-smulh+))

  (emit-imm32 7 7)
  (emit-imm32 8 11)
  (emit-imm32 9 100)
  (emit (a64-madd-x 10 7 8 9))     (emit (a64-strx 10 22 +slot-madd+))   ; 100 + 7*11 = 177
  (emit (a64-msub-x 10 7 8 9))     (emit (a64-strx 10 22 +slot-msub+))   ; 100 - 7*11 = 23

  (emit-imm64 11 +div-num+)
  (emit-imm32 12 +div-den+)
  (emit (a64-udiv-x 10 11 12))     (emit (a64-strx 10 22 +slot-udiv+))
  (emit (a64-sdiv-x 10 11 12))     (emit (a64-strx 10 22 +slot-sdiv+))
  (emit (a64-udiv-x 10 11 31))     (emit (a64-strx 10 22 +slot-udiv0+))  ; div-by-zero -> 0
  (emit (a64-sdiv-x 10 11 31))     (emit (a64-strx 10 22 +slot-sdiv0+))  ; div-by-zero -> 0

  ;; 128-bit ADDS / ADCS with carry propagation
  (emit-imm64 1 +add-lo1+)
  (emit-imm64 2 +add-hi1+)
  (emit-imm64 3 +add-lo2+)
  (emit-imm64 4 +add-hi2+)
  (emit (a64-adds-x 10 1 3))       (emit (a64-strx 10 22 +slot-add128-lo+))
  (emit (a64-adcs-x 10 2 4))       (emit (a64-strx 10 22 +slot-add128-hi+))

  ;; 128-bit SUBS / SBCS with borrow propagation
  (emit-imm64 1 +sub-lo1+)
  (emit-imm64 2 +sub-hi1+)
  (emit-imm64 3 +sub-lo2+)
  (emit-imm64 4 +sub-hi2+)
  (emit (a64-subs-x 10 1 3))       (emit (a64-strx 10 22 +slot-sub128-lo+))
  (emit (a64-sbcs-x 10 2 4))       (emit (a64-strx 10 22 +slot-sub128-hi+))

  ;; 3) 64-bit Conditional Select & Conditional Compare Suite
  (emit-imm32 7 10)
  (emit-imm32 8 20)
  (emit (a64-subs-x 31 7 8))                                              ; CMP X7, X8 (LT)
  (emit (a64-csel-x 10 7 8 +cond-lt+))  (emit (a64-strx 10 22 +slot-csel-t+))  ; 10
  (emit (a64-csel-x 10 7 8 +cond-gt+))  (emit (a64-strx 10 22 +slot-csel-f+))  ; 20
  (emit (a64-csinc-x 10 7 8 +cond-gt+)) (emit (a64-strx 10 22 +slot-csinc+))   ; 21
  (emit (a64-csinv-x 10 7 8 +cond-gt+)) (emit (a64-strx 10 22 +slot-csinv+))   ; ~20
  (emit (a64-csneg-x 10 7 8 +cond-gt+)) (emit (a64-strx 10 22 +slot-csneg+))   ; -20

  ;; CCMP imm on false cond (EQ fails -> NZCV := #b0100 => Z=1 => EQ true)
  (emit (a64-subs-x 31 7 8))
  (emit (a64-ccmp-imm-x 7 10 #b0100 +cond-eq+))
  (emit (a64-csel-x 10 7 8 +cond-eq+))  (emit (a64-strx 10 22 +slot-ccmp-imm+)) ; 10

  ;; CCMP reg on true cond (EQ passes -> compares 10 vs 20 => LT true)
  (emit (a64-subs-x 31 7 7))
  (emit (a64-ccmp-reg-x 7 8 0 +cond-eq+))
  (emit (a64-csel-x 10 7 8 +cond-lt+))  (emit (a64-strx 10 22 +slot-ccmp-reg+)) ; 10

  ;; CCMN imm on true cond (EQ passes -> -1 + 1 == 0 => Z=1 => EQ true)
  (emit-imm64 15 #xFFFFFFFFFFFFFFFF)
  (emit (a64-subs-x 31 7 7))
  (emit (a64-ccmn-imm-x 15 1 0 +cond-eq+))
  (emit (a64-csel-x 10 7 8 +cond-eq+))  (emit (a64-strx 10 22 +slot-ccmn-imm+)) ; 10

  ;; Barrier before dropping to EL0t
  (emit-barrier +mb-bar-done+)

  ;; Drop cleanly to EL0t (X19 carries core_id; never read MPIDR_EL1 in EL0)
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; EL0t Synchronous Handler (VBAR_EL1 + 0x400): expects SVC #0x7F
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 9))                          ; W9 = ESR_EL1
  (emit-imm32 10 +esr-svc-done+)
  (emit (logior #x6B0A001F (ash 9 5)))                  ; CMP W9, W10
  (let ((b-unexp *emit-pc*))
    (emit 0)
    (emit (a64-strw 9 21 +mb-done-esr+))
    (emit (a64-mrs 3 0 4 0 0 10))                       ; SPSR_EL1
    (emit (a64-strw 10 21 +mb-el0-spsr+))
    (emit (a64-dsb-ish))
    (emit-imm32 24 (+ +shared+ +mb-done-cnt+))
    (emit-atomic-inc 24 25 26)
    (emit-wait-eq 20 +mb-done-cnt+ 4)
    ;; Core 0 stamps PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2530000
    (emit (a64-cmp-w-imm 19 0))
    (let ((b-done-sec *emit-pc*))
      (emit 0)
      (emit-imm32 11 +pmc+)
      (emit-imm32 12 4)
      (emit (a64-strw 12 11 #x05C))                     ; PMC_SCRATCH3 = 4
      (emit-imm32 12 +done-mark+)
      (emit (a64-strw 12 11 #x060))                     ; PMC_SCRATCH4 = #xD2530000
      (emit-imm32 12 1)
      (emit (a64-strw 12 20 +mb-done-flag+))
      (let ((lbl *emit-pc*)) (patch32 b-done-sec (a64-b-ne (ash (- lbl b-done-sec) -2)))))
    (emit (a64-b 0))
    (let ((lbl *emit-pc*)) (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2)))))

  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2))))

(defun run-test ()
  (soc-reset)
  (setq sys.nx.soc::*soc-unmapped* 0)
  (dotimes (i 512) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))

  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 360000)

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

  (check "All 4 cores passed 64-bit UBFX/SBFX/BFI/EXTR/RBIT/REV/REV32/REV16/CLZ/CLS"
         (loop for c from 0 below 4
               for base = (+ +shared+ +mb-res-base+ (* c +mb-res-stride+))
               collect (list (r64 (+ base +slot-ubfx+))
                             (r64 (+ base +slot-sbfx+))
                             (r64 (+ base +slot-bfi+))
                             (r64 (+ base +slot-extr+))
                             (r64 (+ base +slot-rbit+))
                             (r64 (+ base +slot-rev+))
                             (r64 (+ base +slot-rev32+))
                             (r64 (+ base +slot-rev16+))
                             (r64 (+ base +slot-clz+))
                             (r64 (+ base +slot-cls+))))
         (loop repeat 4
               collect (list +want-ubfx+ +want-sbfx+ +want-bfi+ +want-extr+
                             +want-rbit+ +want-rev+ +want-rev32+ +want-rev16+
                             +want-clz+ +want-cls+)))

  (check "All 4 cores passed 64-bit UMULH/SMULH/MADD/MSUB/UDIV/SDIV/div0 and 128-bit ADDS/ADCS/SUBS/SBCS"
         (loop for c from 0 below 4
               for base = (+ +shared+ +mb-res-base+ (* c +mb-res-stride+))
               collect (list (r64 (+ base +slot-umulh+))
                             (r64 (+ base +slot-smulh+))
                             (r64 (+ base +slot-madd+))
                             (r64 (+ base +slot-msub+))
                             (r64 (+ base +slot-udiv+))
                             (r64 (+ base +slot-sdiv+))
                             (r64 (+ base +slot-udiv0+))
                             (r64 (+ base +slot-sdiv0+))
                             (r64 (+ base +slot-add128-lo+))
                             (r64 (+ base +slot-add128-hi+))
                             (r64 (+ base +slot-sub128-lo+))
                             (r64 (+ base +slot-sub128-hi+))))
         (loop repeat 4
               collect (list +want-umulh+ +want-smulh+ +want-madd+ +want-msub+
                             +want-udiv+ +want-sdiv+ 0 0
                             +want-add128-lo+ +want-add128-hi+
                             +want-sub128-lo+ +want-sub128-hi+)))

  (check "All 4 cores passed 64-bit CSEL/CSINC/CSINV/CSNEG and CCMP/CCMN"
         (loop for c from 0 below 4
               for base = (+ +shared+ +mb-res-base+ (* c +mb-res-stride+))
               collect (list (r64 (+ base +slot-csel-t+))
                             (r64 (+ base +slot-csel-f+))
                             (r64 (+ base +slot-csinc+))
                             (r64 (+ base +slot-csinv+))
                             (r64 (+ base +slot-csneg+))
                             (r64 (+ base +slot-ccmp-imm+))
                             (r64 (+ base +slot-ccmp-reg+))
                             (r64 (+ base +slot-ccmn-imm+))))
         (loop repeat 4
               collect (list 10 20 21 +want-csinv+ +want-csneg+ 10 10 10)))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               sys.nx.soc::*soc-unmapped*)
         (list 1 4 +done-mark+ 0 0))

  (format t "nx_coldboot_smp4_a64_bitfield_muldiv_cond_slice253: all passed~%"))

(run-test)
