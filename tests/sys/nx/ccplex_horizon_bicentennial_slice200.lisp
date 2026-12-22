;;;; ccplex_horizon_bicentennial_slice200.lisp - Slice 200 Bicentennial Grand
;;;; Milestone: Unified Horizon OS Full Exception, Trap, JIT Cache, Lazy
;;;; FPU/NEON & Dual-Core SMP WFE/SEV Wakeup Test (unifying Slices 196-199).
;;;; Live Core 0 & Core 1 Secure EL3 -> NS EL2h (VBAR_EL2 1-insn stub + handler
;;;; at +0x800, Core 0 CPTR_EL2.TFP=1) -> NS EL1h (4 KiB split MMU, TTBR0_EL1
;;;; ASID=1, VBAR_EL1 1-insn stubs + handler at +0x800, CPACR_EL1.FPEN=01) ->
;;;; EL0t:
;;;;   Stage 1 (CNTKCTL_EL1 & SCTLR_EL1 Trap Controls + Live JIT SMC):
;;;;     CNTVCT_EL0 (EC=0x18 -> EL0VCTEN=1, monotonic after soc-advance 10),
;;;;     CTR_EL0 (UCT=1), DC ZVA (DZE=1), DC CVAU (UCI=1), IC IVAU, then patch
;;;;     and execute live EL0 JIT function (0x200 -> 0x600) with full cache
;;;;     coherency (DC CVAU + DSB ISH + IC IVAU + DSB ISH + ISB).
;;;;   Stage 2 (Lazy FPU/NEON Context Switch CPACR_EL1.FPEN + CPTR_EL2.TFP):
;;;;     Core 0 EL0t executes 128-bit NEON LDR Q0 / ADD V2.4S -> traps EL1
;;;;     (FPEN=01 -> 11, EC=0x07) then EL2 (TFP=1 -> 0, EC=0x07) -> verifies
;;;;     exact 128-bit Q2 = Q0 + Q1.
;;;;   Stage 3 (Alignment Faults A/SA0/PC + BRK #0x200 + DAIF):
;;;;     EL1h verifies MSR DAIFSet/DAIFClr readbacks; Core 0 EL0t triggers
;;;;     SCTLR_EL1.A unaligned LDR (EC=0x24, DFSC=0x21), SA0 unaligned SP
;;;;     (EC=0x26), PC alignment fault (EC=0x22 via BLR VA|2, recovered via
;;;;     ELR := X30), and BRK #0x200 (EC=0x3C, ISS=0x200).
;;;;   Stage 4 (PMUSERENR_EL0 + nTWI/nTWE + Dual-Core SMP WFE/SEV Wakeup):
;;;;     Core 0 EL0t triggers PMCCNTR_EL0 trap (EC=0x18 -> EN=1, E=1,
;;;;     PMCNTENSET=0x80000000, strictly increasing reads), WFI (EC=0x01,
;;;;     TI=0) and WFE (EC=0x01, TI=1, clearing ERET event register first),
;;;;     then sends 0xCAFE0200 + DMB ISH + flag + DSB ISH + SEV to wake Core 1
;;;;     from its WFE loop -> Core 1 reads 0xCAFE0200 and writes ack 0xBEEF0200.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-ccplex-horizon-bicentennial-slice200
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-horizon-bicentennial-slice200)

;; SoC MMIO physical bases
(defconstant +car+      #x60006000)
(defconstant +flow+     #x60007000)
(defconstant +sb+       #x6000C000)
(defconstant +pmc+      #x7000E400)
(defconstant +tzram-c0+ #x7C010000)
(defconstant +tzram-c1+ #x7C010400)

;; Identity-mapped 4 KiB split MMU DRAM layout (ASID=1)
;; Collision-free 64-entry TLB slots across all active pages:
;;   EL1: idx 18 (+vbar-el2-pa+), 20 (+vbar-el1-pa+), 34 (+el1-mb+), 35 (+el2-mb+)
;;   EL0: idx 0 (+el0-c0-entry+), 1 (+el0-c1-entry+), 19 (+sp0-c0+), 21 (+sp0-c1+),
;;        36 (+el0-mb+), 37 (+unalign-buf+), 38 (+fpu-in+), 39 (+fpu-out+),
;;        48 (+zva-buf+), 49 (+jit-buf+)
(defconstant +el1-c0-entry+ #x80010000)
(defconstant +el1-c1-entry+ #x80010400)
(defconstant +el2-c0-entry+ #x80011000)
(defconstant +el2-c1-entry+ #x80011400)
(defconstant +vbar-el2-pa+  #x80012000)
(defconstant +vbar-el1-pa+  #x80014000)
(defconstant +sp3-c0+       #x80018000)
(defconstant +sp3-c1+       #x80018800)
(defconstant +sp2-c0+       #x80019000)
(defconstant +sp2-c1+       #x80019800)
(defconstant +sp1-c0+       #x8001A000)
(defconstant +sp1-c1+       #x8001A800)
(defconstant +el1-mb+       #x80022000)
(defconstant +el2-mb+       #x80023000)
(defconstant +pt-l1+        #x80040000)
(defconstant +pt-l2+        #x80041000)
(defconstant +pt-l3-el1+    #x80042000)
(defconstant +pt-l3-el0+    #x80043000)

(defconstant +el0-c0-entry+ #x80200000)
(defconstant +el0-c1-entry+ #x80201000)
(defconstant +sp0-c0+       #x80213000)
(defconstant +sp0-c1+       #x80215000)
(defconstant +el0-mb+       #x80224000)
(defconstant +unalign-buf+  #x80225000)
(defconstant +fpu-in+       #x80226000)
(defconstant +fpu-out+      #x80227000)
(defconstant +zva-buf+      #x80230000)
(defconstant +jit-buf+      #x80231000)

;; Page-table descriptors (T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, IPS=0)
(defconstant +tcr-val+      #x0000000080190019)
(defconstant +pte-table+    #x3)
(defconstant +pte-el1-attr+ #x703)
(defconstant +pte-el0-attr+ #x743)
(defconstant +asid-1+       1)

;; Control values
(defconstant +sctlr-c0-init+ #x01017)   ; M(0)|A(1)|C(2)|SA0(4)|I(12)
(defconstant +sctlr-c1-init+ #x41005)   ; M(0)|C(2)|I(12)|nTWE(18)
(defconstant +bit-a+         (ash 1 1))
(defconstant +bit-sa0+       (ash 1 4))
(defconstant +bit-dze+       (ash 1 14))
(defconstant +bit-uct+       (ash 1 15))
(defconstant +bit-ntwe+      (ash 1 18))
(defconstant +bit-uci+       (ash 1 26))
(defconstant +fpen-el1+      #x100000)  ; CPACR_EL1.FPEN = 01
(defconstant +fpen-both+     #x300000)  ; CPACR_EL1.FPEN = 11
(defconstant +cptr-tfp+      #x400)     ; CPTR_EL2.TFP = 1

;; Expected ESR values (IL=1 << 25)
(defconstant +esr-cntvct+    (logior #x62000000 (ash 3 20) (ash 2 17) (ash 3 14) (ash 14 10) (ash 0 5) (ash 0 1) 1))
(defconstant +esr-ctr+       (logior #x62000000 (ash 3 20) (ash 1 17) (ash 3 14) (ash 0 10)  (ash 1 5) (ash 0 1) 1))
(defconstant +esr-dczva+     (logior #x62000000 (ash 1 20) (ash 1 17) (ash 3 14) (ash 7 10)  (ash 2 5) (ash 4 1) 0))
(defconstant +esr-dccvau+    (logior #x62000000 (ash 1 20) (ash 1 17) (ash 3 14) (ash 7 10)  (ash 2 5) (ash 11 1) 0))
(defconstant +esr-fp-trap+   #x1FE00000) ; EC=0x07
(defconstant +esr-align+     #x92000021) ; EC=0x24, DFSC=0x21
(defconstant +esr-sp-align+  #x9A000000) ; EC=0x26
(defconstant +esr-pc-align+  #x8A000000) ; EC=0x22
(defconstant +esr-brk-200+   #xF2000200) ; EC=0x3C, ISS=0x200
(defconstant +esr-pmccntr+   #x6230E41B) ; EC=0x18
(defconstant +esr-wfi+       #x07E00000) ; EC=0x01, TI=0
(defconstant +esr-wfe+       #x07E00001) ; EC=0x01, TI=1

;; Expected test values
(defconstant +a57-ctr+       #x8444C004)
(defconstant +sentinel+      #xDEADBEEF)
(defconstant +jit-val-1+     #x200)
(defconstant +jit-val-2+     #x600)
(defconstant +unalign-va+    (+ +unalign-buf+ 1))
(defconstant +unalign-want+  #x55443322)
(defconstant +sp-want+       #xCAFEBABE)
(defconstant +pc-bad-va+     (logior +el0-c0-entry+ 2))
(defconstant +mail-payload+  #xCAFE0200)
(defconstant +mail-ack+      #xBEEF0200)
(defconstant +done-c0+       #xC0200D0E)
(defconstant +done-c1+       #xC1200D0E)

(defparameter *fpu-q0* '(#x11110001 #x22220002 #x33330003 #x44440004))
(defparameter *fpu-q1* '(#x00000010 #x00000020 #x00000030 #x00000040))
(defparameter *fpu-q2* '(#x11110011 #x22220022 #x33330033 #x44440044))

;; EL1 mailbox layout (+el1-mb+)
(defconstant +mb1-trap-cnt+     #x00)
(defconstant +mb1-unexpected+   #x04)
(defconstant +mb1-unexpected-e+ #x08)
(defconstant +mb1-s1-cnt+       #x0C)
(defconstant +mb1-s1-esrs+      #x10) ; 4 x u32
(defconstant +mb1-fp-cnt+       #x20)
(defconstant +mb1-fp-esr+       #x24)
(defconstant +mb1-align-cnt+    #x28)
(defconstant +mb1-align-esr+    #x2C)
(defconstant +mb1-align-far+    #x30) ; u64
(defconstant +mb1-sp-cnt+       #x38)
(defconstant +mb1-sp-esr+       #x3C)
(defconstant +mb1-pc-cnt+       #x40)
(defconstant +mb1-pc-esr+       #x44)
(defconstant +mb1-pc-far+       #x48) ; u64
(defconstant +mb1-brk-cnt+      #x50)
(defconstant +mb1-brk-esr+      #x54)
(defconstant +mb1-pmu-cnt+      #x58)
(defconstant +mb1-pmu-esr+      #x5C)
(defconstant +mb1-wfi-cnt+      #x60)
(defconstant +mb1-wfi-esr+      #x64)
(defconstant +mb1-wfe-cnt+      #x68)
(defconstant +mb1-wfe-esr+      #x6C)
(defconstant +mb1-daif-base+    #x70) ; 7 x u32

;; EL2 mailbox layout (+el2-mb+)
(defconstant +mb2-fp-cnt+       #x00)
(defconstant +mb2-unexpected+   #x04)
(defconstant +mb2-fp-esr+       #x08)

;; EL0 mailbox layout (+el0-mb+)
(defconstant +mb0-stage+        #x00)
(defconstant +mb0-go+           #x04)
(defconstant +mb0-vct0+         #x08) ; u64
(defconstant +mb0-vct1+         #x10) ; u64
(defconstant +mb0-ctr+          #x18)
(defconstant +mb0-jit1+         #x1C)
(defconstant +mb0-jit2+         #x20)
(defconstant +mb0-unalign-val+  #x24)
(defconstant +mb0-sp-val+       #x28)
(defconstant +mb0-after-pc+     #x2C)
(defconstant +mb0-after-brk+    #x30)
(defconstant +mb0-pmu-t1+       #x38) ; u64
(defconstant +mb0-pmu-t2+       #x40) ; u64
(defconstant +mb0-after-wfi+    #x48)
(defconstant +mb0-after-wfe+    #x4C)
(defconstant +mb0-c1-ready+     #x50)
(defconstant +mb0-mail-data+    #x54)
(defconstant +mb0-mail-flag+    #x58)
(defconstant +mb0-c1-got+       #x5C)
(defconstant +mb0-c1-ack+       #x60)
(defconstant +mb0-done-c0+      #x64)
(defconstant +mb0-done-c1+      #x68)

;; --- Minimal AArch64 assembler helpers -------------------------------------
(defparameter *cursor* 0)
(defun emit (w) (dev-dma-write32 *cursor* (logand w #xFFFFFFFF)) (incf *cursor* 4))
(defun emit-at (addr w) (dev-dma-write32 addr (logand w #xFFFFFFFF)))
(defun w32-mmio (addr v) (soc-write addr 4 (logand v #xFFFFFFFF)))
(defun w64-dma (addr v)
  (dev-dma-write32 addr (logand v #xFFFFFFFF))
  (dev-dma-write32 (+ addr 4) (logand (ash v -32) #xFFFFFFFF)))
(defun r64-dma (addr)
  (logior (dev-dma-read32 addr)
          (ash (dev-dma-read32 (+ addr 4)) 32)))
(defun write-q (addr lanes)
  (let ((off 0))
    (dolist (v lanes)
      (emit-at (+ addr off) v)
      (incf off 4))))
(defun read-q (addr)
  (list (dev-dma-read32 (+ addr 0))
        (dev-dma-read32 (+ addr 4))
        (dev-dma-read32 (+ addr 8))
        (dev-dma-read32 (+ addr 12))))

(defun a64-nop ()                #xD503201F)
(defun a64-wfe ()                #xD503205F)
(defun a64-wfi ()                #xD503207F)
(defun a64-sev ()                #xD503209F)
(defun a64-dmb-ish ()            #xD5033BBF)
(defun a64-dsb-ish ()            #xD5033B9F)
(defun a64-dsb-sy ()             #xD5033F9F)
(defun a64-isb ()                #xD5033FDF)
(defun a64-eret ()               #xD69F03E0)
(defun a64-ret ()                #xD65F03C0)
(defun a64-brk (imm16)           (logior #xD4200000 (ash (logand imm16 #xFFFF) 5)))
(defun a64-blr (rn)              (logior #xD63F0000 (ash rn 5)))
(defun a64-b (off-words)         (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)      (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbz-w (rt off-words)  (logior #x34000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-add-w-imm (rd rn imm) (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn imm) (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)      (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-bic-x (rd rn rm)      (logior #x8A200000 (ash rm 16) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)         (logior #x91000000 (ash rn 5) 31))
(defun a64-ldr-w (rt rn off)     (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)     (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-x (rt rn off)     (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-str-w-reg-lsl2 (rt rn rm) (logior #xB8207800 (ash rm 16) (ash rn 5) rt))
(defun a64-ldr-q (rt rn off)     (logior #x3DC00000 (ash (ash off -4) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)     (logior #x3D800000 (ash (ash off -4) 10) (ash rn 5) rt))
(defun a64-add-4s (rd rn rm)     (logior #x4EA08400 (ash rm 16) (ash rn 5) rd))
(defun a64-movz-w (rd imm16)     (logior #x52800000 (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movz (rd imm16 hw)    (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)    (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr-daifset (imm4)    (logior #xD50340DF (ash (logand imm4 #xF) 8)))
(defun a64-msr-daifclr (imm4)    (logior #xD50340FF (ash (logand imm4 #xF) 8)))
(defun a64-sys (op1 crn crm op2 rt)
  (logior #xD5080000 (ash (logand op1 7) 16) (ash (logand crn 15) 12)
          (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))

(defun patch-b (at target)       (emit-at at (a64-b (ash (- target at) -2))))
(defun patch-b-ne (at target)    (emit-at at (a64-b-ne (ash (- target at) -2))))

(defun emit-imm64 (rd val)
  (let ((w0 (logand val #xFFFF))
        (w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd w0 0))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun emit-cmp-esr-ne (reg want-esr)
  (emit-imm64 20 want-esr)
  (emit (logior #xEB00001F (ash 20 16) (ash reg 5)))
  (let ((br-pos *cursor*))
    (emit 0)
    br-pos))

(defun emit-inc-mb1 (off)
  (emit (a64-ldr-w 17 16 off))
  (emit (a64-add-w-imm 17 17 1))
  (emit (a64-str-w 17 16 off)))

(defun emit-sctlr-set (bit-mask)
  (emit (a64-mrs 3 0 1 0 0 19))
  (emit-imm64 20 bit-mask)
  (emit (a64-orr-x 19 19 20))
  (emit (a64-msr 3 0 1 0 0 19)))

(defun emit-sctlr-clr (bit-mask)
  (emit (a64-mrs 3 0 1 0 0 19))
  (emit-imm64 20 bit-mask)
  (emit (a64-bic-x 19 19 20))
  (emit (a64-msr 3 0 1 0 0 19)))

;; 4 KiB L1 -> L2 -> L3 split page tables
(defun build-page-tables ()
  (dotimes (i 512)
    (w64-dma (+ +pt-l1+ (* i 8)) 0)
    (w64-dma (+ +pt-l2+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-el1+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-el0+ (* i 8)) 0))
  (w64-dma (+ +pt-l1+ (* 2 8)) (logior +pt-l2+ +pte-table+))
  (w64-dma (+ +pt-l2+ (* 0 8)) (logior +pt-l3-el1+ +pte-table+))
  (loop for idx from 16 to 47
        for pa = (+ #x80000000 (* idx #x1000))
        do (w64-dma (+ +pt-l3-el1+ (* idx 8)) (logior pa +pte-el1-attr+)))
  (w64-dma (+ +pt-l2+ (* 1 8)) (logior +pt-l3-el0+ +pte-table+))
  (loop for idx from 0 to 63
        for pa = (+ #x80200000 (* idx #x1000))
        do (w64-dma (+ +pt-l3-el0+ (* idx 8)) (logior pa +pte-el0-attr+))))

;; Secure EL3 stub -> NS EL2h
(defun emit-el3-stub (addr sp3 el2-entry)
  (setq *cursor* addr)
  (emit-imm64 0 sp3)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 19200000)                ; CNTFRQ_EL0 = 19.2 MHz
  (emit (a64-msr 3 3 14 0 0 0))
  (emit-imm64 0 #x80000000)             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 0))
  (emit-imm64 0 #x501)                  ; SCR_EL3: NS=1 | SMD=1 | RW=1
  (emit (a64-msr 3 6 1 1 0 0))
  (emit-imm64 0 #x3C9)                  ; SPSR_EL3: EL2h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-imm64 0 el2-entry)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; NS EL2h entry: install VBAR_EL2, set CPTR_EL2.TFP, drop to NS EL1h
(defun emit-el2-entry (addr sp2 cptr-val el1-entry)
  (setq *cursor* addr)
  (emit-imm64 0 sp2)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +vbar-el2-pa+)
  (emit (a64-msr 3 4 12 0 0 0))
  (emit-imm64 0 cptr-val)
  (emit (a64-msr 3 4 1 1 2 0))          ; CPTR_EL2.TFP
  (emit-imm64 0 #x3C5)                  ; SPSR_EL2: EL1h, DAIF masked
  (emit (a64-msr 3 4 4 0 0 0))
  (emit-imm64 0 el1-entry)
  (emit (a64-msr 3 4 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; VBAR_EL2: 1-insn vector stubs, handlers at +0x800 / +0x900
(defun emit-vbar-el2 ()
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380
                 #x480 #x500 #x580 #x600 #x680 #x700 #x780))
    (emit-at (+ +vbar-el2-pa+ off) (a64-b (ash (- #x900 off) -2))))
  (emit-at (+ +vbar-el2-pa+ #x400) (a64-b (ash #x400 -2)))
  (setq *cursor* (+ +vbar-el2-pa+ #x900))
  (emit-imm64 16 +el2-mb+)
  (emit-imm64 17 1)
  (emit (a64-str-w 17 16 +mb2-unexpected+))
  (emit (a64-b 0))
  (setq *cursor* (+ +vbar-el2-pa+ #x800))
  (emit-imm64 16 +el2-mb+)
  (emit (a64-mrs 3 4 5 2 0 18))
  (let ((br-bad (emit-cmp-esr-ne 18 +esr-fp-trap+)))
    (emit (a64-str-w 18 16 +mb2-fp-esr+))
    (emit (a64-ldr-w 17 16 +mb2-fp-cnt+))
    (emit (a64-add-w-imm 17 17 1))
    (emit (a64-str-w 17 16 +mb2-fp-cnt+))
    (emit-imm64 19 0)
    (emit (a64-msr 3 4 1 1 2 19))       ; CPTR_EL2.TFP = 0
    (emit (a64-isb))
    (emit (a64-eret))
    (patch-b-ne br-bad *cursor*))
  (emit-imm64 17 1)
  (emit (a64-str-w 17 16 +mb2-unexpected+))
  (emit (a64-b 0)))

;; NS EL1h entry: 4 KiB split MMU (ASID=1), VBAR_EL1, optional DAIF test, drop to EL0t
(defun emit-el1-entry (addr sp1 sctlr-val sp0 el0-entry test-daif-p)
  (setq *cursor* addr)
  (emit-imm64 0 sp1)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +vbar-el1-pa+)
  (emit (a64-msr 3 0 12 0 0 0))
  (emit-imm64 0 #xFF)
  (emit (a64-msr 3 0 10 2 0 0))         ; MAIR_EL1
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 0))          ; TCR_EL1
  (emit-imm64 0 (logior (ash +asid-1+ 48) +pt-l1+))
  (emit (a64-msr 3 0 2 0 0 0))          ; TTBR0_EL1 (ASID=1)
  (emit-imm64 0 +pt-l1+)
  (emit (a64-msr 3 0 2 0 1 0))          ; TTBR1_EL1
  (emit-imm64 0 0)
  (emit (a64-msr 3 0 14 1 0 0))         ; CNTKCTL_EL1 = 0
  (emit-imm64 0 +fpen-el1+)
  (emit (a64-msr 3 0 1 0 2 0))          ; CPACR_EL1.FPEN = 01
  (emit (a64-isb))
  (emit-imm64 0 sctlr-val)
  (emit (a64-msr 3 0 1 0 0 0))          ; SCTLR_EL1
  (emit (a64-isb))
  (when test-daif-p
    (emit-imm64 16 +el1-mb+)
    (emit (a64-mrs 3 3 4 2 1 17))       ; [0] 0x3C0
    (emit (a64-str-w 17 16 (+ +mb1-daif-base+ 0)))
    (emit (a64-msr-daifclr #xF))
    (emit (a64-mrs 3 3 4 2 1 17))       ; [1] 0x000
    (emit (a64-str-w 17 16 (+ +mb1-daif-base+ 4)))
    (emit (a64-msr-daifset #x2))
    (emit (a64-mrs 3 3 4 2 1 17))       ; [2] 0x080
    (emit (a64-str-w 17 16 (+ +mb1-daif-base+ 8)))
    (emit (a64-msr-daifset #x1))
    (emit (a64-mrs 3 3 4 2 1 17))       ; [3] 0x0C0
    (emit (a64-str-w 17 16 (+ +mb1-daif-base+ 12)))
    (emit (a64-msr-daifset #x4))
    (emit (a64-mrs 3 3 4 2 1 17))       ; [4] 0x1C0
    (emit (a64-str-w 17 16 (+ +mb1-daif-base+ 16)))
    (emit (a64-msr-daifset #x8))
    (emit (a64-mrs 3 3 4 2 1 17))       ; [5] 0x3C0
    (emit (a64-str-w 17 16 (+ +mb1-daif-base+ 20)))
    (emit (a64-msr-daifclr #x3))
    (emit (a64-mrs 3 3 4 2 1 17))       ; [6] 0x300
    (emit (a64-str-w 17 16 (+ +mb1-daif-base+ 24))))
  (emit-imm64 0 sp0)
  (emit (a64-msr 3 0 4 1 0 0))          ; SP_EL0
  (emit-imm64 0 0)
  (emit (a64-msr 3 0 4 0 0 0))          ; SPSR_EL1: EL0t
  (emit-imm64 0 el0-entry)
  (emit (a64-msr 3 0 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; VBAR_EL1: 1-insn branch stubs, unified handler at +0x800 (uses x16..x20 only)
(defun emit-vbar-el1 ()
  (let ((handler (+ +vbar-el1-pa+ #x800))
        (unexpected (+ +vbar-el1-pa+ #xC00)))
    (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380
                   #x480 #x500 #x580 #x600 #x680 #x700 #x780))
      (emit-at (+ +vbar-el1-pa+ off)
               (a64-b (ash (- unexpected (+ +vbar-el1-pa+ off)) -2))))
    (emit-at (+ +vbar-el1-pa+ #x400)
             (a64-b (ash (- handler (+ +vbar-el1-pa+ #x400)) -2)))

    (setq *cursor* handler)
    (emit-imm64 16 +el1-mb+)
    (emit (a64-mrs 3 0 5 2 0 18))       ; x18 = ESR_EL1
    (emit-inc-mb1 +mb1-trap-cnt+)

    ;; Stage 1a: CNTVCT_EL0 trap -> enable CNTKCTL_EL1.EL0VCTEN (bit 1)
    (let ((br (emit-cmp-esr-ne 18 +esr-cntvct+)))
      (emit (a64-ldr-w 17 16 +mb1-s1-cnt+))
      (emit-imm64 19 (+ +el1-mb+ +mb1-s1-esrs+))
      (emit (a64-str-w-reg-lsl2 18 19 17))
      (emit (a64-add-w-imm 17 17 1))
      (emit (a64-str-w 17 16 +mb1-s1-cnt+))
      (emit (a64-mrs 3 0 14 1 0 19))
      (emit-imm64 20 2)
      (emit (a64-orr-x 19 19 20))
      (emit (a64-msr 3 0 14 1 0 19))
      (emit (a64-isb))
      (emit (a64-eret))
      (patch-b-ne br *cursor*))

    ;; Stage 1b: CTR_EL0 trap -> set SCTLR_EL1.UCT
    (let ((br (emit-cmp-esr-ne 18 +esr-ctr+)))
      (emit (a64-ldr-w 17 16 +mb1-s1-cnt+))
      (emit-imm64 19 (+ +el1-mb+ +mb1-s1-esrs+))
      (emit (a64-str-w-reg-lsl2 18 19 17))
      (emit (a64-add-w-imm 17 17 1))
      (emit (a64-str-w 17 16 +mb1-s1-cnt+))
      (emit-sctlr-set +bit-uct+)
      (emit (a64-isb))
      (emit (a64-eret))
      (patch-b-ne br *cursor*))

    ;; Stage 1c: DC ZVA trap -> set SCTLR_EL1.DZE
    (let ((br (emit-cmp-esr-ne 18 +esr-dczva+)))
      (emit (a64-ldr-w 17 16 +mb1-s1-cnt+))
      (emit-imm64 19 (+ +el1-mb+ +mb1-s1-esrs+))
      (emit (a64-str-w-reg-lsl2 18 19 17))
      (emit (a64-add-w-imm 17 17 1))
      (emit (a64-str-w 17 16 +mb1-s1-cnt+))
      (emit-sctlr-set +bit-dze+)
      (emit (a64-isb))
      (emit (a64-eret))
      (patch-b-ne br *cursor*))

    ;; Stage 1d: DC CVAU trap -> set SCTLR_EL1.UCI
    (let ((br (emit-cmp-esr-ne 18 +esr-dccvau+)))
      (emit (a64-ldr-w 17 16 +mb1-s1-cnt+))
      (emit-imm64 19 (+ +el1-mb+ +mb1-s1-esrs+))
      (emit (a64-str-w-reg-lsl2 18 19 17))
      (emit (a64-add-w-imm 17 17 1))
      (emit (a64-str-w 17 16 +mb1-s1-cnt+))
      (emit-sctlr-set +bit-uci+)
      (emit (a64-isb))
      (emit (a64-eret))
      (patch-b-ne br *cursor*))

    ;; Stage 2: Lazy FPU/NEON trap (EC=0x07) -> set CPACR_EL1.FPEN=11
    (let ((br (emit-cmp-esr-ne 18 +esr-fp-trap+)))
      (emit-inc-mb1 +mb1-fp-cnt+)
      (emit (a64-str-w 18 16 +mb1-fp-esr+))
      (emit-imm64 19 +fpen-both+)
      (emit (a64-msr 3 0 1 0 2 19))
      (emit (a64-isb))
      (emit (a64-eret))
      (patch-b-ne br *cursor*))

    ;; Stage 3a: SCTLR_EL1.A Alignment Fault (EC=0x24, DFSC=0x21)
    (let ((br (emit-cmp-esr-ne 18 +esr-align+)))
      (emit-inc-mb1 +mb1-align-cnt+)
      (emit (a64-str-w 18 16 +mb1-align-esr+))
      (emit (a64-mrs 3 0 6 0 0 19))
      (emit (a64-str-x 19 16 +mb1-align-far+))
      (emit-sctlr-clr +bit-a+)
      (emit (a64-isb))
      (emit (a64-eret))
      (patch-b-ne br *cursor*))

    ;; Stage 3b: SCTLR_EL1.SA0 SP Alignment Fault (EC=0x26)
    (let ((br (emit-cmp-esr-ne 18 +esr-sp-align+)))
      (emit-inc-mb1 +mb1-sp-cnt+)
      (emit (a64-str-w 18 16 +mb1-sp-esr+))
      (emit-sctlr-clr +bit-sa0+)
      (emit (a64-isb))
      (emit (a64-eret))
      (patch-b-ne br *cursor*))

    ;; Stage 3c: PC Alignment Fault (EC=0x22) -> ELR_EL1 := X30
    (let ((br (emit-cmp-esr-ne 18 +esr-pc-align+)))
      (emit-inc-mb1 +mb1-pc-cnt+)
      (emit (a64-str-w 18 16 +mb1-pc-esr+))
      (emit (a64-mrs 3 0 6 0 0 19))
      (emit (a64-str-x 19 16 +mb1-pc-far+))
      (emit (a64-msr 3 0 4 0 1 30))
      (emit (a64-isb))
      (emit (a64-eret))
      (patch-b-ne br *cursor*))

    ;; Stage 3d: BRK #0x200 (EC=0x3C, ISS=0x200) -> ELR_EL1 += 4
    (let ((br (emit-cmp-esr-ne 18 +esr-brk-200+)))
      (emit-inc-mb1 +mb1-brk-cnt+)
      (emit (a64-str-w 18 16 +mb1-brk-esr+))
      (emit (a64-mrs 3 0 4 0 1 19))
      (emit (a64-add-x-imm 19 19 4))
      (emit (a64-msr 3 0 4 0 1 19))
      (emit (a64-isb))
      (emit (a64-eret))
      (patch-b-ne br *cursor*))

    ;; Stage 4a: PMCCNTR_EL0 trap (EC=0x18) -> enable PMUSERENR/PMCR/PMCNTENSET
    (let ((br (emit-cmp-esr-ne 18 +esr-pmccntr+)))
      (emit-inc-mb1 +mb1-pmu-cnt+)
      (emit (a64-str-w 18 16 +mb1-pmu-esr+))
      (emit-imm64 19 1)
      (emit (a64-msr 3 3 9 14 0 19))    ; PMUSERENR_EL0.EN = 1
      (emit (a64-msr 3 3 9 12 0 19))    ; PMCR_EL0.E = 1
      (emit-imm64 19 #x80000000)
      (emit (a64-msr 3 3 9 12 1 19))    ; PMCNTENSET_EL0 bit 31 = 1
      (emit (a64-isb))
      (emit (a64-eret))
      (patch-b-ne br *cursor*))

    ;; Stage 4b: WFI trap (EC=0x01, TI=0) -> ELR_EL1 += 4
    (let ((br (emit-cmp-esr-ne 18 +esr-wfi+)))
      (emit-inc-mb1 +mb1-wfi-cnt+)
      (emit (a64-str-w 18 16 +mb1-wfi-esr+))
      (emit (a64-mrs 3 0 4 0 1 19))
      (emit (a64-add-x-imm 19 19 4))
      (emit (a64-msr 3 0 4 0 1 19))
      (emit (a64-isb))
      (emit (a64-eret))
      (patch-b-ne br *cursor*))

    ;; Stage 4c: WFE trap (EC=0x01, TI=1) -> set nTWE=1, ELR_EL1 += 4
    (let ((br (emit-cmp-esr-ne 18 +esr-wfe+)))
      (emit-inc-mb1 +mb1-wfe-cnt+)
      (emit (a64-str-w 18 16 +mb1-wfe-esr+))
      (emit-sctlr-set +bit-ntwe+)
      (emit (a64-mrs 3 0 4 0 1 19))
      (emit (a64-add-x-imm 19 19 4))
      (emit (a64-msr 3 0 4 0 1 19))
      (emit (a64-isb))
      (emit (a64-eret))
      (patch-b-ne br *cursor*))

    (patch-b *cursor* unexpected)

    ;; Unexpected fault handler at +0xC00
    (setq *cursor* unexpected)
    (emit-imm64 16 +el1-mb+)
    (emit-inc-mb1 +mb1-unexpected+)
    (emit (a64-mrs 3 0 5 2 0 18))
    (emit (a64-str-w 18 16 +mb1-unexpected-e+))
    (emit (a64-dsb-sy))
    (emit (a64-b 0))))

;; Core 0 EL0t unified Stages 1..4
(defun emit-el0-c0 ()
  (setq *cursor* +el0-c0-entry+)
  (emit-imm64 10 +el0-mb+)
  (emit-imm64 2 +zva-buf+)
  (emit-imm64 3 +jit-buf+)

  ;; --- Stage 1: CNTKCTL_EL1 & SCTLR_EL1 traps + Live JIT SMC ---
  (emit (a64-mrs 3 3 14 0 2 0))         ; CNTVCT_EL0 (trap -> EL0VCTEN=1)
  (emit (a64-str-x 0 10 +mb0-vct0+))
  (emit-imm64 8 1)
  (emit (a64-str-w 8 10 +mb0-stage+))
  (let ((wait-pc *cursor*))
    (emit (a64-ldr-w 8 10 +mb0-go+))
    (emit (a64-cbz-w 8 (ash (- wait-pc *cursor*) -2))))
  (emit (a64-mrs 3 3 14 0 2 9))         ; CNTVCT_EL0 after (soc-advance 10)
  (emit (a64-str-x 9 10 +mb0-vct1+))
  (emit (a64-mrs 3 3 0 0 1 1))          ; CTR_EL0 (trap -> UCT=1)
  (emit (a64-str-w 1 10 +mb0-ctr+))
  (emit (a64-sys 3 7 4 1 2))            ; DC ZVA, x2 (trap -> DZE=1)
  (emit (a64-sys 3 7 11 1 2))           ; DC CVAU, x2 (trap -> UCI=1)
  (emit (a64-sys 3 7 5 1 2))            ; IC IVAU, x2 (no trap)
  ;; Live EL0 JIT SMC: 0x200 -> 0x600
  (emit-imm64 11 (a64-movz-w 0 +jit-val-1+))
  (emit (a64-str-w 11 3 0))
  (emit-imm64 12 (a64-ret))
  (emit (a64-str-w 12 3 4))
  (emit (a64-sys 3 7 11 1 3))
  (emit (a64-dsb-ish))
  (emit (a64-sys 3 7 5 1 3))
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit (a64-blr 3))
  (emit (a64-str-w 0 10 +mb0-jit1+))
  (emit-imm64 11 (a64-movz-w 0 +jit-val-2+))
  (emit (a64-str-w 11 3 0))
  (emit (a64-sys 3 7 11 1 3))
  (emit (a64-dsb-ish))
  (emit (a64-sys 3 7 5 1 3))
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit (a64-blr 3))
  (emit (a64-str-w 0 10 +mb0-jit2+))

  ;; --- Stage 2: Lazy FPU/NEON (CPACR_EL1.FPEN=01 -> EL1, CPTR_EL2.TFP=1 -> EL2) ---
  (emit-imm64 11 +fpu-in+)
  (emit (a64-ldr-q 0 11 0))
  (emit (a64-ldr-q 1 11 16))
  (emit (a64-add-4s 2 0 1))
  (emit-imm64 14 +fpu-out+)
  (emit (a64-str-q 0 14 0))
  (emit (a64-str-q 1 14 16))
  (emit (a64-str-q 2 14 32))

  ;; --- Stage 3: Alignment faults A/SA0/PC + BRK #0x200 ---
  (emit-imm64 1 +unalign-va+)
  (emit (a64-ldr-w 0 1 0))
  (emit (a64-str-w 0 10 +mb0-unalign-val+))
  (emit-imm64 2 (+ +sp0-c0+ 8))
  (emit (a64-mov-sp-x 2))
  (emit (a64-ldr-w 0 31 0))
  (emit (a64-str-w 0 10 +mb0-sp-val+))
  (emit-imm64 2 +sp0-c0+)
  (emit (a64-mov-sp-x 2))
  (emit-imm64 3 +pc-bad-va+)
  (emit (a64-blr 3))
  (emit-imm64 4 1)
  (emit (a64-str-w 4 10 +mb0-after-pc+))
  (emit (a64-brk #x200))
  (emit-imm64 4 1)
  (emit (a64-str-w 4 10 +mb0-after-brk+))

  ;; --- Stage 4: PMUSERENR_EL0 + nTWI/nTWE + Dual-Core SMP WFE/SEV ---
  (emit (a64-mrs 3 3 9 13 0 0))
  (emit (a64-str-x 0 10 +mb0-pmu-t1+))
  (dotimes (i 6)
    (declare (ignore i))
    (emit (a64-nop)))
  (emit (a64-mrs 3 3 9 13 0 1))
  (emit (a64-str-x 1 10 +mb0-pmu-t2+))
  (emit (a64-wfi))
  (emit-imm64 4 1)
  (emit (a64-str-w 4 10 +mb0-after-wfi+))
  (emit (a64-wfe))                      ; consume event register set by ERET from WFI
  (emit (a64-wfe))                      ; event=0 -> traps EC=0x01 (TI=1)
  (emit-imm64 4 1)
  (emit (a64-str-w 4 10 +mb0-after-wfe+))
  (let ((wait-rdy *cursor*))
    (emit (a64-ldr-w 4 10 +mb0-c1-ready+))
    (emit (a64-cbz-w 4 (ash (- wait-rdy *cursor*) -2))))
  (emit-imm64 5 +mail-payload+)
  (emit (a64-str-w 5 10 +mb0-mail-data+))
  (emit (a64-dmb-ish))
  (emit-imm64 6 1)
  (emit (a64-str-w 6 10 +mb0-mail-flag+))
  (emit (a64-dsb-ish))
  (emit (a64-sev))
  (emit-imm64 8 +done-c0+)
  (emit (a64-str-w 8 10 +mb0-done-c0+))
  (emit (a64-dsb-ish))
  (emit (a64-b 0)))

;; Core 1 EL0t: signal ready, sleep in WFE loop, ack Core 0 payload
(defun emit-el0-c1 ()
  (setq *cursor* +el0-c1-entry+)
  (emit-imm64 10 +el0-mb+)
  (emit-imm64 4 1)
  (emit (a64-str-w 4 10 +mb0-c1-ready+))
  (emit (a64-dsb-ish))
  (let ((loop-pc *cursor*))
    (emit (a64-wfe))
    (emit (a64-ldr-w 4 10 +mb0-mail-flag+))
    (emit (a64-cbz-w 4 (ash (- loop-pc *cursor*) -2))))
  (emit (a64-dmb-ish))
  (emit (a64-ldr-w 5 10 +mb0-mail-data+))
  (emit (a64-str-w 5 10 +mb0-c1-got+))
  (emit-imm64 6 +mail-ack+)
  (emit (a64-str-w 6 10 +mb0-c1-ack+))
  (emit (a64-dsb-ish))
  (emit-imm64 8 +done-c1+)
  (emit (a64-str-w 8 10 +mb0-done-c1+))
  (emit (a64-b 0)))

(defun check (label got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" label got want))
  (format t "ok ~A~%" label))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (w32-mmio #x700F0000 1)               ; SYSCTR_CNTCR.EN = 1 so CNTVCT_EL0 ticks
  (dotimes (i 40)
    (emit-at (+ +el1-mb+ (* i 4)) 0)
    (emit-at (+ +el0-mb+ (* i 4)) 0))
  (dotimes (i 16)
    (emit-at (+ +el2-mb+ (* i 4)) 0)
    (emit-at (+ +fpu-out+ (* i 4)) 0)
    (emit-at (+ +jit-buf+ (* i 4)) 0)
    (emit-at (+ +zva-buf+ (* i 4)) +sentinel+))
  (write-q +fpu-in+ *fpu-q0*)
  (write-q (+ +fpu-in+ 16) *fpu-q1*)
  (emit-at (+ +unalign-buf+ 0) #x44332211)
  (emit-at (+ +unalign-buf+ 4) #x88776655)
  (emit-at (+ +sp0-c0+ 8) +sp-want+)

  (build-page-tables)
  (emit-el3-stub +tzram-c0+ +sp3-c0+ +el2-c0-entry+)
  (emit-el3-stub +tzram-c1+ +sp3-c1+ +el2-c1-entry+)
  (emit-el2-entry +el2-c0-entry+ +sp2-c0+ +cptr-tfp+ +el1-c0-entry+)
  (emit-el2-entry +el2-c1-entry+ +sp2-c1+ 0 +el1-c1-entry+)
  (emit-vbar-el2)
  (emit-el1-entry +el1-c0-entry+ +sp1-c0+ +sctlr-c0-init+ +sp0-c0+ +el0-c0-entry+ t)
  (emit-el1-entry +el1-c1-entry+ +sp1-c1+ +sctlr-c1-init+ +sp0-c1+ +el0-c1-entry+ nil)
  (emit-vbar-el1)
  (emit-el0-c0)
  (emit-el0-c1)

  ;; Release CCPLEX Core 0 from TZRAM
  (w32-mmio (+ +pmc+ #x30) (logior #x100 0))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 15))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 14))
  (w32-mmio (+ +flow+ #x40) 1)
  (w32-mmio (+ +sb+ #x230) +tzram-c0+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (dotimes (i 30)
    (declare (ignore i))
    (ccplex-step))

  ;; Release CCPLEX Core 1 from TZRAM (CE1 = part 9)
  (w32-mmio (+ +sb+ #x230) +tzram-c1+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +pmc+ #x30) (logior #x100 9))
  (w32-mmio (+ +car+ #x454) (logior 2 (ash 1 17) (ash 1 29)))

  ;; Run until Core 0 finishes first CNTVCT_EL0 read
  (let ((steps 0))
    (loop while (and (< steps 3000)
                     (= (dev-dma-read32 (+ +el0-mb+ +mb0-stage+)) 0))
          do (ccplex-step)
             (incf steps)))
  (soc-advance 10)
  (emit-at (+ +el0-mb+ +mb0-go+) 1)

  ;; Run both cores to completion
  (let ((steps 0))
    (loop while (and (< steps 12000)
                     (or (/= (dev-dma-read32 (+ +el0-mb+ +mb0-done-c0+)) +done-c0+)
                         (/= (dev-dma-read32 (+ +el0-mb+ +mb0-done-c1+)) +done-c1+)))
          do (ccplex-step)
             (incf steps)))

  (check "Stage 1 CNTKCTL/SCTLR traps (4) + monotonic CNTVCT + DC ZVA + JIT 0x200->0x600"
         (let ((vct0 (r64-dma (+ +el0-mb+ +mb0-vct0+)))
               (vct1 (r64-dma (+ +el0-mb+ +mb0-vct1+))))
           (list (dev-dma-read32 (+ +el1-mb+ +mb1-s1-cnt+))
                 (dev-dma-read32 (+ +el1-mb+ +mb1-s1-esrs+ 0))
                 (dev-dma-read32 (+ +el1-mb+ +mb1-s1-esrs+ 4))
                 (dev-dma-read32 (+ +el1-mb+ +mb1-s1-esrs+ 8))
                 (dev-dma-read32 (+ +el1-mb+ +mb1-s1-esrs+ 12))
                 (and (> vct1 0) (> vct1 vct0))
                 (dev-dma-read32 (+ +el0-mb+ +mb0-ctr+))
                 (dev-dma-read32 +zva-buf+)
                 (dev-dma-read32 (+ +zva-buf+ 60))
                 (dev-dma-read32 (+ +el0-mb+ +mb0-jit1+))
                 (dev-dma-read32 (+ +el0-mb+ +mb0-jit2+))))
         (list 4 +esr-cntvct+ +esr-ctr+ +esr-dczva+ +esr-dccvau+
               t +a57-ctr+ 0 0 +jit-val-1+ +jit-val-2+))

  (check "Stage 2 lazy FPU/NEON EL1 FPEN + EL2 TFP traps EC=0x07 & Q2=Q0+Q1"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-fp-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-fp-esr+))
               (dev-dma-read32 (+ +el2-mb+ +mb2-fp-cnt+))
               (dev-dma-read32 (+ +el2-mb+ +mb2-fp-esr+))
               (read-q +fpu-out+)
               (read-q (+ +fpu-out+ 16))
               (read-q (+ +fpu-out+ 32)))
         (list 1 +esr-fp-trap+ 1 +esr-fp-trap+ *fpu-q0* *fpu-q1* *fpu-q2*))

  (check "Stage 3 align A/SA0/PC EC=0x24/0x26/0x22 + BRK #0x200 + DAIF"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-align-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-align-esr+))
               (r64-dma (+ +el1-mb+ +mb1-align-far+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-unalign-val+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-sp-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-sp-esr+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-sp-val+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-pc-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-pc-esr+))
               (r64-dma (+ +el1-mb+ +mb1-pc-far+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-after-pc+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-brk-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-brk-esr+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-after-brk+))
               (loop for i from 0 below 7
                     collect (dev-dma-read32 (+ +el1-mb+ +mb1-daif-base+ (* i 4)))))
         (list 1 +esr-align+ +unalign-va+ +unalign-want+
               1 +esr-sp-align+ +sp-want+
               1 +esr-pc-align+ +pc-bad-va+ 1
               1 +esr-brk-200+ 1
               '(#x3C0 #x000 #x080 #x0C0 #x1C0 #x3C0 #x300)))

  (let ((t1 (r64-dma (+ +el0-mb+ +mb0-pmu-t1+)))
        (t2 (r64-dma (+ +el0-mb+ +mb0-pmu-t2+))))
    (check "Stage 4 PMUSERENR + nTWI/nTWE + dual-core SMP WFE/SEV wakeup"
           (list (dev-dma-read32 (+ +el1-mb+ +mb1-pmu-cnt+))
                 (dev-dma-read32 (+ +el1-mb+ +mb1-pmu-esr+))
                 (and (> t1 0) (> t2 t1))
                 (dev-dma-read32 (+ +el1-mb+ +mb1-wfi-cnt+))
                 (dev-dma-read32 (+ +el1-mb+ +mb1-wfi-esr+))
                 (dev-dma-read32 (+ +el0-mb+ +mb0-after-wfi+))
                 (dev-dma-read32 (+ +el1-mb+ +mb1-wfe-cnt+))
                 (dev-dma-read32 (+ +el1-mb+ +mb1-wfe-esr+))
                 (dev-dma-read32 (+ +el0-mb+ +mb0-after-wfe+))
                 (dev-dma-read32 (+ +el0-mb+ +mb0-c1-ready+))
                 (dev-dma-read32 (+ +el0-mb+ +mb0-c1-got+))
                 (dev-dma-read32 (+ +el0-mb+ +mb0-c1-ack+)))
           (list 1 +esr-pmccntr+ t
                 1 +esr-wfi+ 1
                 1 +esr-wfe+ 1
                 1 +mail-payload+ +mail-ack+)))

  (check "Zero unexpected faults, EL1=12 EL2=1 traps, both cores done, unmapped == 0"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-trap-cnt+))
               (dev-dma-read32 (+ +el2-mb+ +mb2-fp-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-unexpected+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-unexpected-e+))
               (dev-dma-read32 (+ +el2-mb+ +mb2-unexpected+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-done-c0+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-done-c1+))
               *soc-unmapped*)
         (list 12 1 0 0 0 +done-c0+ +done-c1+ 0))

  (format t "nx_ccplex_horizon_bicentennial_slice200: all passed~%"))

(run-test)
