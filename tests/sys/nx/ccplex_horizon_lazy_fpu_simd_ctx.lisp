;;;; ccplex_horizon_lazy_fpu_simd_ctx.lisp - Slice 197 Horizon OS lazy FPU/NEON
;;;; context switch via CPACR_EL1.FPEN trap (EC=0x07), CPTR_EL2.TFP trap (EC=0x07),
;;;; and 128-bit Q-register + FPCR/FPSR save/restore across two EL0t threads.
;;;; Live Core 0 Secure EL3 -> NS EL2 (CPTR_EL2.TFP=1) -> NS EL1h (4 KiB split
;;;; MMU, ASID=1, CPACR_EL1.FPEN=01) -> EL0t Thread A / Thread B:
;;;;   1. Thread A executes NEON LDR Q0 -> traps to EL1h (FPEN=01, EC=0x07), EL1h
;;;;      sets FPEN=11 and ERETs -> retry traps to EL2 (TFP=1, EC=0x07), EL2 clears
;;;;      TFP=0 and ERETs -> Thread A computes Q2 = Q0 + Q1 and sets FPCR/FPSR.
;;;;   2. Thread A calls SVC #1 -> EL1h saves Q0..Q2 + FPCR/FPSR, resets FPEN=01
;;;;      (lazy disable), and switches to EL0t Thread B.
;;;;   3. Thread B executes NEON LDR Q0 -> traps to EL1h (FPEN=01, EC=0x07), EL1h
;;;;      sets FPEN=11 and ERETs -> Thread B overwrites Q0..Q2 and FPCR/FPSR with
;;;;      distinct values, verifies/stores them, and calls SVC #2.
;;;;   4. EL1h restores Thread A's saved Q0..Q2 + FPCR/FPSR and resumes Thread A;
;;;;      Thread A stores Q0..Q2 + FPCR/FPSR proving zero corruption by Thread B.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-ccplex-horizon-lazy-fpu-simd-ctx
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-horizon-lazy-fpu-simd-ctx)

;; SoC MMIO physical bases
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)

;; Identity-mapped 4 KiB split MMU DRAM layout (ASID=1)
;; L2[0] -> L3 EL1 table (0x80000000..0x801FFFFF): EL1 RWX, EL0 no access
(defconstant +el1-entry+    #x80010000)
(defconstant +el2-entry+    #x80011000)
(defconstant +vbar-el2-pa+  #x80012000)
(defconstant +vbar-el1-pa+  #x80014000)
(defconstant +sp3+          #x80018000)
(defconstant +sp2+          #x80019000)
(defconstant +sp1+          #x8001A000)
(defconstant +el1-mb+       #x80020000)
(defconstant +el2-mb+       #x80021000)
(defconstant +thr-a-save+   #x80022000)
(defconstant +pt-l1+        #x80040000)
(defconstant +pt-l2+        #x80041000)
(defconstant +pt-l3-el1+    #x80042000)
(defconstant +pt-l3-el0+    #x80043000)

;; L2[1] -> L3 EL0 table (0x80200000..0x803FFFFF): EL0 RWX, EL1 RW (non-exec)
(defconstant +thr-a-entry+  #x80200000)
(defconstant +thr-b-entry+  #x80201000)
(defconstant +sp0-a+        #x80210000)
(defconstant +sp0-b+        #x80211000)
(defconstant +thr-a-in+     #x80220000)
(defconstant +thr-a-out+    #x80221000)
(defconstant +thr-b-in+     #x80222000)
(defconstant +thr-b-out+    #x80223000)
(defconstant +el0-mb+       #x80224000)

;; Page-table descriptors (T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, IPS=0)
(defconstant +tcr-val+      #x0000000080190019)
(defconstant +pte-table+    #x3)
(defconstant +pte-el1-attr+ #x703)
(defconstant +pte-el0-attr+ #x743)
(defconstant +asid-1+       1)

;; Control values
(defconstant +sctlr-base+   #x1005)    ; M(0) | C(2) | I(12)
(defconstant +fpen-el1+     #x100000)  ; CPACR_EL1.FPEN = 01 (EL1 only)
(defconstant +fpen-both+    #x300000)  ; CPACR_EL1.FPEN = 11 (EL1 + EL0)
(defconstant +cptr-tfp+     #x400)     ; CPTR_EL2.TFP = 1 (bit 10)

;; Expected ESR values
(defconstant +esr-fp-trap+  #x1FE00000) ; EC=0x07 << 26 | IL=1 << 25 | ISS=0x1E00000
(defconstant +esr-svc-1+    #x56000001) ; EC=0x15 << 26 | IL=1 << 25 | ISS=0x01
(defconstant +esr-svc-2+    #x56000002) ; EC=0x15 << 26 | IL=1 << 25 | ISS=0x02

;; Thread A / Thread B 128-bit vector test patterns (4 x u32 lanes)
(defparameter *ta-q0* '(#x11110001 #x22220002 #x33330003 #x44440004))
(defparameter *ta-q1* '(#x00000010 #x00000020 #x00000030 #x00000040))
(defparameter *ta-q2* '(#x11110011 #x22220022 #x33330033 #x44440044))
(defconstant +ta-fpcr+ #x01C00000)     ; FZ=1 | RMode=RZ(3) (within +a57-fpcr-mask+)
(defconstant +ta-fpsr+ #x00000015)     ; IXC | OFC | IOC

(defparameter *tb-q0* '(#xAAAA0001 #xAAAA0002 #xAAAA0003 #xAAAA0004))
(defparameter *tb-q1* '(#x55550010 #x55550020 #x55550030 #x55550040))
(defparameter *tb-q2* '(#xFFFF0011 #xFFFF0022 #xFFFF0033 #xFFFF0044))
(defconstant +tb-fpcr+ #x00800000)     ; FZ=0 | RMode=RM(2)
(defconstant +tb-fpsr+ #x00000002)     ; DZC

(defconstant +done-val+ #xC0197D0E)

;; EL1 mailbox layout (+el1-mb+)
(defconstant +mb1-fp-cnt+     #x00)
(defconstant +mb1-unexpected+ #x04)
(defconstant +mb1-svc-cnt+    #x08)
(defconstant +mb1-thr-a-elr+  #x10) ; u64
(defconstant +mb1-fp-esrs+    #x20) ; 2 x u32

;; EL2 mailbox layout (+el2-mb+)
(defconstant +mb2-fp-cnt+     #x00)
(defconstant +mb2-unexpected+ #x04)
(defconstant +mb2-fp-esr+     #x08)

;; EL0 mailbox layout (+el0-mb+)
(defconstant +mb0-done+       #x00)

;; --- Minimal AArch64 assembler helpers -------------------------------------
(defparameter *cursor* 0)
(defun emit (w) (dev-dma-write32 *cursor* (logand w #xFFFFFFFF)) (incf *cursor* 4))
(defun emit-at (addr w) (dev-dma-write32 addr (logand w #xFFFFFFFF)))
(defun w32-mmio (addr v) (soc-write addr 4 (logand v #xFFFFFFFF)))
(defun w64-dma (addr v)
  (dev-dma-write32 addr (logand v #xFFFFFFFF))
  (dev-dma-write32 (+ addr 4) (logand (ash v -32) #xFFFFFFFF)))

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

(defun a64-dsb-sy ()                #xD5033F9F)
(defun a64-isb ()                   #xD5033FDF)
(defun a64-eret ()                  #xD69F03E0)
(defun a64-svc (imm16)              (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)            (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)         (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm)    (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)            (logior #x91000000 (ash rn 5) 31))
(defun a64-ldr-w (rt rn off)        (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)        (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldr-x (rt rn off)        (logior #xF9400000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-str-x (rt rn off)        (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-str-w-reg-lsl2 (rt rn rm) (logior #xB8207800 (ash rm 16) (ash rn 5) rt))
(defun a64-ldr-q (rt rn off)        (logior #x3DC00000 (ash (ash off -4) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)        (logior #x3D800000 (ash (ash off -4) 10) (ash rn 5) rt))
(defun a64-add-4s (rd rn rm)        (logior #x4EA08400 (ash rm 16) (ash rn 5) rd))
(defun a64-movz (rd imm16 hw)       (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)       (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))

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
  (emit (logior #xEB00001F (ash 20 16) (ash reg 5))) ; CMP xreg, x20
  (let ((br-pos *cursor*))
    (emit 0)
    br-pos))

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
(defun emit-el3-stub ()
  (setq *cursor* +tzram+)
  (emit-imm64 0 +sp3+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 19200000)                ; CNTFRQ_EL0 = 19.2 MHz
  (emit (a64-msr 3 3 14 0 0 0))
  (emit-imm64 0 #x80000000)             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 0))
  (emit-imm64 0 #x501)                  ; SCR_EL3: NS=1 | SMD=1 | RW=1
  (emit (a64-msr 3 6 1 1 0 0))
  (emit-imm64 0 #x3C9)                  ; SPSR_EL3: EL2h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-imm64 0 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; NS EL2h setup: install VBAR_EL2, enable CPTR_EL2.TFP=1, drop to NS EL1h
(defun emit-el2-entry ()
  (setq *cursor* +el2-entry+)
  (emit-imm64 0 +sp2+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +vbar-el2-pa+)
  (emit (a64-msr 3 4 12 0 0 0))         ; VBAR_EL2
  (emit-imm64 0 +cptr-tfp+)
  (emit (a64-msr 3 4 1 1 2 0))          ; CPTR_EL2.TFP = 1
  (emit-imm64 0 #x3C5)                  ; SPSR_EL2: EL1h, DAIF masked
  (emit (a64-msr 3 4 4 0 0 0))
  (emit-imm64 0 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; VBAR_EL2: tiny vector slots (1 insn each), full handlers at +0x800 / +0x900
(defun emit-vbar-el2 ()
  (dolist (off '(#x000 #x080 #x200 #x280 #x480 #x600 #x680))
    (emit-at (+ +vbar-el2-pa+ off) (a64-b (ash (- #x900 off) -2))))
  (emit-at (+ +vbar-el2-pa+ #x400) (a64-b (ash #x400 -2)))
  ;; Unexpected handler at +0x900
  (setq *cursor* (+ +vbar-el2-pa+ #x900))
  (emit-imm64 16 +el2-mb+)
  (emit-imm64 17 1)
  (emit (a64-str-w 17 16 +mb2-unexpected+))
  (emit (a64-b 0))
  ;; Sync-from-lower-EL AArch64 handler at +0x800 (uses x16..x20 only)
  (setq *cursor* (+ +vbar-el2-pa+ #x800))
  (emit-imm64 16 +el2-mb+)
  (emit (a64-mrs 3 4 5 2 0 18))         ; x18 = ESR_EL2
  (let ((br-bad (emit-cmp-esr-ne 18 +esr-fp-trap+)))
    (emit (a64-str-w 18 16 +mb2-fp-esr+))
    (emit (a64-ldr-w 17 16 +mb2-fp-cnt+))
    (emit (a64-add-w-imm 17 17 1))
    (emit (a64-str-w 17 16 +mb2-fp-cnt+))
    (emit-imm64 19 0)
    (emit (a64-msr 3 4 1 1 2 19))       ; CPTR_EL2.TFP = 0
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br-bad (a64-b-ne (ash (- *cursor* br-bad) -2))))
  (emit-imm64 17 1)
  (emit (a64-str-w 17 16 +mb2-unexpected+))
  (emit (a64-b 0)))

;; NS EL1h setup: VBAR_EL1, 4 KiB split MMU (ASID=1), CPACR_EL1.FPEN=01, drop to Thread A
(defun emit-el1-entry ()
  (setq *cursor* +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +vbar-el1-pa+)
  (emit (a64-msr 3 0 12 0 0 0))         ; VBAR_EL1
  (emit-imm64 0 #xFF)
  (emit (a64-msr 3 0 10 2 0 0))         ; MAIR_EL1: Attr0 = Normal WB
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 0))          ; TCR_EL1
  (emit-imm64 0 (logior (ash +asid-1+ 48) +pt-l1+))
  (emit (a64-msr 3 0 2 0 0 0))          ; TTBR0_EL1 (ASID=1)
  (emit-imm64 0 +pt-l1+)
  (emit (a64-msr 3 0 2 0 1 0))          ; TTBR1_EL1
  (emit-imm64 0 +fpen-el1+)
  (emit (a64-msr 3 0 1 0 2 0))          ; CPACR_EL1.FPEN = 01 (EL1-only)
  (emit (a64-isb))
  (emit-imm64 0 +sctlr-base+)
  (emit (a64-msr 3 0 1 0 0 0))          ; SCTLR_EL1: M|C|I
  (emit (a64-isb))
  (emit-imm64 0 +sp0-a+)
  (emit (a64-msr 3 0 4 1 0 0))          ; SP_EL0 = Thread A stack
  (emit-imm64 0 0)
  (emit (a64-msr 3 0 4 0 0 0))          ; SPSR_EL1: EL0t, DAIF unmasked
  (emit-imm64 0 +thr-a-entry+)
  (emit (a64-msr 3 0 4 0 1 0))          ; ELR_EL1 = +thr-a-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; VBAR_EL1: tiny vector slots (1 insn each), full handlers at +0x800 / +0x900
(defun emit-vbar-el1 ()
  (dolist (off '(#x000 #x080 #x200 #x280 #x480 #x600 #x680))
    (emit-at (+ +vbar-el1-pa+ off) (a64-b (ash (- #x900 off) -2))))
  (emit-at (+ +vbar-el1-pa+ #x400) (a64-b (ash #x400 -2)))
  ;; Unexpected handler at +0x900
  (setq *cursor* (+ +vbar-el1-pa+ #x900))
  (emit-imm64 16 +el1-mb+)
  (emit-imm64 17 1)
  (emit (a64-str-w 17 16 +mb1-unexpected+))
  (emit (a64-b 0))
  ;; Sync-from-lower-EL AArch64 handler at +0x800 (uses x16..x20 only)
  (setq *cursor* (+ +vbar-el1-pa+ #x800))
  (emit-imm64 16 +el1-mb+)
  (emit (a64-mrs 3 0 5 2 0 18))         ; x18 = ESR_EL1
  ;; Case 1: Lazy FPU/SIMD trap (EC=0x07) -> record ESR, enable FPEN=11, ERET
  (let ((br-not-fp (emit-cmp-esr-ne 18 +esr-fp-trap+)))
    (emit (a64-ldr-w 17 16 +mb1-fp-cnt+))
    (emit-imm64 19 (+ +el1-mb+ +mb1-fp-esrs+))
    (emit (a64-str-w-reg-lsl2 18 19 17))
    (emit (a64-add-w-imm 17 17 1))
    (emit (a64-str-w 17 16 +mb1-fp-cnt+))
    (emit-imm64 19 +fpen-both+)
    (emit (a64-msr 3 0 1 0 2 19))       ; CPACR_EL1.FPEN = 11
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br-not-fp (a64-b-ne (ash (- *cursor* br-not-fp) -2))))
  ;; Case 2: SVC #1 (Thread A -> Thread B lazy context switch)
  (let ((br-not-svc1 (emit-cmp-esr-ne 18 +esr-svc-1+)))
    (emit (a64-ldr-w 17 16 +mb1-svc-cnt+))
    (emit (a64-add-w-imm 17 17 1))
    (emit (a64-str-w 17 16 +mb1-svc-cnt+))
    ;; Save Thread A ELR_EL1
    (emit (a64-mrs 3 0 4 0 1 19))
    (emit (a64-str-x 19 16 +mb1-thr-a-elr+))
    ;; Save Thread A Q0..Q2 + FPCR/FPSR into +thr-a-save+
    (emit-imm64 19 +thr-a-save+)
    (emit (a64-str-q 0 19 0))
    (emit (a64-str-q 1 19 16))
    (emit (a64-str-q 2 19 32))
    (emit (a64-mrs 3 3 4 4 0 20))       ; FPCR
    (emit (a64-str-w 20 19 48))
    (emit (a64-mrs 3 3 4 4 1 20))       ; FPSR
    (emit (a64-str-w 20 19 52))
    ;; Lazy disable FPU for Thread B (CPACR_EL1.FPEN = 01)
    (emit-imm64 19 +fpen-el1+)
    (emit (a64-msr 3 0 1 0 2 19))
    (emit (a64-isb))
    ;; Switch to Thread B (EL0t)
    (emit-imm64 19 +sp0-b+)
    (emit (a64-msr 3 0 4 1 0 19))
    (emit-imm64 19 0)
    (emit (a64-msr 3 0 4 0 0 19))
    (emit-imm64 19 +thr-b-entry+)
    (emit (a64-msr 3 0 4 0 1 19))
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br-not-svc1 (a64-b-ne (ash (- *cursor* br-not-svc1) -2))))
  ;; Case 3: SVC #2 (Thread B -> restore Thread A Q0..Q2 + FPCR/FPSR)
  (let ((br-not-svc2 (emit-cmp-esr-ne 18 +esr-svc-2+)))
    (emit (a64-ldr-w 17 16 +mb1-svc-cnt+))
    (emit (a64-add-w-imm 17 17 1))
    (emit (a64-str-w 17 16 +mb1-svc-cnt+))
    ;; Restore Thread A Q0..Q2 + FPCR/FPSR from +thr-a-save+
    (emit-imm64 19 +thr-a-save+)
    (emit (a64-ldr-q 0 19 0))
    (emit (a64-ldr-q 1 19 16))
    (emit (a64-ldr-q 2 19 32))
    (emit (a64-ldr-w 20 19 48))
    (emit (a64-msr 3 3 4 4 0 20))       ; FPCR
    (emit (a64-ldr-w 20 19 52))
    (emit (a64-msr 3 3 4 4 1 20))       ; FPSR
    ;; Resume Thread A (EL0t)
    (emit-imm64 19 +sp0-a+)
    (emit (a64-msr 3 0 4 1 0 19))
    (emit-imm64 19 0)
    (emit (a64-msr 3 0 4 0 0 19))
    (emit (a64-ldr-x 19 16 +mb1-thr-a-elr+))
    (emit (a64-msr 3 0 4 0 1 19))
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br-not-svc2 (a64-b-ne (ash (- *cursor* br-not-svc2) -2))))
  ;; Unexpected sync fault
  (emit-imm64 17 1)
  (emit (a64-str-w 17 16 +mb1-unexpected+))
  (emit (a64-b 0)))

;; EL0t Thread A
(defun emit-thread-a ()
  (setq *cursor* +thr-a-entry+)
  (emit-imm64 11 +thr-a-in+)
  ;; Triggers EL1 FPEN=01 trap (EC=0x07), then retry triggers EL2 TFP=1 trap (EC=0x07)
  (emit (a64-ldr-q 0 11 0))
  (emit (a64-ldr-q 1 11 16))
  (emit (a64-add-4s 2 0 1))             ; Q2 = Q0 + Q1
  (emit-imm64 12 +ta-fpcr+)
  (emit (a64-msr 3 3 4 4 0 12))         ; FPCR = Thread A value
  (emit-imm64 13 +ta-fpsr+)
  (emit (a64-msr 3 3 4 4 1 13))         ; FPSR = Thread A value
  (emit (a64-svc 1))                    ; yield to Thread B (EL1h saves Q0..Q2 + FPEN=01)
  ;; Resumed after Thread B ran and corrupted Q0..Q2: store restored state
  (emit-imm64 14 +thr-a-out+)
  (emit (a64-str-q 0 14 0))
  (emit (a64-str-q 1 14 16))
  (emit (a64-str-q 2 14 32))
  (emit (a64-mrs 3 3 4 4 0 15))
  (emit (a64-str-w 15 14 48))
  (emit (a64-mrs 3 3 4 4 1 15))
  (emit (a64-str-w 15 14 52))
  (emit (a64-dsb-sy))
  (emit-imm64 10 +el0-mb+)
  (emit-imm64 8 +done-val+)
  (emit (a64-str-w 8 10 +mb0-done+))
  (emit (a64-b 0)))

;; EL0t Thread B
(defun emit-thread-b ()
  (setq *cursor* +thr-b-entry+)
  (emit-imm64 11 +thr-b-in+)
  ;; Triggers second EL1 FPEN=01 trap (EC=0x07)
  (emit (a64-ldr-q 0 11 0))
  (emit (a64-ldr-q 1 11 16))
  (emit (a64-add-4s 2 0 1))             ; Q2 = Q0 + Q1
  (emit-imm64 12 +tb-fpcr+)
  (emit (a64-msr 3 3 4 4 0 12))         ; FPCR = Thread B value
  (emit-imm64 13 +tb-fpsr+)
  (emit (a64-msr 3 3 4 4 1 13))         ; FPSR = Thread B value
  (emit-imm64 14 +thr-b-out+)
  (emit (a64-str-q 0 14 0))
  (emit (a64-str-q 1 14 16))
  (emit (a64-str-q 2 14 32))
  (emit (a64-mrs 3 3 4 4 0 15))
  (emit (a64-str-w 15 14 48))
  (emit (a64-mrs 3 3 4 4 1 15))
  (emit (a64-str-w 15 14 52))
  (emit (a64-svc 2))                    ; yield back to Thread A (EL1h restores Q0..Q2)
  (emit (a64-b 0)))

(defun check (label got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" label got want))
  (format t "ok ~A~%" label))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (w32-mmio #x700F0000 1)
  (dotimes (i 16)
    (emit-at (+ +el1-mb+ (* i 4)) 0)
    (emit-at (+ +el2-mb+ (* i 4)) 0)
    (emit-at (+ +el0-mb+ (* i 4)) 0)
    (emit-at (+ +thr-a-save+ (* i 4)) 0)
    (emit-at (+ +thr-a-out+ (* i 4)) 0)
    (emit-at (+ +thr-b-out+ (* i 4)) 0))
  (write-q +thr-a-in+ *ta-q0*)
  (write-q (+ +thr-a-in+ 16) *ta-q1*)
  (write-q +thr-b-in+ *tb-q0*)
  (write-q (+ +thr-b-in+ 16) *tb-q1*)
  (build-page-tables)
  (emit-el3-stub)
  (emit-el2-entry)
  (emit-vbar-el2)
  (emit-el1-entry)
  (emit-vbar-el1)
  (emit-thread-a)
  (emit-thread-b)
  ;; Release CCPLEX core 0 from TZRAM (EL3 -> NS EL2h -> NS EL1h -> EL0t Thread A)
  (w32-mmio (+ +pmc+ #x30) (logior #x100 0))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 15))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 14))
  (w32-mmio (+ +flow+ #x40) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (let ((steps 0))
    (loop while (and (< steps 6000)
                     (/= (dev-dma-read32 (+ +el0-mb+ +mb0-done+)) +done-val+))
          do (ccplex-step)
             (incf steps)))

  (check "Part 1 EL1 CPACR_EL1.FPEN=01 traps EC=0x07 (count 2)"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-fp-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-fp-esrs+ 0))
               (dev-dma-read32 (+ +el1-mb+ +mb1-fp-esrs+ 4)))
         (list 2 +esr-fp-trap+ +esr-fp-trap+))
  (check "Part 1/3 EL2 CPTR_EL2.TFP=1 trap EC=0x07 (count 1)"
         (list (dev-dma-read32 (+ +el2-mb+ +mb2-fp-cnt+))
               (dev-dma-read32 (+ +el2-mb+ +mb2-fp-esr+)))
         (list 1 +esr-fp-trap+))
  (check "Part 3 Thread B 128-bit NEON Q0..Q2 + FPCR/FPSR"
         (list (read-q +thr-b-out+)
               (read-q (+ +thr-b-out+ 16))
               (read-q (+ +thr-b-out+ 32))
               (dev-dma-read32 (+ +thr-b-out+ 48))
               (dev-dma-read32 (+ +thr-b-out+ 52)))
         (list *tb-q0* *tb-q1* *tb-q2* +tb-fpcr+ +tb-fpsr+))
  (check "Part 4 Thread A restored Q0..Q2 + FPCR/FPSR uncorrupted"
         (list (read-q +thr-a-out+)
               (read-q (+ +thr-a-out+ 16))
               (read-q (+ +thr-a-out+ 32))
               (dev-dma-read32 (+ +thr-a-out+ 48))
               (dev-dma-read32 (+ +thr-a-out+ 52)))
         (list *ta-q0* *ta-q1* *ta-q2* +ta-fpcr+ +ta-fpsr+))
  (check "Zero unexpected faults, SVC count 2, done, unmapped == 0"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-unexpected+))
               (dev-dma-read32 (+ +el2-mb+ +mb2-unexpected+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-svc-cnt+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-done+))
               *soc-unmapped*)
         (list 0 0 2 +done-val+ 0))
  (format t "nx_ccplex_horizon_lazy_fpu_simd_ctx: all passed~%"))

(run-test)
