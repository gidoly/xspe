;;;; ccplex_horizon_exc_undef_tsc_nested.lisp - Slice 202 Horizon OS exception
;;;; matrix: Undefined instruction (EC=0x00), SCR_EL3.SMD/HCE trapping of SMC/HVC,
;;;; HCR_EL2.TSC EL1 SMC trap to EL2 (EC=0x17), and nested EL1h -> EL1h exception
;;;; save/restore on SP_EL1.
;;;; Live Core 0 Secure EL3 -> NS EL1h (4 KiB split MMU, TTBR0_EL1 ASID=1,
;;;; tiny 1-insn VBAR_EL3/VBAR_EL2/VBAR_EL1 stubs with handlers at +0x800) -> EL0t:
;;;;   Part 1 (SCR_EL3.HCE=0 vs 1): With HCE=0, EL1h HVC #0 traps Current-EL
;;;;     Sync (+0x200) with EC=0x00 (ESR_EL1=0x02000000). EL1h then runs SMC #0x10
;;;;     to EL3, which sets SCR_EL3 = NS|HCE|SMD|RW (0x581).
;;;;   Part 2 (SCR_EL3.SMD=1, HCR_EL2.TSC=0): At EL1h, SMC #0 traps Current-EL
;;;;     Sync (+0x200) with EC=0x00 (ESR_EL1=0x02000000).
;;;;   Part 3 (HVC #0x202 to EL2 + HCR_EL2.TSC=1 SMC trap to EL2): At EL1h with
;;;;     HCE=1, HVC #0x202 traps to EL2 (+0x400) with EC=0x16, ISS=0x202; EL2
;;;;     enables HCR_EL2.TSC=1 and ERETs. EL1h SMC #0 then traps to EL2 (+0x400)
;;;;     with EC=0x17, ISS=0 (even though SCR_EL3.SMD=1); EL2 advances ELR_EL2+4,
;;;;     clears TSC=0, and ERETs.
;;;;   Part 4 (EL0t UDF #0, EC=0x00): EL0t executes 0x00000000 -> traps Lower-EL
;;;;     Sync (+0x400) with EC=0x00, ISS=0; handler advances ELR_EL1+4 and ERETs.
;;;;   Part 5 (Nested EL1h -> EL1h): EL0t executes SVC #0x202 -> inside +0x400,
;;;;     saves outer ELR_EL1/SPSR_EL1 on SP_EL1 and executes BRK #0x202 -> traps
;;;;     Current-EL Sync (+0x200) with EC=0x3C, ISS=0x202, advances ELR_EL1+4,
;;;;     ERETs back to +0x400, which restores outer ELR_EL1/SPSR_EL1 and ERETs
;;;;     cleanly back to EL0t.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-ccplex-horizon-exc-undef-tsc-nested
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-horizon-exc-undef-tsc-nested)

;; SoC MMIO physical bases
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)

;; Identity-mapped 4 KiB split MMU DRAM layout (ASID=1)
;; Collision-free 64-entry TLB slots across all active EL1/EL0 pages:
;;   idx  1: +el0-entry+   (0x80201000)
;;   idx 16: +el1-entry+   (0x80010000)
;;   idx 19: +sp0+         (0x80213000)
;;   idx 20: +vbar-el1-pa+ (0x80014000)
;;   idx 26: +sp1+         (0x8001A000)
;;   idx 32: +el1-mb+      (0x80020000)
;;   idx 36: +el0-mb+      (0x80224000)
;; EL2/EL3 run in physical space (MMU off):
;;   +vbar-el2-pa+ = 0x80050000
;;   +vbar-el3-pa+ = 0x80054000
;;   +sp3+         = 0x80018000
(defconstant +el1-entry+    #x80010000)
(defconstant +vbar-el1-pa+  #x80014000)
(defconstant +sp3+          #x80018000)
(defconstant +sp1+          #x8001A000)
(defconstant +el1-mb+       #x80020000)
(defconstant +pt-l1+        #x80040000)
(defconstant +pt-l2+        #x80041000)
(defconstant +pt-l3-el1+    #x80042000)
(defconstant +pt-l3-el0+    #x80043000)
(defconstant +vbar-el2-pa+  #x80050000)
(defconstant +vbar-el3-pa+  #x80054000)

(defconstant +el0-entry+    #x80201000)
(defconstant +sp0+          #x80213000)
(defconstant +el0-mb+       #x80224000)

;; Page-table descriptors (T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, IPS=0)
(defconstant +tcr-base+     #x0000000080190019)
(defconstant +pte-table+    #x3)
(defconstant +pte-el1-attr+ #x703) ; AF=1, SH=3, AP=00 (EL1 RW)
(defconstant +pte-el0-attr+ #x743) ; AF=1, SH=3, AP=01 (EL1/EL0 RW)
(defconstant +sctlr-base+   #x01005) ; M(0) | C(2) | I(12)
(defconstant +asid-1+       1)

;; SCR_EL3 / HCR_EL2 control values
(defconstant +scr-init+     #x401)      ; RW(10) | NS(0), HCE=0, SMD=0
(defconstant +scr-hce-smd+  #x581)      ; RW(10) | HCE(8) | SMD(7) | NS(0)
(defconstant +hcr-rw+       #x80000000) ; RW(31)
(defconstant +hcr-rw-tsc+   #x80080000) ; RW(31) | TSC(19)

;; Expected ESR values (IL=1 << 25)
(defconstant +esr-undef+    #x02000000) ; EC=0x00, ISS=0
(defconstant +esr-svc-202+  #x56000202) ; EC=0x15, ISS=0x202
(defconstant +esr-hvc-202+  #x5A000202) ; EC=0x16, ISS=0x202
(defconstant +esr-smc-10+   #x5E000010) ; EC=0x17, ISS=0x10
(defconstant +esr-smc-0+    #x5E000000) ; EC=0x17, ISS=0
(defconstant +esr-brk-202+  #xF2000202) ; EC=0x3C, ISS=0x202

(defconstant +done-val+     #xC0202D0E)

;; Shared mailbox layout (+el1-mb+)
(defconstant +mb-unexp+       #x00)
(defconstant +mb-unexp-esr+   #x04)
(defconstant +mb-el1-cur-cnt+ #x08) ; HCE=0 HVC, SMD=1 SMC, BRK #0x202 -> 3
(defconstant +mb-hce0-esr+    #x0C)
(defconstant +mb-smd1-esr+    #x10)
(defconstant +mb-brk-esr+     #x14)
(defconstant +mb-el3-smc-cnt+ #x18)
(defconstant +mb-el3-smc-esr+ #x1C)
(defconstant +mb-el2-hvc-cnt+ #x20)
(defconstant +mb-el2-hvc-esr+ #x24)
(defconstant +mb-el2-smc-cnt+ #x28)
(defconstant +mb-el2-smc-esr+ #x2C)
(defconstant +mb-udf-cnt+     #x30)
(defconstant +mb-udf-esr+     #x34)
(defconstant +mb-svc-cnt+     #x38)
(defconstant +mb-svc-esr+     #x3C)
(defconstant +mb-nested-ok+   #x40)
(defconstant +mb-el1-stage+   #x44)

;; EL0 mailbox layout (+el0-mb+)
(defconstant +mb0-after-udf+  #x00)
(defconstant +mb0-after-svc+  #x04)
(defconstant +mb0-done+       #x08)

;; --- Minimal AArch64 assembler helpers -------------------------------------
(defparameter *cursor* 0)
(defun emit (w) (dev-dma-write32 *cursor* (logand w #xFFFFFFFF)) (incf *cursor* 4))
(defun emit-at (addr w) (dev-dma-write32 addr (logand w #xFFFFFFFF)))
(defun w32-mmio (addr v) (soc-write addr 4 (logand v #xFFFFFFFF)))
(defun w64-dma (addr v)
  (dev-dma-write32 addr (logand v #xFFFFFFFF))
  (dev-dma-write32 (+ addr 4) (logand (ash v -32) #xFFFFFFFF)))

(defun a64-dsb-sy ()             #xD5033F9F)
(defun a64-isb ()                #xD5033FDF)
(defun a64-eret ()               #xD69F03E0)
(defun a64-udf0 ()               #x00000000)
(defun a64-svc (imm16)           (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-hvc (imm16)           (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)           (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-brk (imm16)           (logior #xD4200000 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)         (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)      (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm) (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn imm) (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-x-imm (rd rn imm) (logior #xD1000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)         (logior #x91000000 (ash rn 5) 31))
(defun a64-ldr-w (rt rn off)     (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)     (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldr-x (rt rn off)     (logior #xF9400000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-str-x (rt rn off)     (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-cmp-w-imm (rn imm)    (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-movz-w (rd imm16)     (logior #x52800000 (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movz (rd imm16 hw)    (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)    (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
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

(defun emit-cmp-esr-ne (reg want-esr tmp)
  (emit-imm64 tmp want-esr)
  (emit (logior #xEB00001F (ash tmp 16) (ash reg 5))) ; CMP xreg, xtmp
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

;; Secure EL3 stub: install VBAR_EL3/VBAR_EL2, SCR_EL3=RW|NS (HCE=0, SMD=0), drop to NS EL1h
(defun emit-el3-stub ()
  (setq *cursor* +tzram+)
  (emit-imm64 0 +sp3+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 19200000)                ; CNTFRQ_EL0 = 19.2 MHz
  (emit (a64-msr 3 3 14 0 0 0))
  (emit-imm64 0 +vbar-el3-pa+)
  (emit (a64-msr 3 6 12 0 0 0))          ; VBAR_EL3
  (emit-imm64 0 +vbar-el2-pa+)
  (emit (a64-msr 3 4 12 0 0 0))          ; VBAR_EL2
  (emit-imm64 0 +hcr-rw+)                ; HCR_EL2.RW = 1, TSC = 0
  (emit (a64-msr 3 4 1 1 0 0))
  (emit-imm64 0 +scr-init+)              ; SCR_EL3: RW=1 | NS=1 (HCE=0, SMD=0)
  (emit (a64-msr 3 6 1 1 0 0))
  (emit-imm64 0 #x3C5)                   ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-imm64 0 +el1-entry+)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; VBAR_EL3: Lower-EL Sync (+0x400) stub -> handler at +0x800
;; Handles SMC #0x10 by switching SCR_EL3 to NS|HCE|SMD|RW (0x581).
(defun emit-vbar-el3 ()
  (emit-at (+ +vbar-el3-pa+ #x400) (a64-b (ash #x400 -2)))
  (setq *cursor* (+ +vbar-el3-pa+ #x800))
  (emit-imm64 26 +el1-mb+)
  (emit (a64-mrs 3 6 5 2 0 27))          ; ESR_EL3
  (let ((br-bad (emit-cmp-esr-ne 27 +esr-smc-10+ 28)))
    (emit (a64-ldr-w 28 26 +mb-el3-smc-cnt+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-str-w 28 26 +mb-el3-smc-cnt+))
    (emit (a64-str-w 27 26 +mb-el3-smc-esr+))
    (emit-imm64 28 +scr-hce-smd+)
    (emit (a64-msr 3 6 1 1 0 28))        ; SCR_EL3 = RW | HCE | SMD | NS
    (emit (a64-isb))
    (emit (a64-eret))                    ; ELR_EL3 is already pc+4
    (let ((unexp *cursor*))
      (emit-at br-bad (a64-b-ne (ash (- unexp br-bad) -2)))
      (emit (a64-ldr-w 28 26 +mb-unexp+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-str-w 28 26 +mb-unexp+))
      (emit (a64-str-w 27 26 +mb-unexp-esr+))
      (emit (a64-b 0)))))

;; VBAR_EL2: Lower-EL Sync (+0x400) stub -> handler at +0x800
;; Handles:
;;   1) HVC #0x202 (EC=0x16, ISS=0x202): sets HCR_EL2.TSC=1, ERET (ELR_EL2 already pc+4)
;;   2) SMC #0     (EC=0x17, ISS=0):     advances ELR_EL2+=4, clears TSC=0, ERET
(defun emit-vbar-el2 ()
  (emit-at (+ +vbar-el2-pa+ #x400) (a64-b (ash #x400 -2)))
  (setq *cursor* (+ +vbar-el2-pa+ #x800))
  (emit-imm64 26 +el1-mb+)
  (emit (a64-mrs 3 4 5 2 0 27))          ; ESR_EL2
  (let ((br-not-hvc (emit-cmp-esr-ne 27 +esr-hvc-202+ 28)))
    ;; HVC #0x202
    (emit (a64-ldr-w 28 26 +mb-el2-hvc-cnt+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-str-w 28 26 +mb-el2-hvc-cnt+))
    (emit (a64-str-w 27 26 +mb-el2-hvc-esr+))
    (emit-imm64 28 +hcr-rw-tsc+)
    (emit (a64-msr 3 4 1 1 0 28))        ; HCR_EL2.RW=1 | TSC=1
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((chk-smc *cursor*))
      (emit-at br-not-hvc (a64-b-ne (ash (- chk-smc br-not-hvc) -2)))
      (let ((br-not-smc (emit-cmp-esr-ne 27 +esr-smc-0+ 28)))
        ;; SMC #0 trapped by HCR_EL2.TSC=1 (ELR_EL2 points to SMC)
        (emit (a64-ldr-w 28 26 +mb-el2-smc-cnt+))
        (emit (a64-add-w-imm 28 28 1))
        (emit (a64-str-w 28 26 +mb-el2-smc-cnt+))
        (emit (a64-str-w 27 26 +mb-el2-smc-esr+))
        (emit (a64-mrs 3 4 4 0 1 28))    ; ELR_EL2
        (emit (a64-add-x-imm 28 28 4))
        (emit (a64-msr 3 4 4 0 1 28))
        (emit-imm64 28 +hcr-rw+)
        (emit (a64-msr 3 4 1 1 0 28))    ; clear HCR_EL2.TSC=0
        (emit (a64-isb))
        (emit (a64-eret))
        (let ((unexp *cursor*))
          (emit-at br-not-smc (a64-b-ne (ash (- unexp br-not-smc) -2)))
          (emit (a64-ldr-w 28 26 +mb-unexp+))
          (emit (a64-add-w-imm 28 28 1))
          (emit (a64-str-w 28 26 +mb-unexp+))
          (emit (a64-str-w 27 26 +mb-unexp-esr+))
          (emit (a64-b 0)))))))

;; NS EL1h entry: enable 4 KiB MMU, run EL1h trap checks (HCE=0 HVC, SMD=1 SMC,
;; HVC #0x202 to EL2, TSC=1 SMC to EL2), then drop to EL0t.
(defun emit-el1-entry ()
  (setq *cursor* +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +vbar-el1-pa+)
  (emit (a64-msr 3 0 12 0 0 0))          ; VBAR_EL1
  (emit-imm64 0 #x00000000000044FF)
  (emit (a64-msr 3 0 10 2 0 0))          ; MAIR_EL1
  (emit-imm64 0 +tcr-base+)
  (emit (a64-msr 3 0 2 0 2 0))           ; TCR_EL1
  (emit-imm64 0 (logior +pt-l1+ (ash +asid-1+ 48)))
  (emit (a64-msr 3 0 2 0 0 0))           ; TTBR0_EL1
  (emit (a64-msr 3 0 2 0 1 0))           ; TTBR1_EL1
  (emit (a64-isb))
  (emit-imm64 0 +sctlr-base+)
  (emit (a64-msr 3 0 1 0 0 0))           ; SCTLR_EL1
  (emit (a64-isb))

  ;; Part 1: HCE=0 -> HVC #0 traps Current-EL Sync (+0x200) as EC=0x00
  (emit-imm64 16 +el1-mb+)
  (emit-imm64 1 1)
  (emit (a64-str-w 1 16 +mb-el1-stage+))
  (emit (a64-hvc 0))

  ;; Switch SCR_EL3 to NS|HCE|SMD|RW via SMC #0x10 (SMD=0, TSC=0 -> EL3)
  (emit (a64-smc #x10))

  ;; Part 2: SMD=1, TSC=0 -> SMC #0 traps Current-EL Sync (+0x200) as EC=0x00
  (emit-imm64 1 2)
  (emit (a64-str-w 1 16 +mb-el1-stage+))
  (emit (a64-smc 0))

  ;; Part 3: HCE=1 -> HVC #0x202 to EL2 (enables TSC=1), then SMC #0 to EL2 (EC=0x17)
  (emit (a64-hvc #x202))
  (emit (a64-smc 0))

  ;; Drop to EL0t for Parts 4 (UDF #0) and 5 (SVC #0x202 -> nested BRK #0x202)
  (emit-imm64 0 +sp0+)
  (emit (a64-msr 3 0 4 1 0 0))           ; SP_EL0
  (emit-imm64 0 0)                       ; SPSR_EL1: EL0t
  (emit (a64-msr 3 0 4 0 0 0))
  (emit-imm64 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; VBAR_EL1:
;;   +0x200 Current-EL Sync (SP_EL1) stub -> handler at +0x800 (uses X22..X25)
;;   +0x400 Lower-EL Sync (AArch64)  stub -> handler at +0x900 (uses X16..X21)
(defun emit-vbar-el1 ()
  (emit-at (+ +vbar-el1-pa+ #x200) (a64-b (ash #x600 -2)))
  (emit-at (+ +vbar-el1-pa+ #x400) (a64-b (ash #x500 -2)))

  ;; +0x800: Current-EL Sync handler (HCE=0 HVC, SMD=1 SMC, nested BRK #0x202)
  (setq *cursor* (+ +vbar-el1-pa+ #x800))
  (emit-imm64 22 +el1-mb+)
  (emit (a64-mrs 3 0 5 2 0 23))          ; ESR_EL1
  (emit (a64-ldr-w 24 22 +mb-el1-cur-cnt+))
  (emit (a64-add-w-imm 24 24 1))
  (emit (a64-str-w 24 22 +mb-el1-cur-cnt+))

  (let ((br-not-undef (emit-cmp-esr-ne 23 +esr-undef+ 24)))
    ;; EC=0x00 at EL1h: distinguish stage 1 (HCE=0 HVC) vs stage 2 (SMD=1 SMC)
    (emit (a64-ldr-w 24 22 +mb-el1-stage+))
    (emit (a64-cmp-w-imm 24 1))
    (let ((st1-fix *cursor*))
      (emit 0)
      (emit (a64-str-w 23 22 +mb-hce0-esr+))
      (let ((b-adv-pos *cursor*))
        (emit 0)
        (let ((st2-lbl *cursor*))
          (emit-at st1-fix (a64-b-ne (ash (- st2-lbl st1-fix) -2)))
          (emit (a64-str-w 23 22 +mb-smd1-esr+))
          (let ((adv-lbl *cursor*))
            (emit-at b-adv-pos (a64-b (ash (- adv-lbl b-adv-pos) -2)))
            (emit (a64-mrs 3 0 4 0 1 24)) ; ELR_EL1 += 4
            (emit (a64-add-x-imm 24 24 4))
            (emit (a64-msr 3 0 4 0 1 24))
            (emit (a64-isb))
            (emit (a64-eret))))
        (let ((chk-brk *cursor*))
          (emit-at br-not-undef (a64-b-ne (ash (- chk-brk br-not-undef) -2)))
          (let ((br-not-brk (emit-cmp-esr-ne 23 +esr-brk-202+ 24)))
            ;; Nested BRK #0x202 inside +0x400
            (emit (a64-str-w 23 22 +mb-brk-esr+))
            (emit (a64-mrs 3 0 4 0 1 24)) ; ELR_EL1 += 4
            (emit (a64-add-x-imm 24 24 4))
            (emit (a64-msr 3 0 4 0 1 24))
            (emit (a64-isb))
            (emit (a64-eret))
            (let ((unexp *cursor*))
              (emit-at br-not-brk (a64-b-ne (ash (- unexp br-not-brk) -2)))
              (emit (a64-ldr-w 24 22 +mb-unexp+))
              (emit (a64-add-w-imm 24 24 1))
              (emit (a64-str-w 24 22 +mb-unexp+))
              (emit (a64-str-w 23 22 +mb-unexp-esr+))
              (emit (a64-b 0))))))))

  ;; +0x900: Lower-EL Sync handler (EL0t UDF #0, EL0t SVC #0x202 w/ nested BRK)
  (setq *cursor* (+ +vbar-el1-pa+ #x900))
  (emit-imm64 16 +el1-mb+)
  (emit (a64-mrs 3 0 5 2 0 17))          ; ESR_EL1
  (let ((br-not-udf (emit-cmp-esr-ne 17 +esr-undef+ 18)))
    ;; Part 4: EL0t UDF #0 -> advance ELR_EL1 += 4 and ERET
    (emit (a64-ldr-w 18 16 +mb-udf-cnt+))
    (emit (a64-add-w-imm 18 18 1))
    (emit (a64-str-w 18 16 +mb-udf-cnt+))
    (emit (a64-str-w 17 16 +mb-udf-esr+))
    (emit (a64-mrs 3 0 4 0 1 18))
    (emit (a64-add-x-imm 18 18 4))
    (emit (a64-msr 3 0 4 0 1 18))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((chk-svc *cursor*))
      (emit-at br-not-udf (a64-b-ne (ash (- chk-svc br-not-udf) -2)))
      (let ((br-not-svc (emit-cmp-esr-ne 17 +esr-svc-202+ 18)))
        ;; Part 5: SVC #0x202 -> save outer ELR_EL1/SPSR_EL1 on SP_EL1, nested BRK #0x202
        (emit (a64-ldr-w 18 16 +mb-svc-cnt+))
        (emit (a64-add-w-imm 18 18 1))
        (emit (a64-str-w 18 16 +mb-svc-cnt+))
        (emit (a64-str-w 17 16 +mb-svc-esr+))

        (emit (a64-sub-x-imm 31 31 16))
        (emit (a64-mrs 3 0 4 0 1 18))    ; outer ELR_EL1
        (emit (a64-str-x 18 31 0))
        (emit (a64-mrs 3 0 4 0 0 18))    ; outer SPSR_EL1
        (emit (a64-str-x 18 31 8))

        ;; Nested EL1h -> EL1h exception
        (emit (a64-brk #x202))

        ;; Back from +0x200: mark nested ok, restore outer ELR_EL1/SPSR_EL1, ERET to EL0t
        (emit-imm64 16 +el1-mb+)
        (emit-imm64 18 1)
        (emit (a64-str-w 18 16 +mb-nested-ok+))
        (emit (a64-ldr-x 18 31 0))
        (emit (a64-msr 3 0 4 0 1 18))
        (emit (a64-ldr-x 18 31 8))
        (emit (a64-msr 3 0 4 0 0 18))
        (emit (a64-add-x-imm 31 31 16))
        (emit (a64-isb))
        (emit (a64-eret))
        (let ((unexp *cursor*))
          (emit-at br-not-svc (a64-b-ne (ash (- unexp br-not-svc) -2)))
          (emit (a64-ldr-w 18 16 +mb-unexp+))
          (emit (a64-add-w-imm 18 18 1))
          (emit (a64-str-w 18 16 +mb-unexp+))
          (emit (a64-str-w 17 16 +mb-unexp-esr+))
          (emit (a64-b 0)))))))

;; EL0t entry: UDF #0, then SVC #0x202 (nested BRK #0x202), then done
(defun emit-el0-entry ()
  (setq *cursor* +el0-entry+)
  (emit-imm64 10 +el0-mb+)
  (emit (a64-udf0))
  (emit-imm64 1 1)
  (emit (a64-str-w 1 10 +mb0-after-udf+))
  (emit (a64-svc #x202))
  (emit-imm64 1 1)
  (emit (a64-str-w 1 10 +mb0-after-svc+))
  (emit (a64-dsb-sy))
  (emit-imm64 8 +done-val+)
  (emit (a64-str-w 8 10 +mb0-done+))
  (emit (a64-b 0)))

(defun check (label got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" label got want))
  (format t "ok ~A~%" label))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (w32-mmio #x700F0000 1)
  (dotimes (i 24)
    (emit-at (+ +el1-mb+ (* i 4)) 0)
    (emit-at (+ +el0-mb+ (* i 4)) 0))

  (build-page-tables)
  (emit-el3-stub)
  (emit-vbar-el3)
  (emit-vbar-el2)
  (emit-el1-entry)
  (emit-vbar-el1)
  (emit-el0-entry)

  ;; Release CCPLEX core 0 from TZRAM (EL3 -> NS EL1h -> EL0t)
  (w32-mmio (+ +pmc+ #x30) (logior #x100 0))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 15))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 14))
  (w32-mmio (+ +flow+ #x40) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0))
    (loop while (and (< steps 4000)
                     (/= (dev-dma-read32 (+ +el0-mb+ +mb0-done+)) +done-val+))
          do (ccplex-step)
             (incf steps)))

  (check "Part 1 SCR_EL3.HCE=0 HVC #0 -> EC=0x00 and SMC #0x10 -> EL3"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-hce0-esr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el3-smc-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el3-smc-esr+)))
         (list +esr-undef+ 1 +esr-smc-10+))
  (check "Part 2 SCR_EL3.SMD=1 SMC #0 (TSC=0) -> EC=0x00 at EL1"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-smd1-esr+)))
         (list +esr-undef+))
  (check "Part 3 HVC #0x202 -> EL2 EC=0x16 and HCR_EL2.TSC=1 SMC #0 -> EL2 EC=0x17"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-el2-hvc-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el2-hvc-esr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el2-smc-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el2-smc-esr+)))
         (list 1 +esr-hvc-202+ 1 +esr-smc-0+))
  (check "Part 4 EL0t UDF #0 -> EC=0x00 ISS=0 and clean return"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-udf-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-udf-esr+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-after-udf+)))
         (list 1 +esr-undef+ 1))
  (check "Part 5 Nested EL1h->EL1h BRK #0x202 EC=0x3C and outer ERET to EL0t"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-svc-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-svc-esr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1-cur-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-brk-esr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-nested-ok+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-after-svc+)))
         (list 1 +esr-svc-202+ 3 +esr-brk-202+ 1 1))
  (check "Zero unexpected faults, done, unmapped == 0"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-unexp+))
               (dev-dma-read32 (+ +el1-mb+ +mb-unexp-esr+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-done+))
               *soc-unmapped*)
         (list 0 0 +done-val+ 0))
  (format t "nx_ccplex_horizon_exc_undef_tsc_nested: all passed~%"))

(run-test)
