;;;; ccplex_horizon_align_brk_daif.lisp - Slice 198 Horizon OS alignment faults
;;;; (SCTLR_EL1.A EC=0x24/DFSC=0x21, SCTLR_EL1.SA0 EC=0x26), PC alignment fault
;;;; (EC=0x22), BRK #imm16 software breakpoint (EC=0x3C), and MSR DAIFSet/DAIFClr.
;;;; Live Core 0 Secure EL3 -> NS EL1h (4 KiB split MMU, TTBR0_EL1 ASID=1,
;;;; tiny VBAR_EL1 1-insn vector stubs with full handlers at +0x800) -> EL0t:
;;;;   Part 1 (SCTLR_EL1.A): With A=1, EL0t LDR W0, [X1] (X1 unaligned +1) traps
;;;;     EC=0x24, DFSC=0x21, FAR_EL1=X1; EL1h clears A=0 and ERETs to faulting LDR,
;;;;     which succeeds and loads the exact unaligned 32-bit word.
;;;;   Part 2 (SCTLR_EL1.SA0): With SA0=1, EL0t sets SP unaligned (+8) and executes
;;;;     LDR W0, [SP] -> traps EC=0x26; EL1h clears SA0=0 and ERETs to retry LDR,
;;;;     which succeeds and loads the exact word at SP.
;;;;   Part 3 (PC Alignment Fault EC=0x22): EL0t executes BLR to (VA | 2) -> traps
;;;;     EC=0x22, FAR_EL1=(VA | 2); EL1h sets ELR_EL1 := X30 and ERETs cleanly.
;;;;   Part 4 (BRK #0x198): EL0t executes BRK #0x198 -> traps EC=0x3C, ISS=0x198;
;;;;     EL1h advances ELR_EL1 += 4 and ERETs cleanly.
;;;;   Part 5 (MSR DAIFSet/DAIFClr): In EL1h, toggle D/A/I/F via DAIFSet/DAIFClr
;;;;     and verify MRS DAIF readbacks match.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-ccplex-horizon-align-brk-daif
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-horizon-align-brk-daif)

;; SoC MMIO physical bases
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)

;; Identity-mapped 4 KiB split MMU DRAM layout (ASID=1)
;; L2[0] -> L3 EL1 table (0x80000000..0x801FFFFF): EL1 RWX, EL0 no access
(defconstant +el1-entry+    #x80010000)
(defconstant +vbar-el1-pa+  #x80014000)
(defconstant +sp3+          #x80018000)
(defconstant +sp1+          #x8001A000)
(defconstant +el1-mb+       #x80020000)
(defconstant +pt-l1+        #x80040000)
(defconstant +pt-l2+        #x80041000)
(defconstant +pt-l3-el1+    #x80042000)
(defconstant +pt-l3-el0+    #x80043000)

;; L2[1] -> L3 EL0 table (0x80200000..0x803FFFFF): EL0 RWX, EL1 RW (non-exec)
(defconstant +el0-entry+    #x80200000)
(defconstant +sp0+          #x80210000)
(defconstant +unalign-buf+  #x80220000)
(defconstant +el0-mb+       #x80224000)

;; Page-table descriptors (T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, IPS=0)
(defconstant +tcr-val+      #x0000000080190019)
(defconstant +pte-table+    #x3)
(defconstant +pte-el1-attr+ #x703)
(defconstant +pte-el0-attr+ #x743)
(defconstant +asid-1+       1)

;; SCTLR_EL1 values
(defconstant +sctlr-base+   #x1005) ; M(0) | C(2) | I(12)
(defconstant +sctlr-sa0+    #x1015) ; M(0) | C(2) | SA0(4) | I(12)
(defconstant +sctlr-a-sa0+  #x1017) ; M(0) | A(1) | C(2) | SA0(4) | I(12)

;; Expected ESR values (IL=1 << 25)
(defconstant +esr-align+    #x92000021) ; EC=0x24, DFSC=0x21 (WnR=0)
(defconstant +esr-sp-align+ #x9A000000) ; EC=0x26, ISS=0
(defconstant +esr-pc-align+ #x8A000000) ; EC=0x22, ISS=0
(defconstant +esr-brk-198+  #xF2000198) ; EC=0x3C, ISS=0x198

;; Test constants
(defconstant +unalign-va+   (+ +unalign-buf+ 1))
(defconstant +unalign-want+ #x55443322)
(defconstant +sp-want+      #xCAFEBABE)
(defconstant +pc-bad-va+    (logior +el0-entry+ 2))
(defconstant +done-val+     #xC0198D0E)

;; EL1 mailbox layout (+el1-mb+)
(defconstant +mb1-unexpected+   #x00)
(defconstant +mb1-unexpected-e+ #x04)
(defconstant +mb1-align-cnt+    #x08)
(defconstant +mb1-align-esr+    #x0C)
(defconstant +mb1-align-far+    #x10) ; u64
(defconstant +mb1-sp-cnt+       #x18)
(defconstant +mb1-sp-esr+       #x1C)
(defconstant +mb1-pc-cnt+       #x20)
(defconstant +mb1-pc-esr+       #x24)
(defconstant +mb1-pc-far+       #x28) ; u64
(defconstant +mb1-brk-cnt+      #x30)
(defconstant +mb1-brk-esr+      #x34)
(defconstant +mb1-daif-base+    #x40) ; 7 x u32

;; EL0 mailbox layout (+el0-mb+)
(defconstant +mb0-unalign-val+  #x00)
(defconstant +mb0-sp-val+       #x04)
(defconstant +mb0-after-pc+     #x08)
(defconstant +mb0-after-brk+    #x0C)
(defconstant +mb0-done+         #x10)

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

(defun a64-dsb-sy ()             #xD5033F9F)
(defun a64-isb ()                #xD5033FDF)
(defun a64-eret ()               #xD69F03E0)
(defun a64-brk (imm16)           (logior #xD4200000 (ash (logand imm16 #xFFFF) 5)))
(defun a64-blr (rn)              (logior #xD63F0000 (ash rn 5)))
(defun a64-b (off-words)         (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)      (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm) (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn imm) (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)         (logior #x91000000 (ash rn 5) 31))
(defun a64-ldr-w (rt rn off)     (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)     (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-x (rt rn off)     (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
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

;; Secure EL3 stub -> NS EL1h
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
  (emit-imm64 0 #x3C5)                  ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-imm64 0 +el1-entry+)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; NS EL1h entry: set up 4 KiB split MMU (ASID=1), VBAR_EL1, run Part 5 DAIF
;; checks in EL1h, enable SCTLR_EL1.A=1 | SA0=1, and drop to EL0t.
(defun emit-el1-entry ()
  (setq *cursor* +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +vbar-el1-pa+)
  (emit (a64-msr 3 0 12 0 0 0))         ; VBAR_EL1
  (emit-imm64 0 #xFF)
  (emit (a64-msr 3 0 10 2 0 0))         ; MAIR_EL1 (attr0 = Normal WB)
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 0))          ; TCR_EL1
  (emit-imm64 0 (logior (ash +asid-1+ 48) +pt-l1+))
  (emit (a64-msr 3 0 2 0 0 0))          ; TTBR0_EL1 (ASID=1)
  (emit (a64-isb))
  (emit-imm64 0 +sctlr-base+)
  (emit (a64-msr 3 0 1 0 0 0))          ; SCTLR_EL1: M|C|I (A=0, SA0=0)
  (emit (a64-isb))

  ;; Part 5: MSR DAIFSet / DAIFClr toggles + MRS DAIF readbacks
  (emit-imm64 16 +el1-mb+)
  (emit (a64-mrs 3 3 4 2 1 17))         ; [0] initial DAIF (0x3C0)
  (emit (a64-str-w 17 16 (+ +mb1-daif-base+ 0)))
  (emit (a64-msr-daifclr #xF))          ; clear D,A,I,F
  (emit (a64-mrs 3 3 4 2 1 17))         ; [1] 0x000
  (emit (a64-str-w 17 16 (+ +mb1-daif-base+ 4)))
  (emit (a64-msr-daifset #x2))          ; set I
  (emit (a64-mrs 3 3 4 2 1 17))         ; [2] 0x080
  (emit (a64-str-w 17 16 (+ +mb1-daif-base+ 8)))
  (emit (a64-msr-daifset #x1))          ; set F
  (emit (a64-mrs 3 3 4 2 1 17))         ; [3] 0x0C0
  (emit (a64-str-w 17 16 (+ +mb1-daif-base+ 12)))
  (emit (a64-msr-daifset #x4))          ; set A
  (emit (a64-mrs 3 3 4 2 1 17))         ; [4] 0x1C0
  (emit (a64-str-w 17 16 (+ +mb1-daif-base+ 16)))
  (emit (a64-msr-daifset #x8))          ; set D
  (emit (a64-mrs 3 3 4 2 1 17))         ; [5] 0x3C0
  (emit (a64-str-w 17 16 (+ +mb1-daif-base+ 20)))
  (emit (a64-msr-daifclr #x3))          ; clear I,F
  (emit (a64-mrs 3 3 4 2 1 17))         ; [6] 0x300
  (emit (a64-str-w 17 16 (+ +mb1-daif-base+ 24)))

  ;; Enable SCTLR_EL1.A=1 | SA0=1 for EL0 tests
  (emit-imm64 0 +sctlr-a-sa0+)
  (emit (a64-msr 3 0 1 0 0 0))
  (emit (a64-isb))

  ;; Drop to EL0t
  (emit-imm64 0 +sp0+)
  (emit (a64-msr 3 0 4 1 0 0))          ; SP_EL0
  (emit-imm64 0 0)                      ; SPSR_EL1: EL0t
  (emit (a64-msr 3 0 4 0 0 0))
  (emit-imm64 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))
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
  (emit (a64-mrs 3 0 5 2 0 18))
  (emit (a64-str-w 18 16 +mb1-unexpected-e+))
  (emit (a64-b 0))

  ;; Sync-from-lower-EL AArch64 handler at +0x800 (uses x16..x20 only)
  (setq *cursor* (+ +vbar-el1-pa+ #x800))
  (emit-imm64 16 +el1-mb+)
  (emit (a64-mrs 3 0 5 2 0 18))         ; x18 = ESR_EL1

  ;; Case 1: SCTLR_EL1.A Data Abort Alignment Fault (EC=0x24, DFSC=0x21)
  (let ((br-next (emit-cmp-esr-ne 18 +esr-align+)))
    (emit (a64-str-w 18 16 +mb1-align-esr+))
    (emit (a64-mrs 3 0 6 0 0 19))       ; FAR_EL1
    (emit (a64-str-x 19 16 +mb1-align-far+))
    (emit (a64-ldr-w 17 16 +mb1-align-cnt+))
    (emit (a64-add-w-imm 17 17 1))
    (emit (a64-str-w 17 16 +mb1-align-cnt+))
    (emit-imm64 19 +sctlr-sa0+)         ; clear A=0, keep SA0=1
    (emit (a64-msr 3 0 1 0 0 19))
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br-next (a64-b-ne (ash (- *cursor* br-next) -2))))

  ;; Case 2: SCTLR_EL1.SA0 SP Alignment Fault (EC=0x26)
  (let ((br-next (emit-cmp-esr-ne 18 +esr-sp-align+)))
    (emit (a64-str-w 18 16 +mb1-sp-esr+))
    (emit (a64-ldr-w 17 16 +mb1-sp-cnt+))
    (emit (a64-add-w-imm 17 17 1))
    (emit (a64-str-w 17 16 +mb1-sp-cnt+))
    (emit-imm64 19 +sctlr-base+)        ; clear SA0=0
    (emit (a64-msr 3 0 1 0 0 19))
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br-next (a64-b-ne (ash (- *cursor* br-next) -2))))

  ;; Case 3: PC Alignment Fault (EC=0x22)
  (let ((br-next (emit-cmp-esr-ne 18 +esr-pc-align+)))
    (emit (a64-str-w 18 16 +mb1-pc-esr+))
    (emit (a64-mrs 3 0 6 0 0 19))       ; FAR_EL1
    (emit (a64-str-x 19 16 +mb1-pc-far+))
    (emit (a64-ldr-w 17 16 +mb1-pc-cnt+))
    (emit (a64-add-w-imm 17 17 1))
    (emit (a64-str-w 17 16 +mb1-pc-cnt+))
    (emit (a64-msr 3 0 4 0 1 30))       ; ELR_EL1 := X30 (safe recovery)
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br-next (a64-b-ne (ash (- *cursor* br-next) -2))))

  ;; Case 4: BRK #0x198 Software Breakpoint (EC=0x3C, ISS=0x198)
  (let ((br-next (emit-cmp-esr-ne 18 +esr-brk-198+)))
    (emit (a64-str-w 18 16 +mb1-brk-esr+))
    (emit (a64-ldr-w 17 16 +mb1-brk-cnt+))
    (emit (a64-add-w-imm 17 17 1))
    (emit (a64-str-w 17 16 +mb1-brk-cnt+))
    (emit (a64-mrs 3 0 4 0 1 19))       ; ELR_EL1 += 4
    (emit (a64-add-x-imm 19 19 4))
    (emit (a64-msr 3 0 4 0 1 19))
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br-next (a64-b-ne (ash (- *cursor* br-next) -2))))

  ;; Fallback unexpected
  (emit-imm64 17 1)
  (emit (a64-str-w 17 16 +mb1-unexpected+))
  (emit (a64-str-w 18 16 +mb1-unexpected-e+))
  (emit (a64-b 0)))

;; EL0t program exercising Parts 1..4
(defun emit-el0-entry ()
  (setq *cursor* +el0-entry+)
  (emit-imm64 10 +el0-mb+)

  ;; Part 1: Unaligned LDR W0, [X1] with SCTLR_EL1.A=1 -> traps EC=0x24/DFSC=0x21,
  ;; EL1h clears A=0 and ERETs back to this LDR, which succeeds.
  (emit-imm64 1 +unalign-va+)
  (emit (a64-ldr-w 0 1 0))
  (emit (a64-str-w 0 10 +mb0-unalign-val+))

  ;; Part 2: Unaligned SP (+8) LDR W0, [SP] with SCTLR_EL1.SA0=1 -> traps EC=0x26,
  ;; EL1h clears SA0=0 and ERETs back to this LDR, which succeeds.
  (emit-imm64 2 (+ +sp0+ 8))
  (emit (a64-mov-sp-x 2))
  (emit (a64-ldr-w 0 31 0))
  (emit (a64-str-w 0 10 +mb0-sp-val+))
  ;; Restore aligned SP_EL0
  (emit-imm64 2 +sp0+)
  (emit (a64-mov-sp-x 2))

  ;; Part 3: BLR to unaligned target (VA | 2) -> traps EC=0x22, FAR_EL1 = VA|2,
  ;; EL1h sets ELR_EL1 := X30 and ERETs right here.
  (emit-imm64 3 +pc-bad-va+)
  (emit (a64-blr 3))
  (emit-imm64 4 1)
  (emit (a64-str-w 4 10 +mb0-after-pc+))

  ;; Part 4: BRK #0x198 -> traps EC=0x3C, ISS=0x198, EL1h advances ELR_EL1 += 4.
  (emit (a64-brk #x198))
  (emit-imm64 4 1)
  (emit (a64-str-w 4 10 +mb0-after-brk+))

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
  ;; Seed unaligned buffer so LE word at +unalign-buf+ + 1 == #x55443322
  (emit-at (+ +unalign-buf+ 0) #x44332211)
  (emit-at (+ +unalign-buf+ 4) #x88776655)
  ;; Seed unaligned SP target
  (emit-at (+ +sp0+ 8) +sp-want+)

  (build-page-tables)
  (emit-el3-stub)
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

  (check "Part 1 SCTLR_EL1.A trap EC=0x24 DFSC=0x21 FAR and retry load"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-align-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-align-esr+))
               (r64-dma (+ +el1-mb+ +mb1-align-far+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-unalign-val+)))
         (list 1 +esr-align+ +unalign-va+ +unalign-want+))
  (check "Part 2 SCTLR_EL1.SA0 trap EC=0x26 and retry load"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-sp-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-sp-esr+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-sp-val+)))
         (list 1 +esr-sp-align+ +sp-want+))
  (check "Part 3 PC alignment fault EC=0x22 FAR and X30 recovery"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-pc-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-pc-esr+))
               (r64-dma (+ +el1-mb+ +mb1-pc-far+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-after-pc+)))
         (list 1 +esr-pc-align+ +pc-bad-va+ 1))
  (check "Part 4 BRK #0x198 trap EC=0x3C ISS=0x198 and ELR+4 resume"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-brk-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-brk-esr+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-after-brk+)))
         (list 1 +esr-brk-198+ 1))
  (check "Part 5 MSR DAIFSet/DAIFClr and MRS DAIF readbacks"
         (loop for i from 0 below 7
               collect (dev-dma-read32 (+ +el1-mb+ +mb1-daif-base+ (* i 4))))
         '(#x3C0 #x000 #x080 #x0C0 #x1C0 #x3C0 #x300))
  (check "Zero unexpected faults, done, unmapped == 0"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-unexpected+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-unexpected-e+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-done+))
               *soc-unmapped*)
         (list 0 0 +done-val+ 0))
  (format t "nx_ccplex_horizon_align_brk_daif: all passed~%"))

(run-test)
