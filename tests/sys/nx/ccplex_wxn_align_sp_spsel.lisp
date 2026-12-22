;;;; ccplex_wxn_align_sp_spsel.lisp - Slice 113 AArch64 WXN, A, SA/SA0, and SPSel
;;;; Live NS EL1h + EL1t + EL0t exercising:
;;;;   1. SCTLR_EL1.WXN (bit 19): writable 4KiB L3 page becomes non-executable ->
;;;;      Instruction Abort (EC=0x21 EL1h / EC=0x20 EL0t, IFSC=0x0F), clear WXN +
;;;;      TLBI VMALLE1 + ERET retries and executes cleanly.
;;;;   2. SCTLR_EL1.A (bit 1): unaligned 32-bit/64-bit load/store traps Alignment
;;;;      Fault (EC=0x25 EL1h/EL1t / EC=0x24 EL0t, DFSC=0x21), clear A + ERET
;;;;      retries cleanly.
;;;;   3. SCTLR_EL1.SA (bit 3) / SA0 (bit 4): misaligned SP (SP & 0xF != 0)
;;;;      access traps SP Alignment Fault (EC=0x26), fixing SP + ERET retries.
;;;;   4. MSR SPSel, #0 / #1 switching between SP_EL0 and SP_EL1 (EL1t vs EL1h)
;;;;      with VBAR_EL1+0x000 (Current EL with SP0) vs +0x200 (SPx) selection.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-wxn-align-sp-spsel
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-wxn-align-sp-spsel)

;; SoC MMIO physical bases
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)

;; Identity-mapped physical DRAM layout
;; L2[0] (0x80000000..0x801FFFFF): 2MiB block, EL1 RWX, EL0 no access
(defconstant +el1-entry+  #x80010000)
(defconstant +vbar-pa+    #x80014000)
(defconstant +sp3+        #x80018000)
(defconstant +sp1+        #x8001A000)
(defconstant +el1-mb+     #x80020000)
(defconstant +el1-data+   #x80021000)
(defconstant +pt-l1+      #x80040000)
(defconstant +pt-l2+      #x80041000)
(defconstant +pt-l3+      #x80042000)
(defconstant +pt-l3-k+    #x80043000)

;; L2[1] (0x80200000..0x803FFFFF): L3 table of 4KiB pages (gives IFSC=0x0F)
(defconstant +el0-entry+  #x80200000) ; L3[0]: EL0 RWX
(defconstant +wxn-el1-fn+ #x80201000) ; L3[1]: EL1 RWX (EL0 no access)
(defconstant +sp0-page+   #x80210000) ; L3[16]: EL0 RW
(defconstant +sp0+        #x80210FF0)
(defconstant +el0-mb+     #x80220000) ; L3[32]: EL0 RW

;; Page-table descriptors (T0SZ=25, TG0=4K, L1 starts at 30-bit stride)
(defconstant +tcr-val+      #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=0, TG1=2, IPS=0
(defconstant +pte-table+    #x3)
(defconstant +pte-el1-blk+  #x80000701) ; 2MiB block, AP[2:1]=00, AF=1, SH=3, Attr=0
(defconstant +pte-el0-pg+   #x00000743) ; 4KiB page,  AP[2:1]=01, AF=1, SH=3, Attr=0
(defconstant +pte-el1-pg+   #x00000703) ; 4KiB page,  AP[2:1]=00 (EL1 RW), AF=1, SH=3, Attr=0
(defconstant +pte-el1-ro+   #x00000783) ; 4KiB page,  AP[2:1]=10 (EL1 RO-X, survives WXN=1)

;; SCTLR_EL1 control bits
(defconstant +sctlr-base+ #x1005) ; M(0) | C(2) | I(12)
(defconstant +bit-a+      (ash 1 1))
(defconstant +bit-sa+     (ash 1 3))
(defconstant +bit-sa0+    (ash 1 4))
(defconstant +bit-wxn+    (ash 1 19))

;; Expected ESR_EL1 values (IL=1 at bit 25)
(defconstant +esr-iabort-el1-l3+ (logior (ash #x21 26) (ash 1 25) #x0F))
(defconstant +esr-iabort-el0-l3+ (logior (ash #x20 26) (ash 1 25) #x0F))
(defconstant +esr-dalign-el1-r+  (logior (ash #x25 26) (ash 1 25) #x21))
(defconstant +esr-dalign-el1-w+  (logior (ash #x25 26) (ash 1 25) #x61))
(defconstant +esr-dalign-el0-r+  (logior (ash #x24 26) (ash 1 25) #x21))
(defconstant +esr-sp-align+      (logior (ash #x26 26) (ash 1 25) #x00))

;; Test sentinels
(defconstant +seed-lo+    #x55667788)
(defconstant +seed-hi+    #x11223344)
(defconstant +el1-unal-r+ #x44556677)
(defconstant +el1-st-lo+  #x05060708)
(defconstant +el1-st-hi+  #x01020304)
(defconstant +el0-seed+   #xAABBCCDD)
(defconstant +el0-unal-r+ #x00AABBCC)
(defconstant +el1-fn-ret+ #x1234)
(defconstant +done-val+   #xC0113D0E)

;; EL1 mailbox layout (+el1-mb+)
(defconstant +mb1-fault-cnt+  #x00)
(defconstant +mb1-spsel0+     #x04)
(defconstant +mb1-spsel1+     #x08)
(defconstant +mb1-el1-fn+     #x0C)
(defconstant +mb1-el1-ldr+    #x10)
(defconstant +mb1-el1t-ldr+   #x14)
(defconstant +mb1-sp0-seen+   #x18) ; 64-bit
(defconstant +mb1-sp1-seen+   #x20) ; 64-bit
(defconstant +mb1-vects+      #x40) ; 8 x 4-byte vector tags (0=+0x000, 1=+0x200, 2=+0x400)
(defconstant +mb1-esrs+       #x60) ; 8 x 4-byte ESR_EL1
(defconstant +mb1-fars+       #x80) ; 8 x 8-byte FAR_EL1

;; EL0 mailbox layout (+el0-mb+)
(defconstant +mb0-seed+       #x00)
(defconstant +mb0-unal-r+     #x08)
(defconstant +mb0-done+       #x14)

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

(defun a64-dsb-sy ()                #xD5033F9F)
(defun a64-isb ()                   #xD5033FDF)
(defun a64-eret ()                  #xD69F03E0)
(defun a64-ret ()                   #xD65F03C0)
(defun a64-blr (rn)                 (logior #xD63F0000 (ash rn 5)))
(defun a64-b (off-words)            (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-cmp-w-imm (rn imm)       (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b-ne (off-words)         (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm)    (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-sp-imm (imm)         (logior #xD10003FF (ash (logand imm #xFFF) 10)))
(defun a64-orr-x (rd rn rm)         (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-bic-x (rd rn rm)         (logior #x8A200000 (ash rm 16) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)            (logior #x91000000 (ash rn 5) 31))
(defun a64-mov-x-sp (rd)            (logior #x910003E0 rd))
(defun a64-ldr-w (rt rn off)        (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)        (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-x (rt rn off)        (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldur-w (rt rn imm9)      (logior #xB8400000 (ash (logand imm9 #x1FF) 12) (ash rn 5) rt))
(defun a64-stur-x (rt rn imm9)      (logior #xF8000000 (ash (logand imm9 #x1FF) 12) (ash rn 5) rt))
(defun a64-str-w-reg-lsl2 (rt rn rm) (logior #xB8207800 (ash rm 16) (ash rn 5) rt))
(defun a64-str-x-reg-lsl3 (rt rn rm) (logior #xF8207800 (ash rm 16) (ash rn 5) rt))
(defun a64-movz (rd imm16 hw)       (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)       (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr-spsel (imm1)
  (logior #xD50040BF (ash (logand imm1 1) 8)))
(defun a64-tlbi-vmalle1 ()          #xD508871F)

(defun emit-imm64 (rd val)
  (let ((w0 (logand val #xFFFF))
        (w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd w0 0))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun build-page-tables ()
  (dotimes (i 512)
    (w64-dma (+ +pt-l1+ (* i 8)) 0)
    (w64-dma (+ +pt-l2+ (* i 8)) 0)
    (w64-dma (+ +pt-l3+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-k+ (* i 8)) 0))
  ;; L1[2] -> 0x80000000..0xBFFFFFFF
  (w64-dma (+ +pt-l1+ (* 2 8)) (logior +pt-l2+ +pte-table+))
  ;; L2[0]: L3 table separating EL1 RO-X code/vectors (survives WXN=1) from EL1 RW data/stacks
  (w64-dma (+ +pt-l2+ (* 0 8)) (logior +pt-l3-k+ +pte-table+))
  (loop for i from #x10 to #x15 do
    (w64-dma (+ +pt-l3-k+ (* i 8)) (logior (+ #x80000000 (* i #x1000)) +pte-el1-ro+)))
  (loop for i from #x16 to #x25 do
    (w64-dma (+ +pt-l3-k+ (* i 8)) (logior (+ #x80000000 (* i #x1000)) +pte-el1-pg+)))
  ;; L2[1]: L3 table for 4KiB pages (IFSC=0x0F on WXN Instruction Abort)
  (w64-dma (+ +pt-l2+ (* 1 8)) (logior +pt-l3+ +pte-table+))
  (w64-dma (+ +pt-l3+ (* 0 8))  (logior +el0-entry+ +pte-el0-pg+))
  (w64-dma (+ +pt-l3+ (* 1 8))  (logior +wxn-el1-fn+ +pte-el1-pg+))
  (w64-dma (+ +pt-l3+ (* 16 8)) (logior +sp0-page+ +pte-el0-pg+))
  (w64-dma (+ +pt-l3+ (* 32 8)) (logior +el0-mb+ +pte-el0-pg+)))

;; Secure EL3 stub at TZRAM: configure HCR_EL2.RW=1, CNTFRQ_EL0, SCR_EL3, drop to NS EL1h
(defun emit-el3-stub ()
  (setq *cursor* +tzram+)
  (emit-imm64 0 +sp3+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 #x80000000)             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 0))
  (emit-imm64 0 19200000)                ; CNTFRQ_EL0 = 19.2 MHz (Tegra X1)
  (emit (a64-msr 3 3 14 0 0 0))
  (emit-imm64 0 #x501)                  ; SCR_EL3: NS=1 | SMD=1 | RW=1
  (emit (a64-msr 3 6 1 1 0 0))
  (emit-imm64 0 #x3C5)                  ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-imm64 0 +el1-entry+)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; Tiny callable function in writable EL1 4KiB page (+wxn-el1-fn+)
(defun emit-wxn-el1-fn ()
  (setq *cursor* +wxn-el1-fn+)
  (emit (a64-movz 9 +el1-fn-ret+ 0))
  (emit (a64-ret)))

;; Handler helpers: dispatch by slot in w17, using x19..x20 only
(defun emit-clear-sctlr-slot (slot bit-mask do-tlbi)
  (emit (a64-cmp-w-imm 17 slot))
  (let ((br-pos *cursor*))
    (emit 0)
    (emit (a64-mrs 3 0 1 0 0 19))
    (emit-imm64 20 bit-mask)
    (emit (a64-bic-x 19 19 20))
    (emit (a64-msr 3 0 1 0 0 19))
    (when do-tlbi
      (emit (a64-tlbi-vmalle1))
      (emit (a64-dsb-sy)))
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br-pos (a64-b-ne (ash (- *cursor* br-pos) -2)))))

(defun emit-fix-sp-slot (slot sp-el0-p aligned-sp)
  (emit (a64-cmp-w-imm 17 slot))
  (let ((br-pos *cursor*))
    (emit 0)
    (emit-imm64 19 aligned-sp)
    (if sp-el0-p
        (emit (a64-msr 3 0 4 1 0 19))   ; SP_EL0 = aligned-sp
        (emit (a64-mov-sp-x 19)))       ; SP_EL1 = aligned-sp
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br-pos (a64-b-ne (ash (- *cursor* br-pos) -2)))))

;; VBAR_EL1 vectors:
;;   +0x000 (Current EL with SP0 / EL1t): x21=0 -> handler at +0x800
;;   +0x200 (Current EL with SPx / EL1h): x21=1 -> handler at +0x800
;;   +0x400 (Lower EL AArch64 / EL0t):    x21=2 -> handler at +0x800
;; Handler uses x16..x21 only (preserves x0..x15).
(defun emit-vbar-el1 ()
  (emit-at (+ +vbar-pa+ #x000) (a64-movz 21 0 0))
  (emit-at (+ +vbar-pa+ #x004) (a64-b (ash (- #x800 #x004) -2)))
  (emit-at (+ +vbar-pa+ #x200) (a64-movz 21 1 0))
  (emit-at (+ +vbar-pa+ #x204) (a64-b (ash (- #x800 #x204) -2)))
  (emit-at (+ +vbar-pa+ #x400) (a64-movz 21 2 0))
  (emit-at (+ +vbar-pa+ #x404) (a64-b (ash (- #x800 #x404) -2)))

  (setq *cursor* (+ +vbar-pa+ #x800))
  (emit-imm64 16 +el1-mb+)
  (emit (a64-ldr-w 17 16 +mb1-fault-cnt+))
  (emit-imm64 19 (+ +el1-mb+ +mb1-vects+))
  (emit (a64-str-w-reg-lsl2 21 19 17))
  (emit (a64-mrs 3 0 5 2 0 18))         ; ESR_EL1
  (emit-imm64 19 (+ +el1-mb+ +mb1-esrs+))
  (emit (a64-str-w-reg-lsl2 18 19 17))
  (emit (a64-mrs 3 0 6 0 0 18))         ; FAR_EL1
  (emit-imm64 19 (+ +el1-mb+ +mb1-fars+))
  (emit (a64-str-x-reg-lsl3 18 19 17))
  (emit (a64-add-w-imm 19 17 1))
  (emit (a64-str-w 19 16 +mb1-fault-cnt+))

  ;; Dispatch recovery by slot 0..7
  (emit-clear-sctlr-slot 0 +bit-wxn+ t)   ; EL1h WXN -> clear + TLBI
  (emit-clear-sctlr-slot 1 +bit-a+   nil) ; EL1h A (LDR) -> clear
  (emit-clear-sctlr-slot 2 +bit-a+   nil) ; EL1h A (STR) -> clear
  (emit-fix-sp-slot      3 nil +sp1+)     ; EL1h SA -> restore SP_EL1
  (emit-clear-sctlr-slot 4 +bit-a+   nil) ; EL1t A (LDR via +0x000) -> clear
  (emit-clear-sctlr-slot 5 +bit-wxn+ t)   ; EL0t WXN -> clear + TLBI
  (emit-clear-sctlr-slot 6 +bit-a+   nil) ; EL0t A (LDR) -> clear
  (emit-fix-sp-slot      7 t   +sp0+))    ; EL0t SA0 -> restore SP_EL0

;; EL1h + EL1t test driver, then ERET to EL0t
(defun emit-el1-entry ()
  (setq *cursor* +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +sp0+)
  (emit (a64-msr 3 0 4 1 0 0))          ; SP_EL0 = +sp0+
  (emit-imm64 0 +vbar-pa+)
  (emit (a64-msr 3 0 12 0 0 0))         ; VBAR_EL1
  (emit-imm64 0 #xFF)
  (emit (a64-msr 3 0 10 2 0 0))         ; MAIR_EL1: Attr0 = Normal WB
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 0))          ; TCR_EL1
  (emit-imm64 0 +pt-l1+)
  (emit (a64-msr 3 0 2 0 0 0))          ; TTBR0_EL1
  (emit (a64-msr 3 0 2 0 1 0))          ; TTBR1_EL1
  (emit (a64-isb))
  (emit-imm64 7 +el1-mb+)               ; x7 = +el1-mb+
  (emit-imm64 8 +el1-data+)             ; x8 = +el1-data+

  ;; Slot 0: Enable MMU + WXN=1, BL to writable 4KiB EL1 page (+wxn-el1-fn+)
  (emit-imm64 0 (logior +sctlr-base+ +bit-wxn+))
  (emit (a64-msr 3 0 1 0 0 0))
  (emit (a64-tlbi-vmalle1))
  (emit (a64-dsb-sy))
  (emit (a64-isb))
  (emit-imm64 10 +wxn-el1-fn+)
  (emit (a64-blr 10))
  (emit (a64-str-w 9 7 +mb1-el1-fn+))

  ;; Slot 1: SCTLR_EL1.A=1, unaligned LDR w10, [x8, #1]
  (emit-imm64 0 (logior +sctlr-base+ +bit-a+))
  (emit (a64-msr 3 0 1 0 0 0))
  (emit (a64-isb))
  (emit (a64-ldur-w 10 8 1))
  (emit (a64-str-w 10 7 +mb1-el1-ldr+))

  ;; Slot 2: SCTLR_EL1.A=1, unaligned STR x11, [x8, #2]
  (emit-imm64 0 (logior +sctlr-base+ +bit-a+))
  (emit (a64-msr 3 0 1 0 0 0))
  (emit (a64-isb))
  (emit-imm64 11 (logior +el1-st-lo+ (ash +el1-st-hi+ 32)))
  (emit (a64-stur-x 11 8 2))

  ;; Slot 3: SCTLR_EL1.SA=1, misaligned SP_EL1 access
  (emit-imm64 0 (logior +sctlr-base+ +bit-sa+))
  (emit (a64-msr 3 0 1 0 0 0))
  (emit (a64-isb))
  (emit (a64-sub-sp-imm 8))
  (emit-imm64 12 #x5A5A5A5A)
  (emit (a64-str-x 12 31 0))

  ;; Switch to EL1t (MSR SPSel, #0), verify SP bank switch + VBAR_EL1+0x000
  (emit (a64-msr-spsel 0))
  (emit (a64-isb))
  (emit (a64-mrs 3 0 4 2 0 1))          ; SPSel -> 0
  (emit (a64-str-w 1 7 +mb1-spsel0+))
  (emit (a64-mov-x-sp 2))               ; SP -> SP_EL0 (+sp0+)
  (emit (a64-str-x 2 7 +mb1-sp0-seen+))

  ;; Slot 4: SCTLR_EL1.A=1 while in EL1t -> traps to VBAR_EL1+0x000
  (emit-imm64 0 (logior +sctlr-base+ +bit-a+))
  (emit (a64-msr 3 0 1 0 0 0))
  (emit (a64-isb))
  (emit (a64-ldur-w 13 8 1))
  (emit (a64-str-w 13 7 +mb1-el1t-ldr+))

  ;; Switch back to EL1h (MSR SPSel, #1), verify SP_EL1 was preserved
  (emit (a64-msr-spsel 1))
  (emit (a64-isb))
  (emit (a64-mrs 3 0 4 2 0 1))          ; SPSel -> 1
  (emit (a64-str-w 1 7 +mb1-spsel1+))
  (emit (a64-mov-x-sp 3))               ; SP -> SP_EL1 (+sp1+)
  (emit (a64-str-x 3 7 +mb1-sp1-seen+))

  ;; Prepare EL0t with WXN=1 | A=1 | SA0=1 (cleared in slots 5, 6, 7)
  (emit-imm64 0 (logior +sctlr-base+ +bit-wxn+ +bit-a+ +bit-sa0+))
  (emit (a64-msr 3 0 1 0 0 0))
  (emit (a64-tlbi-vmalle1))
  (emit (a64-dsb-sy))
  (emit (a64-isb))
  (emit-imm64 0 +sp0+)
  (emit (a64-msr 3 0 4 1 0 0))          ; SP_EL0 = +sp0+
  (emit-imm64 0 0)
  (emit (a64-msr 3 0 4 0 0 0))          ; SPSR_EL1: EL0t
  (emit-imm64 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; EL0t sequence: slot 5 fires on fetch of +el0-entry+ (WXN=1)
(defun emit-el0-tests ()
  (setq *cursor* +el0-entry+)
  (emit-imm64 10 +el0-mb+)
  ;; Slot 6: A=1 unaligned LDR w2, [x10, #1]
  (emit (a64-ldur-w 2 10 1))
  (emit (a64-str-w 2 10 +mb0-unal-r+))
  ;; Slot 7: SA0=1 misaligned SP_EL0 access
  (emit (a64-sub-sp-imm 8))
  (emit-imm64 3 #xCAFEBABE)
  (emit (a64-str-x 3 31 0))
  (emit (a64-dsb-sy))
  (emit-imm64 4 +done-val+)
  (emit (a64-str-w 4 10 +mb0-done+))
  (emit (a64-b 0)))

(defun check (label got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" label got want))
  (format t "ok ~A~%" label))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 64)
    (emit-at (+ +el1-mb+ (* i 4)) 0)
    (emit-at (+ +el1-data+ (* i 4)) 0))
  (dotimes (i 16)
    (emit-at (+ +el0-mb+ (* i 4)) 0))
  (emit-at +el1-data+ +seed-lo+)
  (emit-at (+ +el1-data+ 4) +seed-hi+)
  (emit-at (+ +el0-mb+ +mb0-seed+) +el0-seed+)
  (build-page-tables)
  (emit-el3-stub)
  (emit-wxn-el1-fn)
  (emit-vbar-el1)
  (emit-el1-entry)
  (emit-el0-tests)
  ;; Release CCPLEX core 0 from TZRAM (EL3 -> NS EL1h -> EL1t -> EL1h -> EL0t)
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

  (check "WXN=1 EL1h Instruction Abort (EC=0x21, IFSC=0x0F) + retry"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-vects+ 0))
               (dev-dma-read32 (+ +el1-mb+ +mb1-esrs+ 0))
               (r64-dma (+ +el1-mb+ +mb1-fars+ 0))
               (dev-dma-read32 (+ +el1-mb+ +mb1-el1-fn+)))
         (list 1 +esr-iabort-el1-l3+ +wxn-el1-fn+ +el1-fn-ret+))
  (check "A=1 EL1h unaligned LDR/STR Alignment Fault (EC=0x25, DFSC=0x21) + retry"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-esrs+ 4))
               (r64-dma (+ +el1-mb+ +mb1-fars+ 8))
               (dev-dma-read32 (+ +el1-mb+ +mb1-el1-ldr+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-esrs+ 8))
               (r64-dma (+ +el1-mb+ +mb1-fars+ 16)))
         (list +esr-dalign-el1-r+ (+ +el1-data+ 1) +el1-unal-r+
               +esr-dalign-el1-w+ (+ +el1-data+ 2)))
  (check "SA=1 EL1h misaligned SP Alignment Fault (EC=0x26) + retry"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-vects+ 12))
               (dev-dma-read32 (+ +el1-mb+ +mb1-esrs+ 12))
               (dev-dma-read32 +sp1+))
         (list 1 +esr-sp-align+ #x5A5A5A5A))
  (check "SPSel=0/1 bank switch + VBAR_EL1+0x000 vector in EL1t"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-spsel0+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-spsel1+))
               (r64-dma (+ +el1-mb+ +mb1-sp0-seen+))
               (r64-dma (+ +el1-mb+ +mb1-sp1-seen+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-vects+ 16))
               (dev-dma-read32 (+ +el1-mb+ +mb1-esrs+ 16))
               (dev-dma-read32 (+ +el1-mb+ +mb1-el1t-ldr+)))
         (list 0 1 +sp0+ +sp1+ 0 +esr-dalign-el1-r+ #x06070877))
  (check "EL0t WXN=1 (EC=0x20, IFSC=0x0F) + A=1 (EC=0x24) + SA0=1 (EC=0x26)"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-vects+ 20))
               (dev-dma-read32 (+ +el1-mb+ +mb1-esrs+ 20))
               (r64-dma (+ +el1-mb+ +mb1-fars+ 40))
               (dev-dma-read32 (+ +el1-mb+ +mb1-esrs+ 24))
               (dev-dma-read32 (+ +el0-mb+ +mb0-unal-r+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-esrs+ 28))
               (dev-dma-read32 +sp0+))
         (list 2 +esr-iabort-el0-l3+ +el0-entry+
               +esr-dalign-el0-r+ +el0-unal-r+
               +esr-sp-align+ #xCAFEBABE))
  (check "trap count, done, unmapped == 0"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-fault-cnt+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-done+))
               *soc-unmapped*)
         (list 8 +done-val+ 0))
  (format t "nx_ccplex_wxn_align_sp_spsel: all passed~%"))

(run-test)
