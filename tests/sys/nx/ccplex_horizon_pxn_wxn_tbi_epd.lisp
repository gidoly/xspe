;;;; ccplex_horizon_pxn_wxn_tbi_epd.lisp - Slice 201 Horizon OS MMU security
;;;; controls: TCR_EL1.TBI0 tagged pointers, SCTLR_EL1.WXN write-implies-XN,
;;;; PXN privileged execute-never (EC=0x21), and TCR_EL1.EPD0 table-walk disable.
;;;; Live Core 0 Secure EL3 -> NS EL1h (4 KiB split MMU, TTBR0_EL1 ASID=1,
;;;; tiny 1-insn VBAR_EL1 stubs with full handlers at +0x800 for Current-EL
;;;; +0x200 and Lower-EL +0x400) -> EL0t:
;;;;   Part 1 (TCR_EL1.TBI0=0 vs 1): With TBI0=0, EL0t LDR from tagged VA
;;;;     0xAB00000000400000 traps EC=0x24, DFSC=0x04; EL1h sets TBI0=1 + ISB
;;;;     and ERETs to retry -> loads 0x7B100201 cleanly from PA 0x80240000.
;;;;   Part 2 (SCTLR_EL1.WXN=1): With WXN=1, EL0t BLR to writable page
;;;;     (AP=01, UXN=0) traps EC=0x20, IFSC=0x0F; EL1h clears WXN=0 + TLBI
;;;;     VMALLE1 + ISB and ERETs -> executes MOVZ W0, #0x201; RET cleanly.
;;;;   Part 3 (PXN=1 at EL1 EC=0x21): Via SVC #0x10, EL1h BLR to a PXN=1 page
;;;;     (AP=00, PXN=1) traps Current-EL Sync +0x200 with EC=0x21, IFSC=0x0F;
;;;;     +0x200 handler records ESR_EL1/FAR_EL1 and recovers via ELR_EL1 := X30.
;;;;   Part 4 (TCR_EL1.EPD0=1): In EL1h, set EPD0=1 + TLBI VMALLE1 + ISB, run
;;;;     AT S1E0R on 0x00400000 -> verify PAR_EL1 F=1, FST=0x04; clear EPD0=0
;;;;     + ISB and re-run AT S1E0R -> verify PAR_EL1 F=0 and PA=0x80240000.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-ccplex-horizon-pxn-wxn-tbi-epd
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-horizon-pxn-wxn-tbi-epd)

;; SoC MMIO physical bases
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)

;; Identity-mapped 4 KiB split MMU DRAM layout (ASID=1)
;; Collision-free 64-entry TLB slots across all active pages:
;;   idx  0: +tbi-va+      (0x00400000 -> PA 0x80240000, also tagged 0xAB00000000400000)
;;   idx  1: +el0-entry+   (0x80201000)
;;   idx 16: +el1-entry+   (0x80010000)
;;   idx 19: +sp0+         (0x80213000)
;;   idx 20: +vbar-el1-pa+ (0x80014000)
;;   idx 26: +sp1+         (0x8001A000)
;;   idx 32: +el1-mb+      (0x80020000)
;;   idx 36: +el0-mb+      (0x80224000)
;;   idx 37: +wxn-page+    (0x80225000, AP=01 EL0 RW, UXN=0)
;;   idx 38: +pxn-page+    (0x80226000, AP=00 EL1 RW, PXN=1)
(defconstant +el1-entry+    #x80010000)
(defconstant +vbar-el1-pa+  #x80014000)
(defconstant +sp3+          #x80018000)
(defconstant +sp1+          #x8001A000)
(defconstant +el1-mb+       #x80020000)
(defconstant +pt-l1+        #x80040000)
(defconstant +pt-l2+        #x80041000)
(defconstant +pt-l3-el1+    #x80042000)
(defconstant +pt-l3-el0+    #x80043000)
(defconstant +pt-l2-lo+     #x80044000)
(defconstant +pt-l3-lo+     #x80045000)

(defconstant +el0-entry+    #x80201000)
(defconstant +sp0+          #x80213000)
(defconstant +el0-mb+       #x80224000)
(defconstant +wxn-page+     #x80225000)
(defconstant +pxn-page+     #x80226000)
(defconstant +tbi-pa+       #x80240000)
(defconstant +tbi-va+       #x00400000)
(defconstant +tbi-tagged+   #xAB00000000400000)

;; Page-table descriptors (T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, IPS=0)
(defconstant +tcr-base+     #x0000000080190019)
(defconstant +tcr-tbi0+     (logior +tcr-base+ (ash 1 37))) ; TBI0 (bit 37)
(defconstant +tcr-epd1+     (logior +tcr-tbi0+ (ash 1 23))) ; TBI0 | EPD1 (bit 23)
(defconstant +epd1-va+      #xFFFFFFFF80400000)             ; TTBR1 L1[#x1FE]->L2_lo[2]->L3_lo[0] -> +tbi-pa+
(defconstant +pte-table+    #x3)
(defconstant +pte-el1-attr+ #x703)                          ; AF=1, SH=3, AP=00 (EL1 RW)
(defconstant +pte-el1-ro+   #x783)                          ; AF=1, SH=3, AP=10 (EL1 RO, X under WXN)
(defconstant +pte-el0-attr+ #x743)                          ; AF=1, SH=3, AP=01 (EL1/EL0 RW)
(defconstant +pte-el0-ro+   #x7C3)                          ; AF=1, SH=3, AP=11 (EL1/EL0 RO, X under WXN)
(defconstant +pte-pxn-attr+ (logior (ash 1 53) #x783))      ; PXN=1, AF=1, SH=3, AP=10 (EL1 RO, PXN)
(defconstant +asid-1+       1)

;; SCTLR_EL1 values
(defconstant +sctlr-base+   #x01005) ; M(0) | C(2) | I(12)
(defconstant +sctlr-wxn+    #x81005) ; M(0) | C(2) | I(12) | WXN(19)

;; Expected ESR / PAR values (IL=1 << 25)
(defconstant +esr-tbi-l0+   #x92000004) ; EC=0x24, DFSC=0x04 (L0 trans fault, WnR=0)
(defconstant +esr-wxn-el0+  #x8200000F) ; EC=0x20, IFSC=0x0F (L3 perm fault, EL0)
(defconstant +esr-svc-10+   #x56000010) ; EC=0x15, ISS=0x10
(defconstant +esr-pxn-el1+  #x8600000F) ; EC=0x21, IFSC=0x0F (L3 perm fault, EL1)
(defconstant +par-epd1-l0+  #x00000809) ; RES1(11) | FST=0x04(6:1) | F=1(0)

;; Test constants
(defconstant +tbi-want+     #x7B100201)
(defconstant +wxn-want+     #x00000201)
(defconstant +done-val+     #xC0201D0E)

;; EL1 mailbox layout (+el1-mb+)
(defconstant +mb1-unexpected+   #x00)
(defconstant +mb1-unexpected-e+ #x04)
(defconstant +mb1-tbi-cnt+      #x08)
(defconstant +mb1-tbi-esr+      #x0C)
(defconstant +mb1-tbi-far+      #x10) ; u64
(defconstant +mb1-wxn-cnt+      #x18)
(defconstant +mb1-wxn-esr+      #x1C)
(defconstant +mb1-wxn-far+      #x20) ; u64
(defconstant +mb1-svc-cnt+      #x28)
(defconstant +mb1-svc-esr+      #x2C)
(defconstant +mb1-pxn-cnt+      #x30)
(defconstant +mb1-pxn-esr+      #x34)
(defconstant +mb1-pxn-far+      #x38) ; u64
(defconstant +mb1-after-pxn+    #x40)
(defconstant +mb1-saved-elr+    #x48) ; u64
(defconstant +mb1-par-epd1+     #x50) ; u64
(defconstant +mb1-par-epd0+     #x58) ; u64

;; EL0 mailbox layout (+el0-mb+)
(defconstant +mb0-tbi-val+      #x00)
(defconstant +mb0-wxn-val+      #x04)
(defconstant +mb0-done+         #x08)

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
(defun a64-ret ()                #xD65F03C0)
(defun a64-tlbi-vmalle1 ()       #xD508871F)
(defun a64-at-s1e0r (rn)         (logior #xD5087840 rn))
(defun a64-svc (imm16)           (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-blr (rn)              (logior #xD63F0000 (ash rn 5)))
(defun a64-b (off-words)         (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)      (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm) (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)         (logior #x91000000 (ash rn 5) 31))
(defun a64-ldr-w (rt rn off)     (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)     (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldr-x (rt rn off)     (logior #xF9400000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-str-x (rt rn off)     (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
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
    (w64-dma (+ +pt-l3-el0+ (* i 8)) 0)
    (w64-dma (+ +pt-l2-lo+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-lo+ (* i 8)) 0))
  ;; L1[0] -> L2_lo[2] -> L3_lo[0]: VA 0x00400000 -> PA 0x80240000 (EL0 RWX)
  ;; L1[#x1FE] -> L2_lo[2] -> L3_lo[0]: TTBR1 VA 0xFFFFFFFF80400000 -> PA 0x80240000 (for EPD1 test)
  (w64-dma (+ +pt-l1+ (* 0 8)) (logior +pt-l2-lo+ +pte-table+))
  (w64-dma (+ +pt-l1+ (* #x1FE 8)) (logior +pt-l2-lo+ +pte-table+))
  (w64-dma (+ +pt-l2-lo+ (* 2 8)) (logior +pt-l3-lo+ +pte-table+))
  (w64-dma (+ +pt-l3-lo+ (* 0 8)) (logior +tbi-pa+ +pte-el0-attr+))
  ;; L1[2] -> L2[0] -> L3_el1: 0x80010000..0x8002FFFF (EL1 code pages RO for WXN=1, data RW)
  (w64-dma (+ +pt-l1+ (* 2 8)) (logior +pt-l2+ +pte-table+))
  (w64-dma (+ +pt-l2+ (* 0 8)) (logior +pt-l3-el1+ +pte-table+))
  (loop for idx from 16 to 47
        for pa = (+ #x80000000 (* idx #x1000))
        do (w64-dma (+ +pt-l3-el1+ (* idx 8))
                    (if (or (= pa +el1-entry+) (= pa +vbar-el1-pa+))
                        (logior pa +pte-el1-ro+)
                        (logior pa +pte-el1-attr+))))
  ;; L1[2] -> L2[1] -> L3_el0: 0x80200000..0x8023FFFF (+el0-entry+ RO for WXN=1, +pxn-page+ PXN=1)
  (w64-dma (+ +pt-l2+ (* 1 8)) (logior +pt-l3-el0+ +pte-table+))
  (loop for idx from 0 to 63
        for pa = (+ #x80200000 (* idx #x1000))
        do (w64-dma (+ +pt-l3-el0+ (* idx 8))
                    (cond ((= pa +pxn-page+) (logior pa +pte-pxn-attr+))
                          ((= pa +el0-entry+) (logior pa +pte-el0-ro+))
                          (t (logior pa +pte-el0-attr+))))))

;; Executable helper pages
(defun emit-helper-pages ()
  ;; +wxn-page+: MOVZ W0, #0x201; RET
  (setq *cursor* +wxn-page+)
  (emit (a64-movz-w 0 +wxn-want+))
  (emit (a64-ret))
  ;; +pxn-page+: MOVZ W0, #0xBAD; RET (must never execute at EL1)
  (setq *cursor* +pxn-page+)
  (emit (a64-movz-w 0 #x0BAD))
  (emit (a64-ret)))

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

;; NS EL1h entry: configure 4 KiB split MMU (TBI0=0, WXN=1, EPD0=0) and drop to EL0t
(defun emit-el1-entry ()
  (setq *cursor* +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +vbar-el1-pa+)
  (emit (a64-msr 3 0 12 0 0 0))         ; VBAR_EL1
  (emit-imm64 0 #xFF)
  (emit (a64-msr 3 0 10 2 0 0))         ; MAIR_EL1 (attr0 = Normal WB)
  (emit-imm64 0 +tcr-base+)
  (emit (a64-msr 3 0 2 0 2 0))          ; TCR_EL1 (TBI0=0, EPD0=0)
  (emit-imm64 0 (logior (ash +asid-1+ 48) +pt-l1+))
  (emit (a64-msr 3 0 2 0 0 0))          ; TTBR0_EL1 (ASID=1)
  (emit-imm64 0 +pt-l1+)
  (emit (a64-msr 3 0 2 0 1 0))          ; TTBR1_EL1 (shares L1[#x1FE] for EPD1 probe)
  (emit (a64-isb))
  (emit-imm64 0 +sctlr-wxn+)
  (emit (a64-msr 3 0 1 0 0 0))          ; SCTLR_EL1: M|C|I|WXN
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

;; VBAR_EL1: 1-insn stubs at +0x200 (Current-EL Sync) and +0x400 (Lower-EL Sync)
;; dispatching to full handlers at +0x800 and +0x900.
(defun emit-vbar-el1 ()
  (let ((cur-handler (+ +vbar-el1-pa+ #x800))
        (low-handler (+ +vbar-el1-pa+ #x900)))
    (emit-at (+ +vbar-el1-pa+ #x200) (a64-b (ash (- cur-handler (+ +vbar-el1-pa+ #x200)) -2)))
    (emit-at (+ +vbar-el1-pa+ #x400) (a64-b (ash (- low-handler (+ +vbar-el1-pa+ #x400)) -2)))

    ;; Current-EL Sync handler (+0x800): handles PXN EC=0x21 IFSC=0x0F
    (setq *cursor* cur-handler)
    (emit-imm64 16 +el1-mb+)
    (emit (a64-mrs 3 0 5 2 0 17))       ; ESR_EL1
    (emit (a64-mrs 3 0 6 0 0 18))       ; FAR_EL1
    (let ((br-not-pxn (emit-cmp-esr-ne 17 +esr-pxn-el1+)))
      (emit (a64-ldr-w 21 16 +mb1-pxn-cnt+))
      (emit (a64-add-w-imm 21 21 1))
      (emit (a64-str-w 21 16 +mb1-pxn-cnt+))
      (emit (a64-str-w 17 16 +mb1-pxn-esr+))
      (emit (a64-str-x 18 16 +mb1-pxn-far+))
      (emit (a64-msr 3 0 4 0 1 30))     ; ELR_EL1 := X30
      (emit (a64-isb))
      (emit (a64-eret))
      (let ((unexpected *cursor*))
        (emit-at br-not-pxn (a64-b-ne (ash (- unexpected br-not-pxn) -2)))
        (emit (a64-ldr-w 21 16 +mb1-unexpected+))
        (emit (a64-add-w-imm 21 21 1))
        (emit (a64-str-w 21 16 +mb1-unexpected+))
        (emit (a64-str-w 17 16 +mb1-unexpected-e+))
        (emit (a64-b 0))))

    ;; Lower-EL Sync handler (+0x900): handles TBI0 L0 fault, WXN IAbort, and SVC #0x10
    (setq *cursor* low-handler)
    (emit-imm64 16 +el1-mb+)
    (emit (a64-mrs 3 0 5 2 0 17))       ; ESR_EL1
    (emit (a64-mrs 3 0 6 0 0 18))       ; FAR_EL1
    (emit (a64-mrs 3 0 4 0 1 19))       ; ELR_EL1

    ;; Case 1: TBI0=0 L0 Translation Fault (EC=0x24, DFSC=0x04)
    (let ((br-not-tbi (emit-cmp-esr-ne 17 +esr-tbi-l0+)))
      (emit (a64-ldr-w 21 16 +mb1-tbi-cnt+))
      (emit (a64-add-w-imm 21 21 1))
      (emit (a64-str-w 21 16 +mb1-tbi-cnt+))
      (emit (a64-str-w 17 16 +mb1-tbi-esr+))
      (emit (a64-str-x 18 16 +mb1-tbi-far+))
      (emit-imm64 21 +tcr-tbi0+)
      (emit (a64-msr 3 0 2 0 2 21))     ; TCR_EL1.TBI0 = 1
      (emit (a64-isb))
      (emit (a64-eret))                 ; retry LDR from tagged VA

      ;; Case 2: WXN=1 EL0 Instruction Abort (EC=0x20, IFSC=0x0F)
      (let ((wxn-pos *cursor*))
        (emit-at br-not-tbi (a64-b-ne (ash (- wxn-pos br-not-tbi) -2)))
        (let ((br-not-wxn (emit-cmp-esr-ne 17 +esr-wxn-el0+)))
          (emit (a64-ldr-w 21 16 +mb1-wxn-cnt+))
          (emit (a64-add-w-imm 21 21 1))
          (emit (a64-str-w 21 16 +mb1-wxn-cnt+))
          (emit (a64-str-w 17 16 +mb1-wxn-esr+))
          (emit (a64-str-x 18 16 +mb1-wxn-far+))
          (emit-imm64 21 +sctlr-base+)
          (emit (a64-msr 3 0 1 0 0 21)) ; SCTLR_EL1.WXN = 0
          (emit (a64-tlbi-vmalle1))
          (emit (a64-isb))
          (emit (a64-eret))             ; retry fetch at +wxn-page+

          ;; Case 3: SVC #0x10 -> run Part 3 (PXN=1 at EL1) and Part 4 (EPD0=1 AT S1E0R)
          (let ((svc-pos *cursor*))
            (emit-at br-not-wxn (a64-b-ne (ash (- svc-pos br-not-wxn) -2)))
            (let ((br-not-svc (emit-cmp-esr-ne 17 +esr-svc-10+)))
              (emit (a64-ldr-w 21 16 +mb1-svc-cnt+))
              (emit (a64-add-w-imm 21 21 1))
              (emit (a64-str-w 21 16 +mb1-svc-cnt+))
              (emit (a64-str-w 17 16 +mb1-svc-esr+))
              (emit (a64-str-x 19 16 +mb1-saved-elr+))

              ;; Part 3: EL1 BLR to PXN=1 page -> Current-EL Sync +0x200 (EC=0x21)
              (emit-imm64 2 +pxn-page+)
              (emit (a64-blr 2))
              (emit-imm64 16 +el1-mb+)
              (emit-imm64 21 1)
              (emit (a64-str-w 21 16 +mb1-after-pxn+))

              ;; Part 4: EPD1=1 + TLBI VMALLE1 + ISB -> AT S1E1R on TTBR1 VA faults (F=1, FST=0x04)
              (emit-imm64 2 +epd1-va+)
              (emit-imm64 21 +tcr-epd1+)
              (emit (a64-msr 3 0 2 0 2 21)) ; TCR_EL1.EPD1 = 1
              (emit (a64-tlbi-vmalle1))
              (emit (a64-isb))
              (emit (logior #xD5087800 2))  ; AT S1E1R, X2
              (emit (a64-isb))
              (emit (a64-mrs 3 0 7 4 0 3))  ; PAR_EL1
              (emit (a64-str-x 3 16 +mb1-par-epd1+))

              ;; Clear EPD1=0 + ISB -> AT S1E1R succeeds (F=0, PA=0x80240000)
              (emit-imm64 21 +tcr-tbi0+)
              (emit (a64-msr 3 0 2 0 2 21)) ; TCR_EL1.EPD1 = 0
              (emit (a64-isb))
              (emit (logior #xD5087800 2))  ; AT S1E1R, X2
              (emit (a64-isb))
              (emit (a64-mrs 3 0 7 4 0 3))  ; PAR_EL1
              (emit (a64-str-x 3 16 +mb1-par-epd0+))

              ;; Return to EL0t
              (emit (a64-ldr-x 19 16 +mb1-saved-elr+))
              (emit (a64-msr 3 0 4 0 1 19)) ; ELR_EL1
              (emit-imm64 21 0)
              (emit (a64-msr 3 0 4 0 0 21)) ; SPSR_EL1: EL0t
              (emit (a64-isb))
              (emit (a64-eret))

              ;; Unexpected Lower-EL fault
              (let ((unexpected *cursor*))
                (emit-at br-not-svc (a64-b-ne (ash (- unexpected br-not-svc) -2)))
                (emit (a64-ldr-w 21 16 +mb1-unexpected+))
                (emit (a64-add-w-imm 21 21 1))
                (emit (a64-str-w 21 16 +mb1-unexpected+))
                (emit (a64-str-w 17 16 +mb1-unexpected-e+))
                (emit (a64-b 0))))))))))

;; EL0t entry: run Parts 1 (TBI0), 2 (WXN), and invoke SVC #0x10 for Parts 3-4
(defun emit-el0-entry ()
  (setq *cursor* +el0-entry+)
  (emit-imm64 10 +el0-mb+)

  ;; Part 1: Tagged pointer load (traps TBI0=0 L0 fault, retries with TBI0=1)
  (emit-imm64 1 +tbi-tagged+)
  (emit (a64-ldr-w 0 1 0))
  (emit (a64-str-w 0 10 +mb0-tbi-val+))

  ;; Part 2: BLR to writable page (traps WXN=1 EC=0x20, retries with WXN=0)
  (emit-imm64 2 +wxn-page+)
  (emit (a64-blr 2))
  (emit (a64-str-w 0 10 +mb0-wxn-val+))

  ;; Parts 3 & 4: Enter EL1h via SVC #0x10 for PXN and EPD0 tests
  (emit (a64-svc #x10))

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
  (dotimes (i 28)
    (emit-at (+ +el1-mb+ (* i 4)) 0)
    (emit-at (+ +el0-mb+ (* i 4)) 0))
  ;; Seed target word at PA backing VA 0x00400000
  (emit-at +tbi-pa+ +tbi-want+)

  (build-page-tables)
  (emit-helper-pages)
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

  (check "Part 1 TBI0=0 L0 fault EC=0x24 DFSC=0x04 and TBI0=1 tagged load"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-tbi-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-tbi-esr+))
               (r64-dma (+ +el1-mb+ +mb1-tbi-far+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-tbi-val+)))
         (list 1 +esr-tbi-l0+ +tbi-tagged+ +tbi-want+))
  (check "Part 2 SCTLR_EL1.WXN=1 trap EC=0x20 IFSC=0x0F and WXN=0 exec"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-wxn-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-wxn-esr+))
               (r64-dma (+ +el1-mb+ +mb1-wxn-far+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-wxn-val+)))
         (list 1 +esr-wxn-el0+ +wxn-page+ +wxn-want+))
  (check "Part 3 PXN=1 EL1 trap EC=0x21 IFSC=0x0F and X30 recovery"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-svc-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-svc-esr+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-pxn-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-pxn-esr+))
               (r64-dma (+ +el1-mb+ +mb1-pxn-far+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-after-pxn+)))
         (list 1 +esr-svc-10+ 1 +esr-pxn-el1+ +pxn-page+ 1))
  (let ((par1 (r64-dma (+ +el1-mb+ +mb1-par-epd1+)))
        (par0 (r64-dma (+ +el1-mb+ +mb1-par-epd0+))))
    (check "Part 4 TCR_EL1.EPD0=1 AT S1E0R fault F=1 FST=0x04 and EPD0=0 ok"
           (list par1 (logand par0 1) (logand par0 #xFFFFFFFFF000))
           (list +par-epd1-l0+ 0 +tbi-pa+)))
  (check "Zero unexpected faults, done, unmapped == 0"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-unexpected+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-unexpected-e+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-done+))
               *soc-unmapped*)
         (list 0 0 +done-val+ 0))
  (format t "nx_ccplex_horizon_pxn_wxn_tbi_epd: all passed~%"))

(run-test)
