;;;; ccplex_el0_sctlr_cntkctl_traps.lisp - Slice 112 AArch64 EL0 trap controls
;;;; Live NS EL1h -> EL0t exercising SCTLR_EL1.UMA (MSR DAIFSet/Clr + MRS DAIF),
;;;; SCTLR_EL1.UCT (MRS CTR_EL0), SCTLR_EL1.DZE (DC ZVA + DCZID_EL0.DZP),
;;;; SCTLR_EL1.UCI (DC CVAC + IC IVAU), and CNTKCTL_EL1.EL0VCTEN / EL0PCTEN
;;;; (MRS CNTFRQ_EL0 / CNTVCT_EL0 / CNTPCT_EL0) with EC=0x18 ISS checks and
;;;; clean ERET retry recovery after EL1h enables each control bit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-el0-sctlr-cntkctl-traps
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-el0-sctlr-cntkctl-traps)

;; SoC MMIO physical bases
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)

;; Identity-mapped physical DRAM layout
;; L2[0] (0x80000000..0x801FFFFF): EL1 RWX, EL0 no access
(defconstant +el1-entry+  #x80010000)
(defconstant +vbar-pa+    #x80014000)
(defconstant +sp3+        #x80018000)
(defconstant +sp1+        #x8001A000)
(defconstant +el1-mb+     #x80020000)
(defconstant +pt-l1+      #x80040000)
(defconstant +pt-l2+      #x80041000)

;; L2[1] (0x80200000..0x803FFFFF): EL0 RWX, EL1 RW (non-exec)
(defconstant +el0-entry+  #x80200000)
(defconstant +sp0+        #x80210000)
(defconstant +el0-mb+     #x80220000)
(defconstant +zva-buf+    #x80230000)

;; Page-table descriptors (T0SZ=25, TG0=4K, L1 starts at 30-bit stride)
(defconstant +tcr-val+      #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=0, TG1=2, IPS=0
(defconstant +pte-table+    #x3)
(defconstant +pte-el1-rwx+  #x80000701) ; 2MiB block, AP[2:1]=00 (EL1 RW), AF=1, SH=3, Attr=0
(defconstant +pte-el0-rwx+  #x80200741) ; 2MiB block, AP[2:1]=01 (EL0 RW), AF=1, SH=3, Attr=0

;; SCTLR_EL1 initial: M(0) | C(2) | I(12), with UMA(9)=0, DZE(14)=0, UCT(15)=0, UCI(26)=0
(defconstant +sctlr-base+ #x1005)
(defconstant +bit-uma+    (ash 1 9))
(defconstant +bit-dze+    (ash 1 14))
(defconstant +bit-uct+    (ash 1 15))
(defconstant +bit-uci+    (ash 1 26))

;; Expected model constants (Cortex-A57 model in src/isa/arm/a64/model/a57.lisp)
(defconstant +a57-ctr+       #x8444C004)
(defconstant +dczid-dzp-set+ #x14) ; DZP=1 when EL0 and SCTLR_EL1.DZE=0
(defconstant +dczid-dzp-clr+ #x04) ; DZP=0 when SCTLR_EL1.DZE=1
(defconstant +daif-i-mask+   #x80) ; PSTATE.I bit after MSR DAIFSet, #2
(defconstant +sentinel+      #xDEADBEEF)
(defconstant +done-val+      #xC0112D0E)

;; Expected ESR_EL1 values (EC=0x18 << 26 | IL=1 << 25 = #x62000000)
(defconstant +esr-daifset+ (logior #x62000000 (ash 0 20) (ash 6 17) (ash 3 14) (ash 4 10) (ash 31 5) (ash 2 1) 0))
(defconstant +esr-ctr+     (logior #x62000000 (ash 3 20) (ash 1 17) (ash 3 14) (ash 0 10) (ash 2 5)  (ash 0 1) 1))
(defconstant +esr-dczva+   (logior #x62000000 (ash 1 20) (ash 1 17) (ash 3 14) (ash 7 10) (ash 11 5) (ash 4 1) 0))
(defconstant +esr-dccvac+  (logior #x62000000 (ash 1 20) (ash 1 17) (ash 3 14) (ash 7 10) (ash 11 5) (ash 10 1) 0))
(defconstant +esr-cntfrq+  (logior #x62000000 (ash 3 20) (ash 0 17) (ash 3 14) (ash 14 10) (ash 5 5) (ash 0 1) 1))
(defconstant +esr-cntpct+  (logior #x62000000 (ash 3 20) (ash 1 17) (ash 3 14) (ash 14 10) (ash 7 5) (ash 0 1) 1))

;; EL1 mailbox layout (+el1-mb+)
(defconstant +mb1-fault-cnt+ #x00)
(defconstant +mb1-slots+     #x10) ; 6 x 4-byte ESR_EL1 words

;; EL0 mailbox layout (+el0-mb+)
(defconstant +mb0-daif+    #x00)
(defconstant +mb0-ctr+     #x04)
(defconstant +mb0-dczid0+  #x08)
(defconstant +mb0-dczid1+  #x0C)
(defconstant +mb0-cntfrq+  #x10)
(defconstant +mb0-done+    #x14)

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
(defun a64-b (off-words)         (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-cmp-w-imm (rn imm)    (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b-ne (off-words)      (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm) (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)      (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)         (logior #x91000000 (ash rn 5) 31))
(defun a64-ldr-w (rt rn off)     (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)     (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w-reg-lsl2 (rt rn rm) (logior #xB8207800 (ash rm 16) (ash rn 5) rt))
(defun a64-movz (rd imm16 hw)    (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)    (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-sys (op1 crn crm op2 rt)
  (logior #xD5080000 (ash (logand op1 7) 16) (ash (logand crn 15) 12)
          (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr-daifset (imm4) (logior #xD50340DF (ash (logand imm4 15) 8)))
(defun a64-msr-daifclr (imm4) (logior #xD50340FF (ash (logand imm4 15) 8)))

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
    (w64-dma (+ +pt-l2+ (* i 8)) 0))
  ;; L1[2] -> 0x80000000..0xBFFFFFFF
  (w64-dma (+ +pt-l1+ (* 2 8)) (logior +pt-l2+ +pte-table+))
  (w64-dma (+ +pt-l2+ (* 0 8)) +pte-el1-rwx+)
  (w64-dma (+ +pt-l2+ (* 1 8)) +pte-el0-rwx+))

;; Secure EL3 stub at TZRAM: configure HCR_EL2.RW=1, SCR_EL3, drop to NS EL1h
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

;; EL1h setup: install VBAR_EL1, Stage-1 MMU, CNTKCTL_EL1=0, drop to EL0t
(defun emit-el1-entry ()
  (setq *cursor* +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +vbar-pa+)
  (emit (a64-msr 3 0 12 0 0 0))         ; VBAR_EL1
  (emit-imm64 0 #xFF)
  (emit (a64-msr 3 0 10 2 0 0))         ; MAIR_EL1: Attr0 = Normal WB
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 0))          ; TCR_EL1
  (emit-imm64 0 +pt-l1+)
  (emit (a64-msr 3 0 2 0 0 0))          ; TTBR0_EL1
  (emit (a64-msr 3 0 2 0 1 0))          ; TTBR1_EL1
  (emit-imm64 0 0)
  (emit (a64-msr 3 0 14 1 0 0))         ; CNTKCTL_EL1 = 0 (all EL0 timer traps active)
  (emit (a64-isb))
  (emit-imm64 0 +sctlr-base+)
  (emit (a64-msr 3 0 1 0 0 0))          ; SCTLR_EL1: M|C|I, UMA/DZE/UCT/UCI = 0
  (emit (a64-isb))
  (emit-imm64 0 +sp0+)
  (emit (a64-msr 3 0 4 1 0 0))          ; SP_EL0
  (emit-imm64 0 0)
  (emit (a64-msr 3 0 4 0 0 0))          ; SPSR_EL1: EL0t, DAIF unmasked
  (emit-imm64 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

(defun emit-set-sctlr-bit (slot bit-mask)
  (emit (a64-cmp-w-imm 17 slot))
  (let ((br-pos *cursor*))
    (emit 0)
    (emit (a64-mrs 3 0 1 0 0 19))       ; x19 = SCTLR_EL1
    (emit-imm64 20 bit-mask)
    (emit (a64-orr-x 19 19 20))
    (emit (a64-msr 3 0 1 0 0 19))
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br-pos (a64-b-ne (ash (- *cursor* br-pos) -2)))))

;; VBAR_EL1: sync from lower EL (AArch64) at +0x400 branches to handler at +0x800
;; Handler uses x16..x20 only (never clobbering EL0 regs x0..x15).
(defun emit-vbar-el1 ()
  (emit-at (+ +vbar-pa+ #x400) (a64-b (ash #x400 -2)))
  (setq *cursor* (+ +vbar-pa+ #x800))
  (emit-imm64 16 +el1-mb+)              ; x16 = +el1-mb+
  (emit (a64-ldr-w 17 16 +mb1-fault-cnt+)) ; w17 = slot (0..5)
  (emit (a64-mrs 3 0 5 2 0 18))         ; x18 = ESR_EL1
  (emit-imm64 19 (+ +el1-mb+ +mb1-slots+))
  (emit (a64-str-w-reg-lsl2 18 19 17))  ; mb1.slots[slot] = w18
  (emit (a64-add-w-imm 19 17 1))
  (emit (a64-str-w 19 16 +mb1-fault-cnt+)) ; fault_cnt = slot + 1
  ;; Dispatch enable bit by slot (0..5), then ISB + ERET to retry trapped EL0 insn
  (emit-set-sctlr-bit 0 +bit-uma+)
  (emit-set-sctlr-bit 1 +bit-uct+)
  (emit-set-sctlr-bit 2 +bit-dze+)
  (emit-set-sctlr-bit 3 +bit-uci+)
  ;; Slot 4: CNTKCTL_EL1.EL0VCTEN (bit 1) = 1
  (emit (a64-cmp-w-imm 17 4))
  (let ((br-pos *cursor*))
    (emit 0)
    (emit (a64-mrs 3 0 14 1 0 19))
    (emit-imm64 20 2)
    (emit (a64-orr-x 19 19 20))
    (emit (a64-msr 3 0 14 1 0 19))
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br-pos (a64-b-ne (ash (- *cursor* br-pos) -2))))
  ;; Slot 5: CNTKCTL_EL1.EL0PCTEN (bit 0) = 1
  (emit (a64-mrs 3 0 14 1 0 19))
  (emit-imm64 20 1)
  (emit (a64-orr-x 19 19 20))
  (emit (a64-msr 3 0 14 1 0 19))
  (emit (a64-isb))
  (emit (a64-eret)))

;; EL0t test sequence at +el0-entry+
(defun emit-el0-tests ()
  (setq *cursor* +el0-entry+)
  (emit-imm64 10 +el0-mb+)              ; x10 = EL0 mailbox
  (emit-imm64 11 +zva-buf+)             ; x11 = 64B cache/ZVA target buffer
  ;; 1. UMA=0 traps MSR DAIFSet, #2 (slot 0); retry succeeds, MRS DAIF sees I=1, DAIFClr clears it
  (emit (a64-msr-daifset 2))
  (emit (a64-mrs 3 3 4 2 1 1))          ; x1 = DAIF
  (emit (a64-msr-daifclr 2))
  ;; 2. UCT=0 traps MRS CTR_EL0 (slot 1); retry returns A57 CTR_EL0
  (emit (a64-mrs 3 3 0 0 1 2))          ; x2 = CTR_EL0
  ;; 3. DZE=0: DCZID_EL0.DZP=1; DC ZVA traps (slot 2); retry zeroes 64B; DZP=0
  (emit (a64-mrs 3 3 0 0 7 3))          ; x3 = DCZID_EL0 (before DZE=1)
  (emit (a64-sys 3 7 4 1 11))           ; DC ZVA, x11
  (emit (a64-mrs 3 3 0 0 7 4))          ; x4 = DCZID_EL0 (after DZE=1)
  ;; 4. UCI=0 traps DC CVAC (slot 3); retry succeeds; IC IVAU succeeds without trapping
  (emit (a64-sys 3 7 10 1 11))          ; DC CVAC, x11
  (emit (a64-sys 3 7 5 1 11))           ; IC IVAU, x11
  ;; 5. CNTKCTL_EL1=0 traps CNTFRQ_EL0 (slot 4 -> EL0VCTEN=1); CNTVCT_EL0 runs without trapping
  (emit (a64-mrs 3 3 14 0 0 5))         ; x5 = CNTFRQ_EL0
  (emit (a64-mrs 3 3 14 0 2 6))         ; x6 = CNTVCT_EL0 (no trap)
  ;; 6. EL0PCTEN=0 traps CNTPCT_EL0 (slot 5 -> EL0PCTEN=1); retry succeeds
  (emit (a64-mrs 3 3 14 0 1 7))         ; x7 = CNTPCT_EL0
  ;; Record results and signal completion
  (emit (a64-str-w 1 10 +mb0-daif+))
  (emit (a64-str-w 2 10 +mb0-ctr+))
  (emit (a64-str-w 3 10 +mb0-dczid0+))
  (emit (a64-str-w 4 10 +mb0-dczid1+))
  (emit (a64-str-w 5 10 +mb0-cntfrq+))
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
  (dotimes (i 16)
    (emit-at (+ +el1-mb+ (* i 4)) 0)
    (emit-at (+ +el0-mb+ (* i 4)) 0))
  ;; Seed 64-byte DC ZVA buffer with sentinel
  (dotimes (i 16)
    (emit-at (+ +zva-buf+ (* i 4)) +sentinel+))
  (build-page-tables)
  (emit-el3-stub)
  (emit-el1-entry)
  (emit-vbar-el1)
  (emit-el0-tests)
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

  (check "SCTLR_EL1.UMA trap on DAIFSet + MRS DAIF after retry"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 0))
               (dev-dma-read32 (+ +el0-mb+ +mb0-daif+)))
         (list +esr-daifset+ +daif-i-mask+))
  (check "SCTLR_EL1.UCT trap on MRS CTR_EL0 + retry value"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 4))
               (dev-dma-read32 (+ +el0-mb+ +mb0-ctr+)))
         (list +esr-ctr+ +a57-ctr+))
  (check "SCTLR_EL1.DZE trap on DC ZVA + DCZID_EL0.DZP + 64B zeroed"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 8))
               (dev-dma-read32 (+ +el0-mb+ +mb0-dczid0+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-dczid1+))
               (dev-dma-read32 +zva-buf+)
               (dev-dma-read32 (+ +zva-buf+ 60)))
         (list +esr-dczva+ +dczid-dzp-set+ +dczid-dzp-clr+ 0 0))
  (check "SCTLR_EL1.UCI trap on DC CVAC + IC IVAU allowed after retry"
         (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 12))
         +esr-dccvac+)
  (check "CNTKCTL_EL1 EL0 traps on CNTFRQ_EL0/CNTPCT_EL0 + CNTVCT_EL0 ok"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 16))
               (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 20))
               (> (dev-dma-read32 (+ +el0-mb+ +mb0-cntfrq+)) 0))
         (list +esr-cntfrq+ +esr-cntpct+ t))
  (check "EL0 trap count, done, unmapped == 0"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-fault-cnt+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-done+))
               *soc-unmapped*)
         (list 6 +done-val+ 0))
  (format t "nx_ccplex_el0_sctlr_cntkctl_traps: all passed~%"))

(run-test)
