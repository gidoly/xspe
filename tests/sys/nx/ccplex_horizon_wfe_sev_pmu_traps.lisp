;;;; ccplex_horizon_wfe_sev_pmu_traps.lisp - Slice 199: Horizon OS
;;;;   Dual-Core SMP WFE/SEV Cross-Core Event Wakeup +
;;;;   PMUSERENR_EL0 EL0 PMU Trap (EC=0x18) +
;;;;   SCTLR_EL1.nTWE/nTWI EL0 WFE/WFI Traps (EC=0x01).
;;;; Live Core 0 & Core 1 Secure EL3 -> NS EL1h (4 KiB split MMU, TTBR0_EL1
;;;; ASID=1, tiny VBAR_EL1 1-insn vector stubs with full handler at +0x800)
;;;; -> EL0t:
;;;;   Part 1 (PMUSERENR_EL0 EL0 PMU trap EC=0x18): Core 0 EL0t reads
;;;;     PMCCNTR_EL0 with PMUSERENR_EL0 = 0 -> traps EC=0x18; EL1h enables
;;;;     PMUSERENR_EL0.EN=1, PMCR_EL0.E=1, PMCNTENSET_EL0=0x80000000, retries
;;;;     -> EL0t reads two strictly increasing PMCCNTR_EL0 values.
;;;;   Part 2 (SCTLR_EL1.nTWI=0 & nTWE=0 EL0 WFI/WFE traps EC=0x01): Core 0
;;;;     EL0t executes WFI -> traps EC=0x01 (TI=0, ESR=0x07E00000); EL1h
;;;;     advances ELR_EL1 += 4. Then Core 0 EL0t executes WFE with nTWE=0 ->
;;;;     traps EC=0x01 (TI=1, ESR=0x07E00001); EL1h sets nTWE=1 and advances
;;;;     ELR_EL1 += 4.
;;;;   Part 3 (Dual-Core SMP WFE/SEV wakeup): Core 1 (with nTWE=1) signals
;;;;     ready and waits in WFE loop on +mb0-mail-flag+; Core 0 stores
;;;;     0xCAFE0199 + DMB ISH + sets +mb0-mail-flag+ = 1 + DSB ISH + SEV ->
;;;;     Core 1 wakes from WFE, reads 0xCAFE0199, and writes ack 0xBEEF0199.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-ccplex-horizon-wfe-sev-pmu-traps
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-horizon-wfe-sev-pmu-traps)

;; SoC MMIO physical bases
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram-c0+ #x7C010000)
(defconstant +tzram-c1+ #x7C010400)

;; Identity-mapped 4 KiB split MMU DRAM layout (ASID=1)
;; L2[0] -> L3 EL1 table (0x80000000..0x801FFFFF): EL1 RWX, EL0 no access
(defconstant +el1-c0-entry+ #x80010000)
(defconstant +el1-c1-entry+ #x80010400)
(defconstant +vbar-el1-pa+  #x80014000)
(defconstant +sp3-c0+       #x80018000)
(defconstant +sp3-c1+       #x80018800)
(defconstant +sp1-c0+       #x8001A000)
(defconstant +sp1-c1+       #x8001A800)
(defconstant +el1-mb+       #x80020000)
(defconstant +pt-l1+        #x80040000)
(defconstant +pt-l2+        #x80041000)
(defconstant +pt-l3-el1+    #x80042000)
(defconstant +pt-l3-el0+    #x80043000)

;; L2[1] -> L3 EL0 table (0x80200000..0x803FFFFF): EL0 RWX, EL1 RW (non-exec)
(defconstant +el0-c0-entry+ #x80200000)
(defconstant +el0-c1-entry+ #x80201000)
(defconstant +sp0-c0+       #x80210000)
(defconstant +sp0-c1+       #x80211000)
(defconstant +el0-mb+       #x80224000)

;; Page-table descriptors (T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, IPS=0)
(defconstant +tcr-val+      #x0000000080190019)
(defconstant +pte-table+    #x3)
(defconstant +pte-el1-attr+ #x703)
(defconstant +pte-el0-attr+ #x743)
(defconstant +asid-1+       1)

;; SCTLR_EL1 values
(defconstant +sctlr-base+   #x01005) ; M(0) | C(2) | I(12)  (nTWI=0, nTWE=0)
(defconstant +sctlr-ntwe+   #x41005) ; M(0) | C(2) | I(12) | nTWE(18)

;; Expected ESR_EL1 values (IL=1 << 25)
;; MRS X0, PMCCNTR_EL0: op0=3(o0=1), op1=3, CRn=9, CRm=13, op2=0, Rt=0, read=1
(defconstant +esr-pmccntr+  #x6230E41B) ; EC=0x18, ISS=0x30E41B
(defconstant +esr-wfi+      #x07E00000) ; EC=0x01, CV=1, COND=0xE, TI=0
(defconstant +esr-wfe+      #x07E00001) ; EC=0x01, CV=1, COND=0xE, TI=1

;; Test payload / completion constants
(defconstant +mail-payload+ #xCAFE0199)
(defconstant +mail-ack+     #xBEEF0199)
(defconstant +done-c0+      #xC0199D0E)
(defconstant +done-c1+      #xC1199D0E)

;; EL1 mailbox layout (+el1-mb+)
(defconstant +mb1-unexpected+   #x00)
(defconstant +mb1-unexpected-e+ #x04)
(defconstant +mb1-pmu-cnt+      #x08)
(defconstant +mb1-pmu-esr+      #x0C)
(defconstant +mb1-wfi-cnt+      #x10)
(defconstant +mb1-wfi-esr+      #x14)
(defconstant +mb1-wfe-cnt+      #x18)
(defconstant +mb1-wfe-esr+      #x1C)

;; EL0 mailbox layout (+el0-mb+)
(defconstant +mb0-pmu-t1+       #x00) ; u64
(defconstant +mb0-pmu-t2+       #x08) ; u64
(defconstant +mb0-after-wfi+    #x10)
(defconstant +mb0-after-wfe+    #x14)
(defconstant +mb0-c1-ready+     #x18)
(defconstant +mb0-mail-data+    #x1C)
(defconstant +mb0-mail-flag+    #x20)
(defconstant +mb0-c1-got+       #x24)
(defconstant +mb0-c1-ack+       #x28)
(defconstant +mb0-done-c0+      #x2C)
(defconstant +mb0-done-c1+      #x30)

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

(defun a64-nop ()                #xD503201F)
(defun a64-wfe ()                #xD503205F)
(defun a64-wfi ()                #xD503207F)
(defun a64-sev ()                #xD503209F)
(defun a64-dmb-ish ()            #xD5033BBF)
(defun a64-dsb-ish ()            #xD5033B9F)
(defun a64-dsb-sy ()             #xD5033F9F)
(defun a64-isb ()                #xD5033FDF)
(defun a64-eret ()               #xD69F03E0)
(defun a64-b (off-words)         (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)      (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbz-w (rt off-words)  (logior #x34000000 (ash (logand off-words #x7FFFF) 5) rt))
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
(defun emit-el3-stub (addr sp3 el1-entry)
  (setq *cursor* addr)
  (emit-imm64 0 sp3)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 19200000)                ; CNTFRQ_EL0 = 19.2 MHz
  (emit (a64-msr 3 3 14 0 0 0))
  (emit-imm64 0 #x80000000)             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 0))
  (emit-imm64 0 #x501)                  ; SCR_EL3: NS=1 | SMD=1 | RW=1
  (emit (a64-msr 3 6 1 1 0 0))
  (emit-imm64 0 #x3C5)                  ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-imm64 0 el1-entry)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; NS EL1h entry: set up 4 KiB split MMU (ASID=1), VBAR_EL1, SCTLR_EL1, drop to EL0t
(defun emit-el1-entry (addr sp1 sctlr-val sp0 el0-entry)
  (setq *cursor* addr)
  (emit-imm64 0 sp1)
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
  (emit-imm64 0 sctlr-val)
  (emit (a64-msr 3 0 1 0 0 0))          ; SCTLR_EL1
  (emit (a64-isb))
  (emit-imm64 0 sp0)
  (emit (a64-msr 3 0 4 1 0 0))          ; SP_EL0
  (emit-imm64 0 0)                      ; SPSR_EL1: EL0t
  (emit (a64-msr 3 0 4 0 0 0))
  (emit-imm64 0 el0-entry)
  (emit (a64-msr 3 0 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; VBAR_EL1: tiny 1-insn branch stubs with full handler at +0x800
(defun emit-vbar-el1 ()
  (let ((handler (+ +vbar-el1-pa+ #x800))
        (unexpected (+ +vbar-el1-pa+ #x980)))
    ;; Default every vector slot to unexpected
    (dolist (off '(#x000 #x080 #x100 #x180
                   #x200 #x280 #x300 #x380
                   #x480 #x500 #x580
                   #x600 #x680 #x700 #x780))
      (emit-at (+ +vbar-el1-pa+ off)
               (a64-b (ash (- unexpected (+ +vbar-el1-pa+ off)) -2))))
    ;; Lower-EL AArch64 synchronous stub at +0x400
    (emit-at (+ +vbar-el1-pa+ #x400)
             (a64-b (ash (- handler (+ +vbar-el1-pa+ #x400)) -2)))

    ;; Full synchronous trap handler at +0x800
    ;; X1 = ESR_EL1, X16 = +el1-mb+
    (setq *cursor* handler)
    (emit (a64-mrs 3 0 5 2 0 1))        ; MRS X1, ESR_EL1
    (emit-imm64 16 +el1-mb+)

    ;; Case 1: PMCCNTR_EL0 EL0 trap (EC=0x18, ESR=0x6230E41B)
    (let ((br1 (emit-cmp-esr-ne 1 +esr-pmccntr+)))
      (emit (a64-ldr-w 2 16 +mb1-pmu-cnt+))
      (emit (a64-add-w-imm 2 2 1))
      (emit (a64-str-w 2 16 +mb1-pmu-cnt+))
      (emit (a64-str-w 1 16 +mb1-pmu-esr+))
      (emit-imm64 3 1)                  ; PMUSERENR_EL0.EN = 1
      (emit (a64-msr 3 3 9 14 0 3))
      (emit-imm64 3 1)                  ; PMCR_EL0.E = 1
      (emit (a64-msr 3 3 9 12 0 3))
      (emit-imm64 3 #x80000000)         ; PMCNTENSET_EL0 bit 31 = 1
      (emit (a64-msr 3 3 9 12 1 3))
      (emit (a64-isb))
      (emit (a64-eret))                 ; retry MRS X0, PMCCNTR_EL0
      (patch-b-ne br1 *cursor*))

    ;; Case 2: WFI EL0 trap (EC=0x01, TI=0, ESR=0x07E00000)
    (let ((br2 (emit-cmp-esr-ne 1 +esr-wfi+)))
      (emit (a64-ldr-w 2 16 +mb1-wfi-cnt+))
      (emit (a64-add-w-imm 2 2 1))
      (emit (a64-str-w 2 16 +mb1-wfi-cnt+))
      (emit (a64-str-w 1 16 +mb1-wfi-esr+))
      (emit (a64-mrs 3 0 4 0 1 2))      ; ELR_EL1 += 4
      (emit (a64-add-x-imm 2 2 4))
      (emit (a64-msr 3 0 4 0 1 2))
      (emit (a64-isb))
      (emit (a64-eret))
      (patch-b-ne br2 *cursor*))

    ;; Case 3: WFE EL0 trap (EC=0x01, TI=1, ESR=0x07E00001)
    (let ((br3 (emit-cmp-esr-ne 1 +esr-wfe+)))
      (emit (a64-ldr-w 2 16 +mb1-wfe-cnt+))
      (emit (a64-add-w-imm 2 2 1))
      (emit (a64-str-w 2 16 +mb1-wfe-cnt+))
      (emit (a64-str-w 1 16 +mb1-wfe-esr+))
      (emit-imm64 3 +sctlr-ntwe+)       ; set SCTLR_EL1.nTWE = 1
      (emit (a64-msr 3 0 1 0 0 3))
      (emit (a64-mrs 3 0 4 0 1 2))      ; ELR_EL1 += 4
      (emit (a64-add-x-imm 2 2 4))
      (emit (a64-msr 3 0 4 0 1 2))
      (emit (a64-isb))
      (emit (a64-eret))
      (patch-b-ne br3 *cursor*))

    ;; Fallthrough to unexpected
    (patch-b *cursor* unexpected)

    ;; Unexpected fault handler at +0x980
    (setq *cursor* unexpected)
    (emit-imm64 16 +el1-mb+)
    (emit (a64-ldr-w 2 16 +mb1-unexpected+))
    (emit (a64-add-w-imm 2 2 1))
    (emit (a64-str-w 2 16 +mb1-unexpected+))
    (emit (a64-mrs 3 0 5 2 0 1))
    (emit (a64-str-w 1 16 +mb1-unexpected-e+))
    (emit (a64-dsb-sy))
    (emit (a64-b 0))))

;; Core 0 EL0t: Part 1 (PMU trap + live reads), Part 2 (WFI/WFE traps), Part 3 (SEV wakeup)
(defun emit-el0-c0 ()
  (setq *cursor* +el0-c0-entry+)
  (emit-imm64 10 +el0-mb+)

  ;; Part 1: MRS X0, PMCCNTR_EL0 -> traps EC=0x18 first time, retries & succeeds
  (emit (a64-mrs 3 3 9 13 0 0))
  (emit (a64-str-x 0 10 +mb0-pmu-t1+))
  (dotimes (i 6)
    (declare (ignore i))
    (emit (a64-nop)))
  (emit (a64-mrs 3 3 9 13 0 1))
  (emit (a64-str-x 1 10 +mb0-pmu-t2+))

  ;; Part 2: WFI trap (EC=0x01, TI=0), then WFE trap (EC=0x01, TI=1)
  (emit (a64-wfi))
  (emit-imm64 4 1)
  (emit (a64-str-w 4 10 +mb0-after-wfi+))
  (emit (a64-wfe))                      ; consume event register set by ERET from WFI
  (emit (a64-wfe))                      ; event=0 -> traps EC=0x01 (TI=1) with nTWE=0
  (emit-imm64 4 1)
  (emit (a64-str-w 4 10 +mb0-after-wfe+))

  ;; Part 3: Wait for Core 1 ready, send payload + DMB ISH + flag + DSB ISH + SEV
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

;; Core 1 EL0t: signal ready, sleep in WFE loop until mail-flag==1, ack payload
(defun emit-el0-c1 ()
  (setq *cursor* +el0-c1-entry+)
  (emit-imm64 10 +el0-mb+)

  ;; Signal ready
  (emit-imm64 4 1)
  (emit (a64-str-w 4 10 +mb0-c1-ready+))
  (emit (a64-dsb-ish))

  ;; WFE wait loop
  (let ((loop-pc *cursor*))
    (emit (a64-wfe))
    (emit (a64-ldr-w 4 10 +mb0-mail-flag+))
    (emit (a64-cbz-w 4 (ash (- loop-pc *cursor*) -2))))

  ;; Read payload and write ack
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
  (w32-mmio #x700F0000 1)
  (dotimes (i 24)
    (emit-at (+ +el1-mb+ (* i 4)) 0)
    (emit-at (+ +el0-mb+ (* i 4)) 0))

  (build-page-tables)
  (emit-el3-stub +tzram-c0+ +sp3-c0+ +el1-c0-entry+)
  (emit-el3-stub +tzram-c1+ +sp3-c1+ +el1-c1-entry+)
  (emit-el1-entry +el1-c0-entry+ +sp1-c0+ +sctlr-base+ +sp0-c0+ +el0-c0-entry+)
  (emit-el1-entry +el1-c1-entry+ +sp1-c1+ +sctlr-ntwe+ +sp0-c1+ +el0-c1-entry+)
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

  (let ((steps 0))
    (loop while (and (< steps 6000)
                     (or (/= (dev-dma-read32 (+ +el0-mb+ +mb0-done-c0+)) +done-c0+)
                         (/= (dev-dma-read32 (+ +el0-mb+ +mb0-done-c1+)) +done-c1+)))
          do (ccplex-step)
             (incf steps)))

  (let ((t1 (r64-dma (+ +el0-mb+ +mb0-pmu-t1+)))
        (t2 (r64-dma (+ +el0-mb+ +mb0-pmu-t2+))))
    (check "Part 1 PMUSERENR_EL0 trap EC=0x18 and live PMCCNTR_EL0"
           (list (dev-dma-read32 (+ +el1-mb+ +mb1-pmu-cnt+))
                 (dev-dma-read32 (+ +el1-mb+ +mb1-pmu-esr+))
                 (and (> t1 0) (> t2 t1)))
           (list 1 +esr-pmccntr+ t)))

  (check "Part 2 SCTLR_EL1.nTWI=0 WFI & nTWE=0 WFE traps EC=0x01"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-wfi-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-wfi-esr+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-after-wfi+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-wfe-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-wfe-esr+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-after-wfe+)))
         (list 1 +esr-wfi+ 1 1 +esr-wfe+ 1))

  (check "Part 3 Dual-core SMP WFE/SEV wakeup and payload ack"
         (list (dev-dma-read32 (+ +el0-mb+ +mb0-c1-ready+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-c1-got+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-c1-ack+)))
         (list 1 +mail-payload+ +mail-ack+))

  (check "Zero unexpected faults, both cores done, unmapped == 0"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-unexpected+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-unexpected-e+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-done-c0+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-done-c1+))
               *soc-unmapped*)
         (list 0 0 +done-c0+ +done-c1+ 0))

  (format t "nx_ccplex_horizon_wfe_sev_pmu_traps: all passed~%"))

(run-test)
