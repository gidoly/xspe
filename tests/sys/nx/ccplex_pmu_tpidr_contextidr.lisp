;;;; ccplex_pmu_tpidr_contextidr.lisp - Slice 114 AArch64 PMU & TPIDR/CONTEXTIDR
;;;; Live NS EL1h -> EL0t exercising:
;;;;   1. PMCR_EL0 reset value (#x41013000), RO/WO mask (#x79 RW, P/C WO RAZ),
;;;;      and C (bit 2) cycle-counter reset of PMCCNTR_EL0.
;;;;   2. PMCNTENSET_EL0[31] / PMCNTENCLR_EL0[31] gating PMCCNTR_EL0 advancement.
;;;;   3. PMUSERENR_EL0=0 traps EL0 PMCCNTR_EL0 read (EC=0x18); CR=1 (bit 2) allows
;;;;      EL0 PMCCNTR_EL0 read while PMCR_EL0 still traps (EC=0x18); EN=1 (bit 0)
;;;;      allows EL0 PMCR_EL0 and advancing PMCCNTR_EL0 reads.
;;;;   4. TPIDRRO_EL0 readable at EL0, write UNDEFINED (EC=0x00, value preserved);
;;;;      PMUSERENR_EL0 write UNDEFINED at EL0; TPIDR_EL0 read/write at EL0;
;;;;      TPIDR_EL1 and CONTEXTIDR_EL1 isolated (UNDEFINED at EL0, preserved).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-pmu-tpidr-contextidr
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-pmu-tpidr-contextidr)

;; SoC MMIO physical bases
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)

;; Identity-mapped physical DRAM layout
(defconstant +el1-entry+ #x80010000)
(defconstant +vbar-pa+   #x80014000)
(defconstant +sp3+       #x80018000)
(defconstant +sp1+       #x8001A000)
(defconstant +el1-mb+    #x80020000)
(defconstant +pt-l1+     #x80040000)
(defconstant +pt-l2+     #x80041000)
(defconstant +el0-entry+ #x80200000)
(defconstant +sp0+       #x80210000)
(defconstant +el0-mb+    #x80220000)

;; Page-table descriptors (T0SZ=25, TG0=4K)
(defconstant +tcr-val+     #x0000000080190019)
(defconstant +pte-table+   #x3)
(defconstant +pte-el1-rwx+ #x80000701)
(defconstant +pte-el0-rwx+ #x80200741)

;; SCTLR_EL1: M(0) | C(2) | I(12)
(defconstant +sctlr-base+ #x1005)

;; Expected PMU constants (Cortex-A57: IMP=0x41, IDCODE=0x01, N=6)
(defconstant +pmcr-reset+  #x41013000)
(defconstant +pmcr-masked+ #x41013079)
(defconstant +pmcr-en+     #x41013001)

;; Sentinels
(defconstant +tpidr-el1-val+      #x1111222233334444)
(defconstant +contextidr-el1-val+ #x0000CAFE)
(defconstant +tpidrro-el0-val+    #x0000007F00002000)
(defconstant +tpidr-el0-init+     #x000000AA55AA5500)
(defconstant +tpidr-el0-new+      #x000000BB66BB6600)
(defconstant +done-val+           #xC0114D0E)

;; Expected ESR_EL1 values (EC=0x18 << 26 | IL=1 << 25 = #x62000000)
(defconstant +esr-pmccntr+ (logior #x62000000 (ash 3 20) (ash 0 17) (ash 3 14) (ash 9 10) (ash 1 5) (ash 13 1) 1))
(defconstant +esr-pmcr+    (logior #x62000000 (ash 3 20) (ash 0 17) (ash 3 14) (ash 9 10) (ash 2 5) (ash 12 1) 1))
(defconstant +esr-undef+   #x02000000) ; EC=0x00, IL=1, ISS=0

;; EL1 mailbox layout (+el1-mb+)
(defconstant +mb1-fault-cnt+      #x00)
(defconstant +mb1-pmcr-reset+     #x04)
(defconstant +mb1-pmcr-masked+    #x08)
(defconstant +mb1-pmcr-after-c+   #x0C)
(defconstant +mb1-cc-a+           #x10) ; 64-bit: PMCCNTR before NOPs
(defconstant +mb1-cc-b+           #x18) ; 64-bit: PMCCNTR after NOPs
(defconstant +mb1-cc-stop-a+      #x20) ; 64-bit: after PMCNTENCLR
(defconstant +mb1-cc-stop-b+      #x28) ; 64-bit: after more NOPs while stopped
(defconstant +mb1-tpidr-el1+      #x30) ; 64-bit snapshot at end
(defconstant +mb1-contextidr-el1+ #x38) ; 32-bit snapshot at end
(defconstant +mb1-tpidrro-el0+    #x40) ; 64-bit snapshot at end
(defconstant +mb1-slots+          #x50) ; 6 x 4-byte ESR_EL1 words

;; EL0 mailbox layout (+el0-mb+)
(defconstant +mb0-cc0+     #x00) ; 64-bit
(defconstant +mb0-cc1+     #x08) ; 64-bit
(defconstant +mb0-pmcr+    #x10) ; 32-bit
(defconstant +mb0-tpidrro+ #x18) ; 64-bit
(defconstant +mb0-tpidr0+  #x20) ; 64-bit
(defconstant +mb0-tpidr1+  #x28) ; 64-bit
(defconstant +mb0-done+    #x30) ; 32-bit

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

(defun a64-nop ()                    #xD503201F)
(defun a64-dsb-sy ()                 #xD5033F9F)
(defun a64-isb ()                    #xD5033FDF)
(defun a64-eret ()                   #xD69F03E0)
(defun a64-b (off-words)             (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-cmp-w-imm (rn imm)        (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b-ne (off-words)          (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm)     (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn imm)     (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)             (logior #x91000000 (ash rn 5) 31))
(defun a64-ldr-w (rt rn off)         (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)         (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-x (rt rn off)         (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-str-w-reg-lsl2 (rt rn rm) (logior #xB8207800 (ash rm 16) (ash rn 5) rt))
(defun a64-movz (rd imm16 hw)        (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)        (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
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

(defun build-page-tables ()
  (dotimes (i 512)
    (w64-dma (+ +pt-l1+ (* i 8)) 0)
    (w64-dma (+ +pt-l2+ (* i 8)) 0))
  (w64-dma (+ +pt-l1+ (* 2 8)) (logior +pt-l2+ +pte-table+))
  (w64-dma (+ +pt-l2+ (* 0 8)) +pte-el1-rwx+)
  (w64-dma (+ +pt-l2+ (* 1 8)) +pte-el0-rwx+))

;; Secure EL3 stub at TZRAM
(defun emit-el3-stub ()
  (setq *cursor* +tzram+)
  (emit-imm64 0 +sp3+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 #x80000000)             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 0))
  (emit-imm64 0 19200000)                ; CNTFRQ_EL0 = 19.2 MHz
  (emit (a64-msr 3 3 14 0 0 0))
  (emit-imm64 0 #x501)                  ; SCR_EL3: NS=1 | SMD=1 | RW=1
  (emit (a64-msr 3 6 1 1 0 0))
  (emit-imm64 0 #x3C5)                  ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-imm64 0 +el1-entry+)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; EL1h setup: verify PMCR_EL0/PMCCNTR_EL0/PMCNTENSET/CLR, set TPIDR/CONTEXTIDR, drop to EL0t
(defun emit-el1-entry ()
  (setq *cursor* +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +vbar-pa+)
  (emit (a64-msr 3 0 12 0 0 0))         ; VBAR_EL1
  (emit-imm64 0 #xFF)
  (emit (a64-msr 3 0 10 2 0 0))         ; MAIR_EL1
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 0))          ; TCR_EL1
  (emit-imm64 0 +pt-l1+)
  (emit (a64-msr 3 0 2 0 0 0))          ; TTBR0_EL1
  (emit (a64-msr 3 0 2 0 1 0))          ; TTBR1_EL1
  (emit (a64-isb))
  (emit-imm64 0 +sctlr-base+)
  (emit (a64-msr 3 0 1 0 0 0))          ; SCTLR_EL1
  (emit (a64-isb))

  ;; EL1h PMU checks
  (emit-imm64 16 +el1-mb+)
  (emit (a64-mrs 3 3 9 12 0 1))         ; x1 = PMCR_EL0 reset
  (emit (a64-str-w 1 16 +mb1-pmcr-reset+))
  (emit-imm64 1 #xFFFFFFFF)
  (emit (a64-msr 3 3 9 12 0 1))         ; write all-1s to test RO/WO masks
  (emit (a64-mrs 3 3 9 12 0 2))
  (emit (a64-str-w 2 16 +mb1-pmcr-masked+))
  (emit-imm64 1 #x80000000)
  (emit (a64-msr 3 3 9 12 1 1))         ; PMCNTENSET_EL0 = C (bit 31)
  (emit-imm64 1 #x05)                   ; PMCR_EL0: E=1 | C=1 (reset cycle counter)
  (emit (a64-msr 3 3 9 12 0 1))
  (emit (a64-mrs 3 3 9 12 0 2))
  (emit (a64-str-w 2 16 +mb1-pmcr-after-c+))
  (emit (a64-mrs 3 3 9 13 0 3))         ; cc_a
  (dotimes (i 8) (emit (a64-nop)))
  (emit (a64-mrs 3 3 9 13 0 4))         ; cc_b
  (emit (a64-str-x 3 16 +mb1-cc-a+))
  (emit (a64-str-x 4 16 +mb1-cc-b+))
  ;; Stop cycle counter via PMCNTENCLR_EL0
  (emit-imm64 1 #x80000000)
  (emit (a64-msr 3 3 9 12 2 1))         ; PMCNTENCLR_EL0 = bit 31
  (emit (a64-mrs 3 3 9 13 0 3))
  (dotimes (i 8) (emit (a64-nop)))
  (emit (a64-mrs 3 3 9 13 0 4))
  (emit (a64-str-x 3 16 +mb1-cc-stop-a+))
  (emit (a64-str-x 4 16 +mb1-cc-stop-b+))
  ;; Re-enable and reset for EL0t, with PMUSERENR_EL0 = 0
  (emit-imm64 1 #x80000000)
  (emit (a64-msr 3 3 9 12 1 1))         ; PMCNTENSET_EL0 = bit 31
  (emit-imm64 1 #x05)                   ; PMCR_EL0: E=1 | C=1
  (emit (a64-msr 3 3 9 12 0 1))
  (emit-imm64 1 0)
  (emit (a64-msr 3 3 9 14 0 1))         ; PMUSERENR_EL0 = 0

  ;; Seed TPIDR and CONTEXTIDR registers
  (emit-imm64 1 +tpidr-el1-val+)
  (emit (a64-msr 3 0 13 0 4 1))         ; TPIDR_EL1
  (emit-imm64 1 +contextidr-el1-val+)
  (emit (a64-msr 3 0 13 0 1 1))         ; CONTEXTIDR_EL1
  (emit-imm64 1 +tpidrro-el0-val+)
  (emit (a64-msr 3 3 13 0 3 1))         ; TPIDRRO_EL0
  (emit-imm64 1 +tpidr-el0-init+)
  (emit (a64-msr 3 3 13 0 2 1))         ; TPIDR_EL0

  ;; Drop to EL0t
  (emit-imm64 0 +sp0+)
  (emit (a64-msr 3 0 4 1 0 0))          ; SP_EL0
  (emit-imm64 0 0)
  (emit (a64-msr 3 0 4 0 0 0))          ; SPSR_EL1: EL0t
  (emit-imm64 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))          ; ELR_EL1
  (emit (a64-isb))
  (emit (a64-eret)))

;; VBAR_EL1: sync from lower EL (AArch64) at +0x400 branches to handler at +0x800
;; Handler uses x16..x20 only (never clobbering EL0 regs x0..x15).
(defun emit-vbar-el1 ()
  (emit-at (+ +vbar-pa+ #x400) (a64-b (ash #x400 -2)))
  (setq *cursor* (+ +vbar-pa+ #x800))
  (emit-imm64 16 +el1-mb+)
  (emit (a64-ldr-w 17 16 +mb1-fault-cnt+))
  (emit (a64-mrs 3 0 5 2 0 18))         ; x18 = ESR_EL1
  (emit-imm64 19 (+ +el1-mb+ +mb1-slots+))
  (emit (a64-str-w-reg-lsl2 18 19 17))
  (emit (a64-add-w-imm 19 17 1))
  (emit (a64-str-w 19 16 +mb1-fault-cnt+))

  ;; Slot 0: PMUSERENR_EL0=0 trapped PMCCNTR_EL0 read -> set CR=1 (bit 2), retry
  (emit (a64-cmp-w-imm 17 0))
  (let ((br *cursor*))
    (emit 0)
    (emit-imm64 19 4)
    (emit (a64-msr 3 3 9 14 0 19))
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br (a64-b-ne (ash (- *cursor* br) -2))))

  ;; Slot 1: CR=1 still trapped PMCR_EL0 read -> set EN=1 (bit 0), retry
  (emit (a64-cmp-w-imm 17 1))
  (let ((br *cursor*))
    (emit 0)
    (emit-imm64 19 1)
    (emit (a64-msr 3 3 9 14 0 19))
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br (a64-b-ne (ash (- *cursor* br) -2))))

  ;; Slots 2..5: UNDEFINED at EL0 -> skip instruction (ELR_EL1 += 4); on slot 5 snapshot EL1 regs
  (emit (a64-cmp-w-imm 17 5))
  (let ((br *cursor*))
    (emit 0)
    (emit (a64-mrs 3 0 13 0 4 19))
    (emit (a64-str-x 19 16 +mb1-tpidr-el1+))
    (emit (a64-mrs 3 0 13 0 1 19))
    (emit (a64-str-w 19 16 +mb1-contextidr-el1+))
    (emit (a64-mrs 3 3 13 0 3 19))
    (emit (a64-str-x 19 16 +mb1-tpidrro-el0+))
    (emit-at br (a64-b-ne (ash (- *cursor* br) -2))))
  (emit (a64-mrs 3 0 4 0 1 19))
  (emit (a64-add-x-imm 19 19 4))
  (emit (a64-msr 3 0 4 0 1 19))
  (emit (a64-isb))
  (emit (a64-eret)))

;; EL0t test sequence
(defun emit-el0-tests ()
  (setq *cursor* +el0-entry+)
  (emit-imm64 10 +el0-mb+)
  ;; Slot 0 trap (PMUSERENR=0) -> retry with CR=1
  (emit (a64-mrs 3 3 9 13 0 1))         ; x1 = PMCCNTR_EL0
  ;; Slot 1 trap (CR=1, EN=0) -> retry with EN=1
  (emit (a64-mrs 3 3 9 12 0 2))         ; x2 = PMCR_EL0
  (dotimes (i 8) (emit (a64-nop)))
  (emit (a64-mrs 3 3 9 13 0 3))         ; x3 = PMCCNTR_EL0 (must be > x1)
  ;; TPIDRRO_EL0 / TPIDR_EL0
  (emit (a64-mrs 3 3 13 0 3 4))         ; x4 = TPIDRRO_EL0
  (emit (a64-mrs 3 3 13 0 2 5))         ; x5 = TPIDR_EL0 (init)
  (emit-imm64 6 +tpidr-el0-new+)
  (emit (a64-msr 3 3 13 0 2 6))         ; TPIDR_EL0 = new
  (emit (a64-mrs 3 3 13 0 2 7))         ; x7 = TPIDR_EL0 (new)
  ;; Faults 2..5: all UNDEFINED at EL0
  (emit (a64-msr 3 3 13 0 3 6))         ; slot 2: MSR TPIDRRO_EL0, x6
  (emit (a64-msr 3 3 9 14 0 6))         ; slot 3: MSR PMUSERENR_EL0, x6
  (emit (a64-mrs 3 0 13 0 4 8))         ; slot 4: MRS x8, TPIDR_EL1
  (emit (a64-mrs 3 0 13 0 1 9))         ; slot 5: MRS x9, CONTEXTIDR_EL1
  ;; Store results
  (emit (a64-str-x 1 10 +mb0-cc0+))
  (emit (a64-str-x 3 10 +mb0-cc1+))
  (emit (a64-str-w 2 10 +mb0-pmcr+))
  (emit (a64-str-x 4 10 +mb0-tpidrro+))
  (emit (a64-str-x 5 10 +mb0-tpidr0+))
  (emit (a64-str-x 7 10 +mb0-tpidr1+))
  (emit (a64-dsb-sy))
  (emit-imm64 11 +done-val+)
  (emit (a64-str-w 11 10 +mb0-done+))
  (emit (a64-b 0)))

(defun check (label got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" label got want))
  (format t "ok ~A~%" label))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 28)
    (emit-at (+ +el1-mb+ (* i 4)) 0)
    (emit-at (+ +el0-mb+ (* i 4)) 0))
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

  (check "PMCR_EL0 reset, RO/WO mask, and C bit clears WO"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-pmcr-reset+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-pmcr-masked+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-pmcr-after-c+)))
         (list +pmcr-reset+ +pmcr-masked+ +pmcr-en+))
  (check "PMCCNTR_EL0 advances when enabled and halts on PMCNTENCLR"
         (list (> (r64-dma (+ +el1-mb+ +mb1-cc-b+)) (r64-dma (+ +el1-mb+ +mb1-cc-a+)))
               (= (r64-dma (+ +el1-mb+ +mb1-cc-stop-b+)) (r64-dma (+ +el1-mb+ +mb1-cc-stop-a+))))
         (list t t))
  (check "PMUSERENR_EL0 traps (0->EC=18, CR=1->PMCCNTR ok/PMCR trap, EN=1->ok)"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 0))
               (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 4))
               (dev-dma-read32 (+ +el0-mb+ +mb0-pmcr+))
               (> (r64-dma (+ +el0-mb+ +mb0-cc1+)) (r64-dma (+ +el0-mb+ +mb0-cc0+))))
         (list +esr-pmccntr+ +esr-pmcr+ +pmcr-en+ t))
  (check "TPIDRRO_EL0/TPIDR_EL0/TPIDR_EL1/CONTEXTIDR_EL1 isolation & traps"
         (list (r64-dma (+ +el0-mb+ +mb0-tpidrro+))
               (r64-dma (+ +el0-mb+ +mb0-tpidr0+))
               (r64-dma (+ +el0-mb+ +mb0-tpidr1+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 8))
               (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 12))
               (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 16))
               (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 20))
               (r64-dma (+ +el1-mb+ +mb1-tpidr-el1+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-contextidr-el1+))
               (r64-dma (+ +el1-mb+ +mb1-tpidrro-el0+)))
         (list +tpidrro-el0-val+ +tpidr-el0-init+ +tpidr-el0-new+
               +esr-undef+ +esr-undef+ +esr-undef+ +esr-undef+
               +tpidr-el1-val+ +contextidr-el1-val+ +tpidrro-el0-val+))
  (check "fault count, done, unmapped == 0"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-fault-cnt+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-done+))
               *soc-unmapped*)
         (list 6 +done-val+ 0))
  (format t "nx_ccplex_pmu_tpidr_contextidr: all passed~%"))

(run-test)
