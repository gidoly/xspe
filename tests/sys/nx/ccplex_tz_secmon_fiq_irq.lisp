;;;; ccplex_tz_secmon_fiq_irq.lisp - Slice 107 TrustZone SecMon EL3 IRQ/FIQ
;;;; routing and GICv2 (GIC-400) security-state isolation on T210 CCPLEX:
;;;;   1. Core 0 boots Secure EL3 (TZRAM), sets VBAR_EL3/SP_EL3, VBAR_EL1/SP_EL1,
;;;;      HCR_EL2.RW=1, and SCR_EL3 = RW(10) | FIQ(2) | NS(0) = 0x405 (Group 0
;;;;      FIQ routed to Secure EL3; Group 1 IRQ routed to NS EL1h).
;;;;   2. Secure EL3 configures GIC-400:
;;;;        - GICD_IGROUPR0 = 0xFFFFFFFB (banked per CPU; SGI 2 Grp0, rest Grp1)
;;;;        - GICD_IGROUPR1 = 0xFFFFFEFF (SPI 40 Grp0 FIQ, SPI 41 Grp1 IRQ)
;;;;        - SPI 40: edge-triggered, Secure prio 0x20, target Core 0, enabled
;;;;        - SPI 41: NS prio 0x80 (internal 0xC0), target Core 0, enabled
;;;;        - GICD_CTLR = 3, GICC_CTLR = 0x0B (EnableGrp0|EnableGrp1|FIQEn), PMR=0xF8
;;;;      Drops to NS EL1h (SPSR_EL3 = 0x3C5).
;;;;   3. Phase 1 (NS view isolation): NS EL1h checks GICD_CTLR==1, GICC_CTLR==1,
;;;;      IGROUPR0/1==0, SPI 40 priority hidden (0) vs SPI 41 NS priority (0x80),
;;;;      and verifies NS writes to ISPENDR1/ICENABLER1 for Grp0 SPI 40 are ignored.
;;;;   4. Phase 2 (SMC #0 round-trip): NS EL1h invokes SMC #0 (fn 0x5EC00001) with
;;;;      x1=0x11223344, x2=0xAABBCCDD, callee-saved x19=0xCAFEBABE. Secure EL3
;;;;      checks ESR_EL3.EC==0x17, returns x0 = x1 ^ x2, preserves x19 via ERET.
;;;;   5. Phase 3 (FIQ preempts NS EL1h with PSTATE.F=1): NS EL1h masks F (DAIFSet #1),
;;;;      requests SPI 40 via SMC #0 (fn 0x5EC00002). Immediately on ERET to NS EL1h,
;;;;      Group 0 FIQ 40 preempts straight to VBAR_EL3+0x500 (IAR=40, RPR=0x20 -> 0xFF).
;;;;   6. Phase 4 (FIQ preempts active NS Group 1 IRQ): NS EL1h pends SPI 41, enters
;;;;      VBAR_EL1+0x280 (IAR=41, NS RPR=0x80), triggers SPI 40 via SMC while SPI 41
;;;;      is active. FIQ 40 preempts active SPI 41 (RPR=0x20 -> 0xC0 Secure view after
;;;;      EOIR), then resumes SPI 41 (NS RPR=0x80 -> 0xFF after EOIR).
;;;;   7. Phase 5 (FIQ preempts NS EL0t): NS EL1h drops to NS EL0t, signals ready,
;;;;      external SPI 40 pulse preempts EL0t to VBAR_EL3+0x500 (SPSR_EL3.M==0),
;;;;      and ERETs cleanly back to EL0t.
;;;;      Ack sequence: 40, 41, 40, 40 = 0x28292828.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-tz-secmon-fiq-irq
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-tz-secmon-fiq-irq)

;; SoC MMIO physical bases
(defconstant +gicd+    #x50041000)
(defconstant +gicc+    #x50042000)
(defconstant +car+     #x60006000)
(defconstant +flow+    #x60007000)
(defconstant +sb+      #x6000C000)
(defconstant +pmc+     #x7000E400)
(defconstant +tzram+   #x7C010000)

;; DRAM layout (PA)
(defconstant +c0-el1+  #x80010000)
(defconstant +c0-el0+  #x80011000)
(defconstant +vbar3+   #x80012000)
(defconstant +vbar1+   #x80013000)
(defconstant +sp3+     #x80018000)
(defconstant +sp1+     #x80019000)
(defconstant +sp0+     #x8001A000)
(defconstant +shared+  #x80020000)

;; Shared mailbox offsets from +shared+
(defconstant +mb-ns-dctlr+      #x00)
(defconstant +mb-ns-cctlr+      #x04)
(defconstant +mb-ns-igrp0+      #x08)
(defconstant +mb-ns-igrp1+      #x0C)
(defconstant +mb-ns-prio40+     #x10)
(defconstant +mb-ns-prio41+     #x14)
(defconstant +mb-ns-hppir-ign+  #x18)
(defconstant +mb-smc-ec+        #x1C)
(defconstant +mb-smc-cnt+       #x20)
(defconstant +mb-smc-ret+       #x24)
(defconstant +mb-smc-x19+       #x28)
(defconstant +mb-smc-el+        #x2C)
(defconstant +mb-fiq-cnt+       #x30)
(defconstant +mb-fiq1-rpr+      #x34)
(defconstant +mb-fiq1-rpr-aft+  #x38)
(defconstant +mb-irq-cnt+       #x3C)
(defconstant +mb-irq-rpr+       #x40)
(defconstant +mb-fiq2-rpr+      #x44)
(defconstant +mb-fiq2-rpr-aft+  #x48)
(defconstant +mb-irq-rpr-res+   #x4C)
(defconstant +mb-irq-rpr-aft+   #x50)
(defconstant +mb-ack-seq+       #x54)
(defconstant +mb-el0-rdy+       #x58)
(defconstant +mb-fiq-from-el0+  #x5C)
(defconstant +mb-fiq3-spsr-m+   #x60)
(defconstant +mb-done+          #x64)

(defconstant +smc-fn-xor+       #x5EC00001)
(defconstant +smc-fn-pend-fiq+  #x5EC00002)
(defconstant +done-sentinel+    #xC0107D0E)

;; --- Minimal AArch64 assembler helpers -------------------------------------
(defparameter *cursor* 0)
(defun emit (w) (dev-dma-write32 *cursor* (logand w #xFFFFFFFF)) (incf *cursor* 4))
(defun emit-at (addr w) (dev-dma-write32 addr (logand w #xFFFFFFFF)))
(defun w32-mmio (addr v) (soc-write addr 4 (logand v #xFFFFFFFF)))

(defun a64-nop ()                #xD503201F)
(defun a64-dsb-sy ()             #xD5033F9F)
(defun a64-isb ()                #xD5033FDF)
(defun a64-eret ()               #xD69F03E0)
(defun a64-smc0 ()               #xD4000003)
(defun a64-daifset (imm)         (logior #xD50340DF (ash (logand imm #xF) 8)))
(defun a64-daifclr (imm)         (logior #xD50340FF (ash (logand imm #xF) 8)))
(defun a64-b (off-words)         (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-cbz-w (rt off-words)  (logior #x34000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-cbnz-w (rt off-words) (logior #x35000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-cmp-w-imm (rn imm)    (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b-eq (off-words)      (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm) (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn imm) (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-sp-imm (imm)      (logior #xD1000000 (ash (logand imm #xFFF) 10) (ash 31 5) 31))
(defun a64-add-sp-imm (imm)      (logior #x91000000 (ash (logand imm #xFFF) 10) (ash 31 5) 31))
(defun a64-and-w-imm (rd rn imm)
  ;; Only used for simple 0xF (immr=0, imms=3) or 0xFF (immr=0, imms=7) masks
  (cond ((= imm #xF)  (logior #x12000C00 (ash rn 5) rd))
        ((= imm #xFF) (logior #x12001C00 (ash rn 5) rd))
        (t (error "unsupported and-w-imm mask: ~X" imm))))
(defun a64-orr-w (rd rn rm)      (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-w (rd rn rm)      (logior #x4A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsl-w-imm (rd rn sh)  (logior #x53000000 (ash (logand (- 32 sh) 31) 16) (ash (- 31 sh) 10) (ash rn 5) rd))
(defun a64-lsr-w-imm (rd rn sh)  (logior #x53007C00 (ash (logand sh 31) 16) (ash rn 5) rd))
(defun a64-movz-x (rd imm hw)    (logior #xD2800000 (ash hw 21) (ash (logand imm #xFFFF) 5) rd))
(defun a64-movk-x (rd imm hw)    (logior #xF2800000 (ash hw 21) (ash (logand imm #xFFFF) 5) rd))
(defun a64-mov-w-imm (rd imm)    (logior #x52800000 (ash (logand imm #xFFFF) 5) rd))
(defun a64-ldr-w (rt rn imm)     (logior #xB9400000 (ash (floor imm 4) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn imm)     (logior #xB9000000 (ash (floor imm 4) 10) (ash rn 5) rt))
(defun a64-ldrb (rt rn imm)      (logior #x39400000 (ash (logand imm #xFFF) 10) (ash rn 5) rt))
(defun a64-ldr-x (rt rn imm)     (logior #xF9400000 (ash (floor imm 8) 10) (ash rn 5) rt))
(defun a64-str-x (rt rn imm)     (logior #xF9000000 (ash (floor imm 8) 10) (ash rn 5) rt))
(defun a64-sysreg-enc (op0 op1 crn crm op2)
  (logior (ash op0 19) (ash op1 16) (ash crn 12) (ash crm 8) (ash op2 5)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (a64-sysreg-enc op0 op1 crn crm op2) rt))
(defun a64-mrs (rt op0 op1 crn crm op2)
  (logior #xD5200000 (a64-sysreg-enc op0 op1 crn crm op2) rt))

(defun emit-mov64 (rd val)
  (emit (a64-movz-x rd (logand val #xFFFF) 0))
  (let ((h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (when (/= h1 0) (emit (a64-movk-x rd h1 1)))
    (when (/= h2 0) (emit (a64-movk-x rd h2 2)))
    (when (/= h3 0) (emit (a64-movk-x rd h3 3)))))

(defun emit-mov32 (rd val)
  (emit (a64-movz-x rd (logand val #xFFFF) 0))
  (let ((h1 (logand (ash val -16) #xFFFF)))
    (when (/= h1 0) (emit (a64-movk-x rd h1 1)))))

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

;; --- Secure EL3 vector table (+vbar3+) -------------------------------------
;; +0x400: Sync from lower EL (AArch64) -> SMC #0 handler
;; +0x500: FIQ from lower EL (AArch64)  -> Group 0 Secure FIQ handler
(defun build-vbar3 ()
  ;; SMC #0 handler at VBAR_EL3 + 0x400
  (setq *cursor* (+ +vbar3+ #x400))
  (emit (a64-sub-sp-imm 48))
  (emit (a64-str-x 10 31 0))
  (emit (a64-str-x 11 31 8))
  (emit (a64-str-x 12 31 16))
  (emit (a64-str-x 13 31 24))
  (emit (a64-str-x 14 31 32))
  (emit-mov32 10 +shared+)
  ;; Record ESR_EL3.EC
  (emit (a64-mrs 11 3 6 5 2 0))           ; ESR_EL3
  (emit (a64-lsr-w-imm 11 11 26))
  (emit (a64-str-w 11 10 +mb-smc-ec+))
  ;; Increment SMC counter
  (emit (a64-ldr-w 11 10 +mb-smc-cnt+))
  (emit (a64-add-w-imm 11 11 1))
  (emit (a64-str-w 11 10 +mb-smc-cnt+))
  ;; Dispatch on x0
  (emit-mov32 12 +smc-fn-xor+)
  (emit (a64-eor-w 13 0 12))
  (let ((b-not-xor *cursor*)) (emit 0)
    (emit (a64-eor-w 0 1 2))              ; x0 = x1 ^ x2
    (let ((b-ret1 *cursor*)) (emit 0)
      (emit-at b-not-xor (a64-cbnz-w 13 (ash (- *cursor* b-not-xor) -2)))
      ;; fn == +smc-fn-pend-fiq+: pend Secure Group 0 SPI 40 in GICD_ISPENDR1
      (emit-mov32 12 +smc-fn-pend-fiq+)
      (emit (a64-eor-w 13 0 12))
      (let ((b-done *cursor*)) (emit 0)
        (emit-mov32 11 +gicd+)
        (emit (a64-mov-w-imm 14 (ash 1 8))) ; bit 8 = SPI 40
        (emit (a64-str-w 14 11 #x204))      ; GICD_ISPENDR1
        (emit (a64-dsb-sy))
        (emit (a64-mov-w-imm 0 0))
        (emit-at b-done (a64-cbnz-w 13 (ash (- *cursor* b-done) -2)))
        (emit-at b-ret1 (a64-b (ash (- *cursor* b-ret1) -2))))))
  (emit (a64-ldr-x 10 31 0))
  (emit (a64-ldr-x 11 31 8))
  (emit (a64-ldr-x 12 31 16))
  (emit (a64-ldr-x 13 31 24))
  (emit (a64-ldr-x 14 31 32))
  (emit (a64-add-sp-imm 48))
  (emit (a64-eret))

  ;; Group 0 Secure FIQ handler at VBAR_EL3 + 0x500
  (setq *cursor* (+ +vbar3+ #x500))
  (emit (a64-sub-sp-imm 48))
  (emit (a64-str-x 10 31 0))
  (emit (a64-str-x 11 31 8))
  (emit (a64-str-x 12 31 16))
  (emit (a64-str-x 13 31 24))
  (emit (a64-str-x 14 31 32))
  (emit-mov32 10 +shared+)
  (emit-mov32 11 +gicc+)
  ;; Ack Group 0 FIQ via Secure GICC_IAR
  (emit (a64-ldr-w 12 11 #x0C))           ; w12 = IAR (expect 40)
  (emit (a64-ldr-w 13 11 #x14))           ; w13 = GICC_RPR (expect 0x20)
  ;; Append to ack sequence: seq = (seq << 8) | (iar & 0xFF)
  (emit (a64-ldr-w 14 10 +mb-ack-seq+))
  (emit (a64-lsl-w-imm 14 14 8))
  (emit (a64-orr-w 14 14 12))
  (emit (a64-str-w 14 10 +mb-ack-seq+))
  ;; Increment FIQ count (1, 2, 3)
  (emit (a64-ldr-w 14 10 +mb-fiq-cnt+))
  (emit (a64-add-w-imm 14 14 1))
  (emit (a64-str-w 14 10 +mb-fiq-cnt+))
  ;; Branch on count
  (emit (a64-cmp-w-imm 14 1))
  (let ((b-f1 *cursor*)) (emit 0)
    (emit (a64-cmp-w-imm 14 2))
    (let ((b-f2 *cursor*)) (emit 0)
      ;; FIQ #3 (from NS EL0t)
      (emit (a64-mrs 14 3 6 4 0 0))       ; SPSR_EL3
      (emit (a64-and-w-imm 14 14 #xF))    ; M[3:0] == 0 for EL0t
      (emit (a64-str-w 14 10 +mb-fiq3-spsr-m+))
      (emit (a64-mov-w-imm 14 1))
      (emit (a64-str-w 14 10 +mb-fiq-from-el0+))
      (emit (a64-str-w 12 11 #x10))       ; GICC_EOIR
      (let ((b-end3 *cursor*)) (emit 0)
        ;; FIQ #1 (from NS EL1h with PSTATE.F=1)
        (emit-at b-f1 (a64-b-eq (ash (- *cursor* b-f1) -2)))
        (emit (a64-str-w 13 10 +mb-fiq1-rpr+))
        (emit (a64-str-w 12 11 #x10))     ; GICC_EOIR
        (emit (a64-ldr-w 13 11 #x14))     ; RPR after EOIR (expect 0xFF)
        (emit (a64-str-w 13 10 +mb-fiq1-rpr-aft+))
        (let ((b-end1 *cursor*)) (emit 0)
          ;; FIQ #2 (preempting active NS Grp1 SPI 41)
          (emit-at b-f2 (a64-b-eq (ash (- *cursor* b-f2) -2)))
          (emit (a64-str-w 13 10 +mb-fiq2-rpr+))
          (emit (a64-str-w 12 11 #x10))   ; GICC_EOIR
          (emit (a64-ldr-w 13 11 #x14))   ; RPR after EOIR (expect 0xC0 Secure view!)
          (emit (a64-str-w 13 10 +mb-fiq2-rpr-aft+))
          (emit-at b-end3 (a64-b (ash (- *cursor* b-end3) -2)))
          (emit-at b-end1 (a64-b (ash (- *cursor* b-end1) -2)))))))
  (emit (a64-dsb-sy))
  (emit (a64-ldr-x 10 31 0))
  (emit (a64-ldr-x 11 31 8))
  (emit (a64-ldr-x 12 31 16))
  (emit (a64-ldr-x 13 31 24))
  (emit (a64-ldr-x 14 31 32))
  (emit (a64-add-sp-imm 48))
  (emit (a64-eret)))

;; --- NS EL1h vector table (+vbar1+) ----------------------------------------
;; +0x280: Group 1 NS IRQ from current EL with SPx (EL1h)
(defun build-vbar1 ()
  (setq *cursor* (+ +vbar1+ #x280))
  (emit (a64-sub-sp-imm 64))
  (emit (a64-str-x 0 31 0))
  (emit (a64-str-x 10 31 8))
  (emit (a64-str-x 11 31 16))
  (emit (a64-str-x 12 31 24))
  (emit (a64-str-x 13 31 32))
  (emit (a64-mrs 13 3 0 4 0 1))           ; save ELR_EL1
  (emit (a64-str-x 13 31 40))
  (emit (a64-mrs 13 3 0 4 0 0))           ; save SPSR_EL1
  (emit (a64-str-x 13 31 48))

  (emit-mov32 10 +shared+)
  (emit-mov32 11 +gicc+)
  ;; Ack Group 1 NS IRQ
  (emit (a64-ldr-w 12 11 #x0C))           ; w12 = IAR (expect 41)
  (emit (a64-ldr-w 13 11 #x14))           ; w13 = NS RPR (expect 0x80)
  (emit (a64-str-w 13 10 +mb-irq-rpr+))
  ;; Append to ack sequence
  (emit (a64-ldr-w 13 10 +mb-ack-seq+))
  (emit (a64-lsl-w-imm 13 13 8))
  (emit (a64-orr-w 13 13 12))
  (emit (a64-str-w 13 10 +mb-ack-seq+))
  ;; Increment IRQ count
  (emit (a64-ldr-w 13 10 +mb-irq-cnt+))
  (emit (a64-add-w-imm 13 13 1))
  (emit (a64-str-w 13 10 +mb-irq-cnt+))
  ;; Trigger Secure Group 0 FIQ 40 while SPI 41 is still ACTIVE
  (emit-mov32 0 +smc-fn-pend-fiq+)
  (emit (a64-smc0))
  ;; On return from SMC (with PSTATE.I=1, PSTATE.F=1), FIQ 40 immediately preempts
  ;; us to Secure EL3 VBAR_EL3+0x500, then ERETs right back here!
  (emit (a64-ldr-w 13 11 #x14))           ; NS RPR after FIQ return (expect 0x80)
  (emit (a64-str-w 13 10 +mb-irq-rpr-res+))
  ;; EOI SPI 41
  (emit (a64-str-w 12 11 #x10))           ; GICC_EOIR
  (emit (a64-ldr-w 13 11 #x14))           ; NS RPR after EOIR (expect 0xFF)
  (emit (a64-str-w 13 10 +mb-irq-rpr-aft+))

  (emit (a64-ldr-x 13 31 48))
  (emit (a64-msr 3 0 4 0 0 13))           ; restore SPSR_EL1
  (emit (a64-ldr-x 13 31 40))
  (emit (a64-msr 3 0 4 0 1 13))           ; restore ELR_EL1
  (emit (a64-ldr-x 13 31 32))
  (emit (a64-ldr-x 12 31 24))
  (emit (a64-ldr-x 11 31 16))
  (emit (a64-ldr-x 10 31 8))
  (emit (a64-ldr-x 0 31 0))
  (emit (a64-add-sp-imm 64))
  (emit (a64-eret)))

;; --- Secure EL3 coldboot trampoline (+tzram+) ------------------------------
(defun emit-el3-boot ()
  (setq *cursor* +tzram+)
  ;; Set VBAR_EL3 and SP_EL3
  (emit-mov64 0 +vbar3+)
  (emit (a64-msr 3 6 12 0 0 0))           ; VBAR_EL3
  (emit-mov64 0 +sp3+)
  (emit (a64-add-x-imm 31 0 0))           ; SP = +sp3+ (EL3h uses SP_EL3)
  ;; Set VBAR_EL1, SP_EL1, SP_EL0
  (emit-mov64 0 +vbar1+)
  (emit (a64-msr 3 0 12 0 0 0))           ; VBAR_EL1
  (emit-mov64 0 +sp1+)
  (emit (a64-msr 3 4 4 1 0 0))            ; SP_EL1
  (emit-mov64 0 +sp0+)
  (emit (a64-msr 3 0 4 1 0 0))            ; SP_EL0
  ;; HCR_EL2.RW = 1 (AArch64 NS EL1h)
  (emit-mov64 0 #x80000000)
  (emit (a64-msr 3 4 1 1 0 0))
  ;; SCR_EL3 = RW (bit 10) | FIQ (bit 2) | NS (bit 0) = 0x405
  (emit-mov64 0 #x405)
  (emit (a64-msr 3 6 1 1 0 0))
  ;; Configure GIC-400 (Secure view)
  (emit-mov32 1 +gicd+)
  (emit-mov32 2 #xFFFFFFFB)
  (emit (a64-str-w 2 1 #x080))            ; GICD_IGROUPR0 (banked): SGI 2 Grp0, rest Grp1
  (emit-mov32 2 #xFFFFFEFF)
  (emit (a64-str-w 2 1 #x084))            ; GICD_IGROUPR1: SPI 40 Grp0, SPI 41 Grp1
  ;; SPI 40 edge-triggered (ICFGR2 bits 17:16 = 10b)
  (emit-mov32 2 #x00020000)
  (emit (a64-str-w 2 1 #xC08))            ; GICD_ICFGR2
  ;; Priorities: SPI 40 (byte 0 of #x428) = 0x20 (Secure), SPI 41 (byte 1) = 0xC0 (NS 0x80)
  (emit-mov32 2 #x0000C020)
  (emit (a64-str-w 2 1 #x428))            ; GICD_IPRIORITYR10 (SPI 40..43)
  ;; Targets: SPI 40 & SPI 41 -> CPU 0
  (emit-mov32 2 #x00000101)
  (emit (a64-str-w 2 1 #x828))            ; GICD_ITARGETSR10
  ;; Enable SPI 40 (bit 8) and SPI 41 (bit 9)
  (emit (a64-mov-w-imm 2 #x0300))
  (emit (a64-str-w 2 1 #x104))            ; GICD_ISENABLER1
  ;; Enable Distributor Grp0 | Grp1
  (emit (a64-mov-w-imm 2 3))
  (emit (a64-str-w 2 1 #x000))            ; GICD_CTLR = 3
  ;; CPU Interface: EnableGrp0 (0) | EnableGrp1 (1) | FIQEn (3) = 0x0B
  (emit-mov32 1 +gicc+)
  (emit (a64-mov-w-imm 2 #x0B))
  (emit (a64-str-w 2 1 #x000))            ; GICC_CTLR = 0x0B
  (emit (a64-mov-w-imm 2 #xF8))
  (emit (a64-str-w 2 1 #x004))            ; GICC_PMR = 0xF8
  (emit (a64-dsb-sy))
  ;; Drop to NS EL1h (SPSR_EL3 = 0x3C5)
  (emit-mov64 0 #x3C5)
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-mov64 0 +c0-el1+)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; --- NS EL1h main program (+c0-el1+) ---------------------------------------
(defun build-core0-el1 ()
  (setq *cursor* +c0-el1+)
  (emit-mov32 10 +shared+)
  (emit-mov32 11 +gicd+)
  (emit-mov32 12 +gicc+)

  ;; Phase 1: Verify NS GICv2 security-state isolation
  (emit (a64-ldr-w 0 11 #x000))           ; GICD_CTLR NS view (expect 1)
  (emit (a64-str-w 0 10 +mb-ns-dctlr+))
  (emit (a64-ldr-w 0 12 #x000))           ; GICC_CTLR NS view (expect 1)
  (emit (a64-str-w 0 10 +mb-ns-cctlr+))
  (emit (a64-ldr-w 0 11 #x080))           ; GICD_IGROUPR0 NS view (expect 0)
  (emit (a64-str-w 0 10 +mb-ns-igrp0+))
  (emit (a64-ldr-w 0 11 #x084))           ; GICD_IGROUPR1 NS view (expect 0)
  (emit (a64-str-w 0 10 +mb-ns-igrp1+))
  (emit (a64-ldrb 0 11 #x428))            ; SPI 40 prio NS view (expect 0)
  (emit (a64-str-w 0 10 +mb-ns-prio40+))
  (emit (a64-ldrb 0 11 #x429))            ; SPI 41 prio NS view (expect 0x80)
  (emit (a64-str-w 0 10 +mb-ns-prio41+))
  ;; Attempt NS pend & disable of Group 0 SPI 40 (must be ignored!)
  (emit (a64-mov-w-imm 0 (ash 1 8)))
  (emit (a64-str-w 0 11 #x204))           ; GICD_ISPENDR1 (ignored)
  (emit (a64-str-w 0 11 #x184))           ; GICD_ICENABLER1 (ignored)
  (emit (a64-ldr-w 0 12 #x018))           ; GICC_HPPIR NS view (expect 1023)
  (emit (a64-str-w 0 10 +mb-ns-hppir-ign+))

  ;; Phase 2: SMC #0 round-trip saving/restoring NS state
  (emit-mov32 19 #xCAFEBABE)
  (emit-mov32 0 +smc-fn-xor+)
  (emit-mov32 1 #x11223344)
  (emit-mov32 2 #xAABBCCDD)
  (emit (a64-smc0))
  (emit (a64-str-w 0 10 +mb-smc-ret+))
  (emit (a64-str-w 19 10 +mb-smc-x19+))
  (emit (a64-mrs 0 3 0 4 2 2))            ; CurrentEL (expect 4 = EL1)
  (emit (a64-str-w 0 10 +mb-smc-el+))

  ;; Phase 3: Group 0 Secure FIQ preempts NS EL1h even with PSTATE.F=1
  (emit (a64-daifset 1))                  ; mask F in NS EL1h
  (emit-mov32 0 +smc-fn-pend-fiq+)
  (emit (a64-smc0))
  ;; FIQ 40 fires immediately after ERET back to NS EL1h!
  (emit (a64-nop))

  ;; Phase 4: Group 0 Secure FIQ preempts active NS Group 1 IRQ 41 handler
  (emit (a64-daifclr 2))                  ; unmask IRQ (keep F masked!)
  (emit (a64-mov-w-imm 0 (ash 1 9)))      ; bit 9 = SPI 41
  (emit (a64-str-w 0 11 #x204))           ; GICD_ISPENDR1
  (emit (a64-dsb-sy))
  ;; Wait until IRQ handler completes
  (let ((loop-irq *cursor*))
    (emit (a64-ldr-w 0 10 +mb-irq-cnt+))
    (emit (a64-cbz-w 0 (ash (- loop-irq *cursor*) -2))))

  ;; Phase 5: Drop to NS EL0t (SPSR_EL1 = 0, ELR_EL1 = +c0-el0+)
  (emit-mov64 0 0)
  (emit (a64-msr 3 0 4 0 0 0))            ; SPSR_EL1 = EL0t (DAIF unmasked)
  (emit-mov64 0 +c0-el0+)
  (emit (a64-msr 3 0 4 0 1 0))            ; ELR_EL1
  (emit (a64-isb))
  (emit (a64-eret)))

;; --- NS EL0t loop (+c0-el0+) -----------------------------------------------
(defun build-core0-el0 ()
  (setq *cursor* +c0-el0+)
  (emit-mov32 10 +shared+)
  ;; Signal ready for external SPI 40 pulse
  (emit (a64-mov-w-imm 0 1))
  (emit (a64-str-w 0 10 +mb-el0-rdy+))
  ;; Spin until Secure EL3 FIQ #3 sets +mb-fiq-from-el0+
  (let ((loop-el0 *cursor*))
    (emit (a64-ldr-w 0 10 +mb-fiq-from-el0+))
    (emit (a64-cbz-w 0 (ash (- loop-el0 *cursor*) -2))))
  (emit-mov32 0 +done-sentinel+)
  (emit (a64-str-w 0 10 +mb-done+))
  (emit (a64-b 0)))

;; --- Run test --------------------------------------------------------------
(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 64)
    (dev-dma-write32 (+ +shared+ (* 4 i)) 0))

  (build-vbar3)
  (build-vbar1)
  (build-core0-el1)
  (build-core0-el0)
  (emit-el3-boot)

  ;; Power Core 0 (CRAIL=0, C0NC=15, CE0=14) and release at EL3
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)           ; FLOW_CTLR_RAM_REPAIR
  (w32-mmio (+ +sb+ #x230) +tzram+)       ; SB_AA64_RESET_LOW
  (w32-mmio (+ +sb+ #x234) 0)             ; SB_AA64_RESET_HIGH
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0) (pulsed nil))
    (loop while (and (< steps 4000)
                     (/= (dev-dma-read32 (+ +shared+ +mb-done+)) +done-sentinel+))
          do (when (and (not pulsed)
                        (= (dev-dma-read32 (+ +shared+ +mb-el0-rdy+)) 1))
               ;; Pulse external edge-triggered Group 0 SPI 40 while Core 0 is in NS EL0t
               (dev.irq.gic:gic-spi *gic* 40 1)
               (dev.irq.gic:gic-spi *gic* 40 0)
               (setq pulsed t))
             (ccplex-step)
             (incf steps)))

  (check "NS view hides Grp0 ctlr/igroupr/prio and ignores Grp0 pend/disable"
         (list (dev-dma-read32 (+ +shared+ +mb-ns-dctlr+))
               (dev-dma-read32 (+ +shared+ +mb-ns-cctlr+))
               (dev-dma-read32 (+ +shared+ +mb-ns-igrp0+))
               (dev-dma-read32 (+ +shared+ +mb-ns-igrp1+))
               (dev-dma-read32 (+ +shared+ +mb-ns-prio40+))
               (dev-dma-read32 (+ +shared+ +mb-ns-prio41+))
               (dev-dma-read32 (+ +shared+ +mb-ns-hppir-ign+)))
         (list 1 1 0 0 0 #x80 1023))
  (check "SMC #0 enters Secure EL3 (EC=0x17), returns x1^x2, preserves x19 and EL1"
         (list (dev-dma-read32 (+ +shared+ +mb-smc-ec+))
               (dev-dma-read32 (+ +shared+ +mb-smc-ret+))
               (dev-dma-read32 (+ +shared+ +mb-smc-x19+))
               (dev-dma-read32 (+ +shared+ +mb-smc-el+)))
         (list #x17 #xBB99FF99 #xCAFEBABE 4))
  (check "Grp0 Secure FIQ 40 preempts NS EL1h with PSTATE.F=1 (RPR 0x20 -> 0xFF)"
         (list (dev-dma-read32 (+ +shared+ +mb-fiq1-rpr+))
               (dev-dma-read32 (+ +shared+ +mb-fiq1-rpr-aft+)))
         (list #x20 #xFF))
  (check "Grp0 Secure FIQ 40 preempts active NS Grp1 IRQ 41 and restores RPR"
         (list (dev-dma-read32 (+ +shared+ +mb-irq-rpr+))
               (dev-dma-read32 (+ +shared+ +mb-fiq2-rpr+))
               (dev-dma-read32 (+ +shared+ +mb-fiq2-rpr-aft+))
               (dev-dma-read32 (+ +shared+ +mb-irq-rpr-res+))
               (dev-dma-read32 (+ +shared+ +mb-irq-rpr-aft+)))
         (list #x80 #x20 #xC0 #x80 #xFF))
  (check "Grp0 Secure FIQ 40 preempts NS EL0t (SPSR_EL3.M=0) and ack order is 40,41,40,40"
         (list (dev-dma-read32 (+ +shared+ +mb-fiq-from-el0+))
               (dev-dma-read32 (+ +shared+ +mb-fiq3-spsr-m+))
               (dev-dma-read32 (+ +shared+ +mb-fiq-cnt+))
               (dev-dma-read32 (+ +shared+ +mb-irq-cnt+))
               (dev-dma-read32 (+ +shared+ +mb-ack-seq+))
               (dev-dma-read32 (+ +shared+ +mb-done+)))
         (list 1 0 3 1 #x28292828 +done-sentinel+))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_tz_secmon_fiq_irq: all passed~%"))

(run-test)
