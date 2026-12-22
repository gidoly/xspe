;;;; ccplex_pmc_sema_tmr_lock.lisp - Slice 123: CCPLEX Live Tegra X1 PMC Sticky
;;;;   Scratch-Lock + RES_SEMA + TMR1 IRQ -> GICv2 SPI 0 (INTID 32):
;;;;   - Core 0 boots in Secure EL3 at TZRAM (+tzram+ = #x7C010000):
;;;;     1. Writes secret payloads to PMC_SECURE_SCRATCH0 (#x0B0) and
;;;;        PMC_SECURE_SCRATCH1 (#x0B4), leaves PMC_SCRATCH0 (#x050) unlocked.
;;;;     2. Locks SECURE_SCRATCH0 (write+read) and SECURE_SCRATCH1 (write-only)
;;;;        via sticky PMC_SEC_DISABLE2 (#x2C4 = #x07), then verifies even EL3
;;;;        cannot clear the sticky lock bits.
;;;;     3. Configures GICv2 (GICD/GICC) for Tegra TMR1 (SPI 0 -> INTID 32)
;;;;        targeting Core 0 as Group 1.
;;;;     4. Sets HCR_EL2.RW=1 (#x80000000), SCR_EL3=#x501, and ERETs to NS EL1h.
;;;;   - In NS EL1h (+el1-code+ = #x80010000):
;;;;     1. Installs VBAR_EL1 and SP_EL1; attempts to overwrite locked
;;;;        SECURE_SCRATCH0 (readback 0) and SECURE_SCRATCH1 (secret intact),
;;;;        and writes/reads unlocked PMC_SCRATCH0.
;;;;     2. Exercises RES_SEMA (#x60001000) SHRD_SMP_SET/STA/CLR and
;;;;        SHRD_INBOX/SHRD_OUTBOX round-trip.
;;;;     3. Captures TMRUS_CNTR_1US (#x60005010), arms TMR1 one-shot for 10 us,
;;;;        unmasks IRQ, signals ready, waits in WFI for live GIC SPI 0
;;;;        delivered to VBAR_EL1+0x280 (W1C TMR1_PCR bit 30 + GICC_EOIR).
;;;;     4. Captures TMRUS_CNTR_1US after wakeup, writes completion marker,
;;;;        and halts in WFI.
;;;;   - Zero unexpected EL1 faults, GIC IRQ line deasserted, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+        #xFFFFFFFF)
(defconstant +gicd+       #x50041000)
(defconstant +gicc+       #x50042000)
(defconstant +res-sema+   #x60001000)
(defconstant +tmr+        #x60005000)
(defconstant +car+        #x60006000)
(defconstant +flow+       #x60007000)
(defconstant +sb+         #x6000C000)
(defconstant +pmc+        #x7000E400)
(defconstant +tzram+      #x7C010000)

;; DRAM layout
(defconstant +el1-code+   #x80010000)
(defconstant +vbar-el1+   #x80011000)
(defconstant +sp-el1+     #x80018000)
(defconstant +shared+     #x80020000)

(defconstant +secret0+    #xA5C35A3C)
(defconstant +secret1+    #x5A3CC3A5)
(defconstant +scratch-rw+ #xCAFEBABE)
(defconstant +inbox-val+  #x12345678)
(defconstant +outbox-val+ #x87654321)
(defconstant +done-mark+  #xCAFE1230)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-msr-vbar-el1 (rt)
  (declare (type u32 rt))
  (logior #xD518C000 rt))
(defun a64-msr-hcr-el2 (rt)
  (declare (type u32 rt))
  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E4020 rt))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))

(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)
(defconstant +insn-daifclr+ #xD50342FF) ; MSR DAIFClr, #2 (unmask IRQ)

(defparameter *emit-pc* 0)

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (declare (type u32 hi))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 1 val)
  (emit (a64-strw 1 base-reg off)))

(defun emit-el1-vectors ()
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i 16) do
      (emit-at (+ +vbar-el1+ (* i #x80)))
      (if (= i 5)
          ;; VBAR_EL1 + 0x280: Current EL SPx IRQ -> handle TMR1 SPI 0 (INTID 32)
          (progn
            (emit-imm32 28 +gicc+)
            (emit-imm32 29 +shared+)
            (emit (a64-ldrw 27 28 #x0C))      ; w27 = GICC_IAR
            (emit (a64-strw 27 29 #x30))      ; [shared+30] = INTID (32)
            (emit (a64-ldrw 26 29 #x34))
            (emit (a64-addw-imm 26 26 1))
            (emit (a64-strw 26 29 #x34))      ; [shared+34] = IRQ count
            (emit-imm32 26 +tmr+)
            (emit-imm32 25 #x40000000)
            (emit (a64-strw 25 26 #x04))      ; W1C TMR1_PCR bit 30
            (emit (a64-strw 27 28 #x10))      ; GICC_EOIR
            (emit +insn-eret+))
          ;; Unexpected fault/interrupt vector: increment [shared+04] and halt
          (progn
            (emit-imm32 28 +shared+)
            (emit (a64-ldrw 29 28 #x04))
            (emit (a64-addw-imm 29 29 1))
            (emit (a64-strw 29 28 #x04))
            (emit +insn-wfi+)))
      (setq i (+ i 1)))))

(defun emit-el3-entry ()
  ;; x19 = +pmc+, x20 = +shared+, x21 = +gicd+, x22 = +gicc+
  (emit-at +tzram+)
  (emit-imm32 19 +pmc+)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +gicd+)
  (emit-imm32 22 +gicc+)

  ;; 1) Write secret payloads to PMC_SECURE_SCRATCH0/1 and leave PMC_SCRATCH0 unlocked
  (emit-mmio-w32 19 #x0B0 +secret0+)
  (emit-mmio-w32 19 #x0B4 +secret1+)
  (emit-mmio-w32 19 #x050 #x11223344)

  ;; 2) Lock SECURE_SCRATCH0 (W+R: bits 1:0 = #b11) and SECURE_SCRATCH1 (W-only: bit 2 = 1)
  (emit-mmio-w32 19 #x2C4 #x07)
  ;; Attempt to clear sticky lock in EL3 (must remain #x07)
  (emit-mmio-w32 19 #x2C4 #x00)
  (emit (a64-ldrw 2 19 #x2C4))
  (emit (a64-strw 2 20 #x08))          ; [shared+08] = PMC_SEC_DISABLE2 (#x07)

  ;; 3) Configure GICv2 for TMR1 SPI 0 (INTID 32, Group 1, target CPU 0)
  (emit-mmio-w32 21 #x084 #xFFFFFFFF)  ; GICD_IGROUPR1 = all Group 1
  (emit-mmio-w32 21 #x104 #x00000001)  ; GICD_ISENABLER1 = bit 0 (INTID 32)
  (emit-mmio-w32 21 #x820 #x00000001)  ; GICD_ITARGETSR8 = CPU 0
  (emit-mmio-w32 21 #x000 #x00000003)  ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 22 #x004 #x000000FF)  ; GICC_PMR = 0xFF
  (emit-mmio-w32 22 #x000 #x00000003)  ; GICC_CTLR = EnableGrp0 | EnableGrp1 (Secure view)

  ;; 4) Set HCR_EL2.RW=1 and drop to NS EL1h at +el1-code+
  (emit-imm32 1 #x80000000)
  (emit (a64-msr-hcr-el2 1))
  (emit-imm32 1 #x501)                 ; SCR_EL3: RW=1, HCE=1, NS=1
  (emit (a64-msr-scr-el3 1))
  (emit-imm32 1 #x3C5)                 ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 1))
  (emit-imm32 1 +el1-code+)
  (emit (a64-msr-elr-el3 1))
  (emit +insn-eret+))

(defun emit-el1-code ()
  (emit-at +el1-code+)
  (emit-imm32 1 +vbar-el1+)
  (emit (a64-msr-vbar-el1 1))
  (emit-imm32 1 +sp-el1+)
  (emit (a64-mov-sp 1))

  ;; 1) Verify PMC sticky locks from NS EL1h
  (emit-mmio-w32 19 #x0B0 #xDEADBEEF)  ; ignored (W+R locked)
  (emit (a64-ldrw 2 19 #x0B0))
  (emit (a64-strw 2 20 #x0C))          ; [shared+0C] = 0 (read-locked)

  (emit-mmio-w32 19 #x0B4 #xDEADBEEF)  ; ignored (W-locked)
  (emit (a64-ldrw 2 19 #x0B4))
  (emit (a64-strw 2 20 #x10))          ; [shared+10] = +secret1+

  (emit-mmio-w32 19 #x050 +scratch-rw+)
  (emit (a64-ldrw 2 19 #x050))
  (emit (a64-strw 2 20 #x14))          ; [shared+14] = +scratch-rw+

  ;; 2) Exercise RES_SEMA (#x60001000) SET/STA/CLR + INBOX/OUTBOX
  (emit-imm32 23 +res-sema+)
  (emit-mmio-w32 23 #x04 #x05)         ; SHRD_SMP_SET = #b0101
  (emit (a64-ldrw 2 23 #x00))
  (emit (a64-strw 2 20 #x18))          ; [shared+18] = 5
  (emit-mmio-w32 23 #x08 #x01)         ; SHRD_SMP_CLR = #b0001
  (emit (a64-ldrw 2 23 #x00))
  (emit (a64-strw 2 20 #x1C))          ; [shared+1C] = 4
  (emit-mmio-w32 23 #x10 +inbox-val+)  ; SHRD_INBOX
  (emit (a64-ldrw 2 23 #x10))
  (emit (a64-strw 2 20 #x20))          ; [shared+20] = +inbox-val+
  (emit-mmio-w32 23 #x20 +outbox-val+) ; SHRD_OUTBOX
  (emit (a64-ldrw 2 23 #x20))
  (emit (a64-strw 2 20 #x24))          ; [shared+24] = +outbox-val+

  ;; 3) Capture TMRUS_CNTR_1US, arm TMR1 one-shot for 10 us, unmask IRQ, WFI
  (emit-imm32 24 +tmr+)
  (emit (a64-ldrw 2 24 #x10))
  (emit (a64-strw 2 20 #x28))          ; [shared+28] = TMRUS before
  (emit-mmio-w32 24 #x00 #x80000009)   ; TMR1_PTV: EN=1, PER=0, PTV=9 (10 us)
  (emit +insn-daifclr+)
  (emit-mmio-w32 20 #x40 1)            ; [shared+40] = ready for soc-advance
  ;; Spin until VBAR_EL1+0x280 IRQ handler records TMR1 SPI 0 in [shared+34]
  (emit (a64-ldrw 2 20 #x34))
  (emit (logior #x34000000 (ash (logand -1 #x7FFFF) 5) 2)) ; CBZ w2, -1 (re-read [shared+34])

  ;; 4) After TMR1 IRQ returns: record TMRUS_CNTR_1US and completion marker
  (emit (a64-ldrw 2 24 #x10))
  (emit (a64-strw 2 20 #x2C))          ; [shared+2C] = TMRUS after
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 20 #x00))          ; [shared+00] = +done-mark+
  (emit +insn-wfi+))

(defun test-pmc-sema-tmr-lock ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  ;; Emit Secure EL3 entry and NS EL1h vectors/code
  (emit-el3-entry)
  (emit-el1-vectors)
  (emit-el1-code)

  ;; Power on Core 0 at +tzram+ (Secure EL3)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Run Core 0 until NS EL1h signals ready for TMR1 advance
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 500) (= (r32 (+ +shared+ #x40)) 0)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  ;; Advance SoC time by 20 us to fire TMR1 (10 us one-shot -> SPI 0 / INTID 32)
  (soc-advance 20)

  ;; Run Core 0 through VBAR_EL1+0x280 IRQ handler until completion marker
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 500) (/= (r32 +shared+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  (check "completion marker set with zero unexpected EL1 faults"
         (list (r32 +shared+) (r32 (+ +shared+ #x04)))
         (list +done-mark+ 0))

  (check "sticky PMC_SEC_DISABLE2 cannot be cleared even in Secure EL3"
         (r32 (+ +shared+ #x08))
         #x07)

  (check "locked PMC_SECURE_SCRATCH0/1 enforced while unlocked PMC_SCRATCH0 is R/W"
         (list (r32 (+ +shared+ #x0C))
               (r32 (+ +shared+ #x10))
               (r32 (+ +shared+ #x14)))
         (list 0 +secret1+ +scratch-rw+))

  (check "RES_SEMA SET/STA/CLR and INBOX/OUTBOX round-trip matched"
         (list (r32 (+ +shared+ #x18))
               (r32 (+ +shared+ #x1C))
               (r32 (+ +shared+ #x20))
               (r32 (+ +shared+ #x24)))
         (list #x05 #x04 +inbox-val+ +outbox-val+))

  (check "TMRUS_CNTR_1US advanced 20 us and TMR1 SPI 0 (INTID 32) delivered via GICv2"
         (list (- (r32 (+ +shared+ #x2C)) (r32 (+ +shared+ #x28)))
               (r32 (+ +shared+ #x30))
               (r32 (+ +shared+ #x34))
               (gic-irq sys.nx.soc::*gic* 0))
         '(20 32 1 0))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-pmc-sema-tmr-lock)
(format t "nx_ccplex_pmc_sema_tmr_lock: all passed~%")
