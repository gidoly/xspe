;;;; ccplex_smp_timers_ppi.lisp - Slice 119: CCPLEX 4-core SMP Generic Timer Matrix:
;;;;   - EL3 writes CNTFRQ_EL0 = 19200000 on Cores 0..3 (resets to 0).
;;;;   - Per-core banked GICD_IGROUPR0 / GICD_ISENABLER0 + GICC_CTLR / GICC_PMR.
;;;;   - Core 0: CNTP (PPI 30) short TVAL -> WFI wake -> ACK/EOI -> mask CTL.
;;;;   - Core 1: CNTV (PPI 27) with CNTVOFF_EL2 = 1000 -> verifies CNTPCT-CNTVCT == 1000
;;;;     and PPI 27 ACK/EOI + CNTV_CTL_EL0 masked.
;;;;   - Core 2: CNTP (PPI 30) armed with IMASK=1 while DAIF.I=0 -> verifies no IRQ
;;;;     while masked (even after SysCtr0 advances past TVAL), then unmasks IMASK=0
;;;;     and verifies PPI 30 fires cleanly and is ACK/EOI'd.
;;;;   - Core 3: CNTV (PPI 27) with distinct CNTVOFF_EL2 = 2500 -> verifies independent
;;;;     per-core virtual counter + PPI 27 delivery.
;;;;   - Zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+           #xFFFFFFFF)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C000)
(defconstant +pmc+           #x7000E400)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +sysctr+        #x700F0000)
(defconstant +tzram+         #x7C010000)
(defconstant +tzram-sec+     #x7C010100)

;; DRAM layout (NS EL1h code, per-core VBAR/SP, shared state)
(defconstant +el1-core0+     #x80010000)
(defconstant +el1-sec+       #x80010200)
(defconstant +el1-core1+     #x80010400)
(defconstant +el1-core2+     #x80010500)
(defconstant +el1-core3+     #x80010600)
(defconstant +vbar-base+     #x80012000)
(defconstant +sp-base+       #x80018000)
(defconstant +shared+        #x80020000)

(defconstant +cntfrq-hz+     19200000)
(defconstant +cntvoff-core1+ 1000)
(defconstant +cntvoff-core3+ 2500)
(defconstant +ppi-cntv+      27)
(defconstant +ppi-cntp+      30)
(defconstant +done-base+     #xCAFE0000)

(defun w32-mmio (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

;; Minimal AArch64 instruction encoders (verified against src/isa/arm/a64/sreg.lisp)
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strw-reg (rt rn rm)
  (logior #xB8206800 (ash rm 16) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw-reg (rt rn rm)
  (logior #xB8606800 (ash rm 16) (ash rn 5) rt))
(defun a64-mrs-mpidr (rt)     (logior #xD53800A0 rt))
(defun a64-mrs-cntfrq (rt)    (logior #xD53BE000 rt))
(defun a64-mrs-cntpct (rt)    (logior #xD53BE020 rt))
(defun a64-mrs-cntvct (rt)    (logior #xD53BE040 rt))
(defun a64-msr-cntfrq (rt)    (logior #xD51BE000 rt))
(defun a64-msr-cntvoff (rt)   (logior #xD51CE060 rt))
(defun a64-msr-hcr-el2 (rt)   (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)   (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)   (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt)  (logior #xD518C000 rt))
(defun a64-msr-cntp-tval (rt) (logior #xD51BE200 rt))
(defun a64-msr-cntp-ctl (rt)  (logior #xD51BE220 rt))
(defun a64-msr-cntv-tval (rt) (logior #xD51BE300 rt))
(defun a64-msr-cntv-ctl (rt)  (logior #xD51BE320 rt))
(defun a64-mov-sp (rt)        (logior #x9100001F (ash rt 5)))
(defun a64-and-imm3 (rd rn)   (logior #x12000400 (ash rn 5) rd))
(defun a64-lsl2 (rd rn)       (logior #x531E7400 (ash rn 5) rd))
(defun a64-lsl11 (rd rn)      (logior #x53155000 (ash rn 5) rd))
(defun a64-lsl12 (rd rn)      (logior #x53144C00 (ash rn 5) rd))
(defun a64-add-reg (rd rn rm) (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-add-imm (rd rn i)  (logior #x11000000 (ash (logand i #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-x (rd rn rm)   (logior #xCB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-imm (rn i)     (logior #x7100001F (ash (logand i #xFFF) 10) (ash rn 5)))
(defun a64-ldxr (rt rn)       (logior #x885F7C00 (ash rn 5) rt))
(defun a64-stxr (rs rt rn)    (logior #x88007C00 (ash rs 16) (ash rn 5) rt))
(defun a64-cbnz (rt off)      (logior #x35000000 (ash (logand off #x7FFFF) 5) rt))
(defun a64-b (off)            (logior #x14000000 (logand off #x3FFFFFF)))
(defun a64-bcond (cond off)   (logior #x54000000 (ash (logand off #x7FFFF) 5) (logand cond #xF)))

(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)
(defconstant +insn-daifclr+ #xD50342FF) ; MSR DAIFClr, #2 (unmask IRQ)
(defconstant +insn-b-self+  #x14000000)

(defvar *emit-pc* 0)
(defvar *emit-dram-p* nil)

(defun emit-at (addr dram-p)
  (setq *emit-pc* addr *emit-dram-p* dram-p))

(defun emit (insn)
  (if *emit-dram-p*
      (dev-dma-write32 *emit-pc* insn)
      (w32-mmio *emit-pc* insn))
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-b-to (target)
  (emit (a64-b (ash (- target *emit-pc*) -2))))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-drop-ns-el1h (target-pa)
  (emit-imm32 15 #x80000000)             ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 15))
  (emit-imm32 15 #x00000401)             ; SCR_EL3.RW=1 | NS=1
  (emit (a64-msr-scr-el3 15))
  (emit-imm32 15 #x000003C5)             ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 15))
  (emit-imm32 15 target-pa)
  (emit (a64-msr-elr-el3 15))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (emit (a64-ldxr val-reg addr-reg))
  (emit (a64-add-imm val-reg val-reg 1))
  (emit (a64-stxr status-reg val-reg addr-reg))
  (emit (a64-cbnz status-reg -3)))

(defun emit-core0-el3 ()
  (emit-at +tzram+ nil)
  ;; Set CNTFRQ_EL0 = 19.2 MHz on Core 0 (resets to 0)
  (emit-imm32 9 +cntfrq-hz+)
  (emit (a64-msr-cntfrq 9))
  ;; Configure GIC-400 Distributor (EnableGrp0|EnableGrp1) and Core 0 Group 1 PPIs
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; GICD_CTLR = 3
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x080))           ; GICD_IGROUPR0 = all Group 1 (banked CPU 0)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  ;; Stage secondary EL3 reset vector
  (emit-imm32 11 +sb+)
  (emit-imm32 9 +tzram-sec+)
  (emit (a64-strw 9 11 #x230))           ; SB_AA64_RESET_LOW
  (emit-imm32 9 0)
  (emit (a64-strw 9 11 #x234))           ; SB_AA64_RESET_HIGH
  ;; Power on CE1 (9), CE2 (10), CE3 (11)
  (emit-imm32 12 +pmc+)
  (dolist (part '(9 10 11))
    (emit-imm32 9 (logior #x100 part))
    (emit (a64-strw 9 12 #x030)))        ; PMC_PWRGATE_TOGGLE
  ;; Release Cores 1..3 via CAR RST_CPUG_CMPLX_CLR
  (emit-imm32 13 +car+)
  (emit-imm32 9 (logior #xE (ash #xE 16)))
  (emit (a64-strw 9 13 #x454))
  ;; Drop Core 0 to NS EL1h in DRAM
  (emit-drop-ns-el1h +el1-core0+))

(defun emit-sec-el3 ()
  (emit-at +tzram-sec+ nil)
  ;; Set CNTFRQ_EL0 = 19.2 MHz on secondary core (resets to 0)
  (emit-imm32 9 +cntfrq-hz+)
  (emit (a64-msr-cntfrq 9))
  ;; Assign each secondary core's banked SGIs/PPIs to Group 1 before dropping to NS
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x080))           ; GICD_IGROUPR0 = all Group 1 (banked CPU n)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  ;; Set distinct CNTVOFF_EL2 for Core 1 (1000) and Core 3 (2500)
  (emit (a64-mrs-mpidr 0))
  (emit (a64-and-imm3 1 0))
  (emit (a64-cmp-imm 1 1))
  (emit (a64-bcond 1 3))                 ; if core != 1, skip 2 insns (+1,+2 -> +3)
  (emit-imm32 9 +cntvoff-core1+)         ; +1 (1 insn, fits in movz)
  (emit (a64-msr-cntvoff 9))             ; +2
  (emit (a64-cmp-imm 1 3))               ; +3
  (emit (a64-bcond 1 3))                 ; if core != 3, skip 2 insns (+1,+2 -> +3)
  (emit-imm32 9 +cntvoff-core3+)         ; +1 (1 insn, fits in movz)
  (emit (a64-msr-cntvoff 9))             ; +2
  (emit-drop-ns-el1h +el1-sec+))

(defun emit-core0-el1 ()
  (emit-at +el1-core0+ t)
  ;; Install Core 0 VBAR_EL1 and SP_EL1
  (emit-imm32 15 +vbar-base+)
  (emit (a64-msr-vbar-el1 15))
  (emit-imm32 15 +sp-base+)
  (emit (a64-mov-sp 15))
  ;; Record CNTFRQ_EL0 to +shared+ + #x00
  (emit-imm32 3 +shared+)
  (emit (a64-mrs-cntfrq 0))
  (emit (a64-strw 0 3 #x00))
  ;; Enable Core 0 GIC-400 CPU interface and banked PPI 30 (CNTP)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))            ; GICC_CTLR = 1 (Group 1)
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 (ash 1 +ppi-cntp+))
  (emit (a64-strw 9 10 #x100))           ; GICD_ISENABLER0 (banked CPU 0)
  ;; Wait until all 3 secondary cores are ready
  (emit (a64-ldrw 6 3 #x20))
  (emit (a64-cmp-imm 6 3))
  (emit (a64-bcond 1 -2))                ; B.NE -2
  ;; Arm CNTP (PPI 30) with short TVAL=100 and unmask IRQ before WFI
  (emit-imm32 9 100)
  (emit (a64-msr-cntp-tval 9))
  (emit-imm32 9 1)
  (emit (a64-msr-cntp-ctl 9))
  (emit +insn-daifclr+)
  (emit +insn-wfi+)
  ;; After CNTP PPI 30 wakes Core 0, write completion marker and park
  (emit-imm32 9 +done-base+)
  (emit (a64-strw 9 3 #x80))
  (emit +insn-b-self+))

(defun emit-core0-irq ()
  ;; VBAR_EL1 + 0x280: keep <= 0x80 bytes, preserve x0..x3, end with ERET
  (emit-at (+ +vbar-base+ #x280) t)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 +shared+)
  (emit (a64-ldrw 11 8 #x00C))           ; w11 = GICC_IAR
  (emit (a64-strw 11 9 #x40))            ; record Core 0 IAR
  (emit (a64-ldrw 12 9 #x60))
  (emit (a64-add-imm 12 12 1))
  (emit (a64-strw 12 9 #x60))            ; Core 0 IRQ count += 1
  (emit-imm32 12 3)
  (emit (a64-msr-cntp-ctl 12))           ; mask CNTP (ENABLE=1, IMASK=1)
  (emit (a64-strw 11 8 #x010))           ; GICC_EOIR
  (emit +insn-eret+))

(defun emit-sec-el1 ()
  (emit-at +el1-sec+ t)
  ;; x0 = MPIDR_EL1, w1 = core_id (1..3), w2 = core_id * 4
  (emit (a64-mrs-mpidr 0))
  (emit (a64-and-imm3 1 0))
  (emit (a64-lsl2 2 1))
  ;; Install per-core VBAR_EL1 = +vbar-base+ + core_id * #x800
  (emit (a64-lsl11 4 1))
  (emit-imm32 15 +vbar-base+)
  (emit (a64-add-reg 15 15 4))
  (emit (a64-msr-vbar-el1 15))
  ;; Install per-core SP_EL1 = +sp-base+ + core_id * #x1000
  (emit (a64-lsl12 4 1))
  (emit-imm32 15 +sp-base+)
  (emit (a64-add-reg 15 15 4))
  (emit (a64-mov-sp 15))
  ;; Record CNTFRQ_EL0 to +shared+ + core_id * 4
  (emit-imm32 3 +shared+)
  (emit (a64-mrs-cntfrq 4))
  (emit (a64-strw-reg 4 3 2))
  ;; Enable per-core GIC-400 CPU interface
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))            ; GICC_CTLR = 1 (Group 1)
  ;; Dispatch per core
  (emit (a64-cmp-imm 1 1))
  (emit (a64-bcond 1 2))
  (emit-b-to +el1-core1+)
  (emit (a64-cmp-imm 1 2))
  (emit (a64-bcond 1 2))
  (emit-b-to +el1-core2+)
  (emit-b-to +el1-core3+))

(defun emit-core1-el1 ()
  ;; Core 1: CNTV (PPI 27) with CNTVOFF_EL2 = 1000
  (emit-at +el1-core1+ t)
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 (ash 1 +ppi-cntv+))
  (emit (a64-strw 9 10 #x100))           ; GICD_ISENABLER0 (banked CPU 1)
  ;; Verify CNTVCT_EL0 = CNTPCT_EL0 - CNTVOFF_EL2
  (emit (a64-mrs-cntpct 4))
  (emit (a64-mrs-cntvct 5))
  (emit (a64-sub-x 6 4 5))
  (emit (a64-strw 6 3 #x10))             ; store diff at +shared+ + #x10
  ;; Arm CNTV (PPI 27) with short TVAL=120
  (emit-imm32 9 120)
  (emit (a64-msr-cntv-tval 9))
  (emit-imm32 9 1)
  (emit (a64-msr-cntv-ctl 9))
  ;; Unmask IRQ, signal ready, wait in WFI
  (emit +insn-daifclr+)
  (emit-imm32 5 (+ +shared+ #x20))
  (emit-atomic-inc 5 6 7)
  (emit +insn-wfi+)
  ;; Write completion marker and park
  (emit-imm32 9 (+ +done-base+ 1))
  (emit (a64-strw 9 3 #x84))
  (emit +insn-b-self+))

(defun emit-core2-el1 ()
  ;; Core 2: CNTP (PPI 30) with IMASK=1 first, then unmask IMASK=0
  (emit-at +el1-core2+ t)
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 (ash 1 +ppi-cntp+))
  (emit (a64-strw 9 10 #x100))           ; GICD_ISENABLER0 (banked CPU 2)
  ;; Arm CNTP (PPI 30) with TVAL=50 and IMASK=1 (CTL=3)
  (emit-imm32 9 50)
  (emit (a64-msr-cntp-tval 9))
  (emit-imm32 9 3)
  (emit (a64-msr-cntp-ctl 9))
  ;; Unmask PSTATE.I (DAIF.I=0) and signal ready
  (emit +insn-daifclr+)
  (emit-imm32 5 (+ +shared+ #x20))
  (emit-atomic-inc 5 6 7)
  ;; Spin waiting for harness to set +shared+ + #x28 = 1 (after SysCtr0 advances past TVAL=50)
  (emit (a64-ldrw 6 3 #x28))
  (emit (a64-cmp-imm 6 1))
  (emit (a64-bcond 1 -2))                ; B.NE -2
  ;; Now unmask CNTP (IMASK=0 -> CTL=1); timer is already expired so PPI 30 fires immediately
  (emit-imm32 9 1)
  (emit (a64-msr-cntp-ctl 9))
  (emit +insn-isb+)
  ;; Spin until IRQ handler records PPI 30 before writing completion marker
  (emit (a64-ldrw 9 3 #x68))
  (emit (a64-cmp-imm 9 1))
  (emit (a64-bcond 1 -2))                ; B.NE -2
  ;; Write completion marker and park
  (emit-imm32 9 (+ +done-base+ 2))
  (emit (a64-strw 9 3 #x88))
  (emit +insn-b-self+))

(defun emit-core3-el1 ()
  ;; Core 3: CNTV (PPI 27) with CNTVOFF_EL2 = 2500
  (emit-at +el1-core3+ t)
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 (ash 1 +ppi-cntv+))
  (emit (a64-strw 9 10 #x100))           ; GICD_ISENABLER0 (banked CPU 3)
  ;; Verify CNTVCT_EL0 = CNTPCT_EL0 - CNTVOFF_EL2
  (emit (a64-mrs-cntpct 4))
  (emit (a64-mrs-cntvct 5))
  (emit (a64-sub-x 6 4 5))
  (emit (a64-strw 6 3 #x14))             ; store diff at +shared+ + #x14
  ;; Arm CNTV (PPI 27) with short TVAL=150
  (emit-imm32 9 150)
  (emit (a64-msr-cntv-tval 9))
  (emit-imm32 9 1)
  (emit (a64-msr-cntv-ctl 9))
  ;; Unmask IRQ, signal ready, wait in WFI
  (emit +insn-daifclr+)
  (emit-imm32 5 (+ +shared+ #x20))
  (emit-atomic-inc 5 6 7)
  (emit +insn-wfi+)
  ;; Write completion marker and park
  (emit-imm32 9 (+ +done-base+ 3))
  (emit (a64-strw 9 3 #x8C))
  (emit +insn-b-self+))

(defun emit-sec-irq (core-id virtual-p)
  ;; VBAR_EL1 + 0x280: keep <= 0x80 bytes, preserve x0..x3, end with ERET
  (emit-at (+ +vbar-base+ (* core-id #x800) #x280) t)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 +shared+)
  (emit (a64-ldrw 11 8 #x00C))           ; w11 = GICC_IAR
  (emit (a64-strw 11 9 (+ #x40 (* core-id 4))))
  (emit (a64-ldrw 12 9 (+ #x60 (* core-id 4))))
  (emit (a64-add-imm 12 12 1))
  (emit (a64-strw 12 9 (+ #x60 (* core-id 4))))
  (emit-imm32 12 3)
  (if virtual-p
      (emit (a64-msr-cntv-ctl 12))       ; mask CNTV (ENABLE=1, IMASK=1)
      (emit (a64-msr-cntp-ctl 12)))      ; mask CNTP (ENABLE=1, IMASK=1)
  (emit (a64-strw 11 8 #x010))           ; GICC_EOIR
  (emit +insn-eret+))

(defun test-ccplex-smp-timers-ppi ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (w32-mmio +sysctr+ 1)
  ;; Clear shared DRAM block
  (dotimes (i 48)
    (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  ;; Stage EL3 code in TZRAM and NS EL1h code + per-core VBAR vectors in DRAM
  (emit-core0-el3)
  (emit-sec-el3)
  (emit-core0-el1)
  (emit-core0-irq)
  (emit-sec-el1)
  (emit-core1-el1)
  (emit-core2-el1)
  (emit-core3-el1)
  (emit-sec-irq 1 t)
  (emit-sec-irq 2 nil)
  (emit-sec-irq 3 t)
  ;; Power Core 0 partitions (CRAIL=0, C0NC=15, CE0=14) and release Core 0
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)          ; FLOW_CTLR_RAM_REPAIR
  (w32-mmio (+ +sb+ #x230) +tzram+)      ; SB_AA64_RESET_LOW
  (w32-mmio (+ +sb+ #x234) 0)            ; SB_AA64_RESET_HIGH
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  ;; Run until all 4 cores are online in NS EL1h and secondary ready == 3
  (dotimes (i 250) (ccplex-step))
  (check "all four cores online at NS EL1h with CNTFRQ_EL0 = 19200000"
         (list (loop for n below 4 collect (a64-el (aref *ccplex* n)))
               (loop for n below 4 collect (dev-dma-read32 (+ +shared+ (* n 4)))))
         '((1 1 1 1) (19200000 19200000 19200000 19200000)))
  (check "cores 0, 1, 3 in WFI and secondary ready counter is 3"
         (list (loop for n in '(0 1 3) collect (a64-wait (aref *ccplex* n)))
               (dev-dma-read32 (+ +shared+ #x20)))
         '((1 1 1) 3))
  (check "cores 1 and 3 see distinct CNTPCT - CNTVCT matching CNTVOFF_EL2"
         (list (dev-dma-read32 (+ +shared+ #x10))
               (dev-dma-read32 (+ +shared+ #x14)))
         (list +cntvoff-core1+ +cntvoff-core3+))
  ;; Advance SysCtr0 by 10 us (192 ticks >= 150, 120, 100, 50).
  ;; Cores 0, 1, 3 fire PPI 30 / 27 / 27; Core 2 MUST NOT fire while IMASK=1.
  (soc-advance 10)
  (dotimes (i 200) (ccplex-step))
  (check "cores 0, 1, 3 fired PPI 30/27/27 while core 2 stayed silent under IMASK=1"
         (list (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x60 (* n 4))))
               (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x40 (* n 4)))))
         '((1 1 0 1) (30 27 0 27)))
  ;; Release Core 2 spin flag so it unmasks CNTP IMASK=0 and receives PPI 30
  (dev-dma-write32 (+ +shared+ #x28) 1)
  (dotimes (i 200) (ccplex-step))
  (check "core 2 fired PPI 30 after unmasking IMASK=0"
         (list (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x60 (* n 4))))
               (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x40 (* n 4)))))
         '((1 1 1 1) (30 27 30 27)))
  (check "all four cores wrote completion markers"
         (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x80 (* n 4))))
         '(#xCAFE0000 #xCAFE0001 #xCAFE0002 #xCAFE0003))
  (check "all GIC IRQ lines deasserted after GICC_EOIR"
         (loop for n below 4 collect (gic-irq sys.nx.soc::*gic* n))
         '(0 0 0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_smp_timers_ppi: all passed~%"))

(test-ccplex-smp-timers-ppi)
