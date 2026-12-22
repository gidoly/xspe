;;;; ccplex_4core_smp_timer_sgi.lisp - T210 CCPLEX 4-core SMP EL3 -> NS EL1h bringup:
;;;; PMC powergate + CAR reset release + SB_AA64_RESET_LOW/HIGH for Cores 0..3,
;;;; per-core MPIDR_EL1 / VBAR_EL1 / SP_EL1 / GIC-400 Group 1 CPU interface setup
;;;; with DAIFClr #2, ARMv8 Generic Timer (CNTP PPI 30) IRQ on Core 0 waking from WFI,
;;;; GICD_SGIR broadcast waking Cores 1..3 from WFI with GICC_IAR/EOIR and LDXR/STXR counters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+       #xFFFFFFFF)
(defconstant +car+       #x60006000)
(defconstant +flow+      #x60007000)
(defconstant +sb+        #x6000C000)
(defconstant +pmc+       #x7000E400)
(defconstant +gicd+      #x50041000)
(defconstant +gicc+      #x50042000)
(defconstant +sysctr+    #x700F0000)
(defconstant +tzram+     #x7C010000)
(defconstant +tzram-sec+ #x7C010100)

;; DRAM layout (NS EL1h code, per-core VBAR/SP, shared state)
(defconstant +el1-core0+ #x80010000)
(defconstant +el1-sec+   #x80010200)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

(defconstant +sgi-id+    5)
(defconstant +ppi-cntp+  30)
(defconstant +done-base+ #xCAFE0000)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))

;; Minimal AArch64 instruction encoders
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
(defun a64-msr-hcr-el2 (rt)   (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)   (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)   (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt)  (logior #xD518C000 rt))
(defun a64-msr-cntp-tval (rt) (logior #xD51BE200 rt))
(defun a64-msr-cntp-ctl (rt)  (logior #xD51BE220 rt))
(defun a64-mov-sp (rt)        (logior #x9100001F (ash rt 5)))
(defun a64-and-imm3 (rd rn)   (logior #x12000400 (ash rn 5) rd))
(defun a64-and-imm3ff (rd rn) (logior #x12002400 (ash rn 5) rd))
(defun a64-lsl2 (rd rn)       (logior #x531E7400 (ash rn 5) rd))
(defun a64-lsl11 (rd rn)      (logior #x53155000 (ash rn 5) rd))
(defun a64-lsl12 (rd rn)      (logior #x53144C00 (ash rn 5) rd))
(defun a64-add-reg (rd rn rm) (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-add-imm (rd rn i)  (logior #x11000000 (ash (logand i #xFFF) 10) (ash rn 5) rd))
(defun a64-orr-reg (rd rn rm) (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-imm (rn i)     (logior #x7100001F (ash (logand i #xFFF) 10) (ash rn 5)))
(defun a64-ldxr (rt rn)       (logior #x885F7C00 (ash rn 5) rt))
(defun a64-stxr (rs rt rn)    (logior #x88007C00 (ash rs 16) (ash rn 5) rt))
(defun a64-cbnz (rt off)      (logior #x35000000 (ash (logand off #x7FFFF) 5) rt))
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
  ;; Configure GIC-400 Distributor (EnableGrp0|EnableGrp1) and Core 0 Group 1 SGIs/PPIs
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; GICD_CTLR = 3
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x080))           ; GICD_IGROUPR0 = all Group 1 (banked CPU 0)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF (Secure unlocks NS PMR writes)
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
  ;; Assign each secondary core's banked SGIs/PPIs to Group 1 before dropping to NS
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x080))           ; GICD_IGROUPR0 = all Group 1 (banked CPU n)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF (Secure unlocks NS PMR writes)
  (emit-drop-ns-el1h +el1-sec+))

(defun emit-core0-el1 ()
  (emit-at +el1-core0+ t)
  ;; Publish Core 0 MPIDR_EL1 into shared DRAM
  (emit (a64-mrs-mpidr 0))
  (emit-imm32 3 +shared+)
  (emit (a64-strw 0 3 #x00))
  ;; Install Core 0 VBAR_EL1 and SP_EL1
  (emit-imm32 15 +vbar-base+)
  (emit (a64-msr-vbar-el1 15))
  (emit-imm32 15 +sp-base+)
  (emit (a64-mov-sp 15))
  ;; Enable Core 0 GIC-400 CPU interface and SGI 5 / PPI 30
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))            ; GICC_CTLR = 1 (Group 1)
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 (logior (ash 1 +sgi-id+) (ash 1 +ppi-cntp+)))
  (emit (a64-strw 9 10 #x100))           ; GICD_ISENABLER0
  ;; Wait until all 3 secondary cores are ready in NS EL1h
  (emit (a64-ldrw 6 3 #x20))
  (emit (a64-cmp-imm 6 3))
  (emit (a64-bcond 1 -2))                ; B.NE -2
  ;; Arm ARMv8 Generic Timer (CNTP PPI 30) and unmask IRQ before WFI
  (emit-imm32 9 100)
  (emit (a64-msr-cntp-tval 9))
  (emit-imm32 9 1)
  (emit (a64-msr-cntp-ctl 9))
  (emit +insn-daifclr+)
  (emit +insn-wfi+)
  ;; After CNTP PPI 30 wakes Core 0, send SGI 5 to Cores 1, 2, 3
  (emit-imm32 9 (logior (ash #xE 16) +sgi-id+))
  (emit (a64-strw 9 10 #xF00))           ; GICD_SGIR
  ;; Wait until all 3 secondary cores acknowledge SGI 5
  (emit (a64-ldrw 6 3 #x24))
  (emit (a64-cmp-imm 6 3))
  (emit (a64-bcond 1 -2))                ; B.NE -2
  ;; Write completion marker and park
  (emit-imm32 9 +done-base+)
  (emit (a64-strw 9 3 #x80))
  (emit +insn-b-self+))

(defun emit-core0-irq ()
  (emit-at (+ +vbar-base+ #x280) t)
  (emit-imm32 8 +gicc+)
  (emit-imm32 3 +shared+)
  (emit (a64-ldrw 11 8 #x00C))           ; w11 = GICC_IAR
  (emit (a64-strw 11 3 #x40))            ; record Core 0 IAR
  (emit (a64-ldrw 12 3 #x60))
  (emit (a64-add-imm 12 12 1))
  (emit (a64-strw 12 3 #x60))            ; Core 0 IRQ count += 1
  (emit-imm32 12 3)
  (emit (a64-msr-cntp-ctl 12))           ; mask CNTP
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
  ;; Publish MPIDR_EL1 into shared DRAM
  (emit-imm32 3 +shared+)
  (emit (a64-strw-reg 0 3 2))
  ;; Enable per-core GIC-400 CPU interface and SGI 5 / PPI 30
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))            ; GICC_CTLR = 1 (Group 1)
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 (logior (ash 1 +sgi-id+) (ash 1 +ppi-cntp+)))
  (emit (a64-strw 9 10 #x100))           ; GICD_ISENABLER0
  ;; Unmask IRQ and atomically signal ready before entering WFI
  (emit +insn-daifclr+)
  (emit-imm32 5 (+ +shared+ #x20))
  (emit-atomic-inc 5 6 7)
  (emit +insn-wfi+)
  ;; After SGI 5 wakes core, write per-core completion marker and park
  (emit-imm32 9 +done-base+)
  (emit (a64-orr-reg 9 9 1))
  (emit-imm32 12 (+ +shared+ #x80))
  (emit (a64-strw-reg 9 12 2))
  (emit +insn-b-self+))

(defun emit-sec-irq (core-id)
  (emit-at (+ +vbar-base+ (* core-id #x800) #x280) t)
  (emit (a64-mrs-mpidr 0))
  (emit (a64-and-imm3 1 0))
  (emit (a64-lsl2 2 1))
  (emit-imm32 8 +gicc+)
  (emit (a64-ldrw 11 8 #x00C))           ; w11 = GICC_IAR
  (emit-imm32 12 (+ +shared+ #x40))
  (emit (a64-strw-reg 11 12 2))          ; record IAR
  ;; Verify INTID == +sgi-id+ before incrementing counters
  (emit (a64-and-imm3ff 13 11))
  (emit (a64-cmp-imm 13 +sgi-id+))
  ;; Skip 11 insns (to pc + 12*4 = GICC_EOIR) if INTID != +sgi-id+
  (emit (a64-bcond 1 12))
  (emit-imm32 12 (+ +shared+ #x60))      ; +1, +2 (2 insns)
  (emit (a64-ldrw-reg 14 12 2))          ; +3 (1 insn)
  (emit (a64-add-imm 14 14 1))           ; +4 (1 insn)
  (emit (a64-strw-reg 14 12 2))          ; +5 (1 insn)
  (emit-imm32 5 (+ +shared+ #x24))       ; +6, +7 (2 insns)
  (emit-atomic-inc 5 6 7)                ; +8, +9, +10, +11 (4 insns)
  (emit (a64-strw 11 8 #x010))           ; +12: GICC_EOIR
  (emit +insn-eret+))

(defun test-ccplex-4core-smp-timer-sgi ()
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
  (dolist (id '(1 2 3))
    (emit-sec-irq id))
  ;; Power Core 0 partitions (CRAIL=0, C0NC=15, CE0=14) and release Core 0
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)          ; FLOW_CTLR_RAM_REPAIR
  (w32-mmio (+ +sb+ #x230) +tzram+)      ; SB_AA64_RESET_LOW
  (w32-mmio (+ +sb+ #x234) 0)            ; SB_AA64_RESET_HIGH
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  ;; Run all 4 cores until everyone enters WFI in NS EL1h
  (dotimes (i 200) (ccplex-step))
  (check "all four cores online at NS EL1h with distinct MPIDR_EL1 and VBAR_EL1"
         (loop for n below 4
               for c = (aref *ccplex* n)
               collect (list (a64-el c)
                             (a64-mpidr c)
                             (aref (a64-sr c) +sr-vbar-el1+)))
         '((1 #x80000000 #x80012000)
           (1 #x80000001 #x80012800)
           (1 #x80000002 #x80013000)
           (1 #x80000003 #x80013800)))
  (check "all four cores parked in WFI with secondary ready counter 3"
         (list (loop for n below 4 collect (a64-wait (aref *ccplex* n)))
               (dev-dma-read32 (+ +shared+ #x20)))
         '((1 1 1 1) 3))
  ;; Advance SysCtr0 by 10 us (192 ticks >= 100) so Core 0 CNTP PPI 30 fires
  (soc-advance 10)
  (dotimes (i 200) (ccplex-step))
  (check "each core published its MPIDR_EL1 into shared DRAM"
         (loop for n below 4 collect (dev-dma-read32 (+ +shared+ (* n 4))))
         '(#x80000000 #x80000001 #x80000002 #x80000003))
  (check "core 0 handled CNTP PPI 30 and cores 1-3 handled SGI 5 via GICC_IAR"
         (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x40 (* n 4))))
         (list +ppi-cntp+ +sgi-id+ +sgi-id+ +sgi-id+))
  (check "per-core IRQ counts are 1 for all four cores"
         (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x60 (* n 4))))
         '(1 1 1 1))
  (check "secondary cores incremented SGI ack counter to 3 with LDXR/STXR"
         (dev-dma-read32 (+ +shared+ #x24)) 3)
  (check "all four cores wrote completion markers after WFI wake"
         (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x80 (* n 4))))
         '(#xCAFE0000 #xCAFE0001 #xCAFE0002 #xCAFE0003))
  (check "all GIC IRQ lines deasserted after GICC_EOIR"
         (loop for n below 4 collect (gic-irq sys.nx.soc::*gic* n))
         '(0 0 0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_4core_smp_timer_sgi: all passed~%"))

(test-ccplex-4core-smp-timer-sgi)
