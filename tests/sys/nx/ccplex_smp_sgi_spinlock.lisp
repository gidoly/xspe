;;;; ccplex_smp_sgi_spinlock.lisp - Slice 120: CCPLEX 4-core SMP GICD_SGIR Matrix +
;;;;   LDAXR/STLXR Spinlock Contention + Cross-Core SEV/WFE Barrier:
;;;;   - All 4 cores boot to NS EL1h with per-core VBAR_EL1, SP_EL1, banked
;;;;     GICD_IGROUPR0 / GICD_ISENABLER0 (SGIs 0..15), GICC_CTLR / GICC_PMR.
;;;;   - Phase 1 (TargetListFilter=00): Core 0 sends SGI 3 to Cores 1 & 3 only
;;;;     (CPUTargetList = #b1010); verifies Cores 1 & 3 receive IAR = (0<<10)|3
;;;;     while Cores 0 & 2 stay at 0.
;;;;   - Phase 2 (TargetListFilter=01): Core 1 sends SGI 5 to all-except-self;
;;;;     verifies Cores 0, 2, 3 receive IAR = (1<<10)|5 while Core 1 stays at 0.
;;;;   - Phase 3 (TargetListFilter=10): Core 2 sends SGI 7 to self-only;
;;;;     verifies ONLY Core 2 receives IAR = (2<<10)|7.
;;;;   - Phase 4 (LDAXR/STLXR Spinlock + SEV/WFE): All 4 cores contend on a shared
;;;;     spinlock protecting a shared counter (16 increments each -> exact 64),
;;;;     then synchronize at a barrier using SEV/WFE before writing completion
;;;;     markers.
;;;;   - Zero unexpected faults, all GIC IRQ lines deasserted, *soc-unmapped* == 0.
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
(defconstant +tzram+         #x7C010000)
(defconstant +tzram-sec+     #x7C010100)

;; DRAM layout (NS EL1h code, shared helpers, per-core VBAR/SP, shared state)
(defconstant +el1-core0+     #x80010000)
(defconstant +el1-sec+       #x80010200)
(defconstant +el1-core1+     #x80010400)
(defconstant +el1-core2+     #x80010500)
(defconstant +el1-core3+     #x80010600)
(defconstant +el1-spin+      #x80010800)
(defconstant +irq-helper+    #x80011000)
(defconstant +vbar-base+     #x80012000)
(defconstant +sp-base+       #x80018000)
(defconstant +shared+        #x80020000)

(defconstant +sgi-mask+      #x0000FFFF)
(defconstant +sgi-p1+        3)
(defconstant +sgi-p2+        5)
(defconstant +sgi-p3+        7)
(defconstant +iters-per-cpu+ 16)
(defconstant +done-base+     #xCAFE0000)

(defconstant +cond-eq+       0)
(defconstant +cond-ne+       1)
(defconstant +cond-hs+       2)

(defun w32-mmio (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

;; Minimal AArch64 instruction encoders (verified against src/isa/arm/a64/gen/enc.lisp)
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strw-reg (rt rn rm)
  (declare (type u32 rt rn rm))
  (logior #xB8206800 (ash rm 16) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-mrs-mpidr (rt)
  (declare (type u32 rt))
  (logior #xD53800A0 rt))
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
(defun a64-msr-vbar-el1 (rt)
  (declare (type u32 rt))
  (logior #xD518C000 rt))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))
(defun a64-and-imm3 (rd rn)
  (declare (type u32 rd rn))
  (logior #x12000400 (ash rn 5) rd))
(defun a64-and-imm15 (rd rn)
  (declare (type u32 rd rn))
  (logior #x12000C00 (ash rn 5) rd))
(defun a64-lsl2 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531E7400 (ash rn 5) rd))
(defun a64-lsl11 (rd rn)
  (declare (type u32 rd rn))
  (logior #x53155000 (ash rn 5) rd))
(defun a64-lsl12 (rd rn)
  (declare (type u32 rd rn))
  (logior #x53144C00 (ash rn 5) rd))
(defun a64-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-add-imm (rd rn i)
  (declare (type u32 rd rn i))
  (logior #x11000000 (ash (logand i #xFFF) 10) (ash rn 5) rd))
(defun a64-subs-imm (rd rn i)
  (declare (type u32 rd rn i))
  (logior #x71000000 (ash (logand i #xFFF) 10) (ash rn 5) rd))
(defun a64-cmp-imm (rn i)
  (declare (type u32 rn i))
  (logior #x7100001F (ash (logand i #xFFF) 10) (ash rn 5)))
(defun a64-ldxr (rt rn)
  (declare (type u32 rt rn))
  (logior #x885F7C00 (ash rn 5) rt))
(defun a64-stxr (rs rt rn)
  (declare (type u32 rs rt rn))
  (logior #x88007C00 (ash rs 16) (ash rn 5) rt))
(defun a64-ldaxr (rt rn)
  (declare (type u32 rt rn))
  (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr (rs rt rn)
  (declare (type u32 rs rt rn))
  (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-stlr (rt rn)
  (declare (type u32 rt rn))
  (logior #x889FFC00 (ash rn 5) rt))
(defun a64-cbnz (rt off)
  (declare (type u32 rt) (type fixnum off))
  (logior #x35000000 (ash (logand off #x7FFFF) 5) rt))
(defun a64-b (off)
  (declare (type fixnum off))
  (logior #x14000000 (logand off #x3FFFFFF)))
(defun a64-bcond (cond off)
  (declare (type u32 cond) (type fixnum off))
  (logior #x54000000 (ash (logand off #x7FFFF) 5) (logand cond #xF)))

(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfe+     #xD503205F)
(defconstant +insn-sev+     #xD503209F)
(defconstant +insn-daifclr+ #xD50342FF) ; MSR DAIFClr, #2 (unmask IRQ)
(defconstant +insn-b-self+  #x14000000)

(defvar *emit-pc* 0)
(defvar *emit-dram-p* nil)

(defun emit-at (addr dram-p)
  (declare (type u64 addr))
  (setq *emit-pc* addr *emit-dram-p* dram-p))

(defun emit (insn)
  (declare (type u32 insn))
  (if *emit-dram-p*
      (dev-dma-write32 *emit-pc* insn)
      (w32-mmio *emit-pc* insn))
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-b-to (target)
  (declare (type u64 target))
  (emit (a64-b (ash (- target *emit-pc*) -2))))

(defun patch-bcond-at (addr target cond)
  (declare (type u64 addr target) (type u32 cond))
  (dev-dma-write32 addr (a64-bcond cond (ash (- target addr) -2))))

(defun patch-b-at (addr target)
  (declare (type u64 addr target))
  (dev-dma-write32 addr (a64-b (ash (- target addr) -2))))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (declare (type u32 hi))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-drop-ns-el1h (target-pa)
  (declare (type u64 target-pa))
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
  (declare (type u32 addr-reg val-reg status-reg))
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
  ;; Assign each secondary core's banked SGIs/PPIs to Group 1 before dropping to NS
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x080))           ; GICD_IGROUPR0 = all Group 1 (banked CPU n)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  (emit-drop-ns-el1h +el1-sec+))

(defun emit-vbar-slots ()
  ;; Each core's VBAR_EL1 + 0x280 IRQ slot is <= 0x80 bytes: single B to +irq-helper+
  (dotimes (core-id 4)
    (emit-at (+ +vbar-base+ (* core-id #x800) #x280) t)
    (emit-b-to +irq-helper+)))

(defun emit-irq-helper ()
  ;; Shared IRQ helper: preserves x0..x3 (only uses x8..x14), ends with ERET
  (emit-at +irq-helper+ t)
  (let ((b-spurious 0)
        (b-not3 0)
        (b-eoi3 0)
        (b-not5 0)
        (b-eoi5 0)
        (b-not7 0)
        (b-eoi7 0)
        (lbl-eoi 0)
        (lbl-spurious 0)
        (lbl-not3 0)
        (lbl-not5 0)
        (lbl-not7 0))
    (declare (type u64 b-spurious b-not3 b-eoi3 b-not5 b-eoi5 b-not7 b-eoi7
                   lbl-eoi lbl-spurious lbl-not3 lbl-not5 lbl-not7))
    (emit (a64-mrs-mpidr 8))
    (emit (a64-and-imm3 8 8))            ; w8 = core_id (0..3)
    (emit (a64-lsl2 9 8))                ; w9 = core_id * 4
    (emit-imm32 10 +gicc+)
    (emit (a64-ldrw 11 10 #x00C))        ; w11 = GICC_IAR (bits 12:10=CPUID, 9:0=INTID)
    (emit (a64-cmp-imm 11 1023))
    (setq b-spurious *emit-pc*)
    (emit 0)                             ; B.EQ lbl-spurious (spurious 1023 only; SGI from CPU>=1 has IAR>=1024)
    (emit (a64-and-imm15 12 11))         ; w12 = SGIINTID (bits 3:0)
    (emit-imm32 13 +shared+)
    (emit (a64-add-reg 13 13 9))         ; x13 = +shared+ + core_id * 4
    ;; Total IRQ count += 1 at +0x60
    (emit (a64-ldrw 14 13 #x60))
    (emit (a64-add-imm 14 14 1))
    (emit (a64-strw 14 13 #x60))
    ;; SGI 3 -> Phase 1 (+0x00 IAR, +0x10 count)
    (emit (a64-cmp-imm 12 +sgi-p1+))
    (setq b-not3 *emit-pc*)
    (emit 0)                             ; B.NE lbl-not3
    (emit (a64-strw 11 13 #x00))
    (emit (a64-ldrw 14 13 #x10))
    (emit (a64-add-imm 14 14 1))
    (emit (a64-strw 14 13 #x10))
    (setq b-eoi3 *emit-pc*)
    (emit 0)                             ; B lbl-eoi
    ;; SGI 5 -> Phase 2 (+0x20 IAR, +0x30 count)
    (setq lbl-not3 *emit-pc*)
    (emit (a64-cmp-imm 12 +sgi-p2+))
    (setq b-not5 *emit-pc*)
    (emit 0)                             ; B.NE lbl-not5
    (emit (a64-strw 11 13 #x20))
    (emit (a64-ldrw 14 13 #x30))
    (emit (a64-add-imm 14 14 1))
    (emit (a64-strw 14 13 #x30))
    (setq b-eoi5 *emit-pc*)
    (emit 0)                             ; B lbl-eoi
    ;; SGI 7 -> Phase 3 (+0x40 IAR, +0x50 count)
    (setq lbl-not5 *emit-pc*)
    (emit (a64-cmp-imm 12 +sgi-p3+))
    (setq b-not7 *emit-pc*)
    (emit 0)                             ; B.NE lbl-not7
    (emit (a64-strw 11 13 #x40))
    (emit (a64-ldrw 14 13 #x50))
    (emit (a64-add-imm 14 14 1))
    (emit (a64-strw 14 13 #x50))
    (setq b-eoi7 *emit-pc*)
    (emit 0)                             ; B lbl-eoi
    ;; Unexpected SGI/IRQ -> increment +0x70
    (setq lbl-not7 *emit-pc*)
    (emit (a64-ldrw 14 13 #x70))
    (emit (a64-add-imm 14 14 1))
    (emit (a64-strw 14 13 #x70))
    ;; EOIR + ERET
    (setq lbl-eoi *emit-pc*)
    (emit (a64-strw 11 10 #x010))        ; GICC_EOIR
    (setq lbl-spurious *emit-pc*)
    (emit +insn-eret+)
    ;; Patch branches
    (patch-bcond-at b-spurious lbl-spurious +cond-eq+)
    (patch-bcond-at b-not3 lbl-not3 +cond-ne+)
    (patch-b-at b-eoi3 lbl-eoi)
    (patch-bcond-at b-not5 lbl-not5 +cond-ne+)
    (patch-b-at b-eoi5 lbl-eoi)
    (patch-bcond-at b-not7 lbl-not7 +cond-ne+)
    (patch-b-at b-eoi7 lbl-eoi)))

(defun emit-core0-el1 ()
  (emit-at +el1-core0+ t)
  ;; Install Core 0 VBAR_EL1 and SP_EL1
  (emit-imm32 15 +vbar-base+)
  (emit (a64-msr-vbar-el1 15))
  (emit-imm32 15 +sp-base+)
  (emit (a64-mov-sp 15))
  ;; Keep x1 = core_id (0), x2 = core_id*4 (0), x3 = +shared+
  (emit-imm32 1 0)
  (emit-imm32 2 0)
  (emit-imm32 3 +shared+)
  ;; Enable Core 0 GIC-400 CPU interface and banked SGIs 0..15
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))            ; GICC_CTLR = 1 (Group 1)
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 +sgi-mask+)
  (emit (a64-strw 9 10 #x100))           ; GICD_ISENABLER0 (banked CPU 0)
  (emit +insn-daifclr+)
  ;; Wait until all 3 secondary cores are ready (+0x80 == 3)
  (emit (a64-ldrw 6 3 #x80))
  (emit (a64-cmp-imm 6 3))
  (emit (a64-bcond +cond-ne+ -2))
  ;; Phase 1 (TargetListFilter=00): send SGI 3 to Cores 1 & 3 only (#b1010)
  (emit-imm32 9 (logior (ash #b1010 16) +sgi-p1+))
  (emit (a64-strw 9 10 #xF00))           ; GICD_SGIR
  ;; Wait for Phase 4 gate (+0x84 == 3)
  (emit (a64-ldrw 6 3 #x84))
  (emit (a64-cmp-imm 6 3))
  (emit (a64-bcond +cond-ne+ -2))
  (emit-b-to +el1-spin+))

(defun emit-sec-el1 ()
  (emit-at +el1-sec+ t)
  ;; x0 = MPIDR_EL1, w1 = core_id (1..3), w2 = core_id * 4, x3 = +shared+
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
  (emit-imm32 3 +shared+)
  ;; Enable per-core GIC-400 CPU interface and banked SGIs 0..15
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))            ; GICC_CTLR = 1 (Group 1)
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 +sgi-mask+)
  (emit (a64-strw 9 10 #x100))           ; GICD_ISENABLER0 (banked CPU n)
  ;; Unmask IRQ and increment secondary ready counter (+0x80)
  (emit +insn-daifclr+)
  (emit-imm32 5 (+ +shared+ #x80))
  (emit-atomic-inc 5 6 7)
  ;; Dispatch per core
  (emit (a64-cmp-imm 1 1))
  (emit (a64-bcond +cond-ne+ 2))
  (emit-b-to +el1-core1+)
  (emit (a64-cmp-imm 1 2))
  (emit (a64-bcond +cond-ne+ 2))
  (emit-b-to +el1-core2+)
  (emit-b-to +el1-core3+))

(defun emit-core1-el1 ()
  ;; Core 1: wait for Phase 2 gate (+0x84 == 1), send SGI 5 all-except-self (filter=01)
  (emit-at +el1-core1+ t)
  (emit (a64-ldrw 6 3 #x84))
  (emit (a64-cmp-imm 6 1))
  (emit (a64-bcond +cond-ne+ -2))
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 (logior (ash 1 24) (ash 1 15) +sgi-p2+))
  (emit (a64-strw 9 10 #xF00))           ; GICD_SGIR (filter=01, NSATT=1)
  ;; Wait for Phase 4 gate (+0x84 == 3)
  (emit (a64-ldrw 6 3 #x84))
  (emit (a64-cmp-imm 6 3))
  (emit (a64-bcond +cond-ne+ -2))
  (emit-b-to +el1-spin+))

(defun emit-core2-el1 ()
  ;; Core 2: wait for Phase 3 gate (+0x84 == 2), send SGI 7 self-only (filter=10)
  (emit-at +el1-core2+ t)
  (emit (a64-ldrw 6 3 #x84))
  (emit (a64-cmp-imm 6 2))
  (emit (a64-bcond +cond-ne+ -2))
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 (logior (ash 2 24) (ash 1 15) +sgi-p3+))
  (emit (a64-strw 9 10 #xF00))           ; GICD_SGIR (filter=10, NSATT=1)
  ;; Wait for Phase 4 gate (+0x84 == 3)
  (emit (a64-ldrw 6 3 #x84))
  (emit (a64-cmp-imm 6 3))
  (emit (a64-bcond +cond-ne+ -2))
  (emit-b-to +el1-spin+))

(defun emit-core3-el1 ()
  ;; Core 3: wait for Phase 4 gate (+0x84 == 3)
  (emit-at +el1-core3+ t)
  (emit (a64-ldrw 6 3 #x84))
  (emit (a64-cmp-imm 6 3))
  (emit (a64-bcond +cond-ne+ -2))
  (emit-b-to +el1-spin+))

(defun emit-spin-and-barrier ()
  ;; Shared Phase 4: LDAXR/STLXR spinlock (16 increments each -> 64) + SEV/WFE barrier
  ;; Expects w1 = core_id (0..3), w2 = core_id*4, x3 = +shared+
  (emit-at +el1-spin+ t)
  (let ((lbl-iter 0)
        (lbl-acq 0)
        (lbl-wait 0)
        (b-wait 0)
        (b-retry 0)
        (b-loop 0)
        (b-back 0)
        (lbl-bar-wait 0)
        (lbl-bar-done 0)
        (b-bar-done 0)
        (b-bar-loop 0))
    (declare (type u64 lbl-iter lbl-acq lbl-wait b-wait b-retry b-loop b-back
                   lbl-bar-wait lbl-bar-done b-bar-done b-bar-loop))
    (emit-imm32 4 (+ +shared+ #x90))     ; x4 = spinlock address
    (emit-imm32 15 +iters-per-cpu+)      ; w15 = 16 iterations
    ;; Spinlock acquire/increment/release loop
    (setq lbl-iter *emit-pc*)
    (setq lbl-acq *emit-pc*)
    (emit (a64-ldaxr 6 4))               ; w6 = LDAXR [x4]
    (setq b-wait *emit-pc*)
    (emit 0)                             ; CBNZ w6, lbl-wait
    (emit-imm32 6 1)
    (emit (a64-stlxr 7 6 4))             ; w7 = STLXR 1, [x4]
    (setq b-retry *emit-pc*)
    (emit 0)                             ; CBNZ w7, lbl-acq
    ;; Critical section: shared counter (+0x94) += 1
    (emit (a64-ldrw 6 3 #x94))
    (emit (a64-add-imm 6 6 1))
    (emit (a64-strw 6 3 #x94))
    ;; Release lock with STLR WZR, [x4] + SEV
    (emit (a64-stlr 31 4))
    (emit +insn-sev+)
    (emit (a64-subs-imm 15 15 1))
    (setq b-loop *emit-pc*)
    (emit 0)                             ; B.NE lbl-iter
    ;; Enter barrier: atomic inc +0x98, SEV, loop WFE until == 4
    (emit-imm32 5 (+ +shared+ #x98))
    (emit-atomic-inc 5 6 7)
    (emit +insn-sev+)
    (setq lbl-bar-wait *emit-pc*)
    (emit (a64-ldrw 6 3 #x98))
    (emit (a64-cmp-imm 6 4))
    (setq b-bar-done *emit-pc*)
    (emit 0)                             ; B.EQ lbl-bar-done
    (emit +insn-wfe+)
    (setq b-bar-loop *emit-pc*)
    (emit 0)                             ; B lbl-bar-wait
    ;; Write completion marker (#xCAFE0000 + core_id) and park
    (setq lbl-bar-done *emit-pc*)
    (emit-imm32 9 +done-base+)
    (emit (a64-add-reg 9 9 1))
    (emit (a64-add-reg 10 3 2))
    (emit (a64-strw 9 10 #xA0))
    (emit +insn-b-self+)
    ;; Lock contention wait block
    (setq lbl-wait *emit-pc*)
    (emit +insn-wfe+)
    (setq b-back *emit-pc*)
    (emit 0)                             ; B lbl-acq
    ;; Patch branches
    (dev-dma-write32 b-wait (a64-cbnz 6 (ash (- lbl-wait b-wait) -2)))
    (dev-dma-write32 b-retry (a64-cbnz 7 (ash (- lbl-acq b-retry) -2)))
    (patch-bcond-at b-loop lbl-iter +cond-ne+)
    (patch-b-at b-back lbl-acq)
    (patch-bcond-at b-bar-done lbl-bar-done +cond-eq+)
    (patch-b-at b-bar-loop lbl-bar-wait)))

(defun test-ccplex-smp-sgi-spinlock ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  ;; Clear shared DRAM block (64 words = 256 bytes)
  (dotimes (i 64)
    (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  ;; Stage EL3 code in TZRAM and NS EL1h code + per-core VBAR vectors in DRAM
  (emit-core0-el3)
  (emit-sec-el3)
  (emit-vbar-slots)
  (emit-irq-helper)
  (emit-core0-el1)
  (emit-sec-el1)
  (emit-core1-el1)
  (emit-core2-el1)
  (emit-core3-el1)
  (emit-spin-and-barrier)
  ;; Power Core 0 partitions (CRAIL=0, C0NC=15, CE0=14) and release Core 0
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)          ; FLOW_CTLR_RAM_REPAIR
  (w32-mmio (+ +sb+ #x230) +tzram+)      ; SB_AA64_RESET_LOW
  (w32-mmio (+ +sb+ #x234) 0)            ; SB_AA64_RESET_HIGH
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  ;; Run until all 4 cores are online in NS EL1h and Phase 1 SGI 3 completes
  (dotimes (i 400) (ccplex-step))
  (check "all four cores online at NS EL1h and secondary ready counter is 3"
         (list (loop for n below 4 collect (a64-el (aref *ccplex* n)))
               (dev-dma-read32 (+ +shared+ #x80)))
         '((1 1 1 1) 3))
  (check "phase 1 (filter=00): cores 1 & 3 received SGI 3 from core 0, cores 0 & 2 silent"
         (list (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x10 (* n 4))))
               (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x00 (* n 4)))))
         '((0 1 0 1) (0 3 0 3)))
  ;; Phase 2 (filter=01): release Core 1 to send SGI 5 all-except-self
  (dev-dma-write32 (+ +shared+ #x84) 1)
  (dotimes (i 250) (ccplex-step))
  (check "phase 2 (filter=01): cores 0, 2, 3 received SGI 5 from core 1, core 1 silent"
         (list (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x30 (* n 4))))
               (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x20 (* n 4)))))
         '((1 0 1 1) (1029 0 1029 1029)))
  ;; Phase 3 (filter=10): release Core 2 to send SGI 7 self-only
  (dev-dma-write32 (+ +shared+ #x84) 2)
  (dotimes (i 250) (ccplex-step))
  (check "phase 3 (filter=10): only core 2 received SGI 7 from core 2"
         (list (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x50 (* n 4))))
               (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x40 (* n 4)))))
         '((0 0 1 0) (0 0 2055 0)))
  ;; Phase 4: release all 4 cores into LDAXR/STLXR spinlock + SEV/WFE barrier
  (dev-dma-write32 (+ +shared+ #x84) 3)
  (dotimes (i 2000) (ccplex-step))
  (check "phase 4: spinlock counter reached 64 with lock released and barrier at 4"
         (list (dev-dma-read32 (+ +shared+ #x94))
               (dev-dma-read32 (+ +shared+ #x90))
               (dev-dma-read32 (+ +shared+ #x98)))
         '(64 0 4))
  (check "all four cores wrote completion markers with zero unexpected IRQs"
         (list (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #xA0 (* n 4))))
               (loop for n below 4 collect (dev-dma-read32 (+ +shared+ #x70 (* n 4)))))
         '((#xCAFE0000 #xCAFE0001 #xCAFE0002 #xCAFE0003) (0 0 0 0)))
  (check "all GIC IRQ lines deasserted after GICC_EOIR"
         (loop for n below 4 collect (gic-irq sys.nx.soc::*gic* n))
         '(0 0 0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_smp_sgi_spinlock: all passed~%"))

(test-ccplex-smp-sgi-spinlock)
