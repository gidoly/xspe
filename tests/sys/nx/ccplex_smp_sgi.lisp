;;;; ccplex_smp_sgi.lisp - T210 CCPLEX 4-core SMP bringup from A57 Core 0:
;;;; secondary entry staging (SB_AA64_RESET_LOW/HIGH), PMC powergate + CAR reset release
;;;; for Cores 1..3, MPIDR_EL1 DRAM publication, A64 LDXR/STXR atomic counters,
;;;; and GIC-400 SGI IPI broadcast / ack / EOI with zero unmapped SoC accesses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-smp-sgi
  (:use :cl :core :lib :dev :dev.irq.gic :dev.soc.tegra :isa.a64 :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-smp-sgi)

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
(defconstant +tzram+     #x7C010000)
(defconstant +tzram-sec+ #x7C010100)
(defconstant +shared+    #x80200000)
(defconstant +sgi-id+    7)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

;; Minimal AArch64 instruction encoders.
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
(defun a64-mrs-mpidr (rt)
  (logior #xD53800A0 rt))
(defun a64-and-imm3 (rd rn)
  ;; AND Wd, Wn, #3 (N=0, immr=0, imms=1)
  (logior #x12000400 (ash rn 5) rd))
(defun a64-lsl2 (rd rn)
  ;; UBFM Wd, Wn, #30, #29
  (logior #x531E7400 (ash rn 5) rd))
(defun a64-add-reg (rd rn rm)
  ;; ADD Xd, Xn, Xm
  (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-add-imm (rd rn imm12)
  ;; ADD Wd, Wn, #imm12
  (logior #x11000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-cmp-imm (rn imm12)
  ;; SUBS WZR, Wn, #imm12
  (logior #x7100001F (ash (logand imm12 #xFFF) 10) (ash rn 5)))
(defun a64-ldxr (rt rn)
  (logior #x885F7C00 (ash rn 5) rt))
(defun a64-stxr (rs rt rn)
  (logior #x88007C00 (ash rs 16) (ash rn 5) rt))
(defun a64-cbnz (rt off-insns)
  (logior #x35000000 (ash (logand off-insns #x7FFFF) 5) rt))
(defun a64-bcond (cond off-insns)
  (logior #x54000000 (ash (logand off-insns #x7FFFF) 5) (logand cond #xF)))

(defvar *emit-pc* 0)

(defun emit-at (addr)
  (setq *emit-pc* addr))

(defun emit (insn)
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  ;; Retry loop: LDXR val, [addr]; ADD val, val, #1; STXR status, val, [addr]; CBNZ status, -3
  (emit (a64-ldxr val-reg addr-reg))
  (emit (a64-add-imm val-reg val-reg 1))
  (emit (a64-stxr status-reg val-reg addr-reg))
  (emit (a64-cbnz status-reg -3)))

(defun emit-secondary-stub ()
  (emit-at +tzram-sec+)
  ;; x0 = MPIDR_EL1, w1 = core_id (0..3), w2 = core_id << 2
  (emit (a64-mrs-mpidr 0))
  (emit (a64-and-imm3 1 0))
  (emit (a64-lsl2 2 1))
  ;; Write MPIDR_EL1 to shared DRAM slot: +shared+ + core_id * 4
  (emit-imm32 3 +shared+)
  (emit (a64-strw-reg 0 3 2))
  ;; Configure banked GIC-400 CPU interface and enable SGI 7 BEFORE signaling ready
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xF0)
  (emit (a64-strw 9 8 #x004))               ; GICC_PMR = 0xF0
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))               ; GICC_CTLR = 1
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 (ash 1 +sgi-id+))
  (emit (a64-strw 9 10 #x100))              ; GICD_ISENABLER0 |= (1 << 7)
  ;; Atomically increment boot counter at +shared+ + 0x20 via LDXR/STXR
  (emit-imm32 5 (+ +shared+ #x20))
  (emit-atomic-inc 5 6 7)
  ;; Poll GICC_IAR until non-spurious (!= 1023)
  (emit (a64-ldrw 11 8 #x00C))              ; w11 = GICC_IAR
  (emit (a64-cmp-imm 11 1023))
  (emit (a64-bcond 0 -2))                   ; B.EQ -2 (retry while spurious)
  ;; Record IAR at +shared+ + 0x40 + core_id * 4
  (emit-imm32 12 (+ +shared+ #x40))
  (emit (a64-strw-reg 11 12 2))
  ;; Complete SGI via GICC_EOIR
  (emit (a64-strw 11 8 #x010))
  ;; Atomically increment ack counter at +shared+ + 0x24 via LDXR/STXR
  (emit-imm32 13 (+ +shared+ #x24))
  (emit-atomic-inc 13 6 7)
  ;; Park
  (emit #x14000000))

(defun emit-core0-program ()
  (emit-at +tzram+)
  ;; Write core 0 MPIDR_EL1 to +shared+ + 0x00
  (emit (a64-mrs-mpidr 0))
  (emit-imm32 3 +shared+)
  (emit (a64-strw 0 3 #x00))
  ;; Enable GIC distributor and core 0 CPU interface + SGI 7
  (emit-imm32 10 +gicd+)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 1)
  (emit (a64-strw 9 10 #x000))              ; GICD_CTLR = 1
  (emit-imm32 9 #xF0)
  (emit (a64-strw 9 8 #x004))               ; GICC_PMR = 0xF0
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))               ; GICC_CTLR = 1
  (emit-imm32 9 (ash 1 +sgi-id+))
  (emit (a64-strw 9 10 #x100))              ; GICD_ISENABLER0 |= (1 << 7)
  ;; Stage secondary entry vector at +tzram-sec+
  (emit-imm32 11 +sb+)
  (emit-imm32 9 +tzram-sec+)
  (emit (a64-strw 9 11 #x230))              ; SB_AA64_RESET_LOW
  (emit-imm32 9 0)
  (emit (a64-strw 9 11 #x234))              ; SB_AA64_RESET_HIGH
  ;; Power on CE1 (9), CE2 (10), CE3 (11)
  (emit-imm32 12 +pmc+)
  (emit-imm32 9 (logior #x100 9))
  (emit (a64-strw 9 12 #x030))
  (emit-imm32 9 (logior #x100 10))
  (emit (a64-strw 9 12 #x030))
  (emit-imm32 9 (logior #x100 11))
  (emit (a64-strw 9 12 #x030))
  ;; Release secondary cores 1, 2, 3 via CAR RST_CPUG_CMPLX_CLR
  (emit-imm32 13 +car+)
  (emit-imm32 9 (logior #xE (ash #xE 16)))
  (emit (a64-strw 9 13 #x454))
  ;; Wait until all 3 secondary cores increment boot counter at +shared+ + 0x20
  (emit (a64-ldrw 6 3 #x20))
  (emit (a64-cmp-imm 6 3))
  (emit (a64-bcond 1 -2))                   ; B.NE -2
  ;; Broadcast SGI 7 to target list 0b1110 (cores 1, 2, 3) via GICD_SGIR
  (emit-imm32 9 (logior (ash #xE 16) +sgi-id+))
  (emit (a64-strw 9 10 #xF00))
  ;; Wait until all 3 secondary cores increment ack counter at +shared+ + 0x24
  (emit (a64-ldrw 6 3 #x24))
  (emit (a64-cmp-imm 6 3))
  (emit (a64-bcond 1 -2))                   ; B.NE -2
  ;; Park
  (emit #x14000000))

(defun test-ccplex-smp-sgi ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  ;; Clear shared DRAM region
  (dotimes (i 24) (w32 (+ +shared+ (* i 4)) 0))
  ;; Stage Core 0 and secondary A64 code
  (emit-secondary-stub)
  (emit-core0-program)
  ;; Power Core 0 partitions (CRAIL=0, C0NC=15, CE0=14) and release Core 0
  (dolist (p '(0 15 14)) (w32 (+ +pmc+ #x30) (logior #x100 p)))
  (w32 (+ +flow+ #x040) 1)                  ; FLOW_CTLR_RAM_REPAIR
  (w32 (+ +sb+ #x230) +tzram+)              ; SB_AA64_RESET_LOW
  (w32 (+ +sb+ #x234) 0)                    ; SB_AA64_RESET_HIGH
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  ;; Run all 4 cores concurrently until convergence
  (dotimes (i 500) (ccplex-step))
  (check "all four cores online at EL3 with distinct MPIDR_EL1"
         (loop for n below 4
               collect (list (a64-mpidr (aref *ccplex* n))
                             (a64-el (aref *ccplex* n))))
         '((#x80000000 3) (#x80000001 3) (#x80000002 3) (#x80000003 3)))
  (check "each core published its MPIDR_EL1 into shared DRAM"
         (loop for n below 4 collect (r32 (+ +shared+ (* n 4))))
         '(#x80000000 #x80000001 #x80000002 #x80000003))
  (check "secondary cores incremented boot counter to 3 with LDXR/STXR"
         (r32 (+ +shared+ #x20)) 3)
  (check "secondary cores acknowledged SGI 7 from core 0 via GICC_IAR"
         (list (r32 (+ +shared+ #x44))
               (r32 (+ +shared+ #x48))
               (r32 (+ +shared+ #x4C)))
         (list +sgi-id+ +sgi-id+ +sgi-id+))
  (check "secondary cores incremented ack counter to 3 with LDXR/STXR"
         (r32 (+ +shared+ #x24)) 3)
  (check "all GIC IRQ lines deasserted after GICC_EOIR"
         (loop for n below 4 collect (gic-irq *gic* n))
         '(0 0 0 0))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_smp_sgi: all passed~%"))

(test-ccplex-smp-sgi)
