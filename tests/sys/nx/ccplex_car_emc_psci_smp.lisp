;;;; ccplex_car_emc_psci_smp.lisp - T210 CCPLEX EL3/EL1 LLE slice:
;;;; CAR clock enable / reset deassert / PLLC lock, MC TZDRAM & sticky carveout locks,
;;;; EMC broadcast TIMING_CONTROL & LPDDR4 MRR (MR5/MR8), EL1->EL3 SMC PSCI CPU_ON
;;;; via FLOW_CTLR/PMC/CAR/SB bringing up CPU1..CPU3 directly at high-VA EL1 entry (0xC0201000),
;;;; and a 4-core atomic LDXR/STXR barrier in shared DRAM.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-car-emc-psci-smp
  (:use :cl :core :lib :dev :dev.soc.tegra :isa.a64 :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-car-emc-psci-smp)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+           #xFFFFFFFF)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C000)
(defconstant +pmc+           #x7000E400)
(defconstant +mc+            #x70019000)
(defconstant +emc-bc+        #x7001B000)
(defconstant +emc0+          #x7001E000)
(defconstant +emc1+          #x7001F000)
(defconstant +tzram+         #x7C010000)
(defconstant +tzram-sec+     #x7C010400)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +pt-base+       #x80000000)
(defconstant +tzdram+        #x80100000)
(defconstant +shared-pa+     #x80200000)
(defconstant +shared-va+     #xC0200000)
(defconstant +el1-entry-pa+  #x80200800)
(defconstant +high-entry-pa+ #x80201000)
(defconstant +high-entry-va+ #xC0201000)
(defconstant +psci-cpu-on+   #xC4000003)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))
(defun w64 (pa v)
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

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
(defun a64-add-x-imm (rd rn imm12)
  (logior #x91000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn imm12)
  (logior #x11000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-orr-w (rd rn rm)
  (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lslv-w (rd rn rm)
  (logior #x1AC02000 (ash rm 16) (ash rn 5) rd))
(defun a64-mrs-mpidr (rt)
  (logior #xD53800A0 rt))
(defun a64-and-imm3 (rd rn)
  (logior #x12000400 (ash rn 5) rd))
(defun a64-lsl2 (rd rn)
  (logior #x531E7400 (ash rn 5) rd))
(defun a64-cmp-imm (rn imm12)
  (logior #x7100001F (ash (logand imm12 #xFFF) 10) (ash rn 5)))
(defun a64-ldxr (rt rn)
  (logior #x885F7C00 (ash rn 5) rt))
(defun a64-stxr (rs rt rn)
  (logior #x88007C00 (ash rs 16) (ash rn 5) rt))
(defun a64-cbnz (rt off-insns)
  (logior #x35000000 (ash (logand off-insns #x7FFFF) 5) rt))
(defun a64-bcond (cond off-insns)
  (logior #x54000000 (ash (logand off-insns #x7FFFF) 5) (logand cond #xF)))
(defun a64-br (rn)
  (logior #xD61F0000 (ash rn 5)))

(defvar *emit-pc* 0)
(defun emit-at (addr) (setq *emit-pc* addr))
(defun emit (insn) (w32 *emit-pc* insn) (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-w32 (base-reg off val)
  (emit-imm32 1 val)
  (emit (a64-strw 1 base-reg off)))

(defun emit-mmu-setup ()
  ;; MAIR_EL1 = 0xFF00 (idx0=Device, idx1=Normal WB)
  (emit-imm32 1 #xFF00)
  (emit #xD518A201)
  ;; TCR_EL1 = 0x0019 (T0SZ=25, TG0=4KB, IPS=32b)
  (emit-imm32 1 #x0019)
  (emit #xD5182041)
  ;; TTBR0_EL1 = 0x80000000
  (emit-imm32 1 +pt-base+)
  (emit #xD5182001)
  ;; SCTLR_EL1.M = 1
  (emit #xD5381001)
  (emit-imm32 2 1)
  (emit #xAA020021)
  (emit #xD5181001)
  (emit #xD5033FDF))

(defun emit-drop-to-ns-el1 (entry-va)
  ;; HCR_EL2.RW (bit 31) = 1 so NS EL1 is AArch64 (else ERET triggers IL in a64-illegal-return)
  (emit-imm32 1 #x80000000)
  (emit #xD51C1101) ; MSR HCR_EL2, x1
  ;; SCR_EL3 = 0x401 (RW=1, NS=1, SMD=0)
  (emit-imm32 1 #x401)
  (emit #xD51E1101)
  ;; SPSR_EL3 = 0x3C5 (EL1h, DAIF masked)
  (emit-imm32 1 #x3C5)
  (emit #xD51E4001)
  ;; ELR_EL3 = entry-va
  (emit-imm32 1 entry-va)
  (emit #xD51E4021)
  (emit #xD5033FDF)
  (emit #xD69F03E0))

(defun emit-high-va-barrier ()
  (emit-at +high-entry-pa+)
  ;; x0 = MPIDR_EL1, w1 = core_id (0..3), w2 = core_id * 4
  (emit (a64-mrs-mpidr 0))
  (emit (a64-and-imm3 1 0))
  (emit (a64-lsl2 2 1))
  ;; x3 = 0xC0200000 (high-VA shared DRAM)
  (emit-imm32 3 +shared-va+)
  ;; Publish MPIDR_EL1 at 0xC0200010 + core_id * 4
  (emit (a64-add-x-imm 4 3 #x10))
  (emit (a64-strw-reg 0 4 2))
  ;; Atomic LDXR/STXR increment of arrival counter at 0xC0200000
  (emit (a64-ldxr 5 3))
  (emit (a64-add-w-imm 5 5 1))
  (emit (a64-stxr 6 5 3))
  (emit (a64-cbnz 6 -3))
  ;; 4-core barrier: wait until [0xC0200000] == 4
  (emit (a64-ldrw 7 3 0))
  (emit (a64-cmp-imm 7 4))
  (emit (a64-bcond 1 -2)) ; B.NE -2
  ;; Mark barrier passed at 0xC0200020 + core_id * 4
  (emit-imm32 8 1)
  (emit (a64-add-x-imm 9 3 #x20))
  (emit (a64-strw-reg 8 9 2))
  (emit #x14000000)) ; b .

(defun emit-el3-psci-handler ()
  ;; Lower EL AArch64 Sync vector at VBAR_EL3 + 0x400
  (emit-at (+ +vbar-el3+ #x400))
  ;; x1 = target cpu (1..3), x2 = entry PA (+tzram-sec+)
  (emit-imm32 10 +sb+)
  (emit (a64-strw 2 10 #x230))           ; SB_AA64_RESET_LOW = x2
  (emit (a64-strw 31 10 #x234))          ; SB_AA64_RESET_HIGH = 0
  (emit-imm32 10 +flow+)
  (emit-imm32 11 1)
  (emit (a64-strw 11 10 #x040))          ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-imm32 10 +pmc+)
  (emit (a64-add-w-imm 11 1 8))          ; CE1=9, CE2=10, CE3=11
  (emit-imm32 12 #x100)
  (emit (a64-orr-w 11 11 12))
  (emit (a64-strw 11 10 #x030))          ; PMC_PWRGATE_TOGGLE
  (emit-imm32 10 +car+)
  (emit-imm32 11 1)
  (emit (a64-lslv-w 12 11 1))            ; (1 << cpu)
  (emit-imm32 13 16)
  (emit (a64-lslv-w 13 12 13))           ; (1 << (cpu + 16))
  (emit (a64-orr-w 12 12 13))
  (emit (a64-strw 12 10 #x454))          ; RST_CPUG_CMPLX_CLR
  (emit-imm32 0 0)                       ; PSCI_SUCCESS
  (emit #xD69F03E0))                     ; ERET

(defun emit-secondary-entry ()
  (emit-at +tzram-sec+)
  (emit-mmu-setup)
  (emit-drop-to-ns-el1 +high-entry-va+))

(defun emit-core0-el1 ()
  (emit-at +el1-entry-pa+)
  ;; Core 0 at NS EL1 with MMU on: verify TZDRAM RAZ/WI vs normal DRAM
  (emit-imm32 0 +tzdram+)
  (emit-imm32 1 #xDEAD0001)
  (emit (a64-strw 1 0 0))                ; ignored by TZDRAM
  (emit (a64-ldrw 2 0 0))                ; returns 0
  (emit-imm32 3 +shared-pa+)
  (emit (a64-strw 2 3 #x30))             ; save TZDRAM NS read
  (emit-imm32 4 #x42424242)
  (emit (a64-strw 4 3 #x34))             ; normal DRAM write
  ;; Issue SMC PSCI CPU_ON (0xC4000003) for CPU1, CPU2, CPU3
  (dolist (cpu '(1 2 3))
    (emit-imm32 0 +psci-cpu-on+)
    (emit-imm32 1 cpu)
    (emit-imm32 2 +tzram-sec+)
    (emit-imm32 3 (logior #xBEEF0000 cpu))
    (emit #xD4000003))                   ; SMC #0
  ;; Jump to high-VA barrier entry point (0xC0201000)
  (emit-imm32 4 +high-entry-va+)
  (emit (a64-br 4)))

(defun emit-core0-el3 ()
  (emit-at +tzram+)
  ;; 1) CAR clock enable, reset deassert, PLLC enable
  (emit-imm32 0 +car+)
  (emit-w32 0 #x320 #x00000020)          ; CLK_ENB_L_SET: TMR (bit 5)
  (emit-w32 0 #x328 #x00000040)          ; CLK_ENB_H_SET: PMC (bit 6)
  (emit-w32 0 #x440 #x80000000)          ; CLK_ENB_V_SET: SE (bit 31)
  (emit-w32 0 #x304 #x00000020)          ; RST_DEV_L_CLR
  (emit-w32 0 #x30C #x00000040)          ; RST_DEV_H_CLR
  (emit-w32 0 #x434 #x80000000)          ; RST_DEV_V_CLR
  (emit-w32 0 #x080 #x40000000)          ; PLLC_BASE ENABLE -> LOCK bit 27
  ;; 2) MC TZDRAM [0x80100000, 0x80200000) + sticky carveouts
  (emit-imm32 0 +mc+)
  (emit-w32 0 #x070 +tzdram+)
  (emit-w32 0 #x074 1)
  (emit-w32 0 #x648 #xF8000000)          ; VIDEO_PROTECT_BOM
  (emit-w32 0 #x64C #x00000040)          ; VIDEO_PROTECT_SIZE_MB
  (emit-w32 0 #x650 1)                   ; VIDEO_PROTECT_REG_CTRL lock
  (emit-w32 0 #x648 #x11111111)          ; ignored
  (emit-w32 0 #x670 #x80300000)          ; SEC_CARVEOUT_BOM
  (emit-w32 0 #x674 1)                   ; SEC_CARVEOUT_SIZE_MB
  (emit-w32 0 #x678 1)                   ; SEC_CARVEOUT_REG_CTRL lock
  (emit-w32 0 #x670 #x55555555)          ; ignored
  ;; 3) EMC broadcast TIMING_CONTROL + MRR (MR5=Samsung 0x01, MR8=0x10)
  (emit-imm32 0 +emc-bc+)
  (emit-w32 0 #x028 1)                   ; TIMING_CONTROL
  (emit-w32 0 #x0EC (ash 5 16))          ; MRR MR5
  (emit-imm32 10 +emc0+)
  (emit-imm32 11 +emc1+)
  (emit (a64-ldrw 12 10 #x0EC))          ; EMC0 MR5
  (emit (a64-ldrw 13 11 #x0EC))          ; EMC1 MR5
  (emit-w32 0 #x0EC (ash 8 16))          ; MRR MR8
  (emit (a64-ldrw 14 10 #x0EC))          ; EMC0 MR8
  (emit (a64-ldrw 15 11 #x0EC))          ; EMC1 MR8
  ;; Save EMC MR5/MR8 readbacks into shared DRAM (0x80200040..0x8020004C)
  (emit-imm32 16 +shared-pa+)
  (emit (a64-strw 12 16 #x40))
  (emit (a64-strw 13 16 #x44))
  (emit (a64-strw 14 16 #x48))
  (emit (a64-strw 15 16 #x4C))
  ;; 4) Install VBAR_EL3, enable MMU, drop to NS EL1 in normal DRAM (+el1-entry-pa+)
  ;;    (TZRAM is locked against NS=1 by SE_TZRAM_SECURITY reset value 1)
  (emit-imm32 1 +vbar-el3+)
  (emit #xD51EC001)                       ; MSR VBAR_EL3, x1
  (emit-mmu-setup)
  (emit-drop-to-ns-el1 +el1-entry-pa+))

(defun test-car-emc-psci-smp ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  ;; Pre-assert TMR(L5), PMC(H6), SE(V31) resets in CAR
  (w32 (+ +car+ #x004) #x00000020)
  (w32 (+ +car+ #x008) #x00000040)
  (w32 (+ +car+ #x358) #x80000000)
  ;; Seed L1 page table at DRAM base: 1 GiB blocks for TZRAM/MMIO, identity DRAM, high-VA alias
  (w64 (+ +pt-base+ (* 1 8)) #x40000405) ; 0x40000000 -> PA 0x40000000
  (w64 (+ +pt-base+ (* 2 8)) #x80000405) ; 0x80000000 -> PA 0x80000000
  (w64 (+ +pt-base+ (* 3 8)) #x80000405) ; 0xC0000000 -> PA 0x80000000 (high-VA alias)
  ;; Seed TZDRAM sentinel before NS EL1 check
  (w32 +tzdram+ #xC0FFEE42)
  (w32 +shared-pa+ 0)
  (emit-high-va-barrier)
  (emit-el3-psci-handler)
  (emit-secondary-entry)
  (emit-core0-el1)
  (emit-core0-el3)
  ;; Power on CRAIL (0), C0NC (15), CE0 (14) and release Core 0
  (dolist (p '(0 15 14))
    (w32 (+ +pmc+ #x30) (logior #x100 p)))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  ;; Run generously so all 4 cores complete PSCI CPU_ON, high-VA transition, and atomic barrier
  (dotimes (i 300) (ccplex-step))
  (check "CAR clocks enabled, resets deasserted, and PLLC locked"
         (list (r32 (+ +car+ #x010)) (r32 (+ +car+ #x014)) (r32 (+ +car+ #x360))
               (r32 (+ +car+ #x004)) (r32 (+ +car+ #x008)) (r32 (+ +car+ #x358))
               (ldb (byte 1 27) (r32 (+ +car+ #x080))))
         '(#x00000020 #x00000040 #x80000000 0 0 0 1))
  (check "MC VIDEO_PROTECT and SEC_CARVEOUT sticky locks reject overwrite"
         (list (r32 (+ +mc+ #x648)) (r32 (+ +mc+ #x670)))
         '(#xF8000000 #x80300000))
  (check "TZDRAM denies NS EL1 read/write while normal DRAM succeeds"
         (list (r32 (+ +shared-pa+ #x30)) (r32 (+ +shared-pa+ #x34)) (r32 +tzdram+))
         '(0 #x42424242 #xC0FFEE42))
  (check "EMC broadcast MRR returns LPDDR4 MR5=0x01 and MR8=0x10 on both channels"
         (list (logand (r32 (+ +shared-pa+ #x40)) #xFF)
               (logand (r32 (+ +shared-pa+ #x44)) #xFF)
               (logand (r32 (+ +shared-pa+ #x48)) #xFF)
               (logand (r32 (+ +shared-pa+ #x4C)) #xFF))
         '(#x01 #x01 #x10 #x10))
  (check "all four cores brought up via PSCI CPU_ON with distinct MPIDR_EL1"
         (loop for n below 4 collect (r32 (+ +shared-pa+ #x10 (* 4 n))))
         '(#x80000000 #x80000001 #x80000002 #x80000003))
  (check "all four cores reached high-VA EL1 atomic LDXR/STXR barrier"
         (list (r32 +shared-pa+)
               (loop for n below 4 collect (r32 (+ +shared-pa+ #x20 (* 4 n)))))
         '(4 (1 1 1 1)))
  (check "all four cores executing at high-VA EL1 with zero exceptions"
         (loop for n below 4
               for c = (aref *ccplex* n)
               collect (list (a64-el c) (logand (ash (a64-pc c) -24) #xFF) (a64-exc c)))
         '((1 #xC0 0) (1 #xC0 0) (1 #xC0 0) (1 #xC0 0)))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_car_emc_psci_smp: all passed~%"))

(test-car-emc-psci-smp)
