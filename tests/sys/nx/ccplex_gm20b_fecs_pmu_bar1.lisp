;;;; ccplex_gm20b_fecs_pmu_bar1.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying uncovered Maxwell GM20B GPU BAR0/BAR1 paths:
;;;;   1. NV_PMC_INTR_EN_CLEAR_0 (+148h) clearing bits in INTR_EN_0 (+140h)
;;;;      and updating RO NV_PMC_INTR_0 (+110h).
;;;;   2. GPC_BCAST_NDIV_SLOWDOWN_DEBUG (+1328A0h) bit 24 mirroring
;;;;      GPCPLL_NDIV_SLOWDOWN (+13701Ch) EN_DYNRAMP (bit 31).
;;;;   3. FB_FLUSH (+70000h), L2_SYSTEM_INVALIDATE (+70004h),
;;;;      L2_CLEAN_COMPTAGS (+7000Ch), L2_FLUSH_DIRTY (+70010h) self-clearing
;;;;      bits 1:0, and MMU_VPR_INFO (+100CD0h) FETCH (bit 2) self-clearing.
;;;;   4. PTOP RO topology (+22450h/+22454h/+2245Ch) and DEVICE_INFO
;;;;      (+22700h..+2270Ch) for GR and CE2 dropping writes.
;;;;   5. PRI ring master COMMAND (+12004Ch) self-clear, START_RESULTS (+120050h)
;;;;      PASS forced 1, and RO ENUM_LTC/ENUM_FBP/ENUM_GPC (+12006Ch/74h/78h).
;;;;   6. PMU Falcon HLE (+10A100h STARTCPU -> halted 10h, MAILBOX0 cleared,
;;;;      MAILBOX1 preserved).
;;;;   7. FECS Falcon HLE (+409100h/+409130h STARTCPU -> halted 10h + InitComplete,
;;;;      MAILBOX_SET/CLEAR, METHOD_PUSH discover sizes / bind_pointer /
;;;;      halt / stop / start / watchdog / default pass, ARB_CTX_CMD self-clear).
;;;;   8. BAR1 (5800_0000h): physical mode refusal, 64 KiB big page walk into
;;;;      DRAM, and unmapped page read-0/write-drop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+    #xFFFFFFFF)
(defconstant +bar0+   #x57000000)
(defconstant +bar1+   #x58000000)
(defconstant +gicd+   #x50041000)
(defconstant +gicc+   #x50042000)
(defconstant +car+    #x60006000)
(defconstant +flow+   #x60007000)
(defconstant +sb+     #x6000C000)
(defconstant +pmc+    #x7000E400)
(defconstant +tzram+  #x7C010000)

;; DRAM layout (NS EL1h code, shared results mailbox, BAR1 page tables)
(defconstant +el1-code+  #x80010000)
(defconstant +shared+    #x80020000)
(defconstant +bar1-inst+ #x80100000)
(defconstant +bar1-pdb+  #x80102000)
(defconstant +bar1-pte+  #x80103000)
(defconstant +bar1-data+ #x80120000)

(defconstant +done-mark+ #xBEEF0084)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))

;; Minimal AArch64 encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))

(defconstant +insn-isb+  #xD5033FDF)
(defconstant +insn-eret+ #xD69F03E0)
(defconstant +insn-wfi+  #xD503207F)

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
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base off val)
  (let ((page (logand (+ base off) (lognot #xFFF)))
        (lo (logand (+ base off) #xFFF)))
    (emit-imm32 0 page)
    (emit-imm32 1 val)
    (emit (a64-strw 1 0 lo))))

(defun emit-save-read (base off shared-off)
  (let ((page (logand (+ base off) (lognot #xFFF)))
        (lo (logand (+ base off) #xFFF)))
    (emit-imm32 0 page)
    (emit (a64-ldrw 1 0 lo))
    (emit-imm32 2 +shared+)
    (emit (a64-strw 1 2 shared-off))))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Initialize GIC-400 Distributor & CPU interface in Secure EL3 BEFORE SCR_EL3.NS=1
  (emit-mmio-w32 +gicd+ #x000 3)    ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicc+ #x004 #xFF) ; GICC_PMR = 0xFF
  (emit-mmio-w32 +gicc+ #x000 3)    ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Drop to NS EL1h in DRAM
  (emit-imm32 0 #x80000000)          ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x401)                ; SCR_EL3.RW | SCR_EL3.NS
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 #x3C5)                ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el1-main ()
  (emit-at +el1-code+ t)

  ;; 1. NV_PMC_INTR_EN_CLEAR_0 (+148h) and RO NV_PMC_INTR_0 (+110h)
  (emit-mmio-w32 +bar0+ #x100 #x00001050)
  (emit-mmio-w32 +bar0+ #x140 #x00001012)
  (emit-save-read +bar0+ #x110 #x04)      ; #x00001010
  (emit-mmio-w32 +bar0+ #x148 #x00001000) ; clear bit 12
  (emit-save-read +bar0+ #x140 #x08)      ; #x00000012
  (emit-save-read +bar0+ #x148 #x0C)      ; mirrors +140h -> #x00000012
  (emit-save-read +bar0+ #x110 #x10)      ; #x00000010

  ;; 2. GPC_BCAST_NDIV_SLOWDOWN_DEBUG (+1328A0h) mirrors EN_DYNRAMP (bit 31)
  (emit-mmio-w32 +bar0+ #x13701C #x80000000)
  (emit-save-read +bar0+ #x1328A0 #x14)   ; #x01000000
  (emit-mmio-w32 +bar0+ #x13701C #x00000000)
  (emit-save-read +bar0+ #x1328A0 #x18)   ; 0

  ;; 3. FB/L2 flushes self-clear bits 1:0; MMU_VPR_INFO FETCH (bit 2) self-clears
  (emit-mmio-w32 +bar0+ #x70000 #x00000013)
  (emit-save-read +bar0+ #x70000 #x1C)    ; #x10
  (emit-mmio-w32 +bar0+ #x70004 #x00000023)
  (emit-save-read +bar0+ #x70004 #x20)    ; #x20
  (emit-mmio-w32 +bar0+ #x7000C #x00000033)
  (emit-save-read +bar0+ #x7000C #x24)    ; #x30
  (emit-mmio-w32 +bar0+ #x70010 #x00000043)
  (emit-save-read +bar0+ #x70010 #x28)    ; #x40
  (emit-mmio-w32 +bar0+ #x100CD0 #x00000014)
  (emit-save-read +bar0+ #x100CD0 #x2C)   ; #x10

  ;; 4. PTOP RO topology and DEVICE_INFO (GR and CE2)
  (emit-mmio-w32 +bar0+ #x22450 #xFFFFFFFF)
  (emit-mmio-w32 +bar0+ #x22700 #xDEADBEEF)
  (emit-save-read +bar0+ #x22450 #x30)    ; 1
  (emit-save-read +bar0+ #x22454 #x34)    ; 1
  (emit-save-read +bar0+ #x2245C #x38)    ; 2
  (emit-save-read +bar0+ #x22700 #x3C)    ; #x8006183E
  (emit-save-read +bar0+ #x22704 #x40)    ; 3
  (emit-save-read +bar0+ #x22708 #x44)    ; #x84002A36
  (emit-save-read +bar0+ #x2270C #x48)    ; #x0F

  ;; 5. PRI ring master COMMAND self-clear, START_RESULTS PASS, RO station counts
  (emit-mmio-w32 +bar0+ #x12004C #x000000FF)
  (emit-save-read +bar0+ #x12004C #x4C)   ; #xC0
  (emit-mmio-w32 +bar0+ #x120050 #x00000000)
  (emit-save-read +bar0+ #x120050 #x50)   ; 1
  (emit-mmio-w32 +bar0+ #x12006C #x00000063)
  (emit-save-read +bar0+ #x12006C #x54)   ; 1
  (emit-save-read +bar0+ #x120074 #x58)   ; 1
  (emit-save-read +bar0+ #x120078 #x5C)   ; 1

  ;; 6. PMU Falcon HLE STARTCPU
  (emit-mmio-w32 +bar0+ #x10A040 #x12345678)
  (emit-mmio-w32 +bar0+ #x10A044 #xCAFEBABE)
  (emit-mmio-w32 +bar0+ #x10A104 #x00000100)
  (emit-mmio-w32 +bar0+ #x10A100 #x00000002)
  (emit-save-read +bar0+ #x10A100 #x60)   ; #x10
  (emit-save-read +bar0+ #x10A040 #x64)   ; 0
  (emit-save-read +bar0+ #x10A044 #x68)   ; #xCAFEBABE

  ;; 7. FECS Falcon HLE STARTCPU, MAILBOX_SET/CLEAR, METHOD_PUSH, ARB_CTX_CMD
  (emit-mmio-w32 +bar0+ #x409100 #x00000002)
  (emit-save-read +bar0+ #x409100 #x6C)   ; #x10
  (emit-save-read +bar0+ #x409130 #x70)   ; #x10
  (emit-save-read +bar0+ #x409800 #x74)   ; 1
  (emit-mmio-w32 +bar0+ #x4098C0 #x0000000E) ; MAILBOX_SET(0) -> #x0F
  (emit-mmio-w32 +bar0+ #x409840 #x00000005) ; MAILBOX_CLEAR(0) -> #x0A
  (emit-save-read +bar0+ #x409800 #x78)   ; #x0A
  (emit-mmio-w32 +bar0+ #x409504 #x10)    ; discover golden image size
  (emit-save-read +bar0+ #x409800 #x7C)   ; #x20000
  (emit-mmio-w32 +bar0+ #x409504 #x03)    ; bind_pointer sets bit 4
  (emit-save-read +bar0+ #x409800 #x80)   ; #x20010
  (emit-mmio-w32 +bar0+ #x409504 #x16)    ; discover zcull image size
  (emit-save-read +bar0+ #x409800 #x84)   ; #x1000
  (emit-mmio-w32 +bar0+ #x409504 #x25)    ; discover pm image size
  (emit-save-read +bar0+ #x409800 #x88)   ; #x10000
  (emit-mmio-w32 +bar0+ #x409504 #x30)    ; discover reglist image size
  (emit-save-read +bar0+ #x409800 #x8C)   ; #x1000
  (emit-mmio-w32 +bar0+ #x409504 #x21)    ; set_watchdog_timeout (no-op)
  (emit-save-read +bar0+ #x409800 #x90)   ; #x1000
  (emit-mmio-w32 +bar0+ #x409804 #x00)
  (emit-mmio-w32 +bar0+ #x409504 #x38)    ; stop_ctxsw -> MAILBOX(1) = 1
  (emit-save-read +bar0+ #x409804 #x94)   ; 1
  (emit-mmio-w32 +bar0+ #x409804 #x00)
  (emit-mmio-w32 +bar0+ #x409504 #x04)    ; halt_pipeline -> MAILBOX(1) = 1
  (emit-save-read +bar0+ #x409804 #x98)   ; 1
  (emit-mmio-w32 +bar0+ #x409804 #x00)
  (emit-mmio-w32 +bar0+ #x409504 #x39)    ; start_ctxsw -> MAILBOX(1) = 1
  (emit-save-read +bar0+ #x409804 #x9C)   ; 1
  (emit-mmio-w32 +bar0+ #x409504 #x7F)    ; other method -> MAILBOX(0) = 1
  (emit-save-read +bar0+ #x409800 #xA0)   ; 1
  (emit-mmio-w32 +bar0+ #x409800 #x00)
  (emit-mmio-w32 +bar0+ #x409130 #x02)    ; CPUCTL_ALIAS STARTCPU -> MAILBOX(0) = 1
  (emit-save-read +bar0+ #x409800 #xA4)   ; 1
  (emit-mmio-w32 +bar0+ #x409A10 #xFF)    ; ARB_CTX_CMD self-clears bits 4:0
  (emit-save-read +bar0+ #x409A10 #xA8)   ; #xE0

  ;; 8. BAR1: physical mode refused, 64 KiB big page walk, unmapped drop
  (emit-mmio-w32 +bar0+ #x1704 0)
  (emit-mmio-w32 +bar1+ #x10020 #xDEAD0001)
  (emit-save-read +bar1+ #x10020 #xAC)    ; 0
  (emit-mmio-w32 +bar0+ #x1704 (logior #x80000000 (ash +bar1-inst+ -12)))
  (emit-mmio-w32 +bar1+ #x10020 #x11223344)
  (emit-save-read +bar1+ #x10020 #xB0)    ; #x11223344
  (emit-mmio-w32 +bar1+ #x00020 #xBEEFCAFE)
  (emit-save-read +bar1+ #x00020 #xB4)    ; 0

  ;; Completion marker and park in WFI
  (emit-imm32 0 +shared+)
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 0 #x00))
  (emit +insn-wfi+))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 64)
    (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  ;; Prepare BAR1 64 KiB big-page tables in DRAM (big64 = bit 11 in w128).
  ;; PTE 0 (offset 00000h) stays unmapped; PTE 1 (offset 10000h) maps to +bar1-data+.
  (dev-dma-write32 +bar1-data+ 0)
  (dev-dma-write32 (+ +bar1-data+ #x20) 0)
  (dev-dma-write32 (+ +bar1-inst+ #x200) (logior +bar1-pdb+ (ash 1 11)))
  (dev-dma-write32 (+ +bar1-inst+ #x204) 0)
  (dev-dma-write32 +bar1-pdb+ (logior (ash (ash +bar1-pte+ -12) 4) 1))
  (dev-dma-write32 (+ +bar1-pdb+ 4) 0)
  (dev-dma-write32 +bar1-pte+ 0)
  (dev-dma-write32 (+ +bar1-pte+ 8) (logior (ash (ash +bar1-data+ -12) 4) 1))
  (emit-el3-stub)
  (emit-el1-main)
  ;; Power on CCPLEX Core 0 via PMC/FLOW/SB/CAR
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (dotimes (i 2000)
    (ccplex-step)
    (when (= (dev-dma-read32 +shared+) +done-mark+)
      (return)))
  (check "completion marker" (dev-dma-read32 +shared+) +done-mark+)
  (check "GM20B PMC_INTR_EN_CLEAR_0 clears enable and updates INTR_0"
         (list (dev-dma-read32 (+ +shared+ #x04))
               (dev-dma-read32 (+ +shared+ #x08))
               (dev-dma-read32 (+ +shared+ #x0C))
               (dev-dma-read32 (+ +shared+ #x10)))
         '(#x00001010 #x00000012 #x00000012 #x00000010))
  (check "GM20B GPC_BCAST_NDIV_SLOWDOWN_DEBUG mirrors EN_DYNRAMP"
         (list (dev-dma-read32 (+ +shared+ #x14))
               (dev-dma-read32 (+ +shared+ #x18)))
         '(#x01000000 0))
  (check "GM20B FB/L2 flushes and MMU_VPR_INFO FETCH self-clear"
         (list (dev-dma-read32 (+ +shared+ #x1C))
               (dev-dma-read32 (+ +shared+ #x20))
               (dev-dma-read32 (+ +shared+ #x24))
               (dev-dma-read32 (+ +shared+ #x28))
               (dev-dma-read32 (+ +shared+ #x2C)))
         '(#x10 #x20 #x30 #x40 #x10))
  (check "GM20B PTOP RO topology and DEVICE_INFO for GR and CE2"
         (list (dev-dma-read32 (+ +shared+ #x30))
               (dev-dma-read32 (+ +shared+ #x34))
               (dev-dma-read32 (+ +shared+ #x38))
               (dev-dma-read32 (+ +shared+ #x3C))
               (dev-dma-read32 (+ +shared+ #x40))
               (dev-dma-read32 (+ +shared+ #x44))
               (dev-dma-read32 (+ +shared+ #x48)))
         '(1 1 2 #x8006183E 3 #x84002A36 #x0F))
  (check "GM20B PRI ring master command, results, and RO station counts"
         (list (dev-dma-read32 (+ +shared+ #x4C))
               (dev-dma-read32 (+ +shared+ #x50))
               (dev-dma-read32 (+ +shared+ #x54))
               (dev-dma-read32 (+ +shared+ #x58))
               (dev-dma-read32 (+ +shared+ #x5C)))
         '(#xC0 1 1 1 1))
  (check "GM20B PMU Falcon STARTCPU halts with MAILBOX0=0 and MAILBOX1 kept"
         (list (dev-dma-read32 (+ +shared+ #x60))
               (dev-dma-read32 (+ +shared+ #x64))
               (dev-dma-read32 (+ +shared+ #x68)))
         '(#x10 0 #xCAFEBABE))
  (check "GM20B FECS STARTCPU, MAILBOX_SET/CLEAR, and CPUCTL_ALIAS"
         (list (dev-dma-read32 (+ +shared+ #x6C))
               (dev-dma-read32 (+ +shared+ #x70))
               (dev-dma-read32 (+ +shared+ #x74))
               (dev-dma-read32 (+ +shared+ #x78))
               (dev-dma-read32 (+ +shared+ #xA4))
               (dev-dma-read32 (+ +shared+ #xA8)))
         '(#x10 #x10 1 #x0A 1 #xE0))
  (check "GM20B FECS METHOD_PUSH image sizes, bind, ctxsw, and default pass"
         (list (dev-dma-read32 (+ +shared+ #x7C))
               (dev-dma-read32 (+ +shared+ #x80))
               (dev-dma-read32 (+ +shared+ #x84))
               (dev-dma-read32 (+ +shared+ #x88))
               (dev-dma-read32 (+ +shared+ #x8C))
               (dev-dma-read32 (+ +shared+ #x90))
               (dev-dma-read32 (+ +shared+ #x94))
               (dev-dma-read32 (+ +shared+ #x98))
               (dev-dma-read32 (+ +shared+ #x9C))
               (dev-dma-read32 (+ +shared+ #xA0)))
         '(#x20000 #x20010 #x1000 #x10000 #x1000 #x1000 1 1 1 1))
  (check "GM20B BAR1 physical refusal, 64 KiB big page DRAM write, and unmapped drop"
         (list (dev-dma-read32 (+ +shared+ #xAC))
               (dev-dma-read32 (+ +shared+ #xB0))
               (dev-dma-read32 (+ +bar1-data+ #x20))
               (dev-dma-read32 (+ +shared+ #xB4)))
         '(0 #x11223344 #x11223344 0))
  (check "unmapped MMIO count" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_gm20b_fecs_pmu_bar1: all passed~%"))

(run-test)
