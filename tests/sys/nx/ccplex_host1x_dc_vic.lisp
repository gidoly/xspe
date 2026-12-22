;;;; ccplex_host1x_dc_vic.lisp - T210 CCPLEX A57 Host1x (0x50000000), DC-A (0x54200000),
;;;; and Falcon media engines VIC (0x54340000) / NVDEC (0x54480000) bringup test:
;;;; syncpoint thresholds/CPU_INCR/MLOCK/BASE + GIC SPI 65, DC window activation,
;;;; GENERAL_INCR_SYNCPT (IMMEDIATE/FRAME_DONE), CONT_SYNCPT_VSYNC, SYNCPT_SOFT_RESET,
;;;; FRAME_END/V_BLANK + GIC SPI 73 / LIC bank 2 bit 9, and VIC/NVDEC host registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-host1x-dc-vic
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-host1x-dc-vic)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+    #xFFFFFFFF)
(defconstant +host1x+ #x50000000)
(defconstant +dc+     #x54200000)
(defconstant +vic+    #x54340000)
(defconstant +nvdec+  #x54480000)
(defconstant +car+    #x60006000)
(defconstant +flow+   #x60007000)
(defconstant +sb+     #x6000C000)
(defconstant +pmc+    #x7000E400)
(defconstant +tzram+  #x7C010000)
(defconstant +gicd-ctlr+      #x50041000)
(defconstant +gicd-isenabler3+ #x5004110C)
(defconstant +gicd-ispendr3+  #x5004120C)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))
(defun syncpt (n) (r32 (+ +host1x+ #x3080 (* 4 n))))

;; Minimal AArch64 instruction encoders (matched against ccplex_mc_smmu_emc).
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defvar *emit-pc* 0)
(defvar *emit-n* 0)
(defvar *ccplex-powered* nil)

(defun emit-begin ()
  (setq *emit-pc* +tzram+ *emit-n* 0))

(defun emit (insn)
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4) *emit-n* (+ *emit-n* 1)))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-w32 (off val)
  (emit-imm32 1 val)
  (emit (a64-strw 1 0 off)))

(defun emit-r32 (rd off)
  (emit (a64-ldrw rd 0 off)))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun emit-run-a64 ()
  (emit #x14000000) ; b .
  (unless *ccplex-powered*
    (power-on-parts '(0 15 14))
    (w32 (+ +flow+ #x040) 1)     ; FLOW_CTLR_RAM_REPAIR
    (w32 (+ +sb+ #x230) +tzram+) ; SB_AA64_RESET_LOW
    (w32 (+ +sb+ #x234) 0)       ; SB_AA64_RESET_HIGH
    (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
    (setq *ccplex-powered* t))
  (dotimes (i (+ *emit-n* 2)) (ccplex-step)))

(defun reset-for-a64 ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0 *ccplex-powered* nil))

(defun test-ccplex-host1x-syncpt-irq ()
  (reset-for-a64)
  ;; Enable GIC distributor + SPI 65 (IRQ 97 = 32 + 65) in ISENABLER3 bit 1
  (w32 +gicd-ctlr+ 1)
  (w32 +gicd-isenabler3+ (ash 1 1))
  ;; Pass 1: SYNCPT_BASE_0, MLOCK_0 acquire/release, threshold=2, CPU_INCR x2 -> IRQ
  (emit-begin)
  (emit-imm32 0 +host1x+)
  (emit-w32 #x2700 #x12345678)   ; SYNCPT_BASE_0 (masked to 16 bits)
  (emit-r32 2 #x2700)            ; x2 = #x5678
  (emit-r32 3 #x23C0)            ; x3 = MLOCK_0 acquire (0)
  (emit-r32 4 #x2440)            ; x4 = MLOCK_OWNER_0 (2 = CPU)
  (emit-w32 #x23C0 0)            ; release MLOCK_0
  (emit-r32 5 #x2440)            ; x5 = MLOCK_OWNER_0 after release (0)
  (emit-w32 #x3380 2)            ; SYNCPT_THRESH_0 = 2
  (emit-w32 #x3020 1)            ; SYNCPT_THRESH_INT_ENABLE_CPU0_0 bit 0
  (emit-w32 #x3060 1)            ; SYNCPT_CPU_INCR_0 bit 0 (1)
  (emit-w32 #x3060 1)            ; SYNCPT_CPU_INCR_0 bit 0 (2)
  (emit-r32 6 #x3080)            ; x6 = SYNCPT_0 (2)
  (emit-r32 7 #x2100)            ; x7 = HOST1X_SYNC_INTSTATUS (bit 30)
  (emit-r32 8 #x2F80)            ; x8 = SYNCPT_THRESH_CPU0_INT_STATUS_0 (1)
  (emit-run-a64)
  (sys.nx.soc::soc-irqs)
  (let ((c0 (aref *ccplex* 0)))
    (check "CCPLEX A57 Host1x SYNCPT_BASE_0 mask and MLOCK_0 acquire/release"
           (list (aref (isa.a64:a64-x c0) 2)
                 (aref (isa.a64:a64-x c0) 3)
                 (aref (isa.a64:a64-x c0) 4)
                 (aref (isa.a64:a64-x c0) 5))
           '(#x5678 0 2 0))
    (check "CCPLEX A57 Host1x CPU_INCR reaches threshold and asserts GIC SPI 65"
           (list (aref (isa.a64:a64-x c0) 6)
                 (aref (isa.a64:a64-x c0) 7)
                 (aref (isa.a64:a64-x c0) 8)
                 (ldb (byte 1 1) (r32 +gicd-ispendr3+)))
           '(2 #x40000000 1 1)))
  ;; Pass 2: W1C ack threshold hit and verify GIC SPI 65 deasserts
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (emit-begin)
  (emit-imm32 0 +host1x+)
  (emit-w32 #x2F80 1)            ; W1C SYNCPT_THRESH_CPU0_INT_STATUS_0
  (emit-r32 2 #x2100)            ; x2 = HOST1X_SYNC_INTSTATUS after ack (0)
  (emit-r32 3 #x2F80)            ; x3 = CPU0 status after ack (0)
  (emit-run-a64)
  (sys.nx.soc::soc-irqs)
  (let ((c0 (aref *ccplex* 0)))
    (check "CCPLEX A57 Host1x W1C ack clears INTSTATUS and GIC SPI 65"
           (list (aref (isa.a64:a64-x c0) 2)
                 (aref (isa.a64:a64-x c0) 3)
                 (ldb (byte 1 1) (r32 +gicd-ispendr3+)))
           '(0 0 0))))

(defun test-ccplex-dc-window-syncpt-irq ()
  (reset-for-a64)
  ;; Enable GIC distributor + SPI 73 (IRQ 105 = 32 + 73) in ISENABLER3 bit 9
  (w32 +gicd-ctlr+ 1)
  (w32 +gicd-isenabler3+ (ash 1 9))
  ;; Pass 1: activate window A, enable C_DISPLAY + FRAME_END/V_BLANK, queue IMMEDIATE + FRAME_DONE
  (emit-begin)
  (emit-imm32 0 +dc+)
  (emit-w32 (* 4 #x42) #x10)       ; DISPLAY_WINDOW_HEADER
  (emit-w32 (* 4 #x703) #x0C)      ; COLOR_DEPTH (B8G8R8A8)
  (emit-w32 (* 4 #x700) #x40000000) ; WIN_OPTIONS (WIN_ENABLE)
  (emit-w32 (* 4 #x41) #x03)       ; STATE_CONTROL
  (emit-w32 (* 4 #x40) 2)          ; CMD_STATE_ACCESS = assembly
  (emit-r32 2 (* 4 #x41))          ; x2 = STATE_CONTROL self-cleared (0)
  (emit-r32 3 (* 4 #x700))         ; x3 = active WIN_OPTIONS (bit 30 set)
  (emit-w32 (* 4 #x40) 0)          ; CMD_STATE_ACCESS = active
  (emit-w32 (* 4 #x32) #x20)       ; C_DISPLAY mode
  (emit-w32 (* 4 #x39) #x06)       ; INT_ENABLE FRAME_END | V_BLANK
  (emit-w32 #x00 3)                ; GENERAL_INCR_SYNCPT IMMEDIATE syncpt 3
  (emit-w32 #x00 (logior (ash 5 8) 4)) ; GENERAL_INCR_SYNCPT FRAME_DONE syncpt 4
  (emit-run-a64)
  (let ((c0 (aref *ccplex* 0)))
    (check "CCPLEX A57 DC window A activation and IMMEDIATE syncpt 3"
           (list (aref (isa.a64:a64-x c0) 2)
                 (ldb (byte 1 30) (aref (isa.a64:a64-x c0) 3))
                 (syncpt 3)
                 (syncpt 4))
           '(0 1 1 0)))
  (soc-advance sys.nx.soc::+frame-us+)
  (sys.nx.soc::soc-irqs)
  (check "CCPLEX A57 DC frame end advances syncpt 4 and asserts GIC SPI 73 + LIC bank 2 bit 9"
         (list (syncpt 4)
               (logand (r32 (+ +dc+ (* 4 #x37))) #x06)
               (ldb (byte 1 9) (r32 +gicd-ispendr3+))
               (ldb (byte 1 9) (aref sys.nx.soc::*lic-isr* 2)))
         '(1 #x06 1 1))
  ;; Pass 2: W1C clear INT_STATUS, arm CONT_SYNCPT_VSYNC (5), queue & SOFT_RESET syncpt 6
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (emit-begin)
  (emit-imm32 0 +dc+)
  (emit-w32 (* 4 #x37) #x06)       ; W1C INT_STATUS
  (emit-w32 (* 4 #x28) (logior #x100 5)) ; CONT_SYNCPT_VSYNC syncpt 5
  (emit-w32 #x00 (logior (ash 5 8) 6))   ; queue FRAME_DONE syncpt 6
  (emit-w32 #x04 1)                ; SYNCPT_SOFT_RESET
  (emit-r32 2 #x04)                ; x2 = SYNCPT_SOFT_RESET (0)
  (emit-run-a64)
  (sys.nx.soc::soc-irqs)
  (check "CCPLEX A57 DC W1C clears GIC SPI 73 and LIC bank 2 bit 9"
         (list (aref (isa.a64:a64-x (aref *ccplex* 0)) 2)
               (ldb (byte 1 9) (r32 +gicd-ispendr3+))
               (ldb (byte 1 9) (aref sys.nx.soc::*lic-isr* 2)))
         '(0 0 0))
  (soc-advance sys.nx.soc::+frame-us+)
  (check "CCPLEX A57 DC VSYNC ticks syncpt 5 and SOFT_RESET drops syncpt 6"
         (list (syncpt 5) (syncpt 6))
         '(1 0)))

(defun test-ccplex-vic-nvdec-falcon ()
  (reset-for-a64)
  (emit-begin)
  ;; VIC (0x54340000)
  (emit-imm32 0 +vic+)
  (emit-w32 #x1040 #xA0000001)     ; MAILBOX0
  (emit-w32 #x1044 #xB0000001)     ; MAILBOX1
  (emit-w32 #x1048 #xC0000001)     ; ITFEN
  (emit-w32 #x1000 #x5A)           ; IRQSTAT set
  (emit-w32 #x1004 #x0A)           ; IRQSTAT clr
  (emit-w32 #x1010 #xF0)           ; IRQMASK set
  (emit-w32 #x1014 #x30)           ; IRQMASK clr
  (emit-w32 #x1104 #x12340001)     ; BOOTVEC
  (emit-w32 #x110C #x1)            ; DMACTL
  (emit-w32 #x1100 #x2)            ; CPUCTL start -> halted (#x10)
  (emit-r32 2 #x1040)              ; x2 = VIC MAILBOX0
  (emit-r32 3 #x1008)              ; x3 = VIC IRQSTAT
  (emit-r32 4 #x1018)              ; x4 = VIC IRQMASK
  (emit-r32 5 #x1100)              ; x5 = VIC CPUCTL
  (emit-r32 6 #x104C)              ; x6 = VIC IDLESTATE
  (emit-r32 7 #x1108)              ; x7 = VIC HWCFG
  ;; NVDEC (0x54480000)
  (emit-imm32 0 +nvdec+)
  (emit-w32 #x1040 #xA0000003)     ; MAILBOX0
  (emit-w32 #x1104 #x12340003)     ; BOOTVEC
  (emit-w32 #x1100 #x2)            ; CPUCTL start -> halted (#x10)
  (emit-r32 8 #x1040)              ; x8 = NVDEC MAILBOX0
  (emit-r32 9 #x1100)              ; x9 = NVDEC CPUCTL
  (emit-r32 10 #x1108)             ; x10 = NVDEC HWCFG
  (emit-run-a64)
  (let ((c0 (aref *ccplex* 0)))
    (check "CCPLEX A57 VIC Falcon mailbox, IRQ, and CPUCTL/HWCFG"
           (list (aref (isa.a64:a64-x c0) 2)
                 (aref (isa.a64:a64-x c0) 3)
                 (aref (isa.a64:a64-x c0) 4)
                 (aref (isa.a64:a64-x c0) 5)
                 (aref (isa.a64:a64-x c0) 6)
                 (aref (isa.a64:a64-x c0) 7))
           '(#xA0000001 #x50 #xC0 #x10 0 #x00000404))
    (check "CCPLEX A57 NVDEC Falcon window distinct and CPUCTL/HWCFG valid"
           (list (aref (isa.a64:a64-x c0) 8)
                 (aref (isa.a64:a64-x c0) 9)
                 (aref (isa.a64:a64-x c0) 10)
                 (r32 (+ +vic+ #x1040)))
           '(#xA0000003 #x10 #x00000404 #xA0000001)))
  (check "no unmapped SoC accesses" *soc-unmapped* 0))

(test-ccplex-host1x-syncpt-irq)
(test-ccplex-dc-window-syncpt-irq)
(test-ccplex-vic-nvdec-falcon)
(format t "nx_ccplex_host1x_dc_vic: all passed~%")
