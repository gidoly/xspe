;;;; ccplex_car_flow_fuse_evp.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying four uncovered Tegra X1 low-level SoC subsystems:
;;;;   1. CAR (6000_6000h): OSC_FREQ_DET (+058h) self-clearing trigger and RO
;;;;      OSC_FREQ_DET_STATUS (+05Ch) for win=0 and win=3, PLLE_MISC.LOCK (bit 11)
;;;;      gated by PLLE_BASE enable (+0E8h/+0ECh), and SET/CLR register pairs
;;;;      (RST_DEV_L +300h/+304h, CLK_ENB_L +320h/+324h, CLK_ENB_X +284h/+288h).
;;;;   2. FLOW_CTLR (6000_7000h): RAM_REPAIR (+040h) REQ->STS completion,
;;;;      HALT_COP_EVENTS (+004h) latch and wake helper, HALT_CPU1..3_EVENTS
;;;;      (+014h/+01Ch/+024h) halt tracking, and CPU1..3_CSR (+018h/+020h/+028h)
;;;;      independent W1C EVENT_FLAG/INTR_FLAG preserving R/W bits.
;;;;   3. EVP (6000_F000h), RES_SEMA (6000_1000h), and ARB_SEMA (6000_2000h):
;;;;      EVP_COP_*_VECTOR (+200h..+21Ch) R/W round-trip matching evp-cop-vector,
;;;;      RES_SEMA SHRD_SMP_STA RO / SET W1S / CLR W1C semantics, and ARB_SEMA
;;;;      SMP_GNT_ST RO / REQ_ST RO=0 / GET W1S / PUT W1C semantics.
;;;;   4. FUSE (7000_F800h): FUSE_BYPASS (+024h) gating direct writes to cached
;;;;      fuse words (+1DCh), FUSE_CTRL=2 WRITE bitwise-OR + FUSE_CTRL=1 READ
;;;;      verification, and sticky-1 FUSE_WRITE_ACCESS_SW (+030h) bit 0 locking
;;;;      subsequent FUSE_WDATA, FUSE_CTRL=2, and bypassed writes while reporting
;;;;      bit 16 on readback.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+      #xFFFFFFFF)
(defconstant +res-sema+ #x60001000)
(defconstant +arb-sema+ #x60002000)
(defconstant +car+      #x60006000)
(defconstant +flow+     #x60007000)
(defconstant +sb+       #x6000C000)
(defconstant +evp+      #x6000F000)
(defconstant +pmc+      #x7000E400)
(defconstant +fuse+     #x7000F800)
(defconstant +gicd+     #x50041000)
(defconstant +gicc+     #x50042000)
(defconstant +tzram+    #x7C010000)

;; DRAM layout (NS EL1h code, SP_EL1, shared results mailbox)
(defconstant +el1-code+ #x80010000)
(defconstant +sp-base+  #x80018000)
(defconstant +shared+   #x80020000)

(defconstant +done-mark+ #xBEEF0080)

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
(defun a64-mov-sp (rn)       (logior #x91000000 (ash rn 5) 31))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))

(defconstant +insn-isb+  #xD5033FDF)
(defconstant +insn-nop+  #xD503201F)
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
  (emit-imm32 0 base)
  (emit-imm32 1 val)
  (emit (a64-strw 1 0 off)))

(defun emit-save-read (base off shared-off)
  (emit-imm32 0 base)
  (emit (a64-ldrw 1 0 off))
  (emit-imm32 2 +shared+)
  (emit (a64-strw 1 2 shared-off)))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Initialize GIC in Secure EL3 BEFORE SCR_EL3.NS=1
  (emit-mmio-w32 +gicd+ #x000 3)    ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicc+ #x004 #xFF) ; GICC_PMR = 0xFF
  (emit-mmio-w32 +gicc+ #x000 3)    ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Drop to NS EL1h in DRAM
  (emit-imm32 0 #x80000000)        ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x401)              ; SCR_EL3.RW | SCR_EL3.NS
  (emit (a64-msr-scr-el3 0))
  (emit +insn-isb+)
  (emit-imm32 0 #x3C5)              ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-eret+))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit +insn-nop+)

  ;; --- Part 1: CAR OSC_FREQ_DET, PLLE lock, and SET/CLR register pairs ---
  (emit-mmio-w32 +car+ #x058 #x80000000) ; trigger win=0
  (emit-save-read +car+ #x058 #x04)      ; expect 0 (bit 31 self-cleared)
  (emit-save-read +car+ #x05C #x08)      ; expect (38400000 * 1) >> 15 = 1171 (#x0493)
  (emit-mmio-w32 +car+ #x058 #x80000003) ; trigger win=3
  (emit-save-read +car+ #x058 #x0C)      ; expect #x00000003
  (emit-save-read +car+ #x05C #x10)      ; expect (38400000 * 4) >> 15 = 4687 (#x124F)
  (emit-mmio-w32 +car+ #x05C #xDEADBEEF) ; RO write must be ignored
  (emit-save-read +car+ #x05C #x14)      ; expect #x124F

  ;; PLLE_MISC.LOCK (bit 11) tracks PLLE_BASE enable (bits 31:30)
  (emit-save-read +car+ #x0EC #x18)      ; expect 0 (disabled)
  (emit-mmio-w32 +car+ #x0E8 #x40000000) ; enable PLLE_BASE bit 30
  (emit-save-read +car+ #x0EC #x1C)      ; expect #x00000800 (LOCK bit 11)
  (emit-mmio-w32 +car+ #x0E8 #x00000000) ; disable PLLE_BASE
  (emit-save-read +car+ #x0EC #x20)      ; expect 0

  ;; SET/CLR pairs: RST_DEV_L (+300/+304 -> +004), CLK_ENB_L (+320/+324 -> +010), CLK_ENB_X (+284/+288 -> +280)
  (emit-mmio-w32 +car+ #x300 #x000000A5)
  (emit-save-read +car+ #x304 #x24)      ; read CLR -> expect #xA5
  (emit-mmio-w32 +car+ #x304 #x00000005)
  (emit-save-read +car+ #x004 #x28)      ; read base -> expect #xA0
  (emit-mmio-w32 +car+ #x320 #x00001234)
  (emit-mmio-w32 +car+ #x324 #x00000204)
  (emit-save-read +car+ #x010 #x2C)      ; expect #x1030
  (emit-mmio-w32 +car+ #x284 #x0000000F)
  (emit-mmio-w32 +car+ #x288 #x00000006)
  (emit-save-read +car+ #x280 #x30)      ; expect #x09

  ;; --- Part 2: FLOW_CTLR RAM_REPAIR, HALT_COP/CPU1..3, CPU1..3_CSR W1C ---
  (emit-mmio-w32 +flow+ #x040 1)         ; RAM_REPAIR.REQ = 1
  (emit-save-read +flow+ #x040 #x34)     ; expect bit 1 STS set (3)
  (emit-mmio-w32 +flow+ #x004 #x40000000) ; HALT_COP_EVENTS mode=2 (STOP)
  (emit-save-read +flow+ #x004 #x38)     ; expect #x40000000
  ;; Halt CPU1..3 (mode=4 = #x80000000), read back CPU1..3_CSR W1C behavior
  (emit-mmio-w32 +flow+ #x014 #x80000000) ; HALT_CPU1_EVENTS
  (emit-mmio-w32 +flow+ #x01C #x80000000) ; HALT_CPU2_EVENTS
  (emit-mmio-w32 +flow+ #x024 #x80000000) ; HALT_CPU3_EVENTS
  (emit-save-read +flow+ #x018 #x3C)     ; CPU1_CSR initial (seeded #xC003)
  (emit-mmio-w32 +flow+ #x018 #x00004003) ; W1C EVENT_FLAG (bit 14), keep R/W=3
  (emit-save-read +flow+ #x018 #x40)     ; expect #x8003
  (emit-mmio-w32 +flow+ #x020 #x00008003) ; W1C INTR_FLAG (bit 15), keep R/W=3
  (emit-save-read +flow+ #x020 #x44)     ; expect #x4003
  (emit-mmio-w32 +flow+ #x028 #x0000C001) ; W1C both flags, update R/W to 1
  (emit-save-read +flow+ #x028 #x48)     ; expect #x0001

  ;; --- Part 3: EVP COP vectors + RES_SEMA + ARB_SEMA ---
  (dotimes (k 8)
    (emit-mmio-w32 +evp+ (+ #x200 (* k 4)) (+ #x40010000 (* k #x100))))
  (emit-save-read +evp+ #x200 #x4C)
  (emit-save-read +evp+ #x21C #x50)

  ;; RES_SEMA: +00h RO, +04h W1S, +08h W1C
  (emit-mmio-w32 +res-sema+ #x00 #xFFFFFFFF) ; ignored (RO)
  (emit-save-read +res-sema+ #x00 #x54)      ; expect 0
  (emit-mmio-w32 +res-sema+ #x04 #x0000005A) ; SET
  (emit-save-read +res-sema+ #x04 #x58)      ; readback SET -> #x5A
  (emit-mmio-w32 +res-sema+ #x08 #x0000000A) ; CLR partial
  (emit-save-read +res-sema+ #x08 #x5C)      ; readback CLR -> #x50

  ;; ARB_SEMA: +00h RO, +04h GET (W1S), +08h PUT (W1C), +0Ch REQ_ST RO=0
  (emit-mmio-w32 +arb-sema+ #x00 #xFFFFFFFF) ; ignored (RO)
  (emit-mmio-w32 +arb-sema+ #x04 #x0000000C) ; GET bits 2,3
  (emit-save-read +arb-sema+ #x00 #x60)      ; expect #x0C
  (emit-save-read +arb-sema+ #x0C #x64)      ; REQ_ST expect 0
  (emit-mmio-w32 +arb-sema+ #x08 #x00000004) ; PUT bit 2
  (emit-save-read +arb-sema+ #x00 #x68)      ; expect #x08

  ;; --- Part 4: FUSE BYPASS gate, FUSE_CTRL=2 WRITE, WRITE_ACCESS_SW sticky lock ---
  (emit-mmio-w32 +fuse+ #x1DC #x11223344)    ; ignored without BYPASS
  (emit-save-read +fuse+ #x1DC #x6C)         ; expect 0
  (emit-mmio-w32 +fuse+ #x024 1)             ; BYPASS = 1
  (emit-mmio-w32 +fuse+ #x1DC #x00000055)    ; direct write allowed in BYPASS
  (emit-save-read +fuse+ #x1DC #x70)         ; expect #x55
  (emit-mmio-w32 +fuse+ #x024 0)             ; BYPASS = 0
  (emit-mmio-w32 +fuse+ #x004 #x37)          ; FUSE_ADDR -> +1DCh (100h + 37h*4)
  (emit-mmio-w32 +fuse+ #x00C #x0000A500)    ; FUSE_WDATA
  (emit-mmio-w32 +fuse+ #x000 2)             ; FUSE_CTRL = WRITE (ORs into +1DCh)
  (emit-mmio-w32 +fuse+ #x000 1)             ; FUSE_CTRL = READ
  (emit-save-read +fuse+ #x008 #x74)         ; FUSE_RDATA expect #xA555

  ;; Lock writes via sticky-1 FUSE_WRITE_ACCESS_SW (+030h bit 0)
  (emit-mmio-w32 +fuse+ #x030 1)             ; lock SW write access
  (emit-save-read +fuse+ #x030 #x78)         ; expect #x00010001 (bit 16 + bit 0)
  (emit-mmio-w32 +fuse+ #x030 0)             ; attempt to clear (sticky-1)
  (emit-save-read +fuse+ #x030 #x7C)         ; still #x00010001
  (emit-mmio-w32 +fuse+ #x00C #xFFFF0000)    ; blocked
  (emit-mmio-w32 +fuse+ #x000 2)             ; FUSE_CTRL = WRITE (blocked)
  (emit-mmio-w32 +fuse+ #x024 1)             ; BYPASS = 1
  (emit-mmio-w32 +fuse+ #x1DC #xDEADBEEF)    ; blocked by WRITE_ACCESS_SW
  (emit-save-read +fuse+ #x1DC #x80)         ; expect #xA555 unchanged

  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit +insn-wfi+))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 64) (dev-dma-write32 (+ +shared+ (* i 4)) 0))

  ;; Pre-seed CPU1..3_CSR with EVENT_FLAG (bit 14), INTR_FLAG (bit 15), and R/W bits 1:0 = 3
  (dolist (off '(#x018 #x020 #x028))
    (setf (dev-reg sys.nx.soc::*flow* off) #xC003))

  (emit-el3-stub)
  (emit-el1-program)

  ;; Power on Core 0 and release from reset at TZRAM (Secure EL3)
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((c0 (aref *ccplex* 0)))
    (dotimes (i 2000)
      (declare (ignore i))
      (when (and (= (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)
                 (/= (a64-wait c0) 0))
        (return))
      (ccplex-step)))

  (check "completion marker" (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)

  ;; Part 1: CAR
  (check "CAR OSC_FREQ_DET win=0 self-clear and RO status 0x0493"
         (list (dev-dma-read32 (+ +shared+ #x04))
               (dev-dma-read32 (+ +shared+ #x08)))
         '(0 #x0493))
  (check "CAR OSC_FREQ_DET win=3 status 0x124F and RO write ignored"
         (list (dev-dma-read32 (+ +shared+ #x0C))
               (dev-dma-read32 (+ +shared+ #x10))
               (dev-dma-read32 (+ +shared+ #x14)))
         '(3 #x124F #x124F))
  (check "CAR PLLE_MISC.LOCK (bit 11) tracks PLLE_BASE enable"
         (list (dev-dma-read32 (+ +shared+ #x18))
               (dev-dma-read32 (+ +shared+ #x1C))
               (dev-dma-read32 (+ +shared+ #x20)))
         '(0 #x800 0))
  (check "CAR RST_DEV_L, CLK_ENB_L, and CLK_ENB_X SET/CLR pairs"
         (list (dev-dma-read32 (+ +shared+ #x24))
               (dev-dma-read32 (+ +shared+ #x28))
               (dev-dma-read32 (+ +shared+ #x2C))
               (dev-dma-read32 (+ +shared+ #x30)))
         '(#xA5 #xA0 #x1030 #x09))

  ;; Part 2: FLOW_CTLR
  (check "FLOW RAM_REPAIR REQ sets STS bit 1"
         (dev-dma-read32 (+ +shared+ #x34)) 3)
  (check "FLOW HALT_COP_EVENTS latched and flow-cop-wake clears it"
         (let ((before (sys.nx.soc::flow-cop-halted-p)))
           (sys.nx.soc::flow-cop-wake)
           (list (dev-dma-read32 (+ +shared+ #x38))
                 before
                 (sys.nx.soc::flow-cop-halted-p)))
         '(#x40000000 1 0))
  (check "FLOW HALT_CPU1..3_EVENTS latched in flow-cpu-halted-p"
         (list (sys.nx.soc::flow-cpu-halted-p 0)
               (sys.nx.soc::flow-cpu-halted-p 1)
               (sys.nx.soc::flow-cpu-halted-p 2)
               (sys.nx.soc::flow-cpu-halted-p 3))
         '(0 1 1 1))
  (check "FLOW CPU1..3_CSR W1C EVENT_FLAG/INTR_FLAG preserve R/W bits"
         (list (dev-dma-read32 (+ +shared+ #x3C))
               (dev-dma-read32 (+ +shared+ #x40))
               (dev-dma-read32 (+ +shared+ #x44))
               (dev-dma-read32 (+ +shared+ #x48)))
         '(#xC003 #x8003 #x4003 #x0001))

  ;; Part 3: EVP + RES_SEMA + ARB_SEMA
  (check "EVP COP vectors 0..7 match evp-cop-vector"
         (let ((ok 1))
           (dotimes (k 8)
             (when (/= (sys.nx.soc::evp-cop-vector k) (+ #x40010000 (* k #x100)))
               (setq ok 0)))
           (list ok
                 (dev-dma-read32 (+ +shared+ #x4C))
                 (dev-dma-read32 (+ +shared+ #x50))))
         '(1 #x40010000 #x40010700))
  (check "RES_SEMA SHRD_SMP_STA RO, SET W1S, and CLR W1C"
         (list (dev-dma-read32 (+ +shared+ #x54))
               (dev-dma-read32 (+ +shared+ #x58))
               (dev-dma-read32 (+ +shared+ #x5C)))
         '(0 #x5A #x50))
  (check "ARB_SEMA SMP_GNT_ST RO, REQ_ST RO=0, GET W1S, and PUT W1C"
         (list (dev-dma-read32 (+ +shared+ #x60))
               (dev-dma-read32 (+ +shared+ #x64))
               (dev-dma-read32 (+ +shared+ #x68)))
         '(#x0C 0 #x08))

  ;; Part 4: FUSE
  (check "FUSE BYPASS gates direct write to cached fuse word"
         (list (dev-dma-read32 (+ +shared+ #x6C))
               (dev-dma-read32 (+ +shared+ #x70)))
         '(0 #x55))
  (check "FUSE_CTRL WRITE ORs into +1DCh and READ returns 0xA555"
         (dev-dma-read32 (+ +shared+ #x74)) #xA555)
  (check "FUSE_WRITE_ACCESS_SW sticky-1 bit 0 reports bit 16 and blocks writes"
         (list (dev-dma-read32 (+ +shared+ #x78))
               (dev-dma-read32 (+ +shared+ #x7C))
               (dev-dma-read32 (+ +shared+ #x80)))
         '(#x00010001 #x00010001 #xA555))

  (check "unmapped MMIO count" *soc-unmapped* 0)
  (format t "nx_ccplex_car_flow_fuse_evp: all passed~%"))

(run-test)
