;;;; ccplex_flow_kfuse_actmon_adma_edge.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying four uncovered Tegra X1 hardware edge-case paths:
;;;;   1. FLOW_CTLR (6000_7000h): flow-cpu-sync halt/wake across cores 1..3 (mode 2 event wake,
;;;;      mode 4 IRQ wake with CSR bit-2 preservation & W1C INTR_FLAG, mode 1 + bit 10 IRQ_REQ
;;;;      wake), and WFI powergate entry/wakeup gated by CSR.ENABLE + WFI_BITMAP restoring
;;;;      PMC_PWRGATE_STATUS bit 11.
;;;;   2. KFUSE (7000_FC00h) & FUSE (7000_F800h): KFUSE_STATE RO (#x30000), ERRCOUNT RO=0,
;;;;      KEYADDR non-auto-inc hold, auto-inc wraparound 143->0, out-of-range read=0, sticky-1
;;;;      FUSE_PRIVATEKEYDISABLE masking PRIVATE_KEY0 to #xFFFFFFFF, and sticky-1
;;;;      FUSE_DISABLEREGPROGRAM locking FUSE_BYPASS, FUSE_WDATA, and FUSE_WRITE_ACCESS_SW (bit 16).
;;;;   3. ACTMON (6000_C800h): DEV_CTRL.AVG_ENABLE (bit 31) muxing DEV_AVG_COUNT (+20h) from
;;;;      DEV_COUNT (+0Ch), RO guards on GLB_STATUS (+000h) and DEV_AVG_COUNT, multi-device
;;;;      GLB_STATUS aggregation (dev 0 | dev 3 = #x09), and GIC-400 Group 1 SPI 45 (INTID 77)
;;;;      re-firing until both devices W1C ack DEV_INTR_STATUS (+24h).
;;;;   4. APE ADMA (702E_2000h) & AMISC (702E_C000h): GLOBAL_INT_SET/CLEAR mirroring into
;;;;      channels 0/5/21, per-channel SOFT_RESET isolating ch 5, and AMISC arbitrated semaphore
;;;;      direct CPU -> ADSP handoff on release.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+     #xFFFFFFFF)
(defconstant +gicd+    #x50041000)
(defconstant +gicc+    #x50042000)
(defconstant +car+     #x60006000)
(defconstant +flow+    #x60007000)
(defconstant +sb+      #x6000C000)
(defconstant +actmon+  #x6000C800)
(defconstant +pmc+     #x7000E400)
(defconstant +fuse+    #x7000F800)
(defconstant +kfuse+   #x7000FC00)
(defconstant +adma+    #x702E2000)
(defconstant +amisc+   #x702EC000)
(defconstant +tzram+   #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results/IRQ telemetry)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

;; GIC-400 SPI 45 (ACTMON, INTID 77 = 32 + 45; UNVERIFIED live boot)
(defconstant +irq-actmon+ 77)
(defconstant +done-mark+  #xBEEF0089)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))
(defun r32-mmio (pa)   (soc-read32 pa))

;; Minimal AArch64 encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm12)
  (logior #x11000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-tbz (rt bit imm14)
  (logior #x36000000 (ash (logand bit 31) 19) (ash (logand imm14 #x3FFF) 5) rt))
(defun a64-b (imm26)
  (logior #x14000000 (logand imm26 #x3FFFFFF)))
(defun a64-mov-sp (rn)       (logior #x91000000 (ash rn 5) 31))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt) (logior #xD518C000 rt))

(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-nop+     #xD503201F)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-daifclr+ #xD50342FF)
(defconstant +insn-wfi+     #xD503207F)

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
  ;; Configure GIC-400 Group 1 SPI 45 (ACTMON, INTID 77 = 32 + 45) in Secure EL3 before SCR_EL3.NS=1
  (emit-mmio-w32 +gicd+ #x000 3)          ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x088 #x00002000) ; GICD_IGROUPR2 bit 13 -> INTID 77 Group 1
  (emit-mmio-w32 +gicd+ #x108 #x00002000) ; GICD_ISENABLER2 bit 13 -> enable INTID 77
  (emit-mmio-w32 +gicd+ #x84C #x00000100) ; GICD_ITARGETSR19 byte 1 -> CPU 0
  (emit-mmio-w32 +gicc+ #x004 #xFF)       ; GICC_PMR = 0xFF
  (emit-mmio-w32 +gicc+ #x000 3)          ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Drop to NS EL1h in DRAM
  (emit-imm32 0 #x80000000)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x401)
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 #x3C5)
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-vbar-irq-handler ()
  ;; Fill VBAR_EL1+0x280 (Current EL with SP_ELx, IRQ)
  (emit-at (+ +vbar-base+ #x280) t)
  ;; Read GICC_IAR -> w10
  (emit-imm32 9 +gicc+)
  (emit (a64-ldrw 10 9 #x00C))
  ;; Record last INTID at +shared+#x90
  (emit-imm32 11 +shared+)
  (emit (a64-strw 10 11 #x90))
  ;; Increment IRQ count at +shared+#x94
  (emit (a64-ldrw 12 11 #x94))
  (emit (a64-addw-imm 12 12 1))
  (emit (a64-strw 12 11 #x94))
  ;; Read ACTMON GLB_STATUS -> w13; save first seen at +shared+#x98 if count==1
  (emit-imm32 14 +actmon+)
  (emit (a64-ldrw 13 14 #x000))
  ;; If bit 0 set, clear dev 0 (+0A4h); else clear dev 3 (+164h)
  (emit (a64-tbz 13 0 4))   ; skip 3 insns -> land on dev 3 clear
  (emit-imm32 15 1)
  (emit (a64-strw 15 14 #x0A4))
  (emit (a64-b 3))          ; skip dev 3 clear -> land on EOIR
  (emit-imm32 15 1)
  (emit (a64-strw 15 14 #x164))
  ;; Write GICC_EOIR
  (emit (a64-strw 10 9 #x010))
  (emit +insn-eret+))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)

  ;; --- 1. KFUSE (7000_FC00h) ---
  (emit-save-read +kfuse+ #x080 #x04)          ; KFUSE_STATE RO (#x30000)
  (emit-mmio-w32 +kfuse+ #x080 #xDEADBEEF)     ; ignored
  (emit-save-read +kfuse+ #x084 #x08)          ; KFUSE_ERRCOUNT RO (0)
  (emit-mmio-w32 +kfuse+ #x088 142)            ; non-auto-inc
  (emit-save-read +kfuse+ #x08C #x0C)          ; read 142 (#xAABBCCDD)
  (emit-save-read +kfuse+ #x08C #x10)          ; still 142 (#xAABBCCDD)
  (emit-save-read +kfuse+ #x088 #x14)          ; KEYADDR still 142
  (emit-mmio-w32 +kfuse+ #x088 #x0001008E)     ; auto-inc starting at 142
  (emit-save-read +kfuse+ #x08C #x18)          ; 142 -> #xAABBCCDD
  (emit-save-read +kfuse+ #x08C #x1C)          ; 143 -> #x11223344
  (emit-save-read +kfuse+ #x08C #x20)          ; wrap 0 -> #x55667788
  (emit-save-read +kfuse+ #x08C #x24)          ; 1 -> #x99AABBCC
  (emit-save-read +kfuse+ #x088 #x28)          ; KEYADDR = #x00010002
  (emit-mmio-w32 +kfuse+ #x088 200)            ; out of range >= 144
  (emit-save-read +kfuse+ #x08C #x2C)          ; reads 0

  ;; --- 2. FUSE sticky locks (7000_F800h) ---
  (emit-save-read +fuse+ #x1A4 #x30)           ; PRIVATE_KEY0 before lock (#x12345678)
  (emit-mmio-w32 +fuse+ #x028 1)               ; PRIVATEKEYDISABLE = 1
  (emit-mmio-w32 +fuse+ #x028 0)               ; sticky-1, cannot clear
  (emit-save-read +fuse+ #x028 #x34)           ; reads 1
  (emit-save-read +fuse+ #x1A4 #x38)           ; PRIVATE_KEY0 masked (#xFFFFFFFF)
  (emit-mmio-w32 +fuse+ #x02C 1)               ; DISABLEREGPROGRAM = 1
  (emit-mmio-w32 +fuse+ #x024 1)               ; BYPASS ignored
  (emit-mmio-w32 +fuse+ #x00C #xCAFEBABE)      ; WDATA ignored
  (emit-save-read +fuse+ #x024 #x3C)           ; BYPASS = 0
  (emit-save-read +fuse+ #x030 #x40)           ; WRITE_ACCESS_SW bit 16 = #x10000
  (emit-save-read +fuse+ #x00C #x44)           ; WDATA = 0

  ;; --- 3. ACTMON AVG_ENABLE mux & RO guards (6000_C800h) ---
  (emit-mmio-w32 +actmon+ #x08C #x00004321)    ; dev 0 DEV_COUNT
  (emit-mmio-w32 +actmon+ #x0A0 #xBAD0BAD0)    ; DEV_AVG_COUNT RO ignored
  (emit-mmio-w32 +actmon+ #x080 0)             ; AVG_ENABLE = 0
  (emit-save-read +actmon+ #x0A0 #x48)         ; raw DEV_AVG_COUNT = 0
  (emit-mmio-w32 +actmon+ #x080 #x80000000)    ; AVG_ENABLE = 1
  (emit-save-read +actmon+ #x0A0 #x4C)         ; muxed DEV_COUNT = #x4321
  (emit-mmio-w32 +actmon+ #x000 #xFFFFFFFF)    ; GLB_STATUS RO ignored
  (emit-save-read +actmon+ #x000 #x50)         ; initial GLB_STATUS = #x09 (dev 0 | dev 3)

  ;; --- 4. APE ADMA GLOBAL_INT_SET/CLEAR & SOFT_RESET (702E_2000h) ---
  (emit-mmio-w32 +adma+ #xC28 #x00200021)      ; set ch 0, 5, 21
  (emit-save-read +adma+ #xC20 #x54)           ; GLOBAL_INT_STATUS = #x00200021
  (emit-save-read +adma+ #x010 #x58)           ; ch 0 INT_STATUS = 1
  (emit-save-read +adma+ #x290 #x5C)           ; ch 5 INT_STATUS = 1
  (emit-save-read +adma+ #xA90 #x60)           ; ch 21 INT_STATUS = 1
  (emit-mmio-w32 +adma+ #x284 1)               ; ch 5 SOFT_RESET
  (emit-save-read +adma+ #x290 #x64)           ; ch 5 INT_STATUS = 0
  (emit-save-read +adma+ #xC20 #x68)           ; GLOBAL_INT_STATUS = #x00200001
  (emit-mmio-w32 +adma+ #xC2C #x00200001)      ; clear ch 0, 21
  (emit-save-read +adma+ #xC20 #x6C)           ; GLOBAL_INT_STATUS = 0
  (emit-save-read +adma+ #x010 #x70)           ; ch 0 INT_STATUS = 0
  (emit-save-read +adma+ #xA90 #x74)           ; ch 21 INT_STATUS = 0

  ;; --- 5. AMISC arbitrated semaphore CPU -> ADSP direct handoff (702E_C000h) ---
  (emit-mmio-w32 +amisc+ #x02C 4)              ; CPU acquires bit 2
  (emit-save-read +amisc+ #x028 #x78)          ; CPU held = 4
  (emit-mmio-w32 +amisc+ #x038 4)              ; ADSP requests bit 2 (waits)
  (emit-save-read +amisc+ #x040 #x7C)          ; ADSP_REQ = 4
  (emit-mmio-w32 +amisc+ #x030 4)              ; CPU releases -> direct handoff to ADSP
  (emit-save-read +amisc+ #x028 #x80)          ; CPU held = 0
  (emit-save-read +amisc+ #x034 #x84)          ; ADSP held = 4
  (emit-save-read +amisc+ #x040 #x88)          ; ADSP_REQ = 0
  (emit-mmio-w32 +amisc+ #x03C 4)              ; ADSP releases -> free
  (emit-save-read +amisc+ #x034 #x8C)          ; ADSP held = 0

  ;; Enable IRQs so both pending ACTMON devices deliver SPI 45 (INTID 77)
  (emit +insn-daifclr+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit-save-read +actmon+ #x000 #x9C)         ; final GLB_STATUS = 0
  ;; Store completion marker at +shared+
  (emit-imm32 0 +shared+)
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 0 0))
  (emit +insn-wfi+))

(defun run-flow-ctlr-checks ()
  ;; 1a. Core 1 mode 2 (event wake): IRQ ignored, EVENT wakes & sets EVENT_FLAG (#x4000)
  (w32-mmio (+ +flow+ #x14) #x40000000)
  (let ((h0 (flow-cpu-halted-p 1))
        (w-irq (flow-cpu-sync 1 1 0 0 0))
        (h1 (flow-cpu-halted-p 1))
        (w-evt (flow-cpu-sync 1 0 0 1 0))
        (h2 (flow-cpu-halted-p 1))
        (halt-after (r32-mmio (+ +flow+ #x14)))
        (csr1 (r32-mmio (+ +flow+ #x18))))
    (check "FLOW core 1 mode 2 event wake"
           (list h0 w-irq h1 w-evt h2 halt-after csr1)
           '(1 0 1 0 0 0 #x4000)))

  ;; 1b. Core 2 mode 4 (IRQ wake): EVENT ignored, IRQ wakes & sets INTR_FLAG (#x8000); W1C keeps bit 2
  (w32-mmio (+ +flow+ #x20) #x00000004)
  (w32-mmio (+ +flow+ #x1C) #x80000000)
  (let ((w-evt (flow-cpu-sync 2 0 0 1 0))
        (h1 (flow-cpu-halted-p 2))
        (w-irq (flow-cpu-sync 2 1 0 0 0))
        (h2 (flow-cpu-halted-p 2))
        (csr-pre (r32-mmio (+ +flow+ #x20))))
    (w32-mmio (+ +flow+ #x20) #x8004)
    (let ((csr-post (r32-mmio (+ +flow+ #x20))))
      (check "FLOW core 2 mode 4 IRQ wake and W1C preserve"
             (list w-evt h1 w-irq h2 csr-pre csr-post)
             '(0 1 0 0 #x8004 #x0004))))

  ;; 1c. Core 3 mode 1 + bit 10 (IRQ_REQ): FIQ ignored, IRQ wakes
  (w32-mmio (+ +flow+ #x24) #x20000400)
  (let ((w-fiq (flow-cpu-sync 3 0 1 0 0))
        (h1 (flow-cpu-halted-p 3))
        (w-irq (flow-cpu-sync 3 1 0 0 0))
        (h2 (flow-cpu-halted-p 3))
        (halt-after (r32-mmio (+ +flow+ #x24)))
        (csr3 (r32-mmio (+ +flow+ #x28))))
    (check "FLOW core 3 mode 1 IRQ_REQ wake"
           (list w-fiq h1 w-irq h2 halt-after csr3)
           '(0 1 0 0 #x0400 #x8000)))

  ;; 1d. Core 3 WFI powergate entry + wakeup restoring PMC_PWRGATE_STATUS bit 11
  (when (= (logand (r32-mmio (+ +pmc+ #x38)) (ash 1 11)) 0)
    (w32-mmio (+ +pmc+ #x30) (logior #x100 11)))
  (w32-mmio (+ +flow+ #x28) (logior #x8000 1 (ash 8 8))) ; W1C #x8000, ENABLE=1, WFI_BITMAP=bit3
  (let ((p0 (ldb (byte 1 11) (r32-mmio (+ +pmc+ #x38))))
        (w-enter (flow-cpu-sync 3 0 0 0 1))
        (h-pg (flow-cpu-halted-p 3))
        (p1 (ldb (byte 1 11) (r32-mmio (+ +pmc+ #x38))))
        (w-wake (flow-cpu-sync 3 1 0 0 0))
        (h-awake (flow-cpu-halted-p 3))
        (p2 (ldb (byte 1 11) (r32-mmio (+ +pmc+ #x38)))))
    (check "FLOW core 3 WFI powergate and PMC status restore"
           (list p0 w-enter h-pg p1 w-wake h-awake p2)
           '(1 0 1 0 1 0 1))))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (run-flow-ctlr-checks)

  ;; Seed KFUSE slots around the 143 -> 0 wraparound boundary
  (setf (aref sys.nx.soc::*kfuse-keys* 142) #xAABBCCDD
        (aref sys.nx.soc::*kfuse-keys* 143) #x11223344
        (aref sys.nx.soc::*kfuse-keys* 0)   #x55667788
        (aref sys.nx.soc::*kfuse-keys* 1)   #x99AABBCC)
  ;; Seed FUSE_PRIVATE_KEY0 (+1A4h)
  (soc-load-fuse-word #x1A4 #x12345678)
  ;; Latch ACTMON DEV_INTR_STATUS for dev 0 (+0A4h) and dev 3 (+164h) and propagate SPI 45
  (dev-set-bits sys.nx.soc::*actmon* #x0A4 1)
  (dev-set-bits sys.nx.soc::*actmon* #x164 1)
  (sys.nx.soc::actmon-sync-irq)

  (emit-el3-stub)
  (emit-vbar-irq-handler)
  (emit-el1-program)

  ;; Power on CCPLEX Core 0 via PMC, FLOW, SB, CAR
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (dotimes (i 2500)
    (ccplex-step)
    (when (= (dev-dma-read32 +shared+) +done-mark+)
      (return)))

  (check "completion marker" (dev-dma-read32 +shared+) +done-mark+)
  (check "KFUSE state, errcount, hold, wraparound, and OOB"
         (list (dev-dma-read32 (+ +shared+ #x04))
               (dev-dma-read32 (+ +shared+ #x08))
               (dev-dma-read32 (+ +shared+ #x0C))
               (dev-dma-read32 (+ +shared+ #x10))
               (dev-dma-read32 (+ +shared+ #x14))
               (dev-dma-read32 (+ +shared+ #x18))
               (dev-dma-read32 (+ +shared+ #x1C))
               (dev-dma-read32 (+ +shared+ #x20))
               (dev-dma-read32 (+ +shared+ #x24))
               (dev-dma-read32 (+ +shared+ #x28))
               (dev-dma-read32 (+ +shared+ #x2C)))
         '(#x00030000 0 #xAABBCCDD #xAABBCCDD 142
           #xAABBCCDD #x11223344 #x55667788 #x99AABBCC #x00010002 0))
  (check "FUSE PRIVATEKEYDISABLE and DISABLEREGPROGRAM sticky locks"
         (list (dev-dma-read32 (+ +shared+ #x30))
               (dev-dma-read32 (+ +shared+ #x34))
               (dev-dma-read32 (+ +shared+ #x38))
               (dev-dma-read32 (+ +shared+ #x3C))
               (dev-dma-read32 (+ +shared+ #x40))
               (dev-dma-read32 (+ +shared+ #x44)))
         '(#x12345678 1 #xFFFFFFFF 0 #x00010000 0))
  (check "ACTMON AVG_ENABLE mux, RO guards, and dual-device SPI 45 IRQ"
         (list (dev-dma-read32 (+ +shared+ #x48))
               (dev-dma-read32 (+ +shared+ #x4C))
               (dev-dma-read32 (+ +shared+ #x50))
               (dev-dma-read32 (+ +shared+ #x90))
               (dev-dma-read32 (+ +shared+ #x94))
               (dev-dma-read32 (+ +shared+ #x9C)))
         (list 0 #x00004321 #x00000009 +irq-actmon+ 2 0))
  (check "APE ADMA GLOBAL_INT_SET/CLEAR and ch 5 SOFT_RESET"
         (list (dev-dma-read32 (+ +shared+ #x54))
               (dev-dma-read32 (+ +shared+ #x58))
               (dev-dma-read32 (+ +shared+ #x5C))
               (dev-dma-read32 (+ +shared+ #x60))
               (dev-dma-read32 (+ +shared+ #x64))
               (dev-dma-read32 (+ +shared+ #x68))
               (dev-dma-read32 (+ +shared+ #x6C))
               (dev-dma-read32 (+ +shared+ #x70))
               (dev-dma-read32 (+ +shared+ #x74)))
         '(#x00200021 1 1 1 0 #x00200001 0 0 0))
  (check "APE AMISC arbitrated semaphore direct CPU->ADSP handoff"
         (list (dev-dma-read32 (+ +shared+ #x78))
               (dev-dma-read32 (+ +shared+ #x7C))
               (dev-dma-read32 (+ +shared+ #x80))
               (dev-dma-read32 (+ +shared+ #x84))
               (dev-dma-read32 (+ +shared+ #x88))
               (dev-dma-read32 (+ +shared+ #x8C)))
         '(4 4 0 4 0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_flow_kfuse_actmon_adma_edge: all passed~%"))

(run-test)
