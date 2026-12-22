;;;; ccplex_mc_emc_sdmmc_host1x_edge.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying four uncovered Tegra X1 hardware edge-case paths from guest code:
;;;;   1. MC (7001_9000h): RO HOTRESET_STATUS/1 (#xE05ECBCF / #x39E7), RO ERR_STATUS/ERR_ADR,
;;;;      hard-wired GPU_ASID (+AA8h bit 31=0) vs GPUB_ASID (+AACh bit 31=1), SMMU TLB/PTC0/PTC1
;;;;      flush counters, and sticky-1 write locks on VIDEO_PROTECT and IRAM carveouts.
;;;;   2. EMC broadcast (7001_B000h) + EMC0/EMC1 (7001_E000h / 7001_F000h): broadcast write to
;;;;      both channels vs channel-local write, LPDDR4 MRR (MR5=01h, MR6=05h, MR8=10h, MR7=00h)
;;;;      with EMC_STATUS.MRR_DIVLD (bit 20) set-on-write / clear-on-read, settled EMC_STATUS RO
;;;;      bits, DIG_DLL_STATUS (#x28000), and always-set CLKCHANGE_COMPLETE (#x10).
;;;;   3. SDMMC1 (700B_0000h): CAPABILITIES/CAPABILITIES_HI/HOST_VERSION, self-clearing
;;;;      DLLCAL_CFG.CALIBRATE and AUTO_CAL_CONFIG.START with RO status regs (#x1010), and
;;;;      VENDOR_BOOT_CNTRL self-clearing BOOT_EN + VENDOR_BOOT_ACK W1C.
;;;;   4. Host1x (5000_0000h): MLOCK_0 acquire-on-read / OWNER / write-release, SYNCPT_BASE_3
;;;;      16-bit mask, modular wraparound threshold on SYNCPT_7 via SYNCPT_CPU_INCR_0,
;;;;      SYNCPT_INTMASK gating of INTSTATUS bit 30, and GIC-400 Group 1 SPI 65 (INTID 97)
;;;;      delivery into VBAR_EL1+0x280 with W1C ack and GICC_EOIR completion.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+     #xFFFFFFFF)
(defconstant +host1x+  #x50000000)
(defconstant +gicd+    #x50041000)
(defconstant +gicc+    #x50042000)
(defconstant +car+     #x60006000)
(defconstant +flow+    #x60007000)
(defconstant +sb+      #x6000C000)
(defconstant +pmc+     #x7000E400)
(defconstant +mc+      #x70019000)
(defconstant +emcb+    #x7001B000)
(defconstant +emc0+    #x7001E000)
(defconstant +emc1+    #x7001F000)
(defconstant +sdmmc1+  #x700B0000)
(defconstant +tzram+   #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results/IRQ telemetry)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

;; GIC-400 SPI 65 (Host1x syncpt, INTID 97 = 32 + 65; UNVERIFIED live boot)
(defconstant +irq-host1x+ 97)
(defconstant +done-mark+  #xBEEF0088)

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
(defun a64-addw-imm (rd rn imm12)
  (logior #x11000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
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
  ;; Configure GIC-400 Group 1 SPI 65 (Host1x syncpt, INTID 97) in Secure EL3 BEFORE SCR_EL3.NS=1
  (emit-mmio-w32 +gicd+ #x000 3)          ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x08C #x00000002) ; GICD_IGROUPR3 bit 1 -> Group 1
  (emit-mmio-w32 +gicd+ #x10C #x00000002) ; GICD_ISENABLER3 bit 1 -> enable INTID 97
  (emit-mmio-w32 +gicd+ #x860 #x00000100) ; GICD_ITARGETSR24 byte 1 -> CPU 0
  (emit-mmio-w32 +gicc+ #x004 #xFF)       ; GICC_PMR = 0xFF
  (emit-mmio-w32 +gicc+ #x000 3)          ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Drop to NS EL1h in DRAM
  (emit-imm32 0 #x80000000)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x401)
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 5)
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-vbar-irq-handler ()
  (emit-at (+ +vbar-base+ #x280) t)
  ;; Acknowledge IRQ
  (emit-imm32 9 +gicc+)
  (emit (a64-ldrw 10 9 #x00C))            ; w10 = GICC_IAR
  (emit-imm32 11 +shared+)
  (emit (a64-strw 10 11 #x90))            ; shared+0x90 = INTID
  (emit (a64-ldrw 12 11 #x94))
  (emit (a64-addw-imm 12 12 1))
  (emit (a64-strw 12 11 #x94))            ; shared+0x94 = IRQ count
  ;; Sample Host1x INTSTATUS and CPU0_INT_STATUS_0 before W1C ack
  (emit-imm32 13 +host1x+)
  (emit (a64-ldrw 14 13 #x2100))
  (emit (a64-strw 14 11 #x98))            ; shared+0x98 = INTSTATUS before ack
  (emit (a64-ldrw 14 13 #x2F80))
  (emit (a64-strw 14 11 #x9C))            ; shared+0x9C = CPU0_INT_STATUS_0 before ack
  ;; W1C ack syncpt 7 threshold hit in SYNCPT_THRESH_CPU0_INT_STATUS_0 (+0x2F80)
  (emit-imm32 14 #x00000080)
  (emit (a64-strw 14 13 #x2F80))
  ;; Sample INTSTATUS after ack, before EOIR
  (emit (a64-ldrw 14 13 #x2100))
  (emit (a64-strw 14 11 #xA0))            ; shared+0xA0 = INTSTATUS after ack
  ;; Complete IRQ
  (emit (a64-strw 10 9 #x010))            ; GICC_EOIR
  (emit +insn-eret+))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)
  (emit +insn-daifclr+)

  ;; --- 1. MC (7001_9000h) edges ---
  (emit-mmio-w32 +mc+ #x204 #x12345678)   ; RO CLIENT_HOTRESET_STATUS
  (emit-mmio-w32 +mc+ #x974 #x87654321)   ; RO CLIENT_HOTRESET_STATUS_1
  (emit-save-read +mc+ #x204 #x04)        ; expect #xE05ECBCF
  (emit-save-read +mc+ #x974 #x08)        ; expect #x000039E7

  (emit-mmio-w32 +mc+ #x008 #xDEADBEEF)   ; RO ERR_STATUS
  (emit-mmio-w32 +mc+ #x00C #xCAFEBABE)   ; RO ERR_ADR
  (emit-save-read +mc+ #x008 #x0C)        ; expect 0
  (emit-save-read +mc+ #x00C #x10)        ; expect 0

  (emit-mmio-w32 +mc+ #xAA8 #x80000055)   ; GPU_ASID bit 31 hard-wired 0
  (emit-mmio-w32 +mc+ #xAAC #x0000002A)   ; GPUB_ASID bit 31 hard-wired 1
  (emit-save-read +mc+ #xAA8 #x14)        ; expect #x00000055
  (emit-save-read +mc+ #xAAC #x18)        ; expect #x8000002A

  (emit-mmio-w32 +mc+ #x030 1)            ; SMMU_TLB_FLUSH
  (emit-mmio-w32 +mc+ #x034 1)            ; SMMU_PTC_FLUSH_0
  (emit-mmio-w32 +mc+ #x9B8 1)            ; SMMU_PTC_FLUSH_1

  ;; VIDEO_PROTECT sticky-1 lock (648h BOM, 64Ch SIZE_MB, 650h REG_CTRL)
  (emit-mmio-w32 +mc+ #x648 #x90000000)
  (emit-mmio-w32 +mc+ #x64C #x00000010)
  (emit-mmio-w32 +mc+ #x650 #x00000001)   ; lock
  (emit-mmio-w32 +mc+ #x648 #xA0000000)   ; ignored
  (emit-mmio-w32 +mc+ #x64C #x00000020)   ; ignored
  (emit-mmio-w32 +mc+ #x650 #x00000000)   ; ignored
  (emit-save-read +mc+ #x648 #x1C)        ; expect #x90000000
  (emit-save-read +mc+ #x64C #x20)        ; expect #x00000010
  (emit-save-read +mc+ #x650 #x24)        ; expect #x00000001

  ;; IRAM sticky-1 lock (65Ch BOM, 660h TOM, 664h REG_CTRL)
  (emit-mmio-w32 +mc+ #x65C #x40010000)
  (emit-mmio-w32 +mc+ #x660 #x40040000)
  (emit-mmio-w32 +mc+ #x664 #x00000001)   ; lock
  (emit-mmio-w32 +mc+ #x65C #x40020000)   ; ignored
  (emit-mmio-w32 +mc+ #x660 #x40030000)   ; ignored
  (emit-mmio-w32 +mc+ #x664 #x00000000)   ; ignored
  (emit-save-read +mc+ #x65C #x28)        ; expect #x40010000
  (emit-save-read +mc+ #x660 #x2C)        ; expect #x40040000
  (emit-save-read +mc+ #x664 #x30)        ; expect #x00000001

  ;; --- 2. EMC broadcast / MRR / status edges ---
  (emit-mmio-w32 +emcb+ #x0A0 #x11223344) ; broadcast to both EMC0 and EMC1
  (emit-mmio-w32 +emc1+ #x0A0 #x55667788) ; EMC1 only
  (emit-save-read +emc0+ #x0A0 #x34)      ; expect #x11223344
  (emit-save-read +emc1+ #x0A0 #x38)      ; expect #x55667788

  ;; LPDDR4 MRR: MR5=01h, MR6=05h, MR8=10h, MR7=00h + MRR_DIVLD (bit 20)
  (emit-mmio-w32 +emc0+ #x0EC #x00050000)
  (emit-save-read +emc0+ #x2B4 #x3C)      ; MRR_DIVLD set (#x100001)
  (emit-save-read +emc0+ #x0EC #x40)      ; expect #x00050001 (clears MRR_DIVLD)
  (emit-save-read +emc0+ #x2B4 #x44)      ; MRR_DIVLD cleared (#x000001)
  (emit-mmio-w32 +emc0+ #x0EC #x00060000)
  (emit-save-read +emc0+ #x0EC #x48)      ; expect #x00060005
  (emit-mmio-w32 +emc0+ #x0EC #x00080000)
  (emit-save-read +emc0+ #x0EC #x4C)      ; expect #x00080010
  (emit-mmio-w32 +emc0+ #x0EC #x00070000)
  (emit-save-read +emc0+ #x0EC #x50)      ; expect #x00070000

  ;; EMC_STATUS RO settled bits, DIG_DLL_STATUS, and INTSTATUS.CLKCHANGE_COMPLETE
  (emit-mmio-w32 +emc0+ #x2B4 #x00800330) ; ignored (RO)
  (emit-save-read +emc0+ #x2B4 #x54)      ; expect #x00000001
  (emit-save-read +emc0+ #x2C4 #x58)      ; expect #x00028000
  (emit-mmio-w32 +emc0+ #x000 #x00000010) ; W1C attempt
  (emit-save-read +emc0+ #x000 #x5C)      ; expect #x00000010

  ;; --- 3. SDMMC1 (700B_0000h) vendor & capability edges ---
  (emit-save-read +sdmmc1+ #x040 #x60)    ; CAPABILITIES = #x376CD08C
  (emit-save-read +sdmmc1+ #x044 #x64)    ; CAPABILITIES_HI = #x10002F73
  (emit-save-read +sdmmc1+ #x0FC #x68)    ; HOST_VERSION = #x03030000
  (emit-mmio-w32 +sdmmc1+ #x1B0 #x80001234)
  (emit-save-read +sdmmc1+ #x1B0 #x6C)    ; self-cleared bit 31 -> #x00001234
  (emit-mmio-w32 +sdmmc1+ #x1BC #x80000000)
  (emit-save-read +sdmmc1+ #x1BC #x70)    ; RO, bit 31 = 0
  (emit-mmio-w32 +sdmmc1+ #x1E4 #x800000AA)
  (emit-save-read +sdmmc1+ #x1E4 #x74)    ; self-cleared bit 31 -> #x000000AA
  (emit-mmio-w32 +sdmmc1+ #x1EC #x80000000)
  (emit-save-read +sdmmc1+ #x1EC #x78)    ; RO -> #x00001010
  (emit-mmio-w32 +sdmmc1+ #x104 #x00000007)
  (emit-save-read +sdmmc1+ #x104 #x7C)    ; BOOT_EN (bit 0) self-cleared -> #x00000006

  ;; --- 4. Host1x (5000_0000h) MLOCK, SYNCPT_BASE, wraparound, INTMASK & SPI 65 ---
  (emit-save-read +host1x+ #x23C0 #x80)   ; MLOCK_0 acquire -> 0
  (emit-save-read +host1x+ #x2440 #x84)   ; MLOCK_OWNER_0 -> 2
  (emit-mmio-w32 +host1x+ #x23C0 0)       ; release MLOCK_0
  (emit-save-read +host1x+ #x2440 #x88)   ; MLOCK_OWNER_0 -> 0

  (emit-mmio-w32 +host1x+ #x270C #x12345678)
  (emit-save-read +host1x+ #x270C #x8C)   ; SYNCPT_BASE_3 masked -> #x00005678

  ;; Gate CPU0 syncpt IRQ while crossing modular wraparound on SYNCPT_7
  (emit-mmio-w32 +host1x+ #x38DC 0)       ; SYNCPT_INTMASK bit 0 = 0
  (emit-mmio-w32 +host1x+ #x309C #xFFFFFFFE)
  (emit-mmio-w32 +host1x+ #x339C #x00000001)
  (emit-mmio-w32 +host1x+ #x3020 #x00000080) ; enable syncpt 7 threshold IRQ
  (emit-save-read +host1x+ #x2F80 #xA4)   ; CPU0_INT_STATUS_0 before wrap -> 0
  ;; 3 increments via SYNCPT_CPU_INCR_0: FFFFFFFE -> FFFFFFFF -> 00000000 -> 00000001
  (emit-mmio-w32 +host1x+ #x3060 #x00000080)
  (emit-mmio-w32 +host1x+ #x3060 #x00000080)
  (emit-mmio-w32 +host1x+ #x3060 #x00000080)
  (emit-save-read +host1x+ #x2100 #xA8)   ; INTSTATUS while masked -> 0
  (emit-save-read +host1x+ #x2F80 #xAC)   ; CPU0_INT_STATUS_0 latched -> #x80
  ;; Re-enable SYNCPT_INTMASK bit 0 -> fires GIC SPI 65 (INTID 97) into VBAR_EL1+0x280
  (emit-mmio-w32 +host1x+ #x38DC 1)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; Completion marker + exit WFI
  (emit-imm32 0 +shared+)
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 0 #x00))
  (emit +insn-wfi+))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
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
  (check "MC RO HOTRESET_STATUS and ERR regs"
         (list (dev-dma-read32 (+ +shared+ #x04))
               (dev-dma-read32 (+ +shared+ #x08))
               (dev-dma-read32 (+ +shared+ #x0C))
               (dev-dma-read32 (+ +shared+ #x10)))
         '(#xE05ECBCF #x000039E7 0 0))
  (check "MC GPU_ASID and GPUB_ASID hard-wired bit 31"
         (list (dev-dma-read32 (+ +shared+ #x14))
               (dev-dma-read32 (+ +shared+ #x18)))
         '(#x00000055 #x8000002A))
  (check "MC SMMU TLB and PTC flush counters"
         (list (dev.soc.tegra::tmc-tlb-flushes sys.nx.soc::*mc*)
               (dev.soc.tegra::tmc-ptc-flushes sys.nx.soc::*mc*))
         '(1 2))
  (check "MC VIDEO_PROTECT and IRAM sticky-1 locks"
         (list (dev-dma-read32 (+ +shared+ #x1C))
               (dev-dma-read32 (+ +shared+ #x20))
               (dev-dma-read32 (+ +shared+ #x24))
               (dev-dma-read32 (+ +shared+ #x28))
               (dev-dma-read32 (+ +shared+ #x2C))
               (dev-dma-read32 (+ +shared+ #x30)))
         '(#x90000000 #x00000010 #x00000001 #x40010000 #x40040000 #x00000001))
  (check "EMC broadcast vs channel-local write"
         (list (dev-dma-read32 (+ +shared+ #x34))
               (dev-dma-read32 (+ +shared+ #x38)))
         '(#x11223344 #x55667788))
  (check "EMC MRR mode registers and MRR_DIVLD handshake"
         (list (dev-dma-read32 (+ +shared+ #x3C))
               (dev-dma-read32 (+ +shared+ #x40))
               (dev-dma-read32 (+ +shared+ #x44))
               (dev-dma-read32 (+ +shared+ #x48))
               (dev-dma-read32 (+ +shared+ #x4C))
               (dev-dma-read32 (+ +shared+ #x50)))
         '(#x00100001 #x00050001 #x00000001 #x00060005 #x00080010 #x00070000))
  (check "EMC STATUS, DIG_DLL_STATUS, and INTSTATUS"
         (list (dev-dma-read32 (+ +shared+ #x54))
               (dev-dma-read32 (+ +shared+ #x58))
               (dev-dma-read32 (+ +shared+ #x5C)))
         '(#x00000001 #x00028000 #x00000010))
  (check "SDMMC1 caps, version, cal self-clear, and boot ctrl"
         (list (dev-dma-read32 (+ +shared+ #x60))
               (dev-dma-read32 (+ +shared+ #x64))
               (dev-dma-read32 (+ +shared+ #x68))
               (dev-dma-read32 (+ +shared+ #x6C))
               (dev-dma-read32 (+ +shared+ #x70))
               (dev-dma-read32 (+ +shared+ #x74))
               (dev-dma-read32 (+ +shared+ #x78))
               (dev-dma-read32 (+ +shared+ #x7C)))
         '(#x376CD08C #x10002F73 #x03030000 #x00001234 0 #x000000AA #x00001010 #x00000006))
  (check "Host1x MLOCK acquire/release and SYNCPT_BASE mask"
         (list (dev-dma-read32 (+ +shared+ #x80))
               (dev-dma-read32 (+ +shared+ #x84))
               (dev-dma-read32 (+ +shared+ #x88))
               (dev-dma-read32 (+ +shared+ #x8C)))
         '(0 2 0 #x00005678))
  (check "Host1x wraparound threshold, INTMASK gate, and GIC SPI 65 IRQ"
         (list (dev-dma-read32 (+ +shared+ #xA4))
               (dev-dma-read32 (+ +shared+ #xA8))
               (dev-dma-read32 (+ +shared+ #xAC))
               (dev-dma-read32 (+ +shared+ #x90))
               (dev-dma-read32 (+ +shared+ #x94))
               (dev-dma-read32 (+ +shared+ #x98))
               (dev-dma-read32 (+ +shared+ #x9C))
               (dev-dma-read32 (+ +shared+ #xA0)))
         (list 0 0 #x00000080 +irq-host1x+ 1 #x40000000 #x00000080 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_mc_emc_sdmmc_host1x_edge: all passed~%"))

(run-test)
