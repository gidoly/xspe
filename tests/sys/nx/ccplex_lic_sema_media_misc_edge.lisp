;;;; ccplex_lic_sema_media_misc_edge.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying four uncovered Tegra X1 hardware edge-case paths:
;;;;   1. LIC/ICTLR (6000_4000h..6000_45FFh), EVP (6000_F000h), and FLOW_CTLR COP (6000_7004h):
;;;;      multi-bank FIR_SET/CLR across banks 0 and 5, CPU_IEP_CLASS IRQ/FIQ routing independent
;;;;      of COP_IER/COP_IEP_CLASS (lic-cop-irq-pending-p / lic-cop-fiq-pending-p), out-of-range
;;;;      bank >= 6 guard, EVP_COP_*_VECTOR readback, and FLOW_CTLR_HALT_COP_EVENTS halt/wake.
;;;;   2. RES_SEMA (6000_1000h), ARB_SEMA (6000_2000h), BPCACHE (5004_0000h), and MSELECT (5006_0000h):
;;;;      RO guards, W1S/W1C mirrors, INBOX/OUTBOX, BPCACHE MAINT_REQ->INT_RAW_EVENT->INT_CLEAR,
;;;;      and MSELECT_CONFIG_0 R/W + ERROR_STATUS_0 W1C.
;;;;   3. Falcon Media Engines (VIC 5434_0000h, NVJPG 5438_0000h, NVDEC 5448_0000h, NVENC 544C_0000h):
;;;;      IDLESTATE/HWCFG RO guards, MAILBOX0/1, SCRATCH, BOOTVEC, DMACTL, CPUCTL STARTCPU self-clear
;;;;      with HALTED=1, IRQSTAT/IRQMASK masking, and GIC-400 Group 1 SPI 72/76/98/68 (INTID
;;;;      104/108/130/100) delivery into VBAR_EL1+0x280 with per-engine W1C ack and GICC_EOIR.
;;;;   4. SOCTHERM (700E_2000h), PINMUX (7000_3000h), PWM (7000_A000h), and APB_MISC (7000_0000h):
;;;;      TSENSOR_CONFIG0.STOP toggling TSENSOR_STATUS0/1.VALID across sensors 0 and 3, RO guards on
;;;;      SENSOR_TEMP1/2, THERMCTL_INTR_STATUS W1C, PINMUX sticky LOCK (bit 7), PWM ch 0..3 stride-10h
;;;;      + unaligned/OOB=0, and APB_MISC GP_HIDREV/PP_STRAPPING_OPT_A RO guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+      #xFFFFFFFF)
(defconstant +bpcache+  #x50040000)
(defconstant +gicd+     #x50041000)
(defconstant +gicc+     #x50042000)
(defconstant +mselect+  #x50060000)
(defconstant +vic+      #x54340000)
(defconstant +nvjpg+    #x54380000)
(defconstant +nvdec+    #x54480000)
(defconstant +nvenc+    #x544C0000)
(defconstant +res-sema+ #x60001000)
(defconstant +arb-sema+ #x60002000)
(defconstant +lic+      #x60004000)
(defconstant +car+      #x60006000)
(defconstant +flow+     #x60007000)
(defconstant +sb+       #x6000C000)
(defconstant +evp+      #x6000F000)
(defconstant +misc+     #x70000000)
(defconstant +pinmux+   #x70003000)
(defconstant +pwm+      #x7000A000)
(defconstant +pmc+      #x7000E400)
(defconstant +soctherm+ #x700E2000)
(defconstant +tzram+    #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results/IRQ telemetry)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

;; GIC-400 SPIs for Falcon media engines (UNVERIFIED live boot)
(defconstant +irq-nvenc+ 100) ; SPI 68
(defconstant +irq-vic+   104) ; SPI 72
(defconstant +irq-nvjpg+ 108) ; SPI 76
(defconstant +irq-nvdec+ 130) ; SPI 98
(defconstant +done-mark+ #xBEEF0090)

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
(defun a64-cmpw-imm (rn imm12)
  (logior #x7100001F (ash (logand imm12 #xFFF) 10) (ash rn 5)))
(defun a64-bne (imm19)
  (logior #x54000001 (ash (logand imm19 #x7FFFF) 5)))
(defun a64-lslw-2 (rd rn)
  (logior #x531E7400 (ash rn 5) rd))
(defun a64-addx-reg (rd rn rm)
  (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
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
  ;; Configure GIC-400 Group 1 SPIs for NVENC (100), VIC (104), NVJPG (108), NVDEC (130)
  (emit-mmio-w32 +gicd+ #x000 3)          ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x08C #x00001110) ; GICD_IGROUPR3: INTID 100 (b4), 104 (b8), 108 (b12)
  (emit-mmio-w32 +gicd+ #x10C #x00001110) ; GICD_ISENABLER3
  (emit-mmio-w32 +gicd+ #x090 #x00000004) ; GICD_IGROUPR4: INTID 130 (b2)
  (emit-mmio-w32 +gicd+ #x110 #x00000004) ; GICD_ISENABLER4
  (emit-mmio-w32 +gicd+ #x864 #x00000001) ; ITARGETSR25 byte 0 -> INTID 100 CPU 0
  (emit-mmio-w32 +gicd+ #x868 #x00000001) ; ITARGETSR26 byte 0 -> INTID 104 CPU 0
  (emit-mmio-w32 +gicd+ #x86C #x00000001) ; ITARGETSR27 byte 0 -> INTID 108 CPU 0
  (emit-mmio-w32 +gicd+ #x880 #x00010000) ; ITARGETSR32 byte 2 -> INTID 130 CPU 0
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

(defun emit-irq-clear-branch (intid base)
  (emit (a64-cmpw-imm 10 intid))
  (emit (a64-bne 4))
  (emit-imm32 14 base)            ; always 2 insns (lo=0, hi!=0)
  (emit (a64-strw 15 14 #x1004))) ; W1C Falcon IRQSTAT bit 0

(defun emit-vbar-irq-handler ()
  (emit-at (+ +vbar-base+ #x280) t)
  ;; Read GICC_IAR -> w10
  (emit-imm32 9 +gicc+)
  (emit (a64-ldrw 10 9 #x00C))
  ;; Log INTID at +shared+#x100 + count*4 and increment count at +shared+#xF0
  (emit-imm32 11 +shared+)
  (emit (a64-ldrw 12 11 #xF0))
  (emit (a64-lslw-2 13 12))
  (emit (a64-addx-reg 13 11 13))
  (emit (a64-strw 10 13 #x100))
  (emit (a64-addw-imm 12 12 1))
  (emit (a64-strw 12 11 #xF0))
  ;; Per-engine W1C ack of Falcon IRQSTAT bit 0
  (emit-imm32 15 1)
  (emit-irq-clear-branch +irq-vic+   +vic+)
  (emit-irq-clear-branch +irq-nvjpg+ +nvjpg+)
  (emit-irq-clear-branch +irq-nvdec+ +nvdec+)
  (emit-irq-clear-branch +irq-nvenc+ +nvenc+)
  ;; Write GICC_EOIR
  (emit (a64-strw 10 9 #x010))
  (emit +insn-eret+))

(defun emit-media-irq-trigger (base)
  (emit-mmio-w32 base #x1000 1) ; IRQSTAT W1S bit 0
  (emit-mmio-w32 base #x1010 1) ; IRQMASK W1S bit 0
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)

  ;; --- 1. RES_SEMA (6000_1000h) & ARB_SEMA (6000_2000h) ---
  (emit-mmio-w32 +res-sema+ #x000 #xDEAD0001) ; RO ignored
  (emit-save-read +res-sema+ #x000 #x04)      ; 0
  (emit-mmio-w32 +res-sema+ #x004 #xA5)       ; W1S
  (emit-save-read +res-sema+ #x000 #x08)      ; #xA5
  (emit-save-read +res-sema+ #x004 #x0C)      ; mirror #xA5
  (emit-mmio-w32 +res-sema+ #x008 #x05)       ; W1C
  (emit-save-read +res-sema+ #x000 #x10)      ; #xA0
  (emit-save-read +res-sema+ #x008 #x14)      ; mirror #xA0
  (emit-mmio-w32 +res-sema+ #x010 #x12345678) ; INBOX
  (emit-mmio-w32 +res-sema+ #x020 #x87654321) ; OUTBOX
  (emit-save-read +res-sema+ #x010 #x18)
  (emit-save-read +res-sema+ #x020 #x1C)

  (emit-mmio-w32 +arb-sema+ #x000 #xDEAD0002) ; RO ignored
  (emit-save-read +arb-sema+ #x000 #x20)      ; 0
  (emit-mmio-w32 +arb-sema+ #x00C #xFFFFFFFF) ; SMP_REQ_ST RO=0
  (emit-save-read +arb-sema+ #x00C #x24)      ; 0
  (emit-mmio-w32 +arb-sema+ #x004 #x0F)       ; GET W1S
  (emit-save-read +arb-sema+ #x000 #x28)      ; #x0F
  (emit-save-read +arb-sema+ #x004 #x2C)      ; mirror #x0F
  (emit-mmio-w32 +arb-sema+ #x008 #x03)       ; PUT W1C
  (emit-save-read +arb-sema+ #x000 #x30)      ; #x0C

  ;; --- 2. BPCACHE (5004_0000h) & MSELECT (5006_0000h) ---
  (emit-mmio-w32 +bpcache+ #x028 1)           ; MAINT_REQ -> sets INT_RAW_EVENT bit 0
  (emit-save-read +bpcache+ #x048 #x34)       ; 1
  (emit-mmio-w32 +bpcache+ #x044 1)           ; INT_CLEAR W1C
  (emit-save-read +bpcache+ #x048 #x38)       ; 0

  (emit-mmio-w32 +mselect+ #x000 #x00001357)  ; CONFIG_0 R/W
  (emit-save-read +mselect+ #x000 #x3C)       ; #x1357
  (emit-mmio-w32 +mselect+ #x05C 1)           ; ERROR_STATUS_0 W1C bit 0 (seeded #x3)
  (emit-save-read +mselect+ #x05C #x40)       ; #x2

  ;; --- 3. Falcon Media Engines register checks ---
  (emit-save-read +vic+ #x104C #x44)          ; IDLESTATE RO=0
  (emit-mmio-w32 +vic+ #x1108 #xFFFFFFFF)     ; HWCFG RO ignored
  (emit-save-read +vic+ #x1108 #x48)          ; #x0404
  (emit-mmio-w32 +vic+ #x1040 #xCAFE0001)     ; MAILBOX0
  (emit-mmio-w32 +vic+ #x1044 #xCAFE0002)     ; MAILBOX1
  (emit-mmio-w32 +vic+ #x1048 #x5A5AA5A5)     ; SCRATCH
  (emit-mmio-w32 +vic+ #x1104 #x00001200)     ; BOOTVEC
  (emit-mmio-w32 +vic+ #x110C #x00000005)     ; DMACTL
  (emit-mmio-w32 +vic+ #x1100 2)              ; STARTCPU -> self-clear + HALTED (#x10)
  (emit-save-read +vic+ #x1040 #x4C)
  (emit-save-read +vic+ #x1044 #x50)
  (emit-save-read +vic+ #x1048 #x54)
  (emit-save-read +vic+ #x1104 #x58)
  (emit-save-read +vic+ #x110C #x5C)
  (emit-save-read +vic+ #x1100 #x60)

  (emit-save-read +nvdec+ #x1108 #x64)        ; #x0404
  (emit-mmio-w32 +nvdec+ #x1100 2)            ; STARTCPU -> #x10
  (emit-save-read +nvdec+ #x1100 #x68)
  (emit-mmio-w32 +nvjpg+ #x1100 2)
  (emit-save-read +nvjpg+ #x1100 #x6C)
  (emit-mmio-w32 +nvenc+ #x1100 2)
  (emit-save-read +nvenc+ #x1100 #x70)

  ;; --- 4. SOCTHERM, PINMUX, PWM, APB_MISC ---
  (emit-mmio-w32 +soctherm+ #x000 0)          ; sensor 0 STOP=0 -> VALID=1
  (emit-save-read +soctherm+ #x00C #x74)      ; #x80000000
  (emit-mmio-w32 +soctherm+ #x000 1)          ; sensor 0 STOP=1 -> VALID=0
  (emit-save-read +soctherm+ #x00C #x78)      ; 0
  (emit-mmio-w32 +soctherm+ #x060 0)          ; sensor 3 STOP=0 -> VALID=1
  (emit-save-read +soctherm+ #x070 #x7C)      ; #x80000000
  (emit-mmio-w32 +soctherm+ #x060 1)          ; sensor 3 STOP=1 -> VALID=0
  (emit-save-read +soctherm+ #x070 #x80)      ; 0
  (emit-mmio-w32 +soctherm+ #x088 #xDEADBEEF) ; SENSOR_TEMP1 RO
  (emit-mmio-w32 +soctherm+ #x08C #xDEADBEEF) ; SENSOR_TEMP2 RO
  (emit-save-read +soctherm+ #x088 #x84)      ; 0
  (emit-save-read +soctherm+ #x08C #x88)      ; 0
  (emit-mmio-w32 +soctherm+ #x0E0 1)          ; THERMCTL_INTR_STATUS W1C bit 0 (seeded #x3)
  (emit-save-read +soctherm+ #x0E0 #x8C)      ; #x2

  (emit-mmio-w32 +pinmux+ #x000 #x84)         ; write with sticky LOCK (bit 7)
  (emit-save-read +pinmux+ #x000 #x90)        ; #x84
  (emit-mmio-w32 +pinmux+ #x000 #x11)         ; ignored while LOCKed
  (emit-save-read +pinmux+ #x000 #x94)        ; #x84

  (emit-mmio-w32 +pwm+ #x000 #x80010001)      ; ch 0
  (emit-mmio-w32 +pwm+ #x030 #x80030003)      ; ch 3
  (emit-save-read +pwm+ #x000 #x98)
  (emit-save-read +pwm+ #x030 #x9C)
  (emit-save-read +pwm+ #x004 #xA0)           ; unaligned -> 0
  (emit-save-read +pwm+ #x040 #xA4)           ; OOB -> 0

  (emit-mmio-w32 +misc+ #x804 #xFFFFFFFF)     ; GP_HIDREV RO
  (emit-mmio-w32 +misc+ #x008 #xFFFFFFFF)     ; PP_STRAPPING_OPT_A RO
  (emit-save-read +misc+ #x804 #xA8)          ; #x00022110
  (emit-save-read +misc+ #x008 #xAC)          ; 0

  ;; --- 5. Enable IRQs: verify masked VIC stays silent, then fire all 4 Falcon SPIs ---
  (emit +insn-daifclr+)
  (emit-mmio-w32 +vic+ #x1000 1)              ; IRQSTAT=1 with IRQMASK=0
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit-save-read +shared+ #xF0 #xF4)         ; count must still be 0

  (emit-media-irq-trigger +vic+)              ; INTID 104
  (emit-media-irq-trigger +nvjpg+)            ; INTID 108
  (emit-media-irq-trigger +nvdec+)            ; INTID 130
  (emit-media-irq-trigger +nvenc+)            ; INTID 100

  ;; Store completion marker
  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit +insn-nop+))

(defun run-lic-evp-flow-cop-checks ()
  ;; 1a. LIC bank 0 FIR_SET/CLR + CPU IRQ vs FIQ routing independent of COP masks
  (w32-mmio (+ +lic+ #x018) #x20) ; bank 0 FIR_SET bit 5
  (w32-mmio (+ +lic+ #x024) #x20) ; CPU_IER_SET bit 5
  (w32-mmio (+ +lic+ #x034) #x20) ; COP_IER_SET bit 5
  (let ((virq0 (r32-mmio (+ +lic+ #x000)))
        (vfiq0 (r32-mmio (+ +lic+ #x008)))
        (cop-irq0 (sys.nx.soc::lic-cop-irq-pending-p))
        (cop-fiq0 (sys.nx.soc::lic-cop-fiq-pending-p)))
    (w32-mmio (+ +lic+ #x02C) #x20) ; route CPU bit 5 to FIQ
    (let ((virq1 (r32-mmio (+ +lic+ #x000)))
          (vfiq1 (r32-mmio (+ +lic+ #x008)))
          (cop-irq1 (sys.nx.soc::lic-cop-irq-pending-p)))
      (w32-mmio (+ +lic+ #x03C) #x20) ; route COP bit 5 to FIQ
      (let ((cop-irq2 (sys.nx.soc::lic-cop-irq-pending-p))
            (cop-fiq2 (sys.nx.soc::lic-cop-fiq-pending-p)))
        (w32-mmio (+ +lic+ #x01C) #x20) ; FIR_CLR bit 5
        (check "LIC bank 0 FIR/IEP_CLASS CPU vs COP IRQ/FIQ isolation"
               (list virq0 vfiq0 cop-irq0 cop-fiq0 virq1 vfiq1 cop-irq1 cop-irq2 cop-fiq2
                     (r32-mmio (+ +lic+ #x014)))
               '(#x20 0 1 0 0 #x20 1 0 1 0)))))
  ;; 1b. LIC bank 5 FIR_SET/CLR and out-of-range bank read=0
  (w32-mmio (+ +lic+ #x518) #x04)
  (let ((isr5 (r32-mmio (+ +lic+ #x510)))
        (fir5 (r32-mmio (+ +lic+ #x514))))
    (w32-mmio (+ +lic+ #x51C) #x04)
    (check "LIC bank 5 FIR_SET/CLR"
           (list isr5 fir5 (r32-mmio (+ +lic+ #x514)))
           '(4 4 0)))
  ;; 1c. EVP_COP_*_VECTOR (6000_F200h..F21Ch) readback
  (w32-mmio (+ +evp+ #x200) #x40010000) ; reset
  (w32-mmio (+ +evp+ #x208) #x40010008) ; SWI
  (w32-mmio (+ +evp+ #x218) #x40010018) ; IRQ
  (w32-mmio (+ +evp+ #x21C) #x4001001C) ; FIQ
  (check "EVP COP vector readback"
         (list (sys.nx.soc::evp-cop-vector 0)
               (sys.nx.soc::evp-cop-vector 2)
               (sys.nx.soc::evp-cop-vector 6)
               (sys.nx.soc::evp-cop-vector 7))
         '(#x40010000 #x40010008 #x40010018 #x4001001C))
  ;; 1d. FLOW_CTLR_HALT_COP_EVENTS (6000_7004h) halt latch + flow-cop-wake
  (w32-mmio (+ +flow+ #x004) #x40000000) ; mode 2 halt
  (let ((h1 (sys.nx.soc::flow-cop-halted-p)))
    (sys.nx.soc::flow-cop-wake)
    (check "FLOW_CTLR COP halt and wake"
           (list h1 (sys.nx.soc::flow-cop-halted-p))
           '(1 0))))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (run-lic-evp-flow-cop-checks)

  ;; Seed MSELECT ERROR_STATUS_0 (+5Ch) and SOCTHERM THERMCTL_INTR_STATUS (+E0h)
  (dev-set-bits sys.nx.soc::*mselect* #x05C 3)
  (dev-set-bits sys.nx.soc::*soctherm* #x0E0 3)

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
  (check "RES_SEMA RO, W1S/W1C mirrors, and INBOX/OUTBOX"
         (list (dev-dma-read32 (+ +shared+ #x04))
               (dev-dma-read32 (+ +shared+ #x08))
               (dev-dma-read32 (+ +shared+ #x0C))
               (dev-dma-read32 (+ +shared+ #x10))
               (dev-dma-read32 (+ +shared+ #x14))
               (dev-dma-read32 (+ +shared+ #x18))
               (dev-dma-read32 (+ +shared+ #x1C)))
         '(0 #xA5 #xA5 #xA0 #xA0 #x12345678 #x87654321))
  (check "ARB_SEMA RO guards and GET/PUT W1S/W1C"
         (list (dev-dma-read32 (+ +shared+ #x20))
               (dev-dma-read32 (+ +shared+ #x24))
               (dev-dma-read32 (+ +shared+ #x28))
               (dev-dma-read32 (+ +shared+ #x2C))
               (dev-dma-read32 (+ +shared+ #x30)))
         '(0 0 #x0F #x0F #x0C))
  (check "BPCACHE MAINT_REQ/INT_CLEAR and MSELECT CONFIG_0/ERROR_STATUS_0"
         (list (dev-dma-read32 (+ +shared+ #x34))
               (dev-dma-read32 (+ +shared+ #x38))
               (dev-dma-read32 (+ +shared+ #x3C))
               (dev-dma-read32 (+ +shared+ #x40)))
         '(1 0 #x00001357 2))
  (check "Falcon media regs and STARTCPU self-clear across VIC/NVDEC/NVJPG/NVENC"
         (list (dev-dma-read32 (+ +shared+ #x44))
               (dev-dma-read32 (+ +shared+ #x48))
               (dev-dma-read32 (+ +shared+ #x4C))
               (dev-dma-read32 (+ +shared+ #x50))
               (dev-dma-read32 (+ +shared+ #x54))
               (dev-dma-read32 (+ +shared+ #x58))
               (dev-dma-read32 (+ +shared+ #x5C))
               (dev-dma-read32 (+ +shared+ #x60))
               (dev-dma-read32 (+ +shared+ #x64))
               (dev-dma-read32 (+ +shared+ #x68))
               (dev-dma-read32 (+ +shared+ #x6C))
               (dev-dma-read32 (+ +shared+ #x70)))
         '(0 #x0404 #xCAFE0001 #xCAFE0002 #x5A5AA5A5 #x1200 5 #x10 #x0404 #x10 #x10 #x10))
  (check "SOCTHERM VALID/STOP/RO/W1C, PINMUX sticky LOCK, PWM, and APB_MISC RO"
         (list (dev-dma-read32 (+ +shared+ #x74))
               (dev-dma-read32 (+ +shared+ #x78))
               (dev-dma-read32 (+ +shared+ #x7C))
               (dev-dma-read32 (+ +shared+ #x80))
               (dev-dma-read32 (+ +shared+ #x84))
               (dev-dma-read32 (+ +shared+ #x88))
               (dev-dma-read32 (+ +shared+ #x8C))
               (dev-dma-read32 (+ +shared+ #x90))
               (dev-dma-read32 (+ +shared+ #x94))
               (dev-dma-read32 (+ +shared+ #x98))
               (dev-dma-read32 (+ +shared+ #x9C))
               (dev-dma-read32 (+ +shared+ #xA0))
               (dev-dma-read32 (+ +shared+ #xA4))
               (dev-dma-read32 (+ +shared+ #xA8))
               (dev-dma-read32 (+ +shared+ #xAC)))
         '(#x80000000 0 #x80000000 0 #x04600460 #x04600460 2 #x84 #x84 #x80010001 #x80030003 0 0 #x00022110 0))
  (check "Falcon media GIC-400 Group 1 SPI 72/76/98/68 masking and delivery order"
         (list (dev-dma-read32 (+ +shared+ #xF4))
               (dev-dma-read32 (+ +shared+ #xF0))
               (dev-dma-read32 (+ +shared+ #x100))
               (dev-dma-read32 (+ +shared+ #x104))
               (dev-dma-read32 (+ +shared+ #x108))
               (dev-dma-read32 (+ +shared+ #x10C)))
         (list 0 4 +irq-vic+ +irq-nvjpg+ +irq-nvdec+ +irq-nvenc+))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_lic_sema_media_misc_edge: all passed~%"))

(run-test)
