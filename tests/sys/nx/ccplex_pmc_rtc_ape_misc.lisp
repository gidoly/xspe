;;;; ccplex_pmc_rtc_ape_misc.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying four uncovered Tegra X1 low-level SoC subsystems:
;;;;   1. PMC (7000_E400h): PWRGATE_TOGGLE (+030h) self-clearing START bit and RO
;;;;      PWRGATE_STATUS (+038h), CLAMP_STATUS (+02Ch) set on power-off and cleared
;;;;      by self-clearing REMOVE_CLAMPING_CMD (+034h), IO_DPD/IO_DPD2_REQ (+1B8h/
;;;;      +1C0h) code=2/code=1 driving RO status (+1BCh/+1C4h), sticky-1 SEC_DISABLE
;;;;      (+004h) write/read locks on SCRATCH0 (+050h), sticky-1 SEC_DISABLE2 (+2C4h)
;;;;      write/read locks on SECURE_SCRATCH0/1 (+0B0h/+0B4h), and PMC_CNTRL (+000h)
;;;;      MAIN_RST -> soc-pmc-reboot preserving SCRATCH*/SECURE_SCRATCH* while
;;;;      clearing SEC_DISABLE locks and setting PMC_RST_STATUS (+1B4h) = 3 (SW_MAIN).
;;;;   2. RTC (7000_E000h): RO BUSY (+004h)=0, SHADOW_SECONDS (+00Ch) latch on
;;;;      MILLI_SECONDS (+010h) read, SEC_ALARM0 (+014h) and SEC_ALARM1 (+018h)
;;;;      firing LIC bank 0 bit 2 / GIC SPI 2 (INTID 34) to NS EL1h IRQ handler
;;;;      with W1C INTR_STATUS (+02Ch) clear.
;;;;   3. APE AMISC (702E_C000h) & AMC (702E_F000h): TSC (+048h) high/low latch
;;;;      toggling DEBUG (+04Ch) bit 31, and AMC APERTURE_BASE (+028h) +
;;;;      APERTURE_DATA (+804h) mapping directly to ARAM offset 0x804.
;;;;   4. APB_MISC (7000_0000h): RO GP_HIDREV (+804h) = 0x00022110 and RO
;;;;      PP_STRAPPING_OPT_A (+008h) ignoring writes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+   #xFFFFFFFF)
(defconstant +flow+  #x60007000)
(defconstant +car+   #x60006000)
(defconstant +sb+    #x6000C000)
(defconstant +misc+  #x70000000)
(defconstant +rtc+   #x7000E000)
(defconstant +pmc+   #x7000E400)
(defconstant +amisc+ #x702EC000)
(defconstant +amc+   #x702EF000)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)
(defconstant +tzram+ #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results mailbox)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80014000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

(defconstant +done-mark+ #xBEEF0081)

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
(defun a64-addw-imm (rd rn imm)
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-mov-sp (rn)        (logior #x91000000 (ash rn 5) 31))
(defun a64-msr-vbar-el1 (rt)  (logior #xD518C000 rt))
(defun a64-msr-hcr-el2 (rt)   (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)   (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)   (logior #xD51E4020 rt))

(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-nop+     #xD503201F)
(defconstant +insn-daifclr+ #xD50342FF) ; DAIFClr #2 (unmask IRQ)
(defconstant +insn-eret+    #xD69F03E0)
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
  ;; Configure GIC-400 Group 1 SPI 2 (RTC, INTID 34) in Secure EL3 BEFORE SCR_EL3.NS=1
  (emit-mmio-w32 +gicd+ #x000 3)          ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x084 #x00000004) ; GICD_IGROUPR1 bit 2 -> Group 1
  (emit-mmio-w32 +gicd+ #x104 #x00000004) ; GICD_ISENABLER1 bit 2 -> enable INTID 34
  (emit-mmio-w32 +gicd+ #x820 #x00010000) ; GICD_ITARGETSR8 byte 2 -> CPU 0
  (emit-mmio-w32 +gicc+ #x004 #xFF)       ; GICC_PMR = 0xFF
  (emit-mmio-w32 +gicc+ #x000 3)          ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Drop to NS EL1h in DRAM
  (emit-imm32 0 #x80000000)              ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x401)                    ; SCR_EL3.RW | SCR_EL3.NS
  (emit (a64-msr-scr-el3 0))
  (emit +insn-isb+)
  (emit-imm32 0 #x3C5)                    ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-eret+))

(defun emit-vbar-irq-handler ()
  (emit-at (+ +vbar-base+ #x280) t)
  ;; Acknowledge IRQ
  (emit-imm32 9 +gicc+)
  (emit (a64-ldrw 10 9 #x00C))            ; w10 = GICC_IAR
  (emit-imm32 11 +shared+)
  (emit (a64-ldrw 12 11 #x68))            ; w12 = IRQ count
  (emit (a64-addw-imm 12 12 1))
  (emit (a64-strw 12 11 #x68))
  (emit (a64-strw 10 11 #x6C))            ; shared+0x6C = last INTID
  ;; Sample and W1C-clear RTC_INTR_STATUS (+02Ch)
  (emit-imm32 13 +rtc+)
  (emit (a64-ldrw 14 13 #x02C))
  (emit (a64-strw 14 11 #x70))            ; shared+0x70 = last RTC_INTR_STATUS
  (emit (a64-strw 14 13 #x02C))           ; W1C clear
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

  ;; --- Part 1: PMC (7000_E400h) ---
  ;; PWRGATE_TOGGLE partid=5 on -> off, CLAMP_STATUS RO, REMOVE_CLAMPING_CMD self-clear
  (emit-mmio-w32 +pmc+ #x030 #x105)
  (emit-save-read +pmc+ #x030 #x04)       ; bit 8 self-cleared -> 0x05
  (emit-save-read +pmc+ #x038 #x08)       ; PWRGATE_STATUS -> 0xC021
  (emit-mmio-w32 +pmc+ #x030 #x105)       ; toggle partid=5 off -> sets CLAMP bit 5
  (emit-save-read +pmc+ #x038 #x0C)       ; PWRGATE_STATUS -> 0xC001
  (emit-save-read +pmc+ #x02C #x10)       ; CLAMP_STATUS -> 0x20
  ;; Verify PWRGATE_STATUS and CLAMP_STATUS are RO
  (emit-mmio-w32 +pmc+ #x038 #xFFFFFFFF)
  (emit-mmio-w32 +pmc+ #x02C 0)
  (emit-save-read +pmc+ #x038 #x14)       ; still 0xC001
  (emit-save-read +pmc+ #x02C #x18)       ; still 0x20
  ;; Clear clamp via REMOVE_CLAMPING_CMD (self-clears)
  (emit-mmio-w32 +pmc+ #x034 #x20)
  (emit-save-read +pmc+ #x034 #x1C)       ; 0
  (emit-save-read +pmc+ #x02C #x20)       ; 0

  ;; IO_DPD_REQ/STATUS and IO_DPD2_REQ/STATUS
  (emit-mmio-w32 +pmc+ #x1B8 #x80000055)  ; code=2 (ON), pads=0x55
  (emit-save-read +pmc+ #x1B8 #x24)       ; 0x55
  (emit-save-read +pmc+ #x1BC #x28)       ; 0x55
  (emit-mmio-w32 +pmc+ #x1BC 0)           ; RO write ignored
  (emit-save-read +pmc+ #x1BC #x2C)       ; still 0x55
  (emit-mmio-w32 +pmc+ #x1B8 #x40000011)  ; code=1 (OFF), pads=0x11
  (emit-save-read +pmc+ #x1BC #x30)       ; 0x44
  (emit-mmio-w32 +pmc+ #x1C0 #x800000AA)  ; DPD2 ON 0xAA
  (emit-save-read +pmc+ #x1C4 #x34)       ; 0xAA
  (emit-mmio-w32 +pmc+ #x1C0 #x40000022)  ; DPD2 OFF 0x22
  (emit-save-read +pmc+ #x1C4 #x38)       ; 0x88

  ;; SEC_DISABLE sticky-1 write/read locks on SCRATCH0 (+050h)
  (emit-mmio-w32 +pmc+ #x050 #x12345678)
  (emit-mmio-w32 +pmc+ #x004 #x01)        ; write-lock SCRATCH0
  (emit-mmio-w32 +pmc+ #x050 #xDEADBEEF)  ; ignored
  (emit-save-read +pmc+ #x050 #x3C)       ; 0x12345678
  (emit-mmio-w32 +pmc+ #x004 #x02)        ; read-lock SCRATCH0 (sticky-1 keeps bit 0)
  (emit-save-read +pmc+ #x050 #x40)       ; 0 (read-locked)
  (emit-mmio-w32 +pmc+ #x004 0)           ; cannot clear sticky-1
  (emit-save-read +pmc+ #x004 #x44)       ; 0x03

  ;; SEC_DISABLE2 sticky-1 write/read locks on SECURE_SCRATCH0/1 (+0B0h/+0B4h)
  (emit-mmio-w32 +pmc+ #x0B0 #xCAFE0001)
  (emit-mmio-w32 +pmc+ #x0B4 #xCAFE0002)
  (emit-mmio-w32 +pmc+ #x2C4 #x09)        ; bit 0 WL idx 0, bit 3 RL idx 1
  (emit-mmio-w32 +pmc+ #x0B0 #xBAD00000)  ; ignored
  (emit-save-read +pmc+ #x0B0 #x48)       ; 0xCAFE0001
  (emit-save-read +pmc+ #x0B4 #x4C)       ; 0 (read-locked)
  (emit-mmio-w32 +pmc+ #x2C4 0)           ; cannot clear sticky-1
  (emit-save-read +pmc+ #x2C4 #x50)       ; 0x09

  ;; Seed preserved scratch registers for MAIN_RST reboot check
  (emit-mmio-w32 +pmc+ #x0A0 #x5A5A1234)  ; SCRATCH20
  (emit-mmio-w32 +pmc+ #x0C8 #xA5A55678)  ; SECURE_SCRATCH6
  (emit-mmio-w32 +pmc+ #x500 #x11223344)  ; SECURE_SCRATCH64

  ;; --- Part 2: RTC (7000_E000h) + SPI 2 (INTID 34) ---
  (emit-mmio-w32 +rtc+ #x004 #xFFFFFFFF)  ; BUSY is RO=0
  (emit-save-read +rtc+ #x004 #x54)       ; 0
  (emit-mmio-w32 +rtc+ #x008 100)         ; RTC_SECONDS = 100
  (emit-imm32 0 +rtc+)
  (emit (a64-ldrw 1 0 #x010))             ; read MILLI_SECONDS to latch SHADOW_SECONDS
  (emit-save-read +rtc+ #x00C #x58)       ; SHADOW_SECONDS = 100
  (emit-mmio-w32 +rtc+ #x028 #x7)         ; INTR_MASK = SEC0 | SEC1 | MSEC0
  ;; Trigger SEC_ALARM0 (bit 0) -> SPI 2
  (emit-mmio-w32 +rtc+ #x014 105)
  (emit-mmio-w32 +rtc+ #x008 105)
  (emit +insn-nop+)
  (emit-save-read +rtc+ #x02C #x5C)       ; INTR_STATUS after IRQ clear -> 0
  ;; Trigger SEC_ALARM1 (bit 1) -> SPI 2
  (emit-mmio-w32 +rtc+ #x018 110)
  (emit-mmio-w32 +rtc+ #x008 110)
  (emit +insn-nop+)
  (emit-save-read +rtc+ #x02C #x60)       ; INTR_STATUS after IRQ clear -> 0

  ;; --- Part 3: APE AMISC TSC & AMC ARAM Aperture ---
  (emit-mmio-w32 +amc+ #x028 #x00000800)  ; APERTURE_BASE -> ARAM 0x800
  (emit-mmio-w32 +amc+ #x804 #xCAFEBABE)  ; write ARAM[0x804]
  (emit-save-read +amc+ #x804 #x74)       ; read back 0xCAFEBABE
  (emit-imm32 0 +amisc+)
  (emit (a64-ldrw 1 0 #x048))             ; TSC high read -> sets DEBUG bit 31
  (emit-save-read +amisc+ #x04C #x78)     ; 0x80000000
  (emit-imm32 0 +amisc+)
  (emit (a64-ldrw 1 0 #x048))             ; TSC low read -> clears DEBUG bit 31
  (emit-save-read +amisc+ #x04C #x7C)     ; 0

  ;; --- Part 4: APB_MISC RO registers ---
  (emit-mmio-w32 +misc+ #x804 #xFFFFFFFF) ; GP_HIDREV RO
  (emit-save-read +misc+ #x804 #x80)      ; 0x00022110
  (emit-save-read +misc+ #x008 #x84)      ; PP_STRAPPING_OPT_A before
  (emit-mmio-w32 +misc+ #x008 #xDEADBEEF) ; RO write ignored
  (emit-save-read +misc+ #x008 #x88)      ; PP_STRAPPING_OPT_A after

  ;; Request PMC MAIN_RST (latch only; host runs soc-pmc-reboot after WFI)
  (emit-mmio-w32 +pmc+ #x000 #x10)

  ;; Signal completion and wait
  (emit-imm32 0 +shared+)
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 0 0))
  (emit +insn-wfi+))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 64) (dev-dma-write32 (+ +shared+ (* i 4)) 0))

  (emit-el3-stub)
  (emit-vbar-irq-handler)
  (emit-el1-program)

  ;; Power on Core 0 and release from reset at TZRAM (Secure EL3)
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((c0 (aref *ccplex* 0)))
    (dotimes (i 3000)
      (declare (ignore i))
      (when (and (= (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)
                 (/= (a64-wait c0) 0))
        (return))
      (ccplex-step)))

  (check "completion marker" (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)

  ;; Part 1: PMC
  (check "PMC PWRGATE_TOGGLE self-clears and tracks RO PWRGATE/CLAMP status"
         (list (dev-dma-read32 (+ +shared+ #x04))
               (dev-dma-read32 (+ +shared+ #x08))
               (dev-dma-read32 (+ +shared+ #x0C))
               (dev-dma-read32 (+ +shared+ #x10))
               (dev-dma-read32 (+ +shared+ #x14))
               (dev-dma-read32 (+ +shared+ #x18)))
         '(#x05 #xC021 #xC001 #x20 #xC001 #x20))
  (check "PMC REMOVE_CLAMPING_CMD self-clears and releases clamp bit"
         (list (dev-dma-read32 (+ +shared+ #x1C))
               (dev-dma-read32 (+ +shared+ #x20)))
         '(0 0))
  (check "PMC IO_DPD and IO_DPD2 req codes drive RO status"
         (list (dev-dma-read32 (+ +shared+ #x24))
               (dev-dma-read32 (+ +shared+ #x28))
               (dev-dma-read32 (+ +shared+ #x2C))
               (dev-dma-read32 (+ +shared+ #x30))
               (dev-dma-read32 (+ +shared+ #x34))
               (dev-dma-read32 (+ +shared+ #x38)))
         '(#x55 #x55 #x55 #x44 #xAA #x88))
  (check "PMC SEC_DISABLE sticky-1 write/read lock on SCRATCH0"
         (list (dev-dma-read32 (+ +shared+ #x3C))
               (dev-dma-read32 (+ +shared+ #x40))
               (dev-dma-read32 (+ +shared+ #x44)))
         '(#x12345678 0 #x03))
  (check "PMC SEC_DISABLE2 sticky-1 write/read lock on SECURE_SCRATCH0/1"
         (list (dev-dma-read32 (+ +shared+ #x48))
               (dev-dma-read32 (+ +shared+ #x4C))
               (dev-dma-read32 (+ +shared+ #x50)))
         '(#xCAFE0001 0 #x09))
  (check "PMC MAIN_RST latches *soc-pmc-reset-req* and source SW_MAIN (3)"
         (list sys.nx.soc:*soc-pmc-reset-req* sys.nx.soc::*soc-pmc-reset-src*)
         '(1 3))

  ;; Snapshot ARAM before soc-pmc-reboot clears APE/ARAM
  (let ((aram-before-reboot (sys.nx.soc::aram-read32 #x804)))
    (declare (type u32 aram-before-reboot))
    ;; Perform PMC MAIN_RST reboot and verify scratch preservation + lock clearing
    (sys.nx.soc:soc-pmc-reboot)
    (check "PMC reboot sets RST_STATUS=3, preserves SCRATCH*, clears SEC_DISABLE locks"
           (list (soc-read32 (+ +pmc+ #x1B4))
                 (soc-read32 (+ +pmc+ #x0A0))
                 (soc-read32 (+ +pmc+ #x0C8))
                 (soc-read32 (+ +pmc+ #x500))
                 (soc-read32 (+ +pmc+ #x004))
                 (soc-read32 (+ +pmc+ #x2C4))
                 (soc-read32 (+ +pmc+ #x050))
                 (soc-read32 (+ +pmc+ #x0B0))
                 (soc-read32 (+ +pmc+ #x0B4)))
           '(3 #x5A5A1234 #xA5A55678 #x11223344 0 0 #x12345678 #xCAFE0001 #xCAFE0002))

    ;; Part 2: RTC + SPI 2 (INTID 34)
    (check "RTC BUSY RO=0 and SHADOW_SECONDS latch on MILLI_SECONDS read"
           (list (dev-dma-read32 (+ +shared+ #x54))
                 (dev-dma-read32 (+ +shared+ #x58)))
           '(0 100))
    (check "RTC SEC_ALARM0/1 fire GIC SPI 2 (INTID 34) and clear via W1C"
           (list (dev-dma-read32 (+ +shared+ #x68))
                 (dev-dma-read32 (+ +shared+ #x6C))
                 (dev-dma-read32 (+ +shared+ #x70))
                 (dev-dma-read32 (+ +shared+ #x5C))
                 (dev-dma-read32 (+ +shared+ #x60)))
           '(2 34 2 0 0))

    ;; Part 3: APE AMISC TSC & AMC ARAM aperture
    (check "APE AMC APERTURE_DATA maps to ARAM offset 0x804"
           (list (dev-dma-read32 (+ +shared+ #x74))
                 aram-before-reboot)
           '(#xCAFEBABE #xCAFEBABE)))
  (check "APE AMISC TSC high/low latch toggles DEBUG bit 31"
         (list (dev-dma-read32 (+ +shared+ #x78))
               (dev-dma-read32 (+ +shared+ #x7C)))
         '(#x80000000 0))

  ;; Part 4: APB_MISC RO registers
  (check "APB_MISC GP_HIDREV and PP_STRAPPING_OPT_A are read-only"
         (list (dev-dma-read32 (+ +shared+ #x80))
               (= (dev-dma-read32 (+ +shared+ #x84))
                  (dev-dma-read32 (+ +shared+ #x88))))
         '(#x00022110 t))

  (check "unmapped MMIO count" *soc-unmapped* 0)
  (format t "nx_ccplex_pmc_rtc_ape_misc: all passed~%"))

(run-test)
