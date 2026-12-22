;;;; ccplex_tmr_wdt_rtc_uart_sysctr_edge.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying four Tegra X1 hardware edge-case paths:
;;;;   1. TMR0..TMR9 & WDT0..WDT4 (6000_5000h..6000_51FFh): TIMERUS_CNTR_1US/SHARED_INTR_STATUS
;;;;      RO guards, non-contiguous TMR index mapping (TMR1 vs TMR0), one-shot vs periodic reload,
;;;;      PCR bit 30 W1C ack, WDT STATUS RO guard, COMMAND.START_COUNTER PERIOD=0->1 default,
;;;;      UNLOCK_PATTERN (#xC45A) gating & auto re-lock on DISABLE_COUNTER, and 4-stage expiry
;;;;      setting INT_PENDING -> FIQ_PENDING -> PMC watchdog reset latch.
;;;;   2. SysCtr0 (700F_0000h) & SysCtr1 (7010_0000h): CNTSR RO guard, CNTCV0/1 preload, SysCtr1
;;;;      RO shadow ignoring writes, and CNTCR.EN pause/resume at 19.2 MHz.
;;;;   3. UART-A..E (7000_6000h..7000_64FFh): unmapped gap (+80h..+1FFh) returning 0 and counting
;;;;      in *soc-unmapped*, and UART-E (+400h) SCR/LCR/FCR/MCR loopback R/W.
;;;;   4. RTC (7000_E000h) & PMC (7000_E400h): BUSY/SHADOW_SECONDS/MILLI_SECONDS RO guards,
;;;;      MILLI_SECONDS latching SHADOW_SECONDS, SEC_ALARM0 masking/LIC bank 0 bit 2/GIC SPI 2,
;;;;      and sticky-1 SEC_DISABLE / SEC_DISABLE2 write-lock & read-lock on SCRATCH0 /
;;;;      SECURE_SCRATCH0, plus live EL1h CNTPCT_EL0 delta & GIC-400 Group 1 delivery of RTC
;;;;      SPI 2 (INTID 34) and TMR1 SPI 0 (INTID 32) into VBAR_EL1+0x280.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+    #xFFFFFFFF)
(defconstant +gicd+   #x50041000)
(defconstant +gicc+   #x50042000)
(defconstant +tmr+    #x60005000)
(defconstant +lic+    #x60004000)
(defconstant +car+    #x60006000)
(defconstant +flow+   #x60007000)
(defconstant +sb+     #x6000C000)
(defconstant +uarte+  #x70006400)
(defconstant +rtc+    #x7000E000)
(defconstant +pmc+    #x7000E400)
(defconstant +sc0+    #x700F0000)
(defconstant +sc1+    #x70100000)
(defconstant +tzram+  #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared results/IRQ telemetry)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

;; GIC-400 SPIs (UNVERIFIED live boot)
(defconstant +irq-tmr1+ 32) ; SPI 0
(defconstant +irq-rtc+  34) ; SPI 2
(defconstant +done-mark+ #xBEEF0091)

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
(defun a64-mov-sp (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-msr-hcr-el2 (rt)     (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)     (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)    (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt)    (logior #xD518C000 rt))
(defun a64-mrs-cntpct-el0 (rt)  (logior #xD53BE020 rt))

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

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 distributor & CPU interface in Secure EL3 for INTID 32 (TMR1) & 34 (RTC)
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x084 #x00000005) ; IGROUPR1: INTID 32 & 34 -> Group 1
  (emit-mmio-w32 +gicd+ #x104 #x00000005) ; ISENABLER1: INTID 32 & 34
  (emit-mmio-w32 +gicd+ #x820 #x00010001) ; ITARGETSR8: INTID 32 & 34 -> CPU 0
  (emit-mmio-w32 +gicc+ #x004 #x000000FF) ; PMR
  (emit-mmio-w32 +gicc+ #x000 #x00000003) ; CTLR: EnableGrp0 | EnableGrp1
  (emit-imm32 0 #x80000000)         ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x00000501)         ; SCR_EL3: RW=1, HCE=1, NS=1
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 #x000003C5)         ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-vbar-irq-handler ()
  (emit-at (+ +vbar-base+ #x280) t)
  ;; Read GICC_IAR -> w10
  (emit-imm32 9 +gicc+)
  (emit (a64-ldrw 10 9 #x0C))
  ;; Append INTID w10 to shared log at +shared+ + #x100, count at +shared+ + #xF0
  (emit-imm32 11 +shared+)
  (emit (a64-ldrw 12 11 #xF0))
  (emit (a64-lslw-2 13 12))
  (emit (a64-addx-reg 14 11 13))
  (emit (a64-strw 10 14 #x100))
  (emit (a64-addw-imm 12 12 1))
  (emit (a64-strw 12 11 #xF0))
  ;; If INTID == 34 (RTC SPI 2): W1C RTC_INTR_STATUS (+2Ch) bit 0
  (emit (a64-cmpw-imm 10 +irq-rtc+))
  (emit (a64-bne 5))
  (emit-imm32 12 +rtc+)
  (emit (a64-movz 13 1 0))
  (emit (a64-strw 13 12 #x2C))
  ;; If INTID == 32 (TMR1 SPI 0): W1C TMR1_PCR (+04h) bit 30
  (emit (a64-cmpw-imm 10 +irq-tmr1+))
  (emit (a64-bne 5))
  (emit-imm32 12 +tmr+)
  (emit (a64-movz 13 #x4000 1))
  (emit (a64-strw 13 12 #x04))
  ;; GICC_EOIR <- w10
  (emit (a64-strw 10 9 #x10))
  (emit +insn-eret+))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  ;; Set SP_EL1 and VBAR_EL1
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)

  ;; Snapshot CNTPCT_EL0 (low 32 bits) into +shared+ + #x04
  (emit (a64-mrs-cntpct-el0 2))
  (emit-imm32 3 +shared+)
  (emit (a64-strw 2 3 #x04))

  ;; Unmask IRQ in NS EL1h
  (emit +insn-daifclr+)

  ;; Wait until 2 IRQs (RTC INTID 34, TMR1 INTID 32) have been delivered
  (emit-imm32 3 +shared+)
  (emit (a64-ldrw 4 3 #xF0))
  (emit (a64-cmpw-imm 4 2))
  (emit (a64-bne -2))

  ;; Snapshot second CNTPCT_EL0 (low 32 bits) into +shared+ + #x08
  (emit (a64-mrs-cntpct-el0 2))
  (emit (a64-strw 2 3 #x08))

  ;; Write completion marker
  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit +insn-nop+))

(defun run-tmr-wdt-checks ()
  ;; 1a. RO guards on TIMERUS_CNTR_1US (+10h) and SHARED_INTR_STATUS (+1A0h)
  (w32-mmio (+ +tmr+ #x010) #xDEADBEEF)
  (w32-mmio (+ +tmr+ #x1A0) #xDEADBEEF)
  (let ((us0 (r32-mmio (+ +tmr+ #x010)))
        (sh0 (r32-mmio (+ +tmr+ #x1A0))))
    ;; 1b. TMR1 one-shot (period 5 us) and TMR0 periodic (period 4 us)
    (w32-mmio (+ +tmr+ #x000) #x80000004) ; TMR1 PTV: EN=1, PER=0, PTV=4
    (w32-mmio (+ +tmr+ #x088) #xC0000003) ; TMR0 PTV: EN=1, PER=1, PTV=3
    (soc-advance 10)
    (let ((t1-ptv (r32-mmio (+ +tmr+ #x000)))
          (t1-pcr (r32-mmio (+ +tmr+ #x004)))
          (t0-ptv (r32-mmio (+ +tmr+ #x088)))
          (t0-pcr (r32-mmio (+ +tmr+ #x08C)))
          (sh1 (r32-mmio (+ +tmr+ #x1A0))))
      (w32-mmio (+ +tmr+ #x004) #x40000000) ; W1C TMR1
      (let ((sh2 (r32-mmio (+ +tmr+ #x1A0))))
        (w32-mmio (+ +tmr+ #x08C) #x40000000) ; W1C TMR0
        (check "TMR RO guards, one-shot vs periodic reload, and PCR W1C"
               (list us0 sh0 t1-ptv t1-pcr t0-ptv t0-pcr sh1 sh2 (r32-mmio (+ +tmr+ #x1A0)))
               '(0 0 #x00000004 #x40000000 #xC0000003 #x40000001 #x201 #x200 0)))))

  ;; 1c. WDT0 (+100h): STATUS RO, PERIOD=0->1 default, unlock #xC45A & auto re-lock, 4-stage expiry
  (w32-mmio (+ +tmr+ #x100) #x00007000) ; TMR_SRC=0 (TMR0), PERIOD=0 (->1), INT_EN|FIQ_EN|SYS_RST_EN
  (w32-mmio (+ +tmr+ #x104) #xFFFFFFFF) ; STATUS RO
  (let ((st0 (r32-mmio (+ +tmr+ #x104))))
    (w32-mmio (+ +tmr+ #x108) 1) ; START_COUNTER
    (let ((st-on (r32-mmio (+ +tmr+ #x104))))
      (w32-mmio (+ +tmr+ #x108) 2) ; DISABLE while locked -> ignored
      (let ((st-lock (r32-mmio (+ +tmr+ #x104))))
        (w32-mmio (+ +tmr+ #x10C) #xC45A) ; UNLOCK_PATTERN
        (w32-mmio (+ +tmr+ #x108) 2)      ; DISABLE -> accepted, auto re-locks
        (let ((st-off (r32-mmio (+ +tmr+ #x104))))
          (w32-mmio (+ +tmr+ #x108) 1) ; re-start
          (w32-mmio (+ +tmr+ #x108) 2) ; locked again -> ignored
          (let ((st-relock (r32-mmio (+ +tmr+ #x104))))
            (soc-advance 2) (let ((e1 (r32-mmio (+ +tmr+ #x104))))
            (soc-advance 4) (let ((e2 (r32-mmio (+ +tmr+ #x104))))
            (soc-advance 4) (let ((e3 (r32-mmio (+ +tmr+ #x104)))
                                  (req3 sys.nx.soc::*soc-pmc-reset-req*))
            (soc-advance 4) (let ((req4 sys.nx.soc::*soc-pmc-reset-req*)
                                  (src4 sys.nx.soc::*soc-pmc-reset-src*))
              ;; Disarm WDT0 and TMR0 before CCPLEX test
              (setq sys.nx.soc::*soc-pmc-reset-req* 0
                    sys.nx.soc::*soc-pmc-reset-src* 0)
              (w32-mmio (+ +tmr+ #x10C) #xC45A)
              (w32-mmio (+ +tmr+ #x108) 2)
              (w32-mmio (+ +tmr+ #x088) 0)
              (w32-mmio (+ +tmr+ #x08C) #x40000000)
              (check "WDT0 STATUS RO, unlock/auto re-lock, and 4-stage expiry"
                     (list st0 st-on st-lock st-off st-relock e1 e2 e3 req3 req4 src4)
                     '(0 #x11 #x11 0 #x11 #x5011 #xE011 #xF011 0 1 1))))))))))))

(defun run-sysctr-checks ()
  ;; Align *soc-us* to a multiple of 5 (currently 24 us -> 25 us) for exact 19.2 MHz delta
  (soc-advance 1)
  (w32-mmio (+ +sc0+ #x020) 19200000) ; CNTFID0
  (w32-mmio (+ +sc0+ #x004) #xDEADBEEF) ; CNTSR RO
  (w32-mmio (+ +sc0+ #x008) #x00001000) ; CNTCV0
  (w32-mmio (+ +sc0+ #x00C) #x00000001) ; CNTCV1
  (w32-mmio (+ +sc1+ #x000) #xCAFEBABE) ; SysCtr1 RO -> dropped
  (w32-mmio (+ +sc1+ #x004) #x12345678)
  (let ((sr (r32-mmio (+ +sc0+ #x004)))
        (s1-lo (r32-mmio (+ +sc1+ #x000)))
        (s1-hi (r32-mmio (+ +sc1+ #x004))))
    ;; Paused: CNTCR=0
    (soc-advance 10)
    (let ((paused-lo (r32-mmio (+ +sc0+ #x008))))
      ;; Enabled: CNTCR=1
      (w32-mmio (+ +sc0+ #x000) 1)
      (soc-advance 10)
      (let ((run-lo (r32-mmio (+ +sc0+ #x008))))
        (check "SysCtr0/1 RO guards, preload, pause, and 19.2 MHz advance"
               (list sr s1-lo s1-hi paused-lo (- run-lo paused-lo))
               '(0 #x00001000 #x00000001 #x00001000 192))))))

(defun run-uart-checks ()
  ;; 3a. Unmapped gap inside 7000_6000h..7000_64FFh (+80h..+1FFh)
  (let ((u0 sys.nx.soc::*soc-unmapped*))
    (w32-mmio #x70006080 #x12345678)
    (w32-mmio #x700061FC #x87654321)
    (let ((g0 (r32-mmio #x70006080))
          (g1 (r32-mmio #x700061FC))
          (du (- sys.nx.soc::*soc-unmapped* u0)))
      ;; 3b. UART-E (+400h) SCR/LCR/FCR/MCR loopback
      (w32-mmio (+ +uarte+ #x1C) #x5A) ; SCR
      (w32-mmio (+ +uarte+ #x0C) #x03) ; LCR 8N1
      (w32-mmio (+ +uarte+ #x08) #x0F) ; FCR enable + clear FIFOs
      (w32-mmio (+ +uarte+ #x10) #x10) ; MCR loopback
      (w32-mmio (+ +uarte+ #x00) #x42) ; THR
      (check "UART unmapped gap and UART-E SCR/loopback"
             (list g0 g1 du (r32-mmio (+ +uarte+ #x1C)) (r32-mmio (+ +uarte+ #x00)))
             '(0 0 4 #x5A #x42)))))

(defun run-rtc-pmc-checks ()
  ;; 4a. RTC RO guards, SHADOW_SECONDS latch on MILLI_SECONDS read, and SEC_ALARM0 arm
  (w32-mmio (+ +rtc+ #x04) #xFFFFFFFF) ; BUSY RO
  (w32-mmio (+ +rtc+ #x08) 1000)       ; SECONDS = 1000
  (w32-mmio (+ +rtc+ #x0C) #xCAFEBABE) ; SHADOW_SECONDS RO
  (w32-mmio (+ +rtc+ #x10) #x1234)     ; MILLI_SECONDS RO
  (let* ((busy (r32-mmio (+ +rtc+ #x04)))
         (sec0 (r32-mmio (+ +rtc+ #x08)))
         (ms0  (r32-mmio (+ +rtc+ #x10))) ; latches SHADOW_SECONDS = 1000
         (sh0  (r32-mmio (+ +rtc+ #x0C))))
    (declare (ignore ms0))
    (soc-advance 1000000)
    (let ((sec1 (r32-mmio (+ +rtc+ #x08)))
          (sh1  (r32-mmio (+ +rtc+ #x0C))))
      ;; Arm SEC_ALARM0 = 1002 with INTR_MASK = 1 (fires during EL1h test below)
      (w32-mmio (+ +rtc+ #x14) 1002)
      (w32-mmio (+ +rtc+ #x28) 1)
      (check "RTC BUSY/SHADOW RO guards, MILLI_SECONDS latch, and alarm arm"
             (list busy sec0 sh0 sec1 sh1 (r32-mmio (+ +rtc+ #x2C)))
             '(0 1000 1000 1001 1000 0))))

  ;; 4b. PMC_SEC_DISABLE (+04h) & SEC_DISABLE2 (+2C4h) sticky-1 write/read lock guards
  (w32-mmio (+ +pmc+ #x050) #x11223344) ; SCRATCH0
  (w32-mmio (+ +pmc+ #x0B0) #x55667788) ; SECURE_SCRATCH0
  (w32-mmio (+ +pmc+ #x004) 1)          ; write-lock SCRATCH0 (even bit 0)
  (w32-mmio (+ +pmc+ #x050) #xDEADBEEF) ; ignored
  (let ((s0-wl (r32-mmio (+ +pmc+ #x050))))
    (w32-mmio (+ +pmc+ #x004) 2)        ; read-lock SCRATCH0 (odd bit 1)
    (w32-mmio (+ +pmc+ #x004) 0)        ; sticky-1: cannot clear
    (let ((s0-rl (r32-mmio (+ +pmc+ #x050)))
          (sd0   (r32-mmio (+ +pmc+ #x004))))
      (w32-mmio (+ +pmc+ #x2C4) 3)      ; write+read lock SECURE_SCRATCH0
      (w32-mmio (+ +pmc+ #x0B0) #x99AABBCC)
      (check "PMC SEC_DISABLE / SEC_DISABLE2 sticky-1 write/read locks"
             (list s0-wl s0-rl sd0 (r32-mmio (+ +pmc+ #x0B0)))
             '(#x11223344 0 3 0)))))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (run-tmr-wdt-checks)
  (run-sysctr-checks)
  (run-uart-checks)
  (run-rtc-pmc-checks)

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

  ;; Phase A: Boot EL3 -> NS EL1h, snapshot CNTPCT_EL0, enable GIC
  (dotimes (i 200) (ccplex-step))
  ;; Phase B: Advance 1 s so RTC SEC_ALARM0=1002 fires SPI 2 (INTID 34) + LIC bank 0 bit 2
  (soc-advance 1000000)
  (let ((lic-rtc (logand (r32-mmio (+ +lic+ #x010)) 4)))
    (dotimes (i 200) (ccplex-step))
    ;; Phase C: Arm TMR1 one-shot (5 us) and advance 10 us so SPI 0 (INTID 32) fires
    (w32-mmio (+ +tmr+ #x000) #x80000004)
    (soc-advance 10)
    (dotimes (i 200) (ccplex-step))

    (check "completion marker" (dev-dma-read32 +shared+) +done-mark+)
    (check "LIC bank 0 bit 2 latched on RTC SEC_ALARM0" lic-rtc 4)
    (check "EL1h CNTPCT_EL0 advanced across soc-advance"
           (> (dev-dma-read32 (+ +shared+ #x08)) (dev-dma-read32 (+ +shared+ #x04)))
           t)
    (check "GIC-400 Group 1 delivery of RTC SPI 2 (34) then TMR1 SPI 0 (32)"
           (list (dev-dma-read32 (+ +shared+ #xF0))
                 (dev-dma-read32 (+ +shared+ #x100))
                 (dev-dma-read32 (+ +shared+ #x104))
                 (r32-mmio (+ +rtc+ #x2C))
                 (r32-mmio (+ +tmr+ #x1A0)))
           (list 2 +irq-rtc+ +irq-tmr1+ 0 0))
    (format t "nx_ccplex_tmr_wdt_rtc_uart_sysctr_edge: all passed~%")))

(run-test)
