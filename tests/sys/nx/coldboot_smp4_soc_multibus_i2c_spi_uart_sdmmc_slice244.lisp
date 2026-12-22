;;;; coldboot_smp4_soc_multibus_i2c_spi_uart_sdmmc_slice244.lisp - Switch/NX LLE Slice 244:
;;;;   Live 4-Core SMP Tegra X1 Multi-Instance Peripheral Buses probe from CCPLEX EL1h
;;;;   after cold-boot (BPMP -> EL3 -> EL2 -> EL1h -> EL0t):
;;;;   - Pillar 1 (Core 0): I2C2 (#x7000C400), I2C3 (#x7000C500), I2C4 (#x7000C700), I2C6 (#x7000D100)
;;;;       FIFO_STATUS, I2C2 bus clear, I2C3 normal-mode NOACK + GIC SPI 92 (INTID 124)
;;;;       assert/clear, I2C4 INTERRUPT_SET/W1C, I2C6 CLK_DIVISOR/ADDR0/CONFIG_LOAD.
;;;;   - Pillar 2 (Core 1): SPI2/3/4 (#x7000D600/#xD800/#xDA00) & UART-B/C/D (#x70006040/#x6200/#x6300)
;;;;       SPI2 reset COMMAND/FIFO_STATUS, SPI3 master PIO 1-byte transfer + RDY + GIC SPI 83
;;;;       (INTID 115) assert/clear, SPI4 TIMING_REG2/SPARE_CTLR, UART-B SPR/LSR,
;;;;       UART-C loopback TX/RX/LSR, UART-D SPR + loopback TX/RX.
;;;;   - Pillar 3 (Core 2): SDMMC2/3 (#x700B0200/#x700B0400), FLOW_CTLR (#x60007000), SB/AHB (#x6000C000)
;;;;       SDMMC2 capabilities/version/AUTO_CAL, SDMMC3 capabilities/DLLCAL,
;;;;       FLOW_CTLR RAM_REPAIR/HALT_COP_EVENTS/CPU2_CSR, SB_AA64_RESET_LOW & AHB window R/W.
;;;;   - Pillar 4 (Core 3): Multi-bank GPIO (GPIO2/4/8) + TMR/WDT0/RTC
;;;;       GPIO banks 1/3/7 CNF/OE/OUT/IN & masked CNF, TMRUS_CNTR_1US & TMR2 PTV/PCR,
;;;;       WDT0 CFG/START/UNLOCK/DISABLE, RTC BUSY/SECONDS/SHADOW/SEC_ALARM0 + GIC SPI 2
;;;;       (INTID 34) assert/clear.
;;;;   - Completion:
;;;;       All 4 cores drop to EL0t (core ID passed in X19, never reads MPIDR_EL1 from EL0),
;;;;       return via SVC #0x7F (SPSR_EL1 masked with #x0FFFFFFF),
;;;;       write PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2440000,
;;;;       mb-unexp-cnt=0, sys.nx.soc::*soc-unmapped*=0.
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-soc-multibus-i2c-spi-uart-sdmmc-slice244
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-soc-multibus-i2c-spi-uart-sdmmc-slice244)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~a~%" label)
      (progn (format t "FAIL ~a: got ~s want ~s~%" label got want) (fail))))

;; Hardware addresses
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +tmr+           #x60005000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +ahb+           #x6000C000)
(defconstant +sb+            #x6000C200)
(defconstant +gpio+          #x6000D000)
(defconstant +uartb+         #x70006040)
(defconstant +uartc+         #x70006200)
(defconstant +uartd+         #x70006300)
(defconstant +i2c2+          #x7000C400)
(defconstant +i2c3+          #x7000C500)
(defconstant +i2c4+          #x7000C700)
(defconstant +i2c6+          #x7000D100)
(defconstant +spi2+          #x7000D600)
(defconstant +spi3+          #x7000D800)
(defconstant +spi4+          #x7000DA00)
(defconstant +rtc+           #x7000E000)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +sdmmc2+        #x700B0200)
(defconstant +sdmmc3+        #x700B0400)
(defconstant +sysctr+        #x700F0000)

;; TZRAM Secure EL3 layout
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C80)
(defconstant +sp3-base+      #x7C013000)

;; DRAM layout
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el0t+ #x80014B00)
(defconstant +el1-unexp+     #x80015000)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050B00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Control / protocol constants
(defconstant +scr-el3-init+  #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2440004)
(defconstant +done-mark+     #xD2440000)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+        #x000) ; 4 words
(defconstant +mb-el2-cur+        #x010) ; 4 words
(defconstant +mb-el1-cur+        #x020) ; 4 words
(defconstant +mb-el0-seen+       #x030) ; 4 words
(defconstant +mb-el0-spsr+       #x040) ; 4 words
(defconstant +mb-done-esr+       #x050) ; 4 words
(defconstant +mb-el1-ready+      #x060)
(defconstant +mb-p0-done+        #x064)
(defconstant +mb-p1-done+        #x068)
(defconstant +mb-p2-done+        #x06C)
(defconstant +mb-p3-done+        #x070)
(defconstant +mb-svc-done-cnt+   #x078)
(defconstant +mb-done-flag+      #x07C)
(defconstant +mb-unexp-cnt+      #x080)
(defconstant +mb-unexp-esr+      #x084)

;; Pillar 1: I2C2/I2C3/I2C4/I2C6
(defconstant +mb-i2c2-fstat+     #x090)
(defconstant +mb-i2c2-clr-stat+  #x094)
(defconstant +mb-i2c2-istat+     #x098)
(defconstant +mb-i2c3-cnfg+      #x09C)
(defconstant +mb-i2c3-stat+      #x0A0)
(defconstant +mb-i2c3-istat+     #x0A4)
(defconstant +mb-i2c3-gic-hit+   #x0A8)
(defconstant +mb-i2c3-gic-clr+   #x0AC)
(defconstant +mb-i2c4-istat-set+ #x0B0)
(defconstant +mb-i2c4-istat-clr+ #x0B4)
(defconstant +mb-i2c6-clkdiv+    #x0B8)
(defconstant +mb-i2c6-fstat+     #x0BC)
(defconstant +mb-i2c6-addr0+     #x0C0)
(defconstant +mb-i2c6-cfgload+   #x0C4)

;; Pillar 2: SPI2/3/4 + UART-B/C/D
(defconstant +mb-spi2-cmd+       #x0D0)
(defconstant +mb-spi2-fstat+     #x0D4)
(defconstant +mb-spi3-cmd+       #x0D8)
(defconstant +mb-spi3-tstat+     #x0DC)
(defconstant +mb-spi3-gic-hit+   #x0E0)
(defconstant +mb-spi3-tstat-clr+ #x0E4)
(defconstant +mb-spi3-gic-clr+   #x0E8)
(defconstant +mb-spi4-treg2+     #x0EC)
(defconstant +mb-spi4-spare+     #x0F0)
(defconstant +mb-uartb-spr+      #x0F4)
(defconstant +mb-uartb-lsr+      #x0F8)
(defconstant +mb-uartc-lsr+      #x0FC)
(defconstant +mb-uartc-rbr+      #x100)
(defconstant +mb-uartd-spr+      #x104)
(defconstant +mb-uartd-rbr+      #x108)

;; Pillar 3: SDMMC2/3 + FLOW_CTLR + AHB/SB
(defconstant +mb-sd2-cap+        #x110)
(defconstant +mb-sd2-caphi+      #x114)
(defconstant +mb-sd2-ver+        #x118)
(defconstant +mb-sd2-acal-cfg+   #x11C)
(defconstant +mb-sd2-acal-sta+   #x120)
(defconstant +mb-sd3-cap+        #x124)
(defconstant +mb-sd3-dll-cfg+    #x128)
(defconstant +mb-sd3-dll-sta+    #x12C)
(defconstant +mb-flow-repair+    #x130)
(defconstant +mb-flow-cop-halt+  #x134)
(defconstant +mb-flow-cpu2-csr+  #x138)
(defconstant +mb-sb-rst-lo+      #x13C)
(defconstant +mb-ahb-spare+      #x140)

;; Pillar 4: GPIO2/4/8 + TMR/WDT0/RTC
(defconstant +mb-gpio2-in+       #x150)
(defconstant +mb-gpio4-cnf+      #x154)
(defconstant +mb-gpio8-in+       #x158)
(defconstant +mb-tmr-us+         #x15C)
(defconstant +mb-tmr2-ptv+       #x160)
(defconstant +mb-tmr2-pcr+       #x164)
(defconstant +mb-wdt0-cfg+       #x168)
(defconstant +mb-wdt0-stat-on+   #x16C)
(defconstant +mb-wdt0-stat-off+  #x170)
(defconstant +mb-rtc-busy+       #x174)
(defconstant +mb-rtc-istat-hit+  #x178)
(defconstant +mb-rtc-shadow+     #x17C)
(defconstant +mb-rtc-gic-hit+    #x180)
(defconstant +mb-rtc-istat-clr+  #x184)
(defconstant +mb-rtc-gic-clr+    #x188)

;; Memory helpers
(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun r32-range (base n)
  (loop for i below n collect (r32 (+ base (* i 4)))))

;; ARM32 (BPMP) helpers
(defun arm-ldr (rd rn off)
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 instruction encoders
(defun a64-nop ()                 #xD503201F)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-w (rd rn rm)       (logior #x0A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))

;; Emitter state & helpers
(defvar *emit-pc* 0)
(declaim (type u64 *emit-pc*))

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun patch32 (addr insn)
  (declare (type u64 addr) (type u32 insn))
  (w32 addr insn))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-wait-eq (base-reg off val)
  (declare (type u32 base-reg off val))
  (let ((lbl *emit-pc*))
    (emit (a64-ldrw 9 base-reg off))
    (emit (a64-cmp-w-imm 9 val))
    (emit (a64-b-ne (ash (- lbl *emit-pc*) -2)))))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (declare (type u32 addr-reg val-reg status-reg))
  (let ((lbl *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- lbl *emit-pc*) -2)))))

(defun emit-read-mask-mb (addr mask mb-off)
  (emit-imm32 23 addr)
  (emit (a64-ldrw 9 23 0))
  (emit-imm32 10 mask)
  (emit (a64-and-w 9 9 10))
  (emit (a64-strw 9 20 mb-off)))

(defun emit-bpmp-store-lit (addr-idx val-idx)
  (declare (type u32 addr-idx val-idx))
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 0 (* 4 val-idx)))
  (emit (arm-str 2 1 0)))

(defun put-bpmp-lits (vals)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* 4 i)) v)
      (setq i (+ i 1)))))

(defun emit-vec-branch (base off target)
  (let ((pc (+ base off)))
    (w32 pc (a64-b (ash (- target pc) -2)))))

(defun emit-unexp-handler (addr esr-op1)
  (emit-at addr)
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit (a64-mrs 3 esr-op1 5 2 0 25))
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

;; Stage 1: BPMP cold-boot program (exact Slice 241/242/243 sequence)
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +pmc+ #x050)                  ; 0: PMC_SCRATCH0
                       +boot-seed+                      ; 1: boot seed
                       (+ +flow+ #x40)                  ; 2: FLOW_CTLR_RAM_REPAIR
                       1                                ; 3: 1
                       +pmc-toggle+                     ; 4: PMC_PWRGATE_TOGGLE (+pmc+ #x030)
                       #x100                            ; 5: CRAIL (0)
                       #x10F                            ; 6: C0NC (15)
                       #x10E                            ; 7: CE0 (14)
                       (+ +sb+ #x30)                    ; 8: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)               ; 9: TZRAM | 1
                       (+ +sb+ #x34)                    ; 10: SB_AA64_RESET_HIGH
                       0                                ; 11: 0
                       (+ +car+ #x454)                  ; 12: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 13: release Core 0
                       (+ +flow+ #x04)                  ; 14: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 15: HALT mode 2
  (emit-at +iram-code+)
  (emit #xE3A00101)                                     ; MOV R0, #0x40000000
  (emit #xE3800801)                                     ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                     ; ORR R0, R0, #0x00000800
  (emit-bpmp-store-lit 0 1)
  (emit-bpmp-store-lit 2 3)
  (emit-bpmp-store-lit 4 5)
  (emit-bpmp-store-lit 4 6)
  (emit-bpmp-store-lit 4 7)
  (emit-bpmp-store-lit 8 9)
  (emit-bpmp-store-lit 10 11)
  (emit-bpmp-store-lit 12 13)
  (emit-bpmp-store-lit 14 15)
  (emit +arm-b-self+))

;; Stage 2a: 4-Core CCPLEX EL3 (+tzram+)
(defun emit-ccplex-el3 ()
  (emit-at +tzram+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp3-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el3-cur+))                   ; CurrentEL = 12
  (emit-imm32 9 +vbar-el3+)
  (emit (a64-msr 3 6 12 0 0 9))                         ; VBAR_EL3
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit-imm32 9 19200000)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | FIQ | NS
  ;; Core 0 configures GICv2 (IGROUPR1/3 = Group 1 NS) & wakes Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 +all+)
    (emit (a64-strw 9 8 #x084))                         ; GICD_IGROUPR1 (INTID 32..63 -> Group 1 NS)
    (emit (a64-strw 9 8 #x08C))                         ; GICD_IGROUPR3 (INTID 96..127 -> Group 1 NS)
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR
    (emit-imm32 8 +gicc+)
    (emit-imm32 9 #xFF)
    (emit (a64-strw 9 8 #x004))                         ; GICC_PMR
    (emit-imm32 9 #x0B)
    (emit (a64-strw 9 8 #x000))                         ; GICC_CTLR
    (emit-imm32 11 +sysctr+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 11 0))
    (emit-imm32 11 +pmc-toggle+)
    (emit-imm32 9 #x109) (emit (a64-strw 9 11 0))       ; CE1
    (emit-imm32 9 #x10A) (emit (a64-strw 9 11 0))       ; CE2
    (emit-imm32 9 #x10B) (emit (a64-strw 9 11 0))       ; CE3
    (emit-imm32 11 (+ +sb+ #x30))
    (emit-imm32 9 +tzram+) (emit (a64-strw 9 11 0))
    (emit-imm32 9 0)       (emit (a64-strw 9 11 4))
    (emit-imm32 11 (+ +car+ #x454))
    (emit-imm32 9 +rel-sec-mask+) (emit (a64-strw 9 11 0))
    (emit (a64-dsb-ish))
    (let ((lbl *emit-pc*))
      (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-unexp-handler +el3-unexp+ 6))

;; Stage 2b: 4-Core CCPLEX EL2 (+el2-entry+)
(defun emit-ccplex-el2 ()
  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))                         ; VBAR_EL2
  (emit-imm32 9 #x80000000)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2.RW = 1
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-unexp-handler +el2-unexp+ 4))

;; Stage 2c: EL0t entry (never reads MPIDR_EL1; core_id arrives in X19)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +mb-el0-seen+))
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 2d: 4-Core CCPLEX EL1h (+el1-entry+) — Live Multi-Instance Peripheral Buses Probe
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1

  ;; 4-core entry barrier
  (emit-imm32 24 (+ +shared+ +mb-el1-ready+))
  (emit-atomic-inc 24 25 26)
  (emit-wait-eq 20 +mb-el1-ready+ 4)

  ;; Pillar 1 (Core 0): I2C2 / I2C3 / I2C4 / I2C6
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-not0 *emit-pc*))
    (emit 0)
    ;; I2C2 (#x7000C400): FIFO_STATUS reset + bus clear sequence
    (emit-imm32 23 +i2c2+)
    (emit (a64-ldrw 9 23 #x60))
    (emit (a64-strw 9 20 +mb-i2c2-fstat+))              ; #x80
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x84))                         ; BUS_CLEAR_CONFIG = enable
    (emit (a64-strw 9 23 #x8C))                         ; CONFIG_LOAD = 1
    (emit (a64-ldrw 9 23 #x88))
    (emit (a64-strw 9 20 +mb-i2c2-clr-stat+))           ; 1
    (emit (a64-ldrw 9 23 #x68))
    (emit (a64-strw 9 20 +mb-i2c2-istat+))              ; #x802
    (emit-imm32 9 #x800)
    (emit (a64-strw 9 23 #x68))                         ; W1C bus clear done

    ;; I2C3 (#x7000C500): normal-mode NOACK + GIC SPI 92 (INTID 124 -> ISPENDR[3] bit 28)
    (emit-imm32 23 +i2c3+)
    (emit-imm32 9 #x24)
    (emit (a64-strw 9 23 #x04))                         ; CMD_ADDR0
    (emit-imm32 9 #x200)
    (emit (a64-strw 9 23 #x00))                         ; CNFG = NORMAL_MODE_GO
    (emit (a64-ldrw 9 23 #x00))
    (emit (a64-strw 9 20 +mb-i2c3-cnfg+))               ; 0 (self-cleared)
    (emit (a64-ldrw 9 23 #x1C))
    (emit (a64-strw 9 20 +mb-i2c3-stat+))               ; 1 (NOACK)
    (emit (a64-ldrw 9 23 #x68))
    (emit (a64-strw 9 20 +mb-i2c3-istat+))              ; #x0A (NOACK|TFIFO_DATA_REQ)
    (emit-imm32 9 8)
    (emit (a64-strw 9 23 #x64))                         ; INTERRUPT_MASK = NOACK
    (emit-read-mask-mb (+ +gicd+ #x20C) #x10000000 +mb-i2c3-gic-hit+)
    (emit-imm32 23 +i2c3+)
    (emit-imm32 9 8)
    (emit (a64-strw 9 23 #x68))                         ; W1C NOACK
    (emit-read-mask-mb (+ +gicd+ #x20C) #x10000000 +mb-i2c3-gic-clr+)

    ;; I2C4 (#x7000C700): INTERRUPT_SET / W1C
    (emit-imm32 23 +i2c4+)
    (emit-imm32 9 #x40)
    (emit (a64-strw 9 23 #x78))                         ; INTERRUPT_SET = all packets complete
    (emit (a64-ldrw 9 23 #x68))
    (emit (a64-strw 9 20 +mb-i2c4-istat-set+))          ; #x42
    (emit-imm32 9 #x40)
    (emit (a64-strw 9 23 #x68))                         ; W1C bit 6
    (emit (a64-ldrw 9 23 #x68))
    (emit (a64-strw 9 20 +mb-i2c4-istat-clr+))          ; #x02

    ;; I2C6 (#x7000D100): reset CLK_DIVISOR/FIFO_STATUS, CMD_ADDR0 R/W, CONFIG_LOAD self-clear
    (emit-imm32 23 +i2c6+)
    (emit (a64-ldrw 9 23 #x6C))
    (emit (a64-strw 9 20 +mb-i2c6-clkdiv+))             ; #x00190001
    (emit (a64-ldrw 9 23 #x60))
    (emit (a64-strw 9 20 +mb-i2c6-fstat+))              ; #x80
    (emit-imm32 9 #x5A)
    (emit (a64-strw 9 23 #x04))
    (emit (a64-ldrw 9 23 #x04))
    (emit (a64-strw 9 20 +mb-i2c6-addr0+))              ; #x5A
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x8C))
    (emit (a64-ldrw 9 23 #x8C))
    (emit (a64-strw 9 20 +mb-i2c6-cfgload+))            ; 0

    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-p0-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not0 (a64-b-ne (ash (- lbl b-not0) -2)))))

  ;; Pillar 2 (Core 1): SPI2/3/4 + UART-B/C/D
  (emit (a64-cmp-w-imm 19 1))
  (let ((b-not1 *emit-pc*))
    (emit 0)
    ;; SPI2 (#x7000D600): reset COMMAND & FIFO_STATUS
    (emit-imm32 23 +spi2+)
    (emit (a64-ldrw 9 23 #x00))
    (emit (a64-strw 9 20 +mb-spi2-cmd+))                ; #x43D00000
    (emit (a64-ldrw 9 23 #x14))
    (emit (a64-strw 9 20 +mb-spi2-fstat+))              ; #x00400005

    ;; SPI3 (#x7000D800): master PIO 1-byte transfer + GIC SPI 83 (INTID 115 -> ISPENDR[3] bit 19)
    (emit-imm32 23 +spi3+)
    (emit-imm32 9 0)
    (emit (a64-strw 9 23 #x24))                         ; DMA_BLK_SIZE = 0 (1 packet)
    (emit-imm32 9 #x10000000)
    (emit (a64-strw 9 23 #x20))                         ; DMA_CTL = IE_TX
    (emit-imm32 9 #xA5)
    (emit (a64-strw 9 23 #x108))                        ; TX_FIFO
    (emit-imm32 9 #xC0001807)
    (emit (a64-strw 9 23 #x00))                         ; COMMAND = PIO|M/S|Rx_EN|Tx_EN|BIT_LEN=7
    (emit (a64-ldrw 9 23 #x00))
    (emit (a64-strw 9 20 +mb-spi3-cmd+))                ; #x40001807 (PIO cleared)
    (emit (a64-ldrw 9 23 #x10))
    (emit (a64-strw 9 20 +mb-spi3-tstat+))              ; #x40FF0001 (RDY|SLV_IDLE|BLOCK_COUNT=1)
    (emit-read-mask-mb (+ +gicd+ #x20C) #x00080000 +mb-spi3-gic-hit+)
    (emit-imm32 23 +spi3+)
    (emit-imm32 9 #x40000000)
    (emit (a64-strw 9 23 #x10))                         ; W1C RDY
    (emit (a64-ldrw 9 23 #x10))
    (emit (a64-strw 9 20 +mb-spi3-tstat-clr+))          ; #x00000001
    (emit-read-mask-mb (+ +gicd+ #x20C) #x00080000 +mb-spi3-gic-clr+)

    ;; SPI4 (#x7000DA00): reset TIMING_REG2 & SPARE_CTLR
    (emit-imm32 23 +spi4+)
    (emit (a64-ldrw 9 23 #x0C))
    (emit (a64-strw 9 20 +mb-spi4-treg2+))              ; #x20202020
    (emit (a64-ldrw 9 23 #x190))
    (emit (a64-strw 9 20 +mb-spi4-spare+))              ; #x0FFF0000

    ;; UART-B (#x70006040): SPR R/W + LSR idle
    (emit-imm32 23 +uartb+)
    (emit-imm32 9 #x5B)
    (emit (a64-strw 9 23 #x1C))
    (emit (a64-ldrw 9 23 #x1C))
    (emit (a64-strw 9 20 +mb-uartb-spr+))               ; #x5B
    (emit (a64-ldrw 9 23 #x14))
    (emit (a64-strw 9 20 +mb-uartb-lsr+))               ; #x260

    ;; UART-C (#x70006200): FIFO enable + loopback TX/RX/LSR
    (emit-imm32 23 +uartc+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x08))                         ; FCR = EN_FIFO
    (emit-imm32 9 #x10)
    (emit (a64-strw 9 23 #x10))                         ; MCR = LOOPBK
    (emit-imm32 9 #x43)
    (emit (a64-strw 9 23 #x00))                         ; THR = 'C'
    (emit (a64-ldrw 9 23 #x14))
    (emit (a64-strw 9 20 +mb-uartc-lsr+))               ; #x61
    (emit (a64-ldrw 9 23 #x00))
    (emit (a64-strw 9 20 +mb-uartc-rbr+))               ; #x43

    ;; UART-D (#x70006300): SPR R/W + loopback TX/RX
    (emit-imm32 23 +uartd+)
    (emit-imm32 9 #x7D)
    (emit (a64-strw 9 23 #x1C))
    (emit (a64-ldrw 9 23 #x1C))
    (emit (a64-strw 9 20 +mb-uartd-spr+))               ; #x7D
    (emit-imm32 9 #x10)
    (emit (a64-strw 9 23 #x10))                         ; MCR = LOOPBK
    (emit-imm32 9 #x58)
    (emit (a64-strw 9 23 #x00))                         ; THR = 'X'
    (emit (a64-ldrw 9 23 #x00))
    (emit (a64-strw 9 20 +mb-uartd-rbr+))               ; #x58

    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-p1-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not1 (a64-b-ne (ash (- lbl b-not1) -2)))))

  ;; Pillar 3 (Core 2): SDMMC2/3 + FLOW_CTLR + AHB/SB
  (emit (a64-cmp-w-imm 19 2))
  (let ((b-not2 *emit-pc*))
    (emit 0)
    ;; SDMMC2 (#x700B0200): caps, version, AUTO_CAL self-clear & status
    (emit-imm32 23 +sdmmc2+)
    (emit (a64-ldrw 9 23 #x40))
    (emit (a64-strw 9 20 +mb-sd2-cap+))                 ; #x376CD08C
    (emit (a64-ldrw 9 23 #x44))
    (emit (a64-strw 9 20 +mb-sd2-caphi+))               ; #x10002F73
    (emit (a64-ldrw 9 23 #xFC))
    (emit (a64-strw 9 20 +mb-sd2-ver+))                 ; #x03030000
    (emit-imm32 9 #x80000000)
    (emit (a64-strw 9 23 #x1E4))                        ; AUTO_CAL_CONFIG START
    (emit (a64-ldrw 9 23 #x1E4))
    (emit (a64-strw 9 20 +mb-sd2-acal-cfg+))            ; 0
    (emit (a64-ldrw 9 23 #x1EC))
    (emit (a64-strw 9 20 +mb-sd2-acal-sta+))            ; #x1010

    ;; SDMMC3 (#x700B0400): caps, DLLCAL self-clear & status
    (emit-imm32 23 +sdmmc3+)
    (emit (a64-ldrw 9 23 #x40))
    (emit (a64-strw 9 20 +mb-sd3-cap+))                 ; #x376CD08C
    (emit-imm32 9 #x80000000)
    (emit (a64-strw 9 23 #x1B0))                        ; DLLCAL_CFG CALIBRATE
    (emit (a64-ldrw 9 23 #x1B0))
    (emit (a64-strw 9 20 +mb-sd3-dll-cfg+))             ; 0
    (emit (a64-ldrw 9 23 #x1BC))
    (emit (a64-strw 9 20 +mb-sd3-dll-sta+))             ; 0

    ;; FLOW_CTLR (#x60007000): RAM_REPAIR DONE, COP halt latch, CPU2_CSR R/W
    (emit-imm32 23 +flow+)
    (emit (a64-ldrw 9 23 #x40))
    (emit (a64-strw 9 20 +mb-flow-repair+))             ; 3
    (emit (a64-ldrw 9 23 #x04))
    (emit (a64-strw 9 20 +mb-flow-cop-halt+))           ; #x40000000
    (emit-imm32 9 5)
    (emit (a64-strw 9 23 #x20))                         ; CPU2_CSR
    (emit (a64-ldrw 9 23 #x20))
    (emit (a64-strw 9 20 +mb-flow-cpu2-csr+))           ; 5

    ;; SB / AHB_ARBC window (#x6000C000..#x6000C7FF)
    (emit-imm32 23 +sb+)
    (emit (a64-ldrw 9 23 #x30))
    (emit (a64-strw 9 20 +mb-sb-rst-lo+))               ; #x7C010000
    (emit-imm32 23 +ahb+)
    (emit-imm32 9 #x2440C004)
    (emit (a64-strw 9 23 #x04))
    (emit (a64-ldrw 9 23 #x04))
    (emit (a64-strw 9 20 +mb-ahb-spare+))               ; #x2440C004

    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-p2-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not2 (a64-b-ne (ash (- lbl b-not2) -2)))))

  ;; Pillar 4 (Core 3): Multi-bank GPIO (GPIO2/4/8) + TMR/WDT0/RTC
  (emit (a64-cmp-w-imm 19 3))
  (let ((b-not3 *emit-pc*))
    (emit 0)
    ;; GPIO bank 1 (GPIO2, +0x100): plain CNF/OE/OUT/IN
    (emit-imm32 23 +gpio+)
    (emit-imm32 9 #x55)
    (emit (a64-strw 9 23 #x100))                        ; CNF
    (emit (a64-strw 9 23 #x110))                        ; OE
    (emit-imm32 9 #x11)
    (emit (a64-strw 9 23 #x120))                        ; OUT
    (emit (a64-ldrw 9 23 #x130))                        ; IN
    (emit (a64-strw 9 20 +mb-gpio2-in+))                ; #x11
    ;; GPIO bank 3 (GPIO4, +0x300): masked CNF (+0x380)
    (emit-imm32 9 #x0F0A)
    (emit (a64-strw 9 23 #x380))
    (emit (a64-ldrw 9 23 #x300))
    (emit (a64-strw 9 20 +mb-gpio4-cnf+))               ; #x0A
    ;; GPIO bank 7 (GPIO8, +0x700): plain CNF/OE/OUT/IN
    (emit-imm32 9 #xAA)
    (emit (a64-strw 9 23 #x700))                        ; CNF
    (emit (a64-strw 9 23 #x710))                        ; OE
    (emit-imm32 9 #x22)
    (emit (a64-strw 9 23 #x720))                        ; OUT
    (emit (a64-ldrw 9 23 #x730))                        ; IN
    (emit (a64-strw 9 20 +mb-gpio8-in+))                ; #x22

    ;; TMR (#x60005000): TMRUS_CNTR_1US & TMR2 PTV/PCR
    (emit-imm32 23 +tmr+)
    (emit (a64-ldrw 9 23 #x10))
    (emit (a64-strw 9 20 +mb-tmr-us+))                  ; > 0
    (emit-imm32 9 #x80100000)
    (emit (a64-strw 9 23 #x50))                         ; TMR2_PTV
    (emit (a64-ldrw 9 23 #x50))
    (emit (a64-strw 9 20 +mb-tmr2-ptv+))                ; #x80100000
    (emit (a64-ldrw 9 23 #x54))
    (emit (a64-strw 9 20 +mb-tmr2-pcr+))                ; 1..#x100000

    ;; WDT0 (#x60005100): CFG/START/UNLOCK/DISABLE
    (emit-imm32 9 #x31)
    (emit (a64-strw 9 23 #x100))                        ; WDT0_CFG
    (emit (a64-ldrw 9 23 #x100))
    (emit (a64-strw 9 20 +mb-wdt0-cfg+))                ; #x31
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x108))                        ; WDT0_CMD = START
    (emit (a64-ldrw 9 23 #x104))
    (emit (a64-strw 9 20 +mb-wdt0-stat-on+))            ; #x31
    (emit-imm32 9 #xC45A)
    (emit (a64-strw 9 23 #x10C))                        ; WDT0_UNLOCK
    (emit-imm32 9 2)
    (emit (a64-strw 9 23 #x108))                        ; WDT0_CMD = DISABLE
    (emit (a64-ldrw 9 23 #x104))
    (emit (a64-strw 9 20 +mb-wdt0-stat-off+))           ; 0

    ;; RTC (#x7000E000): BUSY/SECONDS/SEC_ALARM0/SHADOW + GIC SPI 2 (INTID 34 -> ISPENDR[1] bit 2)
    (emit-imm32 23 +rtc+)
    (emit (a64-ldrw 9 23 #x04))
    (emit (a64-strw 9 20 +mb-rtc-busy+))                ; 0
    (emit-imm32 9 #x1000)
    (emit (a64-strw 9 23 #x08))                         ; SECONDS = #x1000
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x28))                         ; INTR_MASK = SEC_ALARM0
    (emit-imm32 9 #x1000)
    (emit (a64-strw 9 23 #x14))                         ; SEC_ALARM0 = #x1000 -> fires now
    (emit (a64-ldrw 9 23 #x2C))
    (emit (a64-strw 9 20 +mb-rtc-istat-hit+))           ; 1
    (emit (a64-ldrw 9 23 #x10))                         ; read MILLI_SECONDS to latch SHADOW_SECONDS
    (emit (a64-ldrw 9 23 #x0C))
    (emit (a64-strw 9 20 +mb-rtc-shadow+))              ; #x1000
    (emit-read-mask-mb (+ +gicd+ #x204) #x00000004 +mb-rtc-gic-hit+)
    (emit-imm32 23 +rtc+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x2C))                         ; W1C INTR_STATUS
    (emit (a64-ldrw 9 23 #x2C))
    (emit (a64-strw 9 20 +mb-rtc-istat-clr+))           ; 0
    (emit-read-mask-mb (+ +gicd+ #x204) #x00000004 +mb-rtc-gic-clr+)

    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-p3-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not3 (a64-b-ne (ash (- lbl b-not3) -2)))))

  ;; Wait for all 4 pillars before dropping to EL0t
  (emit-wait-eq 20 +mb-p0-done+ 1)
  (emit-wait-eq 20 +mb-p1-done+ 1)
  (emit-wait-eq 20 +mb-p2-done+ 1)
  (emit-wait-eq 20 +mb-p3-done+ 1)

  ;; Drop to EL0t with core_id in X19 (no MPIDR_EL1 read in EL0)
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-msr 3 0 4 1 0 0))                          ; SP_EL0
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; Lower-EL AArch64 Sync handler: SVC #0x7F completion barrier
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 27))                         ; X27 = ESR_EL1
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 19 2))
  (emit (a64-mrs 3 0 4 0 0 29))                         ; X29 = SPSR_EL1
  (emit (a64-strw 29 26 +mb-el0-spsr+))
  (emit (a64-strw 27 26 +mb-done-esr+))
  (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
  (emit-atomic-inc 24 27 28)
  (emit (a64-cmp-w-imm 27 4))
  (let ((b-not4 *emit-pc*))
    (emit 0)
    (emit-imm32 24 +pmc+)
    (emit-imm32 27 4)
    (emit (a64-strw 27 24 #x05C))                       ; PMC_SCRATCH3 = 4
    (emit-imm32 27 +done-mark+)
    (emit (a64-strw 27 24 #x060))                       ; PMC_SCRATCH4 = #xD2440000
    (emit-imm32 27 1)
    (emit (a64-strw 27 25 +mb-done-flag+))
    (let ((lbl *emit-pc*)) (patch32 b-not4 (a64-b-ne (ash (- lbl b-not4) -2)))))
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (setq sys.nx.soc::*soc-unmapped* 0)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  ;; Sentinels so 0 values are proven written live
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  (w32 (+ +shared+ +mb-i2c3-cnfg+)     #xDEAD)
  (w32 (+ +shared+ +mb-i2c3-gic-clr+)  #xDEAD)
  (w32 (+ +shared+ +mb-i2c6-cfgload+)  #xDEAD)
  (w32 (+ +shared+ +mb-spi3-gic-clr+)  #xDEAD)
  (w32 (+ +shared+ +mb-sd2-acal-cfg+)  #xDEAD)
  (w32 (+ +shared+ +mb-sd3-dll-cfg+)   #xDEAD)
  (w32 (+ +shared+ +mb-sd3-dll-sta+)   #xDEAD)
  (w32 (+ +shared+ +mb-wdt0-stat-off+) #xDEAD)
  (w32 (+ +shared+ +mb-rtc-busy+)      #xDEAD)
  (w32 (+ +shared+ +mb-rtc-istat-clr+) #xDEAD)
  (w32 (+ +shared+ +mb-rtc-gic-clr+)   #xDEAD)

  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 80000)

  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2 -> EL1h -> EL0t and returned via SVC #0x7F"
         (list (r32-range (+ +shared+ +mb-el3-cur+) 4)
               (r32-range (+ +shared+ +mb-el2-cur+) 4)
               (r32-range (+ +shared+ +mb-el1-cur+) 4)
               (r32-range (+ +shared+ +mb-el0-seen+) 4)
               (mapcar (lambda (s) (logand s #x0FFFFFFF))
                       (r32-range (+ +shared+ +mb-el0-spsr+) 4))
               (r32-range (+ +shared+ +mb-done-esr+) 4))
         (list '(12 12 12 12) '(8 8 8 8) '(4 4 4 4) '(1 1 1 1)
               '(0 0 0 0)
               (list +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+)))

  (check "Pillar 1 (I2C2/3/4/6): bus clear, NOACK + GIC SPI 92 IRQ/clear, IRQ set/W1C, cfgload"
         (list (r32 (+ +shared+ +mb-i2c2-fstat+))
               (r32 (+ +shared+ +mb-i2c2-clr-stat+))
               (r32 (+ +shared+ +mb-i2c2-istat+))
               (r32 (+ +shared+ +mb-i2c3-cnfg+))
               (r32 (+ +shared+ +mb-i2c3-stat+))
               (r32 (+ +shared+ +mb-i2c3-istat+))
               (r32 (+ +shared+ +mb-i2c3-gic-hit+))
               (r32 (+ +shared+ +mb-i2c3-gic-clr+))
               (r32 (+ +shared+ +mb-i2c4-istat-set+))
               (r32 (+ +shared+ +mb-i2c4-istat-clr+))
               (r32 (+ +shared+ +mb-i2c6-clkdiv+))
               (r32 (+ +shared+ +mb-i2c6-fstat+))
               (r32 (+ +shared+ +mb-i2c6-addr0+))
               (r32 (+ +shared+ +mb-i2c6-cfgload+)))
         (list #x80 1 #x802 0 1 #x0A #x10000000 0 #x42 #x02 #x00190001 #x80 #x5A 0))

  (check "Pillar 2 (SPI2/3/4 + UART-B/C/D): PIO + GIC SPI 83 IRQ/clear, SPR/LSR/loopback"
         (list (r32 (+ +shared+ +mb-spi2-cmd+))
               (r32 (+ +shared+ +mb-spi2-fstat+))
               (r32 (+ +shared+ +mb-spi3-cmd+))
               (r32 (+ +shared+ +mb-spi3-tstat+))
               (r32 (+ +shared+ +mb-spi3-gic-hit+))
               (r32 (+ +shared+ +mb-spi3-tstat-clr+))
               (r32 (+ +shared+ +mb-spi3-gic-clr+))
               (r32 (+ +shared+ +mb-spi4-treg2+))
               (r32 (+ +shared+ +mb-spi4-spare+))
               (r32 (+ +shared+ +mb-uartb-spr+))
               (r32 (+ +shared+ +mb-uartb-lsr+))
               (r32 (+ +shared+ +mb-uartc-lsr+))
               (r32 (+ +shared+ +mb-uartc-rbr+))
               (r32 (+ +shared+ +mb-uartd-spr+))
               (r32 (+ +shared+ +mb-uartd-rbr+)))
         (list #x43D00000 #x00400005 #x40001807 #x40FF0001 #x00080000 #x00000001 0
               #x20202020 #x0FFF0000 #x5B #x260 #x61 #x43 #x7D #x58))

  (check "Pillar 3 (SDMMC2/3 + FLOW_CTLR + AHB/SB): caps, cal, flow, reset vec, ahb"
         (list (r32 (+ +shared+ +mb-sd2-cap+))
               (r32 (+ +shared+ +mb-sd2-caphi+))
               (r32 (+ +shared+ +mb-sd2-ver+))
               (r32 (+ +shared+ +mb-sd2-acal-cfg+))
               (r32 (+ +shared+ +mb-sd2-acal-sta+))
               (r32 (+ +shared+ +mb-sd3-cap+))
               (r32 (+ +shared+ +mb-sd3-dll-cfg+))
               (r32 (+ +shared+ +mb-sd3-dll-sta+))
               (r32 (+ +shared+ +mb-flow-repair+))
               (r32 (+ +shared+ +mb-flow-cop-halt+))
               (r32 (+ +shared+ +mb-flow-cpu2-csr+))
               (r32 (+ +shared+ +mb-sb-rst-lo+))
               (r32 (+ +shared+ +mb-ahb-spare+)))
         (list #x376CD08C #x10002F73 #x03030000 0 #x1010 #x376CD08C 0 0
               3 #x40000000 5 +tzram+ #x2440C004))

  (check "Pillar 4 (GPIO2/4/8 + TMR/WDT0/RTC): multi-bank GPIO, live TMR, WDT0, RTC + GIC SPI 2"
         (list (r32 (+ +shared+ +mb-gpio2-in+))
               (r32 (+ +shared+ +mb-gpio4-cnf+))
               (r32 (+ +shared+ +mb-gpio8-in+))
               (> (r32 (+ +shared+ +mb-tmr-us+)) 0)
               (r32 (+ +shared+ +mb-tmr2-ptv+))
               (let ((p (r32 (+ +shared+ +mb-tmr2-pcr+)))) (and (> p 0) (<= p #x100000)))
               (r32 (+ +shared+ +mb-wdt0-cfg+))
               (r32 (+ +shared+ +mb-wdt0-stat-on+))
               (r32 (+ +shared+ +mb-wdt0-stat-off+))
               (r32 (+ +shared+ +mb-rtc-busy+))
               (r32 (+ +shared+ +mb-rtc-istat-hit+))
               (r32 (+ +shared+ +mb-rtc-shadow+))
               (r32 (+ +shared+ +mb-rtc-gic-hit+))
               (r32 (+ +shared+ +mb-rtc-istat-clr+))
               (r32 (+ +shared+ +mb-rtc-gic-clr+)))
         (list #x11 #x0A #x22 t #x80100000 t #x31 #x31 0 0 1 #x1000 4 0 0))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               sys.nx.soc::*soc-unmapped*)
         (list 1 4 +done-mark+ 0 0))

  (format t "nx_coldboot_smp4_soc_multibus_i2c_spi_uart_sdmmc_slice244: all passed~%"))

(run-test)
