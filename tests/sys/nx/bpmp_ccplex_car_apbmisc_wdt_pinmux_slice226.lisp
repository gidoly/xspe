;;;; bpmp_ccplex_car_apbmisc_wdt_pinmux_slice226.lisp - Slice 226: Dual-Processor BPMP
;;;;   (ARM7TDMI) + CCPLEX (AArch64) Hardware Integration over Tegra X1 APB_MISC (GP_HIDREV),
;;;;   CLK_RST / CAR (PLLC/PLLX lock & CLK_OUT_ENB_L SET/CLR), PINMUX (sticky LOCK bit 7),
;;;;   and WDT0 (Watchdog Timer start, locked disable rejection, unlock+disable):
;;;;   - Stage 1 (BPMP ARM7TDMI live code in IRAM +iram-code+ = #x40010000):
;;;;     1) Attempts write to read-only APB_MISC_GP_HIDREV (#x70000804), reads back #x00022110
;;;;        (chip ID #x21, T210), mirrors to IRAM mailbox and PMC_SCRATCH0.
;;;;     2) Enables CLK_RST PLLC_BASE (#x60006080) and PLLX_BASE (#x600060E0), reads back both
;;;;        with LOCK (bit 27) asserted, sets CLK_OUT_ENB_L bits via CLK_ENB_L_SET (#x60006320),
;;;;        mirrors PLL/clock readbacks to IRAM mailbox and PLLX_BASE to PMC_SCRATCH1.
;;;;     3) Configures PINMUX pad (#x70003004) with LOCK (bit 7) set (#x000000D4), mirrors to
;;;;        IRAM mailbox.
;;;;     4) Configures WDT0_CONFIG (#x60005100) without reset bits, starts counter via
;;;;        WDT0_COMMAND (#x60005108) = 1, mirrors WDT0_STATUS (#x00000051) to mailbox and
;;;;        PMC_SCRATCH2. Writes mailbox magic #xB226C0DE.
;;;;     5) Runs FLOW_CTLR_RAM_REPAIR, powers on CRAIL/C0NC/CE0 via PMC_PWRGATE_TOGGLE,
;;;;        programs SB_AA64_RESET_LOW/HIGH (#x6000C230/#x6000C234) to +tzram+ | 1,
;;;;        releases CCPLEX Core 0 via CAR RST_CPUG_CMPLX_CLR (#x60006454), and halts
;;;;        COP via FLOW_CTLR_HALT_COP_EVENTS (#x60007004).
;;;;   - Stage 2 (CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+ = #x7C010000):
;;;;     1) Independently reads APB_MISC_GP_HIDREV, PLLC_BASE, PLLX_BASE, and CLK_OUT_ENB_L,
;;;;        then clears one clock enable bit via CLK_ENB_L_CLR (#x60006324) and verifies.
;;;;     2) Attempts to overwrite locked PINMUX pad (#x70003004) with 0 and reads back to
;;;;        confirm sticky LOCK preserves #x000000D4.
;;;;     3) Reads WDT0_CONFIG and WDT0_STATUS, attempts locked disable (COMMAND=2 without
;;;;        unlock), confirms still enabled, then writes UNLOCK_PATTERN (#xC45A) + COMMAND=2
;;;;        to cleanly disable WDT0 without resetting the SoC.
;;;;     4) Reads PMC_SCRATCH0..2 and mailbox magic into +shared+, writes ack #xC226ACCA to
;;;;        PMC_SCRATCH3 and completion marker #xD2260000 to PMC_SCRATCH4.
;;;;   - Stage 3 (Verification):
;;;;     1) Verify BPMP and CCPLEX executed live code and BPMP halted.
;;;;     2) Verify APB_MISC_GP_HIDREV read-only Tegra X1 chip ID (#x21) across processors.
;;;;     3) Verify CLK_RST PLLC/PLLX lock bits and CLK_OUT_ENB_L SET/CLR behavior.
;;;;     4) Verify PINMUX sticky-1 LOCK bit preserves configuration across processors.
;;;;     5) Verify WDT0 start, locked disable rejection, unlock+disable, and no PMC reset.
;;;;     6) Verify IRAM mailbox magic, PMC_SCRATCH0..4 handoff, and *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-bpmp-ccplex-car-apbmisc-wdt-pinmux-slice226
  (:use :cl :core :lib :dev.soc.tegra
        :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-bpmp-ccplex-car-apbmisc-wdt-pinmux-slice226)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+            #xFFFFFFFF)
(defconstant +iram-code+      #x40010000)
(defconstant +iram-lit+       #x40010800)
(defconstant +iram-mbox+      #x4001F000)
(defconstant +tmr+            #x60005000)
(defconstant +car+            #x60006000)
(defconstant +flow+           #x60007000)
(defconstant +sb+             #x6000C200)
(defconstant +apb-misc+       #x70000000)
(defconstant +pinmux+         #x70003000)
(defconstant +pmc+            #x7000E400)
(defconstant +tzram+          #x7C010000)

;; DRAM layout
(defconstant +shared+         #x80020000)

(defconstant +mbox-magic+     #xB226C0DE)
(defconstant +ack-token+      #xC226ACCA)
(defconstant +done-mark+      #xD2260000)

(defconstant +hidrev-want+    (logior (ash 2 16) (ash #x21 8) (ash 1 4))) ; #x00022110
(defconstant +pllc-cfg+       #x40001002)
(defconstant +pllc-want+      #x48001002) ; ENABLE (bit 30) + LOCK (bit 27)
(defconstant +pllx-cfg+       #x40002002)
(defconstant +pllx-want+      #x48002002) ; ENABLE (bit 30) + LOCK (bit 27)
(defconstant +clk-enb-set+    #x000000C0) ; bits 6 and 7
(defconstant +clk-enb-clr+    #x00000040) ; clear bit 6
(defconstant +clk-enb-after+  #x00000080) ; bit 7 remains set

(defconstant +pinmux-off+     #x004)
(defconstant +pinmux-val+     #x000000D4) ; LOCK (bit 7) + pad config

(defconstant +wdt0-cfg-val+   #x00000051) ; TMR_SRC=1, PERIOD=5, no reset bits
(defconstant +wdt0-st-on+     #x00000051) ; ENABLED=1, CURRENT_COUNT=5
(defconstant +wdt-unlock-key+ #xC45A)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

;; ARM7TDMI instruction encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-b (off)
  (declare (type fixnum off))
  (logior #x14000000 (logand (ash off -2) #x03FFFFFF)))

;; Emitters
(defvar *emit-pc* 0)
(declaim (type u64 *emit-pc*))

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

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

(defun emit-mmio-w32 (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 9 val)
  (emit (a64-strw 9 base-reg off)))

(defun emit-bpmp-store-lit (addr-idx val-idx)
  (declare (type u32 addr-idx val-idx))
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 0 (* 4 val-idx)))
  (emit (arm-str 2 1 0)))

(defun emit-bpmp-copy-reg (src-addr-idx dst-base-reg dst-off)
  (declare (type u32 src-addr-idx dst-base-reg dst-off))
  (emit (arm-ldr 1 0 (* 4 src-addr-idx)))
  (emit (arm-ldr 2 1 0))
  (emit (arm-str 2 dst-base-reg dst-off)))

(defun put-bpmp-lits (vals)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* 4 i)) v)
      (setq i (+ i 1)))))

;; Stage 1: BPMP ARM7TDMI live code in IRAM
(defun emit-bpmp-program ()
  (put-bpmp-lits (list +iram-mbox+                      ; 0: IRAM mailbox base
                       (+ +apb-misc+ #x804)             ; 1: APB_MISC_GP_HIDREV
                       #xDEADBEEF                       ; 2: write test against RO HIDREV
                       (+ +pmc+ #x050)                  ; 3: PMC_SCRATCH0
                       (+ +car+ #x080)                  ; 4: PLLC_BASE
                       +pllc-cfg+                       ; 5: PLLC enable + dividers
                       (+ +car+ #x0E0)                  ; 6: PLLX_BASE
                       +pllx-cfg+                       ; 7: PLLX enable + dividers
                       (+ +pmc+ #x054)                  ; 8: PMC_SCRATCH1
                       (+ +car+ #x320)                  ; 9: CLK_ENB_L_SET
                       +clk-enb-set+                    ; 10: #x000000C0
                       (+ +car+ #x010)                  ; 11: CLK_OUT_ENB_L
                       (+ +pinmux+ +pinmux-off+)        ; 12: PINMUX pad #x70003004
                       +pinmux-val+                     ; 13: #x000000D4 (LOCK bit 7 set)
                       (+ +tmr+ #x100)                  ; 14: WDT0_CONFIG
                       +wdt0-cfg-val+                   ; 15: #x00000051 (no reset bits)
                       (+ +tmr+ #x108)                  ; 16: WDT0_COMMAND
                       1                                ; 17: START_COUNTER
                       (+ +tmr+ #x104)                  ; 18: WDT0_STATUS
                       (+ +pmc+ #x058)                  ; 19: PMC_SCRATCH2
                       +mbox-magic+                     ; 20: mailbox magic
                       (+ +flow+ #x40)                  ; 21: FLOW_CTLR_RAM_REPAIR
                       1                                ; 22: RAM_REPAIR enable
                       (+ +pmc+ #x30)                   ; 23: PMC_PWRGATE_TOGGLE
                       #x100                            ; 24: CRAIL (0)
                       #x10F                            ; 25: C0NC (15)
                       #x10E                            ; 26: CE0 (14)
                       (+ +sb+ #x30)                    ; 27: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)               ; 28: TZRAM | 1
                       (+ +sb+ #x34)                    ; 29: SB_AA64_RESET_HIGH
                       0                                ; 30: 0
                       (+ +car+ #x454)                  ; 31: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 32: release Core 0
                       (+ +flow+ #x04)                  ; 33: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 34: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800), R4 = +iram-mbox+ (#x4001F000)
  (emit #xE3A00101)                                     ; MOV R0, #0x40000000
  (emit #xE3800801)                                     ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                     ; ORR R0, R0, #0x00000800
  (emit (arm-ldr 4 0 (* 4 0)))                          ; R4 = +iram-mbox+
  ;; 1) Test RO APB_MISC_GP_HIDREV and mirror to mailbox + PMC_SCRATCH0
  (emit-bpmp-store-lit 1 2)                             ; attempted write to RO HIDREV
  (emit-bpmp-copy-reg 1 4 #x00)                         ; mbox[0x00] = GP_HIDREV
  (emit (arm-ldr 1 0 (* 4 3)))                          ; R1 = PMC_SCRATCH0
  (emit (arm-ldr 2 4 #x00))
  (emit (arm-str 2 1 0))                                ; SCRATCH0 = GP_HIDREV
  ;; 2) Enable PLLC/PLLX, read back with LOCK bit 27, set CLK_OUT_ENB_L bits
  (emit-bpmp-store-lit 4 5)                             ; PLLC_BASE = +pllc-cfg+
  (emit-bpmp-copy-reg 4 4 #x04)                         ; mbox[0x04] = PLLC_BASE (expect LOCK)
  (emit-bpmp-store-lit 6 7)                             ; PLLX_BASE = +pllx-cfg+
  (emit-bpmp-copy-reg 6 4 #x08)                         ; mbox[0x08] = PLLX_BASE (expect LOCK)
  (emit (arm-ldr 1 0 (* 4 8)))                          ; R1 = PMC_SCRATCH1
  (emit (arm-ldr 2 4 #x08))
  (emit (arm-str 2 1 0))                                ; SCRATCH1 = PLLX_BASE
  (emit-bpmp-store-lit 9 10)                            ; CLK_ENB_L_SET = #xC0
  (emit-bpmp-copy-reg 11 4 #x0C)                        ; mbox[0x0C] = CLK_OUT_ENB_L
  ;; 3) Configure PINMUX pad with sticky LOCK bit 7 set
  (emit-bpmp-store-lit 12 13)                           ; PINMUX[0x004] = #xD4
  (emit-bpmp-copy-reg 12 4 #x10)                        ; mbox[0x10] = PINMUX[0x004]
  ;; 4) Program and start WDT0 without reset bits
  (emit-bpmp-store-lit 14 15)                           ; WDT0_CONFIG = #x51
  (emit-bpmp-store-lit 16 17)                           ; WDT0_COMMAND = START_COUNTER (1)
  (emit-bpmp-copy-reg 18 4 #x14)                        ; mbox[0x14] = WDT0_STATUS
  (emit (arm-ldr 1 0 (* 4 19)))                         ; R1 = PMC_SCRATCH2
  (emit (arm-ldr 2 4 #x14))
  (emit (arm-str 2 1 0))                                ; SCRATCH2 = WDT0_STATUS
  (emit (arm-ldr 2 0 (* 4 20)))
  (emit (arm-str 2 4 #x1C))                             ; mbox[0x1C] = magic
  ;; 5) Bring up CCPLEX Core 0 via FLOW_CTLR, PMC, SB, and CAR
  (emit-bpmp-store-lit 21 22)                           ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-bpmp-store-lit 23 24)                           ; power on CRAIL
  (emit-bpmp-store-lit 23 25)                           ; power on C0NC
  (emit-bpmp-store-lit 23 26)                           ; power on CE0
  (emit-bpmp-store-lit 27 28)                           ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-bpmp-store-lit 29 30)                           ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 31 32)                           ; CAR RST_CPUG_CMPLX_CLR = release Core 0
  ;; Halt BPMP via FLOW_CTLR_HALT_COP_EVENTS
  (emit-bpmp-store-lit 33 34)                           ; HALT_COP_EVENTS = #x40000000
  (emit +arm-b-self+))

;; Stage 2: CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+
(defun emit-core0-el3 ()
  (emit-at +tzram+)
  (emit-imm32 19 +pmc+)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +iram-mbox+)
  (emit-imm32 22 +apb-misc+)
  (emit-imm32 23 +car+)
  (emit-imm32 24 +pinmux+)
  (emit-imm32 25 +tmr+)
  ;; 1) Read APB_MISC_GP_HIDREV and CLK_RST PLLs / CLK_OUT_ENB_L (then CLR bit 6)
  (emit (a64-ldrw 2 22 #x804)) (emit (a64-strw 2 20 #x00)) ; shared[0x00] = GP_HIDREV
  (emit (a64-ldrw 2 23 #x080)) (emit (a64-strw 2 20 #x04)) ; shared[0x04] = PLLC_BASE
  (emit (a64-ldrw 2 23 #x0E0)) (emit (a64-strw 2 20 #x08)) ; shared[0x08] = PLLX_BASE
  (emit (a64-ldrw 2 23 #x010)) (emit (a64-strw 2 20 #x0C)) ; shared[0x0C] = CLK_OUT_ENB_L before CLR
  (emit-mmio-w32 23 #x324 +clk-enb-clr+)                   ; CLK_ENB_L_CLR = #x40
  (emit (a64-ldrw 2 23 #x010)) (emit (a64-strw 2 20 #x10)) ; shared[0x10] = CLK_OUT_ENB_L after CLR
  ;; 2) Attempt overwrite of locked PINMUX pad and read back
  (emit-mmio-w32 24 +pinmux-off+ 0)                        ; ignored because LOCK (bit 7) is set
  (emit (a64-ldrw 2 24 +pinmux-off+))
  (emit (a64-strw 2 20 #x14))                              ; shared[0x14] = PINMUX[0x004]
  ;; 3) Verify WDT0 config, status, locked disable rejection, and unlock+disable
  (emit (a64-ldrw 2 25 #x100)) (emit (a64-strw 2 20 #x18)) ; shared[0x18] = WDT0_CONFIG
  (emit (a64-ldrw 2 25 #x104)) (emit (a64-strw 2 20 #x1C)) ; shared[0x1C] = WDT0_STATUS (enabled)
  (emit-mmio-w32 25 #x108 2)                               ; DISABLE_COUNTER without unlock (ignored)
  (emit (a64-ldrw 2 25 #x104)) (emit (a64-strw 2 20 #x20)) ; shared[0x20] = WDT0_STATUS (still enabled)
  (emit-mmio-w32 25 #x10C +wdt-unlock-key+)                ; UNLOCK_PATTERN = #xC45A
  (emit-mmio-w32 25 #x108 2)                               ; DISABLE_COUNTER (now succeeds)
  (emit (a64-ldrw 2 25 #x104)) (emit (a64-strw 2 20 #x24)) ; shared[0x24] = WDT0_STATUS (0)
  ;; 4) Read PMC_SCRATCH0..2 and mailbox magic from CCPLEX side
  (emit (a64-ldrw 2 19 #x050)) (emit (a64-strw 2 20 #x28)) ; shared[0x28] = PMC_SCRATCH0
  (emit (a64-ldrw 2 19 #x054)) (emit (a64-strw 2 20 #x2C)) ; shared[0x2C] = PMC_SCRATCH1
  (emit (a64-ldrw 2 19 #x058)) (emit (a64-strw 2 20 #x30)) ; shared[0x30] = PMC_SCRATCH2
  (emit (a64-ldrw 2 21 #x01C)) (emit (a64-strw 2 20 #x34)) ; shared[0x34] = mbox[0x1C] (magic)
  ;; 5) Write ack token and completion marker
  (emit-mmio-w32 19 #x05C +ack-token+)                     ; PMC_SCRATCH3 = ack token
  (emit-mmio-w32 19 #x060 +done-mark+)                     ; PMC_SCRATCH4 = completion marker
  ;; Spin cleanly until test completes
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (emit-bpmp-program)
  (emit-core0-el3)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 2400)
  (let ((c0 (aref *ccplex* 0)))
    (check "BPMP and CCPLEX executed live code and BPMP halted"
           (list (> *bpmp-insns* 0)
                 (> (isa.a64::a64-pc c0) +tzram+)
                 (flow-cop-halted-p))
           '(t t 1))
    (check "APB_MISC GP_HIDREV read-only Tegra X1 chip ID verified"
           (list (r32 (+ +iram-mbox+ #x00))
                 (r32 (+ +shared+ #x00))
                 (r32 (+ +shared+ #x28))
                 (ldb (byte 8 8) (r32 (+ +shared+ #x00))))
           (list +hidrev-want+ +hidrev-want+ +hidrev-want+ #x21))
    (check "CLK_RST PLLC/PLLX lock bits and CLK_OUT_ENB_L SET/CLR verified"
           (list (r32 (+ +iram-mbox+ #x04))
                 (r32 (+ +shared+ #x04))
                 (r32 (+ +iram-mbox+ #x08))
                 (r32 (+ +shared+ #x08))
                 (r32 (+ +shared+ #x2C))
                 (r32 (+ +iram-mbox+ #x0C))
                 (r32 (+ +shared+ #x0C))
                 (r32 (+ +shared+ #x10)))
           (list +pllc-want+ +pllc-want+
                 +pllx-want+ +pllx-want+ +pllx-want+
                 +clk-enb-set+ +clk-enb-set+ +clk-enb-after+))
    (check "PINMUX sticky-1 LOCK bit preserved pad config across processors"
           (list (r32 (+ +iram-mbox+ #x10))
                 (r32 (+ +shared+ #x14)))
           (list +pinmux-val+ +pinmux-val+))
    (check "WDT0 start, locked disable rejection, unlock+disable, no reset"
           (list (r32 (+ +iram-mbox+ #x14))
                 (r32 (+ +shared+ #x30))
                 (r32 (+ +shared+ #x18))
                 (r32 (+ +shared+ #x1C))
                 (r32 (+ +shared+ #x20))
                 (r32 (+ +shared+ #x24))
                 *soc-pmc-reset-req*)
           (list +wdt0-st-on+ +wdt0-st-on+ +wdt0-cfg-val+
                 +wdt0-st-on+ +wdt0-st-on+ 0 0))
    (check "IRAM mailbox magic and PMC_SCRATCH3/4 handoff verified"
           (list (r32 (+ +shared+ #x34))
                 (r32 (+ +pmc+ #x05C))
                 (r32 (+ +pmc+ #x060)))
           (list +mbox-magic+ +ack-token+ +done-mark+))
    (check "no unmapped SoC accesses"
           sys.nx.soc::*soc-unmapped*
           0))
  (format t "nx_bpmp_ccplex_car_apbmisc_wdt_pinmux_slice226: all passed~%"))

(run-test)
