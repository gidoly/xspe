;;;; bpmp_ccplex_i2c1_uart_pwm_dsi_slice229.lisp - Slice 229: Dual-Processor BPMP
;;;;   (ARM7TDMI) + CCPLEX (AArch64) Hardware Integration over Tegra X1 I2C1 (MAX17050 fuel gauge
;;;;   & BQ24193 charger), UART-A (DLL/DLM divisor latch, SPR scratch, LSR), PWM (CSR_0..2),
;;;;   DSI (JDI LAM062M109A panel ID DCS 04h GET_DISPLAY_ID), and MSELECT (CONFIG_0):
;;;;   - Stage 1 (BPMP ARM7TDMI live code in IRAM +iram-code+ = #x40010000):
;;;;     1) Reads MAX17050 RepSOC (reg #x06 = #x6400, 100%) over I2C1 (#x7000C000) normal mode,
;;;;        mirrors to IRAM mailbox and PMC_SCRATCH0; writes BQ24193 (#x6B) reg #x01 = #x1B.
;;;;     2) Programs UART-A (#x70006000) divisor latch (DLL=#x0D, DLM=#x01) under DLAB, clears DLAB,
;;;;        writes SPR=#x5A, mirrors SPR and LSR (#x260) to IRAM mailbox.
;;;;     3) Programs PWM_CSR_0 (#x80010080) and PWM_CSR_1 (#x00020040) at #x7000A000, mirrors
;;;;        PWM_CSR_0 to IRAM mailbox and PMC_SCRATCH1.
;;;;     4) Issues DSI (#x54300000) SET_MAXIMUM_RETURN_PACKET_SIZE(3) + DCS read 04h + HOST trigger
;;;;        + IMM_BTA bus turnaround, mirrors DSI STATUS (3 RX words) to mailbox and PMC_SCRATCH2.
;;;;     5) Writes MSELECT_CONFIG_0 (#x50060000) = #x18000001 and mailbox magic #xB229C0DE.
;;;;     6) Runs FLOW_CTLR_RAM_REPAIR, powers on CRAIL/C0NC/CE0 via PMC_PWRGATE_TOGGLE,
;;;;        programs SB_AA64_RESET_LOW/HIGH (#x6000C230/#x6000C234) to +tzram+ | 1,
;;;;        releases CCPLEX Core 0 via CAR RST_CPUG_CMPLX_CLR (#x60006454), and halts
;;;;        COP via FLOW_CTLR_HALT_COP_EVENTS (#x60007004).
;;;;   - Stage 2 (CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+ = #x7C010000):
;;;;     1) Reads MAX17050 VCELL (reg #x09 = #xD200) and BQ24193 reg #x01 (#x1B) written by BPMP.
;;;;     2) Verifies UART-A DLL/DLM/LSR and updates SPR from #x5A to #xA5.
;;;;     3) Verifies PWM_CSR_0/1 and writes/reads back PWM_CSR_2 (#x80030020).
;;;;     4) Reads 3-word DSI RX FIFO panel ID reply (#x87, #x031C, #x00090010) and empty STATUS (0).
;;;;     5) Verifies MSELECT_CONFIG_0 (#x18000001), PMC_SCRATCH0..2, and mailbox magic.
;;;;     6) Writes ack #xC229ACCA to PMC_SCRATCH3 and completion marker #xD2290000 to PMC_SCRATCH4.
;;;;   - Stage 3 (Verification):
;;;;     1) Verify BPMP and CCPLEX executed live code and BPMP halted.
;;;;     2) Verify I2C1 MAX17050 (RepSOC/VCELL) and BQ24193 cross-processor read/write with ACK.
;;;;     3) Verify UART-A divisor latch, SPR cross-processor handoff, and LSR.
;;;;     4) Verify PWM CSR_0..2 cross-processor configuration.
;;;;     5) Verify DSI JDI LAM062M109A panel ID DCS 04h reply and RX FIFO drain.
;;;;     6) Verify MSELECT_CONFIG_0, IRAM mailbox magic, PMC_SCRATCH0..4, and *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-bpmp-ccplex-i2c1-uart-pwm-dsi-slice229
  (:use :cl :core :lib :dev.soc.tegra
        :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-bpmp-ccplex-i2c1-uart-pwm-dsi-slice229)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+            #xFFFFFFFF)
(defconstant +iram-code+      #x40010000)
(defconstant +iram-lit+       #x40010800)
(defconstant +iram-mbox+      #x4001F000)
(defconstant +mselect+        #x50060000)
(defconstant +dsi+            #x54300000)
(defconstant +car+            #x60006000)
(defconstant +flow+           #x60007000)
(defconstant +sb+             #x6000C200)
(defconstant +uarta+          #x70006000)
(defconstant +pwm+            #x7000A000)
(defconstant +i2c1+           #x7000C000)
(defconstant +pmc+            #x7000E400)
(defconstant +tzram+          #x7C010000)

;; DRAM layout
(defconstant +shared+         #x80020000)

(defconstant +mbox-magic+     #xB229C0DE)
(defconstant +ack-token+      #xC229ACCA)
(defconstant +done-mark+      #xD2290000)

(defconstant +max17050-w+     #x6C)       ; 7-bit #x36 << 1
(defconstant +max17050-r+     #x6D)
(defconstant +bq24193-w+      #xD6)       ; 7-bit #x6B << 1
(defconstant +bq24193-r+      #xD7)
(defconstant +repsoc-want+    #x00006400) ; 100 %
(defconstant +vcell-want+     #x0000D200) ; 4.2 V
(defconstant +bq-reg1-val+    #x1B)
(defconstant +bq-write-word+  #x1B01)     ; byte 0 = reg #x01, byte 1 = val #x1B

(defconstant +uart-dll+       #x0D)
(defconstant +uart-dlm+       #x01)
(defconstant +uart-spr-bpmp+  #x5A)
(defconstant +uart-spr-ccplx+ #xA5)
(defconstant +uart-lsr-idle+  #x260)      ; RX_FIFO_EMPTY | TMTY | THRE

(defconstant +pwm0-val+       #x80010080)
(defconstant +pwm1-val+       #x00020040)
(defconstant +pwm2-val+       #x80030020)

(defconstant +dsi-id-hdr+     #x0000031C) ; DCS long read response (1Ch), len=3
(defconstant +dsi-id-data+    #x00090010) ; JDI LAM062M109A: mfr=10h, ver=00h, mod=09h
(defconstant +mselect-cfg+    #x18000001)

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

(defun emit-bpmp-mirror-mbox-to-lit (mbox-off dst-addr-idx)
  (declare (type u32 mbox-off dst-addr-idx))
  (emit (arm-ldr 1 0 (* 4 dst-addr-idx)))
  (emit (arm-ldr 2 4 mbox-off))
  (emit (arm-str 2 1 0)))

(defun put-bpmp-lits (vals)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* 4 i)) v)
      (setq i (+ i 1)))))

;; Stage 1: BPMP ARM7TDMI live code in IRAM
(defun emit-bpmp-program ()
  (put-bpmp-lits (list +iram-mbox+                      ; 0: IRAM mailbox base
                       (+ +i2c1+ #x04)                  ; 1: I2C1 CMD_ADDR0
                       +max17050-w+                     ; 2: MAX17050 write addr
                       (+ +i2c1+ #x0C)                  ; 3: I2C1 CMD_DATA1
                       #x06                             ; 4: MAX17050 RepSOC reg
                       (+ +i2c1+ #x00)                  ; 5: I2C1 CNFG
                       #x200                            ; 6: NORMAL_MODE_GO write 1 byte
                       +max17050-r+                     ; 7: MAX17050 read addr
                       #x242                            ; 8: NORMAL_MODE_GO read 2 bytes
                       (+ +pmc+ #x050)                  ; 9: PMC_SCRATCH0
                       (+ +i2c1+ #x1C)                  ; 10: I2C1 STATUS
                       +bq24193-w+                      ; 11: BQ24193 write addr
                       +bq-write-word+                  ; 12: reg #x01, val #x1B
                       #x202                            ; 13: NORMAL_MODE_GO write 2 bytes
                       (+ +uarta+ #x0C)                 ; 14: UART-A LCR
                       #x83                             ; 15: DLAB=1, 8N1
                       (+ +uarta+ #x00)                 ; 16: UART-A DLL
                       +uart-dll+                       ; 17: #x0D
                       (+ +uarta+ #x04)                 ; 18: UART-A DLM
                       +uart-dlm+                       ; 19: #x01
                       #x03                             ; 20: DLAB=0, 8N1
                       (+ +uarta+ #x1C)                 ; 21: UART-A SPR
                       +uart-spr-bpmp+                  ; 22: #x5A
                       (+ +uarta+ #x14)                 ; 23: UART-A LSR
                       (+ +pwm+ #x00)                   ; 24: PWM_CSR_0
                       +pwm0-val+                       ; 25: #x80010080
                       (+ +pwm+ #x10)                   ; 26: PWM_CSR_1
                       +pwm1-val+                       ; 27: #x00020040
                       (+ +pmc+ #x054)                  ; 28: PMC_SCRATCH1
                       (+ +dsi+ #x28)                   ; 29: DSI WR_DATA
                       #x00000337                       ; 30: SET_MAX_RET_PKT_SIZE(3)
                       #x00000406                       ; 31: DCS read 04h GET_DISPLAY_ID
                       (+ +dsi+ #x4C)                   ; 32: DSI TRIGGER
                       2                                ; 33: HOST trigger
                       (+ +dsi+ #x3C)                   ; 34: DSI HOST_CONTROL
                       8                                ; 35: IMM_BTA
                       (+ +dsi+ #x54)                   ; 36: DSI STATUS
                       (+ +pmc+ #x058)                  ; 37: PMC_SCRATCH2
                       (+ +mselect+ #x00)               ; 38: MSELECT_CONFIG_0
                       +mselect-cfg+                    ; 39: #x18000001
                       +mbox-magic+                     ; 40: mailbox magic
                       (+ +flow+ #x40)                  ; 41: FLOW_CTLR_RAM_REPAIR
                       1                                ; 42: RAM_REPAIR enable
                       (+ +pmc+ #x30)                   ; 43: PMC_PWRGATE_TOGGLE
                       #x100                            ; 44: CRAIL (0)
                       #x10F                            ; 45: C0NC (15)
                       #x10E                            ; 46: CE0 (14)
                       (+ +sb+ #x30)                    ; 47: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)               ; 48: TZRAM | 1
                       (+ +sb+ #x34)                    ; 49: SB_AA64_RESET_HIGH
                       0                                ; 50: 0
                       (+ +car+ #x454)                  ; 51: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 52: release Core 0
                       (+ +flow+ #x04)                  ; 53: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 54: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800), R4 = +iram-mbox+ (#x4001F000)
  (emit #xE3A00101)                                     ; MOV R0, #0x40000000
  (emit #xE3800801)                                     ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                     ; ORR R0, R0, #0x00000800
  (emit (arm-ldr 4 0 (* 4 0)))                          ; R4 = +iram-mbox+
  ;; 1) I2C1: read MAX17050 RepSOC (reg #x06) and write BQ24193 reg #x01 = #x1B
  (emit-bpmp-store-lit 1 2)                             ; CMD_ADDR0 = MAX17050 write
  (emit-bpmp-store-lit 3 4)                             ; CMD_DATA1 = #x06
  (emit-bpmp-store-lit 5 6)                             ; CNFG = GO write 1 byte
  (emit-bpmp-store-lit 1 7)                             ; CMD_ADDR0 = MAX17050 read
  (emit-bpmp-store-lit 5 8)                             ; CNFG = GO read 2 bytes
  (emit-bpmp-copy-reg 3 4 #x00)                         ; mbox[0x00] = RepSOC
  (emit-bpmp-mirror-mbox-to-lit #x00 9)                 ; PMC_SCRATCH0 = RepSOC
  (emit-bpmp-copy-reg 10 4 #x04)                        ; mbox[0x04] = I2C1 STATUS (MAX17050)
  (emit-bpmp-store-lit 1 11)                            ; CMD_ADDR0 = BQ24193 write
  (emit-bpmp-store-lit 3 12)                            ; CMD_DATA1 = reg #x01, val #x1B
  (emit-bpmp-store-lit 5 13)                            ; CNFG = GO write 2 bytes
  (emit-bpmp-copy-reg 10 4 #x08)                        ; mbox[0x08] = I2C1 STATUS (BQ24193)
  ;; 2) UART-A: divisor latch, scratch register, LSR
  (emit-bpmp-store-lit 14 15)                           ; LCR = #x83 (DLAB=1)
  (emit-bpmp-store-lit 16 17)                           ; DLL = #x0D
  (emit-bpmp-store-lit 18 19)                           ; DLM = #x01
  (emit-bpmp-store-lit 14 20)                           ; LCR = #x03 (DLAB=0)
  (emit-bpmp-store-lit 21 22)                           ; SPR = #x5A
  (emit-bpmp-copy-reg 21 4 #x0C)                        ; mbox[0x0C] = SPR
  (emit-bpmp-copy-reg 23 4 #x10)                        ; mbox[0x10] = LSR
  ;; 3) PWM: configure channels 0 and 1
  (emit-bpmp-store-lit 24 25)                           ; PWM_CSR_0 = #x80010080
  (emit-bpmp-store-lit 26 27)                           ; PWM_CSR_1 = #x00020040
  (emit-bpmp-copy-reg 24 4 #x14)                        ; mbox[0x14] = PWM_CSR_0
  (emit-bpmp-mirror-mbox-to-lit #x14 28)                ; PMC_SCRATCH1 = PWM_CSR_0
  ;; 4) DSI: DCS 04h GET_DISPLAY_ID with IMM_BTA
  (emit-bpmp-store-lit 29 30)                           ; WR_DATA = SET_MAX_RET_PKT_SIZE(3)
  (emit-bpmp-store-lit 29 31)                           ; WR_DATA = DCS read 04h
  (emit-bpmp-store-lit 32 33)                           ; TRIGGER = HOST
  (emit-bpmp-store-lit 34 35)                           ; HOST_CONTROL = IMM_BTA
  (emit-bpmp-copy-reg 36 4 #x18)                        ; mbox[0x18] = DSI STATUS (3)
  (emit-bpmp-mirror-mbox-to-lit #x18 37)                ; PMC_SCRATCH2 = DSI STATUS
  ;; 5) MSELECT_CONFIG_0 and mailbox magic
  (emit-bpmp-store-lit 38 39)                           ; MSELECT_CONFIG_0 = #x18000001
  (emit (arm-ldr 2 0 (* 4 40)))
  (emit (arm-str 2 4 #x1C))                             ; mbox[0x1C] = magic
  ;; 6) Bring up CCPLEX Core 0 via FLOW_CTLR, PMC, SB, and CAR
  (emit-bpmp-store-lit 41 42)                           ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-bpmp-store-lit 43 44)                           ; power on CRAIL
  (emit-bpmp-store-lit 43 45)                           ; power on C0NC
  (emit-bpmp-store-lit 43 46)                           ; power on CE0
  (emit-bpmp-store-lit 47 48)                           ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-bpmp-store-lit 49 50)                           ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 51 52)                           ; CAR RST_CPUG_CMPLX_CLR = release Core 0
  ;; Halt BPMP via FLOW_CTLR_HALT_COP_EVENTS
  (emit-bpmp-store-lit 53 54)                           ; HALT_COP_EVENTS = #x40000000
  (emit +arm-b-self+))

;; Stage 2: CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+
(defun emit-core0-el3 ()
  (emit-at +tzram+)
  (emit-imm32 19 +pmc+)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +iram-mbox+)
  (emit-imm32 22 +i2c1+)
  (emit-imm32 23 +uarta+)
  (emit-imm32 24 +pwm+)
  (emit-imm32 25 +dsi+)
  (emit-imm32 26 +mselect+)
  ;; 1) I2C1: read MAX17050 VCELL (reg #x09) and BQ24193 reg #x01 written by BPMP
  (emit-mmio-w32 22 #x04 +max17050-w+)
  (emit-mmio-w32 22 #x0C #x09)
  (emit-mmio-w32 22 #x00 #x200)
  (emit-mmio-w32 22 #x04 +max17050-r+)
  (emit-mmio-w32 22 #x00 #x242)
  (emit (a64-ldrw 2 22 #x0C)) (emit (a64-strw 2 20 #x00)) ; shared[0x00] = VCELL
  (emit (a64-ldrw 2 22 #x1C)) (emit (a64-strw 2 20 #x04)) ; shared[0x04] = I2C1 STATUS
  (emit-mmio-w32 22 #x04 +bq24193-w+)
  (emit-mmio-w32 22 #x0C #x01)
  (emit-mmio-w32 22 #x00 #x200)
  (emit-mmio-w32 22 #x04 +bq24193-r+)
  (emit-mmio-w32 22 #x00 #x240)
  (emit (a64-ldrw 2 22 #x0C)) (emit (a64-strw 2 20 #x08)) ; shared[0x08] = BQ24193 reg #x01
  (emit (a64-ldrw 2 22 #x1C)) (emit (a64-strw 2 20 #x0C)) ; shared[0x0C] = I2C1 STATUS
  ;; 2) UART-A: verify DLL/DLM/LSR and update SPR #x5A -> #xA5
  (emit-mmio-w32 23 #x0C #x83)                            ; DLAB=1
  (emit (a64-ldrw 2 23 #x00)) (emit (a64-strw 2 20 #x10)) ; shared[0x10] = DLL
  (emit (a64-ldrw 2 23 #x04)) (emit (a64-strw 2 20 #x14)) ; shared[0x14] = DLM
  (emit-mmio-w32 23 #x0C #x03)                            ; DLAB=0
  (emit (a64-ldrw 2 23 #x1C)) (emit (a64-strw 2 20 #x18)) ; shared[0x18] = SPR (from BPMP)
  (emit-mmio-w32 23 #x1C +uart-spr-ccplx+)                ; SPR = #xA5
  (emit (a64-ldrw 2 23 #x1C)) (emit (a64-strw 2 20 #x1C)) ; shared[0x1C] = SPR (updated)
  (emit (a64-ldrw 2 23 #x14)) (emit (a64-strw 2 20 #x20)) ; shared[0x20] = LSR
  ;; 3) PWM: verify CSR_0/1 and program/read back CSR_2
  (emit (a64-ldrw 2 24 #x00)) (emit (a64-strw 2 20 #x24)) ; shared[0x24] = PWM_CSR_0
  (emit (a64-ldrw 2 24 #x10)) (emit (a64-strw 2 20 #x28)) ; shared[0x28] = PWM_CSR_1
  (emit-mmio-w32 24 #x20 +pwm2-val+)
  (emit (a64-ldrw 2 24 #x20)) (emit (a64-strw 2 20 #x2C)) ; shared[0x2C] = PWM_CSR_2
  ;; 4) DSI: drain 3-word JDI LAM062M109A panel ID reply
  (emit (a64-ldrw 2 25 #x24)) (emit (a64-strw 2 20 #x30)) ; shared[0x30] = #x87
  (emit (a64-ldrw 2 25 #x24)) (emit (a64-strw 2 20 #x34)) ; shared[0x34] = #x031C
  (emit (a64-ldrw 2 25 #x24)) (emit (a64-strw 2 20 #x38)) ; shared[0x38] = #x00090010
  (emit (a64-ldrw 2 25 #x54)) (emit (a64-strw 2 20 #x3C)) ; shared[0x3C] = STATUS (0)
  ;; 5) MSELECT_CONFIG_0
  (emit (a64-ldrw 2 26 #x00)) (emit (a64-strw 2 20 #x40)) ; shared[0x40] = MSELECT_CONFIG_0
  ;; 6) Read PMC_SCRATCH0..2 and mailbox magic from CCPLEX side
  (emit (a64-ldrw 2 19 #x50)) (emit (a64-strw 2 20 #x44)) ; shared[0x44] = PMC_SCRATCH0
  (emit (a64-ldrw 2 19 #x54)) (emit (a64-strw 2 20 #x48)) ; shared[0x48] = PMC_SCRATCH1
  (emit (a64-ldrw 2 19 #x58)) (emit (a64-strw 2 20 #x4C)) ; shared[0x4C] = PMC_SCRATCH2
  (emit (a64-ldrw 2 21 #x1C)) (emit (a64-strw 2 20 #x50)) ; shared[0x50] = mbox[0x1C]
  ;; 7) Write ack token and completion marker
  (emit-mmio-w32 19 #x5C +ack-token+)                     ; PMC_SCRATCH3 = ack token
  (emit-mmio-w32 19 #x60 +done-mark+)                     ; PMC_SCRATCH4 = completion marker
  ;; Spin cleanly until test completes
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (emit-bpmp-program)
  (emit-core0-el3)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 4000)
  (let ((c0 (aref *ccplex* 0)))
    (check "BPMP and CCPLEX executed live code and BPMP halted"
           (list (> *bpmp-insns* 0)
                 (> (isa.a64::a64-pc c0) +tzram+)
                 (flow-cop-halted-p))
           '(t t 1))
    (check "I2C1 MAX17050 RepSOC/VCELL and BQ24193 cross-processor R/W verified"
           (list (r32 (+ +iram-mbox+ #x00))
                 (r32 (+ +shared+ #x44))
                 (r32 (+ +iram-mbox+ #x04))
                 (r32 (+ +iram-mbox+ #x08))
                 (r32 (+ +shared+ #x00))
                 (r32 (+ +shared+ #x04))
                 (r32 (+ +shared+ #x08))
                 (r32 (+ +shared+ #x0C)))
           (list +repsoc-want+ +repsoc-want+ 0 0
                 +vcell-want+ 0 +bq-reg1-val+ 0))
    (check "UART-A divisor latch, SPR handoff, and LSR verified"
           (list (r32 (+ +shared+ #x10))
                 (r32 (+ +shared+ #x14))
                 (r32 (+ +iram-mbox+ #x0C))
                 (r32 (+ +shared+ #x18))
                 (r32 (+ +shared+ #x1C))
                 (r32 (+ +iram-mbox+ #x10))
                 (r32 (+ +shared+ #x20)))
           (list +uart-dll+ +uart-dlm+
                 +uart-spr-bpmp+ +uart-spr-bpmp+ +uart-spr-ccplx+
                 +uart-lsr-idle+ +uart-lsr-idle+))
    (check "PWM CSR_0..2 cross-processor configuration verified"
           (list (r32 (+ +iram-mbox+ #x14))
                 (r32 (+ +shared+ #x24))
                 (r32 (+ +shared+ #x48))
                 (r32 (+ +shared+ #x28))
                 (r32 (+ +shared+ #x2C)))
           (list +pwm0-val+ +pwm0-val+ +pwm0-val+
                 +pwm1-val+ +pwm2-val+))
    (check "DSI JDI LAM062M109A panel ID DCS 04h reply verified"
           (list (r32 (+ +iram-mbox+ #x18))
                 (r32 (+ +shared+ #x4C))
                 (r32 (+ +shared+ #x30))
                 (r32 (+ +shared+ #x34))
                 (r32 (+ +shared+ #x38))
                 (r32 (+ +shared+ #x3C)))
           (list 3 3 #x87 +dsi-id-hdr+ +dsi-id-data+ 0))
    (check "MSELECT CONFIG_0, IRAM mailbox magic, and PMC_SCRATCH3/4 verified"
           (list (r32 (+ +shared+ #x40))
                 (r32 (+ +shared+ #x50))
                 (r32 (+ +pmc+ #x5C))
                 (r32 (+ +pmc+ #x60)))
           (list +mselect-cfg+ +mbox-magic+ +ack-token+ +done-mark+))
    (check "no unmapped SoC accesses"
           sys.nx.soc::*soc-unmapped*
           0))
  (format t "nx_bpmp_ccplex_i2c1_uart_pwm_dsi_slice229: all passed~%"))

(run-test)
