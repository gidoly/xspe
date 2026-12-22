;;;; bpmp_ccplex_host1x_disp_gpio_slice219.lisp - Slice 219: Dual-Processor BPMP (ARM7TDMI) +
;;;;   CCPLEX (AArch64) Hardware Integration over Tegra X1 HOST1X (Syncpoints/Thresholds/IRQ),
;;;;   DISP1 (DC_A Window A Scanout), GPIO (Port A Plain + Masked Registers), and SPI1:
;;;;   - Stage 1 (BPMP ARM7TDMI live code in IRAM +iram-code+ = #x40010000):
;;;;     1) Configures GPIO Port A (#x6000D000): CNF=0x0F, OE=0x05, OUT=0x05, then masked
;;;;        write MSK_OUT=0x0602 (clears pin 2, sets pin 1 -> OUT=0x03). Mirrors OUT to
;;;;        IRAM mailbox and PMC_SCRATCH0.
;;;;     2) Configures SPI1 DMA_BLK_SIZE (#x7000D424) = 3 (4 packets), mirrors to mailbox.
;;;;     3) Configures HOST1X (#x50000000): SYNCPT_BASE_0 = #x0100, SYNCPT_THRESH_5 = 3,
;;;;        enables threshold IRQ for syncpoint 5 in SYNCPT_THRESH_INT_ENABLE_CPU0_0 (#x3020),
;;;;        increments syncpoint 5 once via SYNCPT_CPU_INCR_0 (#x3060) -> 1.
;;;;     4) Configures DISP1 / DC_A (#x54200000): selects Window A (DISPLAY_WINDOW_HEADER=#x10),
;;;;        programs WIN_OPTIONS=WIN_ENABLE, COLOR_DEPTH=B8G8R8A8, SIZE=1280x720,
;;;;        LINE_STRIDE=5120, WINBUF_START_ADDR=+fb-addr+, activates Window A via
;;;;        STATE_CONTROL (GENERAL_ACT_REQ|WIN_A_ACT_REQ), enables C_DISPLAY in DISPLAY_COMMAND,
;;;;        and fires DC_CMD_GENERAL_INCR_SYNCPT (IMMEDIATE, syncpt 5) -> 2.
;;;;        Mirrors SYNCPT_5 (2) to IRAM mailbox and PMC_SCRATCH1, and WINBUF_START_ADDR to
;;;;        PMC_SCRATCH2. Writes mailbox magic #xB219C0DE.
;;;;     5) Runs FLOW_CTLR_RAM_REPAIR, powers on CRAIL/C0NC/CE0 via PMC_PWRGATE_TOGGLE,
;;;;        programs SB_AA64_RESET_LOW/HIGH (#x6000C230/#x6000C234) to +tzram+ | 1,
;;;;        releases CCPLEX Core 0 via CAR RST_CPUG_CMPLX_CLR (#x60006454), and halts
;;;;        COP via FLOW_CTLR_HALT_COP_EVENTS (#x60007004).
;;;;   - Stage 2 (CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+ = #x7C010000):
;;;;     1) Reads HOST1X SYNCPT_5 (2) and CPU0_INT_STATUS_0 (0 before threshold), then writes
;;;;        SYNCPT_CPU_INCR_0 = (1 << 5) to cross threshold 3. Reads back SYNCPT_5 (3),
;;;;        CPU0_INT_STATUS_0 (bit 5 set), and HOST1X_SYNC_INTSTATUS (bit 30 set).
;;;;     2) Sets DC_CMD_STATE_ACCESS = 2 (active read mux) and reads back Window A's active
;;;;        WIN_OPTIONS, SIZE, LINE_STRIDE, and WINBUF_START_ADDR from DC_A.
;;;;     3) Reads GPIO Port A CNF/OE/OUT, SPI1 DMA_BLK_SIZE, PMC_SCRATCH0..2, and mailbox
;;;;        magic from CCPLEX side into +shared+.
;;;;     4) Writes ack token #xC219ACCA to PMC_SCRATCH3 and completion marker #xD2190000
;;;;        to PMC_SCRATCH4.
;;;;   - Stage 3 (Verification):
;;;;     1) Verify BPMP and CCPLEX executed live code and BPMP halted.
;;;;     2) Verify GPIO Port A plain + masked write and SPI1 DMA_BLK_SIZE consistency.
;;;;     3) Verify HOST1X syncpoint increment, threshold hit, and INTSTATUS across processors.
;;;;     4) Verify DISP1 / DC_A active Window A registers and fb scanout struct state.
;;;;     5) Verify IRAM mailbox magic, PMC_SCRATCH0..4 handoff, and *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-bpmp-ccplex-host1x-disp-gpio-slice219
  (:use :cl :core :lib :dev.soc.tegra :dev.video.fb
        :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-bpmp-ccplex-host1x-disp-gpio-slice219)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +iram-mbox+     #x4001F000)
(defconstant +host1x+        #x50000000)
(defconstant +dc-a+          #x54200000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +gpio+          #x6000D000)
(defconstant +spi1+          #x7000D400)
(defconstant +pmc+           #x7000E400)
(defconstant +tzram+         #x7C010000)

;; DRAM layout
(defconstant +shared+        #x80020000)
(defconstant +fb-addr+       #x80200000)

(defconstant +mbox-magic+    #xB219C0DE)
(defconstant +ack-token+     #xC219ACCA)
(defconstant +done-mark+     #xD2190000)

(defconstant +syncpt-id+     5)
(defconstant +syncpt-mask+   (ash 1 +syncpt-id+))     ; #x20
(defconstant +syncpt-thresh+ 3)
(defconstant +syncpt-base0+  #x0100)

(defconstant +win-enable+    #x40000000)
(defconstant +win-depth+     #x0000000C)              ; B8G8R8A8
(defconstant +fb-width+      1280)
(defconstant +fb-height+     720)
(defconstant +win-size+      (logior (ash +fb-height+ 16) +fb-width+)) ; #x02D00500
(defconstant +fb-stride+     5120)                    ; 1280 * 4 = #x1400

(defconstant +gpio-cnf-val+  #x0F)
(defconstant +gpio-oe-val+   #x05)
(defconstant +gpio-out-init+ #x05)
(defconstant +gpio-out-msk+  #x0602)                  ; mask bits 1,2; val bit 1 -> #x03
(defconstant +gpio-out-want+ #x03)
(defconstant +spi-blk-size+  #x0003)                  ; 4 packets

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
  (put-bpmp-lits (list +iram-mbox+                              ; 0: IRAM mailbox base
                       (+ +gpio+ #x00)                          ; 1: GPIO_CNF_A
                       +gpio-cnf-val+                           ; 2: #x0F
                       (+ +gpio+ #x10)                          ; 3: GPIO_OE_A
                       +gpio-oe-val+                            ; 4: #x05
                       (+ +gpio+ #x20)                          ; 5: GPIO_OUT_A
                       (+ +gpio+ #xA0)                          ; 6: GPIO_MSK_OUT_A
                       +gpio-out-msk+                           ; 7: #x0602 -> #x03
                       (+ +pmc+ #x050)                          ; 8: PMC_SCRATCH0
                       (+ +spi1+ #x24)                          ; 9: SPI1_DMA_BLK_SIZE
                       +spi-blk-size+                           ; 10: 3 (4 packets)
                       (+ +host1x+ #x2700)                      ; 11: HOST1X_SYNC_SYNCPT_BASE_0
                       +syncpt-base0+                           ; 12: #x0100
                       (+ +host1x+ #x3380 (* 4 +syncpt-id+))    ; 13: SYNCPT_THRESH_5 (#x3394)
                       +syncpt-thresh+                          ; 14: 3
                       (+ +host1x+ #x3020)                      ; 15: SYNCPT_THRESH_INT_ENABLE_CPU0_0
                       +syncpt-mask+                            ; 16: bit 5 (#x20)
                       (+ +host1x+ #x3060)                      ; 17: SYNCPT_CPU_INCR_0
                       (+ +dc-a+ #x108)                         ; 18: DC_CMD_DISPLAY_WINDOW_HEADER
                       #x10                                     ; 19: Window A select (bit 4)
                       (+ +dc-a+ #x1C00)                        ; 20: DC_WIN_WIN_OPTIONS
                       +win-enable+                             ; 21: WIN_ENABLE (bit 30)
                       (+ +dc-a+ #x1C0C)                        ; 22: DC_WIN_COLOR_DEPTH
                       +win-depth+                              ; 23: B8G8R8A8 (#x0C)
                       (+ +dc-a+ #x1C14)                        ; 24: DC_WIN_SIZE
                       +win-size+                               ; 25: 1280x720
                       (+ +dc-a+ #x1C28)                        ; 26: DC_WIN_LINE_STRIDE
                       +fb-stride+                              ; 27: 5120 (#x1400)
                       (+ +dc-a+ #x2000)                        ; 28: DC_WINBUF_START_ADDR
                       +fb-addr+                                ; 29: #x80200000
                       (+ +dc-a+ #x104)                         ; 30: DC_CMD_STATE_CONTROL
                       #x03                                     ; 31: GENERAL_ACT_REQ | WIN_A_ACT_REQ
                       (+ +dc-a+ #x0C8)                         ; 32: DC_CMD_DISPLAY_COMMAND
                       #x20                                     ; 33: C_DISPLAY (mode 1 in bits 6:5)
                       (+ +dc-a+ #x000)                         ; 34: DC_CMD_GENERAL_INCR_SYNCPT
                       +syncpt-id+                              ; 35: COND=0 (IMMEDIATE), INDX=5
                       (+ +host1x+ #x3080 (* 4 +syncpt-id+))    ; 36: SYNCPT_5 (#x3094)
                       (+ +pmc+ #x054)                          ; 37: PMC_SCRATCH1
                       (+ +pmc+ #x058)                          ; 38: PMC_SCRATCH2
                       +mbox-magic+                             ; 39: mailbox magic
                       (+ +flow+ #x40)                          ; 40: FLOW_CTLR_RAM_REPAIR
                       1                                        ; 41: RAM_REPAIR enable
                       (+ +pmc+ #x30)                           ; 42: PMC_PWRGATE_TOGGLE
                       #x100                                    ; 43: CRAIL (0)
                       #x10F                                    ; 44: C0NC (15)
                       #x10E                                    ; 45: CE0 (14)
                       (+ +sb+ #x30)                            ; 46: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)                       ; 47: TZRAM | 1
                       (+ +sb+ #x34)                            ; 48: SB_AA64_RESET_HIGH
                       0                                        ; 49: 0
                       (+ +car+ #x454)                          ; 50: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29))         ; 51: release Core 0
                       (+ +flow+ #x04)                          ; 52: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                             ; 53: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800), R4 = +iram-mbox+ (#x4001F000)
  (emit #xE3A00101)                                             ; MOV R0, #0x40000000
  (emit #xE3800801)                                             ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                             ; ORR R0, R0, #0x00000800
  (emit (arm-ldr 4 0 (* 4 0)))                                  ; R4 = +iram-mbox+
  ;; 1) Configure GPIO Port A plain + masked write, mirror OUT to mailbox + SCRATCH0
  (emit-bpmp-store-lit 1 2)                                     ; GPIO_CNF_A = #x0F
  (emit-bpmp-store-lit 3 4)                                     ; GPIO_OE_A  = #x05
  (emit-bpmp-store-lit 5 4)                                     ; GPIO_OUT_A = #x05
  (emit-bpmp-store-lit 6 7)                                     ; GPIO_MSK_OUT_A = #x0602 -> #x03
  (emit-bpmp-copy-reg 5 4 #x00)                                 ; mbox[0x00] = GPIO_OUT_A
  (emit (arm-ldr 1 0 (* 4 8)))                                  ; R1 = PMC_SCRATCH0
  (emit (arm-ldr 2 4 #x00))
  (emit (arm-str 2 1 0))                                        ; SCRATCH0 = GPIO_OUT_A
  ;; 2) Configure SPI1 DMA_BLK_SIZE
  (emit-bpmp-store-lit 9 10)                                    ; SPI1_DMA_BLK_SIZE = 3
  (emit-bpmp-copy-reg 9 4 #x04)                                 ; mbox[0x04] = SPI1_DMA_BLK_SIZE
  ;; 3) Configure HOST1X syncpoint base, threshold, IRQ enable, and first CPU increment (0 -> 1)
  (emit-bpmp-store-lit 11 12)                                   ; SYNCPT_BASE_0 = #x0100
  (emit-bpmp-store-lit 13 14)                                   ; SYNCPT_THRESH_5 = 3
  (emit-bpmp-store-lit 15 16)                                   ; SYNCPT_THRESH_INT_ENABLE_CPU0_0 = #x20
  (emit-bpmp-store-lit 17 16)                                   ; SYNCPT_CPU_INCR_0 = #x20 (syncpt5: 0 -> 1)
  ;; 4) Configure DISP1 / DC_A Window A, activate, start C_DISPLAY, and fire GENERAL_INCR_SYNCPT (1 -> 2)
  (emit-bpmp-store-lit 18 19)                                   ; DISPLAY_WINDOW_HEADER = Window A
  (emit-bpmp-store-lit 20 21)                                   ; WIN_OPTIONS = WIN_ENABLE
  (emit-bpmp-store-lit 22 23)                                   ; COLOR_DEPTH = B8G8R8A8
  (emit-bpmp-store-lit 24 25)                                   ; SIZE = 1280x720
  (emit-bpmp-store-lit 26 27)                                   ; LINE_STRIDE = 5120
  (emit-bpmp-store-lit 28 29)                                   ; WINBUF_START_ADDR = +fb-addr+
  (emit-bpmp-store-lit 30 31)                                   ; STATE_CONTROL = GENERAL|WIN_A ACT_REQ
  (emit-bpmp-store-lit 32 33)                                   ; DISPLAY_COMMAND = C_DISPLAY
  (emit-bpmp-store-lit 34 35)                                   ; GENERAL_INCR_SYNCPT (syncpt5: 1 -> 2)
  ;; Record SYNCPT_5 and WINBUF_START_ADDR in mailbox and PMC_SCRATCH1/2
  (emit-bpmp-copy-reg 36 4 #x08)                                ; mbox[0x08] = SYNCPT_5 (want 2)
  (emit (arm-ldr 1 0 (* 4 37)))                                 ; R1 = PMC_SCRATCH1
  (emit (arm-ldr 2 4 #x08))
  (emit (arm-str 2 1 0))                                        ; SCRATCH1 = SYNCPT_5
  (emit (arm-ldr 1 0 (* 4 38)))                                 ; R1 = PMC_SCRATCH2
  (emit (arm-ldr 2 0 (* 4 29)))
  (emit (arm-str 2 1 0))                                        ; SCRATCH2 = +fb-addr+
  (emit (arm-ldr 2 0 (* 4 39)))
  (emit (arm-str 2 4 #x1C))                                     ; mbox[0x1C] = magic
  ;; 5) Bring up CCPLEX Core 0 via FLOW_CTLR, PMC, SB, and CAR
  (emit-bpmp-store-lit 40 41)                                   ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-bpmp-store-lit 42 43)                                   ; power on CRAIL
  (emit-bpmp-store-lit 42 44)                                   ; power on C0NC
  (emit-bpmp-store-lit 42 45)                                   ; power on CE0
  (emit-bpmp-store-lit 46 47)                                   ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-bpmp-store-lit 48 49)                                   ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 50 51)                                   ; CAR RST_CPUG_CMPLX_CLR = release Core 0
  ;; Halt BPMP via FLOW_CTLR_HALT_COP_EVENTS
  (emit-bpmp-store-lit 52 53)                                   ; HALT_COP_EVENTS = #x40000000
  (emit +arm-b-self+))

;; Stage 2: CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+
(defun emit-core0-el3 ()
  (emit-at +tzram+)
  (emit-imm32 19 +pmc+)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +iram-mbox+)
  (emit-imm32 22 +host1x+)
  (emit-imm32 23 +dc-a+)
  (emit-imm32 24 +gpio+)
  (emit-imm32 25 +spi1+)
  ;; 1) Read HOST1X SYNCPT_5 and CPU0_INT_STATUS_0 before crossing threshold
  (let ((sp-off (+ #x3080 (* 4 +syncpt-id+))))
    (emit (a64-ldrw 2 22 sp-off)) (emit (a64-strw 2 20 #x00))   ; shared[0] = SYNCPT_5 before (want 2)
    (emit (a64-ldrw 2 22 #x2F80)) (emit (a64-strw 2 20 #x04))   ; shared[1] = CPU0_INT_STATUS_0 before (want 0)
    ;; Increment SYNCPT_5 from CCPLEX side (2 -> 3, reaching threshold 3)
    (emit-mmio-w32 22 #x3060 +syncpt-mask+)
    (emit (a64-ldrw 2 22 sp-off)) (emit (a64-strw 2 20 #x08))   ; shared[2] = SYNCPT_5 after (want 3)
    (emit (a64-ldrw 2 22 #x2F80)) (emit (a64-strw 2 20 #x0C))   ; shared[3] = CPU0_INT_STATUS_0 after (want #x20)
    (emit (a64-ldrw 2 22 #x2100)) (emit (a64-strw 2 20 #x10))   ; shared[4] = HOST1X_SYNC_INTSTATUS (want #x40000000)
    (emit (a64-ldrw 2 22 #x2700)) (emit (a64-strw 2 20 #x14)))  ; shared[5] = SYNCPT_BASE_0 (want #x0100)
  ;; 2) Select DC_A active read mux and verify Window A active registers
  (emit-mmio-w32 23 #x0100 2)                                   ; DC_CMD_STATE_ACCESS = READ_MUX active (bit 1)
  (emit (a64-ldrw 2 23 #x1C00)) (emit (a64-strw 2 20 #x18))     ; shared[6] = WIN_OPTIONS
  (emit (a64-ldrw 2 23 #x1C14)) (emit (a64-strw 2 20 #x1C))     ; shared[7] = WIN_SIZE
  (emit (a64-ldrw 2 23 #x1C28)) (emit (a64-strw 2 20 #x20))     ; shared[8] = WIN_LINE_STRIDE
  (emit (a64-ldrw 2 23 #x2000)) (emit (a64-strw 2 20 #x24))     ; shared[9] = WINBUF_START_ADDR
  ;; 3) Read GPIO Port A, SPI1, PMC_SCRATCH0..2, and mailbox magic from CCPLEX side
  (emit (a64-ldrw 2 24 #x00)) (emit (a64-strw 2 20 #x28))       ; shared[10] = GPIO_CNF_A
  (emit (a64-ldrw 2 24 #x10)) (emit (a64-strw 2 20 #x2C))       ; shared[11] = GPIO_OE_A
  (emit (a64-ldrw 2 24 #x20)) (emit (a64-strw 2 20 #x30))       ; shared[12] = GPIO_OUT_A
  (emit (a64-ldrw 2 25 #x24)) (emit (a64-strw 2 20 #x34))       ; shared[13] = SPI1_DMA_BLK_SIZE
  (emit (a64-ldrw 2 19 #x050)) (emit (a64-strw 2 20 #x38))      ; shared[14] = PMC_SCRATCH0
  (emit (a64-ldrw 2 19 #x054)) (emit (a64-strw 2 20 #x3C))      ; shared[15] = PMC_SCRATCH1
  (emit (a64-ldrw 2 19 #x058)) (emit (a64-strw 2 20 #x40))      ; shared[16] = PMC_SCRATCH2
  (emit (a64-ldrw 2 21 #x01C)) (emit (a64-strw 2 20 #x44))      ; shared[17] = mbox[0x1C] (magic)
  ;; 4) Write ack token and completion marker
  (emit-mmio-w32 19 #x05C +ack-token+)                          ; PMC_SCRATCH3 = ack token
  (emit-mmio-w32 19 #x060 +done-mark+)                          ; PMC_SCRATCH4 = completion marker
  ;; Spin cleanly until test completes
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (emit-bpmp-program)
  (emit-core0-el3)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 2400)
  (let ((c0 (aref *ccplex* 0))
        (dc sys.nx.soc::*dc*))
    (check "BPMP and CCPLEX executed live code and BPMP halted"
           (list (> *bpmp-insns* 0)
                 (> (isa.a64::a64-pc c0) +tzram+)
                 (flow-cop-halted-p))
           '(t t 1))
    (check "GPIO Port A plain/masked writes and SPI1 DMA_BLK_SIZE consistent"
           (list (r32 (+ +iram-mbox+ #x00))
                 (r32 (+ +shared+ #x28))
                 (r32 (+ +shared+ #x2C))
                 (r32 (+ +shared+ #x30))
                 (r32 (+ +shared+ #x38))
                 (r32 (+ +iram-mbox+ #x04))
                 (r32 (+ +shared+ #x34)))
           (list +gpio-out-want+ +gpio-cnf-val+ +gpio-oe-val+ +gpio-out-want+ +gpio-out-want+
                 +spi-blk-size+ +spi-blk-size+))
    (check "HOST1X syncpoint incremented across BPMP and CCPLEX crossing threshold"
           (list (r32 (+ +iram-mbox+ #x08))
                 (r32 (+ +shared+ #x00))
                 (r32 (+ +shared+ #x3C))
                 (r32 (+ +shared+ #x04))
                 (r32 (+ +shared+ #x08))
                 (r32 (+ +shared+ #x0C))
                 (r32 (+ +shared+ #x10))
                 (r32 (+ +shared+ #x14)))
           (list 2 2 2 0 +syncpt-thresh+ +syncpt-mask+ #x40000000 +syncpt-base0+))
    (check "DISP1 DC_A Window A active registers and scanout state verified"
           (list (r32 (+ +shared+ #x18))
                 (r32 (+ +shared+ #x1C))
                 (r32 (+ +shared+ #x20))
                 (r32 (+ +shared+ #x24))
                 (r32 (+ +shared+ #x40))
                 (fb-enabled dc)
                 (fb-width dc)
                 (fb-height dc)
                 (fb-stride dc)
                 (fb-addr dc))
           (list +win-enable+ +win-size+ +fb-stride+ +fb-addr+ +fb-addr+
                 1 +fb-width+ +fb-height+ +fb-stride+ +fb-addr+))
    (check "IRAM mailbox magic and PMC_SCRATCH3/4 handoff verified"
           (list (r32 (+ +shared+ #x44))
                 (r32 (+ +pmc+ #x05C))
                 (r32 (+ +pmc+ #x060)))
           (list +mbox-magic+ +ack-token+ +done-mark+))
    (check "no unmapped SoC accesses"
           sys.nx.soc::*soc-unmapped*
           0))
  (format t "nx_bpmp_ccplex_host1x_disp_gpio_slice219: all passed~%"))

(run-test)
