;;;; ccplex_dc_dsi_vsync_irq.lisp - T210 CCPLEX A57 EL1 bringing up DSI (0x54300000)
;;;; host/panel init (SLEEP_OUT, DISPLAY_ON, GET_DISPLAY_ID, GET_POWER_MODE via IMM_BTA)
;;;; and DC-A (0x54200000) window A scanout (1280x720 B8G8R8A8 @ 0x80100000), VSYNC
;;;; syncpoint 5, and FRAME_END/V_BLANK IRQ delivery through GIC-400 (SPI 73 / IRQ 105)
;;;; and LIC bank 2 bit 9 into the EL1h IRQ vector (VBAR_EL1+0x280) with GICC_IAR,
;;;; DC INT_STATUS W1C ack, and GICC_EOIR completion.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +dc+ #x54200000)
(defconstant +dsi+ #x54300000)
(defconstant +host1x+ #x50000000)
(defconstant +gicd+ #x50041000)
(defconstant +gicc+ #x50042000)
(defconstant +car+ #x60006000)
(defconstant +flow+ #x60007000)
(defconstant +sb+ #x6000C000)
(defconstant +pmc+ #x7000E400)
(defconstant +tzram+ #x7C010000)
(defconstant +vbar+ #x7C010800)
(defconstant +fb-addr+ #x80100000)
(defconstant +scratch+ #x80002000)

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))
(defun syncpt (n) (r32 (+ +host1x+ #x3080 (* 4 n))))

;; Minimal AArch64 encoders (matched against ccplex_host1x_dc_vic / ccplex_timer_gic_preempt).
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
(defun a64-addx-imm (rd rn imm12)
  (logior #x91000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))

(defvar *emit-pc* 0)
(defvar *emit-n* 0)

(defun emit-at (pa)
  (setq *emit-pc* pa *emit-n* 0))

(defun emit (insn)
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4) *emit-n* (+ *emit-n* 1)))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-w32 (rn off val)
  (emit-imm32 1 val)
  (emit (a64-strw 1 rn off)))

(defun emit-dsi-tx (rn word)
  (emit-w32 rn (* 4 #x0A) word))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun release-core0 ()
  (power-on-parts '(0 15 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29))))

(defun step-until-pc (c target limit)
  (let ((steps 0))
    (loop while (and (< steps limit) (/= (a64-pc c) target))
          do (ccplex-step)
             (setq steps (+ steps 1)))
    steps))

(defun test-dc-dsi-vsync-el1-irq ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  ;; Clear scratch area in DRAM
  (dotimes (i 8) (w32 (+ +scratch+ (* i 4)) 0))
  ;; Enable GIC-400 Distributor, CPU interface, and SPI 73 (IRQ 105 = 32*3 + 9) -> CPU 0
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicc+ #x000) 1)
  (w32 (+ +gicc+ #x004) #xF0)
  (w32 (+ +gicd+ #x10C) (ash 1 9))
  (w32 (+ +gicd+ #x868) (ash 1 8)) ; ITARGETSR[105] = CPU 0

  ;; EL3 entry at +tzram+: drop to EL1h with SCR_EL3.RW=1, NS=0 (TZRAM fetch allowed)
  (emit-at +tzram+)
  (emit-imm32 0 #x400)        ; SCR_EL3.RW=1, NS=0
  (emit #xD51E1100)           ; msr scr_el3, x0
  (emit-imm32 0 #x345)        ; SPSR_EL3: EL1h, IRQ unmasked
  (emit #xD51E4000)           ; msr spsr_el3, x0
  (emit-imm32 0 (+ +tzram+ #x24))
  (emit #xD51E4020)           ; msr elr_el3, x0
  (emit #xD5033FDF)           ; isb
  (emit #xD69F03E0)           ; eret

  ;; EL1 init at +tzram+ + #x24
  (emit-at (+ +tzram+ #x24))
  (emit-imm32 0 +vbar+)
  (emit #xD518C000)           ; msr vbar_el1, x0
  (emit-imm32 0 #x80008000)
  (emit #x9100001F)           ; mov sp, x0
  (emit-imm32 5 +scratch+)

  ;; Program DSI (0x54300000): maxret=3, SLEEP_OUT (11h), DISPLAY_ON (29h), GET_DISPLAY_ID (04h)
  (emit-imm32 0 +dsi+)
  (emit-dsi-tx 0 (logior #x37 (ash 3 8)))    ; SET_MAXIMUM_RETURN_PACKET_SIZE = 3
  (emit-dsi-tx 0 (logior #x05 (ash #x11 8))) ; DCS SLEEP_OUT
  (emit-dsi-tx 0 (logior #x05 (ash #x29 8))) ; DCS DISPLAY_ON
  (emit-dsi-tx 0 (logior #x06 (ash #x04 8))) ; DCS GET_DISPLAY_ID
  (emit-w32 0 (* 4 #x13) 2)                  ; TRIGGER HOST
  (emit-w32 0 (* 4 #x0F) 8)                  ; HOST_CONTROL IMM_BTA
  (emit (a64-ldrw 2 0 (* 4 #x15)))           ; STATUS (expect 3 words)
  (emit (a64-strw 2 5 #x00))
  (emit (a64-ldrw 2 0 (* 4 #x09)))           ; RD_DATA[0] = #x87
  (emit (a64-strw 2 5 #x04))
  (emit (a64-ldrw 2 0 (* 4 #x09)))           ; RD_DATA[1] = #x031C
  (emit (a64-strw 2 5 #x08))
  (emit (a64-ldrw 2 0 (* 4 #x09)))           ; RD_DATA[2] = #x00090010 (panel ID)
  (emit (a64-strw 2 5 #x0C))

  ;; Read back panel power mode (DCS 0Ah) after SLEEP_OUT + DISPLAY_ON
  (emit-dsi-tx 0 (logior #x06 (ash #x0A 8))) ; DCS GET_POWER_MODE
  (emit-w32 0 (* 4 #x13) 2)                  ; TRIGGER HOST
  (emit-w32 0 (* 4 #x0F) 8)                  ; HOST_CONTROL IMM_BTA
  (emit (a64-ldrw 2 0 (* 4 #x09)))           ; discard #x87
  (emit (a64-ldrw 2 0 (* 4 #x09)))           ; discard #x031C
  (emit (a64-ldrw 2 0 (* 4 #x09)))           ; RD_DATA[2] = #x9C
  (emit (a64-strw 2 5 #x10))

  ;; Program DC-A (0x54200000): window A 1280x720 B8G8R8A8 @ +fb-addr+, C_DISPLAY + VSYNC IRQ
  (emit-imm32 0 +dc+)
  (emit-w32 0 (* 4 #x42) #x10)                      ; DISPLAY_WINDOW_HEADER: win A
  (emit-w32 0 (* 4 #x703) #x0C)                     ; COLOR_DEPTH: B8G8R8A8
  (emit-w32 0 (* 4 #x705) (logior (ash 720 16) 1280)) ; WIN_SIZE: 1280x720
  (emit-w32 0 (* 4 #x70A) (* 1280 4))               ; LINE_STRIDE: 5120
  (emit-w32 0 (* 4 #x800) +fb-addr+)                ; WINBUF_START_ADDR
  (emit-w32 0 (* 4 #x700) #x40000000)               ; WIN_OPTIONS: WIN_ENABLE
  (emit-w32 0 (* 4 #x41) #x03)                      ; STATE_CONTROL: GENERAL | WIN_A_ACT_REQ
  (emit-w32 0 (* 4 #x32) #x20)                      ; DISPLAY_COMMAND: C_DISPLAY
  (emit-w32 0 (* 4 #x39) #x06)                      ; INT_ENABLE: FRAME_END | V_BLANK
  (emit-w32 0 (* 4 #x28) #x105)                     ; CONT_SYNCPT_VSYNC: enable syncpt 5

  ;; Idle spin loop waiting for VBLANK/FRAME_END IRQ
  (let ((spin-pc *emit-pc*))
    (emit (a64-addx-imm 20 20 1))
    (emit #x17FFFFFF)           ; b spin-pc

    ;; EL1h IRQ vector at VBAR_EL1 + 0x280 (16 insns, <= 32-insn slot)
    (emit-at (+ +vbar+ #x280))
    (emit-imm32 3 +gicc+)
    (emit (a64-ldrw 1 3 #x0C))  ; w1 = GICC_IAR
    (emit-imm32 4 +dc+)
    (emit (a64-ldrw 2 4 (* 4 #x37))) ; w2 = DC INT_STATUS
    (emit (a64-strw 2 4 (* 4 #x37))) ; W1C clear DC INT_STATUS
    (emit (a64-strw 1 3 #x10))  ; GICC_EOIR = w1
    (emit-imm32 5 +scratch+)
    (emit (a64-strw 1 5 #x14))  ; saved IAR
    (emit (a64-strw 2 5 #x18))  ; saved DC INT_STATUS
    (emit (a64-ldrw 6 5 #x1C))
    (emit (a64-addw-imm 6 6 1))
    (emit (a64-strw 6 5 #x1C))  ; IRQ count++
    (emit #xD69F03E0)           ; eret

    (release-core0)
    (let ((c (aref *ccplex* 0)))
      ;; Run EL3 -> EL1 init until reaching spin loop
      (step-until-pc c spin-pc 300)
      (check "CCPLEX EL1 DSI host init and panel ID / power mode readback"
             (list (r32 (+ +scratch+ #x00))
                   (r32 (+ +scratch+ #x04))
                   (r32 (+ +scratch+ #x08))
                   (r32 (+ +scratch+ #x0C))
                   (r32 (+ +scratch+ #x10)))
             '(3 #x87 #x031C #x00090010 #x9C))
      (check "CCPLEX EL1 DC-A window A framebuffer scanout configured"
             (list (dev.video.fb:fb-enabled sys.nx.soc::*dc*)
                   (dev.video.fb:fb-addr sys.nx.soc::*dc*)
                   (dev.video.fb:fb-width sys.nx.soc::*dc*)
                   (dev.video.fb:fb-height sys.nx.soc::*dc*)
                   (dev.video.fb:fb-stride sys.nx.soc::*dc*)
                   (dev.video.fb:fb-format sys.nx.soc::*dc*))
             (list 1 +fb-addr+ 1280 720 5120 dev.video.fb:+fb-argb8888+))
      ;; Advance one frame -> DC latches FRAME_END | V_BLANK, ticks syncpt 5, asserts SPI 73
      (soc-advance sys.nx.soc::+frame-us+)
      (sys.nx.soc::soc-irqs)
      (check "DC-A VSYNC/FRAME_END asserts GIC SPI 73 (IRQ 105) and LIC bank 2 bit 9"
             (list (syncpt 5)
                   (logand (r32 (+ +dc+ (* 4 #x37))) #x06)
                   (ldb (byte 1 9) (r32 (+ +gicd+ #x20C)))
                   (ldb (byte 1 9) (aref sys.nx.soc::*lic-isr* 2))
                   (gic-irq *gic* 0))
             '(1 #x06 1 1 1))
      ;; Next step traps into VBAR_EL1+0x280
      (ccplex-step)
      (check "EL1h trapped to VBAR_EL1+0x280 on DC-A VSYNC IRQ"
             (list (a64-el c) (a64-pc c))
             (list 1 (+ +vbar+ #x280)))
      ;; Run IRQ handler until ERET returns to spin-pc
      (step-until-pc c spin-pc 64)
      (sys.nx.soc::soc-irqs)
      (check "EL1h IRQ handler acked IAR 105, W1C cleared DC, and issued EOIR"
             (list (a64-el c)
                   (r32 (+ +scratch+ #x14))
                   (logand (r32 (+ +scratch+ #x18)) #x06)
                   (r32 (+ +scratch+ #x1C))
                   (logand (r32 (+ +dc+ (* 4 #x37))) #x06)
                   (ldb (byte 1 9) (r32 (+ +gicd+ #x20C)))
                   (ldb (byte 1 9) (aref sys.nx.soc::*lic-isr* 2))
                   (gic-irq *gic* 0))
             '(1 105 #x06 1 0 0 0 0)))))

(test-dc-dsi-vsync-el1-irq)
(check "no unmapped SoC accesses" *soc-unmapped* 0)
(format t "nx_ccplex_dc_dsi_vsync_irq: all passed~%")
