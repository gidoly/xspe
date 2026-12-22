;;;; ccplex_sor1_dpaux1_mipi_dsi.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying uncovered Tegra X1 display output pipeline blocks:
;;;;   1. SOR1 (5458_0000h): SOR_PWR (+550h) and SOR_LANE_SEQ_CTL (+554h)
;;;;      SETTING_NEW (bit 31) self-clear, DP_SPARE0 (+590h) and HDCP BKSV
;;;;      (+7A0h/+7A4h/+870h/+874h) R/W.
;;;;   2. DPAUX1 (545C_0000h): DP_AUXCTL (+038h) TRANSACTREQ (bit 8) self-clear,
;;;;      DP_AUXSTAT (+03Ch) RO idle 0, INTR_AUX (+058h) W1C.
;;;;   3. MIPI_CAL (700E_3000h): reset defaults, config R/W, STARTCAL (+000h
;;;;      bit 0) self-clear setting RO CAL_DONE (+008h bit 0).
;;;;   4. DSI (5430_0000h): GET_DISPLAY_ID 3-byte reply via IMM_BTA, TRIGGER/
;;;;      HOST_CONTROL self-clear, DCS short (#x05/#x15) and long (#x39) writes
;;;;      read back via IMM_BTA, and HOST_CONTROL.PERIPH_RESET restoring panel
;;;;      power-on defaults.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+      #xFFFFFFFF)
(defconstant +dsi+      #x54300000)
(defconstant +sor1+     #x54580000)
(defconstant +dpaux1+   #x545C0000)
(defconstant +gicd+     #x50041000)
(defconstant +gicc+     #x50042000)
(defconstant +car+      #x60006000)
(defconstant +flow+     #x60007000)
(defconstant +sb+       #x6000C000)
(defconstant +pmc+      #x7000E400)
(defconstant +mipi-cal+ #x700E3000)
(defconstant +tzram+    #x7C010000)

;; DRAM layout (NS EL1h code, shared results mailbox)
(defconstant +el1-code+ #x80010000)
(defconstant +shared+   #x80020000)

(defconstant +done-mark+ #xBEEF0083)

;; DSI byte offsets (word indices #x09, #x0A, #x0F, #x13, #x15)
(defconstant +dsi-rd-data+  #x24)
(defconstant +dsi-wr-data+  #x28)
(defconstant +dsi-host-ctl+ #x3C)
(defconstant +dsi-trigger+  #x4C)
(defconstant +dsi-status+   #x54)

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
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))

(defconstant +insn-isb+  #xD5033FDF)
(defconstant +insn-eret+ #xD69F03E0)
(defconstant +insn-wfi+  #xD503207F)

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

(defun emit-dsi-tx (word)
  (emit-mmio-w32 +dsi+ +dsi-wr-data+ word))

(defun emit-dsi-send ()
  (emit-mmio-w32 +dsi+ +dsi-trigger+ 2))

(defun emit-dsi-bta-read1 (cmd shared-off)
  (emit-dsi-tx #x00000137) ; SET_MAXIMUM_RETURN_PACKET_SIZE = 1
  (emit-dsi-tx (logior #x06 (ash cmd 8))) ; DCS read
  (emit-dsi-send)
  (emit-mmio-w32 +dsi+ +dsi-host-ctl+ 8)  ; IMM_BTA
  (emit-imm32 0 +dsi+)
  (emit (a64-ldrw 1 0 +dsi-rd-data+))     ; #x87 ack
  (emit (a64-ldrw 1 0 +dsi-rd-data+))     ; #x011C long read header
  (emit (a64-ldrw 1 0 +dsi-rd-data+))     ; payload byte 0
  (emit-imm32 2 +shared+)
  (emit (a64-strw 1 2 shared-off)))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Initialize GIC-400 Distributor & CPU interface in Secure EL3 BEFORE SCR_EL3.NS=1
  (emit-mmio-w32 +gicd+ #x000 3)    ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicc+ #x004 #xFF) ; GICC_PMR = 0xFF
  (emit-mmio-w32 +gicc+ #x000 3)    ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Drop to NS EL1h in DRAM
  (emit-imm32 0 #x80000000)          ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x401)                ; SCR_EL3.RW | SCR_EL3.NS
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 #x3C5)                ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el1-main ()
  (emit-at +el1-code+ t)

  ;; 1. SOR1: SETTING_NEW (bit 31) self-clear, DP_SPARE0 and HDCP BKSV R/W
  (emit-mmio-w32 +sor1+ #x550 #x80000001) ; SOR_PWR
  (emit-save-read +sor1+ #x550 #x04)
  (emit-mmio-w32 +sor1+ #x554 #x8000001F) ; SOR_LANE_SEQ_CTL
  (emit-save-read +sor1+ #x554 #x08)
  (emit-mmio-w32 +sor1+ #x590 #x00000005) ; DP_SPARE0
  (emit-save-read +sor1+ #x590 #x0C)
  (emit-mmio-w32 +sor1+ #x7A0 #x12345678)
  (emit-mmio-w32 +sor1+ #x7A4 #x000000AB)
  (emit-mmio-w32 +sor1+ #x870 #x87654321)
  (emit-mmio-w32 +sor1+ #x874 #x000000CD)
  (emit-save-read +sor1+ #x7A0 #x10)
  (emit-save-read +sor1+ #x7A4 #x14)
  (emit-save-read +sor1+ #x870 #x18)
  (emit-save-read +sor1+ #x874 #x1C)

  ;; 2. DPAUX1: DP_AUXCTL TRANSACTREQ self-clear, DP_AUXSTAT RO, INTR_AUX W1C
  (emit-mmio-w32 +dpaux1+ #x038 #x0000110F) ; TRANSACTREQ (bit 8) set
  (emit-save-read +dpaux1+ #x038 #x20)
  (emit-mmio-w32 +dpaux1+ #x03C #xFFFFFFFF) ; RO idle 0
  (emit-save-read +dpaux1+ #x03C #x24)
  (emit-mmio-w32 +dpaux1+ #x058 #x00000005) ; W1C bits 0 and 2 (pre-seeded #x07)
  (emit-save-read +dpaux1+ #x058 #x28)
  (emit-mmio-w32 +dpaux1+ #x058 #x00000002) ; W1C bit 1
  (emit-save-read +dpaux1+ #x058 #x2C)

  ;; 3. MIPI_CAL: reset defaults, config R/W, STARTCAL self-clear -> RO CAL_DONE
  (emit-save-read +mipi-cal+ #x000 #x30)
  (emit-save-read +mipi-cal+ #x008 #x34)
  (emit-mmio-w32 +mipi-cal+ #x010 #x000000A5)
  (emit-save-read +mipi-cal+ #x010 #x38)
  (emit-mmio-w32 +mipi-cal+ #x000 #x00000001) ; STARTCAL
  (emit-save-read +mipi-cal+ #x000 #x3C)      ; self-cleared -> 0
  (emit-save-read +mipi-cal+ #x008 #x40)      ; CAL_DONE -> 1
  (emit-mmio-w32 +mipi-cal+ #x008 #x00000000) ; RO: must stay 1
  (emit-save-read +mipi-cal+ #x008 #x44)

  ;; 4. DSI: GET_DISPLAY_ID (3-byte reply), self-clearing TRIGGER/HOST_CONTROL
  (emit-dsi-tx #x00000337) ; maxret = 3
  (emit-dsi-tx #x00000406) ; GET_DISPLAY_ID
  (emit-dsi-send)
  (emit-save-read +dsi+ +dsi-trigger+ #x48)   ; self-cleared -> 0
  (emit-mmio-w32 +dsi+ +dsi-host-ctl+ 8)      ; IMM_BTA
  (emit-save-read +dsi+ +dsi-host-ctl+ #x4C)  ; self-cleared -> 0
  (emit-save-read +dsi+ +dsi-status+ #x50)    ; 3 words pending
  (emit-save-read +dsi+ +dsi-rd-data+ #x54)   ; #x87
  (emit-save-read +dsi+ +dsi-rd-data+ #x58)   ; #x031C
  (emit-save-read +dsi+ +dsi-rd-data+ #x5C)   ; #x00090010
  (emit-save-read +dsi+ +dsi-status+ #x60)    ; 0 words pending

  ;; DCS short writes (#x05/#x15) and long write (#x39, len 2)
  (emit-dsi-tx #x00001105) ; EXIT_SLEEP
  (emit-dsi-tx #x00002905) ; DISPLAY_ON
  (emit-dsi-tx #x00003505) ; SET_TEAR_ON
  (emit-dsi-tx #x00002105) ; SET_INVERT_ON
  (emit-dsi-tx #x00D03615) ; SET_ADDR_MODE = #xD0
  (emit-dsi-tx #x00553A15) ; SET_PIXFMT = #x55
  (emit-dsi-tx #x00AB5115) ; SET_BRIGHTNESS = #xAB
  (emit-dsi-tx #x002C5315) ; SET_CTRLD = #x2C
  (emit-dsi-tx #x00035515) ; SET_CABC = #x03
  (emit-dsi-tx #x00000239) ; DCS long write, len = 2
  (emit-dsi-tx #x0000CD51) ; payload: SET_BRIGHTNESS = #xCD
  (emit-dsi-send)

  ;; Read back panel DCS state via IMM_BTA (1-byte replies)
  (emit-dsi-bta-read1 #x0A #x64) ; GET_POWER_MODE -> #x9C
  (emit-dsi-bta-read1 #x0B #x68) ; GET_ADDRESS_MODE -> #xD0
  (emit-dsi-bta-read1 #x0C #x6C) ; GET_PIXEL_FORMAT -> #x55
  (emit-dsi-bta-read1 #x0D #x70) ; GET_DISPLAY_MODE -> #x21
  (emit-dsi-bta-read1 #x52 #x74) ; GET_BRIGHTNESS -> #xCD
  (emit-dsi-bta-read1 #x54 #x78) ; GET_CTRLD -> #x2C
  (emit-dsi-bta-read1 #x56 #x7C) ; GET_CABC -> #x03

  ;; HOST_CONTROL.PERIPH_RESET (bit 7) resets panel DCS state and self-clears
  (emit-mmio-w32 +dsi+ +dsi-host-ctl+ #x80)
  (emit-save-read +dsi+ +dsi-host-ctl+ #x80) ; 0
  (emit-dsi-bta-read1 #x0A #x84)             ; #x80 (sleeping, display off)
  (emit-dsi-bta-read1 #x0C #x88)             ; #x77 (default pixfmt)
  (emit-dsi-bta-read1 #x52 #x8C)             ; 0 (default brightness)

  ;; Completion marker and park in WFI
  (emit-imm32 0 +shared+)
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 0 #x00))
  (emit +insn-wfi+))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 64)
    (dev-dma-write32 (+ +shared+ (* i 4)) 0))
  ;; Pre-seed DPAUX1 INTR_AUX (+058h) bits 2:0 to verify partial W1C
  (setf (dev-reg sys.nx.soc::*dpaux1* #x058) #x07)
  (emit-el3-stub)
  (emit-el1-main)
  ;; Power on CCPLEX Core 0 via PMC/FLOW/SB/CAR
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (dotimes (i 2000)
    (ccplex-step)
    (when (= (dev-dma-read32 +shared+) +done-mark+)
      (return)))
  (check "completion marker" (dev-dma-read32 +shared+) +done-mark+)
  (check "SOR1 SETTING_NEW self-clears on SOR_PWR and SOR_LANE_SEQ_CTL"
         (list (dev-dma-read32 (+ +shared+ #x04))
               (dev-dma-read32 (+ +shared+ #x08)))
         '(#x00000001 #x0000001F))
  (check "SOR1 DP_SPARE0 and HDCP BKSV R/W"
         (list (dev-dma-read32 (+ +shared+ #x0C))
               (dev-dma-read32 (+ +shared+ #x10))
               (dev-dma-read32 (+ +shared+ #x14))
               (dev-dma-read32 (+ +shared+ #x18))
               (dev-dma-read32 (+ +shared+ #x1C)))
         '(#x00000005 #x12345678 #x000000AB #x87654321 #x000000CD))
  (check "DPAUX1 DP_AUXCTL TRANSACTREQ self-clears"
         (dev-dma-read32 (+ +shared+ #x20)) #x0000100F)
  (check "DPAUX1 DP_AUXSTAT reads idle 0 despite write"
         (dev-dma-read32 (+ +shared+ #x24)) 0)
  (check "DPAUX1 INTR_AUX W1C clears only written bits"
         (list (dev-dma-read32 (+ +shared+ #x28))
               (dev-dma-read32 (+ +shared+ #x2C)))
         '(#x02 0))
  (check "MIPI_CAL reset defaults and config R/W"
         (list (dev-dma-read32 (+ +shared+ #x30))
               (dev-dma-read32 (+ +shared+ #x34))
               (dev-dma-read32 (+ +shared+ #x38)))
         '(0 0 #xA5))
  (check "MIPI_CAL STARTCAL self-clears and sets RO CAL_DONE"
         (list (dev-dma-read32 (+ +shared+ #x3C))
               (dev-dma-read32 (+ +shared+ #x40))
               (dev-dma-read32 (+ +shared+ #x44)))
         '(0 1 1))
  (check "DSI GET_DISPLAY_ID 3-byte reply via IMM_BTA and STATUS drain"
         (list (dev-dma-read32 (+ +shared+ #x50))
               (dev-dma-read32 (+ +shared+ #x54))
               (dev-dma-read32 (+ +shared+ #x58))
               (dev-dma-read32 (+ +shared+ #x5C))
               (dev-dma-read32 (+ +shared+ #x60)))
         '(3 #x87 #x031C #x00090010 0))
  (check "DSI TRIGGER and HOST_CONTROL self-clear"
         (list (dev-dma-read32 (+ +shared+ #x48))
               (dev-dma-read32 (+ +shared+ #x4C)))
         '(0 0))
  (check "DSI DCS short and long writes reflected in readback"
         (list (dev-dma-read32 (+ +shared+ #x64))
               (dev-dma-read32 (+ +shared+ #x68))
               (dev-dma-read32 (+ +shared+ #x6C))
               (dev-dma-read32 (+ +shared+ #x70))
               (dev-dma-read32 (+ +shared+ #x74))
               (dev-dma-read32 (+ +shared+ #x78))
               (dev-dma-read32 (+ +shared+ #x7C)))
         '(#x9C #xD0 #x55 #x21 #xCD #x2C #x03))
  (check "DSI HOST_CONTROL PERIPH_RESET restores panel defaults"
         (list (dev-dma-read32 (+ +shared+ #x80))
               (dev-dma-read32 (+ +shared+ #x84))
               (dev-dma-read32 (+ +shared+ #x88))
               (dev-dma-read32 (+ +shared+ #x8C)))
         '(0 #x80 #x77 0))
  (check "unmapped MMIO count" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_sor1_dpaux1_mipi_dsi: all passed~%"))

(run-test)
