;;;; ccplex_xusb_dfll_dvfs.lisp - T210 CCPLEX EL1 driving XUSB complex
;;;; (PADCTL 0x7009F000, host IPFS 0x70099000, host PCI config/CSB/ARU mailbox 0x70098000,
;;;; host xHCI 0x70090000, device controller 0x700D0000) and DFLL CL-DVFS (0x70110000).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot (XUSB GIC SPI wiring not modelled in soc.lisp).

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+    #xFFFFFFFF)
(defconstant +car+    #x60006000)
(defconstant +flow+   #x60007000)
(defconstant +sb+     #x6000C000)
(defconstant +pmc+    #x7000E400)
(defconstant +tzram+  #x7C010000)

(defconstant +xusb-xhci+   #x70090000)
(defconstant +xusb-hcfg+   #x70098000)
(defconstant +xusb-hipfs+  #x70099000)
(defconstant +xusb-padctl+ #x7009F000)
(defconstant +xusb-dctl+   #x700D0000)
(defconstant +dfll+        #x70110000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

;; Minimal AArch64 instruction encoders (matched against ccplex_rtc_i2c_pmc).
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defvar *emit-pc* 0)
(defvar *emit-n* 0)
(defvar *ccplex-powered* nil)

(defun emit-begin ()
  (setq *emit-pc* +tzram+ *emit-n* 0))

(defun emit (insn)
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4) *emit-n* (+ *emit-n* 1)))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-w32 (off val)
  (emit-imm32 1 val)
  (emit (a64-strw 1 0 off)))

(defun emit-r32 (rd off)
  (emit (a64-ldrw rd 0 off)))

(defun emit-el3-to-el1 (target-pa)
  ;; SCR_EL3.RW=1, NS=0 (0x400) so EL1 executes safely from TZRAM.
  (emit #xD2808000) ; movz x0, #0x400
  (emit #xD51E1100) ; msr scr_el3, x0
  (emit #xD28078A0) ; movz x0, #0x3C5 (EL1h, DAIF masked)
  (emit #xD51E4000) ; msr spsr_el3, x0
  (emit-imm32 0 target-pa)
  (emit #xD51E4020) ; msr elr_el3, x0
  (emit #xD5033FDF) ; isb
  (emit #xD69F03E0)) ; eret

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun emit-run-el1 (body-fn)
  (emit-begin)
  ;; Leave fixed 16-word stub for EL3->EL1 trampoline at +tzram+.
  (let ((entry (+ +tzram+ #x40)))
    (emit-el3-to-el1 entry)
    (setq *emit-pc* entry)
    (funcall body-fn)
    (emit #x14000000)) ; b .
  (unless *ccplex-powered*
    (power-on-parts '(0 15 14))
    (w32 (+ +flow+ #x040) 1)     ; FLOW_CTLR_RAM_REPAIR
    (w32 (+ +sb+ #x230) +tzram+) ; SB_AA64_RESET_LOW
    (w32 (+ +sb+ #x234) 0)       ; SB_AA64_RESET_HIGH
    (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
    (setq *ccplex-powered* t))
  ;; Step enough cycles for EL3 trampoline + EL1 body to settle at `b .`.
  (dotimes (i (+ *emit-n* 4)) (ccplex-step)))

(defun reset-for-el1 ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0 *ccplex-powered* nil))

(defun reg-x (n)
  (aref (a64-x (aref *ccplex* 0)) n))

(defun test-ccplex-xusb-bringup ()
  (reset-for-el1)
  ;; Pass 1: PADCTL UPHY PLL P0 lock/cal, host IPFS idle, CSB Falcon HLE start, xHCI init/reset/doorbell.
  (emit-run-el1
   (lambda ()
     ;; PADCTL UPHY PLL P0
     (emit-imm32 0 +xusb-padctl+)
     (emit-w32 #x360 #x0190001F)  ; ENABLE=1 -> LOCKDET_STATUS (15)
     (emit-r32 2 #x360)
     (emit-w32 #x364 1)           ; CAL_EN=1 -> CAL_DONE (1)
     (emit-r32 3 #x364)
     (emit-w32 #x37C #x00071333)  ; RCAL_EN=1 (12) -> RCAL_DONE (31)
     (emit-r32 4 #x37C)
     ;; Host IPFS idle bits
     (emit-imm32 0 +xusb-hipfs+)
     (emit-r32 5 #x180)
     ;; Host PCI config: CSB page 0x80D (0x101A00 >> 9) for Falcon firmware metadata
     (emit-imm32 0 +xusb-hcfg+)
     (emit-w32 #x41C #x80D)
     (emit-w32 #x800 #x00010000)  ; ILOAD_ATTR = size
     (emit-w32 #x804 #x80100000)  ; MP_ILOAD_BASE_LO
     (emit-w32 #x808 #x00000000)  ; MP_ILOAD_BASE_HI
     (emit-w32 #x814 1)           ; L2IMEMOP_TRIG
     (emit-r32 6 #x818)           ; L2IMEMOP_RESULT (VLD bit 31)
     ;; CSB page 0: BOOTVEC + FALCON_CPUCTL.STARTCPU (HLE firmware up)
     (emit-w32 #x41C 0)
     (emit-w32 #x904 #x00000100)  ; FALCON_BOOTVEC
     (emit-w32 #x900 2)           ; FALCON_CPUCTL.STARTCPU
     (emit-r32 7 #x900)           ; FALCON_CPUCTL (0 = running)
     ;; Host xHCI capabilities, HCRST, RS, IMAN/ERDP, doorbell 0
     (emit-imm32 0 +xusb-xhci+)
     (emit-r32 8 #x00)            ; CAPLENGTH/HCIVERSION
     (emit-r32 9 #x04)            ; HCSPARAMS1
     (emit-r32 10 #x24)           ; USBSTS (CNR cleared, HCH=1)
     (emit-w32 #x20 2)            ; USBCMD.HCRST
     (emit-r32 11 #x20)           ; USBCMD (0 = HCRST self-cleared)
     (emit-r32 12 #x24)           ; USBSTS (CNR stays clear, HCH=1)
     (emit-w32 #x820 2)           ; IMAN0.IE = 1
     (emit-w32 #x838 #x80120000)  ; ERDP0
     (emit-w32 #x20 1)            ; USBCMD.RS = 1
     (emit-r32 13 #x24)           ; USBSTS (HCH cleared -> 0)
     (emit-w32 #xC00 1)           ; DB0 doorbell
     (emit-r32 14 #xC00)))
  (check "CCPLEX EL1 at EL1 after XUSB PADCTL/Falcon/xHCI pass"
         (a64-el (aref *ccplex* 0)) 1)
  (check "CCPLEX EL1 XUSB PADCTL UPHY PLL P0 lock/cal/rcal"
         (list (reg-x 2) (reg-x 3) (reg-x 4))
         '(#x0190801F 3 #x80071333))
  (check "CCPLEX EL1 XUSB host IPFS idle and L2IMEMOP VLD"
         (list (reg-x 5) (reg-x 6) (reg-x 7))
         '(#x800E8E40 #x80000001 0))
  (check "CCPLEX EL1 XUSB xHCI caps, HCRST, RS, and doorbell"
         (list (reg-x 8) (reg-x 9) (reg-x 10) (reg-x 11) (reg-x 12) (reg-x 13) (reg-x 14))
         '(#x01000020 #x09000120 1 0 1 0 1))

  ;; Seed xHCI RW1C status bits (USBSTS.EINT bit 3, IMAN0.IP bit 0, ERDP0.EHB bit 3)
  ;; and verify EL1 RW1C clearing + ARU firmware mailbox ACK/NAK + device EP_STCHG.
  (let ((xhci (dev.soc.tegra::txusb-xhci *xusb*)))
    (dev-set-bits xhci #x24 #x08)
    (dev-set-bits xhci #x820 #x01)
    (dev-set-bits xhci #x838 #x08))
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (emit-run-el1
   (lambda ()
     ;; xHCI RW1C clears
     (emit-imm32 0 +xusb-xhci+)
     (emit-w32 #x24 #x08)         ; W1C USBSTS.EINT
     (emit-r32 2 #x24)
     (emit-w32 #x820 #x03)        ; W1C IMAN0.IP while preserving IE=1
     (emit-r32 3 #x820)
     (emit-w32 #x838 #x80120008)  ; W1C ERDP0.EHB while preserving dequeue pointer
     (emit-r32 4 #x838)
     ;; ARU firmware mailbox valid cmd (1) -> ACK (0x80)
     (emit-imm32 0 +xusb-hcfg+)
     (emit-w32 #xE8 #x0100ABCD)
     (emit-w32 #xE4 #x40000000)
     (emit-r32 5 #xEC)
     (emit-r32 6 #xE4)
     (emit-r32 7 #xF0)
     (emit-w32 #xE4 #x20000000)   ; clear CMD bit 29
     (emit-r32 8 #xE4)
     ;; ARU firmware mailbox unknown cmd (0x7F) -> NAK (0x81)
     (emit-w32 #xE8 #x7F123456)
     (emit-w32 #xE4 #x40000000)
     (emit-r32 9 #xEC)
     ;; Device controller EP_RELOAD/EP_HALT/EP_PAUSE/EP_STCHG
     (emit-imm32 0 +xusb-dctl+)
     (emit-r32 10 #x58)           ; EP_RELOAD reads 0
     (emit-w32 #x50 #x03)         ; EP_HALT bits 0,1
     (emit-w32 #x54 #x04)         ; EP_PAUSE bit 2
     (emit-r32 11 #x5C)           ; EP_STCHG = 7
     (emit-w32 #x5C #x07)         ; W1C EP_STCHG
     (emit-r32 12 #x5C)))
  (check "CCPLEX EL1 XUSB xHCI RW1C clears USBSTS.EINT, IMAN0.IP, ERDP0.EHB"
         (list (reg-x 2) (reg-x 3) (reg-x 4))
         '(0 2 #x80120000))
  (check "CCPLEX EL1 XUSB ARU mailbox ACK/clear and unknown-cmd NAK"
         (list (reg-x 5) (reg-x 6) (reg-x 7) (reg-x 8) (reg-x 9))
         '(#x8000ABCD #x20000000 1 0 #x81000000))
  (check "CCPLEX EL1 XUSB device EP_RELOAD and EP_STCHG W1C"
         (list (reg-x 10) (reg-x 11) (reg-x 12))
         '(0 7 0)))

(defun test-ccplex-dfll-dvfs ()
  (reset-for-el1)
  ;; Pass 1 (now = 0): check reset values, program LUT, enable closed-loop DVFS (MULT=40 -> VAL=80).
  (emit-run-el1
   (lambda ()
     (emit-imm32 0 +dfll+)
     (emit-r32 2 #x04)            ; CONFIG reset (6)
     (emit-r32 3 #x14)            ; FREQ_REQ reset (0xFF40)
     (emit-r32 4 #x20)            ; OUTPUT_CFG reset (0x50200000)
     (emit-w32 #x200 #x10)        ; LUT[0]
     (emit-w32 #x204 #x20)        ; LUT[1]
     (emit-r32 5 #x200)
     (emit-r32 6 #x204)
     (emit-w32 #x20 #x50201400)   ; I2C_ENABLE=1, MIN=0x14
     (emit-w32 #x28 6)            ; MONITOR_CTRL = 6 (DVCO)
     (emit-w32 #x14 #xA8)         ; FREQ_REQ: FREQ_VALID=1, MULT=40
     (emit-w32 #x00 2)            ; CTRL.MODE = 2 (closed loop)
     (emit-r32 7 #x48)            ; I2C_STS = 0x14 << 1 = 0x28
     (emit-r32 8 #x2C)))          ; MONITOR_DATA before lock (0)
  (check "CCPLEX EL1 DFLL reset defaults and LUT readback"
         (list (reg-x 2) (reg-x 3) (reg-x 4) (reg-x 5) (reg-x 6))
         '(6 #xFF40 #x50200000 #x10 #x20))
  (check "CCPLEX EL1 DFLL closed-loop I2C_STS MIN and pre-lock monitor"
         (list (reg-x 7) (reg-x 8))
         '(#x28 0))

  ;; Advance 10 us: sample k = floor(10*51/192) = 2 >= req-k + 2 -> locked at 2*40 = 80.
  (soc-advance 10)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (emit-run-el1
   (lambda ()
     (emit-imm32 0 +dfll+)
     (emit-r32 2 #x2C)            ; MONITOR_DATA: NEW=1, VAL=80
     (emit-r32 3 #x2C)            ; MONITOR_DATA again: NEW=0, VAL=80
     (emit-w32 #x24 #x5E)         ; OUTPUT_FORCE: ENABLE=1, VALUE=0x1E
     (emit-r32 4 #x48)            ; I2C_STS = 0x1E << 1 = 0x3C
     (emit-w32 #x14 #xBC)         ; FREQ_REQ: FREQ_VALID=1, MULT=60
     (emit-r32 5 #x2C)))          ; MONITOR_DATA holds old rate 80 until next lock
  (check "CCPLEX EL1 DFLL lock sample, NEW clear-on-read, OUTPUT_FORCE, and transition hold"
         (list (reg-x 2) (reg-x 3) (reg-x 4) (reg-x 5))
         '(#x00010050 #x00000050 #x3C #x00000050))

  ;; Advance 10 us more (now = 20, k = 5 >= 2 + 2) -> locked at 2*60 = 120; then disable.
  (soc-advance 10)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (emit-run-el1
   (lambda ()
     (emit-imm32 0 +dfll+)
     (emit-r32 2 #x2C)            ; MONITOR_DATA: NEW=1, VAL=120
     (emit-w32 #x00 0)            ; CTRL.MODE = 0 (disabled)
     (emit-r32 3 #x48)))          ; I2C_STS = 0 when disabled
  (check "CCPLEX EL1 DFLL frequency step lock and disable"
         (list (reg-x 2) (reg-x 3))
         '(#x00010078 0))
  (check "no unmapped SoC accesses" *soc-unmapped* 0))

(test-ccplex-xusb-bringup)
(test-ccplex-dfll-dvfs)
(format t "nx_ccplex_xusb_dfll_dvfs: all passed~%")
