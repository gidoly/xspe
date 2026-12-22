;;;; starlet_lle_batch32.lisp - Wii LLE Batch 32: SDHC0/SDHC1 subword TRANSFER_MODE vs
;;;; COMMAND safety, CLOCK_CTRL/TIMEOUT_CTRL/SW_RESET subword safety, and FIQ routing
;;;; for level-sensitive SD0/SD1/GPIOB HW_ARMIRQFLAG re-assertion.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. SDHC0/SDHC1 subword TRANSFER_MODE (bits 15:0) must not re-execute COMMAND (bits 31:16).
(arm-bus-write32 #x0D070034 #x03)               ; SD0 INT_STATUS_EN (CMD_COMPLETE | XFER_COMPLETE)
(arm-bus-write32 #x0D070038 #x03)               ; SD0 INT_SIGNAL_EN
(arm-bus-write32 #x0D070008 #x000001AA)         ; SD0 ARG for CMD8
(arm-bus-write16 #x0D07000C #x0010)             ; SD0 TRANSFER_MODE only: must not execute CMD
(let ((s0-pre-cmd (arm-bus-read32 #x0D07000C))
      (s0-pre-sts (arm-bus-read32 #x0D070030))
      (s0-pre-rsp (arm-bus-read32 #x0D070010)))
  (arm-bus-write16 #x0D07000E #x0800)           ; SD0 COMMAND = CMD8 (upper 16 bits)
  (let ((s0-rsp1 (arm-bus-read32 #x0D070010))
        (s0-sts1 (arm-bus-read32 #x0D070030)))
    (arm-bus-write32 #x0D070030 #x01)           ; clear CMD_COMPLETE
    (arm-bus-write32 #x0D070008 #x00000255)     ; change ARG
    (arm-bus-write16 #x0D07000C #x0012)         ; update TRANSFER_MODE only
    (arm-bus-write8  #x0D07000C #x16)           ; update TRANSFER_MODE low byte only
    (format t "sd0-subcmd: pre ~8,'0X/~8,'0X/~8,'0X cmd8 ~8,'0X/~8,'0X after ~8,'0X/~8,'0X/~8,'0X~%"
            s0-pre-cmd s0-pre-sts s0-pre-rsp
            s0-rsp1 s0-sts1
            (arm-bus-read32 #x0D07000C)
            (arm-bus-read32 #x0D070010)
            (arm-bus-read32 #x0D070030))))

(arm-bus-write32 #x0D080034 #x03)               ; SD1 INT_STATUS_EN
(arm-bus-write32 #x0D080038 #x03)               ; SD1 INT_SIGNAL_EN
(arm-bus-write32 #x0D080008 #x00000155)         ; SD1 ARG for CMD8
(arm-bus-write16 #x0D08000C #x0004)             ; SD1 TRANSFER_MODE only
(arm-bus-write16 #x0D08000E #x0800)             ; SD1 COMMAND = CMD8
(let ((s1-rsp1 (arm-bus-read32 #x0D080010))
      (s1-sts1 (arm-bus-read32 #x0D080030)))
  (arm-bus-write32 #x0D080030 #x01)             ; clear CMD_COMPLETE
  (arm-bus-write32 #x0D080008 #x000002AA)       ; change ARG
  (arm-bus-write8  #x0D08000C #x06)             ; update TRANSFER_MODE low byte only
  (format t "sd1-subcmd: cmd8 ~8,'0X/~8,'0X after ~8,'0X/~8,'0X/~8,'0X~%"
          s1-rsp1 s1-sts1
          (arm-bus-read32 #x0D08000C)
          (arm-bus-read32 #x0D080010)
          (arm-bus-read32 #x0D080030)))

;; 2. SDHC0/SDHC1 subword CLOCK_CTRL/TIMEOUT_CTRL/SW_RESET (#x2C) safety.
(arm-bus-write32 #x0D07002C #x00000001)         ; SD0 internal clock enable (-> #x00000003)
(arm-bus-write8  #x0D07002E #x0E)               ; SD0 TIMEOUT_CTRL byte 2 only
(let ((s0-clk (arm-bus-read32 #x0D07002C))
      (s0-arg1 (arm-bus-read32 #x0D070008)))
  (arm-bus-write8 #x0D07002F #x01)              ; SD0 SW_RESET_ALL (bit 24)
  (let ((s0-rst-clk (arm-bus-read32 #x0D07002C))
        (s0-rst-arg (arm-bus-read32 #x0D070008)))
    (arm-bus-write32 #x0D08002C #x00000005)     ; SD1 internal + SD clock enable (-> #x00000007)
    (arm-bus-write8  #x0D08002E #x0A)           ; SD1 TIMEOUT_CTRL byte 2 only
    (let ((s1-clk (arm-bus-read32 #x0D08002C)))
      (arm-bus-write8 #x0D08002F #x01)          ; SD1 SW_RESET_ALL
      (format t "sd-subrst: s0 ~8,'0X/~8,'0X -> ~8,'0X/~8,'0X s1 ~8,'0X -> ~8,'0X~%"
              s0-clk s0-arg1 s0-rst-clk s0-rst-arg
              s1-clk (arm-bus-read32 #x0D08002C)))))

;; 3. FIQ routing & level-sensitive HW_ARMIRQFLAG re-assertion for SD0/SD1/GPIOB.
(arm-bus-write32 #x0D800038 #xFFFFFFFF)
(arm-bus-write32 #x0D80003C #x00000000)         ; HW_ARMIRQMASK = 0
(arm-bus-write32 #x0D800040 (logior sys.gc::+hw-irq-sd0+
                                    sys.gc::+hw-irq-sd1+
                                    sys.gc::+hw-irq-gpio+))
(setf (aref sys.gc::*hw-sdhc* 11) #x01)
(arm-bus-write32 #x0D070034 #x01)
(arm-bus-write32 #x0D070038 #x01)
(setf (aref sys.gc::*hw-sdhc* 27) #x02)
(arm-bus-write32 #x0D080034 #x02)
(arm-bus-write32 #x0D080038 #x02)
(setf (aref sys.gc::*hw-gpio* 4) #x04)
(arm-bus-write32 #x0D8000D4 #x04)
(let ((f0 (arm-bus-read32 #x0D800038))
      (i0 (arm-irq-line *starlet*))
      (q0 (arm-fiq-line *starlet*)))
  (arm-bus-write32 #x0D800038 #xFFFFFFFF)       ; W1C while sources remain asserted
  (let ((f1 (arm-bus-read32 #x0D800038))
        (i1 (arm-irq-line *starlet*))
        (q1 (arm-fiq-line *starlet*)))
    (arm-bus-write32 #x0D070030 #x01)
    (arm-bus-write32 #x0D080030 #x02)
    (arm-bus-write32 #x0D8000D0 #x04)
    (format t "fiq-level: f0 ~8,'0X/~D/~D f1 ~8,'0X/~D/~D f2 ~8,'0X/~D/~D~%"
            f0 i0 q0 f1 i1 q1
            (arm-bus-read32 #x0D800038)
            (arm-irq-line *starlet*)
            (arm-fiq-line *starlet*))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
