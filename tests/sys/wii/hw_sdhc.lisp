;;;; hw_sdhc.lisp - Wii LLE Slice 29 tests: Hollywood SDHC0/SDHC1 MMIO and IRQ.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live Wii titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))

(gc-reset)
(dol-boot)

;; 1. CAPABILITIES (RO) and HOST_VER (RO) on SDHC0/SDHC1 and mirrors
(w32 #x0D070040 #xDEADBEEF)
(w32 #x0D080040 #xCAFEBABE)
(w32 #x0D0700FC #x12345678)
(w32 #x0D0800FC #x87654321)
(format t "sdhc-ro: cap ~8,'0X/~8,'0X ver ~X/~X~%"
        (r32 #x0D870040) (r32 #x0D880040)
        (r32 #x0D0700FC) (r32 #x0D0800FC))

;; 2. CLK_CTRL: internal clock enable bit 0 sets stable bit 1; clearing clears it
(w32 #x0D07002C #x000E0101)
(w32 #x0D08002C #x000E0201)
(let ((c0 (r32 #x0D07002C))
      (c1 (r32 #x0D08002C)))
  (w32 #x0D87002C #x000E0100)
  (w32 #x0D88002C #x000E0200)
  (format t "sdhc-clk: en ~8,'0X/~8,'0X dis ~8,'0X/~8,'0X~%"
          c0 c1 (r32 #x0D07002C) (r32 #x0D08002C)))

;; 3. SYSADDR/ARG R/W, channel independence, and mirrors 0D870000h/0D880000h
(w32 #x0D070000 #x01234560)
(w32 #x0D070008 #x11223344)
(w32 #x0D080000 #x10400000)
(w32 #x0D080008 #xAABBCCDD)
(format t "sdhc-rw: s0 ~8,'0X/~8,'0X s1 ~8,'0X/~8,'0X~%"
        (r32 #x0D870000) (r32 #x0D870008)
        (r32 #x0D880000) (r32 #x0D880008))

;; 4. SWRESET bits 24..26 self-clear; bit 24 resets the channel only
(w32 #x0D07002C #x06000101)
(let ((c0-cmd (r32 #x0D07002C))
      (a0-keep (r32 #x0D070008)))
  (w32 #x0D07002C #x01000000)
  (format t "sdhc-rst: cmd ~8,'0X/~8,'0X all ~8,'0X/~8,'0X s1 ~8,'0X~%"
          c0-cmd a0-keep (r32 #x0D07002C) (r32 #x0D070008) (r32 #x0D080008)))

;; 5. IRQ routing: INT_STATUS & INT_SIGNAL_EN drive +hw-irq-sd0+ (#x80) and +hw-irq-sd1+ (#x100)
(w32 #x0C003000 #xFFFFFFFF)
(w32 #x0D000030 #xFFFFFFFF)
(w32 #x0D000034 (logior +hw-irq-sd0+ +hw-irq-sd1+))
(setf (aref *hw-sdhc* 11) #x01)
(setf (aref *hw-sdhc* 27) #x02)
(w32 #x0D070034 #x01)
(w32 #x0D080034 #x02)
(w32 #x0D070038 #x01)
(w32 #x0D080038 #x02)
(let ((f-both (r32 #x0D000030))
      (pi-both (r32 #x0C003000)))
  (w32 #x0D070030 #x01)
  (let ((f-sd1 (r32 #x0D000030)))
    (w32 #x0D080030 #x02)
    (format t "sdhc-irq: both ~X/~X sd1 ~X post ~X/~X~%"
            f-both pi-both f-sd1 (r32 #x0D000030) (r32 #x0C003000))))

;; 6. hw-reset clears both channels
(hw-reset)
(format t "sdhc-hw-rst: s0 ~X/~X s1 ~X/~X~%"
        (r32 #x0D070000) (r32 #x0D070008)
        (r32 #x0D080000) (r32 #x0D080008))

(format t "hw-sdhc-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
