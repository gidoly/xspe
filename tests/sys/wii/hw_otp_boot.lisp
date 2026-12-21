;;;; hw_otp_boot.lisp - Wii LLE Slice 30 tests: Hollywood HW_BOOT0, HW_OTP_CMD/DATA, and misc regs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live Wii titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))

(gc-reset)
(dol-boot)

;; 1. Reset defaults
(format t "otp-boot-def: ~8,'0X/~8,'0X/~8,'0X clk ~8,'0X rst ~8,'0X cmp ~8,'0X ver ~8,'0X~%"
        (r32 #x0D80018C) (r32 #x0D8001EC) (r32 #x0D8001F0)
        (r32 #x0D800190) (r32 #x0D800194) (r32 #x0D800198) (r32 #x0D800214))

;; 2. HW_BOOT0 (0D80018Ch): normal bits R/W, bit 12 sticky-1 until hw-reset
(w32 #x0D80018C #x000000A5)
(let ((b-rw (r32 #x0D80018C)))
  (w32 #x0D80018C #x0000105A)
  (let ((b-set (r32 #x0D80018C)))
    (w32 #x0D80018C #x00000000)
    (let ((b-zero (r32 #x0D80018C)))
      (w32 #x0D80018C #x000000F0)
      (let ((b-mod (r32 #x0D80018C)))
        (hw-reset)
        (format t "boot0: rw ~8,'0X set ~8,'0X zero ~8,'0X mod ~8,'0X rst ~8,'0X~%"
                b-rw b-set b-zero b-mod (r32 #x0D80018C))))))

;; 3. HW_OTP_CMD (0D8001ECh) / HW_OTP_DATA (0D8001F0h): bit 31 latch, retention, RO data
(w32 #x0D8001EC #x00000009)
(let ((c-no (r32 #x0D8001EC))
      (d-no (r32 #x0D8001F0)))
  (w32 #x0D8001EC #x80000000)
  (let ((d-0 (r32 #x0D8001F0)))
    (w32 #x0D8001EC #x00000009)
    (let ((d-keep (r32 #x0D8001F0)))
      (w32 #x0D8001EC #x80000009)
      (let ((d-9 (r32 #x0D8001F0)))
        (w32 #x0D8001F0 #xDEADBEEF)
        (let ((d-ro (r32 #x0D8001F0)))
          (w32 #x0D8001EC #x8000001F)
          (format t "otp: nolatch ~8,'0X/~8,'0X i0 ~8,'0X keep ~8,'0X i9 ~8,'0X ro ~8,'0X i31 ~8,'0X~%"
                  c-no d-no d-0 d-keep d-9 d-ro (r32 #x0D8001F0)))))))

;; 4. HW_CLOCKS/HW_COMPAT R/W, HW_VERSION RO, mirrored 0D0001ECh/0D0001F0h, and hw-reset
(w32 #x0D800190 #x12345678)
(w32 #x0D800198 #x0000CAFE)
(w32 #x0D800214 #xDEADBEEF)
(w32 #x0D0001EC #x80000009)
(let ((clk (r32 #x0D800190))
      (cmp (r32 #x0D800198))
      (ver (r32 #x0D800214))
      (m0 (r32 #x0D0001F0))
      (m1 (r32 #x0D8001F0)))
  (hw-reset)
  (format t "hw-misc: clk ~8,'0X cmp ~8,'0X ver ~8,'0X mir ~8,'0X/~8,'0X rst ~8,'0X/~8,'0X/~8,'0X/~8,'0X~%"
          clk cmp ver m0 m1
          (r32 #x0D8001EC) (r32 #x0D8001F0) (r32 #x0D800190) (r32 #x0D800198)))

(format t "hw-otp-boot-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
