;;;; apb_misc.lisp - tests of T210 APB_MISC RO/strapping/R-W registers and PINMUX_AUX LOCK bit 7.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-apb-misc ()
  (soc-reset)
  ;; GP_HIDREV (804h): T210 (CHIPID 21h, MAJORREV 1, MINORREV 2 -> A02)
  (check "GP_HIDREV reset value is T210 A02 (0x00022110)" (soc-read32 #x70000804) #x00022110)
  (check "GP_HIDREV CHIPID field (15:8) is #x21" (ldb (byte 8 8) (soc-read32 #x70000804)) #x21)
  (w32 #x70000804 #xDEADBEEF)
  (check "GP_HIDREV is RO (write ignored)" (soc-read32 #x70000804) #x00022110)
  ;; PP_STRAPPING_OPT_A (008h): read-only hardware strapping register
  (check "PP_STRAPPING_OPT_A reset value is 0" (soc-read32 #x70000008) 0)
  (w32 #x70000008 #x12345678)
  (check "PP_STRAPPING_OPT_A is RO (write ignored)" (soc-read32 #x70000008) 0)
  ;; GP_ASDBGREG (810h): R/W with byte-lane mask
  (w32 #x70000810 #x11223344)
  (check "GP_ASDBGREG read/write" (soc-read32 #x70000810) #x11223344)
  (soc-write32 #x70000810 #xAABBCCDD #x0000FF00)
  (check "GP_ASDBGREG byte-lane mask write" (soc-read32 #x70000810) #x1122CC44)
  ;; GP_SDMMC1_CLK_LPBK_CONTROL (8D4h): R/W
  (w32 #x700008D4 #x00000001)
  (check "GP_SDMMC1_CLK_LPBK_CONTROL read/write" (soc-read32 #x700008D4) #x00000001)
  (check "apb_misc test unmapped count is 0" *soc-unmapped* 0))

(defun test-pinmux-aux ()
  (soc-reset)
  ;; 7000_3230h: pad register R/W before LOCK (bit 7) is set
  (check "PINMUX_AUX 3230h zero at reset" (soc-read32 #x70003230) 0)
  (w32 #x70003230 #x58)
  (check "PINMUX_AUX 3230h R/W without LOCK" (soc-read32 #x70003230) #x58)
  (w32 #x70003230 #x44)
  (check "PINMUX_AUX 3230h overwritable while unlocked" (soc-read32 #x70003230) #x44)
  ;; Setting LOCK (bit 7) makes the register ignore further writes until reset
  (w32 #x70003230 #xD8)
  (check "PINMUX_AUX 3230h LOCK bit 7 set" (soc-read32 #x70003230) #xD8)
  (w32 #x70003230 #x00)
  (check "PINMUX_AUX 3230h ignores writes while LOCK is set" (soc-read32 #x70003230) #xD8)
  ;; Sibling unlocked register remains writable
  (w32 #x70003234 #x58)
  (check "PINMUX_AUX 3234h still writable while 3230h locked" (soc-read32 #x70003234) #x58)
  ;; Reset clears LOCK and values
  (soc-reset)
  (check "reset clears PINMUX_AUX 3230h and 3234h"
         (list (soc-read32 #x70003230) (soc-read32 #x70003234))
         '(0 0))
  (w32 #x70003230 #x58)
  (check "PINMUX_AUX 3230h writable again after reset" (soc-read32 #x70003230) #x58)
  (check "pinmux test unmapped count is 0" *soc-unmapped* 0))

(test-apb-misc)
(test-pinmux-aux)
(format t "nx_apb_misc: all passed~%")
