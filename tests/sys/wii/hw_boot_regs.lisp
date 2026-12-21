;;;; hw_boot_regs.lisp - Wii live-boot Hollywood MMIO regs: HW_SPARE0, HW_PLLAIEXT, HW_PLLAI.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live Wii titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))

(gc-reset)
(dol-boot)

;; 1. Reset defaults
(format t "hw-boot-def: ~8,'0X/~8,'0X/~8,'0X~%"
        (r32 #x0D800180) (r32 #x0D8001CC) (r32 #x0D8001D0))

;; 2. 32-bit R/W on 0D800xxx and mirror readback on 0D000xxx
(w32 #x0D800180 #x00000100)
(w32 #x0D8001CC #x04B0FFCE)
(w32 #x0D8001D0 #x12345678)
(let ((s0 (r32 #x0D800180))
      (pe (r32 #x0D8001CC))
      (pa (r32 #x0D8001D0))
      (ms0 (r32 #x0D000180))
      (mpe (r32 #x0D0001CC))
      (mpa (r32 #x0D0001D0)))
  (format t "hw-boot-rw: ~8,'0X/~8,'0X/~8,'0X mir ~8,'0X/~8,'0X/~8,'0X~%"
          s0 pe pa ms0 mpe mpa))

;; 3. hw-reset clears them back to 0
(hw-reset)
(format t "hw-boot-rst: ~8,'0X/~8,'0X/~8,'0X~%"
        (r32 #x0D800180) (r32 #x0D8001CC) (r32 #x0D8001D0))

(format t "hw-boot-regs-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
