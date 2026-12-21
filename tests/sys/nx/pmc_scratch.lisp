;;;; pmc_scratch.lisp - tests of T210 PMC powergate toggle/RO status and SEC_DISABLE sticky scratch locks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-pmc-pwrgate ()
  (soc-reset)
  (check "PWRGATE_STATUS zero at reset" (soc-read32 #x7000E438) 0)
  ;; Toggle PARTID 0 (CRAIL) ON via PWRGATE_TOGGLE with START (bit 8)
  (w32 #x7000E430 (logior #x100 0))
  (check "PWRGATE_TOGGLE START auto-clears" (logand (soc-read32 #x7000E430) #x100) 0)
  (check "PWRGATE_STATUS bit 0 set after toggle ON" (soc-read32 #x7000E438) 1)
  ;; Toggle PARTID 14 (CE0) ON
  (w32 #x7000E430 (logior #x100 14))
  (check "PWRGATE_STATUS bits 0 and 14 set" (soc-read32 #x7000E438) (logior 1 (ash 1 14)))
  ;; Direct write to PWRGATE_STATUS (RO) is ignored
  (w32 #x7000E438 #xDEADBEEF)
  (check "PWRGATE_STATUS is RO (direct write ignored)" (soc-read32 #x7000E438) (logior 1 (ash 1 14)))
  ;; Toggle without START does not change status
  (w32 #x7000E430 14)
  (check "PWRGATE_TOGGLE without START leaves status unchanged" (soc-read32 #x7000E438) (logior 1 (ash 1 14)))
  ;; Toggle PARTID 0 OFF
  (w32 #x7000E430 (logior #x100 0))
  (check "PWRGATE_STATUS bit 0 cleared after second toggle" (soc-read32 #x7000E438) (ash 1 14))
  ;; REMOVE_CLAMPING_CMD self-clears
  (w32 #x7000E434 #x100)
  (check "REMOVE_CLAMPING_CMD self-clears" (soc-read32 #x7000E434) 0)
  (check "pwrgate test unmapped count is 0" *soc-unmapped* 0))

(defun test-pmc-scratch-locks ()
  (soc-reset)
  ;; SCRATCH0 (50h) and SCRATCH1 (54h) are R/W before locking
  (w32 #x7000E450 #x11223344)
  (w32 #x7000E454 #x55667788)
  (check "SCRATCH0/1 read/write before lock"
         (list (soc-read32 #x7000E450) (soc-read32 #x7000E454))
         '(#x11223344 #x55667788))
  ;; Lock SCRATCH0 via SEC_DISABLE (04h) bit 0
  (w32 #x7000E404 1)
  (check "SEC_DISABLE bit 0 set" (soc-read32 #x7000E404) 1)
  ;; Attempt to clear SEC_DISABLE bit 0 (must be sticky-1)
  (w32 #x7000E404 0)
  (check "SEC_DISABLE bit 0 is sticky-1" (soc-read32 #x7000E404) 1)
  ;; Locked SCRATCH0 ignores writes; unlocked SCRATCH1 still accepts writes
  (w32 #x7000E450 #xAABBCCDD)
  (w32 #x7000E454 #x99AABBCC)
  (check "locked SCRATCH0 preserves value, unlocked SCRATCH1 updates"
         (list (soc-read32 #x7000E450) (soc-read32 #x7000E454))
         '(#x11223344 #x99AABBCC))
  ;; SECURE_SCRATCH0 (B0h) locked via SEC_DISABLE2 (2C4h) bit 0 (sticky-1)
  (w32 #x7000E4B0 #xCAFEBABE)
  (check "SECURE_SCRATCH0 read/write before lock" (soc-read32 #x7000E4B0) #xCAFEBABE)
  (w32 #x7000E6C4 1)
  (w32 #x7000E6C4 0)
  (check "SEC_DISABLE2 bit 0 is sticky-1" (soc-read32 #x7000E6C4) 1)
  (w32 #x7000E4B0 #xDEADC0DE)
  (check "locked SECURE_SCRATCH0 preserves value" (soc-read32 #x7000E4B0) #xCAFEBABE)
  ;; Reset clears sticky locks
  (soc-reset)
  (check "reset clears SEC_DISABLE and SEC_DISABLE2"
         (list (soc-read32 #x7000E404) (soc-read32 #x7000E6C4))
         '(0 0))
  (w32 #x7000E450 #x12345678)
  (check "SCRATCH0 writable again after reset" (soc-read32 #x7000E450) #x12345678)
  (check "scratch test unmapped count is 0" *soc-unmapped* 0))

(test-pmc-pwrgate)
(test-pmc-scratch-locks)
(format t "nx_pmc_scratch: all passed~%")
