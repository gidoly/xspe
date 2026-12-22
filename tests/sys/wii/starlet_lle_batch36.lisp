;;;; starlet_lle_batch36.lisp - Wii LLE Batch 36: Hollywood SI SICOMCSR/SISR
;;;; and AI AICR subword W1C/trigger/reset safety.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. SI SICOMCSR (#x0D806434) sibling subword write preserves masks/lengths without W1C-clearing TCINT/RDSTINT.
(setf sys.gc::*si-sr* (ash 1 29))       ; ch0 RDST bit so si-update-interrupts keeps RDSTINT latched
(setf sys.gc::*si-csr* #xD8050402)      ; TCINT | TCINTMSK | RDSTINT | RDSTINTMSK | OUTLNGTH=5 | INLNGTH=4 | CHANNEL=1
(let ((pre (arm-bus-read32 #x0D806434)))
  (arm-bus-write8 #x0D806435 #x03)      ; byte 1 write: INLNGTH=3 (must NOT W1C TCINT/RDSTINT)
  (let ((b1 (arm-bus-read32 #x0D806434)))
    (arm-bus-write8 #x0D806437 #xC0)    ; byte 3 write: W1C TCINT, keep TCINTMSK
    (format t "si-csr: pre ~8,'0X b1 ~8,'0X b3 ~8,'0X~%"
            pre b1 (arm-bus-read32 #x0D806434))))

;; 2. SI SICOMCSR (#x0D806434) sibling subword write masks out TSTART (bit 0) without re-executing si-transfer.
(setf sys.gc::*si-sr* 0)
(setf sys.gc::*si-csr* #x00020103)      ; OUTLNGTH=2 | INLNGTH=1 | CHANNEL=1 | TSTART=1
(arm-bus-write8 #x0D806435 #x01)        ; byte 1 write must NOT trigger si-transfer (no TCINT/COMERR)
(format t "si-csr-tstart: after ~8,'0X~%"
        (arm-bus-read32 #x0D806434))

;; 3. SI SISR (#x0D806438) pure W1C subword write does NOT clear sibling channels' error bits.
(setf sys.gc::*si-sr* #x08040201)       ; ch0 bit 27 | ch1 bit 18 | ch2 bit 9 | ch3 bit 0
(let ((pre (arm-bus-read32 #x0D806438)))
  (arm-bus-write8 #x0D806438 #x01)      ; byte 0 W1C clears only ch3 bit 0
  (let ((b0 (arm-bus-read32 #x0D806438)))
    (arm-bus-write8 #x0D80643B #x08)    ; byte 3 W1C clears only ch0 bit 27
    (format t "si-sr: pre ~8,'0X b0 ~8,'0X b3 ~8,'0X~%"
            pre b0 (arm-bus-read32 #x0D806438))))

;; 4. AI AICR (#x0D806C00) sibling subword write preserves R/W bits without W1C-clearing AIINT.
(setf sys.gc::*aicr* #x0000004E)        ; AIDFR | AIINT | AIINTMSK | AISFR
(setf sys.gc::*aiscnt* 1234)
(let ((pre (arm-bus-read32 #x0D806C00)))
  (arm-bus-write8 #x0D806C01 #x00)      ; byte 1 write must NOT W1C-clear AIINT
  (let ((b1 (arm-bus-read32 #x0D806C00))
        (c1 (arm-bus-read32 #x0D806C08)))
    (arm-bus-write8 #x0D806C00 #x4E)    ; byte 0 W1C AIINT, keep AIDFR|AIINTMSK|AISFR
    (format t "ai-cr: pre ~8,'0X b1 ~8,'0X cnt ~D b0 ~8,'0X~%"
            pre b1 c1 (arm-bus-read32 #x0D806C00))))

;; 5. AI AICR (#x0D806C00) sibling subword write masks out SCRESET (bit 5) without zeroing sample counter.
(setf sys.gc::*aicr* #x00000026)        ; SCRESET | AIINTMSK | AISFR
(setf sys.gc::*aiscnt* 567)
(arm-bus-write8 #x0D806C02 #x00)        ; byte 2 write must mask out SCRESET
(format t "ai-screset: cr ~8,'0X cnt ~D~%"
        (arm-bus-read32 #x0D806C00)
        (arm-bus-read32 #x0D806C08))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
