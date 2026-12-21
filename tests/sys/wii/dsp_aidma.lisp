;;;; dsp_aidma.lisp - Wii DSP audio DMA block countdown and AIDINT scheduling (UNVERIFIED against live games).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gc)

(defun r16 (pa) (gc-read16 pa))
(defun w16 (pa v) (gc-write16 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w32 (pa v) (gc-write32 pa v))
(defun pass (cycles) (setq *now* (+ *now* cycles)) (run-events))

(gc-reset)

;; Rate and block-cycle checks on Wii (729 MHz): AICR bit 6 (AIDFR) = 0 -> 48 kHz, 1 -> 32 kHz
(let ((blk48 (aid-block-cycles))
      (rate48 (aid-rate)))
  (w32 #x0C006C00 #x40)
  (format t "aid-rate: hz ~D blk ~D; aidfr1 hz ~D blk ~D~%"
          rate48 blk48 (aid-rate) (aid-block-cycles))
  (w32 #x0C006C00 0))

;; Configure DMA start = 00100000h, enable with 2 blocks (48 kHz), AIDINTMSK off
(let ((blk (aid-block-cycles)))
  (w16 #x0C00500A 0)
  (w32 #x0C005030 #x00100000)
  (w16 #x0C005036 #x8002)
  (format t "aid-start: ctrl ~4,'0X left ~D~%" (r16 #x0C005036) (r16 #x0C00503A))

  ;; 1 block elapsed: left 2 -> 1, no AIDINT yet
  (pass blk)
  (format t "aid-b1: left ~D aidint ~D pi ~D~%"
          (r16 #x0C00503A) (ldb (byte 1 3) (r16 #x0C00500A)) (ldb (byte 1 6) (r32 #x0C003000)))

  ;; 2nd block elapsed: AIDINT raised, reloaded to 2, PI line stays 0 while masked off
  (pass blk)
  (format t "aid-b2: left ~D aidint ~D pi ~D~%"
          (r16 #x0C00503A) (ldb (byte 1 3) (r16 #x0C00500A)) (ldb (byte 1 6) (r32 #x0C003000)))

  ;; Enable AIDINTMSK (bit 4): PI line goes high; W1C clear AIDINT (bit 3): both clear
  (w16 #x0C00500A #x10)
  (format t "aid-mask: aidint ~D pi ~D"
          (ldb (byte 1 3) (r16 #x0C00500A)) (ldb (byte 1 6) (r32 #x0C003000)))
  (w16 #x0C00500A #x18)
  (format t ", cleared aidint ~D pi ~D~%"
          (ldb (byte 1 3) (r16 #x0C00500A)) (ldb (byte 1 6) (r32 #x0C003000)))

  ;; Re-armed continuous DMA fires again after 2 more blocks with PI line asserted
  (pass (* 2 blk))
  (format t "aid-rearm: left ~D aidint ~D pi ~D~%"
          (r16 #x0C00503A) (ldb (byte 1 3) (r16 #x0C00500A)) (ldb (byte 1 6) (r32 #x0C003000)))

  ;; Disable bit 15 stops scheduling
  (w16 #x0C005036 #x0002)
  (w16 #x0C00500A #x18)
  (let ((cancelled (if (= (aref *ev-at* ev-aid) ev-never) 1 0)))
    (pass (* 4 blk))
    (format t "aid-off: cancelled ~D aidint ~D pi ~D~%"
            cancelled (ldb (byte 1 3) (r16 #x0C00500A)) (ldb (byte 1 6) (r32 #x0C003000))))

  ;; Re-enable with 3 blocks, then DSPCR.RES clears control, left, and event
  (w16 #x0C005036 #x8003)
  (let ((before (r16 #x0C00503A)))
    (w16 #x0C00500A #x01)
    (format t "aid-res: before ~D ctrl ~4,'0X left ~D cancelled ~D~%"
            before (r16 #x0C005036) (r16 #x0C00503A)
            (if (= (aref *ev-at* ev-aid) ev-never) 1 0))))
