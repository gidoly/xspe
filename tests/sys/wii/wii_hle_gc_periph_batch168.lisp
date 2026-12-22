;;;; wii_hle_gc_periph_batch168.lisp - Wii/GC HLE/MLE Batch 168:
;;;;   - EXI: SRAM header/flags, RTC write+read advance, Memory Card Slot A
;;;;     attach/ID/status/erase/program/read/chip-erase/detach, EXI2 AD16 ID+R/W.
;;;;   - SI: GameCube controller ID (00h), origin (41h), recalibrate (42h),
;;;;     poll+rumble (40h), reset (FFh), and empty-channel COMERR/NOREP.
;;;;   - AI/DSP: AI 48 kHz sample counter + AIIT IRQ, DSP init mail, ARAM DMA
;;;;     round-trip + ARINT.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w16 (pa v) (gc-write16 pa v))
(defun r16 (pa) (gc-read16 pa))
(defun hex (v w) (format nil "~V,'0X" w v))

(defun exi-imm-ch (ch data len rw)
  (let ((base (+ #x0C006800 (* ch #x14))))
    (w32 (+ base #x10) data)
    (w32 (+ base #x0C) (logior 1 (ash rw 2) (ash (- len 1) 4)))
    (r32 (+ base #x10))))

(defun si-exec (ch out-len in-len)
  (w32 #x0C006434 (logior 1 (ash ch 1) (ash in-len 8) (ash out-len 16)))
  nil)

(gc-reset)
(dol-boot)
(ref-hid-reset)
(w32 #x0C003000 #xFFFFFFFF)

;; 1. EXI IPL: SRAM header + RTC write/read advancing with *now*
(w32 #x0C006800 #x104)
(exi-imm-ch 0 #x20000100 4 1)
(let ((sram-hdr (exi-imm-ch 0 0 4 0)))
  (w32 #x0C006800 #x004)
  (w32 #x0C006800 #x104)
  (exi-imm-ch 0 #xA0000000 4 1)
  (exi-imm-ch 0 #x12345678 4 1)
  (w32 #x0C006800 #x004)
  (w32 #x0C006800 #x104)
  (exi-imm-ch 0 #x20000000 4 1)
  (let ((rtc-w (exi-imm-ch 0 0 4 0)))
    (w32 #x0C006800 #x004)
    (setq *now* (+ *now* (* 3 +cpu-hz+)))
    (w32 #x0C006800 #x104)
    (exi-imm-ch 0 #x20000000 4 1)
    (let ((rtc-a (exi-imm-ch 0 0 4 0)))
      (w32 #x0C006800 #x004)
      (format t "exi-rtc-sram: sram ~A rtc-w ~A rtc-a ~A~%"
              (hex sram-hdr 8) (hex rtc-w 8) (hex rtc-a 8)))))

;; 2. EXI Memory Card Slot A: attach/EXT, ID, status, erase, program, read, chip erase, detach
(let ((ext0 (ldb (byte 1 12) (r32 #x0C006800))))
  (exi-card-attach 0)
  (let ((ext1 (ldb (byte 1 12) (r32 #x0C006800))))
    (w32 #x0C006800 #x084)
    (exi-imm-ch 0 #x00000000 2 1)
    (let ((mc-id (exi-imm-ch 0 0 4 0)))
      (w32 #x0C006800 #x004)
      (w32 #x0C006800 #x084)
      (exi-imm-ch 0 #x83000000 1 1)
      (let ((mc-st (ash (exi-imm-ch 0 0 1 0) -24)))
        (w32 #x0C006800 #x004)
        ;; Block erase 0
        (w32 #x0C006800 #x084)
        (exi-imm-ch 0 #xF1000000 3 1)
        (w32 #x0C006800 #x004)
        ;; Program 4 bytes at sector 0
        (w32 #x0C006800 #x084)
        (exi-imm-ch 0 #xF2000000 4 1)
        (exi-imm-ch 0 #x00000000 1 1)
        (exi-imm-ch 0 #xDEADBEEF 4 1)
        (w32 #x0C006800 #x004)
        ;; Read back 4 bytes from sector 0
        (w32 #x0C006800 #x084)
        (exi-imm-ch 0 #x52000000 4 1)
        (exi-imm-ch 0 #x00000000 1 1)
        (let ((mc-rd (exi-imm-ch 0 0 4 0)))
          (w32 #x0C006800 #x004)
          ;; Chip erase
          (w32 #x0C006800 #x084)
          (exi-imm-ch 0 #xF4000000 1 1)
          (w32 #x0C006800 #x004)
          ;; Read back after chip erase
          (w32 #x0C006800 #x084)
          (exi-imm-ch 0 #x52000000 4 1)
          (exi-imm-ch 0 #x00000000 1 1)
          (let ((mc-ce (exi-imm-ch 0 0 4 0)))
            (w32 #x0C006800 #x004)
            (exi-card-detach 0)
            (let ((ext2 (ldb (byte 1 12) (r32 #x0C006800))))
              (format t "exi-mc-a: ext ~D/~D/~D id ~A st ~A rd ~A ce ~A~%"
                      ext0 ext1 ext2 (hex mc-id 8) (hex mc-st 2) (hex mc-rd 8) (hex mc-ce 8)))))))))

;; 3. EXI2 AD16 ID + scratchpad R/W
(w32 #x0C006828 #x080)
(exi-imm-ch 2 #x00000000 4 1)
(let ((ad-id (exi-imm-ch 2 0 4 0)))
  (w32 #x0C006828 #x000)
  (w32 #x0C006828 #x080)
  (exi-imm-ch 2 #xA0000000 4 1)
  (exi-imm-ch 2 #xCAFEBABE 4 1)
  (w32 #x0C006828 #x000)
  (w32 #x0C006828 #x080)
  (exi-imm-ch 2 #xA2000000 4 1)
  (let ((ad-rw (exi-imm-ch 2 0 4 0)))
    (w32 #x0C006828 #x000)
    (format t "exi-ad16: id ~A rw ~A~%" (hex ad-id 8) (hex ad-rw 8))))

;; 4. SI: ID (00h), origin (41h), recalibrate (42h), poll+rumble (40h), reset (FFh), empty ch1 NOREP
(w32 #x0C006480 #x00000000)
(si-exec 0 1 3)
(let ((id0 (r32 #x0C006480)))
  (w32 #x0C006480 #x41000000)
  (si-exec 0 1 10)
  (let ((o0 (r32 #x0C006480))
        (o1 (r32 #x0C006484)))
    (w32 #x0C006480 #x42000000)
    (si-exec 0 1 10)
    (let ((rc0 (r32 #x0C006480)))
      (w32 #x0C006480 #x40030100)
      (si-exec 0 3 8)
      (let ((pr (aref *si-rumble* 0))
            (phi (r32 #x0C006480)))
        (w32 #x0C006480 #xFF000000)
        (si-exec 0 1 3)
        (let ((rr (aref *si-rumble* 0))
              (rid (r32 #x0C006480)))
          (w32 #x0C006480 #x00000000)
          (si-exec 1 1 3)
          (let ((comerr (ldb (byte 1 29) (r32 #x0C006434)))
                (norep1 (ldb (byte 1 19) (r32 #x0C006438))))
            (format t "si-pad: id ~A orig ~A/~A recal ~A poll-r ~D/~A rst-r ~D/~A ch1-err ~D/~D~%"
                    (hex id0 8) (hex o0 8) (hex o1 8) (hex rc0 8)
                    pr (hex phi 8) rr (hex rid 8) comerr norep1)))))))

;; 5. AI + DSP: 48 kHz sample counter + AIIT IRQ, DSP init mail, ARAM DMA round-trip + ARINT
(w32 #x0C006C0C 96)
(w32 #x0C006C00 #x27) ; PSTAT=1, AISFR=1 (48 kHz), AIINTMSK=1, SCRESET=1
(setq *now* (+ *now* (floor +cpu-hz+ 1000)))
(let ((cnt (r32 #x0C006C08)))
  (setq *now* (+ *now* (floor +cpu-hz+ 1000)))
  (run-events)
  (let ((aiint (ldb (byte 1 3) (r32 #x0C006C00)))
        (ai-pi (if (/= (logand (r32 #x0C003000) +int-ai+) 0) 1 0)))
    (w16 #x0C00500A 0) ; clear DSPInit & HALT -> triggers init mail #x80544348
    (let* ((mh (r16 #x0C005004))
           (ml (r16 #x0C005006))
           (init-m (logior (ash mh 16) ml)))
      (w32 #x00100000 #x12345678)
      (w32 #x00100100 0)
      (w16 #x0C005020 #x0010)
      (w16 #x0C005022 #x0000)
      (w16 #x0C005024 #x0000)
      (w16 #x0C005026 #x0000)
      (w16 #x0C005028 #x0000)
      (w16 #x0C00502A #x0020) ; MM -> ARAM 32 bytes
      (setq *now* (+ *now* 64))
      (run-events)
      (let ((arint (ldb (byte 1 5) (r16 #x0C00500A))))
        (w16 #x0C005020 #x0010)
        (w16 #x0C005022 #x0100)
        (w16 #x0C005024 #x0000)
        (w16 #x0C005026 #x0000)
        (w16 #x0C005028 #x8000)
        (w16 #x0C00502A #x0020) ; ARAM -> MM 32 bytes
        (setq *now* (+ *now* 64))
        (run-events)
        (format t "ai-dsp: cnt ~D aiint ~D/~D init ~A aram ~A arint ~D~%"
                cnt aiint ai-pi (hex init-m 8) (hex (r32 #x00100100) 8) arint)))))

(format t "batch168-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
