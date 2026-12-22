;;;; csnd_sound.lisp - Unit tests for ARM11 CSND channels (PCM/ADPCM/loop modes), capture DMA, and mirror coherence.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun test-csnd-pcm-and-adpcm-channels ()
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    ;; Channel 0: PCM one-shot (loop mode 2 -> #x800) via primary base #x10103400
    (lle-write32 0 #x10103408 #x20010000) ; ch0 SAD
    (lle-write32 0 #x1010340C #x00000100) ; ch0 SIZE
    (lle-write32 0 #x10103400 #x80000800) ; ch0 CNT: PLAY + mode 2
    (check-eq 1 (aref *csnd-ch-pos* 0) #x20010000)
    (check-eq 2 (aref *csnd-ch-rem* 0) #x00000100)
    (check-eq 3 (lle-read32 0 #x10203400) #x80000800)
    ;; Partial step (#x40) leaves PLAY active on both primary and mirror
    (csnd-step-channels #x40)
    (check-eq 4 (aref *csnd-ch-pos* 0) #x20010040)
    (check-eq 5 (aref *csnd-ch-rem* 0) #x000000C0)
    (check-eq 6 (lle-read32 0 #x10103400) #x80000800)
    (check-eq 7 (lle-read32 0 #x10203400) #x80000800)
    ;; Remaining step (#xC0) completes one-shot and clears PLAY bit 31
    (csnd-step-channels #xC0)
    (check-eq 8 (aref *csnd-ch-pos* 0) #x20010100)
    (check-eq 9 (aref *csnd-ch-rem* 0) 0)
    (check-eq 10 (lle-read32 0 #x10103400) #x00000800)
    (check-eq 11 (lle-read32 0 #x10203400) #x00000800)

    ;; Channel 1: ADPCM encoding (bits 12..13 = 2) + repeat (loop mode 1 -> #x2400)
    (lle-write32 0 #x10103418 #x20012000) ; ch1 SAD
    (lle-write32 0 #x1010341C #x00000080) ; ch1 SIZE
    (lle-write32 0 #x10103410 #x80002400) ; ch1 CNT: PLAY + ADPCM + repeat
    (csnd-step-channels #xA0)
    (check-eq 12 (aref *csnd-ch-pos* 1) #x20012020)
    (check-eq 13 (aref *csnd-ch-rem* 1) #x00000060)
    (check-eq 14 (lle-read32 0 #x10103410) #x80002400)
    ;; Multi-wrap step: over = (0x120 - 0x60) mod 0x80 = 0x40
    (csnd-step-channels #x120)
    (check-eq 15 (aref *csnd-ch-pos* 1) #x20012040)
    (check-eq 16 (aref *csnd-ch-rem* 1) #x00000040)
    (check-eq 17 (lle-read32 0 #x10203410) #x80002400)

    ;; Channel 2: loop mode 3 (#xC00) with zero SIZE safely pins pos=SAD, rem=0
    (lle-write32 0 #x10103428 #x20014000)
    (lle-write32 0 #x1010342C #x00000000)
    (lle-write32 0 #x10103420 #x80000C00)
    (csnd-step-channels #x20)
    (check-eq 18 (aref *csnd-ch-pos* 2) #x20014000)
    (check-eq 19 (aref *csnd-ch-rem* 2) 0)
    (check-eq 20 (lle-read32 0 #x10103420) #x80000C00)

    ;; Channel 3: loop mode 0 (#x000) clamps at SAD+SIZE with PLAY kept set
    (lle-write32 0 #x10103438 #x20016000)
    (lle-write32 0 #x1010343C #x00000040)
    (lle-write32 0 #x10103430 #x80000000)
    (csnd-step-channels #x80)
    (check-eq 21 (aref *csnd-ch-pos* 3) #x20016040)
    (check-eq 22 (aref *csnd-ch-rem* 3) 0)
    (check-eq 23 (lle-read32 0 #x10103430) #x80000000)

    ;; Channel 31 configured via mirror #x102035F0, verified via primary #x101035F0
    (lle-write32 0 #x102035F8 #x20020000)
    (lle-write32 0 #x102035FC #x00000080)
    (lle-write32 0 #x102035F0 #x80000800) ; ch31 one-shot
    (check-eq 24 (lle-read32 0 #x101035F8) #x20020000)
    (check-eq 25 (lle-read32 0 #x101035F0) #x80000800)
    (csnd-step-channels #x80)
    (check-eq 26 (lle-read32 0 #x101035F0) #x00000800)
    (check-eq 27 (aref *csnd-ch-pos* 31) #x20020080)
    ;; Completed ch0 and active ch1 remain isolated
    (check-eq 28 (aref *csnd-ch-pos* 0) #x20010100)
    (check-eq 29 (lle-read32 0 #x10103410) #x80002400)
    ;; Inactive ch4 is untouched by stepping
    (check-eq 30 (aref *csnd-ch-pos* 4) 0)
    (check-eq 31 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun test-csnd-capture-and-reset ()
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    ;; Capture 0 one-shot (bit 1 = 0) with guard word beyond SIZE
    (dotimes (i 4)
      (lle-write32 0 (+ #x20030000 (* i 4)) #xDEADBEEF))
    (lle-write32 0 #x20030010 #xA5A5A5A5)
    (lle-write32 0 #x10103804 #x20030000) ; CAP0_DAD
    (lle-write32 0 #x10103808 16)          ; CAP0_SIZE = 16 bytes
    (lle-write32 0 #x10103800 #x80000000) ; CAP0_CNT: START one-shot
    (check-eq 40 (lle-read32 0 #x20030000) 0)
    (check-eq 41 (lle-read32 0 #x2003000C) 0)
    (check-eq 42 (lle-read32 0 #x20030010) #xA5A5A5A5)
    (check-eq 43 (lle-read32 0 #x10103800) 0)
    (check-eq 44 (lle-read32 0 #x10203800) 0)

    ;; Capture 1 repeat (bit 1 = 1) triggered via mirror #x10203810
    (lle-write32 0 #x20031000 #xCAFEBABE)
    (lle-write32 0 #x20031004 #xCAFEBABE)
    (lle-write32 0 #x20031008 #x5A5A5A5A)
    (lle-write32 0 #x10203814 #x20031000) ; CAP1_DAD
    (lle-write32 0 #x10203818 8)           ; CAP1_SIZE = 8 bytes
    (lle-write32 0 #x10203810 #x80000002) ; CAP1_CNT: START repeat
    (check-eq 45 (lle-read32 0 #x20031000) 0)
    (check-eq 46 (lle-read32 0 #x20031004) 0)
    (check-eq 47 (lle-read32 0 #x20031008) #x5A5A5A5A)
    (check-eq 48 (lle-read32 0 #x10103810) #x80000002)

    ;; Zero-DAD / zero-SIZE one-shot safely clears PLAY bit
    (lle-write32 0 #x10103804 0)
    (lle-write32 0 #x10103808 0)
    (lle-write32 0 #x10103800 #x80000000)
    (check-eq 49 (lle-read32 0 #x10103800) 0)

    ;; Global CSND register space coherence across primary/mirror
    (lle-write32 0 #x10103BF0 #x13579BDF)
    (check-eq 50 (lle-read32 0 #x10203BF0) #x13579BDF)

    ;; dsp-reset clears CSND regs and channel tracking
    (lle-write32 0 #x10103408 #x20010000)
    (lle-write32 0 #x1010340C #x00000040)
    (lle-write32 0 #x10103400 #x80000400)
    (dsp-reset)
    (check-eq 51 (lle-read32 0 #x10103400) 0)
    (check-eq 52 (lle-read32 0 #x10103810) 0)
    (check-eq 53 (lle-read32 0 #x10203BF0) 0)
    (check-eq 54 (aref *csnd-ch-pos* 0) 0)
    (check-eq 55 (aref *csnd-ch-rem* 0) 0)
    (check-eq 56 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-csnd-pcm-and-adpcm-channels)
  (test-csnd-capture-and-reset)
  (say 0 "ctr_lle_csnd_sound: " (udec *fail*) " failures")
  (when (/= *fail* 0) (error "ctr_lle_csnd_sound failed")))

(main)
