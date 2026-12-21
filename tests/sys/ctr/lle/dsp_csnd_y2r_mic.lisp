;;;; dsp_csnd_y2r_mic.lisp - Unit tests for 3DS LLE DSP APBP/IRQ, CSND 32ch/2cap, Y2R, and MIC.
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

(defun enable-gic-spi (irq-id)
  (declare (type u32 irq-id))
  (let ((reg (ash irq-id -5))
        (bit (logand irq-id 31))
        (treg (ash irq-id -2))
        (tshift (* (logand irq-id 3) 8)))
    (declare (type u32 reg bit treg tshift))
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* reg 4)) (ash 1 bit))
    (lle-write32 0 (+ #x17E01800 (* treg 4)) (ash 1 tshift))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1))
  nil)

(defun test-dsp-apbp ()
  (lle-reset)
  (enable-gic-spi 74)
  ;; Initial PSTS: PCFG=1 (in reset), RD_FIFO_READY=1 (#x0020), RESET_DONE=0
  (check-eq 1 (lle-read16 0 #x1010300C) #x0020)
  ;; Release reset while keeping AUTOINC (bit 1) set -> PCFG=#x0002
  (lle-write16 0 #x10103008 #x0002)
  (check-eq 2 (lle-read16 0 #x1010300C) #x0024)
  ;; DSP executes even with AUTOINC=1 when bit 0 (RESET) is 0
  (let ((before *lle-dsp-insns*))
    (declare (type u32 before))
    (dsp-step-tick 2)
    (check-eq 3 (if (> *lle-dsp-insns* before) 1 0) 1))
  ;; Semaphore masked vs unmasked -> GIC SPI #x4A (74)
  (lle-write16 0 #x10103014 #x0001) ; mask sem0
  (dsp-raise-sem #x0001)
  (check-eq 4 (logand (lle-read16 0 #x1010300C) #x0100) 0)
  (check-eq 5 (arm-irq-line *arm11-0*) 0)
  (lle-write16 0 #x10103014 #x0000) ; unmask sem0
  (check-eq 6 (logand (lle-read16 0 #x1010300C) #x0100) #x0100)
  (check-eq 7 (arm-irq-line *arm11-0*) 1)
  (lle-write16 0 #x10103018 #x0001) ; PCLEAR sem0
  (check-eq 8 (logand (lle-read16 0 #x1010300C) #x0100) 0)
  (check-eq 9 (arm-irq-line *arm11-0*) 0)
  ;; Reply IRQ via PCFG bit 10 (REP1_IRQ_EN) + PSTS bit 11 (REP1_READY)
  (lle-write16 0 #x10103008 #x0402)
  (dsp-post-reply 1 #xBEEF)
  (check-eq 10 (logand (lle-read16 0 #x1010300C) #x0800) #x0800)
  (check-eq 11 (arm-irq-line *arm11-0*) 1)
  (check-eq 12 (lle-read16 0 #x1010302C) #xBEEF)
  (check-eq 13 (logand (lle-read16 0 #x1010300C) #x0800) 0)
  (check-eq 14 (arm-irq-line *arm11-0*) 0)
  ;; CMD0..2 unread status bits 13..15
  (lle-write16 0 #x10103020 #x1111)
  (lle-write16 0 #x10103028 #x2222)
  (lle-write16 0 #x10103030 #x3333)
  (check-eq 15 (logand (lle-read16 0 #x1010300C) #xE000) #xE000)
  ;; dsp-reset clears state & deasserts IRQ #x4A
  (dsp-raise-sem #x0002)
  (check-eq 16 (arm-irq-line *arm11-0*) 1)
  (dsp-reset)
  (check-eq 17 (arm-irq-line *arm11-0*) 0)
  (check-eq 18 (lle-read16 0 #x1010300C) #x0020)
  nil)

(defun test-csnd ()
  (lle-reset)
  ;; Channel 0 one-shot (loop mode 2 -> bits 10..11 = #x800)
  (lle-write32 0 #x10103408 #x20010000) ; SAD
  (lle-write32 0 #x1010340C #x00000100) ; SIZE
  (lle-write32 0 #x10103400 #x80000800) ; CNT PLAY + one-shot
  (check-eq 20 (aref *csnd-ch-pos* 0) #x20010000)
  (check-eq 21 (aref *csnd-ch-rem* 0) #x00000100)
  (csnd-step-channels #x40)
  (check-eq 22 (aref *csnd-ch-pos* 0) #x20010040)
  (check-eq 23 (aref *csnd-ch-rem* 0) #x000000C0)
  (check-eq 24 (lle-read32 0 #x10103400) #x80000800)
  (csnd-step-channels #xC0)
  (check-eq 25 (aref *csnd-ch-pos* 0) #x20010100)
  (check-eq 26 (aref *csnd-ch-rem* 0) 0)
  (check-eq 27 (lle-read32 0 #x10103400) #x00000800)
  ;; Channel 31 repeat (loop mode 1 -> bits 10..11 = #x400)
  (lle-write32 0 #x101035F8 #x20020000) ; ch31 SAD
  (lle-write32 0 #x101035FC #x00000080) ; ch31 SIZE
  (lle-write32 0 #x101035F0 #x80000400) ; ch31 CNT PLAY + repeat
  (csnd-step-channels #xA0)
  (check-eq 28 (aref *csnd-ch-pos* 31) #x20020020)
  (check-eq 29 (aref *csnd-ch-rem* 31) #x00000060)
  (check-eq 30 (lle-read32 0 #x101035F0) #x80000400)
  ;; Capture 0 one-shot (bit 1 = 0): writes 0s to CAP_DAD and clears bit 31
  (dotimes (i 4)
    (lle-write32 0 (+ #x20030000 (* i 4)) #xDEADBEEF))
  (lle-write32 0 #x10103804 #x20030000) ; CAP0_DAD
  (lle-write32 0 #x10103808 16)          ; CAP0_SIZE = 16 bytes (4 words)
  (lle-write32 0 #x10103800 #x80000000) ; CAP0_CNT START one-shot
  (check-eq 31 (lle-read32 0 #x20030000) 0)
  (check-eq 32 (lle-read32 0 #x2003000C) 0)
  (check-eq 33 (lle-read32 0 #x10103800) 0)
  ;; Capture 1 repeat (bit 1 = 1): writes 0s to CAP_DAD and keeps bit 31 set
  (lle-write32 0 #x20031000 #xCAFEBABE)
  (lle-write32 0 #x20031004 #xCAFEBABE)
  (lle-write32 0 #x10103814 #x20031000) ; CAP1_DAD
  (lle-write32 0 #x10103818 8)           ; CAP1_SIZE = 8 bytes (2 words)
  (lle-write32 0 #x10103810 #x80000002) ; CAP1_CNT START repeat
  (check-eq 34 (lle-read32 0 #x20031000) 0)
  (check-eq 35 (lle-read32 0 #x20031004) 0)
  (check-eq 36 (lle-read32 0 #x10103810) #x80000002)
  ;; dsp-reset clears CSND regs and channel state
  (dsp-reset)
  (check-eq 37 (lle-read32 0 #x10103810) 0)
  (check-eq 38 (aref *csnd-ch-pos* 31) 0)
  nil)

(defun test-y2r-hw ()
  (lle-reset)
  (enable-gic-spi #x4B)
  ;; Mirror check between #x10102000 and #x10111000
  (lle-write32 0 #x10102008 #x00FF)
  (check-eq 40 (lle-read32 0 #x10111008) #x00FF)
  ;; Load ITU-R BT.601 coefficients
  (lle-write32 0 #x10102010 #x0100)
  (lle-write32 0 #x10102014 #x0166)
  (lle-write32 0 #x10102018 #x00B6)
  (lle-write32 0 #x1010201C #x0058)
  (lle-write32 0 #x10102020 #x01C5)
  (lle-write32 0 #x10102024 #xE991)
  (lle-write32 0 #x10102028 #x10EE)
  (lle-write32 0 #x1010202C #xE3A5)
  ;; Queue 2 pixels: white (Y=255,U=128,V=128) and black (Y=0,U=128,V=128)
  (lle-write32 0 #x10102030 255)
  (lle-write32 0 #x10102034 128)
  (lle-write32 0 #x10102038 128)
  (lle-write32 0 #x10102030 0)
  (lle-write32 0 #x10102034 128)
  (lle-write32 0 #x10102038 128)
  ;; Start with IRQ_EN (bit 29) -> self-clears bit 31, sets bit 30, asserts SPI #x4B
  (lle-write32 0 #x10102000 #xA0000000)
  (check-eq 41 (lle-read32 0 #x10102000) #x60000000)
  (check-eq 42 (arm-irq-line *arm11-0*) 1)
  ;; Pop RGBA8888 output FIFO via both primary and mirror addresses (BT.601 0x10EE offset yields G=1 for Y=0)
  (check-eq 43 (lle-read32 0 #x10102040) #xFFFFFFFF)
  (check-eq 44 (lle-read32 0 #x10111040) #x000100FF)
  (check-eq 45 (lle-read32 0 #x10102040) 0)
  ;; Clearing bit 30 deasserts SPI #x4B
  (lle-write32 0 #x10102000 #x20000000)
  (check-eq 46 (arm-irq-line *arm11-0*) 0)
  nil)

(defun test-mic-hw ()
  (lle-reset)
  (enable-gic-spi #x5A)
  ;; Default empty on both #x10162000 and #x10145000
  (check-eq 50 (lle-read16 0 #x10162000) #x4000)
  (check-eq 51 (lle-read16 0 #x10145000) #x4000)
  ;; Push while disabled is ignored
  (mic-push-sample #x12345678)
  (check-eq 52 (lle-read16 0 #x10162000) #x4000)
  ;; Enable sampling (bit 15) and push 15 samples -> not empty, not full, no IRQ
  (lle-write16 0 #x10162000 #x8000)
  (dotimes (i 15)
    (mic-push-sample (+ #x1000 i)))
  (check-eq 53 (lle-read16 0 #x10162000) #x8000)
  (check-eq 54 (arm-irq-line *arm11-0*) 0)
  ;; 16th sample fills FIFO -> full bit 13 (#x2000) + SPI #x5A asserted
  (mic-push-sample #x100F)
  (check-eq 55 (lle-read16 0 #x10162000) #xA000)
  (check-eq 56 (arm-irq-line *arm11-0*) 1)
  ;; 17th sample sets overrun bit 12 (#x1000)
  (mic-push-sample #x9999)
  (check-eq 57 (lle-read16 0 #x10162000) #xB000)
  ;; Reading MIC_DATA pops oldest sample and deasserts SPI #x5A
  (check-eq 58 (lle-read32 0 #x10162004) #x1000)
  (check-eq 59 (arm-irq-line *arm11-0*) 0)
  ;; Writing clear bit 11 (#x0800) resets FIFO & overrun
  (lle-write16 0 #x10162000 #x8800)
  (check-eq 60 (lle-read16 0 #x10162000) #xC000)
  (check-eq 61 (lle-read32 0 #x10162004) 0)
  ;; io-reset clears FIFO & deasserts SPI #x5A
  (dotimes (i 16)
    (mic-push-sample (+ #x2000 i)))
  (check-eq 62 (arm-irq-line *arm11-0*) 1)
  (io-reset)
  (check-eq 63 (arm-irq-line *arm11-0*) 0)
  (check-eq 64 (lle-read16 0 #x10162000) #x4000)
  nil)

(defun run-dsp-csnd-y2r-mic-tests ()
  (setq *fail* 0)
  (test-dsp-apbp)
  (test-csnd)
  (test-y2r-hw)
  (test-mic-hw)
  (say 0 "ctr_lle_dsp_csnd_y2r_mic: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-dsp-csnd-y2r-mic-tests) 0)
  (error "ctr_lle_dsp_csnd_y2r_mic failed"))
