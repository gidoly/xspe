;;;; ndma_irq.lisp - Unit tests for ARM9 NDMA channel transfers, fill/fixed modes, multi-channel isolation, and IRQ9 ack.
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

(defun ndma-reg (ch off)
  (declare (type u32 ch off))
  (+ #x10002004 (* ch #x1C) off))

(defun test-ndma-mem-copy-irq ()
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 #x000000FF)
    (lle-write32 1 #x10002000 #x80030001) ; ROUND_ROBIN | CYCLE_SEL=3 | GLOBAL_ENABLE
    (check-eq 1 (lle-read32 1 #x10002000) #x80030001)
    ;; Seed 4 source words in ARM9 WRAM and clear destination + guard word
    (lle-write32 1 #x08003000 #x11223344)
    (lle-write32 1 #x08003004 #x55667788)
    (lle-write32 1 #x08003008 #x99AABBCC)
    (lle-write32 1 #x0800300C #xDDEEFF00)
    (dotimes (i 5)
      (lle-write32 1 (+ #x08003100 (* i 4)) 0))
    ;; Program channel 1 registers and verify readback
    (lle-write32 1 (ndma-reg 1 #x00) #x08003000) ; SAD
    (lle-write32 1 (ndma-reg 1 #x04) #x08003100) ; DAD
    (lle-write32 1 (ndma-reg 1 #x08) 4)          ; TCNT
    (lle-write32 1 (ndma-reg 1 #x0C) 4)          ; WCNT
    (lle-write32 1 (ndma-reg 1 #x10) #x00000005) ; BCNT
    (check-eq 2 (lle-read32 1 (ndma-reg 1 #x00)) #x08003000)
    (check-eq 3 (lle-read32 1 (ndma-reg 1 #x04)) #x08003100)
    (check-eq 4 (lle-read32 1 (ndma-reg 1 #x08)) 4)
    (check-eq 5 (lle-read32 1 (ndma-reg 1 #x0C)) 4)
    (check-eq 6 (lle-read32 1 (ndma-reg 1 #x10)) #x00000005)
    ;; Trigger immediate transfer with IRQ_EN
    (lle-write32 1 (ndma-reg 1 #x18) #xD0000000)
    (check-eq 7  (lle-read32 1 #x08003100) #x11223344)
    (check-eq 8  (lle-read32 1 #x08003104) #x55667788)
    (check-eq 9  (lle-read32 1 #x08003108) #x99AABBCC)
    (check-eq 10 (lle-read32 1 #x0800310C) #xDDEEFF00)
    (check-eq 11 (lle-read32 1 #x08003110) 0) ; guard untouched
    (check-eq 12 (if (logbitp 31 (lle-read32 1 (ndma-reg 1 #x18))) 1 0) 0)
    (check-eq 13 (lle-read32 1 #x10001004) (ash 1 1))
    (check-eq 14 (arm-irq-line *arm9*) 1)
    ;; Ack IRQ9 #1
    (lle-write32 1 #x10001004 (ash 1 1))
    (check-eq 15 (lle-read32 1 #x10001004) 0)
    (check-eq 16 (arm-irq-line *arm9*) 0)
    (check-eq 17 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun test-ndma-fill-and-fixed-dst ()
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 #x000000FF)
    (lle-write32 1 #x10002000 #x00000001) ; GLOBAL_ENABLE
    ;; Channel 3: FDATA fill mode (SRC_UPDATE=3), DST_INC, TCNT=5, WCNT=2, IRQ_EN=1
    (dotimes (i 6)
      (lle-write32 1 (+ #x08003400 (* i 4)) 0))
    (lle-write32 1 (ndma-reg 3 #x04) #x08003400) ; DAD
    (lle-write32 1 (ndma-reg 3 #x08) 5)          ; TCNT
    (lle-write32 1 (ndma-reg 3 #x0C) 2)          ; WCNT
    (lle-write32 1 (ndma-reg 3 #x14) #xA55A1234) ; FDATA
    (check-eq 20 (lle-read32 1 (ndma-reg 3 #x14)) #xA55A1234)
    (lle-write32 1 (ndma-reg 3 #x18) #xD0006000) ; ENABLE | IRQ_EN | IMMEDIATE | SRC_FILL
    (dotimes (i 5)
      (check-eq (+ 21 i) (lle-read32 1 (+ #x08003400 (* i 4))) #xA55A1234))
    (check-eq 26 (lle-read32 1 #x08003414) 0) ; guard untouched
    (check-eq 27 (lle-read32 1 #x10001004) (ash 1 3))
    (lle-write32 1 #x10001004 (ash 1 3))
    (check-eq 28 (arm-irq-line *arm9*) 0)
    ;; Channel 5: FDATA fill, DST_FIXED, TCNT=3, IRQ_EN=0 -> no IRQ raised
    (lle-write32 1 #x08003500 0)
    (lle-write32 1 #x08003504 0)
    (lle-write32 1 (ndma-reg 5 #x04) #x08003500)
    (lle-write32 1 (ndma-reg 5 #x08) 3)
    (lle-write32 1 (ndma-reg 5 #x0C) 3)
    (lle-write32 1 (ndma-reg 5 #x14) #x778899AA)
    (lle-write32 1 (ndma-reg 5 #x18) #x90006800) ; ENABLE | IMMEDIATE | SRC_FILL | DST_FIXED
    (check-eq 29 (lle-read32 1 #x08003500) #x778899AA)
    (check-eq 30 (lle-read32 1 #x08003504) 0)
    (check-eq 31 (lle-read32 1 #x10001004) 0)
    (check-eq 32 (arm-irq-line *arm9*) 0)
    (check-eq 33 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun test-ndma-multichannel-isolation ()
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 #x000000FF)
    ;; Hold NDMA disabled globally while arming ch2 and ch7
    (lle-write32 1 #x10002000 #x00000000)
    (lle-write32 1 #x08004000 #x12345678)
    (lle-write32 1 #x08004004 #x9ABCDEF0)
    (dotimes (i 3)
      (lle-write32 1 (+ #x08004100 (* i 4)) 0))
    (dotimes (i 4)
      (lle-write32 1 (+ #x08004200 (* i 4)) 0))
    ;; Arm ch2 (copy 2 words)
    (lle-write32 1 (ndma-reg 2 #x00) #x08004000)
    (lle-write32 1 (ndma-reg 2 #x04) #x08004100)
    (lle-write32 1 (ndma-reg 2 #x08) 2)
    (lle-write32 1 (ndma-reg 2 #x0C) 2)
    (lle-write32 1 (ndma-reg 2 #x18) #xD0000000)
    ;; Arm ch7 (fill 3 words)
    (lle-write32 1 (ndma-reg 7 #x04) #x08004200)
    (lle-write32 1 (ndma-reg 7 #x08) 3)
    (lle-write32 1 (ndma-reg 7 #x0C) 3)
    (lle-write32 1 (ndma-reg 7 #x14) #xDEADC0DE)
    (lle-write32 1 (ndma-reg 7 #x18) #xD0006000)
    ;; Neither channel runs while GCNT[0]=0
    (check-eq 40 (lle-read32 1 #x08004100) 0)
    (check-eq 41 (lle-read32 1 #x08004200) 0)
    (check-eq 42 (lle-read32 1 #x10001004) 0)
    (check-eq 43 (if (logbitp 31 (lle-read32 1 (ndma-reg 2 #x18))) 1 0) 1)
    (check-eq 44 (if (logbitp 31 (lle-read32 1 (ndma-reg 7 #x18))) 1 0) 1)
    ;; Enable global NDMA: both channels complete independently
    (lle-write32 1 #x10002000 #x00000001)
    (check-eq 45 (lle-read32 1 #x08004100) #x12345678)
    (check-eq 46 (lle-read32 1 #x08004104) #x9ABCDEF0)
    (check-eq 47 (lle-read32 1 #x08004108) 0)
    (check-eq 48 (lle-read32 1 #x08004200) #xDEADC0DE)
    (check-eq 49 (lle-read32 1 #x08004208) #xDEADC0DE)
    (check-eq 50 (lle-read32 1 #x0800420C) 0)
    (check-eq 51 (if (logbitp 31 (lle-read32 1 (ndma-reg 2 #x18))) 1 0) 0)
    (check-eq 52 (if (logbitp 31 (lle-read32 1 (ndma-reg 7 #x18))) 1 0) 0)
    (check-eq 53 (lle-read32 1 #x10001004) (logior (ash 1 2) (ash 1 7)))
    (check-eq 54 (arm-irq-line *arm9*) 1)
    ;; Ack ch2 only: ch7 IRQ keeps ARM9 line asserted
    (lle-write32 1 #x10001004 (ash 1 2))
    (check-eq 55 (lle-read32 1 #x10001004) (ash 1 7))
    (check-eq 56 (arm-irq-line *arm9*) 1)
    ;; Ack ch7: ARM9 line clears
    (lle-write32 1 #x10001004 (ash 1 7))
    (check-eq 57 (lle-read32 1 #x10001004) 0)
    (check-eq 58 (arm-irq-line *arm9*) 0)
    (check-eq 59 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-ndma-mem-copy-irq)
  (test-ndma-fill-and-fixed-dst)
  (test-ndma-multichannel-isolation)
  (say 0 "ctr_lle_ndma_irq: " (udec *fail*) " failures")
  (when (/= *fail* 0) (error "ctr_lle_ndma_irq failed")))

(main)
