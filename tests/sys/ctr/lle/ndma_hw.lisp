;;;; ndma_hw.lisp - Unit tests for 3DS LLE ARM9 NDMA startup modes, block/repeat transfers, and AES/SHA/Timer wiring.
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

(defun test-gcnt-gating ()
  ;; Group 1: GCNT[0] gating, R/W bits, and strict IMMEDIATE enforcement once GCNT is written.
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10001000 #x000000FF) ; enable NDMA ch0..7 IRQs
  (lle-write32 1 #x08001000 #x11223344)
  (lle-write32 1 #x08001004 #x55667788)
  (lle-write32 1 #x08001100 0)
  (lle-write32 1 #x08001104 0)

  ;; Write GCNT with ROUND_ROBIN=1, CYCLE_SEL=3, GLOBAL_ENABLE=0
  (lle-write32 1 #x10002000 #x80030000)
  (check-eq 1 (lle-read32 1 #x10002000) #x80030000)

  ;; Arm immediate ch0 while GCNT[0]=0: must NOT transfer yet
  (lle-write32 1 (ndma-reg 0 #x00) #x08001000) ; SAD
  (lle-write32 1 (ndma-reg 0 #x04) #x08001100) ; DAD
  (lle-write32 1 (ndma-reg 0 #x08) 2)          ; TCNT
  (lle-write32 1 (ndma-reg 0 #x0C) 2)          ; WCNT
  (lle-write32 1 (ndma-reg 0 #x18) #xD0000000) ; ENABLE | IRQ_EN | IMMEDIATE
  (check-eq 2 (lle-read32 1 #x08001100) 0)
  (check-eq 3 (if (logbitp 31 (lle-read32 1 (ndma-reg 0 #x18))) 1 0) 1)
  (check-eq 4 (logand *irq9-if* 1) 0)

  ;; Enable GCNT[0]=1: armed immediate channel must run right away
  (lle-write32 1 #x10002000 #x80030001)
  (check-eq 5 (lle-read32 1 #x08001100) #x11223344)
  (check-eq 6 (lle-read32 1 #x08001104) #x55667788)
  (check-eq 7 (if (logbitp 31 (lle-read32 1 (ndma-reg 0 #x18))) 1 0) 0)
  (check-eq 8 (logand *irq9-if* 1) 1)
  (lle-write32 1 #x10001004 1)

  ;; Strict IMMEDIATE enforcement once GCNT has been written: STARTUP=0, IMMEDIATE=0 waits for Timer 0
  (lle-write32 1 #x08001100 0)
  (lle-write32 1 (ndma-reg 0 #x00) #x08001000)
  (lle-write32 1 (ndma-reg 0 #x04) #x08001100)
  (lle-write32 1 (ndma-reg 0 #x08) 1)
  (lle-write32 1 (ndma-reg 0 #x0C) 1)
  (lle-write32 1 (ndma-reg 0 #x18) #x80000000) ; ENABLE, STARTUP=0, IMMEDIATE=0
  (check-eq 9 (lle-read32 1 #x08001100) 0)
  (check-eq 10 (if (logbitp 31 (lle-read32 1 (ndma-reg 0 #x18))) 1 0) 1)
  (lle-write32 1 (ndma-reg 0 #x18) 0) ; disarm
  nil)

(defun test-immediate-modes ()
  ;; Group 2: immediate TCNT > WCNT, dec, fixed, and FDATA fill with BLK_SIZE fallback.
  ;; 2a: TCNT=6 > WCNT=2, inc->inc
  (dotimes (i 6)
    (lle-write32 1 (+ #x08001200 (* i 4)) (+ #xA0000000 i))
    (lle-write32 1 (+ #x08001300 (* i 4)) 0))
  (lle-write32 1 (ndma-reg 0 #x00) #x08001200)
  (lle-write32 1 (ndma-reg 0 #x04) #x08001300)
  (lle-write32 1 (ndma-reg 0 #x08) 6)
  (lle-write32 1 (ndma-reg 0 #x0C) 2)
  (lle-write32 1 (ndma-reg 0 #x18) #x90000000) ; ENABLE | IMMEDIATE
  (check-eq 20 (lle-read32 1 #x08001300) #xA0000000)
  (check-eq 21 (lle-read32 1 #x08001314) #xA0000005)

  ;; 2b: SRC_UPDATE=1 (Dec), DST_UPDATE=0 (Inc), 4 words reversed
  (dotimes (i 4) (lle-write32 1 (+ #x08001400 (* i 4)) 0))
  (lle-write32 1 (ndma-reg 0 #x00) #x0800120C) ; word 3 -> 0
  (lle-write32 1 (ndma-reg 0 #x04) #x08001400)
  (lle-write32 1 (ndma-reg 0 #x08) 4)
  (lle-write32 1 (ndma-reg 0 #x0C) 4)
  (lle-write32 1 (ndma-reg 0 #x18) #x90002000) ; ENABLE | IMMEDIATE | SRC_DEC
  (check-eq 22 (lle-read32 1 #x08001400) #xA0000003)
  (check-eq 23 (lle-read32 1 #x0800140C) #xA0000000)

  ;; 2c: SRC_UPDATE=2 (Fixed), DST_UPDATE=1 (Dec), 3 words
  (dotimes (i 4) (lle-write32 1 (+ #x08001500 (* i 4)) 0))
  (lle-write32 1 #x08001240 #x13579BDF)
  (lle-write32 1 (ndma-reg 0 #x00) #x08001240)
  (lle-write32 1 (ndma-reg 0 #x04) #x08001508) ; writes +8, +4, +0
  (lle-write32 1 (ndma-reg 0 #x08) 3)
  (lle-write32 1 (ndma-reg 0 #x0C) 0)
  (lle-write32 1 (ndma-reg 0 #x18) #x90004400) ; ENABLE | IMMEDIATE | SRC_FIXED | DST_DEC
  (check-eq 24 (lle-read32 1 #x08001500) #x13579BDF)
  (check-eq 25 (lle-read32 1 #x08001508) #x13579BDF)
  (check-eq 26 (lle-read32 1 #x0800150C) 0)

  ;; 2d: FDATA fill (SRC_UPDATE=3), TCNT=0, WCNT=0, BLK_SIZE=2 (2^2 = 4 words)
  (dotimes (i 5) (lle-write32 1 (+ #x08001600 (* i 4)) 0))
  (lle-write32 1 (ndma-reg 0 #x04) #x08001600)
  (lle-write32 1 (ndma-reg 0 #x08) 0)
  (lle-write32 1 (ndma-reg 0 #x0C) 0)
  (lle-write32 1 (ndma-reg 0 #x14) #xCAFEBABE)
  (lle-write32 1 (ndma-reg 0 #x18) #x90026000) ; ENABLE | IMMEDIATE | BLK_SIZE=2 | SRC_FILL
  (check-eq 27 (lle-read32 1 #x08001600) #xCAFEBABE)
  (check-eq 28 (lle-read32 1 #x0800160C) #xCAFEBABE)
  (check-eq 29 (lle-read32 1 #x08001610) 0)
  nil)

(defun test-timer0-multiblock ()
  ;; Group 3: Timer 0 multi-block non-repeat (TCNT=6, WCNT=2) -> 3 overflows.
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (dotimes (i 6)
    (lle-write32 1 (+ #x08002000 (* i 4)) (+ #xB1000000 i))
    (lle-write32 1 (+ #x08002100 (* i 4)) 0))

  (lle-write32 1 (ndma-reg 0 #x00) #x08002000)
  (lle-write32 1 (ndma-reg 0 #x04) #x08002100)
  (lle-write32 1 (ndma-reg 0 #x08) 6)
  (lle-write32 1 (ndma-reg 0 #x0C) 2)
  (lle-write32 1 (ndma-reg 0 #x18) #xC0000000) ; ENABLE | IRQ_EN | STARTUP=0 (Timer 0)
  (check-eq 30 (lle-read32 1 #x08002100) 0)

  ;; Enable Timer 0 (reload #xFFF0, prescaler 1)
  (lle-write16 1 #x10003000 #xFFF0)
  (lle-write16 1 #x10003002 #x0080)

  ;; Overflow 1 -> words 0..1
  (lle-timer9-tick 20)
  (check-eq 31 (lle-read32 1 #x08002100) #xB1000000)
  (check-eq 32 (lle-read32 1 #x08002104) #xB1000001)
  (check-eq 33 (lle-read32 1 #x08002108) 0)
  (check-eq 34 (if (logbitp 31 (lle-read32 1 (ndma-reg 0 #x18))) 1 0) 1)
  (check-eq 35 (logand *irq9-if* 1) 0)

  ;; Overflow 2 -> words 2..3
  (lle-timer9-tick 20)
  (check-eq 36 (lle-read32 1 #x08002108) #xB1000002)
  (check-eq 37 (lle-read32 1 #x0800210C) #xB1000003)
  (check-eq 38 (lle-read32 1 #x08002110) 0)
  (check-eq 39 (logand *irq9-if* 1) 0)

  ;; Overflow 3 -> words 4..5, channel disables, IRQ9 #0 fires
  (lle-timer9-tick 20)
  (check-eq 40 (lle-read32 1 #x08002110) #xB1000004)
  (check-eq 41 (lle-read32 1 #x08002114) #xB1000005)
  (check-eq 42 (if (logbitp 31 (lle-read32 1 (ndma-reg 0 #x18))) 1 0) 0)
  (check-eq 43 (logand *irq9-if* 1) 1)

  ;; Stop Timer 0
  (lle-write16 1 #x10003002 0)
  (lle-write32 1 #x10001004 1)
  nil)

(defun test-timer1-repeat ()
  ;; Group 4: Timer 1 repeat mode + SRC_RELOAD + per-block IRQ until manual disable.
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x08002400 #x11112222)
  (lle-write32 1 #x08002404 #x33334444)
  (dotimes (i 6) (lle-write32 1 (+ #x08002500 (* i 4)) 0))

  (lle-write32 1 (ndma-reg 1 #x00) #x08002400)
  (lle-write32 1 (ndma-reg 1 #x04) #x08002500)
  (lle-write32 1 (ndma-reg 1 #x08) 0)
  (lle-write32 1 (ndma-reg 1 #x0C) 2)
  ;; ENABLE(31) | IRQ_EN(30) | REPEAT(29) | STARTUP=1(24) | SRC_RELOAD(15)
  (lle-write32 1 (ndma-reg 1 #x18) #xE1008000)

  (lle-write16 1 #x10003004 #xFFF0)
  (lle-write16 1 #x10003006 #x0080)

  ;; Overflow 1
  (lle-timer9-tick 20)
  (check-eq 50 (lle-read32 1 #x08002500) #x11112222)
  (check-eq 51 (lle-read32 1 #x08002504) #x33334444)
  (check-eq 52 (lle-read32 1 #x08002508) 0)
  (check-eq 53 (if (logbitp 31 (lle-read32 1 (ndma-reg 1 #x18))) 1 0) 1)
  (check-eq 54 (logand *irq9-if* 2) 2)
  (lle-write32 1 #x10001004 2)

  ;; Overflow 2: SRC_RELOAD repeats source words into next dest slot
  (lle-timer9-tick 20)
  (check-eq 55 (lle-read32 1 #x08002508) #x11112222)
  (check-eq 56 (lle-read32 1 #x0800250C) #x33334444)
  (check-eq 57 (lle-read32 1 #x08002510) 0)
  (check-eq 58 (if (logbitp 31 (lle-read32 1 (ndma-reg 1 #x18))) 1 0) 1)
  (check-eq 59 (logand *irq9-if* 2) 2)
  (lle-write32 1 #x10001004 2)

  ;; Manual disable stops further transfers and IRQs
  (lle-write32 1 (ndma-reg 1 #x18) 0)
  (lle-timer9-tick 20)
  (check-eq 60 (lle-read32 1 #x08002510) 0)
  (check-eq 61 (logand *irq9-if* 2) 0)

  (lle-write16 1 #x10003006 0)
  nil)

(defun test-aes-dual-ndma ()
  ;; Group 5: dual-channel AES-128 ECB via NDMA (STARTUP=8 & 9) in BOTH arming orders across 2 blocks.
  ;; Load normal key into slot 4
  (lle-write8 1 #x10009011 4)
  (lle-write8 1 #x10009010 4)
  (lle-write32 1 #x10009100 #x2B7E1516)
  (lle-write32 1 #x10009100 #x28AED2A6)
  (lle-write32 1 #x10009100 #xABF71588)
  (lle-write32 1 #x10009100 #x09CF4F3C)

  ;; 2 plaintext blocks (8 words) at #x08003000
  (dotimes (i 8)
    (lle-write32 1 (+ #x08003000 (* i 4)) (+ #x01020304 (* i #x11111111))))

  ;; Compute CPU reference ciphertext into #x08003040
  (lle-write32 1 #x10009004 (ash 2 16))
  (lle-write32 1 #x10009000 #x38000000) ; ECB encrypt
  (dotimes (blk 2)
    (dotimes (w 4)
      (lle-write32 1 #x10009008 (lle-read32 1 (+ #x08003000 (* (+ (* blk 4) w) 4)))))
    (dotimes (w 4)
      (lle-write32 1 (+ #x08003040 (* (+ (* blk 4) w) 4)) (lle-read32 1 #x1000900C))))

  ;; Order A: Arm AES Out (ch3, STARTUP=9) first, then AES In (ch2, STARTUP=8)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (dotimes (i 8) (lle-write32 1 (+ #x08003100 (* i 4)) 0))
  (lle-write32 1 #x10009004 (ash 2 16))
  (lle-write32 1 #x10009000 #x38000000)

  (lle-write32 1 (ndma-reg 3 #x00) #x1000900C)
  (lle-write32 1 (ndma-reg 3 #x04) #x08003100)
  (lle-write32 1 (ndma-reg 3 #x08) 8)
  (lle-write32 1 (ndma-reg 3 #x0C) 4)
  (lle-write32 1 (ndma-reg 3 #x18) #xC9004000) ; ENABLE | IRQ_EN | STARTUP=9 | SRC_FIXED
  (check-eq 70 (if (logbitp 31 (lle-read32 1 (ndma-reg 3 #x18))) 1 0) 1)

  (lle-write32 1 (ndma-reg 2 #x00) #x08003000)
  (lle-write32 1 (ndma-reg 2 #x04) #x10009008)
  (lle-write32 1 (ndma-reg 2 #x08) 8)
  (lle-write32 1 (ndma-reg 2 #x0C) 4)
  (lle-write32 1 (ndma-reg 2 #x18) #xC8000800) ; ENABLE | IRQ_EN | STARTUP=8 | DST_FIXED

  (check-eq 71 (if (logbitp 31 (lle-read32 1 (ndma-reg 2 #x18))) 1 0) 0)
  (check-eq 72 (if (logbitp 31 (lle-read32 1 (ndma-reg 3 #x18))) 1 0) 0)
  (check-eq 73 (logand *irq9-if* #x0C) #x0C)
  (dotimes (i 8)
    (check-eq (+ 74 i)
              (lle-read32 1 (+ #x08003100 (* i 4)))
              (lle-read32 1 (+ #x08003040 (* i 4)))))

  ;; Order B: Arm AES In (ch2, STARTUP=8) first, then AES Out (ch3, STARTUP=9)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (dotimes (i 8) (lle-write32 1 (+ #x08003200 (* i 4)) 0))
  (lle-write32 1 #x10009004 (ash 2 16))
  (lle-write32 1 #x10009000 #x38000000)

  (lle-write32 1 (ndma-reg 2 #x00) #x08003000)
  (lle-write32 1 (ndma-reg 2 #x04) #x10009008)
  (lle-write32 1 (ndma-reg 2 #x08) 8)
  (lle-write32 1 (ndma-reg 2 #x0C) 4)
  (lle-write32 1 (ndma-reg 2 #x18) #xC8000800) ; runs block 0, pauses while rcnt=4
  (check-eq 82 (if (logbitp 31 (lle-read32 1 (ndma-reg 2 #x18))) 1 0) 1)
  (check-eq 83 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 4)

  (lle-write32 1 (ndma-reg 3 #x00) #x1000900C)
  (lle-write32 1 (ndma-reg 3 #x04) #x08003200)
  (lle-write32 1 (ndma-reg 3 #x08) 8)
  (lle-write32 1 (ndma-reg 3 #x0C) 4)
  (lle-write32 1 (ndma-reg 3 #x18) #xC9004000) ; drains block 0, pumps block 1 in & out

  (check-eq 84 (if (logbitp 31 (lle-read32 1 (ndma-reg 2 #x18))) 1 0) 0)
  (check-eq 85 (if (logbitp 31 (lle-read32 1 (ndma-reg 3 #x18))) 1 0) 0)
  (check-eq 86 (logand *irq9-if* #x0C) #x0C)
  (dotimes (i 8)
    (check-eq (+ 87 i)
              (lle-read32 1 (+ #x08003200 (* i 4)))
              (lle-read32 1 (+ #x08003040 (* i 4)))))
  nil)

(defun test-sha256-ndma ()
  ;; Group 6: SHA-256 via NDMA (STARTUP=10, 16 words) matching CPU-fed digest.
  (dotimes (i 16)
    (lle-write32 1 (+ #x08004000 (* i 4)) (+ #x41424344 (* i #x01020304))))

  ;; CPU-fed reference digest via ARM9 SHA1 (#x1000A000)
  (lle-write32 1 #x1000A000 #x00000009) ; init + big-endian out + SHA-256
  (dotimes (i 16)
    (lle-write32 1 #x1000A080 (lle-read32 1 (+ #x08004000 (* i 4)))))
  (lle-write32 1 #x1000A000 #x0000000A) ; finalize + big-endian out
  (dotimes (i 8)
    (lle-write32 1 (+ #x08004080 (* i 4)) (lle-read32 1 (+ #x1000A040 (* i 4)))))

  ;; NDMA-fed SHA-256 via ch4 (STARTUP=10)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x1000A000 #x00000009)
  (lle-write32 1 (ndma-reg 4 #x00) #x08004000)
  (lle-write32 1 (ndma-reg 4 #x04) #x1000A080)
  (lle-write32 1 (ndma-reg 4 #x08) 16)
  (lle-write32 1 (ndma-reg 4 #x0C) 16)
  (lle-write32 1 (ndma-reg 4 #x18) #xCA000800) ; ENABLE | IRQ_EN | STARTUP=10 | DST_FIXED

  (check-eq 100 (if (logbitp 31 (lle-read32 1 (ndma-reg 4 #x18))) 1 0) 0)
  (check-eq 101 (logand *irq9-if* (ash 1 4)) (ash 1 4))
  (check-eq 102 (lle-read32 1 #x1000A004) 1)

  (lle-write32 1 #x1000A000 #x0000000A)
  (dotimes (i 8)
    (check-eq (+ 103 i)
              (lle-read32 1 (+ #x1000A040 (* i 4)))
              (lle-read32 1 (+ #x08004080 (* i 4)))))
  nil)

(defun run-ndma-hw-tests ()
  (lle-reset)
  (setq *fail* 0)
  (test-gcnt-gating)
  (test-immediate-modes)
  (test-timer0-multiblock)
  (test-timer1-repeat)
  (test-aes-dual-ndma)
  (test-sha256-ndma)
  (say 0 "ctr_lle_ndma: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-ndma-hw-tests) 0)
  (error "ctr_lle_ndma failed"))
