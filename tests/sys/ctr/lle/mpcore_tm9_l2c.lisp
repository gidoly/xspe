;;;; mpcore_tm9_l2c.lisp - Regression tests for 3DS LLE ARM9 timer overflow/cascade, GIC sub-word lanes,
;;;; MPCore private timer/WDT one-shot/remainder/IRQ gating, and New3DS L2C-310 SPI/event/lock/filter regs.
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

(defun test-tm9-overflow-cascade ()
  (lle-reset)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10001000 #x00000F00) ; enable Timer 0..3 IRQs (bits 8..11)
  ;; Timer 0: reload #xFFF0 (period 16), prescaler 1, IRQ + enable (#x00C0)
  ;; Timer 1: reload #xFFF8 (period 8), count-up cascade + IRQ + enable (#x00C4)
  (lle-write16 1 #x10003000 #xFFF0)
  (lle-write16 1 #x10003002 #x00C0)
  (lle-write16 1 #x10003004 #xFFF8)
  (lle-write16 1 #x10003006 #x00C4)

  ;; Tick 20: Timer 0 wraps once (excess 4 -> #xFFF4), Timer 1 -> #xFFF9
  (lle-timer9-tick 20)
  (check-eq 1 (lle-read16 1 #x10003000) #xFFF4)
  (check-eq 2 (lle-read16 1 #x10003004) #xFFF9)
  (check-eq 3 (logand *irq9-if* #x0300) #x0100)
  (lle-write32 1 #x10001004 #x0300)

  ;; Tick 60: Timer 0 next=#x10030 (excess 48, 4 wraps, rem 0 -> #xFFF0), Timer 1 +4 -> #xFFFD
  (lle-timer9-tick 60)
  (check-eq 4 (lle-read16 1 #x10003000) #xFFF0)
  (check-eq 5 (lle-read16 1 #x10003004) #xFFFD)
  (check-eq 6 (logand *irq9-if* #x0300) #x0100)
  (lle-write32 1 #x10001004 #x0300)

  ;; Tick 68: Timer 0 next=#x10034 (excess 52, 4 wraps, rem 4 -> #xFFF4),
  ;; Timer 1 next=#x10001 (excess 1, 1 wrap, rem 1 -> #xFFF9), both IRQs fire
  (lle-timer9-tick 68)
  (check-eq 7 (lle-read16 1 #x10003000) #xFFF4)
  (check-eq 8 (lle-read16 1 #x10003004) #xFFF9)
  (check-eq 9 (logand *irq9-if* #x0300) #x0300)
  nil)

(defun test-gic-dist-subword ()
  (lle-reset)
  ;; 8-bit writes to GICD_ITARGETSR[0x50..0x53] must not clobber sibling lanes
  (lle-write8 0 #x17E01850 #x01)
  (lle-write8 0 #x17E01851 #x02)
  (lle-write8 0 #x17E01852 #x03)
  (lle-write8 0 #x17E01853 #x01)
  (check-eq 20 (lle-read8 0 #x17E01850) #x01)
  (check-eq 21 (lle-read8 0 #x17E01851) #x02)
  (check-eq 22 (lle-read8 0 #x17E01852) #x03)
  (check-eq 23 (lle-read8 0 #x17E01853) #x01)
  (check-eq 24 (lle-read16 0 #x17E01850) #x0201)
  (check-eq 25 (lle-read16 0 #x17E01852) #x0103)
  (check-eq 26 (lle-read32 0 #x17E01850) #x01030201)
  ;; Single-byte update preserves other 3 bytes
  (lle-write8 0 #x17E01852 #x01)
  (check-eq 27 (lle-read32 0 #x17E01850) #x01010201)

  ;; 16-bit writes to GICD_IPRIORITYR[0x50..0x53] preserve opposite halfword
  (lle-write16 0 #x17E01450 #x8060)
  (lle-write16 0 #x17E01452 #x4020)
  (check-eq 28 (lle-read16 0 #x17E01450) #x8060)
  (check-eq 29 (lle-read16 0 #x17E01452) #x4020)
  (check-eq 30 (lle-read32 0 #x17E01450) #x40208060)
  (lle-write8 0 #x17E01451 #xA0)
  (check-eq 31 (lle-read32 0 #x17E01450) #x4020A060)
  nil)

(defun test-priv-wdt-oneshot-reload-and-gate ()
  (lle-reset)
  ;; Enable GIC distributor, CPU interface, PPI 29 and PPI 30 on core 0
  (lle-write32 0 #x17E01000 1)
  (lle-write32 0 #x17E01100 #x60000000)
  (lle-write32 0 #x17E00104 #xF0)
  (lle-write32 0 #x17E00100 1)

  ;; Writing LOAD immediately updates COUNTER (ARM11 MPCore TRM 4.2.1 / 4.3.1)
  (lle-write32 0 #x17E00600 #x00000005)
  (check-eq 40 (lle-read32 0 #x17E00604) 5)
  (lle-write32 0 #x17E00620 #x00000004)
  (check-eq 41 (lle-read32 0 #x17E00624) 4)

  ;; PRIV_CTL masks reserved bits to #xFF07
  (lle-write32 0 #x17E00608 #xFFFF0005) ; enable + IRQ, one-shot (auto-reload=0)
  (check-eq 42 (lle-read32 0 #x17E00608) #x00000005)

  ;; One-shot expiry fires once, then stops at 0 even on subsequent ticks
  (lle-priv-timer-tick 6)
  (check-eq 43 (lle-read32 0 #x17E00604) 0)
  (check-eq 44 (lle-read32 0 #x17E0060C) 1)
  (check-eq 45 (arm-irq-line *arm11-0*) 1)
  (lle-write32 0 #x17E0060C 1)
  (check-eq 46 (lle-read32 0 #x17E0060C) 0)
  (check-eq 47 (arm-irq-line *arm11-0*) 0)
  ;; Additional ticks must NOT re-assert ISR or PPI 29 in one-shot mode
  (lle-priv-timer-tick 10)
  (check-eq 48 (lle-read32 0 #x17E00604) 0)
  (check-eq 49 (lle-read32 0 #x17E0060C) 0)
  (check-eq 50 (arm-irq-line *arm11-0*) 0)

  ;; Same one-shot stop guarantee for WDT timer mode (PPI 30)
  (lle-write32 0 #x17E00628 #x00000005)
  (lle-priv-timer-tick 5)
  (check-eq 51 (lle-read32 0 #x17E0062C) 1)
  (check-eq 52 (arm-irq-line *arm11-0*) 1)
  (lle-write32 0 #x17E0062C 1)
  (check-eq 53 (arm-irq-line *arm11-0*) 0)
  (lle-priv-timer-tick 10)
  (check-eq 54 (lle-read32 0 #x17E0062C) 0)
  (check-eq 55 (arm-irq-line *arm11-0*) 0)

  ;; Auto-reload exact remainder: load=9 (period 10), tick 23 -> rem=13, 13 mod 10 = 3 -> cnt=6
  (lle-write32 0 #x17E00628 0)
  (lle-write32 0 #x17E00600 9)
  (lle-write32 0 #x17E00608 #x00000007)
  (lle-priv-timer-tick 23)
  (check-eq 56 (lle-read32 0 #x17E00604) 6)
  (check-eq 57 (lle-read32 0 #x17E0060C) 1)
  (check-eq 58 (arm-irq-line *arm11-0*) 1)

  ;; Dynamic PPI 29 IRQ enable gating via CTL bit 2 while ISR stays latched
  (lle-write32 0 #x17E00608 #x00000003) ; clear IRQ enable bit 2
  (check-eq 59 (lle-read32 0 #x17E0060C) 1)
  (check-eq 60 (arm-irq-line *arm11-0*) 0)
  (lle-write32 0 #x17E00608 #x00000007) ; re-enable bit 2 -> PPI 29 re-asserts
  (check-eq 61 (arm-irq-line *arm11-0*) 1)
  (lle-write32 0 #x17E0060C 1)
  (check-eq 62 (arm-irq-line *arm11-0*) 0)
  nil)

(defun test-l2c-irq-evcnt-lock-filter ()
  (lle-reset)
  ;; Route New3DS L2C-310 combined IRQ on GIC SPI #x76 (118) to core 0 using 8-bit ITARGETSR write
  (lle-write32 0 #x17E01000 1)
  (lle-write32 0 #x17E0110C (ash 1 (logand #x76 31))) ; ISENABLER3 bit 22
  (lle-write8  0 #x17E01876 #x01)                    ; ITARGETSR[0x76] = CPU0
  (lle-write32 0 #x17E00104 #xF0)
  (lle-write32 0 #x17E00100 1)

  (setq *ctr-l2c-int-raw* #x00000005)
  (lle-write32 0 #x17E10214 #x00000004) ; unmask bit 2 -> asserts SPI #x76
  (check-eq 70 (arm-irq-line *arm11-0*) 1)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 71 iar #x76)
    (lle-write32 0 #x17E00110 iar))
  (lle-write32 0 #x17E10220 #x00000004) ; W1C bit 2 -> de-asserts SPI #x76
  (check-eq 72 (lle-read32 0 #x17E1021C) #x00000001)
  (check-eq 73 (arm-irq-line *arm11-0*) 0)

  ;; Event counter cfg/val + self-clearing counter reset bits in EV_COUNTER_CTRL (#x200)
  (lle-write32 0 #x17E10208 #xFFFFFFFF)
  (lle-write32 0 #x17E10204 #xFFFFFFFF)
  (check-eq 74 (lle-read32 0 #x17E10208) #x3F)
  (check-eq 75 (lle-read32 0 #x17E10204) #x3F)
  (lle-write32 0 #x17E10210 #x12345678)
  (lle-write32 0 #x17E1020C #x87654321)
  (lle-write32 0 #x17E10200 #x00000003) ; enable + reset counter 0 only
  (check-eq 76 (lle-read32 0 #x17E10200) 1)
  (check-eq 77 (lle-read32 0 #x17E10210) 0)
  (check-eq 78 (lle-read32 0 #x17E1020C) #x87654321)

  ;; 8-way Lockdown-by-way (#x900..#x93C) masked to #xFF
  (lle-write32 0 #x17E10900 #xFFFFFFFF)
  (lle-write32 0 #x17E1093C #x000000A5)
  (check-eq 79 (lle-read32 0 #x17E10900) #xFF)
  (check-eq 80 (lle-read32 0 #x17E1093C) #xA5)

  ;; Address filtering start/end (#xC00/#xC04)
  (lle-write32 0 #x17E10C00 #x200FFFFF)
  (lle-write32 0 #x17E10C04 #x280FFFFF)
  (check-eq 81 (lle-read32 0 #x17E10C00) #x20000001)
  (check-eq 82 (lle-read32 0 #x17E10C04) #x28000000)

  ;; irq-reset clears all new L2C registers
  (irq-reset)
  (check-eq 83 (lle-read32 0 #x17E10200) 0)
  (check-eq 84 (lle-read32 0 #x17E1020C) 0)
  (check-eq 85 (lle-read32 0 #x17E10900) 0)
  (check-eq 86 (lle-read32 0 #x17E10C00) 0)
  (check-eq 87 (lle-read32 0 #x17E10C04) 0)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-tm9-overflow-cascade)
  (test-gic-dist-subword)
  (test-priv-wdt-oneshot-reload-and-gate)
  (test-l2c-irq-evcnt-lock-filter)
  (say 0 "ctr_lle_mpcore_tm9_l2c: " (udec *fail*) " failures")
  (when (/= *fail* 0)
    (error "ctr_lle_mpcore_tm9_l2c failed")))

(main)
