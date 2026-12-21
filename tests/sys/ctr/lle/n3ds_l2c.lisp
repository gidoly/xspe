;;;; n3ds_l2c.lisp - Unit tests for 3DS LLE New3DS L2C-310 L2 cache controller and CFG11 L2C/clock.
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

(defun test-l2c-regs ()
  ;; Cache ID (PL310 r3p2, New3DS) and Cache Type (2 MiB, 8-way, 32-byte line)
  (check-eq 1 (lle-read32 0 #x17E10000) #x410000C8)
  (check-eq 2 (lle-read32 0 #x17E10004) #x1C100100)
  ;; Writes to RO ID/Type registers are ignored
  (lle-write32 0 #x17E10000 #xFFFFFFFF)
  (lle-write32 0 #x17E10004 #xFFFFFFFF)
  (check-eq 3 (lle-read32 0 #x17E10000) #x410000C8)
  (check-eq 4 (lle-read32 0 #x17E10004) #x1C100100)
  ;; Defaults
  (check-eq 5 (lle-read32 0 #x17E10100) 0)
  (check-eq 6 (lle-read32 0 #x17E10104) #x02020000)
  ;; Control enable masked to bit 0
  (lle-write32 0 #x17E10100 #xFFFFFFFF)
  (check-eq 7 (lle-read32 0 #x17E10100) 1)
  ;; Aux Control R/W
  (lle-write32 0 #x17E10104 #x02060001)
  (check-eq 8 (lle-read32 0 #x17E10104) #x02060001)
  ;; Tag / Data RAM latency R/W
  (lle-write32 0 #x17E10108 #x00000121)
  (lle-write32 0 #x17E1010C #x00000132)
  (check-eq 9 (lle-read32 0 #x17E10108) #x00000121)
  (check-eq 10 (lle-read32 0 #x17E1010C) #x00000132)
  ;; Interrupt mask (9-bit) and raw/masked status + W1C
  (lle-write32 0 #x17E10214 #xFFFFFFFF)
  (check-eq 11 (lle-read32 0 #x17E10214) #x000001FF)
  (setq *ctr-l2c-int-raw* #x00000105)
  (check-eq 12 (lle-read32 0 #x17E1021C) #x00000105)
  (check-eq 13 (lle-read32 0 #x17E10218) #x00000105)
  (lle-write32 0 #x17E10220 #x00000004)
  (check-eq 14 (lle-read32 0 #x17E1021C) #x00000101)
  (lle-write32 0 #x17E10214 #x00000001)
  (check-eq 15 (lle-read32 0 #x17E10218) #x00000001)
  ;; Cache Sync / Inv by Way / Clean by Way / Clean+Inv by Way complete immediately
  (lle-write32 0 #x17E10730 1)
  (lle-write32 0 #x17E1077C #xFF)
  (lle-write32 0 #x17E107BC #xFF)
  (lle-write32 0 #x17E107FC #xFF)
  (check-eq 16 (lle-read32 0 #x17E10730) 0)
  (check-eq 17 (lle-read32 0 #x17E1077C) 0)
  (check-eq 18 (lle-read32 0 #x17E107BC) 0)
  (check-eq 19 (lle-read32 0 #x17E107FC) 0)
  ;; Debug (3-bit), Prefetch (32-bit), Power (2-bit) R/W
  (lle-write32 0 #x17E10F40 #xFFFFFFFF)
  (check-eq 20 (lle-read32 0 #x17E10F40) 7)
  (lle-write32 0 #x17E10F60 #x30000001)
  (check-eq 21 (lle-read32 0 #x17E10F60) #x30000001)
  (lle-write32 0 #x17E10F80 #xFFFFFFFF)
  (check-eq 22 (lle-read32 0 #x17E10F80) 3)
  ;; irq-reset restores defaults
  (irq-reset)
  (check-eq 23 (lle-read32 0 #x17E10100) 0)
  (check-eq 24 (lle-read32 0 #x17E10104) #x02020000)
  (check-eq 25 (lle-read32 0 #x17E10108) 0)
  (check-eq 26 (lle-read32 0 #x17E1010C) 0)
  (check-eq 27 (lle-read32 0 #x17E10214) 0)
  (check-eq 28 (lle-read32 0 #x17E1021C) 0)
  (check-eq 29 (lle-read32 0 #x17E10F40) 0)
  (check-eq 30 (lle-read32 0 #x17E10F60) 0)
  (check-eq 31 (lle-read32 0 #x17E10F80) 0)
  nil)

(defun test-cfg11-l2c-clk ()
  ;; CFG11_L2C_CNT (#x10141300): bit 0 = L2C enable, bit 1 = 804 MHz mode
  (check-eq 40 (lle-read32 0 #x10141300) 0)
  (lle-write32 0 #x10141300 #x00000003)
  (check-eq 41 (lle-read32 0 #x10141300) #x00000003)
  (lle-write32 0 #x10141300 #x00000001)
  (check-eq 42 (lle-read32 0 #x10141300) #x00000001)
  (lle-write32 0 #x10141300 0)
  (check-eq 43 (lle-read32 0 #x10141300) 0)
  nil)

(defun run-n3ds-l2c-tests ()
  (lle-reset)
  (setq *fail* 0)
  (test-l2c-regs)
  (test-cfg11-l2c-clk)
  (say 0 "ctr_lle_n3ds_l2c: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-n3ds-l2c-tests) 0)
  (error "ctr_lle_n3ds_l2c failed"))
