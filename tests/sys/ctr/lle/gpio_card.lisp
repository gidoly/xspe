;;;; gpio_card.lisp - Unit tests for 3DS LLE GPIO, MIC, and NTRCARD/CTRCARD controllers.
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

(defun test-gpio ()
  ;; Default DATA0 = #x0001 (shell open)
  (check-eq 1 (lle-read16 0 #x10147000) #x0001)
  ;; Bank 0 R/W (DATA/DIR/EDGE/IRQ)
  (lle-write16 0 #x10147000 #x0007)
  (lle-write16 0 #x10147002 #x0003)
  (lle-write16 0 #x10147004 #x0005)
  (lle-write16 0 #x10147006 #x0002)
  (check-eq 2 (lle-read16 0 #x10147000) #x0007)
  (check-eq 3 (lle-read16 0 #x10147002) #x0003)
  (check-eq 4 (lle-read16 0 #x10147004) #x0005)
  (check-eq 5 (lle-read16 0 #x10147006) #x0002)
  ;; Bank 1 R/W
  (lle-write16 0 #x10147010 #x0123)
  (lle-write16 0 #x10147012 #x0456)
  (lle-write16 0 #x10147014 #x0789)
  (lle-write16 0 #x10147016 #x0ABC)
  (check-eq 6 (lle-read16 0 #x10147010) #x0123)
  (check-eq 7 (lle-read16 0 #x10147012) #x0456)
  (check-eq 8 (lle-read16 0 #x10147014) #x0789)
  (check-eq 9 (lle-read16 0 #x10147016) #x0ABC)
  ;; Bank 2 R/W
  (lle-write16 0 #x10147020 #x1111)
  (lle-write16 0 #x10147022 #x2222)
  (lle-write16 0 #x10147024 #x3333)
  (lle-write16 0 #x10147026 #x4444)
  (check-eq 10 (lle-read16 0 #x10147020) #x1111)
  (check-eq 11 (lle-read16 0 #x10147022) #x2222)
  (check-eq 12 (lle-read16 0 #x10147024) #x3333)
  (check-eq 13 (lle-read16 0 #x10147026) #x4444)
  ;; Reset restores DATA0=#x0001 and zeroes remaining registers
  (io-reset)
  (check-eq 14 (lle-read16 0 #x10147000) #x0001)
  (check-eq 15 (lle-read16 0 #x10147010) #x0000)
  (check-eq 16 (lle-read16 0 #x10147026) #x0000)
  nil)

(defun test-mic ()
  ;; Default MIC_CNT has FIFO empty bit (#x4000) set
  (check-eq 20 (lle-read16 0 #x10145000) #x4000)
  ;; Enable bit 15 persists and empty bit remains OR'd in
  (lle-write16 0 #x10145000 #x8003)
  (check-eq 21 (lle-read16 0 #x10145000) #xC003)
  ;; MIC_DATA returns silent sample 0
  (check-eq 22 (lle-read32 0 #x10145004) 0)
  nil)

(defun test-ntrcard ()
  ;; AUXSPICNT R/W and AUXSPIDATA reads 0
  (lle-write16 1 #x10004000 #xA040)
  (check-eq 30 (lle-read16 1 #x10004000) #xA040)
  (lle-write16 1 #x10004002 #x1234)
  (check-eq 31 (lle-read16 1 #x10004002) 0)
  ;; Chip ID command #x90 -> start clears bit 31 and sets bit 23 (DATA_READY)
  (lle-write32 1 #x10004008 #x00000090)
  (lle-write32 1 #x1000400C #x00000000)
  (lle-write32 1 #x10004004 #xA0000000)
  (check-eq 32 (lle-read32 1 #x10004004) #x20800000)
  ;; No card inserted -> CARDDATA returns #xFFFFFFFF
  (check-eq 33 (lle-read32 1 #x10004010) #xFFFFFFFF)
  ;; Non-chip-ID command clears DATA_READY (bit 23)
  (lle-write32 1 #x10004008 #x00000000)
  (lle-write32 1 #x10004004 #xA0800000)
  (check-eq 34 (lle-read32 1 #x10004004) #x20000000)
  nil)

(defun test-ctrcard ()
  ;; CARDCNT start clears bit 31 and keeps bit 27 (DATA_READY) 0
  (lle-write32 0 #x10164000 #xA8000001)
  (check-eq 40 (lle-read32 0 #x10164000) #x20000001)
  ;; CARDSECCTRL / CARDSECSEED R/W
  (lle-write32 0 #x10164004 #x13572468)
  (lle-write32 0 #x10164008 #xCAFEBABE)
  (check-eq 41 (lle-read32 0 #x10164004) #x13572468)
  (check-eq 42 (lle-read32 0 #x10164008) #xCAFEBABE)
  ;; CARDCMD R/W and CARDDATA returns #xFFFFFFFF
  (lle-write32 0 #x10164010 #x01020304)
  (lle-write32 0 #x10164014 #x05060708)
  (check-eq 43 (lle-read32 0 #x10164010) #x01020304)
  (check-eq 44 (lle-read32 0 #x10164014) #x05060708)
  (check-eq 45 (lle-read32 0 #x10164018) #xFFFFFFFF)
  nil)

(defun run-gpio-card-tests ()
  (lle-reset)
  (setq *fail* 0)
  (test-gpio)
  (test-mic)
  (test-ntrcard)
  (test-ctrcard)
  (say 0 "ctr_lle_gpio_card: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-gpio-card-tests) 0)
  (error "ctr_lle_gpio_card failed"))
