;;;; spi_dma.lisp - Tegra SPI DMA_CTL.DMA transfer, abort, and refusal tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.soc.tegra)

(defconstant +all+ #xFFFFFFFF)

(defparameter *spidma-fails* 0)

(defun spidma-check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (format t "FAIL ~A (got ~S, want ~S)~%" label got want)
        (incf *spidma-fails*))))

(let ((sp (make-tegra-spi)))

  ;; Test 1: Unpacked DMA transfer
  (tspi-reset sp)
  (tspi-write sp #x24 1 +all+)
  (tspi-write sp #x00 #x40001807 +all+)
  (tspi-write sp #x20 #xA0000000 +all+)

  ;; Paused checks
  (spidma-check "1:running-paused" (tspi-running sp) 1)
  (spidma-check "1:dma-bit-set" (logbitp 31 (tspi-read sp #x20)) t)
  (spidma-check "1:rdy-not-set" (logbitp 30 (tspi-read sp #x10)) nil)
  (spidma-check "1:irq-zero" (dev-irq sp) 0)

  ;; Write TX data
  (tspi-write sp #x108 #x11 +all+)
  (tspi-write sp #x108 #x22 +all+)

  ;; Done checks
  (spidma-check "1:running-done" (tspi-running sp) 0)
  (spidma-check "1:dma-bit-clear" (logbitp 31 (tspi-read sp #x20)) nil)
  (spidma-check "1:rdy-set" (logbitp 30 (tspi-read sp #x10)) t)
  (spidma-check "1:block-count" (ldb (byte 16 0) (tspi-read sp #x10)) 2)
  (spidma-check "1:irq-one" (dev-irq sp) 1)
  (spidma-check "1:cs-inactive-frame-end" (logand (tspi-read sp #x14) #xC0000000) #xC0000000)
  (spidma-check "1:rx-first" (tspi-read sp #x188) #xFF)
  (spidma-check "1:rx-second" (tspi-read sp #x188) #xFF)

  ;; Clear W1C
  (tspi-write sp #x10 #x40000000 +all+)
  (tspi-write sp #x14 #xC0000000 +all+)

  ;; Test 2: Packed 4-byte DMA transfer
  (tspi-reset sp)
  (tspi-write sp #x24 3 +all+)
  (tspi-write sp #x00 #x40001827 +all+)
  (tspi-write sp #x108 #x44332211 +all+)
  (tspi-write sp #x20 #x80000000 +all+)

  (spidma-check "2:running" (tspi-running sp) 0)
  (spidma-check "2:dma-bit-clear" (logbitp 31 (tspi-read sp #x20)) nil)
  (spidma-check "2:block-count" (ldb (byte 16 0) (tspi-read sp #x10)) 4)
  (spidma-check "2:rx-packed" (tspi-read sp #x188) #xFFFFFFFF)
  (spidma-check "2:rx-fifo-empty" (logbitp 0 (tspi-read sp #x14)) t)

  ;; Test 3: Rewriting #x00 with PIO=0 while DMA paused
  (tspi-reset sp)
  (tspi-write sp #x24 1 +all+)
  (tspi-write sp #x00 #x40001807 +all+)
  (tspi-write sp #x20 #x80000000 +all+)
  (tspi-write sp #x00 #x40101807 +all+)

  ;; Paused checks
  (spidma-check "3:running-paused" (tspi-running sp) 1)
  (spidma-check "3:dma-bit-set" (logbitp 31 (tspi-read sp #x20)) t)

  ;; Write TX data
  (tspi-write sp #x108 #x11 +all+)
  (tspi-write sp #x108 #x22 +all+)

  ;; Done checks
  (spidma-check "3:running-done" (tspi-running sp) 0)
  (spidma-check "3:dma-bit-clear" (logbitp 31 (tspi-read sp #x20)) nil)
  (spidma-check "3:block-count" (ldb (byte 16 0) (tspi-read sp #x10)) 2)

  ;; Test 4: Clearing DMA_CTL.DMA while paused aborts cleanly
  (tspi-reset sp)
  (tspi-write sp #x24 1 +all+)
  (tspi-write sp #x00 #x40001807 +all+)
  (tspi-write sp #x20 #x80000000 +all+)
  (tspi-write sp #x20 0 +all+)

  (spidma-check "4:running-aborted" (tspi-running sp) 0)
  (spidma-check "4:dma-bit-clear" (logbitp 31 (tspi-read sp #x20)) nil)
  (spidma-check "4:rdy-not-set" (logbitp 30 (tspi-read sp #x10)) nil)

  ;; Test 4b: Non-byte BIT_LEN (12-bit, BIT_LEN=11) DMA transfer completes without refusal
  (tspi-reset sp)
  (tspi-write sp #x24 0 +all+)
  (tspi-write sp #x00 #x4000180B +all+)
  (tspi-write sp #x108 #xABC +all+)
  (tspi-write sp #x20 #x80000000 +all+)

  (spidma-check "4b:12bit-running" (tspi-running sp) 0)
  (spidma-check "4b:12bit-dma-clear" (logbitp 31 (tspi-read sp #x20)) nil)
  (spidma-check "4b:12bit-block-count" (ldb (byte 16 0) (tspi-read sp #x10)) 1)
  (spidma-check "4b:12bit-rx" (tspi-read sp #x188) #xFFF)
  (spidma-check "4b:no-refusal" (dev-refused sp) 0)

  ;; Test 5: Refused DMA start in slave mode
  (tspi-reset sp)
  (tspi-write sp #x00 #x00001807 +all+)
  (tspi-write sp #x20 #x80000000 +all+)

  (spidma-check "5:refused" (/= (dev-refused sp) 0) t)
  (spidma-check "5:dma-bit-clear" (logbitp 31 (tspi-read sp #x20)) nil))

(when (/= *spidma-fails* 0)
  (error "spi_dma failed ~D check(s)" *spidma-fails*))
