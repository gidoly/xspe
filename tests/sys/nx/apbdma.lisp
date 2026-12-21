;;;; apbdma.lisp - tests of Tegra APB DMA (6002_0000h) ONCE/ping-pong modes and GIC/LIC IRQ mirroring.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +dma+ #x60020000)
(defconstant +dma-ch0+ #x60021000)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-apbdma-once-irq ()
  (soc-reset)
  (check "APB DMA COMMAND and STATUS zero at reset"
         (list (soc-read32 (+ +dma+ #x000)) (soc-read32 (+ +dma+ #x004)))
         '(0 0))
  ;; Enable global COMMAND.GEN (bit 31) and channel 0 IRQ_MASK_SET
  (w32 (+ +dma+ #x000) #x80000000)
  (w32 (+ +dma+ #x020) 1)
  ;; Configure channel 0: AHB_PTR in DRAM, APB_PTR UART-A, AHB_SEQ with INTR_ENB, WCOUNT=12 (16 B), CSR=ENB|IE_EOC|ONCE|FLOW|REQ_SEL=8
  (w32 (+ +dma-ch0+ #x10) #x80100000)
  (w32 (+ +dma-ch0+ #x18) #x70006000)
  (w32 (+ +dma-ch0+ #x14) #xA6000000)
  (w32 (+ +dma-ch0+ #x20) 12)
  (w32 (+ +dma-ch0+ #x00) #xC8280000)
  (check "ONCE channel 0 starts busy and active"
         (list (ldb (byte 1 0) (soc-read32 (+ +dma+ #x004)))
               (ldb (byte 1 0) (tapb-active *apbdma*)))
         '(1 1))
  ;; Complete 16-byte block: ONCE clears BSY/ENB, sets ISE_EOC, asserts GIC SPI 104 (IRQ 136) and LIC bank 3 bit 8
  (tapb-moved *apbdma* 0 16)
  (soc-irqs)
  (check "ONCE EOC clears BSY/ENB, sets ISE_EOC, asserts GIC SPI 104 and LIC bank 3 bit 8"
         (list (ldb (byte 1 0) (soc-read32 (+ +dma+ #x004)))
               (ldb (byte 1 31) (soc-read32 (+ +dma-ch0+ #x00)))
               (ldb (byte 1 30) (soc-read32 (+ +dma-ch0+ #x04)))
               (ldb (byte 1 0) (soc-read32 (+ +dma+ #x014)))
               (ldb (byte 1 8) (soc-read32 #x50041210))
               (ldb (byte 1 8) (aref *lic-isr* 3)))
         '(0 0 1 1 1 1))
  ;; W1C clear ISE_EOC via STA bit 30
  (w32 (+ +dma-ch0+ #x04) #x40000000)
  (soc-irqs)
  (check "W1C clears ISE_EOC, IRQ_STA_CPU, GIC SPI 104, and LIC bank 3 bit 8"
         (list (ldb (byte 1 30) (soc-read32 (+ +dma-ch0+ #x04)))
               (ldb (byte 1 0) (soc-read32 (+ +dma+ #x014)))
               (ldb (byte 1 8) (soc-read32 #x50041210))
               (ldb (byte 1 8) (aref *lic-isr* 3)))
         '(0 0 0 0))
  (check "ONCE test unmapped count is 0" *soc-unmapped* 0))

(defun test-apbdma-pingpong ()
  (soc-reset)
  (w32 (+ +dma+ #x000) #x80000000)
  (w32 (+ +dma+ #x020) 1)
  (w32 (+ +dma-ch0+ #x10) #x80100000)
  (w32 (+ +dma-ch0+ #x18) #x70006000)
  (w32 (+ +dma-ch0+ #x14) #xA6000000)
  (w32 (+ +dma-ch0+ #x20) 12)
  ;; Continuous (non-ONCE) mode: CSR = ENB | IE_EOC | FLOW | REQ_SEL=8
  (w32 (+ +dma-ch0+ #x00) #xC0280000)
  (check "continuous channel 0 starts busy with PING_PONG_STA=0"
         (list (ldb (byte 1 0) (soc-read32 (+ +dma+ #x004)))
               (ldb (byte 1 31) (soc-read32 (+ +dma-ch0+ #x00)))
               (ldb (byte 1 28) (soc-read32 (+ +dma-ch0+ #x04))))
         '(1 1 0))
  (tapb-moved *apbdma* 0 16)
  (check "first block flips PING_PONG_STA 0 -> 1 and stays busy"
         (list (ldb (byte 1 0) (soc-read32 (+ +dma+ #x004)))
               (ldb (byte 1 31) (soc-read32 (+ +dma-ch0+ #x00)))
               (ldb (byte 1 28) (soc-read32 (+ +dma-ch0+ #x04))))
         '(1 1 1))
  (tapb-moved *apbdma* 0 16)
  (check "second block flips PING_PONG_STA 1 -> 0 and stays busy"
         (list (ldb (byte 1 0) (soc-read32 (+ +dma+ #x004)))
               (ldb (byte 1 31) (soc-read32 (+ +dma-ch0+ #x00)))
               (ldb (byte 1 28) (soc-read32 (+ +dma-ch0+ #x04))))
         '(1 1 0))
  (check "ping-pong test unmapped count is 0" *soc-unmapped* 0))

(test-apbdma-once-irq)
(test-apbdma-pingpong)
(format t "nx_apbdma: all passed~%")
