;;;; ccplex_gic_spi.lisp - tests of T210 peripheral timer SPI routing through LIC (ICTLR)
;;;; to GIC-400 SPIs (32 + irq) on Cortex-A57 core 0, including IAR/EOIR and source W1C clear.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +lic+ #x60004000)
(defconstant +tmr+ #x60005000)
(defconstant +gicd+ #x50041000)
(defconstant +gicc+ #x50042000)

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))
(defun w32m (pa v mask) (soc-write32 pa v mask))

(defun test-tmr-lic-gic-spi ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  ;; Enable GIC-400 distributor, CPU 0 interface, and priority mask 0xF0
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicc+ #x000) 1)
  (w32 (+ +gicc+ #x004) #xF0)
  ;; Route TMR1 (LIC IRQ 0 -> GIC SPI 32) and TMR3 (LIC IRQ 41 -> GIC SPI 73) to core 0
  (w32 (+ +lic+ #x024) 1)                      ; ICTLR0 IER_SET bit 0 (TMR1)
  (w32 (+ +lic+ #x124) (ash 1 9))              ; ICTLR1 IER_SET bit 9 (TMR3, IRQ 41)
  (w32 (+ +gicd+ #x104) 1)                     ; GICD_ISENABLER1 bit 0 (SPI 32)
  (w32m (+ +gicd+ #x820) 1 #x000000FF)         ; GICD_ITARGETSR[32] -> core 0
  (w32m (+ +gicd+ #x420) #x40 #x000000FF)      ; GICD_IPRIORITYR[32] = 0x40
  (w32 (+ +gicd+ #x108) (ash 1 9))             ; GICD_ISENABLER2 bit 9 (SPI 73)
  (w32m (+ +gicd+ #x848) (ash 1 8) #x0000FF00) ; GICD_ITARGETSR[73] -> core 0
  (w32m (+ +gicd+ #x448) (ash #x40 8) #x0000FF00) ; GICD_IPRIORITYR[73] = 0x40
  ;; Arm TMR1 (one-shot, reload=10 us)
  (w32 (+ +tmr+ #x00) (logior (ash 1 31) 10))
  (soc-advance 5)
  (check "TMR1 stays quiet before expiry"
         (list (r32 (+ +tmr+ #x1A0)) (r32 (+ +lic+ #x10))
               (gic-irq *gic* 0) (r32 (+ +gicc+ #x0C)))
         '(0 0 0 1023))
  ;; Advance 6 us (total 11 us > 10 us) -> TMR1 fires -> LIC0 -> GIC SPI 32
  (soc-advance 6)
  (check "TMR1 asserts LIC0 VIRQ and GIC SPI 32 on core 0 only"
         (list (r32 (+ +tmr+ #x1A0)) (r32 (+ +lic+ #x10)) (r32 (+ +lic+ #x00))
               (gic-irq *gic* 0) (gic-irq *gic* 1))
         '(1 1 1 1 0))
  (check "GICC_IAR acknowledges TMR1 SPI 32"
         (r32 (+ +gicc+ #x0C)) 32)
  ;; W1C TMR1_PCR bit 30 clears TMR, LIC, and GIC SPI line; EOIR completes active SPI
  (w32 (+ +tmr+ #x04) (ash 1 30))
  (w32 (+ +gicc+ #x10) 32)
  (check "TMR1 W1C and GICC_EOIR clear LIC0 and GIC SPI 32"
         (list (r32 (+ +tmr+ #x1A0)) (r32 (+ +lic+ #x10)) (r32 (+ +lic+ #x00))
               (gic-irq *gic* 0) (r32 (+ +gicc+ #x0C)))
         '(0 0 0 0 1023))
  ;; Arm TMR3 (one-shot, reload=20 us) -> LIC1 IRQ 41 -> GIC SPI 73
  (w32 (+ +tmr+ #x50) (logior (ash 1 31) 20))
  (soc-advance 10)
  (check "TMR3 stays quiet before expiry"
         (list (r32 (+ +tmr+ #x1A0)) (r32 (+ +lic+ #x110))
               (gic-irq *gic* 0) (r32 (+ +gicc+ #x0C)))
         '(0 0 0 1023))
  ;; Advance 15 us (total 25 us > 20 us) -> TMR3 fires -> LIC1 -> GIC SPI 73
  (soc-advance 15)
  (check "TMR3 asserts LIC1 VIRQ and GIC SPI 73 on core 0 only"
         (list (r32 (+ +tmr+ #x1A0)) (r32 (+ +lic+ #x110)) (r32 (+ +lic+ #x100))
               (gic-irq *gic* 0) (gic-irq *gic* 1))
         '(4 #x200 #x200 1 0))
  (check "GICC_IAR acknowledges TMR3 SPI 73"
         (r32 (+ +gicc+ #x0C)) 73)
  ;; W1C TMR3_PCR bit 30 + EOIR
  (w32 (+ +tmr+ #x54) (ash 1 30))
  (w32 (+ +gicc+ #x10) 73)
  (check "TMR3 W1C and GICC_EOIR clear LIC1 and GIC SPI 73"
         (list (r32 (+ +tmr+ #x1A0)) (r32 (+ +lic+ #x110)) (r32 (+ +lic+ #x100))
               (gic-irq *gic* 0) (r32 (+ +gicc+ #x0C)))
         '(0 0 0 0 1023))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_gic_spi: all passed~%"))

(test-tmr-lic-gic-spi)
