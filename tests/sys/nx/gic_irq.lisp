;;;; gic_irq.lisp - tests of the T210 CCPLEX GIC-400 (GICv2): enable gating, priority masking, IAR/EOIR lifecycle, and SGIs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +gicd+ #x50041000)
(defconstant +gicc+ #x50042000)

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))
(defun w32m (pa v mask) (soc-write32 pa v mask))

(defun test-gic-enable-and-spurious ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (check "GICD_TYPER matches T210 GIC-400 (224 IDs, 4 CPUs, SecExtn)"
         (r32 (+ +gicd+ #x004)) #xFC66)
  (check "GICD_CTLR and GICC_CTLR reset to 0"
         (list (r32 (+ +gicd+ #x000)) (r32 (+ +gicc+ #x00))) '(0 0))
  (check "GICC_IAR returns spurious 1023 when idle and disabled"
         (r32 (+ +gicc+ #x0C)) 1023)
  (check "CPU 0 IRQ and FIQ deasserted at reset"
         (list (gic-irq *gic* 0) (gic-fiq *gic* 0)) '(0 0))
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicc+ #x00) 1)
  (w32 (+ +gicc+ #x04) #xF0)
  (check "GICD_CTLR, GICC_CTLR, and GICC_PMR accept enables and mask"
         (list (r32 (+ +gicd+ #x000)) (r32 (+ +gicc+ #x00)) (r32 (+ +gicc+ #x04)))
         '(1 1 #xF0))
  (check "GICC_IAR returns spurious 1023 when enabled but idle"
         (r32 (+ +gicc+ #x0C)) 1023)
  (w32 (+ +gicd+ #x000) 0)
  (w32 (+ +gicc+ #x00) 0)
  (check "GICD_CTLR and GICC_CTLR disable cleanly"
         (list (r32 (+ +gicd+ #x000)) (r32 (+ +gicc+ #x00))) '(0 0)))

(defun test-gic-spi-priority-iar-eoir ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicc+ #x00) 1)
  (w32 (+ +gicc+ #x04) #x80)
  ;; SPI 34 (register bank 1, bit 2; byte 2 of IPRIORITYR/ITARGETSR at +0x20)
  (w32 (+ +gicd+ #x104) 4)
  (check "GICD_ISENABLER1 enables SPI 34"
         (r32 (+ +gicd+ #x104)) 4)
  (w32m (+ +gicd+ #x820) (ash 1 16) #x00FF0000)
  ;; Priority == PMR (#x80): must be masked (requires prio < PMR)
  (w32m (+ +gicd+ #x420) (ash #x80 16) #x00FF0000)
  (w32 (+ +gicd+ #x204) 4)
  (check "GICD_ISPENDR1 pends SPI 34"
         (r32 (+ +gicd+ #x204)) 4)
  (check "SPI 34 masked when priority equals GICC_PMR"
         (list (gic-irq *gic* 0) (r32 (+ +gicc+ #x0C))) '(0 1023))
  ;; Raise priority above mask (#x40 < #x80)
  (w32m (+ +gicd+ #x420) (ash #x40 16) #x00FF0000)
  (check "SPI 34 signalled once priority is below GICC_PMR"
         (gic-irq *gic* 0) 1)
  (check "GICC_IAR acknowledges SPI 34"
         (r32 (+ +gicc+ #x0C)) 34)
  (check "IAR transitions SPI 34 pending -> active and drops IRQ"
         (list (r32 (+ +gicd+ #x204)) (r32 (+ +gicd+ #x304)) (gic-irq *gic* 0))
         '(0 4 0))
  (w32 (+ +gicc+ #x10) 34)
  (check "GICC_EOIR clears SPI 34 active state"
         (list (r32 (+ +gicd+ #x304)) (gic-irq *gic* 0)) '(0 0))
  ;; Verify ICENABLER, ICPENDR, ISACTIVER/ICACTIVER
  (w32 (+ +gicd+ #x184) 4)
  (check "GICD_ICENABLER1 disables SPI 34"
         (r32 (+ +gicd+ #x104)) 0)
  (w32 (+ +gicd+ #x204) 4)
  (w32 (+ +gicd+ #x284) 4)
  (check "GICD_ICPENDR1 clears pending SPI 34"
         (r32 (+ +gicd+ #x204)) 0)
  (w32 (+ +gicd+ #x304) 4)
  (let ((before (r32 (+ +gicd+ #x304))))
    (w32 (+ +gicd+ #x384) 4)
    (check "GICD_ISACTIVER1 and GICD_ICACTIVER1 set and clear active SPI 34"
           (list before (r32 (+ +gicd+ #x304))) '(4 0))))

(defun test-gic-sgi-delivery ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-ns* 0)
  (w32 (+ +gicd+ #x000) 1)
  (dotimes (c 4)
    (setq *soc-cpu* c)
    (w32 (+ +gicc+ #x04) #xF0)
    (w32 (+ +gicc+ #x00) 1)
    (w32 (+ +gicd+ #x100) (logior (ash 1 3) (ash 1 5) (ash 1 7))))
  ;; Filter 0: CPU 0 sends SGI 5 to CPU 1 (target list bit 1)
  (setq *soc-cpu* 0)
  (w32 (+ +gicd+ #xF00) (logior (ash 2 16) 5))
  (check "SGIR filter 0 does not target sender CPU 0"
         (list (gic-irq *gic* 0) (r32 (+ +gicc+ #x0C))) '(0 1023))
  (setq *soc-cpu* 1)
  (check "SGIR filter 0 delivers SGI 5 to CPU 1"
         (gic-irq *gic* 1) 1)
  (let ((iar (r32 (+ +gicc+ #x0C))))
    (check "CPU 1 IAR reports SGI 5 from source CPU 0" iar 5)
    (w32 (+ +gicc+ #x10) iar))
  (check "CPU 1 EOIR completes SGI 5"
         (list (gic-irq *gic* 1) (r32 (+ +gicc+ #x0C))) '(0 1023))
  ;; Filter 2: CPU 1 sends SGI 7 to self
  (w32 (+ +gicd+ #xF00) (logior (ash 2 24) 7))
  (check "SGIR filter 2 delivers SGI 7 to self (CPU 1)"
         (gic-irq *gic* 1) 1)
  (let ((iar (r32 (+ +gicc+ #x0C))))
    (check "CPU 1 IAR reports SGI 7 from source CPU 1" iar #x407)
    (w32 (+ +gicc+ #x10) iar))
  (check "CPU 1 EOIR completes self SGI 7"
         (list (gic-irq *gic* 1) (r32 (+ +gicc+ #x0C))) '(0 1023))
  ;; Filter 1: CPU 2 sends SGI 3 to all other CPUs (0, 1, 3)
  (setq *soc-cpu* 2)
  (w32 (+ +gicd+ #xF00) (logior (ash 1 24) 3))
  (check "SGIR filter 1 delivers SGI 3 to CPUs 0, 1, 3 only"
         (list (gic-irq *gic* 0) (gic-irq *gic* 1) (gic-irq *gic* 2) (gic-irq *gic* 3))
         '(1 1 0 1))
  (dolist (c '(0 1 3))
    (setq *soc-cpu* c)
    (let ((iar (r32 (+ +gicc+ #x0C))))
      (check (format nil "CPU ~D IAR reports SGI 3 from source CPU 2" c) iar #x803)
      (w32 (+ +gicc+ #x10) iar)))
  (check "All other CPUs complete SGI 3 and no unmapped accesses"
         (list (gic-irq *gic* 0) (gic-irq *gic* 1) (gic-irq *gic* 2) (gic-irq *gic* 3) *soc-unmapped*)
         '(0 0 0 0 0)))

(test-gic-enable-and-spurious)
(test-gic-spi-priority-iar-eoir)
(test-gic-sgi-delivery)
(format t "nx_gic_irq: all passed~%")
