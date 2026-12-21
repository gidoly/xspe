;;;; ccplex_smp_gic.lisp - tests of T210 CCPLEX A57 SMP core 0..3 wake (MPIDR_EL1, RVBAR_EL3/EL3) and GIC-400 SGI delivery/ack/EOI.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +car+ #x60006000)
(defconstant +flow+ #x60007000)
(defconstant +sb+ #x6000C000)
(defconstant +pmc+ #x7000E400)
(defconstant +gicd+ #x50041000)
(defconstant +gicc+ #x50042000)
(defconstant +tzram+ #x7C010000)

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun test-smp-wake-and-sgi ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (w32 +tzram+ #xD503201F)                    ; nop
  ;; Power CRAIL (0), C0NC (15), CE0 (14), CE1 (9)
  (power-on-parts '(0 15 14 9))
  (w32 (+ +flow+ #x040) 1)                    ; FLOW_CTLR_RAM_REPAIR
  (w32 (+ +sb+ #x230) +tzram+)                ; SB_AA64_RESET_LOW
  (w32 (+ +sb+ #x234) 0)                      ; SB_AA64_RESET_HIGH
  ;; Release CCPLEX cores 0 and 1 via RST_CPUG_CMPLX_CLR (CPURESET0..1, CORERESET0..1, NONCPURESET)
  (w32 (+ +car+ #x454) (logior #x3 (ash #x3 16) (ash 1 29)))
  (ccplex-step)
  (check "cores 0 and 1 stepped once; cores 2 and 3 still held"
         (loop for n below 4 collect (aref *ccplex-insns* n))
         '(1 1 0 0))
  (check "core 0 and core 1 have distinct MPIDR_EL1 at EL3 from SB_AA64_RESET"
         (list (a64-mpidr (aref *ccplex* 0)) (a64-rvbar (aref *ccplex* 0))
               (a64-pc (aref *ccplex* 0)) (a64-el (aref *ccplex* 0))
               (a64-mpidr (aref *ccplex* 1)) (a64-rvbar (aref *ccplex* 1))
               (a64-pc (aref *ccplex* 1)) (a64-el (aref *ccplex* 1)))
         (list #x80000000 +tzram+ (+ +tzram+ 4) 3
               #x80000001 +tzram+ (+ +tzram+ 4) 3))
  ;; Configure GIC-400 for SGI 5 delivery from core 0 to core 1
  (w32 (+ +gicd+ #x000) 1)
  (dotimes (c 2)
    (setq *soc-cpu* c)
    (w32 (+ +gicc+ #x004) #xF0)               ; GICC_PMR
    (w32 (+ +gicc+ #x000) 1)                  ; GICC_CTLR
    (w32 (+ +gicd+ #x100) (ash 1 5)))         ; GICD_ISENABLER0: SGI 5
  ;; Core 0 sends SGI 5 to core 1 via GICD_SGIR (filter 0, target list bit 1)
  (setq *soc-cpu* 0)
  (w32 (+ +gicd+ #xF00) (logior (ash 2 16) 5))
  (check "GICD_SGIR asserts IRQ on core 1 only"
         (list (gic-irq *gic* 0) (gic-irq *gic* 1))
         '(0 1))
  ;; Core 1 acknowledges and completes SGI 5 via GICC_IAR / GICC_EOIR
  (setq *soc-cpu* 1)
  (let ((iar (r32 (+ +gicc+ #x00C))))
    (check "core 1 GICC_IAR reports SGI 5 from source core 0" iar 5)
    (check "core 1 IRQ deasserted while SGI 5 is active" (gic-irq *gic* 1) 0)
    (w32 (+ +gicc+ #x010) iar))
  (check "core 1 GICC_IAR returns spurious 1023 after GICC_EOIR"
         (list (gic-irq *gic* 1) (r32 (+ +gicc+ #x00C)))
         '(0 1023))
  ;; Power CE2 (10), CE3 (11) and release secondary cores 2 and 3
  (setq *soc-cpu* 0)
  (power-on-parts '(10 11))
  (w32 (+ +car+ #x454) (logior #xC (ash #xC 16)))
  (ccplex-step)
  (check "all four cores have distinct MPIDR_EL1 at EL3"
         (loop for n below 4 collect (list (a64-mpidr (aref *ccplex* n)) (a64-el (aref *ccplex* n))))
         '((#x80000000 3) (#x80000001 3) (#x80000002 3) (#x80000003 3)))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_smp_gic: all passed~%"))

(test-smp-wake-and-sgi)
