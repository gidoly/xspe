;;;; ccplex_timer.lisp - tests of CCPLEX multi-core reset release, SB_AA64_RESET_LOW/HIGH, and generic timer PPIs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +gicd+ #x50041000)
(defconstant +gicc+ #x50042000)
(defconstant +sysctr+ #x700F0000)
(defconstant +tzram+ #x7C010000)

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun power-on-cores (parts)
  (dolist (p parts) (w32 #x7000E430 (logior #x100 p))))

(defun test-multicore-reset-vector ()
  (soc-reset)
  (ccplex-reset)
  (w32 +tzram+ #xD503201F)                   ; nop
  ;; CRAIL (0), C0NC (15), CE0..3 (14, 9, 10, 11)
  (power-on-cores '(0 15 14 9 10 11))
  (w32 #x60007040 1)                         ; FLOW_CTLR_RAM_REPAIR
  (check "FLOW_CTLR_RAM_REPAIR sets done bit" (r32 #x60007040) 3)
  ;; Low 2 bits of SB_AA64_RESET_LOW are masked off by soc-cpu-reset-vector
  (w32 #x6000C230 (logior +tzram+ 1))
  (w32 #x6000C234 0)
  (check "SB_AA64_RESET_LOW/HIGH form aligned reset vector"
         (soc-cpu-reset-vector) +tzram+)
  ;; Release cores 0..3 (CPURESETn, CORERESETn, NONCPURESET)
  (w32 #x60006454 (logior #xF (ash #xF 16) (ash 1 29)))
  (ccplex-step)
  (check "all 4 cores released with MPIDR 0..3 and RVBAR"
         (loop for n below 4
               for c = (aref *ccplex* n)
               collect (list (a64-mpidr c) (a64-rvbar c) (a64-pc c) (a64-el c)))
         '((#x80000000 #x7C010000 #x7C010004 3)
           (#x80000001 #x7C010000 #x7C010004 3)
           (#x80000002 #x7C010000 #x7C010004 3)
           (#x80000003 #x7C010000 #x7C010004 3)))
  ;; Hold cores 2 and 3 in reset via RST_CPUG_CMPLX_SET
  (w32 #x60006450 (logior (ash 1 2) (ash 1 3)))
  (ccplex-step)
  (check "cores 0 and 1 keep stepping while cores 2 and 3 are held"
         (loop for n below 4 collect (aref *ccplex-insns* n))
         '(2 2 1 1)))

(defun test-generic-timer-ppi-delivery ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  ;; Enable SysCtr0 (19.2 MHz)
  (w32 +sysctr+ 1)
  ;; Enable GICv2 distributor, CPU 0 interface, and PPIs 30 (CNTP) and 27 (CNTV)
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicc+ #x00) 1)
  (w32 (+ +gicc+ #x04) #xF0)
  (w32 (+ +gicd+ #x100) (logior (ash 1 30) (ash 1 27)))
  ;; TZRAM program: arm CNTP (tval=100) and CNTV (tval=500), wait in WFI for each
  (let ((prog '(#xD2800020                    ; mov x0, #1   (ENABLE=1, IMASK=0)
                #xD2800061                    ; mov x1, #3   (ENABLE=1, IMASK=1)
                #xD2800C82                    ; mov x2, #100 (CNTP_TVAL)
                #xD2803E83                    ; mov x3, #500 (CNTV_TVAL)
                #xD2800004                    ; mov x4, #0   (ENABLE=0)
                #xD51BE202                    ; msr cntp_tval_el0, x2
                #xD51BE220                    ; msr cntp_ctl_el0, x0
                #xD51BE303                    ; msr cntv_tval_el0, x3
                #xD51BE320                    ; msr cntv_ctl_el0, x0
                #xD503207F                    ; wfi (wait for CNTP -> PPI 30)
                #xD51BE221                    ; msr cntp_ctl_el0, x1 (mask CNTP)
                #xD503207F                    ; wfi (wait for CNTV -> PPI 27)
                #xD51BE324                    ; msr cntv_ctl_el0, x4 (disable CNTV)
                #xD503201F)))                 ; nop
    (loop for insn in prog
          for i from 0
          do (w32 (+ +tzram+ (* i 4)) insn)))
  (power-on-cores '(0 15 14))
  (w32 #x60007040 1)
  (w32 #x6000C230 +tzram+)
  (w32 #x6000C234 0)
  (w32 #x60006454 (logior 1 (ash 1 16) (ash 1 29)))
  (let ((c (aref *ccplex* 0)))
    (dotimes (i 10) (ccplex-step))
    (check "core 0 armed CNTP/CNTV and entered WFI"
           (list (a64-pc c) (a64-wait c) (a64-timer-lines c) (gic-irq *gic* 0))
           '(#x7C010028 1 0 0))
    (ccplex-step)
    (check "core 0 stays in WFI before CNTP expires"
           (list (a64-pc c) (a64-wait c) (r32 (+ +gicc+ #x0C)))
           '(#x7C010028 1 1023))
    ;; Advance 10 us -> 192 ticks (>= 100 for CNTP, < 500 for CNTV)
    (soc-advance 10)
    (check "CNTP timer line asserts at 10 us while CNTV stays low"
           (a64-timer-lines c) 2)
    (ccplex-step)
    (check "CNTP asserts PPI 30 on core 0 only and wakes WFI"
           (list (gic-irq *gic* 0) (gic-irq *gic* 1) (a64-wait c) (a64-pc c) (a64-timer-lines c))
           '(1 0 0 #x7C01002C 0))
    (check "GICC_IAR reports CNTP PPI 30" (r32 (+ +gicc+ #x0C)) 30)
    (w32 (+ +gicc+ #x10) 30)
    ;; Next step pushes masked CNTP line=0 to GIC and enters second WFI
    (ccplex-step)
    (check "after CNTP mask and EOIR, PPI 30 clears and core 0 enters WFI for CNTV"
           (list (gic-irq *gic* 0) (r32 (+ +gicc+ #x0C)) (a64-wait c) (a64-pc c))
           '(0 1023 1 #x7C010030))
    ;; Advance 20 us more -> total 30 us -> 576 ticks (>= 500 for CNTV)
    (soc-advance 20)
    (check "CNTV timer line asserts at 30 us"
           (a64-timer-lines c) 4)
    (ccplex-step)
    (check "CNTV asserts PPI 27 on core 0 only and wakes WFI"
           (list (gic-irq *gic* 0) (gic-irq *gic* 1) (a64-wait c) (a64-pc c) (a64-timer-lines c))
           '(1 0 0 #x7C010034 0))
    (check "GICC_IAR reports CNTV PPI 27" (r32 (+ +gicc+ #x0C)) 27)
    (w32 (+ +gicc+ #x10) 27)
    (ccplex-step)
    (check "after CNTV disable and EOIR, PPI 27 clears and no unmapped accesses"
           (list (gic-irq *gic* 0) (r32 (+ +gicc+ #x0C)) (a64-pc c) *soc-unmapped*)
           '(0 1023 #x7C010038 0))))

(test-multicore-reset-vector)
(test-generic-timer-ppi-delivery)
(format t "nx_ccplex_timer: all passed~%")
