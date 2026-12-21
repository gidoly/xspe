;;;; ccplex_timer_uart.lisp - tests of T210 CCPLEX generic timer PPI 30 via GIC-400
;;;; and UART-A (0x70006000) serial TX output driven by Cortex-A57 core 0.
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
(defconstant +sysctr+ #x700F0000)
(defconstant +tzram+ #x7C010000)

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun test-timer-ppi30-and-uarta ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  ;; Enable SysCtr0 (19.2 MHz) and GIC-400 PPI 30 (CNTP) for core 0
  (w32 +sysctr+ 1)
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicc+ #x000) 1)
  (w32 (+ +gicc+ #x004) #xF0)
  (w32 (+ +gicd+ #x100) (ash 1 30))
  ;; TZRAM program:
  ;;   1. Arm CNTP (tval=100, ENABLE=1, IMASK=0), wait in WFI for PPI 30, then mask CNTP.
  ;;   2. Configure UART-A (0x70006000) LCR=8N1, check LSR, emit "OK\n" via THR, re-check LSR.
  (let ((prog '(#xD2800020                    ; movz x0, #1          (ENABLE=1, IMASK=0)
                #xD2800061                    ; movz x1, #3          (ENABLE=1, IMASK=1)
                #xD2800C82                    ; movz x2, #100        (CNTP_TVAL)
                #xD51BE202                    ; msr cntp_tval_el0, x2
                #xD51BE220                    ; msr cntp_ctl_el0, x0
                #xD503207F                    ; wfi                  (wait for PPI 30)
                #xD51BE221                    ; msr cntp_ctl_el0, x1 (mask CNTP)
                #xD28C0003                    ; movz x3, #0x6000
                #xF2AE0003                    ; movk x3, #0x7000, lsl #16 (UART-A base)
                #xD2800064                    ; movz w4, #0x03       (LCR: 8N1, DLAB=0)
                #xB9000C64                    ; str w4, [x3, #0x0C]
                #xB9401465                    ; ldr w5, [x3, #0x14]  (LSR before TX)
                #xD28009E6                    ; movz w6, #0x4F       ('O')
                #x39000066                    ; strb w6, [x3]
                #xD2800966                    ; movz w6, #0x4B       ('K')
                #x39000066                    ; strb w6, [x3]
                #xD2800146                    ; movz w6, #0x0A       ('\n')
                #x39000066                    ; strb w6, [x3]
                #xB9401467                    ; ldr w7, [x3, #0x14]  (LSR after TX)
                #xD503201F)))                 ; nop
    (loop for insn in prog
          for i from 0
          do (w32 (+ +tzram+ (* i 4)) insn)))
  ;; Power CRAIL (0), C0NC (15), CE0 (14) and release core 0
  (power-on-parts '(0 15 14))
  (w32 (+ +flow+ #x040) 1)                    ; FLOW_CTLR_RAM_REPAIR
  (w32 (+ +sb+ #x230) +tzram+)                ; SB_AA64_RESET_LOW
  (w32 (+ +sb+ #x234) 0)                      ; SB_AA64_RESET_HIGH
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (let ((c (aref *ccplex* 0)))
    (dotimes (i 6) (ccplex-step))
    (check "core 0 armed CNTP and entered WFI"
           (list (a64-pc c) (a64-wait c) (a64-timer-lines c) (gic-irq *gic* 0))
           '(#x7C010018 1 0 0))
    (ccplex-step)
    (check "core 0 stays in WFI before CNTP expires"
           (list (a64-pc c) (a64-wait c) (r32 (+ +gicc+ #x0C)))
           '(#x7C010018 1 1023))
    ;; Advance 10 us -> 192 ticks (>= 100 for CNTP)
    (soc-advance 10)
    (check "CNTP timer line asserts at 10 us" (a64-timer-lines c) 2)
    ;; Wakes from WFI and executes msr cntp_ctl_el0, x1 at #x7C010018
    (ccplex-step)
    (check "CNTP asserts PPI 30 on core 0 only and wakes WFI"
           (list (gic-irq *gic* 0) (gic-irq *gic* 1) (a64-wait c) (a64-pc c) (a64-timer-lines c))
           '(1 0 0 #x7C01001C 0))
    (check "GICC_IAR reports CNTP PPI 30" (r32 (+ +gicc+ #x0C)) 30)
    (w32 (+ +gicc+ #x10) 30)
    ;; Next step pushes masked CNTP line=0 to GIC and executes movz x3, #0x6000 at #x7C01001C
    (ccplex-step)
    (check "after CNTP mask and EOIR, PPI 30 clears"
           (list (gic-irq *gic* 0) (r32 (+ +gicc+ #x0C)) (a64-pc c))
           '(0 1023 #x7C010020))
    ;; 11 instructions: finish UART-A base load, config, LSR check, emit "OK\n", LSR re-check
    (dotimes (i 11) (ccplex-step))
    (check "core 0 transmitted OK line over UART-A with LSR ready"
           (list (a64-pc c) (a64-exc c)
                 (logand (aref (a64-x c) 5) #x260)
                 (logand (aref (a64-x c) 7) #x260))
           '(#x7C01004C 0 #x260 #x260)))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_timer_uart: all passed~%"))

(test-timer-ppi30-and-uarta)
