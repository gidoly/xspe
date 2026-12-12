;;;; loop.lisp - Neo Geo power-on reset and deterministic frame run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.neogeo)

(defun neogeo-power-on ()
  "reset all Neo Geo hardware and load the 68000 initial SSP/PC vectors"
  (setq *now* 0 *insns* 0 *z80-insns* 0 *frames* 0 *ng-stop* 0 *frame-done* 0 *unmapped* 0)
  (sched-reset)
  (mem-power-on)
  (lspc-power-on)
  (z80-power-on)
  (setf (m68k-irq *cpu*) 0 (m68k-ivec *cpu*) +ivec-autovector+)
  (isa.m68k::m68000-reset *cpu*)
  nil)

(defun neogeo-step (cpu)
  (declare (type m68k cpu))
  (isa.m68k::m68000-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  (when (= (m68k-stop cpu) 1)
    (ng-cycles (max +bus-clocks+ (- *next-event* *now*))))
  nil)

(defun neogeo-run ()
  "run until a frame completes, an instruction/frame limit is reached, or the 68000 faults"
  (let ((cpu *cpu*))
    (declare (type m68k cpu))
    (run-until-frame-end (*ng-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (m68k-step-or-fault cpu (neogeo-step cpu) ng-peek16 *ng-stop*)
      (pad-set 0 (logand (host-pad-state 0) #xFFFF))
      (pad-set 1 (logand (host-pad-state 1) #xFFFF))))
  nil)
