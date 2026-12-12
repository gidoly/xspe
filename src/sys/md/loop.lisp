;;;; loop.lisp - the Mega Drive's run loop: an instruction at a time, a frame at a time.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The 68000 steps (src/isa/m68k/exec.lisp: an interrupt taken, or an
;;;; instruction), and its bus's cycles move the clock and the VDP's lines
;;;; (mem.lisp, vdp.lisp): nothing runs ahead of it. While STOP waits, the
;;;; clock goes to the next event, where an interrupt can come. A frame ends
;;;; at the vertical blank's start (vdp.lisp); then the host's pad is read
;;;; onto port 1. A step the description refuses (m68k-refused) or a double
;;;; bus fault stops the run, said with the PC.

(in-package :sys.md)

(defun md-step (cpu)
  (declare (type m68k cpu))
  (isa.m68k::m68000-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  ;; STOP waits: the clock goes on to the next event
  (when (= (m68k-stop cpu) 1)
    (md-cycles (max +bus-clocks+ (- *next-event* *now*))))
  nil)

(declaim (notinline md-step-block))
(defun md-step-block (cpu)
  "one step (redefined by src/rec/md.lisp to run a recompiled block)"
  (declare (type m68k cpu))
  (md-step cpu))

(defun md-run ()
  "run until a frame ends or a limit stops it"
  (let ((cpu *cpu*))
    (declare (type m68k cpu))
    (run-until-frame-end (*md-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (m68k-step-or-fault cpu (md-step-block cpu) md-peek16 *md-stop*)
      (pad-set 0 (host-hid-sample 0))
      (pad-set 1 (host-hid-sample 1))
      (cart-save))))
