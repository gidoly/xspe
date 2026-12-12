;;;; loop.lisp - Amiga 500 PAL scanline loop, Copper/Denise/Paula/CIA ticking and 68000 run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.amiga)

(defun scanline-event ()
  (when (= *scanline* 0)
    (copper-start-frame))
  (copper-step-line *scanline*)
  (denise-render-line *scanline*)
  (cia-step-line)
  (setq *scanline* (+ *scanline* 1))
  (when (>= *scanline* +lines-per-frame+)
    (setq *scanline* 0
          *frames* (+ *frames* 1)
          *frame-done* 1)
    (cia-vblank)
    (paula-raise-irq #x0020)            ; VERTB IRQ (bit 5, Level 3)
    (amiga-frame))
  (sched-in ev-scanline +line-cycles+)
  nil)

(defun run-event (slot)
  (declare (type u8 slot) (ignore slot))
  (scanline-event)
  nil)

(defun amiga-reset ()
  (setq *now* 0 *insns* 0 *frames* 0 *scanline* 0 *amiga-stop* 0 *frame-done* 0)
  (sched-reset)
  (bus-reset)
  (custom-reset)
  (cia-reset 0)
  (setf (m68k-irq *cpu*) 0 (m68k-ivec *cpu*) +ivec-autovector+)
  (sched-in ev-scanline +line-cycles+)
  nil)

(defun amiga-step (cpu)
  (declare (type m68k cpu))
  (isa.m68k::m68000-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  (when (= (m68k-stop cpu) 1)
    (ami-cycles (max +bus-clocks+ (- *next-event* *now*))))
  nil)

(defun amiga-run ()
  "run until a frame ends, a limit is reached, or the 68000 halts/refuses"
  (let ((cpu *cpu*))
    (declare (type m68k cpu))
    (run-until-frame-end (*amiga-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (m68k-step-or-fault cpu (amiga-step cpu) ami-peek16 *amiga-stop*)))
  nil)
