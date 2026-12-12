;;;; loop.lisp - the NES's run loop: an instruction at a time, a frame at a time.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The 2A03 steps (src/isa/m6502/exec.lisp: an instruction, an interrupt
;;;; sequence, the reset sequence or a jammed cycle) and its bus's cycles move
;;;; the PPU and the APU (mem.lisp): nothing runs ahead of it. At each frame's
;;;; start (after the run loop's frame wait) the host's input is read onto the
;;;; controllers; a frame ends at VBlank's start (ppu.lisp). A JAM opcode halts
;;;; the CPU, as on the console, until a reset.

(in-package :sys.nes)

(defun nes-step (cpu)
  (declare (type m6502 cpu))
  (isa.m6502::rp2a03-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  nil)

(defun nes-run ()
  "run until a frame ends or a limit stops it"
  (let ((cpu *cpu*))
    (declare (type m6502 cpu))
    (when (= *nes-stop* 0)
      (pad-feed))
    (run-until-frame-end (*nes-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (progn
          (nes-step cpu)
          (when (/= (m6502-exc cpu) 0)
            (say 0 "run: the 2A03 stopped at " (hex (m6502-pc cpu) 4) ": an opcode the description refuses")
            (setq *nes-stop* 2)
            (return)))
      (cart-save))))
