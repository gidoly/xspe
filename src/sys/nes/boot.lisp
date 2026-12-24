;;;; boot.lisp - the NES at power on and at reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [NESDEV] "CPU power up state", "PPU power up state". Power on: the
;;;; memories at 0 (the console's are not; a choice), the CPU's A, X and Y at 0
;;;; and S at 0 before its reset sequence (S then $FD, I set), the PPU's and
;;;; APU's registers as their files say, the PPU's first dot at the master
;;;; clock's 0 (the CPU and PPU clocks' alignment: a choice of the four). Reset
;;;; (the console's button) keeps the memories, the PPU's flags and the frame
;;;; counter's mode.

(in-package :sys.nes)

(defun cpu-reset ()
  "RESET asserted: the CPU's next step is the reset sequence (its vector at $FFFC)"
  (setf (m6502-rst *cpu*) 1 (m6502-halt *cpu*) +halt-run+ (m6502-exc *cpu*) 0 (m6502-nmi *cpu*) 0)
  nil)

(defun nes-power-on ()
  "the console's power switch"
  (setq *master* 0 *ppu-next* 0 *cycles* 0 *insns* 0 *frames* 0 *nes-stop* 0 *frame-done* 0
        *irq-sources* 0 *bus* 0 *ibus* 0 *dma-pending* 0 *dma-page* 0 *strobe* 0 *strobe-out* 0 *nmi-seen* 0)
  (dotimes (k #x800) (mem-write 8 (+ +ram+ k) 0))
  (dotimes (k #x1000) (mem-write 8 (+ +ciram+ k) 0))
  (dotimes (k 256) (mem-write 8 (+ +oam+ k) 0))
  (dotimes (k 32) (mem-write 8 (+ +pal-ram+ k) 0) (mem-write 8 (+ +oam2+ k) #xFF))
  (dotimes (p 2) (setf (aref *pad-buttons* p) 0 (aref *pad-shift* p) 0 (aref *pad-count* p) 0))
  (palette-power-on)
  (ppu-power-on 0)
  (mapper-power-on)
  (apu-power-on 0)
  (setf (aref (m6502-r *cpu*) +ra+) 0 (aref (m6502-r *cpu*) +rx+) 0 (aref (m6502-r *cpu*) +ry+) 0
        (m6502-s *cpu*) 0 (m6502-p *cpu*) #x34 (m6502-irq *cpu*) 0)
  (cpu-reset)
  nil)

(defun nes-reset ()
  "the reset button"
  (ppu-power-on 1)
  (apu-power-on 1)
  (cpu-reset)
  nil)
