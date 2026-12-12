;;;; loop.lisp - PC Engine power-on reset and HuC6280 run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pce)

(defun pce-reset ()
  "Reset all PC Engine hardware, clearing Work RAM, VRAM and SATB."
  (setq *cycles* 0 *insns* 0 *frames* 0 *scanline* 0 *line-cyc* 0 *pce-stop* 0 *frame-done* 0)
  (dotimes (i #x2000) (mem-write 8 (+ +ram-base+ i) 0))
  (dotimes (i #x10000) (mem-write 8 (+ +vram-base+ i) 0))
  (dotimes (i #x200) (mem-write 8 (+ +satb-base+ i) 0))
  (bus-reset)
  (vdc-reset)
  (setf (m6502-irq *cpu*) 0 (m6502-nmi *cpu*) 0 (m6502-rst *cpu*) 0
        (m6502-rdy *cpu*) 1 (m6502-halt *cpu*) +halt-run+ (m6502-exc *cpu*) 0)
  nil)

(defun pce-power-on ()
  "Reset hardware and run the HuC6280 reset sequence from vector FFFEh."
  (pce-reset)
  (isa.m6502::huc6280-reset *cpu*)
  nil)

(defun pce-step (cpu)
  (declare (type m6502 cpu))
  (isa.m6502::huc6280-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  nil)

(defun pce-run ()
  "Run until a frame ends or a limit stops it."
  (let ((cpu *cpu*))
    (declare (type m6502 cpu))
    (run-until-frame-end (*pce-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (progn
          (pce-step cpu)
          (when (/= (m6502-exc cpu) 0)
            (setq *pce-stop* 2)
            (return))))))
