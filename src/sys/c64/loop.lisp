;;;; loop.lisp - C64 power-on reset and deterministic frame run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.c64)

(defun c64-power-on (&optional (clear-ram 1))
  "reset 6510, VIC-II, CIA1/CIA2 and SID; install default vectors when no KERNAL ROM is loaded"
  (declare (type u8 clear-ram))
  (setq *cycles* 0 *insns* 0 *frames* 0 *c64-stop* 0 *frame-done* 0)
  (when (= clear-ram 1)
    (dotimes (i #x10000) (mem-write 8 (+ +ram+ i) 0)))
  (dotimes (i #x400) (mem-write 8 (+ +cram+ i) 14))  ; light blue default text colour
  (dotimes (i 32) (setf (aref *sid-regs* i) 0))
  (when (= *chargen-size* 0)
    (font-init-default))
  (cia-power-on)
  (vic-power-on)
  ;; Clear CPU state and configure 6510 I/O port ($00/$01 -> $2F / $37: BASIC+KERNAL+I/O)
  (let ((cpu *cpu*))
    (declare (type m6502 cpu))
    (setf (aref (m6502-r cpu) +ra+) 0 (aref (m6502-r cpu) +rx+) 0 (aref (m6502-r cpu) +ry+) 0
          (m6502-s cpu) #xFD (m6502-p cpu) #x34
          (m6502-ddr cpu) #x2F (m6502-por cpu) #x37 (m6502-pin cpu) #x17
          (m6502-cyc cpu) 0 (m6502-irq cpu) 0 (m6502-nmi cpu) 0
          (m6502-rst cpu) 0 (m6502-rdy cpu) 1 (m6502-held cpu) 0
          (m6502-ipoll cpu) 0 (m6502-halt cpu) +halt-run+ (m6502-exc cpu) 0)
    (if (> *kernal-size* 0)
        ;; Boot through KERNAL RESET vector at $FFFC/$FFFD
        (let ((vec (logior (c64-peek8 #xFFFC) (ash (c64-peek8 #xFFFD) 8))))
          (declare (type u16 vec))
          (setf (m6502-pc cpu) vec (m6502-npc cpu) vec))
        ;; HLE PRG boot: default RTI at $FFF0, vectors at $FFFA-$FFFF pointing to RTI / *PRG-ENTRY*
        (progn
          (mem-write 8 (+ +ram+ #xFFF0) #x40)         ; RTI
          (mem-write 8 (+ +ram+ #xFFFA) #xF0) (mem-write 8 (+ +ram+ #xFFFB) #xFF)
          (mem-write 8 (+ +ram+ #xFFFC) (logand *prg-entry* #xFF))
          (mem-write 8 (+ +ram+ #xFFFD) (ash *prg-entry* -8))
          (mem-write 8 (+ +ram+ #xFFFE) #xF0) (mem-write 8 (+ +ram+ #xFFFF) #xFF)
          (setf (m6502-pc cpu) *prg-entry* (m6502-npc cpu) *prg-entry*))))
  nil)

(defun c64-step (cpu)
  (declare (type m6502 cpu))
  (isa.m6502::mos6510-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  nil)

(defun c64-run ()
  "run until a frame ends, a limit is reached, or the 6510 jams/faults"
  (let ((cpu *cpu*))
    (declare (type m6502 cpu))
    (c64-joy-set 0 (logand (host-pad-state 0) #xFFFF))
    (c64-joy-set 1 (logand (host-pad-state 1) #xFFFF))
    (run-until-frame-end (*c64-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (progn
          (c64-step cpu)
          (when (/= (m6502-exc cpu) 0)
            (say 0 "run: the 6510 stopped at $" (hex (m6502-pc cpu) 4) ": illegal opcode")
            (setq *c64-stop* 2)
            (return)))))
  nil)
