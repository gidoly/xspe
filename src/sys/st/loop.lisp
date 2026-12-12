;;;; loop.lisp - Atari ST power-on reset and deterministic frame run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.st)

(defun st-install-default-vectors ()
  "install default 68000 vectors in low RAM for HLE .PRG boot (no TOS ROM)"
  ;; Default RTE stub at $000600
  (mem-write 8 (+ +ram+ #x0600) #x4E)
  (mem-write 8 (+ +ram+ #x0601) #x73)
  ;; Initial SSP below the 32 KiB framebuffer (aligned to 4), initial PC = *PRG-ENTRY*
  (let ((ssp (logand (- *ram-size* #x8100) #xFFFFFC)))
    (declare (type u32 ssp))
    (st-ram-write32 #x0000 ssp)
    (st-ram-write32 #x0004 *prg-entry*)
    ;; Point vectors 2..255 at the default RTE handler ($000600)
    (loop for vec from 2 below 256 do
      (st-ram-write32 (* vec 4) #x00000600)))
  nil)

(defun st-power-on (&optional (clear-ram 1))
  "reset the MC68000, Shifter, MFP and YM2149; boot from TOS ROM or loaded .PRG"
  (declare (type u8 clear-ram))
  (setq *cycles* 0 *insns* 0 *frames* 0 *st-stop* 0 *frame-done* 0
        *scanline* 0 *line-cycle* 0 *bus-errors* 0 *unmapped* 0
        *vbl-pending* 0 *hbl-pending* 0)
  (setq *mmu-memconf*
        (cond ((>= *ram-size* #x00400000) #x0A) ; 2 MiB + 2 MiB
              ((>= *ram-size* #x00200000) #x08) ; 2 MiB + 0
              ((>= *ram-size* #x00100000) #x05) ; 512 KiB + 512 KiB
              (t #x04)))                        ; 512 KiB + 0
  (when (= clear-ram 1)
    (dotimes (i *ram-size*) (mem-write 8 (+ +ram+ i) 0)))
  (shifter-power-on)
  (mfp-power-on)
  (ym-power-on)
  (when (= *rom-size* 0)
    (st-install-default-vectors))
  (setf (m68k-irq *cpu*) 0
        (m68k-irqlast *cpu*) 0
        (m68k-ivec *cpu*) +ivec-autovector+
        (m68k-exc *cpu*) 0
        (m68k-stop *cpu*) 0)
  (isa.m68k::m68000-reset *cpu*)
  ;; For HLE PRG boot, pass basepage pointer at 4(sp) and lower IPL to 3 (allows VBL=4 and MFP=6)
  (when (= *rom-size* 0)
    (let ((sp (wrap 32 (- (aref (m68k-a *cpu*) 7) 8))))
      (declare (type u32 sp))
      (st-ram-write32 sp #x00000600)
      (st-ram-write32 (+ sp 4) *prg-basepage*)
      (setf (aref (m68k-a *cpu*) 7) sp
            (m68k-sr *cpu*) #x2300)))
  nil)

(defun st-step (cpu)
  (declare (type m68k cpu))
  (isa.m68k::m68000-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  ;; While STOP waits for an interrupt, advance to the end of the current scanline
  (when (= (m68k-stop cpu) 1)
    (let ((rem (if (< *line-cycle* +cycles-per-line+)
                   (- +cycles-per-line+ *line-cycle*)
                   +bus-clocks+)))
      (declare (type u32 rem))
      (st-cycles rem)))
  nil)

(defun st-run ()
  "run until a frame ends, a limit is reached, or the 68000 halts/refuses"
  (let ((cpu *cpu*))
    (declare (type m68k cpu))
    (run-until-frame-end (*st-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (progn
          (st-step cpu)
          (when (>= (m68k-stop cpu) 2)
            (if (= (m68k-stop cpu) 3)
                (say 0 "run: the 68000 stopped at $" (hex (m68k-pc cpu) 6)
                     ": refused (opcode $" (hex (st-peek16 (logand (m68k-pc cpu) #xFFFFFF)) 4)
                     ", refusal " (udec (m68k-refused cpu)) ")")
                (say 0 "run: the 68000 halted at $" (hex (m68k-pc cpu) 6) ": double bus fault"))
            (setq *st-stop* 2)
            (return)))))
  nil)
