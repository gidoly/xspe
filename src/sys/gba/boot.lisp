;;;; boot.lisp - the machine as the BIOS's boot leaves it for the cartridge: memory, registers, the CPU, the display's place.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No BIOS runs: the machine starts where the console's boot ends. Every
;;;; memory zero; the registers as io-reset sets them; the CPU in system mode
;;;; in ARM state with the stacks the BIOS sets (the user's and system's at
;;;; 03007F00h, the IRQ mode's at 03007FA0h, the supervisor's at 03007FE0h,
;;;; [SCARLETNX-AGB] cpu.c), R0-R12 zero, at the cartridge's first word; the
;;;; BIOS's last fetched opcode its boot's. The display is at line 126, 919
;;;; cycles into it, where the boot ends ([SCARLETNX-AGB] board.h, as mGBA
;;;; starts a cartridge without its BIOS): a game that turns its interrupts
;;;; on as it starts meets the first vertical blank 34 lines later. The clock
;;;; counts from that line's start: it reads 919 at the cartridge's first
;;;; instruction.

(in-package :sys.gba)

(defconstant +boot-line+ 126)
(defconstant +boot-dot+ 919)

(defun board-power-on ()
  "every memory of the board zero, before the cartridge is loaded"
  (guest-zero +ewram-base+ +ewram-size+)
  (guest-zero +iwram-base+ +iwram-size+)
  (guest-zero +pal-base+ +pal-size+)
  (guest-zero +vram-base+ +vram-size+)
  (guest-zero +oam-base+ +oam-size+)
  ;; the save memory reads FFh until the game writes it ([SCARLETNX-AGB] memory.c)
  (dotimes (i +save-max+) (mem-write 8 (+ +save-base+ i) #xFF :le))
  (setq *picture-changed* +changed-all+)
  nil)

(sched:define-unit-runs)

(defun board-boot ()
  "the boot's state, the cartridge loaded (cart.lisp): the board's devices, the registers, the CPU at the
   cartridge's entry"
  (units-rest)
  (setq *cycles* +boot-dot+ *insns* 0 *frames* 0 *board-stop* 0 *frame-done* 0 *halted* 0 *swi-count* 0 *irq-count* 0
        *next-event* +ev-never+ *bus-next* 0 *bios-op* +bios-op-boot+)
  (dotimes (i +ev-count+) (setf (aref *ev-at* i) +ev-never+))
  (io-reset)
  (timers-reset)
  (dma-reset)
  (lcd-reset +boot-line+ +boot-dot+)
  (apu-reset)
  (let ((c *cpu*))
    (arm-reset c)
    (dotimes (i 15) (setf (gr i) 0))
    (arm-set-mode-r13 c +mode-irq+ #x03007FA0)
    (arm-set-mode-r13 c +mode-svc+ #x03007FE0)
    (arm-write-cpsr c #x1F)
    (setf (arm-exc c) 0 (arm-irq-line c) 0 (arm-fiq-line c) 0 (arm-halted c) 0)
    (setf (gr 13) #x03007F00)
    (cpu-jump +rom-base+))
  (save-reset)
  (gpio-reset)
  (when (= *opt-saves* 1) (saves-open))
  (bios-reset)
  (gba-apu-thread-start)
  nil)

(defun board-loaded ()
  "a state was loaded: the save memory is the state's, the save file this run's; the picture's copies are not"
  (saves-loaded)
  (setq *picture-changed* +changed-all+)
  (gba-apu-thread-start)
  nil)
