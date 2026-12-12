;;;; loop.lisp - 3DO power-on reset and deterministic frame run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.threedo)

(defun td-install-default-vectors ()
  "install default ARM60 exception vectors at $00000000 when booting without BIOS ROM"
  ;; $00000000: B *ENTRY* (encode ARM branch: #xEA000000 | (((target - 8) >> 2) & #xFFFFFF))
  (let ((disp (logand (ash (- *entry* 8) -2) #x00FFFFFF)))
    (declare (type u32 disp))
    (mem-write 32 (+ +dram+ #x00) (logior #xEA000000 disp) :le))
  ;; Default exception returns (SUBS PC, LR, #4 = #xE25EF004) at UND/SWI/PABT/DABT/IRQ/FIQ
  (mem-write 32 (+ +dram+ #x04) #xE1B0F00E :le) ; MOVS PC, LR (UNDEF)
  (mem-write 32 (+ +dram+ #x08) #xE1B0F00E :le) ; MOVS PC, LR (SWI)
  (mem-write 32 (+ +dram+ #x0C) #xE25EF004 :le) ; SUBS PC, LR, #4 (PABT)
  (mem-write 32 (+ +dram+ #x10) #xE25EF008 :le) ; SUBS PC, LR, #8 (DABT)
  (mem-write 32 (+ +dram+ #x18) #xE25EF004 :le) ; SUBS PC, LR, #4 (IRQ)
  (mem-write 32 (+ +dram+ #x1C) #xE25EF004 :le) ; SUBS PC, LR, #4 (FIQ)
  nil)

(defun td-power-on (&optional (clear-ram 1))
  "reset ARM60, MADAM, CLIO and VDL; boot from BIOS ROM or loaded executable"
  (declare (type u8 clear-ram))
  (setq *cycles* 0 *insns* 0 *frames* 0 *td-stop* 0 *frame-done* 0
        *scanline* 0 *line-cycle* 0 *unmapped* 0
        *rom-overlay* (if (> *rom-size* 0) 1 0))
  (when (= clear-ram 1)
    (dotimes (i +dram-size+) (mem-write 8 (+ +dram+ i) 0))
    (dotimes (i +vram-size+) (mem-write 8 (+ +vram+ i) 0)))
  (madam-power-on)
  (clio-power-on)
  (vdl-power-on)
  (when (= *rom-overlay* 0)
    (td-install-default-vectors))
  ;; Clear ARM60 state and enter Supervisor mode at vector base 0
  (let ((cpu *cpu*))
    (declare (type arm cpu))
    (dotimes (i 16) (setf (aref (arm-r cpu) i) 0))
    (dotimes (i 22) (setf (aref (arm-bank cpu) i) 0))
    (dotimes (i 6) (setf (aref (arm-spsr cpu) i) 0))
    (setf (arm-vbase cpu) 0
          (arm-irq-line cpu) 0
          (arm-fiq-line cpu) 0
          (arm-halted cpu) 0
          (arm-exc cpu) 0)
    (arm-reset cpu)
    ;; Provide clean SVC/IRQ/FIQ/USR stacks in top of 2 MiB DRAM
    (arm-set-mode-r13 cpu +mode-svc+ #x001FC000)
    (arm-set-mode-r13 cpu +mode-irq+ #x001F8000)
    (arm-set-mode-r13 cpu +mode-fiq+ #x001F4000)
    (arm-set-mode-r13 cpu +mode-usr+ #x001F0000)
    (when (= *rom-overlay* 0)
      (setf (arm-pc cpu) *entry*
            (arm-npc cpu) *entry*)))
  nil)

(defun td-step (cpu)
  (declare (type arm cpu))
  (arm-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  (when (/= (arm-exc cpu) 0)
    (if (= (arm-take-exception cpu) 0)
        (progn
          (say 0 "run: ARM60 stopped at $" (hex (arm-pc cpu) 8) ": exception " (udec (arm-exc cpu)))
          (setq *td-stop* 2))))
  (when (= (arm-halted cpu) 1)
    (let ((rem (if (< *line-cycle* +cycles-per-line+)
                   (- +cycles-per-line+ *line-cycle*)
                   +bus-clocks+)))
      (declare (type u32 rem))
      (td-cycles rem)))
  nil)

(defun td-run ()
  "run until a frame ends, a limit is reached, or the ARM60 faults"
  (let ((cpu *cpu*))
    (declare (type arm cpu))
    (run-until-frame-end (*td-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (td-step cpu))))
