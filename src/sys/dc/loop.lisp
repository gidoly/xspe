;;;; loop.lisp - Dreamcast reset, HLE boot and deterministic SH-4 run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dc)

(defun dc-reset ()
  "power-on reset of Holly, PVR2, memory and clocks"
  (setq *now* 0 *insns* 0 *frames* 0 *dc-stop* 0 *frame-done* 0
        *unmapped* 0 *ta-writes* 0 *scif-bytes* 0)
  (sched-reset)
  (holly-reset)
  (pvr-reset)
  nil)

(defun dc-boot ()
  "start SH-4 in privileged mode (MD=1, BL=0, IMASK=0) at *ENTRY* with SP=8CFFFF00h, VBR=8C000000h"
  (let ((cpu *cpu*))
    (declare (type sh cpu))
    (isa.sh::sh4-start cpu *entry* #x8CFFFF00)
    (setf (sh-vbr cpu) #x8C000000))
  nil)

(defun dc-step (cpu cpi)
  (declare (type sh cpu) (type u32 cpi))
  (isa.sh::sh4-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1))
        *now* (+ *now* cpi))
  (when (= (sh-stop cpu) 1)
    ;; SLEEP waits until the next SPG event
    (when (> *next-event* *now*)
      (setq *now* *next-event*)))
  (when (>= *now* *next-event*) (run-events))
  nil)

(defun dc-run ()
  "run SH-4 until a frame completes, a limit is reached, or the CPU faults"
  (let ((cpu *cpu*) (cpi *cpi*))
    (declare (type sh cpu) (type u32 cpi))
    (run-until-frame-end (*dc-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (progn
          (dc-step cpu cpi)
          (when (>= (sh-stop cpu) 2)
            (say 0 "run: SH-4 stopped at " (hex (sh-pc cpu) 8)
                 " (refusal " (udec (sh-refused cpu)) ")")
            (setq *dc-stop* 2)
            (return))))))
