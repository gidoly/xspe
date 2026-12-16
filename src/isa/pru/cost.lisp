;;;; cost.lisp - TI PRU instruction cost pricing under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pru)

(defun pru-insn-cost (insn &optional (model 'generic-cpu))
  "Return the core cost-entry of TI PRU instruction INSN under MODEL."
  (let ((i (if (symbolp insn) (find-insn 'pru insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model 'pru i))))

(defun pru-insn-cost-units (insn &optional (model 'generic-cpu))
  "Return integer cost units for TI PRU instruction INSN under MODEL."
  (let ((base (or (let ((e (pru-insn-cost insn model)))
                    (and e (cost-units e)))
                  1000)))
    (+ base 500)))
