;;;; cost.lisp - TI MSP430 / MSP430X instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.msp430)

(defun msp430-insn-cost (insn &optional (model 'generic-cpu))
  (let ((i (if (symbolp insn) (find-insn 'msp430 insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun msp430-insn-cost-units (insn &optional (model 'generic-cpu))
  (cost-units (msp430-insn-cost insn model)))
