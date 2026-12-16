;;;; cost.lisp - LatticeMico32 instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.lm32)

(defun lm32-insn-cost (insn &optional (model 'generic-cpu))
  (let ((i (if (symbolp insn) (find-insn 'lm32 insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun lm32-insn-cost-units (insn &optional (model 'generic-cpu))
  (cost-units (lm32-insn-cost insn model)))
