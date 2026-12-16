;;;; cost.lisp - NEC V810 / VUE instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.v810)

(defun v810-insn-cost (insn &optional (model 'generic-cpu))
  (let ((i (if (symbolp insn) (find-insn 'v810 insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun v810-insn-cost-units (insn &optional (model 'generic-cpu))
  (cost-units (v810-insn-cost insn model)))
