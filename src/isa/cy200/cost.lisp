;;;; cost.lisp - CDC Cyber 200 / Model 205 instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cy200)

(defun cy200-insn-cost (insn &optional (model 'generic-cpu))
  (let ((i (if (symbolp insn) (find-insn 'cy200 insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun cy200-insn-cost-units (insn &optional (model 'generic-cpu))
  (cost-units (cy200-insn-cost insn model)))
