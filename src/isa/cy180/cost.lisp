;;;; cost.lisp - CDC Cyber 180 Virtual State instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cy180)

(defun cy180-insn-cost (insn &optional (model 'generic-cpu))
  (let ((i (if (symbolp insn) (find-insn 'cy180 insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun cy180-insn-cost-units (insn &optional (model 'generic-cpu))
  (cost-units (cy180-insn-cost insn model)))
