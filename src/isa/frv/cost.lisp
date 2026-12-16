;;;; cost.lisp - FR-V instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.frv)

(defun frv-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of FR-V instruction INSN under MODEL, and the kind it is priced as."
  (let ((i (if (symbolp insn) (find-insn 'frv insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model nil i))))

(defun frv-insn-cost-units (insn &optional (model 'generic-cpu))
  (cost-units (frv-insn-cost insn model)))
