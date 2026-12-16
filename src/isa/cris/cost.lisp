;;;; cost.lisp - Axis CRIS instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cris)

(defun cris-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of CRIS instruction INSN under MODEL, or nil without semantics."
  (let ((i (if (symbolp insn) (find-insn 'cris insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun cris-insn-cost-units (insn &optional (model 'generic-cpu))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (cris-insn-cost insn model)))
