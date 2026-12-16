;;;; cost.lisp - Blackfin instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bfin)

(defun bfin-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of Blackfin instruction INSN (on bfin16 or bfin32) under
   MODEL, and the kind it is priced as; nil when INSN has no semantics."
  (let ((i (if (symbolp insn)
               (or (find-insn 'bfin16 insn) (find-insn 'bfin32 insn))
               insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model nil i))))

(defun bfin-insn-cost-units (insn &optional (model 'generic-cpu))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (bfin-insn-cost insn model)))
