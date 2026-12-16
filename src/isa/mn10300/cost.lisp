;;;; cost.lisp - MN10300 / AM33 instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Prices each MN10300 instruction with core's GENERIC-CPU
;;;; (src/core/cost/generic.lisp) via COST-SEM-ENTRY (src/core/cost.lisp).

(in-package :isa.mn10300)

(defun mn10300-insn-cost (insn &optional (model 'generic-cpu) (isa (mn-model-isa (first (mn-models)))))
  "-> the cost-entry of MN10300 instruction INSN (an insn-info or its name) under
   MODEL, and the kind it is priced as; nil when INSN has no semantics."
  (let ((i (if (symbolp insn) (find-insn isa insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun mn10300-insn-cost-units (insn &optional (model 'generic-cpu) (isa (mn-model-isa (first (mn-models)))))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (mn10300-insn-cost insn model isa)))
