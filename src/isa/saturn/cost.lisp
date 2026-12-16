;;;; cost.lisp - what a Saturn instruction costs as a host: the generic CPU model, by what its semantics do.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [SASM] gives no cycle counts, and no other source here does. As RV64
;;;; does (src/isa/rv64/cost.lisp), the Saturn prices its instructions with
;;;; core's GENERIC-CPU (src/core/cost/generic.lisp) through the operations
;;;; each body performs (COST-SEM-ENTRY). A table of the Saturn's own cycles
;;;; replaces it when a source gives one.

(in-package :isa.saturn)

(defun saturn-insn-cost-units (model name &optional (cost-model 'generic-cpu))
  "the price of instruction NAME on MODEL (a keyword), as the matcher sums it; nil without semantics"
  (let ((i (find-insn (saturn-model-isa model) name)))
    (when (and i (insn-body i))
      (cost-units (cost-sem-entry (insn-body i) cost-model nil i)))))
