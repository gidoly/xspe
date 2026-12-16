;;;; cost.lisp - AVR instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Prices each AVR instruction with core's GENERIC-CPU
;;;; (src/core/cost/generic.lisp) via COST-SEM-ENTRY (src/core/cost.lisp).

(in-package :isa.avr)

(defun avr-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of AVR instruction INSN (an insn-info or its name) under
   MODEL, and the kind it is priced as; nil when INSN has no semantics."
  (let ((i (if (symbolp insn) (find-insn 'avr insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun avr-insn-cost-units (insn &optional (model 'generic-cpu))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (avr-insn-cost insn model)))
