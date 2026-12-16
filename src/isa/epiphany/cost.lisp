;;;; cost.lisp - Adapteva Epiphany instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.epiphany)

(defun epiphany-insn-cost (insn &optional (model 'generic-cpu) (isa (ep-model-isa (first (ep-models)))))
  (let ((i (if (symbolp insn) (find-insn isa insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun epiphany-insn-cost-units (insn &optional (model 'generic-cpu) (isa (ep-model-isa (first (ep-models)))))
  (cost-units (epiphany-insn-cost insn model isa)))
