;;;; cost.lisp - Sunplus S+core instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.score)

(defun score-insn-cost (insn &optional (isa 'score32) (model 'generic-cpu))
  "-> the cost-entry of S+core instruction INSN under MODEL."
  (let ((i (if (symbolp insn) (find-insn isa insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model nil i))))

(defun score-insn-cost-units (insn &optional (isa 'score32) (model 'generic-cpu))
  (cost-units (score-insn-cost insn isa model)))
