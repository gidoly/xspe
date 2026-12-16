;;;; cost.lisp - ARC instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.arc)

(defun arc-insn-cost (insn &optional (model 'generic-cpu))
  (let ((i (if (symbolp insn)
               (or (find insn (isa-insn-list 'arc32) :key #'insn-name)
                   (find insn (isa-insn-list 'arc16) :key #'insn-name))
               insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model nil i))))

(defun arc-insn-cost-units (insn &optional (model 'generic-cpu))
  (cost-units (arc-insn-cost insn model)))
