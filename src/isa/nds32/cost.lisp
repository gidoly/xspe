;;;; cost.lisp - NDS32 instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds32)

(defun nds-insn-cost (insn &optional (model 'generic-cpu))
  (let ((i (if (symbolp insn)
               (or (find insn (isa-insn-list 'nds32) :key #'insn-name)
                   (find insn (isa-insn-list 'nds16) :key #'insn-name))
               insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model nil i))))

(defun nds-insn-cost-units (insn &optional (model 'generic-cpu))
  (cost-units (nds-insn-cost insn model)))
