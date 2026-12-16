;;;; cost.lisp - Zilog eZ80 instruction pricing under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ez80)

(defun ez80-insn-cost (insn &optional (isa 'ez80) (model 'generic-cpu))
  (let ((i (if (symbolp insn) (find-insn isa insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun ez80-insn-cost-units (insn &optional (isa 'ez80) (model 'generic-cpu))
  (cost-units (ez80-insn-cost insn isa model)))
