;;;; cost.lisp - LoongArch instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.loongarch)

(defun la-insn-cost (insn &optional (model 'generic-cpu))
  (let ((i (if (symbolp insn) (find-insn 'loongarch insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun la-insn-cost-units (insn &optional (model 'generic-cpu))
  (cost-units (la-insn-cost insn model)))
