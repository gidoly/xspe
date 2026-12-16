;;;; cost.lisp - OpenRISC 1000 instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.or1k)

(defun or1k-insn-cost (insn &optional (model 'generic-cpu))
  (let ((i (if (symbolp insn) (find-insn 'or1k insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun or1k-insn-cost-units (insn &optional (model 'generic-cpu))
  (cost-units (or1k-insn-cost insn model)))
