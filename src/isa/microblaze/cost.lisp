;;;; cost.lisp - MicroBlaze instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.microblaze)

(defun mb-insn-cost (insn &optional (model 'generic-cpu))
  (let ((i (if (symbolp insn) (find-insn 'microblaze insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun mb-insn-cost-units (insn &optional (model 'generic-cpu))
  (cost-units (mb-insn-cost insn model)))
