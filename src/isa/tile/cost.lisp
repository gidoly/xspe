;;;; cost.lisp - Tilera instruction prices under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tile)

(defun tile-insn-cost (insn &optional (model 'generic-cpu))
  (let ((i (if (symbolp insn)
               (or (find-insn 'tile-x0 insn) (find-insn 'tile-x1 insn)
                   (find-insn 'tile-y0 insn) (find-insn 'tile-y1 insn) (find-insn 'tile-y2 insn))
               insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model nil i))))

(defun tile-insn-cost-units (insn &optional (model 'generic-cpu))
  (cost-units (tile-insn-cost insn model)))
