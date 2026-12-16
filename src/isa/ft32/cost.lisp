;;;; cost.lisp - FTDI FT32 instruction cost pricing under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ft32)

(defun ft32-insn-cost (insn &optional (model 'generic-cpu))
  "Return the core cost-entry of FT32 instruction INSN under MODEL."
  (let ((i (if (symbolp insn) (find-insn 'ft32 insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model 'ft32 i))))

(defun ft32-insn-cost-units (insn &optional (model 'generic-cpu))
  "Return integer cost units for FT32 instruction INSN under MODEL."
  (let ((base (or (let ((e (ft32-insn-cost insn model)))
                    (and e (cost-units e)))
                  1000)))
    (+ base 500)))
