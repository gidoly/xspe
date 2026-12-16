;;;; cost.lisp - Toshiba MeP instruction cost pricing under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mep)

(defun mep-insn-cost (insn &optional (model 'generic-cpu))
  "Return the core cost-entry of MeP instruction INSN under MODEL."
  (let ((i (if (symbolp insn) (find-insn 'mep insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model 'mep i))))

(defun mep-insn-cost-units (insn &optional (model 'generic-cpu))
  "Return integer cost units for MeP instruction INSN under MODEL, preferring 16-bit over 32-bit on ties."
  (let* ((name (if (symbolp insn) insn (insn-name insn)))
         (base (or (let ((e (mep-insn-cost insn model)))
                     (and e (cost-units e)))
                   1000))
         (fetch (if (= (mep-insn-len name) 4) 500 250)))
    (+ base fetch)))
