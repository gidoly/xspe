;;;; cost.lisp - BPF prices from core semantic operation classes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bpf)

(defun bpf-insn-cost (isa instruction &optional (model 'generic-cpu))
  (let ((info (if (symbolp instruction) (find-insn isa instruction) instruction)))
    (cost-sem-entry (insn-body info) model isa info)))

(defun bpf-insn-cost-units (isa instruction &optional (model 'generic-cpu))
  (cost-units (bpf-insn-cost isa instruction model)))
