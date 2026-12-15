;;;; cost.lisp - NEC uCOM-4 machine-cycle cost per instruction.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ucom4)

(defun ucom4-insn-cost-units (name &optional (cost-model 'generic-cpu))
  "Return the hardware machine-cycle cost (1 or 2) for uCOM-4 instruction NAME."
  (declare (ignore cost-model))
  (let ((insn (find name (isa-insn-list 'ucom4)
                    :key #'insn-name
                    :test (lambda (a b) (string= (symbol-name a) (symbol-name b))))))
    (when insn
      (if (some (lambda (f) (< (second f) 8)) (insn-fields insn)) 2 1))))
