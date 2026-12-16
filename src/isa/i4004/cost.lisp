;;;; src/isa/i4004/cost.lisp - Machine-cycle cost table for Intel 4004 (1 cycle = 8 clock periods).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.i4004)

(defun i4004-insn-cost-units (name &optional (model 'i4004))
  "Machine cycles per Intel 4004 instruction (2 cycles for JCN/FIM/FIN/JUN/JMS/ISZ, 1 cycle otherwise)."
  (declare (ignore model))
  (let ((s (symbol-name name)))
    (if (member s '("JCN" "FIM" "FIN" "JUN" "JMS" "ISZ") :test #'string=)
        2
        1)))
