;;;; src/isa/fr/cost.lisp - Fujitsu FR / FR60 cycle cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.fr)

(defun fr-insn-cost-units (name &optional (cost-model 'generic-cpu))
  "Return execution cycle cost units from FR60 Table A.2 CYC column."
  (declare (ignore cost-model))
  (cond
    ((member name '(mul mulu) :test #'eq) 5)
    ((member name '(mulh muluh ldi32 int_u8 inte reti) :test #'eq) 3)
    ((member name '(ldi20 jmp call12 callr ret bcc) :test #'eq) 2)
    (t 1)))
