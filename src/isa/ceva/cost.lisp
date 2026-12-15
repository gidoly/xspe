;;;; cost.lisp - CEVA XpertTeak DSP instruction cycle cost units.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defun ceva-insn-cost-units (name &optional (cost-model 'generic-cpu))
  "Return execution cycle cost units (1 single-word ALU/MAC/MOV, 2 two-word/branch) for NAME."
  (declare (ignore cost-model))
  (let ((entry (assoc name *ceva-encodings*)))
    (cond ((and entry (third entry)) 2)
          ((member (string-upcase (symbol-name name))
                   '("BR" "BRR" "CALL" "CALLR" "CALLA" "CALLA_1" "RET" "RETI" "RETIC" "RETS" "BKREP" "BKREP_1")
                   :test #'string=)
           2)
          (t 1))))
