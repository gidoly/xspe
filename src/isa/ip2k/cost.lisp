;;;; cost.lisp - Ubicom IP2K instruction cycle cost units.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ip2k)

(defun ip2k-insn-cost-units (name &optional (cost-model 'generic-cpu))
  "Return execution cycle count (1 ALU/bit/mov/mul, 2/3 branch/call/ret/skip) for NAME."
  (declare (ignore cost-model))
  (let ((n (string-upcase (symbol-name name))))
    (cond ((member n '("JMP" "CALL" "RET" "RETNP" "RETW_L" "RETI" "PAGE"
                       "SB" "SNB" "CSEW_L" "CSNEW_L" "CSEW_FR" "CSNEW_FR"
                       "INCSZ_FR" "INCSZW_FR" "DECSZ_FR" "DECSZW_FR"
                       "INCSNZ_FR" "INCSNZW_FR" "DECSNZ_FR" "DECSNZW_FR"
                       "PUSH_FR" "PUSH_L" "POP_FR" "FREAD" "FWRITE" "FERASE")
                   :test #'string=)
           2)
          (t 1))))
