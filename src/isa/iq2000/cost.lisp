;;;; cost.lisp - Vitesse IQ2000/IQ10 instruction cycle cost units.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.iq2000)

(defun iq2000-insn-cost-units (name &optional (cost-model 'generic-cpu))
  "Return abstract execution cycle units (1 ALU, 2 mem/branch/double) for NAME."
  (declare (ignore cost-model))
  (let ((n (string-upcase (symbol-name name))))
    (cond ((member n '("LDW" "SDW") :test #'string=) 3)
          ((member n '("LB" "LBU" "LH" "LHU" "LW" "SB" "SH" "SW"
                       "BEQ" "BEQL" "BNE" "BNEL" "BLTZ" "BLTZL" "BLTZAL" "BLTZALL"
                       "BGEZ" "BGEZL" "BGEZAL" "BGEZALL" "BGTZ" "BGTZL" "BGTZ-Q10" "BGTZL-Q10"
                       "BGTZAL" "BGTZALL" "BLEZ" "BLEZL" "BLEZ-Q10" "BLEZL-Q10" "BLEZAL" "BLEZALL"
                       "BMB0" "BMB1" "BMB2" "BMB3" "BMB" "BMB-Q10" "BMBL"
                       "BBI" "BBIN" "BBV" "BBVN" "BBIL" "BBINL" "BBVL" "BBVNL"
                       "BRI" "BRV" "BCTX" "J" "JQ10" "JAL" "JALQ10" "JR" "JALR")
                   :test #'string=)
           2)
          (t 1))))
