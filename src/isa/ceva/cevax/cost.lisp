;;;; src/isa/ceva/cevax/cost.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defun cevax-insn-cost-units (name &optional (cost-model 'generic-cpu))
  "Return execution cycle cost units for CEVA-X instruction NAME under COST-MODEL."
  (declare (ignore cost-model))
  (cond
    ((member name '(sq_nop sq_halt sc_adds_1 sc_mov_rg sc_mov_arg s_mov_aa
                    s_and_aa s_or_aa s_xor_aa s_shift_ar_1 s_shift_lg_1
                    ls0_ld_1 ls0_st_1 ls0_st_rg_1 ls0_push_lr ls0_pop_lr
                    sc_cmpzs_1 sq_modlci sq_ret sq_trap3)
             :test #'eq)
     1)
    ((eq name 'op_f8xx) 4)
    ((member name '(va_vmpy va_vmpyxp) :test #'eq) 3)
    (t 2)))
