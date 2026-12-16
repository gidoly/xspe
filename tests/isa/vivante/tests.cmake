# SPDX-License-Identifier: GPL-3.0-or-later
# Vivante GCxxx 128-bit unified shader ISA tests.
set(viv_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(vivante_enc  ${XSPE_CORE} ${XSPE_VIVANTE} ${viv_t}/run.lisp ${viv_t}/enc.lisp)
xspe_eval_test(vivante_sem  ${XSPE_CORE} ${XSPE_VIVANTE} ${viv_t}/run.lisp ${viv_t}/sem.lisp)
xspe_eval_test(vivante_prog ${XSPE_CORE} ${XSPE_VIVANTE} ${viv_t}/prog.lisp ${viv_t}/main.lisp)
xspe_lower_test(vivante     ${XSPE_CORE} ${XSPE_VIVANTE} ${viv_t}/prog.lisp)
