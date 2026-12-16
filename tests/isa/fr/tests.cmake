# SPDX-License-Identifier: GPL-3.0-or-later

set(fr_t ${CMAKE_CURRENT_LIST_DIR})

xspe_eval_test(fr_sem ${XSPE_CORE} ${XSPE_FR} ${fr_t}/run.lisp ${fr_t}/sem.lisp)
xspe_eval_test(fr_prog ${XSPE_CORE} ${XSPE_FR} ${fr_t}/prog.lisp ${fr_t}/main.lisp)
xspe_lower_test(fr ${XSPE_CORE} ${XSPE_FR} ${fr_t}/prog.lisp)
