# SPDX-License-Identifier: GPL-3.0-or-later
set(i4004_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(i4004_sem ${XSPE_CORE} ${XSPE_I4004} ${i4004_t}/run.lisp ${i4004_t}/sem.lisp)
xspe_eval_test(i4004_prog ${XSPE_CORE} ${XSPE_I4004} ${i4004_t}/prog.lisp ${i4004_t}/main.lisp)
xspe_lower_test(i4004 ${XSPE_CORE} ${XSPE_I4004} ${i4004_t}/prog.lisp)
xspe_eval_test(i4004_host ${XSPE_CORE} ${XSPE_I4004} ${XSPE_ISEL_CORE} ${XSPE_ISEL_I4004} ${i4004_t}/host.lisp)
