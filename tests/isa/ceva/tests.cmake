# SPDX-License-Identifier: GPL-3.0-or-later

set(ceva_t ${CMAKE_CURRENT_LIST_DIR})

xspe_eval_test(ceva_sem ${XSPE_CORE} ${XSPE_CEVA} ${ceva_t}/run.lisp ${ceva_t}/sem.lisp)
xspe_eval_test(ceva_prog ${XSPE_CORE} ${XSPE_CEVA} ${ceva_t}/prog.lisp ${ceva_t}/main.lisp)
xspe_lower_test(ceva ${XSPE_CORE} ${XSPE_CEVA} ${ceva_t}/prog.lisp)
xspe_eval_test(ceva_m68k ${XSPE_CORE} ${XSPE_M68K} ${XSPE_CEVA} ${XSPE_ISEL_CORE}
    ${PROJECT_SOURCE_DIR}/src/isel/ceva.lisp ${ceva_t}/m68k_recomp.lisp)
