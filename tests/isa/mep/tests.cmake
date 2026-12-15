# SPDX-License-Identifier: GPL-3.0-or-later

set(mep_t ${CMAKE_CURRENT_LIST_DIR})

xspe_eval_test(mep_sem ${XSPE_CORE} ${XSPE_MEP} ${mep_t}/run.lisp ${mep_t}/sem.lisp)
xspe_eval_test(mep_prog ${XSPE_CORE} ${XSPE_MEP} ${mep_t}/prog.lisp ${mep_t}/main.lisp)
xspe_lower_test(mep ${XSPE_CORE} ${XSPE_MEP} ${mep_t}/prog.lisp)
xspe_eval_test(mep_m68k ${XSPE_CORE} ${XSPE_M68K} ${XSPE_MEP} ${XSPE_ISEL_CORE}
    ${PROJECT_SOURCE_DIR}/src/isel/mep.lisp ${mep_t}/m68k_recomp.lisp)
