# SPDX-License-Identifier: GPL-3.0-or-later

set(pru_t ${CMAKE_CURRENT_LIST_DIR})

xspe_eval_test(pru_sem ${XSPE_CORE} ${XSPE_PRU} ${pru_t}/run.lisp ${pru_t}/sem.lisp)
xspe_eval_test(pru_prog ${XSPE_CORE} ${XSPE_PRU} ${pru_t}/prog.lisp ${pru_t}/main.lisp)
xspe_lower_test(pru ${XSPE_CORE} ${XSPE_PRU} ${pru_t}/prog.lisp)
xspe_eval_test(pru_m68k ${XSPE_CORE} ${XSPE_M68K} ${XSPE_PRU} ${XSPE_ISEL_CORE}
    ${PROJECT_SOURCE_DIR}/src/isel/pru.lisp ${pru_t}/m68k_recomp.lisp)
