# SPDX-License-Identifier: GPL-3.0-or-later

set(ft32_t ${CMAKE_CURRENT_LIST_DIR})

xspe_eval_test(ft32_sem ${XSPE_CORE} ${XSPE_FT32} ${ft32_t}/run.lisp ${ft32_t}/sem.lisp)
xspe_eval_test(ft32_prog ${XSPE_CORE} ${XSPE_FT32} ${ft32_t}/prog.lisp ${ft32_t}/main.lisp)
xspe_lower_test(ft32 ${XSPE_CORE} ${XSPE_FT32} ${ft32_t}/prog.lisp)
xspe_eval_test(ft32_m68k ${XSPE_CORE} ${XSPE_M68K} ${XSPE_FT32} ${XSPE_ISEL_CORE}
    ${PROJECT_SOURCE_DIR}/src/isel/ft32.lisp ${ft32_t}/m68k_recomp.lisp)
