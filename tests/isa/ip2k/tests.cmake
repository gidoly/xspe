# SPDX-License-Identifier: GPL-3.0-or-later

set(ip2k_t ${CMAKE_CURRENT_LIST_DIR})

xspe_eval_test(ip2k_sem ${XSPE_CORE} ${XSPE_IP2K} ${ip2k_t}/run.lisp ${ip2k_t}/sem.lisp)
xspe_eval_test(ip2k_prog ${XSPE_CORE} ${XSPE_IP2K} ${ip2k_t}/prog.lisp ${ip2k_t}/main.lisp)
xspe_lower_test(ip2k ${XSPE_CORE} ${XSPE_IP2K} ${ip2k_t}/prog.lisp)
xspe_eval_test(ip2k_m68k ${XSPE_CORE} ${XSPE_M68K} ${XSPE_IP2K} ${XSPE_ISEL_CORE}
    ${PROJECT_SOURCE_DIR}/src/isel/ip2k.lisp ${ip2k_t}/m68k_recomp.lisp)
