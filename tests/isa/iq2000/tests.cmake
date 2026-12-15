# SPDX-License-Identifier: GPL-3.0-or-later

set(iq_t ${CMAKE_CURRENT_LIST_DIR})

xspe_eval_test(iq2000_sem ${XSPE_CORE} ${XSPE_IQ2000} ${iq_t}/run.lisp ${iq_t}/sem.lisp)
xspe_eval_test(iq2000_prog ${XSPE_CORE} ${XSPE_IQ2000} ${iq_t}/prog.lisp ${iq_t}/main.lisp)
xspe_lower_test(iq2000 ${XSPE_CORE} ${XSPE_IQ2000} ${iq_t}/prog.lisp)

xspe_iq2000_files(iq10_files iq10)
xspe_eval_test(iq2000_prog_iq10 ${XSPE_CORE} ${iq10_files} ${iq_t}/prog.lisp ${iq_t}/main.lisp)
xspe_lower_test(iq2000_iq10 ${XSPE_CORE} ${iq10_files} ${iq_t}/prog.lisp)
