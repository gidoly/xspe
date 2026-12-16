# SPDX-License-Identifier: GPL-3.0-or-later
# Broadcom VideoCore IV scalar ISA tests.
set(vc4_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(videocore_enc  ${XSPE_CORE} ${XSPE_VIDEOCORE} ${vc4_t}/run.lisp ${vc4_t}/enc.lisp)
xspe_eval_test(videocore_sem  ${XSPE_CORE} ${XSPE_VIDEOCORE} ${vc4_t}/run.lisp ${vc4_t}/sem.lisp)
xspe_eval_test(videocore_prog ${XSPE_CORE} ${XSPE_VIDEOCORE} ${vc4_t}/prog.lisp ${vc4_t}/main.lisp)
xspe_lower_test(videocore     ${XSPE_CORE} ${XSPE_VIDEOCORE} ${vc4_t}/prog.lisp)
