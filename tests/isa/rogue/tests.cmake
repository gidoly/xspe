# SPDX-License-Identifier: GPL-3.0-or-later
# PowerVR Rogue USC shader ISA tests.
set(rogue_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(rogue_enc  ${XSPE_CORE} ${XSPE_ROGUE} ${rogue_t}/run.lisp ${rogue_t}/enc.lisp)
xspe_eval_test(rogue_sem  ${XSPE_CORE} ${XSPE_ROGUE} ${rogue_t}/run.lisp ${rogue_t}/sem.lisp)
xspe_eval_test(rogue_prog ${XSPE_CORE} ${XSPE_ROGUE} ${rogue_t}/prog.lisp ${rogue_t}/main.lisp)
xspe_lower_test(rogue     ${XSPE_CORE} ${XSPE_ROGUE} ${rogue_t}/prog.lisp)
