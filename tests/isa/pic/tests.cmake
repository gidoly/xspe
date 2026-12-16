# SPDX-License-Identifier: GPL-3.0-or-later
# Microchip PIC 14-bit Mid-Range + Enhanced Mid-Range tests.
set(pic_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(pic_enc  ${XSPE_CORE} ${XSPE_PIC} ${pic_t}/run.lisp ${pic_t}/enc.lisp)
xspe_eval_test(pic_sem  ${XSPE_CORE} ${XSPE_PIC} ${pic_t}/run.lisp ${pic_t}/sem.lisp)
xspe_eval_test(pic_prog ${XSPE_CORE} ${XSPE_PIC} ${pic_t}/prog.lisp ${pic_t}/main.lisp)
xspe_lower_test(pic     ${XSPE_CORE} ${XSPE_PIC} ${pic_t}/prog.lisp)
