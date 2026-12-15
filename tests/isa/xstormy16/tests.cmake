# SPDX-License-Identifier: GPL-3.0-or-later
# Xstormy16 (src/isa/xstormy16), Sanyo Xstormy16 16-bit RISC guest role:
# instruction semantics (run.lisp, sem.lisp) and a guest program
# evaluated and lowered to C99 (prog.lisp, main.lisp).
set(st_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(xstormy16_sem ${XSPE_CORE} ${XSPE_XSTORMY16} ${st_t}/run.lisp ${st_t}/sem.lisp)
xspe_eval_test(xstormy16_prog ${XSPE_CORE} ${XSPE_XSTORMY16} ${st_t}/prog.lisp ${st_t}/main.lisp)
xspe_lower_test(xstormy16 ${XSPE_CORE} ${XSPE_XSTORMY16} ${st_t}/prog.lisp)
