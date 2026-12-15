# SPDX-License-Identifier: GPL-3.0-or-later
# The Fairchild F8 (src/isa/f8): each instruction on sample states with the manuals' worked examples, on
# both chip sets (f8_sem); our program run by the interpreters (ctil --eval, and lowered to C).
set(f8_isa_t ${CMAKE_CURRENT_LIST_DIR})
# every model, in one order, whatever XSPE_F8_MODELS the build has
xspe_f8_files(XSPE_F8_ALL "f3851;f3853")
xspe_eval_test(f8_sem ${XSPE_CORE} ${XSPE_F8_ALL} ${f8_isa_t}/sem.lisp)
xspe_eval_test(f8_prog ${XSPE_CORE} ${XSPE_F8_ALL} ${f8_isa_t}/prog.lisp ${f8_isa_t}/run.lisp)
xspe_lower_test(f8 ${XSPE_CORE} ${XSPE_F8_ALL} ${f8_isa_t}/prog.lisp)
# the host role: the tiles, the pairs of the chip sets, and each plan run as host code
xspe_eval_test(f8_host ${XSPE_CORE} ${XSPE_F8_ALL} ${XSPE_ISEL_CORE} ${XSPE_ISEL_F8} ${f8_isa_t}/host.lisp)
