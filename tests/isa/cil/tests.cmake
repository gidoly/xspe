# SPDX-License-Identifier: GPL-3.0-or-later
# .NET CIL (src/isa/cil): opcode table consistency (cil_optab), instruction semantics (cil_sem),
# and a multi-method CIL program evaluated and lowered to C (cil_prog, lower_cil).

set(cil_t ${CMAKE_CURRENT_LIST_DIR})
xspe_cil_files(cil_l "ecma335;net8")
xspe_eval_test(cil_optab ${XSPE_CORE} ${cil_l} ${cil_t}/optab.lisp)
xspe_eval_test(cil_sem ${XSPE_CORE} ${cil_l} ${cil_t}/sem.lisp)
xspe_eval_test(cil_prog ${XSPE_CORE} ${cil_l} ${cil_t}/prog.lisp ${cil_t}/run.lisp)
xspe_lower_test(cil ${XSPE_CORE} ${cil_l} ${cil_t}/prog.lisp)
