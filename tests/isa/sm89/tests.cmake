# SPDX-License-Identifier: GPL-3.0-or-later
# SM89 (Ada Lovelace) tests: encodings, semantics, guest warp program, assembler, and DocumentSASS scheduling cost model.
set(sm89_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(sm89_enc ${XSPE_CORE} ${XSPE_SM89} ${sm89_t}/enc.lisp)
xspe_eval_test(sm89_sem ${XSPE_CORE} ${XSPE_SM89} ${sm89_t}/sem.lisp)
xspe_eval_test(sm89_prog ${XSPE_CORE} ${XSPE_SM89} ${sm89_t}/prog.lisp ${sm89_t}/run.lisp)
xspe_lower_test(sm89 ${XSPE_CORE} ${XSPE_SM89} ${sm89_t}/prog.lisp)
xspe_eval_test(sm89_asm ${XSPE_CORE} ${XSPE_SM89} ${sm89_t}/asm.lisp)
xspe_eval_test(sm89_cost ${XSPE_CORE} ${XSPE_SM89} ${sm89_t}/cost.lisp)
xspe_eval_test(sm89_emit ${XSPE_CORE} ${XSPE_SM89} ${sm89_t}/emit.lisp)
