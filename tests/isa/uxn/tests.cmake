# SPDX-License-Identifier: GPL-3.0-or-later
# Uxn (src/isa/uxn): the instructions on sample programs against [UXNTAL7]'s values, the
# assembler and the disassembler, programs run by the interpreter (ctil --eval, and lowered
# to C), and [UXN11]'s opcode tester where tests/isa/uxn/fetch.sh fetched it.
set(uxn_isa_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(uxn_sem ${XSPE_CORE} ${XSPE_UXN} ${uxn_isa_t}/sem.lisp)
xspe_eval_test(uxn_asm ${XSPE_CORE} ${XSPE_UXN} ${uxn_isa_t}/asm.lisp)
xspe_eval_test(uxn_prog ${XSPE_CORE} ${XSPE_UXN} ${uxn_isa_t}/prog.lisp ${uxn_isa_t}/run.lisp)
xspe_lower_test(uxn ${XSPE_CORE} ${XSPE_UXN} ${uxn_isa_t}/prog.lisp)
set(XSPE_UXN_CACHE "$ENV{HOME}/.cache/uxn" CACHE PATH
    "the folder of [UXN11]'s Uxntal tests (tests/isa/uxn/fetch.sh), for uxn_opctest and the varvara tests")
if(EXISTS ${XSPE_UXN_CACHE}/opctest.tal)
    set(uxn_opc_arg ${CMAKE_CURRENT_BINARY_DIR}/uxn_opctest_arg.lisp)
    file(WRITE ${uxn_opc_arg} "(in-package :isa.uxn)\n(defparameter *uxn-opctest* \"${XSPE_UXN_CACHE}/opctest.tal\")\n")
    xspe_eval_test(uxn_opctest ${XSPE_CORE} ${XSPE_UXN} ${uxn_opc_arg} ${uxn_isa_t}/opctest.lisp)
endif()

# src/isel/uxn.lisp's runtime (Uxn as a host): each routine on 64-bit cells, run by the interpreter,
# against Common Lisp's arithmetic on edge values (tests/isel/uxn/rt.lisp)
xspe_eval_test(isel_uxn_rt ${XSPE_CORE} ${XSPE_UXN} ${XSPE_ISEL_CORE}
    ${XSPE_ISEL_UXN} ${PROJECT_SOURCE_DIR}/tests/isel/uxn/rt.lisp)
