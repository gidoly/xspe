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
xspe_eval_test(sm89_kmd ${XSPE_CORE} ${XSPE_SM89} ${sm89_t}/kmd.lisp)
add_test(NAME sm89_kmd_layout
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${XSPE_CC_ARG}
        "-DINPUT=${XSPE_CORE};${XSPE_SM89};${sm89_t}/kmdlayout.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/sm89_kmd_layout -P ${sm89_t}/kmdlayout.cmake)
add_test(NAME sm89_d3dkmt_probe
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
        "-DINPUT=${XSPE_CORE};${XSPE_SM89};${sm89_t}/d3dkmt.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/sm89_d3dkmt_probe -P ${sm89_t}/d3dkmt.cmake)
set_tests_properties(sm89_d3dkmt_probe PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: ")
