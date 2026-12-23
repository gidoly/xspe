# SPDX-License-Identifier: GPL-3.0-or-later
set(nvrm_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(nvrm_kmd ${XSPE_CORE} ${XSPE_HOSTISA_NVRM} ${nvrm_t}/kmd.lisp)
# the presenter's Pascal kernels: gen/sm61k.lisp is what sm61k.lisp's instructions assemble to
add_test(NAME nvrm_sm61k_gen
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/nvrm_sm61k_gen.rsp
        "-DINPUT=${XSPE_CORE};${XSPE_NVSASS_SM61};${PROJECT_SOURCE_DIR}/src/hostisa/nvrm/sm61k.lisp" -DACCEPT=${XSPE_ACCEPT}
        -DGEN=${PROJECT_SOURCE_DIR}/src/hostisa/nvrm/gen/sm61k.lisp -DOUT=${CMAKE_CURRENT_BINARY_DIR}/nvrm_sm61k.lisp
        -P ${nvrm_t}/sm61kgen.cmake)
add_test(NAME nvrm_kmd_layout
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/nvrm_kmd_layout.rsp ${XSPE_CC_ARG}
        "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_NVRM};${nvrm_t}/kmdlayout.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/nvrm_kmd_layout -P ${nvrm_t}/kmdlayout.cmake)
add_test(NAME nvrm_probe
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/nvrm_probe.rsp ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
        "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_NVRM};${nvrm_t}/probe.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/nvrm_probe -P ${nvrm_t}/probe.cmake)
set_tests_properties(nvrm_probe PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: " RUN_SERIAL TRUE)
add_test(NAME nvrm_sm61_hw
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/nvrm_sm61_hw.rsp ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
        "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_NVRM};${nvrm_t}/sm61_hw.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/nvrm_sm61_hw -P ${nvrm_t}/sm61_hw.cmake)
set_tests_properties(nvrm_sm61_hw PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: " RUN_SERIAL TRUE)
set(nvrm_gen ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${PROJECT_SOURCE_DIR}/src/isel/grvnv.lisp ${grvnv_plans} ${nvrm_t}/grvgen.lisp)
add_test(NAME nvrm_exec_hw
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches}
        -DCTIL_OPTS=@${xspe_ctil_optdir}/nvrm_exec_hw.rsp
        -DCTIL_GEN_OPTS=@${xspe_ctil_optdir}/sm89_grv.rsp
        ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
        "-DGEN_INPUT=${XSPE_CORE};${XSPE_NVSASS_SM89};${nvrm_gen};${nvrm_t}/exec_hw_gen.lisp"
        "-DGEN61_INPUT=${XSPE_CORE};${XSPE_NVSASS_SM61};${nvrm_gen};${nvrm_t}/exec_hw_gen.lisp"
        "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_NVRM}" -DRUNNER=${nvrm_t}/exec_hw.lisp
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/nvrm_exec_hw -P ${nvrm_t}/exec_hw.cmake)
set_tests_properties(nvrm_exec_hw PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: " RUN_SERIAL TRUE)
xspe_eval_test(isel_hostisa_nvrm ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${XSPE_ISEL_GRV} ${XSPE_ISEL_HOSTISA}
    ${PROJECT_SOURCE_DIR}/src/hostisa/gpu/nvrm.lisp ${nvrm_t}/hostisa.lisp)
# Pascal's launches run on the ISA's executor (sm61ref.lisp)
xspe_eval_test(nvrm_present ${XSPE_CORE} ${XSPE_NVSASS_SM61} ${XSPE_HOSTISA_NVRM} ${XSPE_HOSTISA_NVRM_SM61REF}
    ${XSPE_PRESENT_NVRM} ${PROJECT_SOURCE_DIR}/src/core/gfx/noraster.lisp
    ${nvrm_t}/present.lisp)
xspe_eval_test(nvrm_present_grv ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${XSPE_ISEL_CORE} ${XSPE_ISEL_SM89} ${XSPE_ISEL_GRV}
    ${PROJECT_SOURCE_DIR}/src/isel/grvnv.lisp ${grvnv_plans} ${XSPE_HOSTISA_NVRM}
    ${XSPE_PRESENT_NVRM} ${PROJECT_SOURCE_DIR}/src/core/gfx/noraster.lisp
    ${nvrm_t}/present_grv.lisp)
add_test(NAME nvrm_present_hw
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches}
        -DCTIL_OPTS=@${xspe_ctil_optdir}/nvrm_present_hw.rsp ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
        "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_NVRM};${XSPE_PRESENT_NVRM};${PROJECT_SOURCE_DIR}/src/core/gfx/noraster.lisp;${nvrm_t}/present_hw.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/nvrm_present_hw -P ${nvrm_t}/present_hw.cmake)
set_tests_properties(nvrm_present_hw PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: " RUN_SERIAL TRUE)
add_test(NAME nvrm_present_grv_hw
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches}
        -DCTIL_OPTS=@${xspe_ctil_optdir}/nvrm_present_grv_hw.rsp
        -DCTIL_GEN_OPTS=@${xspe_ctil_optdir}/sm89_grv.rsp ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
        "-DGEN_INPUT=${XSPE_CORE};${XSPE_NVSASS_SM89};${nvrm_gen};${nvrm_t}/present_grv_hw_gen.lisp"
        "-DGEN61_INPUT=${XSPE_CORE};${XSPE_NVSASS_SM61};${nvrm_gen};${nvrm_t}/present_grv_hw_gen.lisp"
        "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_NVRM};${XSPE_PRESENT_NVRM};${PROJECT_SOURCE_DIR}/src/core/gfx/noraster.lisp"
        -DRUNNER=${nvrm_t}/present_grv_hw.lisp
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/nvrm_present_grv_hw -P ${nvrm_t}/present_grv_hw.cmake)
set_tests_properties(nvrm_present_grv_hw PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: " RUN_SERIAL TRUE)
