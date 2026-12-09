# SPDX-License-Identifier: GPL-3.0-or-later
set(d3dkmt_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(d3dkmt_kmd ${XSPE_CORE} ${XSPE_HOSTISA_D3DKMT_NV} ${d3dkmt_t}/kmd.lisp)
add_test(NAME d3dkmt_kmd_layout
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${XSPE_CC_ARG}
        "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_D3DKMT_NV};${d3dkmt_t}/kmdlayout.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/d3dkmt_kmd_layout -P ${d3dkmt_t}/kmdlayout.cmake)
add_test(NAME d3dkmt_nv_probe
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
        "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_D3DKMT_NV};${d3dkmt_t}/probe.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/d3dkmt_nv_probe -P ${d3dkmt_t}/probe.cmake)
set_tests_properties(d3dkmt_nv_probe PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: ")
xspe_eval_test(isel_hostisa_d3dkmt ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${XSPE_ISEL_GRV} ${XSPE_ISEL_HOSTISA}
    ${PROJECT_SOURCE_DIR}/src/hostisa/gpu/d3dkmt_nv.lisp ${d3dkmt_t}/hostisa.lisp)
