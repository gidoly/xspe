# SPDX-License-Identifier: GPL-3.0-or-later
# The C bitcode (src/isa/cbc): each instruction on sample values against what
# C gives for the operator (the floating ones against IEEE 754's bits), and a
# program run by the interpreter (ctil --eval, and lowered to C).
set(cbc_isa_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(cbc_sem ${XSPE_CORE} ${XSPE_CBC} ${cbc_isa_t}/sem.lisp)
xspe_eval_test(cbc_float ${XSPE_CORE} ${XSPE_CBC} ${cbc_isa_t}/float.lisp)
xspe_eval_test(cbc_sys ${XSPE_CORE} ${XSPE_CBC} ${cbc_isa_t}/sys.lisp)
xspe_eval_test(cbc_atomic ${XSPE_CORE} ${XSPE_CBC} ${cbc_isa_t}/atomic.lisp)
xspe_eval_test(cbc_prog ${XSPE_CORE} ${XSPE_CBC} ${cbc_isa_t}/prog.lisp ${cbc_isa_t}/run.lisp)
xspe_lower_test(cbc ${XSPE_CORE} ${XSPE_CBC} ${cbc_isa_t}/prog.lisp)
add_test(NAME cbc_direct
    COMMAND ${CMAKE_COMMAND}
        -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches}
        -DOUT_CBC=${CMAKE_CURRENT_BINARY_DIR}/cbc_direct_test.cbc
        "-DCORE_MIN=${PROJECT_SOURCE_DIR}/src/core/package.lisp;${PROJECT_SOURCE_DIR}/src/core/types.lisp;${PROJECT_SOURCE_DIR}/src/core/host.lisp"
        -DPROG=${cbc_isa_t}/direct_prog.lisp
        "-DEVAL_INPUT=${XSPE_CORE};${XSPE_CBC}"
        -DRUNNER=${cbc_isa_t}/direct_run.lisp
        -P ${cbc_isa_t}/direct_test.cmake)
add_test(NAME cbc_direct_s2
    COMMAND ${CMAKE_COMMAND}
        -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches}
        -DOUT_CBC=${CMAKE_CURRENT_BINARY_DIR}/cbc_direct_s2_test.cbc
        "-DCORE_MIN=${PROJECT_SOURCE_DIR}/src/core/package.lisp;${PROJECT_SOURCE_DIR}/src/core/types.lisp;${PROJECT_SOURCE_DIR}/src/core/host.lisp"
        -DPROG=${cbc_isa_t}/direct_s2_prog.lisp
        "-DEVAL_INPUT=${XSPE_CORE};${XSPE_CBC}"
        -DRUNNER=${cbc_isa_t}/direct_s2_run.lisp
        -P ${cbc_isa_t}/direct_s2_test.cmake)
set(_cbc_s3_aot_args)
if(TARGET cbcaot)
    list(APPEND _cbc_s3_aot_args -DCBCAOT=$<TARGET_FILE:cbcaot>)
endif()
if(TARGET cbcaot_exe)
    list(APPEND _cbc_s3_aot_args -DCBCAOT_EXE=$<TARGET_FILE:cbcaot_exe>)
endif()
add_test(NAME cbc_direct_s3
    COMMAND ${CMAKE_COMMAND}
        -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches}
        -DOUT_CBC=${CMAKE_CURRENT_BINARY_DIR}/cbc_direct_s3_test.cbc
        -DOUT_NATIVE_CBC=${CMAKE_CURRENT_BINARY_DIR}/cbc_direct_s3_native.cbc
        ${_cbc_s3_aot_args}
        "-DCORE_MIN=${PROJECT_SOURCE_DIR}/src/core/package.lisp;${PROJECT_SOURCE_DIR}/src/core/types.lisp;${PROJECT_SOURCE_DIR}/src/core/host.lisp"
        -DPROG=${cbc_isa_t}/direct_s3_prog.lisp
        "-DEVAL_INPUT=${XSPE_CORE};${XSPE_CBC}"
        -DRUNNER=${cbc_isa_t}/direct_s3_run.lisp
        -P ${cbc_isa_t}/direct_s3_test.cmake)
add_test(NAME cbc_direct_s4
    COMMAND ${CMAKE_COMMAND}
        -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches}
        -DOUT_CBC=${CMAKE_CURRENT_BINARY_DIR}/cbc_direct_s4_test.cbc
        -DOUT_NATIVE_CBC=${CMAKE_CURRENT_BINARY_DIR}/cbc_direct_s4_native.cbc
        ${_cbc_s3_aot_args}
        "-DCORE_MIN=${PROJECT_SOURCE_DIR}/src/core/package.lisp;${PROJECT_SOURCE_DIR}/src/core/types.lisp;${PROJECT_SOURCE_DIR}/src/core/host.lisp"
        -DPROG=${cbc_isa_t}/direct_s4_prog.lisp
        "-DEVAL_INPUT=${XSPE_CORE};${XSPE_CBC}"
        -DRUNNER=${cbc_isa_t}/direct_s4_run.lisp
        -P ${cbc_isa_t}/direct_s4_test.cmake)
add_test(NAME cbc_direct_s5
    COMMAND ${CMAKE_COMMAND}
        -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches}
        -DOUT_CBC=${CMAKE_CURRENT_BINARY_DIR}/cbc_direct_s5_test.cbc
        -DOUT_NATIVE_CBC=${CMAKE_CURRENT_BINARY_DIR}/cbc_direct_s5_native.cbc
        ${_cbc_s3_aot_args}
        "-DCORE_MIN=${PROJECT_SOURCE_DIR}/src/core/package.lisp;${PROJECT_SOURCE_DIR}/src/core/types.lisp;${PROJECT_SOURCE_DIR}/src/core/host.lisp"
        -DPROG=${cbc_isa_t}/direct_s5_prog.lisp
        "-DEVAL_INPUT=${XSPE_CORE};${XSPE_CBC}"
        -DRUNNER=${cbc_isa_t}/direct_s5_run.lisp
        -P ${cbc_isa_t}/direct_s5_test.cmake)
add_test(NAME cbc_direct_u64
    COMMAND ${CMAKE_COMMAND}
        -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches}
        -DOUT_CBC=${CMAKE_CURRENT_BINARY_DIR}/cbc_direct_u64_test.cbc
        -DOUT_NATIVE_CBC=${CMAKE_CURRENT_BINARY_DIR}/cbc_direct_u64_native.cbc
        ${_cbc_s3_aot_args}
        "-DCORE_MIN=${PROJECT_SOURCE_DIR}/src/core/package.lisp;${PROJECT_SOURCE_DIR}/src/core/types.lisp;${PROJECT_SOURCE_DIR}/src/core/host.lisp"
        -DPROG=${cbc_isa_t}/direct_u64_prog.lisp
        "-DEVAL_INPUT=${XSPE_CORE};${XSPE_CBC}"
        -DRUNNER=${cbc_isa_t}/direct_u64_run.lisp
        -P ${cbc_isa_t}/direct_u64_test.cmake)
