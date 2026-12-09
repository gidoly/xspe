# SPDX-License-Identifier: GPL-3.0-or-later
# Emits tests/isa/sm89/d3dkmt.lisp against the platform + d3dkmt_nv resolutes, compiles cleanly
# (-std=c99 -Wall -Wextra -Werror), and runs on live hardware (skipping off Windows or without NVIDIA).
# cmake -DCTIL=... -DCC=... -DRT=<resolute dir> "-DINPUT=..." -DOUT=<dir> [-DPREFIX=...] -P d3dkmt.cmake
include(${CMAKE_CURRENT_LIST_DIR}/../../prefix.cmake)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CTIL} --emit ${OUT}/d3dkmt_probe.c ${ctil_prefix} -R ${host_res},d3dkmt_nv ${INPUT}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${CC} -std=c99 -O2 -Wall -Wextra -Werror ${cc_prefix}
        ${host_inc} -I${RT}/d3dkmt_nv -I${RT}/window
        ${RT}/d3dkmt_nv/d3dkmt_nv.c ${host_src}
        -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable
        ${OUT}/d3dkmt_probe.c
        ${host_libs} -o ${OUT}/d3dkmt_probe${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling d3dkmt_probe failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${OUT}/d3dkmt_probe${host_exe} OUTPUT_VARIABLE run_out ERROR_VARIABLE run_err RESULT_VARIABLE rc)
message(STATUS "${run_out}${run_err}")
if(NOT rc EQUAL 0 OR "${run_out}" MATCHES "d3dkmt_nv: FAIL")
    message(FATAL_ERROR "d3dkmt_probe failed (${rc}):\n${run_out}${run_err}")
endif()
if(NOT "${run_out}" MATCHES "SKIP: " AND NOT "${run_out}" MATCHES "d3dkmt_nv: PASS")
    message(FATAL_ERROR "d3dkmt_probe did not report PASS or SKIP:\n${run_out}${run_err}")
endif()
