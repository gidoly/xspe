# SPDX-License-Identifier: GPL-3.0-or-later
# Emits tests/hostisa/d3dkmt/present_hw.lisp against platform + d3dkmt + d3dkmt_nv + headless screen,
# compiles with C99, and exercises GPU clears and SM89 compute dispatches on live hardware.
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../prefix.cmake)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CTIL} --emit ${OUT}/d3dkmt_present_hw.c ${ctil_prefix} -R ${host_res},d3dkmt,d3dkmt_nv,screen ${INPUT}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${CC} -std=c99 -O2 -Wall -Wextra -Werror ${cc_prefix}
        -DCTIL_WIN_SYSTEM=0 -DCTIL_WIN_N=1 -DCTIL_SCREENS=1
        ${host_inc} -I${RT}/d3dkmt -I${RT}/d3dkmt_nv -I${RT}/screen -I${RT}/window
        ${RT}/d3dkmt/d3dkmt.c ${RT}/d3dkmt_nv/d3dkmt_nv.c ${RT}/screen/screen.c ${host_src}
        -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable
        ${OUT}/d3dkmt_present_hw.c
        ${host_libs} -o ${OUT}/d3dkmt_present_hw${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling d3dkmt_present_hw failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${OUT}/d3dkmt_present_hw${host_exe} OUTPUT_VARIABLE run_out ERROR_VARIABLE run_err RESULT_VARIABLE rc)
message(STATUS "${run_out}${run_err}")
if(NOT rc EQUAL 0 OR "${run_out}" MATCHES "d3dkmt_nv_present_hw: FAIL")
    message(FATAL_ERROR "d3dkmt_present_hw failed (${rc}):\n${run_out}${run_err}")
endif()
if(NOT "${run_out}" MATCHES "SKIP: " AND NOT "${run_out}" MATCHES "d3dkmt_nv_present_hw: PASS")
    message(FATAL_ERROR "d3dkmt_present_hw did not report PASS or SKIP:\n${run_out}${run_err}")
endif()
