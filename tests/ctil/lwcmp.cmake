# SPDX-License-Identifier: GPL-3.0-or-later
# Differential test for ctil's Lisp lowerer (tools/ctil/src/lower.lisp) vs btil's ctil --emit:
#   1. Emits C99 for each file of FILES with tools/ctil/src/lower.lisp (via ctilcore).
#   2. Compiles each emitted C99 file with "${CC} -std=c99 -Wall -Wextra -Werror -O2" and runs it.
#   3. Lowers the exact same file with ctil --emit, compiles with resolute, and runs it.
#   4. Requires bit-identical stdout for every file.
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)

if(CTIL_OPTS)
    set(opts ${CTIL_OPTS})
endif()

set(list "(in-package :ctil)\n(setq *ev-start* (list")
string(REPLACE "|" ";" START "${START}")
foreach(f ${START})
    string(APPEND list " \"${f}\"")
endforeach()
string(APPEND list "))\n(setq *lw-files* (list")

file(MAKE_DIRECTORY "${OUT}")
foreach(f ${FILES})
    get_filename_component(stem "${f}" NAME_WE)
    set(out_c "${OUT}/${stem}.lisp.c")
    string(APPEND list "\n (cons \"${f}\" \"${out_c}\")")
endforeach()
string(APPEND list "))\n")
file(WRITE "${OUT}/lwfiles.lisp" "${list}")

# Step 1: emit C99 for all files using tools/ctil/src/lower.lisp inside ctilcore
execute_process(COMMAND ${CTIL} ${opts} --eval ${ctil_cache_args} ${ENGINE} "${OUT}/lwfiles.lisp" "${DRIVER}"
    OUTPUT_VARIABLE emit_out ERROR_VARIABLE emit_err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil_lower: Lisp lowerer emit failed (${rc}):\n${emit_out}\n${emit_err}")
endif()

# Step 2-4: compile & run both, compare stdout bit-for-bit
foreach(f ${FILES})
    get_filename_component(stem "${f}" NAME_WE)
    set(lisp_c "${OUT}/${stem}.lisp.c")
    set(lisp_exe "${OUT}/${stem}.lisp${host_exe}")
    set(btil_c "${OUT}/${stem}.btil.c")
    set(btil_exe "${OUT}/${stem}.btil${host_exe}")

    # Compile Lisp-lowered C99 strictly with -std=c99 -Wall -Wextra -Werror
    get_filename_component(fdir "${f}" DIRECTORY)
    file(GLOB _lw_harnesses "${CMAKE_CURRENT_LIST_DIR}/lw/*.harness.c")
    set(extra_c "${CMAKE_CURRENT_LIST_DIR}/lw/lw_host_stub.c")
    if(EXISTS "${fdir}/${stem}.harness.c")
        list(APPEND extra_c "${fdir}/${stem}.harness.c")
    endif()
    execute_process(COMMAND ${CC} -std=c99 -Wall -Wextra -Werror -O2 -o "${lisp_exe}" "${lisp_c}" ${extra_c}
        OUTPUT_VARIABLE co ERROR_VARIABLE ce RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "ctil_lower: strict C99 compile failed for ${lisp_c}:\n${co}\n${ce}")
    endif()
    execute_process(COMMAND "${lisp_exe}" OUTPUT_VARIABLE lisp_out ERROR_VARIABLE le RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "ctil_lower: ${lisp_exe} exited ${rc}:\n${le}")
    endif()

    # Reference: optional golden .expected (for features beyond btil, e.g. runtime stack structs) or ctil --emit
    get_filename_component(fdir "${f}" DIRECTORY)
    set(exp_file "${fdir}/${stem}.expected")
    if(EXISTS "${exp_file}")
        file(READ "${exp_file}" btil_out)
        string(REPLACE "\r\n" "\n" btil_out "${btil_out}")
        string(REPLACE "\r\n" "\n" lisp_out "${lisp_out}")
    else()
        execute_process(COMMAND ${CTIL} ${opts} --emit "${btil_c}" ${ctil_prefix} -R ${host_res} ${CORE} "${f}"
            OUTPUT_VARIABLE bo ERROR_VARIABLE be RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "ctil_lower: reference ctil --emit failed for ${f}:\n${bo}\n${be}")
        endif()
        execute_process(COMMAND ${CC} -std=c99 -O2 ${cc_prefix} ${host_inc}
                -include "${CMAKE_CURRENT_LIST_DIR}/lw/lw_host_stub.h"
                -o "${btil_exe}" "${btil_c}" "${CMAKE_CURRENT_LIST_DIR}/lw/lw_host_stub.c" ${host_src} ${host_libs}
            OUTPUT_VARIABLE bco ERROR_VARIABLE bce RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "ctil_lower: reference compile failed for ${btil_c}:\n${bco}\n${bce}")
        endif()
        execute_process(COMMAND "${btil_exe}" OUTPUT_VARIABLE btil_out ERROR_VARIABLE bre RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "ctil_lower: reference ${btil_exe} exited ${rc}:\n${bre}")
        endif()
    endif()

    if(NOT lisp_out STREQUAL btil_out)
        file(WRITE "${OUT}/${stem}.lisp.out" "${lisp_out}")
        file(WRITE "${OUT}/${stem}.btil.out" "${btil_out}")
        message(FATAL_ERROR "ctil_lower: output mismatch for ${stem}:\n  lisp: ${OUT}/${stem}.lisp.out\n  btil: ${OUT}/${stem}.btil.out")
    endif()
endforeach()

message(STATUS "PASS: ctil_lower matched ctil --emit bit-for-bit on all files")
