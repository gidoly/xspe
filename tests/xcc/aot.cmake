# SPDX-License-Identifier: GPL-3.0-or-later
# A tests/xcc program ahead of time: the image xcc --native --exe made, translated by cbcaot to an object,
# linked with the runtime (tools/cbcaot) by the build's C compiler, run; what it prints (stdout, then
# stderr) compared with the golden file its lowered run is checked against; then the same as the executable that
# cbcaot --exec writes. A status other than 0 fails.
# cmake -DCBCAOT=... -DRT=libcbcaot_rt.a -DCC=... -DIMAGE=f.exe -DOUT=base -DEXPECTED=f.out -P aot.cmake
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../goldcmp.cmake)
if(WIN32)
    set(cbcaot_fmt --format=coff)
    set(aot_link_libs -lws2_32 -lwinmm)
    set(aot_exec_out "${OUT}.exe")
else()
    set(cbcaot_fmt)
    set(aot_link_libs -lm -pthread)
    set(aot_exec_out "${OUT}.elf")
endif()
execute_process(COMMAND ${CBCAOT} ${cbcaot_fmt} ${IMAGE} OUTPUT_FILE ${OUT}.o ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot ended with ${rc} on ${IMAGE}:\n${err}")
endif()
execute_process(COMMAND ${CC} ${OUT}.o ${RT} ${aot_link_libs} -o ${OUT}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "linking ${OUT}.o with the runtime failed (${rc}):\n${out}${err}")
endif()
execute_process(COMMAND ${OUT} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "${OUT} ended with ${rc}:\n${out}${err}")
endif()
golden_check("${out}${err}" "${EXPECTED}")
# the same image as an executable that cbcaot writes itself (L1: cbcaot --exec, src/rec/elfexe.lisp / peexe.lisp), with no
# linker and no C compiler on the PATH: the same output
execute_process(COMMAND ${CMAKE_COMMAND} -E env PATH=/nonexistent ${CBCAOT} ${cbcaot_fmt} --exec ${aot_exec_out} ${IMAGE}
    ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
# EXEC_REFUSED: the host functions that the runtime lacks, each refused by name, and no executable
if(EXEC_REFUSED)
    foreach(f ${EXEC_REFUSED})
        string(FIND "${err}" "the program calls ${f}, which neither" at)
        if(rc EQUAL 0 OR at EQUAL -1)
            message(FATAL_ERROR "cbcaot --exec on ${IMAGE} did not refuse the host function ${f} (${rc}):\n${err}")
        endif()
    endforeach()
    return()
endif()
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot --exec ended with ${rc} on ${IMAGE}:\n${err}")
endif()
file(CHMOD ${aot_exec_out} PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
execute_process(COMMAND ${aot_exec_out} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "${OUT}.elf ended with ${rc}:\n${out}${err}")
endif()
golden_check("${out}${err}" "${EXPECTED}")
