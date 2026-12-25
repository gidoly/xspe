# SPDX-License-Identifier: GPL-3.0-or-later
# mangle.cmake: cxxcheck --mangle=<abi> on mangle.cpp plus --mangle-selftest, compared against golden.
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../../goldcmp.cmake)
set(all "")
foreach(abi itanium msvc msvc32 borland)
    execute_process(COMMAND ${CXXCHECK} --mangle=${abi} ${CMAKE_CURRENT_LIST_DIR}/mangle.cpp
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    string(APPEND all "== ${abi}\n${out}${err}[exit ${rc}]\n")
endforeach()
execute_process(COMMAND ${CXXCHECK} --mangle-selftest
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
string(APPEND all "== selftest\n${out}${err}[exit ${rc}]\n")
golden_check("${all}" "${EXPECTED}")
