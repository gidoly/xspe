# SPDX-License-Identifier: GPL-3.0-or-later
# cases.cmake: cxxcheck on each case of the file CASES (in this directory), a case being the lines after a
# "//-- name" line. What it prints and its exit status against the golden file.
#   cmake -DCXXCHECK=<program> -DCASES=f.cpp -DWORK=<directory> -DEXPECTED=f.out [-DACCEPT=ON] -P cases.cmake
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../../goldcmp.cmake)
file(READ ${CMAKE_CURRENT_LIST_DIR}/${CASES} text)
# the characters that CMake reads in a list, out of the way while the file is split
string(ASCII 1 semi)
string(ASCII 2 open)
string(ASCII 3 close)
string(REPLACE ";" "${semi}" text "${text}")
string(REPLACE "[" "${open}" text "${text}")
string(REPLACE "]" "${close}" text "${text}")
string(REPLACE "\n//-- " ";" parts "${text}")
list(POP_FRONT parts)
file(MAKE_DIRECTORY ${WORK})
set(all "")
foreach(part IN LISTS parts)
    string(FIND "${part}" "\n" eol)
    string(SUBSTRING "${part}" 0 ${eol} name)
    math(EXPR from "${eol} + 1")
    string(SUBSTRING "${part}" ${from} -1 body)
    string(REPLACE "${semi}" ";" body "${body}")
    string(REPLACE "${open}" "[" body "${body}")
    string(REPLACE "${close}" "]" body "${body}")
    file(WRITE ${WORK}/${name}.cpp "${body}\n")
    execute_process(COMMAND ${CXXCHECK} ${name}.cpp WORKING_DIRECTORY ${WORK}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    string(APPEND all "== ${name}\n${out}${err}[exit ${rc}]\n")
endforeach()
golden_check("${all}" "${EXPECTED}")
