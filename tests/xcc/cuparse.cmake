# SPDX-License-Identifier: GPL-3.0-or-later
# cuparse.c's refusals, a run each (the parser stops at its first): every one ends with a status other than 0,
# and what they say is compared with the golden file
# cmake -DXCC=... -DSRC=tests/xcc -DEXPECTED=f.out -P cuparse.cmake
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../goldcmp.cmake)
set(all "")
foreach(k RANGE 10)
    execute_process(COMMAND ${XCC} -DCASE=${k} --tree cuparse.c WORKING_DIRECTORY ${SRC}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    if(rc EQUAL 0)
        message(FATAL_ERROR "case ${k} of cuparse.c was accepted")
    endif()
    string(APPEND all "case ${k}: ${err}")
endforeach()
golden_check("${all}" "${EXPECTED}")
