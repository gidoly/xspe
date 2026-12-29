# SPDX-License-Identifier: GPL-3.0-or-later
# Streaming flat numeric static array initialisers (+ca-rawinit+) and AST fallback:
# verify host C compiler reference, xcc -c across targets, and cbc interpreter execution.
# cmake -DXCC=... -DCTIL=... -DCC=... -DCORE=... -DCBC=... -DSRC=... -DOUT=... -P rawinit.cmake
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
set(t ${SRC}/tests/xcc)
set(bad)

# 1. Host C compiler reference check
execute_process(COMMAND ${CC} -std=c23 -DRAWINIT_MAIN -O1 -w ${t}/rawinit.c -o ${OUT}/rawinit_cc
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 0)
    string(APPEND bad "host cc rawinit.c failed (${rc}):\n${o}${e}\n")
else()
    execute_process(COMMAND ${OUT}/rawinit_cc OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 30)
    if(NOT rc EQUAL 0)
        string(APPEND bad "host rawinit_cc returned ${rc}:\n${o}${e}\n")
    endif()
endif()

# 2. xcc -c on x86_64-sysv and aarch64-aapcs
foreach(tgt x86_64-sysv aarch64-aapcs)
    execute_process(COMMAND ${XCC} -t ${tgt} -c ${t}/rawinit.c -o ${OUT}/rawinit_${tgt}.o
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        string(APPEND bad "xcc -t ${tgt} -c rawinit.c failed (${rc}):\n${o}${e}\n")
    endif()
endforeach()

# 3. xcc --lisp + cbc interpreter execution
execute_process(COMMAND ${XCC} --lisp -o ${OUT}/rawinit.lisp ${t}/rawinit.c
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 0)
    string(APPEND bad "xcc --lisp rawinit.c failed (${rc}):\n${o}${e}\n")
else()
    execute_process(COMMAND ${CTIL} --eval ${ctil_cache_args} ${CORE} ${CBC} ${OUT}/rawinit.lisp ${t}/rawinit_run.lisp
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0 OR NOT o STREQUAL "rawinit-ok\n")
        string(APPEND bad "cbc eval of rawinit.c (${rc}) gave:\n${o}${e}\n")
    endif()
endif()

if(bad)
    message(FATAL_ERROR "${bad}")
endif()
