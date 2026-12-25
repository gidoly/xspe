# SPDX-License-Identifier: GPL-3.0-or-later
# run.cmake: each program of tests/xcc/rust/run built by `xcc -o` and run; its status and output are the
# golden's, which rustc's `-C overflow-checks=on -C panic=abort` programs give too (134 where a shell shows
# 134 for theirs, SIGABRT). A refused program's line is xcc's.
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
set(said "")
foreach(name loop basics addover subunder mulover divzero remmin negmin shiftamt index forloop generic borrowed)
    execute_process(COMMAND ${XCC} -o ${OUT}/${name} ${SRC}/${name}.rs RESULT_VARIABLE built
        OUTPUT_VARIABLE msg ERROR_VARIABLE msg)
    if(built STREQUAL "0")
        execute_process(COMMAND ${OUT}/${name} RESULT_VARIABLE status OUTPUT_VARIABLE out TIMEOUT 60)
        string(APPEND said "${name}: status ${status}\n${out}")
    else()
        string(APPEND said "${name}: xcc ${built}\n${msg}")
    endif()
endforeach()
file(WRITE ${OUT}/said "${said}")
execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files ${OUT}/said ${GOLDEN} RESULT_VARIABLE differs)
if(differs)
    if(ACCEPT)
        file(WRITE ${GOLDEN} "${said}")
    else()
        message(FATAL_ERROR "xcc_rust_run: ${OUT}/said differs from ${GOLDEN}")
    endif()
endif()
