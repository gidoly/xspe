# SPDX-License-Identifier: GPL-3.0-or-later
# Lower bench.lisp, compile it, run it: print its times, fail on "DIFFER".
# cmake -DCTIL=... -DCC=... -DRT=<resolute dir> -DOUT=<dir> -DINPUT="a;b" -P bench.cmake
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CTIL} --emit ${OUT}/rec_bench.c ${ctil_prefix} ${INPUT} ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed: ${err}")
endif()
execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror -Wno-unused-variable -Wno-unused-label
        -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable ${cc_prefix}
        ${host_inc} ${OUT}/rec_bench.c ${host_src} ${host_libs} -o ${OUT}/rec_bench${host_exe}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling the generated C failed: ${err}")
endif()
execute_process(COMMAND ${OUT}/rec_bench${host_exe} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
message("${out}")
if(NOT rc EQUAL 0 OR out MATCHES "DIFFER")
    message(FATAL_ERROR "the benchmark failed (${rc}): ${err}")
endif()
