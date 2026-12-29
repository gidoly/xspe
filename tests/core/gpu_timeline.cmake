# SPDX-License-Identifier: GPL-3.0-or-later
# Compiles and runs tests/core/gpu_timeline.c against tools/ctil/resolute/common/gpu_timeline.h.
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
if(WIN32)
    set(host_exe ".exe")
else()
    set(host_exe "")
endif()
if(CC MATCHES "cl(\\.exe)?$" AND NOT CC MATCHES "clang")
    execute_process(COMMAND ${CC} /nologo /O2 /W4 /WX
            /I${RT}/common ${TESTS}/core/gpu_timeline.c
            /Fe:${OUT}/gpu_timeline${host_exe}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
else()
    execute_process(COMMAND ${CC} -std=c99 -O2 -Wall -Wextra -Werror
            -I${RT}/common ${TESTS}/core/gpu_timeline.c
            -o ${OUT}/gpu_timeline${host_exe}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
endif()
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling gpu_timeline.c failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${OUT}/gpu_timeline${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "gpu_timeline ok\n")
    message(FATAL_ERROR "gpu_timeline failed (${rc}): ${out} ${err}")
endif()
