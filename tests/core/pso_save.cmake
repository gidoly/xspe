# SPDX-License-Identifier: GPL-3.0-or-later
# Compiles and runs tests/core/pso_save.c (both threaded and CTIL_ONE_THREAD)
# against tools/ctil/resolute/common/pso_save.h.
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
if(WIN32)
    set(host_exe ".exe")
    set(thr_flags "")
else()
    set(host_exe "")
    set(thr_flags "-pthread")
endif()

if(CC MATCHES "(clang-)?cl(\\.exe)?$")
    execute_process(COMMAND ${CC} /nologo /O2 /W4 /WX
            /I${RT}/common ${TESTS}/core/pso_save.c
            /Fe:${OUT}/pso_save${host_exe}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
else()
    execute_process(COMMAND ${CC} -std=c99 -O2 -Wall -Wextra -Werror ${thr_flags}
            -I${RT}/common ${TESTS}/core/pso_save.c
            -o ${OUT}/pso_save${host_exe}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
endif()
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling pso_save.c failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${OUT}/pso_save${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "pso_save ok\n")
    message(FATAL_ERROR "pso_save failed (${rc}): ${out} ${err}")
endif()

if(CC MATCHES "(clang-)?cl(\\.exe)?$")
    execute_process(COMMAND ${CC} /nologo /O2 /W4 /WX /DCTIL_ONE_THREAD
            /I${RT}/common ${TESTS}/core/pso_save.c
            /Fe:${OUT}/pso_save_1t${host_exe}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
else()
    execute_process(COMMAND ${CC} -std=c99 -O2 -Wall -Wextra -Werror -DCTIL_ONE_THREAD
            -I${RT}/common ${TESTS}/core/pso_save.c
            -o ${OUT}/pso_save_1t${host_exe}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
endif()
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling pso_save.c (-DCTIL_ONE_THREAD) failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${OUT}/pso_save_1t${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "pso_save ok\n")
    message(FATAL_ERROR "pso_save (-DCTIL_ONE_THREAD) failed (${rc}): ${out} ${err}")
endif()
