# SPDX-License-Identifier: GPL-3.0-or-later
# async_pso.c: shared off-thread cold PSO compilation worker (tools/ctil/resolute/common/async_pso.h)
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
if(WIN32)
    set(THREAD_LIBS)
else()
    set(THREAD_LIBS -lpthread)
endif()
execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror -I${RT}/common
        ${T}/async_pso.c ${THREAD_LIBS} -o ${OUT}/async_pso
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "async_pso.c: ${err}")
endif()
execute_process(COMMAND ${OUT}/async_pso OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "async_pso ok\n")
    message(FATAL_ERROR "async_pso (${rc}): ${out} ${err}")
endif()
