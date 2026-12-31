# SPDX-License-Identifier: GPL-3.0-or-later
# async_retire.c: shared off-thread GPU resource retirement ring (tools/ctil/resolute/common/async_retire.h)
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
if(WIN32)
    set(THREAD_LIBS)
else()
    set(THREAD_LIBS -lpthread)
endif()
execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror -I${RT}/common
        ${T}/async_retire.c ${THREAD_LIBS} -o ${OUT}/async_retire
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "async_retire.c (threaded): ${err}")
endif()
execute_process(COMMAND ${OUT}/async_retire OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "async_retire ok\n")
    message(FATAL_ERROR "async_retire (${rc}): ${out} ${err}")
endif()
execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror -DCTIL_ONE_THREAD -I${RT}/common
        ${T}/async_retire.c -o ${OUT}/async_retire_onethread
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "async_retire.c (CTIL_ONE_THREAD): ${err}")
endif()
execute_process(COMMAND ${OUT}/async_retire_onethread OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "async_retire ok\n")
    message(FATAL_ERROR "async_retire_onethread (${rc}): ${out} ${err}")
endif()
