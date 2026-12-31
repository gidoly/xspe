# SPDX-License-Identifier: GPL-3.0-or-later
# async_rec.c: shared off-thread command recording ring (tools/ctil/resolute/common/async_rec.h)
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
if(WIN32)
    set(THREAD_LIBS)
else()
    set(THREAD_LIBS -lpthread)
endif()
execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror -I${RT}/common
        ${T}/async_rec.c ${THREAD_LIBS} -o ${OUT}/async_rec
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "async_rec.c: ${err}")
endif()
execute_process(COMMAND ${OUT}/async_rec OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "async_rec ok\n")
    message(FATAL_ERROR "async_rec (${rc}): ${out} ${err}")
endif()
execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror -DCTIL_ONE_THREAD -I${RT}/common
        ${T}/async_rec.c -o ${OUT}/async_rec_single
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "async_rec.c (CTIL_ONE_THREAD): ${err}")
endif()
execute_process(COMMAND ${OUT}/async_rec_single OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "async_rec ok\n")
    message(FATAL_ERROR "async_rec_single (${rc}): ${out} ${err}")
endif()
