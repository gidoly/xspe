# SPDX-License-Identifier: GPL-3.0-or-later
# async_wmem_watch.c: off-thread coalesced wmem write-watch re-arm worker (common/async_wmem_watch.h)
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
if(WIN32)
    set(THREAD_LIBS)
else()
    set(THREAD_LIBS -lpthread)
endif()

execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror -I${RT}/common
        ${T}/async_wmem_watch.c ${THREAD_LIBS} -o ${OUT}/async_wmem_watch
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "async_wmem_watch.c (threaded): ${err}")
endif()
execute_process(COMMAND ${OUT}/async_wmem_watch OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "async_wmem_watch ok\n")
    message(FATAL_ERROR "async_wmem_watch (${rc}): ${out} ${err}")
endif()

execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror -DCTIL_ONE_THREAD -I${RT}/common
        ${T}/async_wmem_watch.c -o ${OUT}/async_wmem_watch_one_thread
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "async_wmem_watch.c (CTIL_ONE_THREAD): ${err}")
endif()
execute_process(COMMAND ${OUT}/async_wmem_watch_one_thread OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "async_wmem_watch_one_thread ok\n")
    message(FATAL_ERROR "async_wmem_watch_one_thread (${rc}): ${out} ${err}")
endif()
