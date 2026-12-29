# SPDX-License-Identifier: GPL-3.0-or-later
# pbuf_pool.c: host-neutral persistent GPU buffer pool & 4 KiB dirty-run coalescer (tools/ctil/resolute/common/pbuf_pool.h)
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror -I${RT}/common
        ${T}/pbuf_pool.c -o ${OUT}/pbuf_pool
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "pbuf_pool.c: ${err}")
endif()
execute_process(COMMAND ${OUT}/pbuf_pool OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "pbuf_pool ok\n")
    message(FATAL_ERROR "pbuf_pool (${rc}): ${out} ${err}")
endif()
