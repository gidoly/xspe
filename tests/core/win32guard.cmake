# SPDX-License-Identifier: GPL-3.0-or-later
# Compiles tests/core/win32guard.c against the win32 resolute and verifies #4291:
# host_wmem_guard wmem_size bound, per-page rollback granularity, and VEH concurrent-open retry.
cmake_minimum_required(VERSION 3.28)
include(${TESTS}/prefix.cmake)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror
        ${cc_prefix} ${host_inc}
        ${TESTS}/core/win32guard.c ${host_src} ${host_libs}
        -o ${OUT}/win32guard${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling win32guard.c failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${OUT}/win32guard${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "win32guard ok\n")
    message(FATAL_ERROR "win32guard failed (${rc}): ${out} ${err}")
endif()
