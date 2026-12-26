# SPDX-License-Identifier: GPL-3.0-or-later
# Compiles tests/core/win32clock.c against the win32 resolute and verifies calibrated
# invariant-RDTSC mono_ns() monotonicity, QPC tracking, and host_tsc_scale/offset.
cmake_minimum_required(VERSION 3.28)
include(${TESTS}/prefix.cmake)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror
        ${cc_prefix} ${host_inc}
        ${TESTS}/core/win32clock.c ${host_src} ${host_libs}
        -o ${OUT}/win32clock${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling win32clock.c failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${OUT}/win32clock${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "win32clock ok\n")
    message(FATAL_ERROR "win32clock failed (${rc}): ${out} ${err}")
endif()
