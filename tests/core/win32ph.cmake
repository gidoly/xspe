# SPDX-License-Identifier: GPL-3.0-or-later
# Compiles tests/core/win32ph.c against the win32 resolute with hardware placeholders (no
# CTIL_FORCE_SOFT_ALIAS) and verifies tail/gap placeholder splitting on commit and alias.
include(${TESTS}/prefix.cmake)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror
        ${cc_prefix} ${host_inc}
        ${TESTS}/core/win32ph.c ${host_src} ${host_libs}
        -o ${OUT}/win32ph${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling win32ph.c failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${OUT}/win32ph${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "win32ph ok\n")
    message(FATAL_ERROR "win32ph failed (${rc}): ${out} ${err}")
endif()
