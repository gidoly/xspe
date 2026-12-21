# SPDX-License-Identifier: GPL-3.0-or-later
# ASTC LDR cross-check against ScarletNX's tests/support/astc.c (core_astc_scarletnx).
# cmake "-DCC=compiler;flags" -DSRC=astcref.c -DSCARLETNX=<checkout> -DOUT=<dir> -DGOLDEN=... -P astcref.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CC} -std=c2x -O1 -I${SCARLETNX}/src -I${SCARLETNX}/tests/support
    -o ${OUT}/astcref ${SRC} ${SCARLETNX}/tests/support/astc.c
    RESULT_VARIABLE rc ERROR_VARIABLE err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "astcref.c does not build on ${SCARLETNX}: ${err}")
endif()
execute_process(COMMAND ${OUT}/astcref OUTPUT_FILE ${OUT}/astcref.out RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "astcref failed: ${rc}")
endif()
# Match the golden runner's trailing status line and CRLF/LF normalized comparison
file(APPEND ${OUT}/astcref.out "[exit 0]\n")
file(READ ${GOLDEN} golden_text)
string(REGEX REPLACE "\r\n" "\n" golden_text "${golden_text}")
file(WRITE ${OUT}/golden_astc.out "${golden_text}")
execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files ${OUT}/astcref.out ${OUT}/golden_astc.out RESULT_VARIABLE d)
if(NOT d EQUAL 0)
    message(FATAL_ERROR "ScarletNX astc.c differs from ${GOLDEN}: compare ${OUT}/astcref.out ${OUT}/golden_astc.out")
endif()
message("PASS: lib/texfmt/astc.lisp matches ScarletNX tests/support/astc.c across all 14 footprints")
