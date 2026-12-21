# SPDX-License-Identifier: GPL-3.0-or-later
# BC4..BC7 cross-check against ScarletNX's tests/support/bcn.c (core_bcn_scarletnx).
# cmake "-DCC=compiler;flags" -DSRC=bcref.c -DSCARLETNX=<checkout> -DOUT=<dir> -DGOLDEN=... -P bcref.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CC} -std=c2x -O1 -I${SCARLETNX}/src -I${SCARLETNX}/tests/support
    -o ${OUT}/bcref ${SRC} ${SCARLETNX}/tests/support/bcn.c
    RESULT_VARIABLE rc ERROR_VARIABLE err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "bcref.c does not build on ${SCARLETNX}: ${err}")
endif()
execute_process(COMMAND ${OUT}/bcref OUTPUT_FILE ${OUT}/bcref.out RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "bcref failed: ${rc}")
endif()
file(READ ${GOLDEN} golden_text)
string(REGEX REPLACE "\r\n" "\n" golden_text "${golden_text}")
string(REGEX REPLACE "--- e5b9g9r9 ---.*$" "" golden_bcn "${golden_text}")
file(WRITE ${OUT}/golden_bcn.out "${golden_bcn}")
execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files ${OUT}/bcref.out ${OUT}/golden_bcn.out RESULT_VARIABLE d)
if(NOT d EQUAL 0)
    message(FATAL_ERROR "ScarletNX bcn.c differs from ${GOLDEN}: compare ${OUT}/bcref.out ${OUT}/golden_bcn.out")
endif()
message("PASS: lib/texfmt/bc.lisp matches ScarletNX tests/support/bcn.c across BC4, BC5, BC6H and BC7")
