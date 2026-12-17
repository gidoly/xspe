# SPDX-License-Identifier: GPL-3.0-or-later
# The 3D registers' defaults against ScarletNX's: reset_3d is taken from a ScarletNX checkout's src/nx/gpu/gpu.c,
# built into rsref.c with the C compiler, and its output compared with GOLDEN.
# cmake "-DCC=compiler;flags" -DSRC=rsref.c -DSCARLETNX=<checkout> -DOUT=<dir> -DGOLDEN=... -P rsref.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
# the function from its first line to the first line that is "}" alone
file(READ ${SCARLETNX}/src/nx/gpu/gpu.c src)
string(FIND "${src}" "static void reset_3d(u32* r) {" at)
if(at LESS 0)
    message(FATAL_ERROR "${SCARLETNX}/src/nx/gpu/gpu.c has no reset_3d")
endif()
string(SUBSTRING "${src}" ${at} -1 body)
string(FIND "${body}" "\n}\n" end)
math(EXPR end "${end} + 3")
string(SUBSTRING "${body}" 0 ${end} body)
file(WRITE ${OUT}/reset_3d.inc "${body}")
execute_process(COMMAND ${CC} -std=c23 -I${SCARLETNX}/src -I${OUT} -o ${OUT}/rsref ${SRC} RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "rsref.c does not build on ${SCARLETNX}")
endif()
execute_process(COMMAND ${OUT}/rsref OUTPUT_FILE ${OUT}/rsref.out RESULT_VARIABLE rc)
execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files ${OUT}/rsref.out ${GOLDEN} RESULT_VARIABLE d)
if(NOT rc EQUAL 0 OR NOT d EQUAL 0)
    message(FATAL_ERROR "ScarletNX's reset_3d changed: diff ${OUT}/rsref.out ${GOLDEN}")
endif()
message("PASS: ScarletNX's reset_3d gives the words of maxwell_reset_scarletnx.out")
