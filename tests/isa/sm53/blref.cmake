# SPDX-License-Identifier: GPL-3.0-or-later
# The block linear offsets against ScarletNX's: blref.c, built with the C compiler on a ScarletNX checkout (its
# src/nx/gpu/texture/blocklinear.h), prints the lines of GOLDEN (maxwell_blocklinear's output, from
# src/dev/gpu/nvgpu/gob.lisp), line for line.
# cmake "-DCC=compiler;flags" -DSRC=blref.c -DSCARLETNX=<checkout> -DOUT=<dir> -DGOLDEN=... -P blref.cmake
cmake_minimum_required(VERSION 3.28)
if(NOT DEFINED GOB_NATIVE)
    set(GOB_NATIVE 0)
endif()
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CC} -std=c99 -DGOB_NATIVE=${GOB_NATIVE} -I${SCARLETNX}/src -o ${OUT}/blref ${SRC} RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "blref.c does not build on ${SCARLETNX}")
endif()
execute_process(COMMAND ${OUT}/blref OUTPUT_FILE ${OUT}/blref.out RESULT_VARIABLE rc)
# the golden runner's last line, which ctil --eval's exit status gives
file(APPEND ${OUT}/blref.out "[exit 0]\n")
execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files ${OUT}/blref.out ${GOLDEN} RESULT_VARIABLE d)
if(NOT rc EQUAL 0 OR NOT d EQUAL 0)
    message(FATAL_ERROR "ScarletNX's block linear offsets differ: diff ${OUT}/blref.out ${GOLDEN}")
endif()
message("PASS: the block linear offsets and sizes of ScarletNX, the same in gob.lisp")
