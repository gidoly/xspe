# SPDX-License-Identifier: GPL-3.0-or-later
# The block linear detile shader against ScarletNX's: dtref.cpp runs ScarletNX's blocklinear.glsl on the CPU (its
# tests/glsl/glsl.hpp) over mxdetile.lisp's surfaces. Its lines must be GOLDEN's (present_mxdetile.out, the device's)
# without their "differ N" (the device's count against the CPU walk of mx-bl-offset).
# cmake -DCXX=compiler -DSRC=dtref.cpp -DSCARLETNX=<checkout> -DOUT=<dir> -DGOLDEN=... -P dtref.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CXX} -std=c++20 -O1 -I${SCARLETNX}/src -I${SCARLETNX}/tests/glsl -o ${OUT}/dtref ${SRC}
    RESULT_VARIABLE rc ERROR_VARIABLE err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "dtref.cpp does not build on ${SCARLETNX}: ${err}")
endif()
execute_process(COMMAND ${OUT}/dtref OUTPUT_FILE ${OUT}/dtref.out RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "dtref failed")
endif()
file(READ ${GOLDEN} want)
string(REGEX REPLACE " differ [0-9]+" "" want "${want}")
file(WRITE ${OUT}/want.out "${want}")
execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files ${OUT}/dtref.out ${OUT}/want.out RESULT_VARIABLE d)
if(NOT d EQUAL 0)
    message(FATAL_ERROR "ScarletNX's rows differ: diff ${OUT}/dtref.out ${OUT}/want.out")
endif()
message("PASS: ScarletNX's blocklinear.glsl gives the rows of present_mxdetile.out")
