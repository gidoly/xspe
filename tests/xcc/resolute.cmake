# SPDX-License-Identifier: GPL-3.0-or-later
# The unix resolute's header built by xcc, as a kit's C is: resolute.c by xcc --native --exe with the
# resolute's headers and the kit's prefix, translated by cbcaot, linked with the runtime's library and the
# resolute (unix.c), whose main calls the image's; what it prints compared with EXPECTED.
# cmake -DXCC=... -DCBCAOT=... -DLIB=libcbcaot_lib.a -DRESOLUTE=libxcc_aot_resolute.a -DCC=... -DSRC=<tests/xcc>
#       -DRT=<tools/ctil/resolute> -DGEN=<generated headers> -DPREFIX=kit -DENV=KIT_ -DOUT=base -DEXPECTED=f.out
#       -P resolute.cmake
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../goldcmp.cmake)
execute_process(COMMAND ${XCC} --native --exe ${OUT}.exe -D CTIL_PREFIX=${PREFIX} "-DCTIL_ENV_PREFIX=\"${ENV}\""
        -I ${RT}/common -I ${RT}/unix -I ${GEN} ${SRC}/resolute.c
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc --native --exe resolute.c ended with ${rc}:\n${err}")
endif()
set(cbcaot_fmt)
if(WIN32)
    set(cbcaot_fmt --format=coff)
endif()
execute_process(COMMAND ${CBCAOT} ${cbcaot_fmt} ${OUT}.exe OUTPUT_FILE ${OUT}.o ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot ended with ${rc}:\n${err}")
endif()
if(WIN32)
    set(res_link_libs -lws2_32 -lwinmm)
else()
    set(res_link_libs -lm -pthread)
endif()
execute_process(COMMAND ${CC} ${OUT}.o ${LIB} ${RESOLUTE} ${res_link_libs} -o ${OUT}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "linking the resolute with ${OUT}.o failed (${rc}):\n${out}${err}")
endif()
execute_process(COMMAND ${OUT} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "${OUT} ended with ${rc}:\n${out}${err}")
endif()
golden_check("${out}${err}" "${EXPECTED}")
