# SPDX-License-Identifier: GPL-3.0-or-later
# The kit of XSPE_MACHINE=cbc refuses an image with a host table (xcc --native
# --exe of hostcall_a.c: its three host functions and errno's __xcc_errno, which
# <errno.h> asks the host for with --native): it calls no host function, and
# says so with their number, before it runs anything.
# cmake -DKIT=... -DXCC=... -DSRC=<the source tree> -DOUT=dir -P kithost.cmake
cmake_minimum_required(VERSION 3.28)
set(lib)
foreach(f start.c stdio.c sys.c malloc.c ctype.c stdlib.c)
    list(APPEND lib ${SRC}/tools/xcc/libc/${f})
endforeach()
execute_process(COMMAND ${XCC} --native --exe ${OUT}/xcc_kithost.exe ${SRC}/tests/xcc/hostcall_a.c ${lib}
    RESULT_VARIABLE rc ERROR_VARIABLE e)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc --native --exe hostcall_a.c ended with ${rc}: ${e}")
endif()
execute_process(COMMAND ${KIT} --deterministic --log 0 ${OUT}/xcc_kithost.exe
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(rc EQUAL 0 OR NOT "${o}${e}" MATCHES "IMAGE calls 4 host functions: this machine calls none")
    message(FATAL_ERROR "the kit ran an image with a host table (${rc}):\n${o}${e}")
endif()
