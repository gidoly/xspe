# SPDX-License-Identifier: GPL-3.0-or-later
# kitcc_win98_twin.cmake - verify cmake/kitcc.cmake rejects xcc on Linux Win98 cross-builds
# (XSPE_PLATFORM=win32 with WIN32=0) and strips cbcaot_lib from the cc kit_twin.
cmake_minimum_required(VERSION 3.28)
include(${SRC}/cmake/kitcc.cmake)
set(fails 0)

macro(want what got expect)
    if(NOT "${got}" STREQUAL "${expect}")
        message(SEND_ERROR "${what}: \"${got}\", not \"${expect}\"")
        math(EXPR fails "${fails} + 1")
    endif()
endmacro()

# 1. xspe_kit_cc_aot: Linux Win98 cross-builds (WIN32=0, XSPE_PLATFORM=win32) must be OFF
xspe_kit_cc_aot(aot_lin_w98_x64 x86_64 win32 0)
want("linux-x64 win32 cross aot" "${aot_lin_w98_x64}" OFF)

xspe_kit_cc_aot(aot_lin_w98_a64 aarch64 win32 0)
want("linux-a64 win32 cross aot" "${aot_lin_w98_a64}" OFF)

# Native Windows (WIN32=1) stays ON for x86-64/ARM64 (both unix default and win32), OFF for riscv64/dos
xspe_kit_cc_aot(aot_win_x64_unix AMD64 unix 1)
want("win-x64 unix aot" "${aot_win_x64_unix}" ON)

xspe_kit_cc_aot(aot_win_x64_w32 AMD64 win32 1)
want("win-x64 win32 aot" "${aot_win_x64_w32}" ON)

xspe_kit_cc_aot(aot_win_a64_w32 ARM64 win32 1)
want("win-a64 win32 aot" "${aot_win_a64_w32}" ON)

xspe_kit_cc_aot(aot_win_rv64 riscv64 win32 1)
want("win-rv64 win32 aot" "${aot_win_rv64}" OFF)

xspe_kit_cc_aot(aot_win_dos AMD64 dos 1)
want("win-x64 dos cross aot" "${aot_win_dos}" OFF)

# Native Unix (WIN32=0, XSPE_PLATFORM=unix) stays ON for x86-64, aarch64, riscv64
xspe_kit_cc_aot(aot_lin_x64 x86_64 unix 0)
want("linux-x64 unix aot" "${aot_lin_x64}" ON)

xspe_kit_cc_aot(aot_lin_rv64 riscv64 unix 0)
want("linux-rv64 unix aot" "${aot_lin_rv64}" ON)

# 2. Script-mode xspe_cc_check: reject XSPE_KIT_CC=xcc on Linux Win98 cross-build even without KIT_HOST
execute_process(
    COMMAND ${CMAKE_COMMAND} -DXSPE_KIT_CC=xcc -DXSPE_BUILD_XCC=ON -DPROCESSOR=x86_64
        -DXSPE_PLATFORM=win32 -DFOR_WIN32=0 -DCOMPILER=/usr/bin/cc
        -P ${SRC}/cmake/kitcc.cmake
    RESULT_VARIABLE rc_nohost ERROR_VARIABLE err_nohost OUTPUT_QUIET)
if(rc_nohost EQUAL 0)
    message(SEND_ERROR "linux win98 cross without KIT_HOST: xcc was accepted, expected refusal")
    math(EXPR fails "${fails} + 1")
endif()
string(REGEX REPLACE "[ \t\r\n]+" " " err_nohost_flat "${err_nohost}")
if(NOT err_nohost_flat MATCHES "XSPE_PLATFORM=win32" OR NOT err_nohost_flat MATCHES "-DXSPE_KIT_CC=cc")
    message(SEND_ERROR "linux win98 cross without KIT_HOST: unexpected error: ${err_nohost}")
    math(EXPR fails "${fails} + 1")
endif()

execute_process(
    COMMAND ${CMAKE_COMMAND} -DXSPE_KIT_CC=xcc -DXSPE_BUILD_XCC=ON -DPROCESSOR=x86_64
        -DXSPE_PLATFORM=win32 -DFOR_WIN32=0 -DKIT_HOST=i386 -DCOMPILER=/usr/bin/cc
        -P ${SRC}/cmake/kitcc.cmake
    RESULT_VARIABLE rc_i386 ERROR_VARIABLE err_i386 OUTPUT_QUIET)
if(rc_i386 EQUAL 0)
    message(SEND_ERROR "linux win98 cross with KIT_HOST=i386: xcc was accepted, expected refusal")
    math(EXPR fails "${fails} + 1")
endif()
string(REGEX REPLACE "[ \t\r\n]+" " " err_i386_flat "${err_i386}")
if(NOT err_i386_flat MATCHES "-DXSPE_KIT_CC=cc")
    message(SEND_ERROR "linux win98 cross with KIT_HOST=i386: missing -DXSPE_KIT_CC=cc hint: ${err_i386}")
    math(EXPR fails "${fails} + 1")
endif()

execute_process(
    COMMAND ${CMAKE_COMMAND} -DXSPE_KIT_CC=cc -DXSPE_BUILD_XCC=ON -DPROCESSOR=x86_64
        -DXSPE_PLATFORM=win32 -DFOR_WIN32=0 -DKIT_HOST=i386 -DCOMPILER=/usr/bin/cc
        -P ${SRC}/cmake/kitcc.cmake
    RESULT_VARIABLE rc_cc ERROR_VARIABLE err_cc OUTPUT_QUIET)
want("linux win98 cross with XSPE_KIT_CC=cc rc" "${rc_cc}" 0)

# 3. xspe_kit_twin_link_libs: strip cbcaot_lib from cc kit_twin, preserve non-AOT libs and xcc twin
xspe_kit_twin_link_libs(libs_cc_mixed cc "cbcaot_lib;ws2_32;winmm" cbcaot_lib)
want("cc twin strips cbcaot_lib from mixed list" "${libs_cc_mixed}" "ws2_32;winmm")

xspe_kit_twin_link_libs(libs_cc_only cc "cbcaot_lib" cbcaot_lib)
want("cc twin strips sole cbcaot_lib to empty" "${libs_cc_only}" "")

xspe_kit_twin_link_libs(libs_cc_no_argn cc "cbcaot_lib;m")
want("cc twin strips cbcaot_lib even without AOT_LIBS arg" "${libs_cc_no_argn}" "m")

xspe_kit_twin_link_libs(libs_cc_clean cc "ws2_32;winmm" cbcaot_lib)
want("cc twin keeps non-aot libs" "${libs_cc_clean}" "ws2_32;winmm")

xspe_kit_twin_link_libs(libs_xcc xcc "ws2_32;winmm" cbcaot_lib)
want("xcc twin preserves libs" "${libs_xcc}" "ws2_32;winmm")

if(fails GREATER 0)
    message(FATAL_ERROR "cmake_kitcc_win98_twin: ${fails} failure(s)")
endif()
