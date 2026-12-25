# SPDX-License-Identifier: GPL-3.0-or-later
# Smoke test for the Win32 kit with virtual DLLs:
#   1. wsmoke.exe: resolves API-set import (api-ms-win-crt-string-l1-1-0.dll!strlen),
#      writes "hello win32\n" via kernel32!GetStdHandle + WriteFile, exits 42.
#   2. wfault.exe: triggers an unhandled #PF (fault 15) and must exit non-zero.
# cmake -DCC=... -DKIT=... -DSRC=<tests/os/win32> -DOUT=... -P smoke.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CC} -std=c99 -O1 -o ${OUT}/mkwin32 ${SRC}/mkwin32.c RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "${SRC}/mkwin32.c does not build")
endif()
execute_process(COMMAND ${OUT}/mkwin32 ${OUT} RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "mkwin32 failed")
endif()
execute_process(COMMAND ${KIT} --no-gpu --deterministic --headless ${OUT}/wsmoke.exe
    OUTPUT_FILE ${OUT}/wsmoke.log ERROR_FILE ${OUT}/wsmoke.err RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 42)
    message(FATAL_ERROR "wsmoke.exe exited with ${rc}, not 42: ${OUT}/wsmoke.log")
endif()
file(READ ${OUT}/wsmoke.log log)
string(FIND "${log}" "hello win32" at)
if(at LESS 0)
    message(FATAL_ERROR "wsmoke.exe: no \"hello win32\" in ${OUT}/wsmoke.log")
endif()
execute_process(COMMAND ${KIT} --no-gpu --deterministic --headless ${OUT}/wfault.exe
    OUTPUT_FILE ${OUT}/wfault.log ERROR_FILE ${OUT}/wfault.err RESULT_VARIABLE rc TIMEOUT 60)
if(rc EQUAL 0)
    message(FATAL_ERROR "wfault.exe exited with 0 on an unhandled fault: ${OUT}/wfault.log")
endif()
file(READ ${OUT}/wfault.log flog)
string(FIND "${flog}" "fault 15" fat)
if(fat LESS 0)
    message(FATAL_ERROR "wfault.exe: no \"fault 15\" in ${OUT}/wfault.log")
endif()
