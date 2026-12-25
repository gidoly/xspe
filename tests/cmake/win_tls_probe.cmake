# SPDX-License-Identifier: GPL-3.0-or-later
# cmake -DROOT=<source> -DBIN=<dir> [-DCC=<compiler>] -P win_tls_probe.cmake:
# Verify cmake/tlsprobe.cmake:
#   1. Cross-compile with GNU/MinGW returns FALSE conservatively (no try_run).
#   2. Cross-compile with non-GNU (Clang) returns TRUE.
#   3. Native 2-TU probe project configures cleanly and runs the 2-TU probe.
#      On non-Windows or Clang, the probe must pass (TLS_PROBE_OK=TRUE).
cmake_minimum_required(VERSION 3.28)

function(expect what)
    if(NOT (${ARGN}))
        message(FATAL_ERROR "${what}: failed")
    endif()
    message(STATUS "ok: ${what}")
endfunction()

include("${ROOT}/cmake/tlsprobe.cmake")

# 1. Cross-compiling with GNU/MinGW must conservatively enable CTIL_TLS_BY_CALL=1
set(CMAKE_CROSSCOMPILING TRUE)
set(CMAKE_C_COMPILER_ID "GNU")
xspe_check_win_extern_tls(ok_cross_gnu reason_cross_gnu)
string(FIND "${reason_cross_gnu}" "CTIL_TLS_BY_CALL=1" has_tls_by_call)
expect("cross GNU returns FALSE with CTIL_TLS_BY_CALL=1 reason"
    NOT ok_cross_gnu AND has_tls_by_call GREATER -1)

# 2. Cross-compiling with Clang does not hit the MinGW GCC bug
set(CMAKE_C_COMPILER_ID "Clang")
xspe_check_win_extern_tls(ok_cross_clang reason_cross_clang)
expect("cross Clang returns TRUE with empty reason"
    ok_cross_clang AND NOT reason_cross_clang)

unset(CMAKE_CROSSCOMPILING)
unset(CMAKE_C_COMPILER_ID)

# 3. Probe must not check compiler version numbers
file(READ "${ROOT}/cmake/tlsprobe.cmake" probe_src)
string(FIND "${probe_src}" "CMAKE_C_COMPILER_VERSION" has_ver)
expect("tlsprobe.cmake does not check CMAKE_C_COMPILER_VERSION" has_ver EQUAL -1)

# 4. Run the real 2-TU try_run probe in a tiny project
if(DEFINED BIN)
    file(REMOVE_RECURSE "${BIN}/native")
    set(cfg_args -S "${ROOT}/tests/cmake/win_tls_probe" -B "${BIN}/native" "-DROOT=${ROOT}")
    if(DEFINED CC AND NOT CC STREQUAL "")
        list(APPEND cfg_args "-DCMAKE_C_COMPILER=${CC}")
    endif()
    execute_process(COMMAND ${CMAKE_COMMAND} ${cfg_args}
                    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "configuring native TLS probe failed (rc=${rc}):\n${out}\n${err}")
    endif()
    string(REGEX MATCH "TLS_PROBE_OK=([A-Z]+)" _m_ok "${out}")
    set(probe_ok "${CMAKE_MATCH_1}")
    string(REGEX MATCH "TLS_PROBE_CC_ID=([^\r\n]+)" _m_id "${out}")
    set(probe_id "${CMAKE_MATCH_1}")
    expect("native probe reported TLS_PROBE_OK"
        probe_ok STREQUAL "TRUE" OR probe_ok STREQUAL "FALSE")
    if(NOT WIN32 OR probe_id MATCHES "Clang")
        expect("native probe passes on non-Windows or Clang (got ${probe_ok}, id=${probe_id})"
            probe_ok STREQUAL "TRUE")
    endif()
endif()
