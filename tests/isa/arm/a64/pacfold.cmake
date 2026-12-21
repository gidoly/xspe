# SPDX-License-Identifier: GPL-3.0-or-later
# The PAC keys of an HLE system are folded (src/isa/a64/pauth.lisp): in mle and hle the build gives the keys and
# SCTLR_EL1's enable bits as constants, so the lowered C must hold them as literals and read none of them at run
# time. Lower INPUT (a build model with keys, the a78c model, tests/isa/a64/pacprog.lisp) with ctil --emit to OUT,
# then check that:
#   * APIAKeyHi_EL1 (#x84BE85CE9804E94B, the build model's) is a literal argument of a call of pac-add-key,
#     pac-auth-key or compute-pac, and in no other line (no global, no field, no data): the key folded
#   * no line of the C names a key or SCTLR register, or an enable bit: no state holds them
#   * APDBKey (EnDB clear) is in no line: a disabled key leaves no code
# cmake -DCTIL=... [-DPREFIX=...] -DINPUT="a;b" -DOUT=<file.c> -P pacfold.cmake
cmake_minimum_required(VERSION 3.28)
# ctil's options from the test (-DCTIL_OPTS=@<file>, tests/CMakeLists.txt): ctil reads no environment variable
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../../prefix.cmake)
execute_process(COMMAND ${CTIL} --emit ${OUT} ${ctil_cache_args} ${ctil_prefix} ${INPUT} ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed: ${err}")
endif()
file(STRINGS ${OUT} lines)
set(fails 0)
set(folded 0)
foreach(line IN LISTS lines)
    string(TOLOWER "${line}" low)
    if(low MATCHES "0x84be85ce9804e94b")
        if(low MATCHES "(pac_add_key|pac_auth_key|compute_pac)[_0-9]*\\(.*uint64_c\\(0x84be85ce9804e94b\\)")
            math(EXPR folded "${folded} + 1")
        else()
            message("a line holds the key, not as an argument of a PAC call: ${line}")
            math(EXPR fails "${fails} + 1")
        endif()
    endif()
    if(low MATCHES "apiakey|apibkey|apdakey|apdbkey|apgakey|sctlr|pac_keys|pac_enable|pac-keys|pac-enable")
        message("a line names a key or an enable bit: ${line}")
        math(EXPR fails "${fails} + 1")
    endif()
    if(low MATCHES "0x5555555566666666|0x7777777788888888")
        message("the disabled key APDBKey is in the code: ${line}")
        math(EXPR fails "${fails} + 1")
    endif()
endforeach()
if(folded EQUAL 0)
    message("APIAKeyHi_EL1 is not a literal in a PAC call: the key is not folded")
    math(EXPR fails "${fails} + 1")
endif()
message("${folded} PAC calls with the key as a literal")
if(NOT fails EQUAL 0)
    message(FATAL_ERROR "FAIL: ${fails}")
endif()
message("PASS")
