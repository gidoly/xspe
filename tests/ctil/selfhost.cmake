# SPDX-License-Identifier: GPL-3.0-or-later
# Self-hosting verification test (ctil_selfhost_core):
#   1. Lowers real tools/ctil/src/{package,heap,ival,read,rdnum,print}.lisp with lower.lisp (lw-lower-engine).
#   2. Compiles emitted C99 + selfhost_harness.c with "${CC} -std=c99 -Wall -Wextra -Werror -O2" (zero btil!).
#   3. Runs the standalone self-hosted binary and checks PASS.
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)

if(CTIL_OPTS)
    set(opts ${CTIL_OPTS})
endif()

file(MAKE_DIRECTORY "${OUT}")
set(out_c "${OUT}/selfhost_core.c")
set(out_exe "${OUT}/selfhost_core${CMAKE_EXECUTABLE_SUFFIX}")

set(cfg "(in-package :ctil)\n(setq *sh-start* (list")
string(REPLACE "|" ";" START "${START}")
foreach(f ${START})
    string(APPEND cfg " \"${f}\"")
endforeach()
string(APPEND cfg "))\n(setq *sh-core-stub* \"${CORE_STUB}\")\n(setq *sh-sources* (list")
string(REPLACE "|" ";" SOURCES "${SOURCES}")
foreach(f ${SOURCES})
    string(APPEND cfg " \"${f}\"")
endforeach()
string(APPEND cfg "))\n(setq *sh-out-c* \"${out_c}\")\n")
file(WRITE "${OUT}/shcfg.lisp" "${cfg}")

execute_process(COMMAND ${CTIL} ${opts} --eval ${ctil_cache_args} ${ENGINE} "${OUT}/shcfg.lisp" "${DRIVER}"
    OUTPUT_VARIABLE eo ERROR_VARIABLE ee RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil_selfhost_core: lw-lower-engine failed (${rc}):\n${eo}\n${ee}")
endif()

execute_process(COMMAND ${CC} -std=c99 -Wall -Wextra -Werror -O2 -o "${out_exe}" "${out_c}" "${HARNESS}"
    OUTPUT_VARIABLE co ERROR_VARIABLE ce RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil_selfhost_core: strict C99 compile failed:\n${co}\n${ce}")
endif()

if(STAGE2_EXPECTED)
    list(GET START 0 prelude_f)
    list(GET START 1 clsyms_f)
    set(s2_c "${OUT}/stage2_out.c")
    set(s2_exe "${OUT}/stage2_out${CMAKE_EXECUTABLE_SUFFIX}")
    execute_process(COMMAND "${out_exe}" "${prelude_f}" "${clsyms_f}" "${s2_c}"
        OUTPUT_VARIABLE ro ERROR_VARIABLE re RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "ctil_selfhost_full: self-hosted compiler exited ${rc}:\n${ro}\n${re}")
    endif()
    execute_process(COMMAND ${CC} -std=c99 -Wall -Wextra -Werror -O2 -o "${s2_exe}" "${s2_c}"
        OUTPUT_VARIABLE s2co ERROR_VARIABLE s2ce RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "ctil_selfhost_full: stage-2 strict C99 compile failed:\n${s2co}\n${s2ce}")
    endif()
    execute_process(COMMAND "${s2_exe}" OUTPUT_VARIABLE s2o ERROR_VARIABLE s2e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "ctil_selfhost_full: stage-2 binary exited ${rc}:\n${s2o}\n${s2e}")
    endif()
    string(REPLACE "\r\n" "\n" s2o "${s2o}")
    string(REPLACE "|" "\n" exp "${STAGE2_EXPECTED}")
    if(NOT s2o STREQUAL "${exp}\n")
        message(FATAL_ERROR "ctil_selfhost_full: stage-2 output mismatch:\n  got: [${s2o}]\n  exp: [${exp}\n]")
    endif()
    message(STATUS "${ro}PASS: stage-2 binary matched expected output")
else()
    execute_process(COMMAND "${out_exe}" OUTPUT_VARIABLE ro ERROR_VARIABLE re RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "ctil_selfhost_core: self-hosted binary exited ${rc}:\n${ro}\n${re}")
    endif()
    message(STATUS "${ro}")
endif()
