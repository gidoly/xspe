# SPDX-License-Identifier: GPL-3.0-or-later
# Direct ctil --cbc emission & isa.cbc execution test driver (Slice 2).
cmake_minimum_required(VERSION 3.28)

if(NOT CTIL OR NOT OUT_CBC OR NOT PROG OR NOT RUNNER)
    message(FATAL_ERROR "direct_s2_test.cmake: missing required -D arguments")
endif()

# 1. Emit raw CBCEXE04 binary directly from Lisp via ctil --cbc
execute_process(
    COMMAND ${CTIL} --cbc -o "${OUT_CBC}" ${CORE_MIN} "${PROG}"
    OUTPUT_VARIABLE emit_out
    ERROR_VARIABLE emit_err
    RESULT_VARIABLE emit_rc)
if(NOT emit_rc EQUAL 0)
    message(FATAL_ERROR "ctil --cbc failed (rc=${emit_rc}):\n${emit_out}\n${emit_err}")
endif()
if(NOT EXISTS "${OUT_CBC}")
    message(FATAL_ERROR "ctil --cbc did not produce ${OUT_CBC}")
endif()

# 2. Validate CBCEXE04 header (including TLS) and execute through isa.cbc interpreter
execute_process(
    COMMAND ${CTIL} --set "CBC_BIN=${OUT_CBC}" --eval ${EVAL_INPUT} "${RUNNER}"
    OUTPUT_VARIABLE run_out
    ERROR_VARIABLE run_err
    RESULT_VARIABLE run_rc)
file(REMOVE "${OUT_CBC}")
if(NOT run_rc EQUAL 0)
    message(FATAL_ERROR "isa.cbc execution of emitted .cbc failed (rc=${run_rc}):\n${run_out}\n${run_err}")
endif()
if(NOT run_out MATCHES "OK cbc-direct-s2 r0=799 exc=3")
    message(FATAL_ERROR "unexpected isa.cbc output:\n${run_out}\n${run_err}")
endif()
