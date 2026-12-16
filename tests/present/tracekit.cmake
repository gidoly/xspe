# SPDX-License-Identifier: GPL-3.0-or-later
# Shared ctil --eval fixture runner and per-case golden checker for multi-case trace tests.
#
# Fixture mode (-DRUN_KIT=ON):
#   cmake -DCTIL=... [-DCTIL_OPTS=@file] -DINPUT="a.lisp;b.lisp" -DCASES="c1;c2"
#         -DOUT=<dir> [-DRUN_CACHE=<dir> -DRUN_CACHE_MAX=<mib>] -DRUN_KIT=ON -P tracekit.cmake
#   Evaluates INPUT once in ctil --eval (using RUN_CACHE when enabled), verifies exit status 0
#   and empty non-cache stderr, and splits delimited case sections into <OUT>/<case>.out.
#
# Check mode (-DCHECK_CASE=ON):
#   cmake -DCHECK_CASE=ON -DGOT_FILE=<OUT>/<case>.out -DEXPECTED=<golden> [-DGOT=<name>.out]
#         [-DSRC=<src>] [-DBIN=<bin>] [-DACCEPT=ON] -P tracekit.cmake
#   Compares <GOT_FILE> against <EXPECTED> via tests/goldcmp.cmake.
cmake_minimum_required(VERSION 3.28)

if(RUN_KIT AND CHECK_CASE)
    message(FATAL_ERROR "tracekit.cmake: -DRUN_KIT=ON and -DCHECK_CASE=ON are mutually exclusive")
endif()

if(CHECK_CASE)
    if(NOT GOT_FILE OR NOT EXPECTED)
        message(FATAL_ERROR "tracekit.cmake: -DCHECK_CASE=ON requires -DGOT_FILE and -DEXPECTED")
    endif()
    if(NOT EXISTS "${GOT_FILE}")
        message(FATAL_ERROR "tracekit.cmake: missing fixture output ${GOT_FILE} (fixture did not run?)")
    endif()
    include(${CMAKE_CURRENT_LIST_DIR}/../goldcmp.cmake)
    file(READ "${GOT_FILE}" got_text)
    golden_check("${got_text}" "${EXPECTED}")
    return()
endif()

if(NOT RUN_KIT)
    message(FATAL_ERROR "tracekit.cmake: pass either -DRUN_KIT=ON or -DCHECK_CASE=ON")
endif()

if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()

file(MAKE_DIRECTORY "${OUT}")
set(ctil_cache_args)
if(RUN_CACHE AND NOT RUN_CACHE STREQUAL "OFF")
    set(ctil_cache_args --cache ${RUN_CACHE} --cache-max ${RUN_CACHE_MAX})
endif()

include(${CMAKE_CURRENT_LIST_DIR}/../../cmake/rsp.cmake)
set(rsp "${OUT}/tracekit.rsp")
xspe_write_rsp("${rsp}" ${INPUT})
execute_process(COMMAND ${CTIL} --eval ${ctil_cache_args} "@${rsp}"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
file(REMOVE "${rsp}")

# Strip ctil's run-cache status notice on stderr; any other stderr output is unexpected.
string(REGEX REPLACE
    "ctil: (this run is kept in the run cache|the run cache had this run|this run is not kept in the run cache): [^\n]*\n"
    "" err_clean "${err}")

if(NOT rc EQUAL 0)
    message(FATAL_ERROR "tracekit.cmake: ctil --eval failed (exit ${rc}):\n${err_clean}")
endif()
if(NOT err_clean STREQUAL "")
    message(FATAL_ERROR "tracekit.cmake: unexpected stderr from ctil --eval:\n${err_clean}")
endif()

foreach(c IN LISTS CASES)
    set(begin_mark "===XSPE-TRACE-BEGIN ${c}===\n")
    set(end_mark "===XSPE-TRACE-END ${c}===\n")
    string(FIND "${out}" "${begin_mark}" pos_b)
    if(pos_b LESS 0)
        message(FATAL_ERROR "tracekit.cmake: missing begin marker for case ${c}")
    endif()
    string(LENGTH "${begin_mark}" begin_len)
    math(EXPR start "${pos_b} + ${begin_len}")
    string(FIND "${out}" "${end_mark}" pos_e)
    if(pos_e LESS start)
        message(FATAL_ERROR "tracekit.cmake: missing or misplaced end marker for case ${c}")
    endif()
    math(EXPR len "${pos_e} - ${start}")
    string(SUBSTRING "${out}" ${start} ${len} case_out)
    file(WRITE "${OUT}/${c}.out" "${case_out}[exit 0]\n")
endforeach()
