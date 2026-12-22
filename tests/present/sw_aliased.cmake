# SPDX-License-Identifier: GPL-3.0-or-later
# Verify #3592 step 3: load unmodified XSPE_PRESENT_SW (+ sxgrv + swgrvraster + sxspr) under
# --package-alias present=present-sw, clear the alias, load src/present/iface.lisp +
# src/present/iface_sw.lisp, and run tests/present/sw_aliased.lisp through :present.
cmake_minimum_required(VERSION 3.28)
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../cmake/rsp.cmake)
set(rsp "${OUT}/sw_aliased.rsp")
xspe_write_rsp("${rsp}"
    ${BASE_INPUT}
    --package-alias present=present-sw
    ${SW_INPUT}
    --package-alias-clear
    ${IFACE_INPUT}
    ${TEST_INPUT})
execute_process(COMMAND ${CTIL} --eval ${ctil_cache_args} "@${rsp}"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
file(REMOVE "${rsp}")
xspe_runcache_quiet(err)
message("${out}${err}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "present_sw_aliased failed (${rc})")
endif()
if(NOT out MATCHES "ALL PRESENT_SW_ALIASED CHECKS PASSED")
    message(FATAL_ERROR "present_sw_aliased did not report pass marker")
endif()
