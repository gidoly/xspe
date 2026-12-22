# SPDX-License-Identifier: GPL-3.0-or-later
# Verify #3592 step 6: per-unit GPU & CPU busy-time measurement, EMA smoothing,
# budget-overflow detection, and capability-aware planner selection across single-unit
# and dual-unit (:present-sw + :present-vk) paths.
cmake_minimum_required(VERSION 3.28)
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../cmake/rsp.cmake)
set(rsp "${OUT}/dual_timing.rsp")
xspe_write_rsp("${rsp}"
    ${BASE_INPUT}
    --package-alias present=present-sw
    ${SW_INPUT}
    --package-alias-clear
    --package-alias present=present-vk
    ${VK_INPUT}
    --package-alias-clear
    ${IFACE_INPUT}
    ${TEST_INPUT})
execute_process(COMMAND ${CTIL} --eval ${ctil_cache_args} "@${rsp}"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
file(REMOVE "${rsp}")
xspe_runcache_quiet(err)
message("${out}${err}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "present_dual_timing failed (${rc})")
endif()
if(NOT out MATCHES "ALL PRESENT_DUAL_TIMING CHECKS PASSED")
    message(FATAL_ERROR "present_dual_timing did not report pass marker")
endif()
