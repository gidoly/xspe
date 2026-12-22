# SPDX-License-Identifier: GPL-3.0-or-later
# Verify #3592 step 5 (first milestone): one PS2 image with BOTH :present-sw and :present-vk
# loaded via --package-alias, bound through iface.lisp + iface_dual.lisp + sxgrv.lisp +
# guest-gs.lisp + gsqueue.lisp. Selects unit 0 (sw) via startup unit selection, runs the full
# PS2 GS rasterizer scene verifying its picture hash (CC5F6007390732E3), and verifies selecting
# unit 1 (vk) routes through :present-vk cleanly without opening unit 0's window.
cmake_minimum_required(VERSION 3.28)
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../cmake/rsp.cmake)
set(rsp "${OUT}/ps2_dual_unit.rsp")
xspe_write_rsp("${rsp}"
    ${BASE_INPUT}
    --package-alias present=present-sw
    ${SW_INPUT}
    --package-alias-clear
    --package-alias present=present-vk
    ${VK_INPUT}
    --package-alias-clear
    ${IFACE_INPUT}
    ${GS_INPUT}
    ${TEST_INPUT})
execute_process(COMMAND ${CTIL} --eval ${ctil_cache_args} "@${rsp}"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
file(REMOVE "${rsp}")
xspe_runcache_quiet(err)
message("${out}${err}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "present_ps2_dual_unit failed (${rc})")
endif()
if(NOT out MATCHES "ALL PRESENT_PS2_DUAL_UNIT CHECKS PASSED")
    message(FATAL_ERROR "present_ps2_dual_unit did not report pass marker")
endif()
