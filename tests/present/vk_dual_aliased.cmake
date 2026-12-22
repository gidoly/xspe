# SPDX-License-Identifier: GPL-3.0-or-later
# Verify #3592 step 4: load unmodified XSPE_PRESENT_SW (+ sxgrv + swgrvraster + sxspr) under
# --package-alias present=present-sw AND unmodified Vulkan presenter files under
# --package-alias present=present-vk in one ctil invocation, clear the alias, load
# src/present/iface.lisp + src/present/iface_dual.lisp, and verify coexistence & dispatch.
cmake_minimum_required(VERSION 3.28)
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../cmake/rsp.cmake)
set(rsp "${OUT}/vk_dual_aliased.rsp")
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
    message(FATAL_ERROR "present_vk_dual_aliased failed (${rc})")
endif()
if(NOT out MATCHES "ALL PRESENT_VK_DUAL_ALIASED CHECKS PASSED")
    message(FATAL_ERROR "present_vk_dual_aliased did not report pass marker")
endif()
