# SPDX-License-Identifier: GPL-3.0-or-later
# XSPE_COST_CPU: the x86-64 cost model the build loads (cost/<model>.lisp,
# docs/cost.md) when x86 is the build's CPU host, or generic (core's
# generic-cpu, src/core/cost/generic.lisp, which core always loads: no file
# here); loaded for its tests only (another host), x86 takes its default model
file(GLOB xspe_cpu_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/cost ${CMAKE_CURRENT_LIST_DIR}/cost/*.lisp)
list(REMOVE_ITEM xspe_cpu_models xclass.lisp)
list(TRANSFORM xspe_cpu_models REPLACE "\\.lisp$" "")
list(APPEND xspe_cpu_models generic)
set(xspe_x86_cost znver4)
# without x86 as the CPU host: every feature (no code runs on it)
set(xspe_x86_hostcpu ${CMAKE_CURRENT_LIST_DIR}/hostall.lisp)
if(XSPE_HOST STREQUAL "x86")
    # auto: the model of the building CPU's core (cmake/hostcpu.cmake), generic when none matches
    set(XSPE_COST_CPU auto CACHE STRING "x86-64 cost model: src/isa/x86/cost/<model>.lisp, generic, or auto")
    set_property(CACHE XSPE_COST_CPU PROPERTY STRINGS auto ${xspe_cpu_models})
    set(xspe_x86_cost ${XSPE_COST_CPU})
    if(xspe_x86_cost STREQUAL "auto")
        set(xspe_x86_cost ${XSPE_HOST_COST_CPU})
    endif()
    if(NOT xspe_x86_cost IN_LIST xspe_cpu_models)
        message(FATAL_ERROR "XSPE_COST_CPU=${xspe_x86_cost}: no such model (${xspe_cpu_models})")
    endif()
    # the build CPU's features (cmake/hostcpu.cmake); tests pin their own
    if(NOT XSPE_HOST_CPU_LISP)
        message(FATAL_ERROR "src/isa/x86/files.cmake: no XSPE_HOST_CPU_LISP (cmake/hostcpu.cmake)")
    endif()
    set(xspe_x86_hostcpu ${XSPE_HOST_CPU_LISP})
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/flags.lisp
    ${CMAKE_CURRENT_LIST_DIR}/fp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defx86.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hostcpu.lisp
    ${xspe_x86_hostcpu}
    ${CMAKE_CURRENT_LIST_DIR}/gen/gp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/sse.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/avx.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/avx512.lisp
    ${CMAKE_CURRENT_LIST_DIR}/avx512vl.lisp
    ${CMAKE_CURRENT_LIST_DIR}/avx512vbmi2.lisp
    ${CMAKE_CURRENT_LIST_DIR}/avx512mask.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gfni.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/unread.lisp
    ${CMAKE_CURRENT_LIST_DIR}/enc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/tables.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cost/xclass.lisp)
if(NOT xspe_x86_cost STREQUAL "generic")
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/cost/${xspe_x86_cost}.lisp)
endif()
list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/cost.lisp)
# the guest role (a machine whose guests include x86: the PS4): decoding guest code, the executor,
# the step (guest.lisp); only in that role (docs/isa.md, "Choices that belong to a role")
if("x86" IN_LIST XSPE_GUESTS)
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/guest.lisp)
endif()
