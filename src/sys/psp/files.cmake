# SPDX-License-Identifier: GPL-3.0-or-later
# The PSP machine (README.md), in load order: the memory map, the kernel's error codes (gen/), the bus, the
# loader, the CPU's run loop and its threads. The HLE is its own area (hle/files.cmake); the entry (main.lisp) is XSPE_MACHINE_MAIN.
include(${CMAKE_CURRENT_LIST_DIR}/../../core/sched/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_UNIT}
    ${XSPE_CORE_UNIT_WINDOWS}
    ${CMAKE_CURRENT_LIST_DIR}/params.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/sce.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp)
