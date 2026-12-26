# SPDX-License-Identifier: GPL-3.0-or-later
# The Xbox machine (README.md), in load order: the memory map, RAM's pages and views, the bus, the CPU's run loop
# and its hooks, the I/O ports, the XBE loader. The kernel's exports are their own area (kernel/files.cmake); the entry
# (main.lisp) is XSPE_MACHINE_MAIN.
include(${CMAKE_CURRENT_LIST_DIR}/../../core/sched/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${XSPE_CORE_UNIT}
    ${XSPE_CORE_UNIT_WINDOWS}
    ${CMAKE_CURRENT_LIST_DIR}/params.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ports.lisp
    ${CMAKE_CURRENT_LIST_DIR}/xbe.lisp)
