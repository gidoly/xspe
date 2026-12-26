# SPDX-License-Identifier: GPL-3.0-or-later
# The PS Vita machine (README.md), in load order: the memory map, the NID table (gen/nid.lisp, made from
# ScarletNX's .hook specs and committed: cmake/vita.cmake), the loader, the CPU's run loop and its hooks, the display. The HLE is its
# own area (hle/files.cmake); the entry (main.lisp) is XSPE_MACHINE_MAIN.
include(${CMAKE_CURRENT_LIST_DIR}/../../core/sched/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${XSPE_CORE_UNIT}
    ${XSPE_CORE_UNIT_WINDOWS}
    ${CMAKE_CURRENT_LIST_DIR}/params.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nidtab.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/nid.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nidmore.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nidname.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/gamefs.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/self.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/reloc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/module.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/link.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/vpk.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/display.lisp)
