# SPDX-License-Identifier: GPL-3.0-or-later
# The 3DS machine (README.md), in load order: the memory map, FCRAM's pages, the loader, the CPU's run loop and
# its hooks, the process's start, the PICA200 (its registers, the GX commands, the LCDs, and its triangles through
# the presenter: present.lisp, over src/present/vkgfx.lisp), the Y2R engine (y2r.lisp). The kernel and the services
# are their own area (kernel/files.cmake); the entry (main.lisp) is XSPE_MACHINE_MAIN.
# the Mii (src/lib/mii), which the Mii selector uses (service/applets.lisp)
include(${CMAKE_CURRENT_LIST_DIR}/../../lib/mii/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../core/sched/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_UNIT}
    ${XSPE_CORE_UNIT_WINDOWS}
    ${CMAKE_CURRENT_LIST_DIR}/params.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/blz.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/z3ds.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/tar.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/crypt.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/ncch.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/cia.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/dlc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader/boot.lisp
    ${XSPE_CORE_DEVREG}
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/gpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpulcd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/y2r.lisp)
if(XSPE_GPU_HAS_VK)
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/present.lisp)
endif()
