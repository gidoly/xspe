# SPDX-License-Identifier: GPL-3.0-or-later
# The N64's hardware around its CPU, RSP and RDP: the clock and
# interrupts, RDRAM, the cartridge and its saves, the RCP's interfaces, the
# PIF, the memory map, the boot, the picture, the run loop
# (src/sys/n64/README.md). Each file is loaded after those it calls. The
# thread machinery (src/core/sched) comes first: the RSP runs as one of its
# units on a host thread (rspthr.lisp).
include(${CMAKE_CURRENT_LIST_DIR}/../../core/sched/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/rspthr.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mi.lisp
    ${CMAKE_CURRENT_LIST_DIR}/rdram.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cart.lisp
    ${CMAKE_CURRENT_LIST_DIR}/flash.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pi.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pif.lisp
    ${CMAKE_CURRENT_LIST_DIR}/si.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vi.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ai.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/save.lisp
    ${CMAKE_CURRENT_LIST_DIR}/libultra.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
