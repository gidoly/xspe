# SPDX-License-Identifier: GPL-3.0-or-later
# Darwin/XNU ISA-parametric OS/HLE layer (src/os/darwin/README.md):
# package (package.lisp), 39-bit wide address space and run state (mem.lisp),
# 320x240 display scan-out and hashing (present.lisp), Darwin/XNU BSD/Mach & libSystem
# HLE core (darwin.lisp), and Mach-O 64-bit / LC_DYLD_CHAINED_FIXUPS loader (loader.lisp).
include(${CMAKE_CURRENT_LIST_DIR}/../mach/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/darwin.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp)
