# SPDX-License-Identifier: GPL-3.0-or-later
# What the Mach kernels share (README.md); a kernel's files.cmake includes this.
if(NOT "${CMAKE_CURRENT_LIST_DIR}/mach.lisp" IN_LIST XSPE_LISP)
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/mach.lisp)
endif()
