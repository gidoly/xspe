# SPDX-License-Identifier: GPL-3.0-or-later
# The thread machinery (README.md), in load order. Not an area of its own in
# src/files.cmake: each OS HLE area that uses it includes this file first, so
# that its file list (XSPE_LV2, XSPE_KERNEL) carries the machinery.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hosts.lisp
    ${CMAKE_CURRENT_LIST_DIR}/table.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hooks.lisp
    ${CMAKE_CURRENT_LIST_DIR}/wait.lisp
    ${CMAKE_CURRENT_LIST_DIR}/run.lisp
    ${CMAKE_CURRENT_LIST_DIR}/host.lisp)
