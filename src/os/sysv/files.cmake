# SPDX-License-Identifier: GPL-3.0-or-later
# System V Release 4 (README.md): what the Unix systems share, then the constants, libraries and systems.
include(${CMAKE_CURRENT_LIST_DIR}/../unix/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/consts.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sysv.lisp)
