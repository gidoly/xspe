# SPDX-License-Identifier: GPL-3.0-or-later
# Oracle Solaris (README.md): System V's layer, then the constants, libraries and systems.
include(${CMAKE_CURRENT_LIST_DIR}/../sysv/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/consts.lisp
    ${CMAKE_CURRENT_LIST_DIR}/solaris.lisp)
