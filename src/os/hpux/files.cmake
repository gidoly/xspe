# SPDX-License-Identifier: GPL-3.0-or-later
# HP-UX (README.md): what the Unix systems share, then the ABIs, libraries and systems.
include(${CMAKE_CURRENT_LIST_DIR}/../unix/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/abi.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hpux.lisp)
