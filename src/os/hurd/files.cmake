# SPDX-License-Identifier: GPL-3.0-or-later
# The GNU Hurd (README.md): what the Unix systems and the Mach kernels share, the declaration forms, the generated
# traps, constants and MIG routines (gen/, tools/osgen), then the meaning.
include(${CMAKE_CURRENT_LIST_DIR}/../unix/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../mach/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/model.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/traps.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/consts.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/rpc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hurd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/msg.lisp
    ${CMAKE_CURRENT_LIST_DIR}/serve.lisp)
