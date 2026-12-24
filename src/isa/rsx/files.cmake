# SPDX-License-Identifier: GPL-3.0-or-later
list(APPEND XSPE_LISP
    ${XSPE_CORE_CMDPLAN}
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defrsx.lisp
    ${CMAKE_CURRENT_LIST_DIR}/format.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/stream.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/fp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nv406e.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nv4097.lisp
    ${CMAKE_CURRENT_LIST_DIR}/texture.lisp
    ${CMAKE_CURRENT_LIST_DIR}/xfer.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dispatch.lisp
    ${XSPE_CORE_COMMANDS}
    ${CMAKE_CURRENT_LIST_DIR}/fifo.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cost.lisp
    ${CMAKE_CURRENT_LIST_DIR}/effects.lisp)
set(XSPE_RSX_HOST ${CMAKE_CURRENT_LIST_DIR}/hostdraw.lisp)
