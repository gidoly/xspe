# SPDX-License-Identifier: GPL-3.0-or-later
# The nn functions declared with no body yet (README.md), one file for each family; nn/files.cmake includes
# this file after the bodies, before the machine's own hooks and dispatch.lisp.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/nn-audio-applet.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nn-audio-out.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audio-stream.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nn-audio-device.lisp
    ${CMAKE_CURRENT_LIST_DIR}/string.lisp
    ${CMAKE_CURRENT_LIST_DIR}/alloc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cond-var.lisp
    ${CMAKE_CURRENT_LIST_DIR}/libc-str.lisp
    ${CMAKE_CURRENT_LIST_DIR}/libc-wide.lisp
    ${CMAKE_CURRENT_LIST_DIR}/libc-fmt.lisp)
