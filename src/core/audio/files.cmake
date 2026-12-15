# SPDX-License-Identifier: GPL-3.0-or-later
# The abstract audio state (README.md, docs/audio.md), in load order.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/audio.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audfm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audmix.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audwt.lisp)
