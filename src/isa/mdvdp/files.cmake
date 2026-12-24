# SPDX-License-Identifier: GPL-3.0-or-later
# The picture of the Mega Drive's VDP in mode 5 (src/isa/mdvdp/README.md): a pixel as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mode5.lisp)
