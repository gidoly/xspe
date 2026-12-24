# SPDX-License-Identifier: GPL-3.0-or-later
# The picture of the Game Boy's PPU (src/isa/gbppu/README.md): a pixel as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/lcd.lisp)
