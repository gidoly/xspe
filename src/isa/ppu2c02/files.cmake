# SPDX-License-Identifier: GPL-3.0-or-later
# The NES's 2C02 (src/isa/ppu2c02/README.md): what each dot of its picture does and shows.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pixel.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/actions.lisp
    ${CMAKE_CURRENT_LIST_DIR}/schedule.lisp)
