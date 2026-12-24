# SPDX-License-Identifier: GPL-3.0-or-later
# The DS's two 2D engines (src/isa/nds2d/README.md): backgrounds, objects,
# windows, colour effects, mosaic, the display modes, the master
# brightness and engine A's display capture, a line at a time.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/obj.lisp
    ${CMAKE_CURRENT_LIST_DIR}/line.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cappixel.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cap.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pixel.lisp
    ${CMAKE_CURRENT_LIST_DIR}/objpixel.lisp)
# a board composes a line by the rules of a pixel (pixel.lisp) and draws its objects by those of an object's
# (objpixel.lisp), through its own E2D-COMPOSE and E2D-DRAW-OBJECTS: its machine.cmake names the loops over them
# (XSPE_MACHINE_LOOPS) and loads lines.lisp and objlines.lisp beside its hooks.
