# SPDX-License-Identifier: GPL-3.0-or-later
# The DS's 3D engine as an ISA (src/isa/ndsgx/README.md): the geometry
# commands and their FIFO, matrices, lighting, clipping, polygon and vertex
# RAM; the rendering engine's polygons said in the abstract graphics state
# and drawn by its rules, once a polygon, a row and a pixel; the seven texture formats.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mat.lisp
    ${CMAKE_CURRENT_LIST_DIR}/poly.lisp
    ${CMAKE_CURRENT_LIST_DIR}/format.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pixel.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pass.lisp
    ${CMAKE_CURRENT_LIST_DIR}/prim.lisp
    ${CMAKE_CURRENT_LIST_DIR}/draw.lisp
    ${CMAKE_CURRENT_LIST_DIR}/render.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cmd.lisp)
