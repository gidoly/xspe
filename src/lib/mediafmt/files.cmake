# SPDX-License-Identifier: GPL-3.0-or-later
# The media formats' descriptions (docs/media.md, "Format descriptions"), in the order they load: the vocabulary,
# then a file a codec family. Not in the kit: the generators load them (tools/isagen/mfmt.lisp, tests/media/tests.cmake).
set(XSPE_MEDIAFMT
    ${CMAKE_CURRENT_LIST_DIR}/syntax.lisp
    ${CMAKE_CURRENT_LIST_DIR}/h264.lisp
    ${CMAKE_CURRENT_LIST_DIR}/h265.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vp9.lisp
    ${CMAKE_CURRENT_LIST_DIR}/av1.lisp
    ${CMAKE_CURRENT_LIST_DIR}/jpeg.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mpa.lisp
    ${CMAKE_CURRENT_LIST_DIR}/aac.lisp
    ${CMAKE_CURRENT_LIST_DIR}/atrac.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bmp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pnm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/xpm.lisp)
