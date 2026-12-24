# SPDX-License-Identifier: GPL-3.0-or-later
# The GS (src/isa/gs): local memory layouts against the manual's tables,
# GIF packets, transfers, primitives through the reference rasterizer, the
# CLUT, the tests, the picture.
xspe_eval_test(gs_gs ${XSPE_CORE} ${XSPE_GS} ${CMAKE_CURRENT_LIST_DIR}/gs.lisp)
# what each command writes, against values worked out by hand, evaluated and lowered; evaluated, each DEFINSN's own
# function against the executor that takes the address and the value apart too (run.lisp)
xspe_eval_test(gs_insns ${XSPE_CORE} ${XSPE_GS} ${CMAKE_CURRENT_LIST_DIR}/insns.lisp ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gs_insns ${XSPE_CORE} ${XSPE_GS} ${CMAKE_CURRENT_LIST_DIR}/insns.lisp)
# the pixel's rules as instructions (src/isa/gs/pixel.lisp) against how it was drawn before (before.lisp) on random
# states, as code and as a graph, and each one left out in turn (tests/grv/judge.lisp); no GPU. 100 states evaluated, 20000
# (pixelall.lisp) compiled
set(gs_pixel ${XSPE_CORE} ${XSPE_GS} ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${XSPE_ISEL_GRV}
    ${PROJECT_SOURCE_DIR}/src/isel/grvrun.lisp ${PROJECT_SOURCE_DIR}/tests/grv/judge.lisp ${CMAKE_CURRENT_LIST_DIR}/before.lisp)
set(gs_graph ${XSPE_CORE} ${XSPE_GS} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${PROJECT_SOURCE_DIR}/src/isel/grvrun.lisp
    ${PROJECT_SOURCE_DIR}/tests/grv/judge.lisp ${XSPE_PIXEL_SEARCH} ${CMAKE_CURRENT_LIST_DIR}/before.lisp)
xspe_eval_test(gs_pixel ${gs_graph} ${CMAKE_CURRENT_LIST_DIR}/pixel.lisp ${PROJECT_SOURCE_DIR}/tests/grv/run.lisp)
xspe_lower_test(gs_pixel ${gs_graph} ${CMAKE_CURRENT_LIST_DIR}/pixelall.lisp ${CMAKE_CURRENT_LIST_DIR}/pixel.lisp)
# a primitive's three programs (src/isa/gs/prim.lisp) against how it was drawn before (before.lisp), on random points, lines,
# triangles and sprites; compiled more of them (primall.lisp), and once more in lines of 64 pixels (src/isa/gs/line.lisp)
xspe_eval_test(gs_prim ${gs_pixel} ${CMAKE_CURRENT_LIST_DIR}/prim.lisp ${PROJECT_SOURCE_DIR}/tests/grv/run.lisp)
xspe_lower_test(gs_prim ${gs_pixel} ${CMAKE_CURRENT_LIST_DIR}/primall.lisp ${CMAKE_CURRENT_LIST_DIR}/prim.lisp)
xspe_lower_test(gs_lines ${XSPE_CORE} ${XSPE_GS} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${XSPE_PIXEL_SEARCH} ${XSPE_PIXEL_LOOPS}
    ${PROJECT_SOURCE_DIR}/src/isel/grvrun.lisp ${PROJECT_SOURCE_DIR}/tests/grv/judge.lisp ${CMAKE_CURRENT_LIST_DIR}/before.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/gs/loops.lisp ${PROJECT_SOURCE_DIR}/src/isa/gs/line.lisp
    ${CMAKE_CURRENT_LIST_DIR}/primall.lisp ${CMAKE_CURRENT_LIST_DIR}/prim.lisp)
