# SPDX-License-Identifier: GPL-3.0-or-later
# The DS's 3D engine (src/isa/ndsgx): its commands on hand-made cases whose
# values are worked out by hand in each label (ndsgx_cmd), and a frame
# through every part, evaluated and lowered, which must print the same
# counts and hash (ndsgx_frame, lower_ndsgx_frame).
set(ndsgx_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(ndsgx_cmd ${XSPE_CORE} ${XSPE_NDSGX} ${ndsgx_t}/cmd.lisp)
xspe_eval_test(ndsgx_frame ${XSPE_CORE} ${XSPE_NDSGX} ${ndsgx_t}/frame.lisp ${ndsgx_t}/run.lisp)
xspe_lower_test(ndsgx_frame ${XSPE_CORE} ${XSPE_NDSGX} ${ndsgx_t}/frame.lisp)
# a pixel's instructions (pixel.lisp) against the same drawn by hand (before.lisp) on random states: its colour, depth and
# attributes, and a row's pixels between its two ends
set(ndsgx_judge ${XSPE_CORE} ${XSPE_NDSGX} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV}
    ${PROJECT_SOURCE_DIR}/src/isel/grvrun.lisp ${PROJECT_SOURCE_DIR}/tests/grv/judge.lisp ${XSPE_PIXEL_SEARCH} ${ndsgx_t}/before.lisp)
xspe_eval_test(ndsgx_pixel ${ndsgx_judge} ${ndsgx_t}/few.lisp ${ndsgx_t}/pixel.lisp ${ndsgx_t}/run.lisp)
xspe_lower_test(ndsgx_pixel ${ndsgx_judge} ${ndsgx_t}/many.lisp ${ndsgx_t}/pixel.lisp)
# the passes over the whole picture (pass.lisp) against the same by hand on random pictures: the rear plane, edges, fog
xspe_eval_test(ndsgx_pass ${ndsgx_judge} ${ndsgx_t}/pass.lisp ${ndsgx_t}/run.lisp)
xspe_lower_test(ndsgx_pass ${ndsgx_judge} ${ndsgx_t}/pass.lisp)
# whole polygons and pictures by those rules (prim.lisp, draw.lisp) against the same by hand: a pixel at a time, and in lines of
# pixels (loops.lisp, line.lisp)
set(ndsgx_draws ${ndsgx_t}/before.lisp ${ndsgx_t}/draw.lisp)
xspe_eval_test(ndsgx_draw ${XSPE_CORE} ${XSPE_NDSGX} ${ndsgx_draws} ${ndsgx_t}/run.lisp)
xspe_lower_test(ndsgx_draw ${XSPE_CORE} ${XSPE_NDSGX} ${ndsgx_draws})
xspe_lower_test(ndsgx_lines ${XSPE_CORE} ${XSPE_NDSGX} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${XSPE_PIXEL_SEARCH} ${XSPE_PIXEL_LOOPS}
    ${PROJECT_SOURCE_DIR}/src/isa/ndsgx/loops.lisp ${PROJECT_SOURCE_DIR}/src/isa/ndsgx/line.lisp ${ndsgx_draws})
# the places a polygon is drawn at, which those instructions take for inside the picture
xspe_eval_test(ndsgx_place ${XSPE_CORE} ${XSPE_NDSGX} ${ndsgx_t}/place.lisp)
