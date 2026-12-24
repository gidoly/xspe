# SPDX-License-Identifier: GPL-3.0-or-later
# A pixel of the Apple II (src/isa/apple2video/pixel.lisp) against the text that drew it before: some lines of 24
# random pictures evaluated, all lines of 64 lowered. The graph's function is made here, with the search.
set(apple2video_t ${CMAKE_CURRENT_LIST_DIR})
set(apple2video_judge ${XSPE_CORE} ${XSPE_APPLE2VIDEO} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${PROJECT_SOURCE_DIR}/src/isel/grvrun.lisp
    ${PROJECT_SOURCE_DIR}/tests/grv/judge.lisp ${XSPE_PIXEL_SEARCH})
xspe_eval_test(apple2video_pixel ${apple2video_judge} ${apple2video_t}/few.lisp ${apple2video_t}/pixel.lisp ${PROJECT_SOURCE_DIR}/tests/grv/run.lisp)
xspe_lower_test(apple2video_pixel ${apple2video_judge} ${apple2video_t}/all.lisp ${apple2video_t}/pixel.lisp)
