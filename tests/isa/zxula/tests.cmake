# SPDX-License-Identifier: GPL-3.0-or-later
# A pixel of the ZX Spectrum's ULA (src/isa/zxula/pixel.lisp) against the text that drew it before: some lines of 24
# random pictures evaluated, all lines of 64 lowered. The graph's function is made here, with the search.
set(zxula_t ${CMAKE_CURRENT_LIST_DIR})
set(zxula_judge ${XSPE_CORE} ${XSPE_ZXULA} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${PROJECT_SOURCE_DIR}/src/isel/grvrun.lisp
    ${PROJECT_SOURCE_DIR}/tests/grv/judge.lisp ${XSPE_PIXEL_SEARCH})
xspe_eval_test(zxula_pixel ${zxula_judge} ${zxula_t}/few.lisp ${zxula_t}/pixel.lisp ${PROJECT_SOURCE_DIR}/tests/grv/run.lisp)
xspe_lower_test(zxula_pixel ${zxula_judge} ${zxula_t}/all.lisp ${zxula_t}/pixel.lisp)
