# SPDX-License-Identifier: GPL-3.0-or-later
# DJI Sparrow 2 (djis2) CEVA-X controller, CPM DMA, and 4-channel core:audio mixer test.
xspe_eval_test(dev_djis2 ${XSPE_CORE} ${XSPE_LIB}
    ${PROJECT_SOURCE_DIR}/src/dev/dev/package.lisp
    ${PROJECT_SOURCE_DIR}/src/dev/dev/dev.lisp
    ${PROJECT_SOURCE_DIR}/src/dev/audio/djis2/package.lisp
    ${PROJECT_SOURCE_DIR}/src/dev/audio/djis2/djis2.lisp
    ${CMAKE_CURRENT_LIST_DIR}/djis2.lisp)
