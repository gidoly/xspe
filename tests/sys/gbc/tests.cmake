# SPDX-License-Identifier: GPL-3.0-or-later
# The Game Boy Color (src/sys/gbc), in a build of it (XSPE_MACHINE=gbc: the Game Boy's machine with the Color's
# model): its registers, banks, palettes, HDMA, speed switch and a line with attributes, the bus driven from the test
# with no CPU (gbc_dev).
if(XSPE_MACHINE STREQUAL "gbc")
    set(gbc_t ${CMAKE_CURRENT_LIST_DIR})
    set(gbc_lisp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_GBSM83} ${XSPE_GBPPU} ${XSPE_PSG} ${XSPE_GB} ${XSPE_GBC})
    xspe_picture_tests(gbc ${gbc_lisp})
    xspe_eval_test(gbc_dev ${gbc_lisp} ${gbc_t}/dev.lisp)
endif()
