# SPDX-License-Identifier: GPL-3.0-or-later
# The BBC Micro machine (src/sys/bbcmicro), in a build of it (XSPE_MACHINE=bbcmicro):
# - bbcmicro_dev: MC6845 CRTC, Video ULA Mode 1 palette/scanout, System VIA IC32 -> SN76489, dual VIA IRQs;
# - bbcmicro_low / lower_bbcmicro_low: runs a 6502 binary drawing Mode 1 pixels, playing SN76489 audio
#   via the System VIA slow bus, handling VSync CA1 IRQs, and verifying pixels, audio and frame hash;
# - bbcmicro_mkbin / bbcmicro_kit: runs a generated binary in kit.bbcmicro.mos6502.hle.
if(XSPE_MACHINE STREQUAL "bbcmicro")
    set(bbc_t ${CMAKE_CURRENT_LIST_DIR})
    set(bbc_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_M6502} ${XSPE_BBCVULA}
                 ${XSPE_MC6845} ${XSPE_SN76489} ${XSPE_M6522} ${XSPE_BBCMICRO})
    xspe_picture_tests(bbcmicro ${bbc_lisp})
    xspe_eval_test(bbcmicro_dev ${bbc_lisp} ${bbc_t}/dev.lisp)
    xspe_eval_test(bbcmicro_low ${bbc_lisp} ${bbc_t}/low.lisp ${bbc_t}/run.lisp)
    xspe_lower_test(bbcmicro_low ${bbc_lisp} ${bbc_t}/low.lisp)
endif()
if(XSPE_MACHINE STREQUAL "bbcmicro" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(bbc_out ${CMAKE_CURRENT_BINARY_DIR}/bbcmicro)
        add_test(NAME bbcmicro_mkbin
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mkbin.py ${bbc_out}/test.bin)
        set_tests_properties(bbcmicro_mkbin PROPERTIES FIXTURES_SETUP bbcmicro_mkbin)
        add_test(NAME bbcmicro_kit
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x0300 ${bbc_out}/test.bin)
        set_tests_properties(bbcmicro_kit PROPERTIES FIXTURES_REQUIRED bbcmicro_mkbin
            PASS_REGULAR_EXPRESSION "frame 2 hash 8F1A70A80991769D size 640x256.*peek 00000300 000002B8")
    endif()
endif()
