# SPDX-License-Identifier: GPL-3.0-or-later
# The Apple II machine (src/sys/apple2), in a build of it (XSPE_MACHINE=apple2):
# - apple2_dev: soft-switches (Text/Lo-Res/Hi-Res/Mixed/Page2), VRAM scanout, keyboard, C030h speaker;
# - apple2_low / lower_apple2_low: runs a 6502 binary drawing Hi-Res + Mixed Text and toggling C030h speaker;
# - apple2_mkbin / apple2_kit: runs a generated binary in kit.apple2.mos6502.hle.
if(XSPE_MACHINE STREQUAL "apple2")
    set(apple2_t ${CMAKE_CURRENT_LIST_DIR})
    set(apple2_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_M6502} ${XSPE_APPLE2VIDEO} ${XSPE_APPLE2})
    xspe_picture_tests(apple2 ${apple2_lisp})
    xspe_eval_test(apple2_dev ${apple2_lisp} ${apple2_t}/dev.lisp)
    xspe_eval_test(apple2_low ${apple2_lisp} ${apple2_t}/low.lisp ${apple2_t}/run.lisp)
    xspe_lower_test(apple2_low ${apple2_lisp} ${apple2_t}/low.lisp)
endif()
if(XSPE_MACHINE STREQUAL "apple2" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(apple2_out ${CMAKE_CURRENT_BINARY_DIR}/apple2)
        add_test(NAME apple2_mkbin
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mkbin.py ${apple2_out}/test.bin)
        set_tests_properties(apple2_mkbin PROPERTIES FIXTURES_SETUP apple2_mkbin)
        add_test(NAME apple2_kit
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x0300 ${apple2_out}/test.bin)
        set_tests_properties(apple2_kit PROPERTIES FIXTURES_REQUIRED apple2_mkbin
            PASS_REGULAR_EXPRESSION "frame 2 hash 139A0BAC9E3926FA size 280x192.*peek 00000300 000000A2")
    endif()
endif()
