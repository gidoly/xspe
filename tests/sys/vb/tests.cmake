# SPDX-License-Identifier: GPL-3.0-or-later
# The Nintendo Virtual Boy machine (src/sys/vb), in a build of it (XSPE_MACHINE=vb):
# - vb_dev: WRAM/SRAM/ROM mirrors, VIP CHR/BGMap/World/OBJ rendering & stereo scanout, VSU wavetable + noise sound, Timer & Gamepad IRQs;
# - vb_low / lower_vb_low: assembled V810 ROM booted from reset vector FFFFFFF0h configuring VIP World 31, Palette & Timer IRQ;
# - vb_kit: runs a generated .vb ROM image through kit.vb.v810vue.lle.
if(XSPE_MACHINE STREQUAL "vb")
    set(vb_t ${CMAKE_CURRENT_LIST_DIR})
    set(vb_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_V810} ${XSPE_VB})
    xspe_eval_test(vb_dev ${vb_lisp} ${vb_t}/dev.lisp)
    xspe_eval_test(vb_low ${vb_lisp} ${vb_t}/low.lisp ${vb_t}/run.lisp)
    xspe_lower_test(vb_low ${vb_lisp} ${vb_t}/low.lisp)
endif()
if(XSPE_MACHINE STREQUAL "vb" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(vb_out ${CMAKE_CURRENT_BINARY_DIR}/vb)
        add_test(NAME vb_mkrom
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mkvb.py ${vb_out}/test.vb)
        set_tests_properties(vb_mkrom PROPERTIES FIXTURES_SETUP vb_mkrom)
        add_test(NAME vb_kit
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x05000100 ${vb_out}/test.vb)
        set_tests_properties(vb_kit PROPERTIES FIXTURES_REQUIRED vb_mkrom
            PASS_REGULAR_EXPRESSION "peek 05000100 56424F59")
    endif()
endif()
