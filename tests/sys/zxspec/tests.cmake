# SPDX-License-Identifier: GPL-3.0-or-later
# The Sinclair ZX Spectrum 48K machine (src/sys/zxspec), in a build of it (XSPE_MACHINE=zxspec):
# - zxspec_dev: ROM write-protection, 48 KiB RAM, ULA bitmap/attribute/border, keyboard matrix & Kempston;
# - zxspec_low / lower_zxspec_low: boots a synthetic 48K .sna snapshot drawing bitmap + bright attributes,
#   handling 50 Hz IM 1 IRQs (changing border & toggling EAR beeper), and verifying pixels, audio and hash;
# - zxspec_mksna / zxspec_kit: runs a generated 48K .sna snapshot in kit.zxspec.z80.hle.
if(XSPE_MACHINE STREQUAL "zxspec")
    set(zx_t ${CMAKE_CURRENT_LIST_DIR})
    set(zx_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_Z80} ${XSPE_ZXULA} ${XSPE_ZXSPEC})
    xspe_picture_tests(zxspec ${zx_lisp})
    xspe_eval_test(zxspec_dev ${zx_lisp} ${zx_t}/dev.lisp)
    xspe_eval_test(zxspec_low ${zx_lisp} ${zx_t}/low.lisp ${zx_t}/run.lisp)
    xspe_lower_test(zxspec_low ${zx_lisp} ${zx_t}/low.lisp)
endif()
if(XSPE_MACHINE STREQUAL "zxspec" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(zx_out ${CMAKE_CURRENT_BINARY_DIR}/zxspec)
        add_test(NAME zxspec_mksna
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mksna.py ${zx_out}/test.sna)
        set_tests_properties(zxspec_mksna PROPERTIES FIXTURES_SETUP zxspec_mksna)
        add_test(NAME zxspec_kit
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x8100 ${zx_out}/test.sna)
        set_tests_properties(zxspec_kit PROPERTIES FIXTURES_REQUIRED zxspec_mksna
            PASS_REGULAR_EXPRESSION "frame 2 hash 4CFBD7D9853FF96D size 320x240.*peek 00008100 00000177")
    endif()
endif()
