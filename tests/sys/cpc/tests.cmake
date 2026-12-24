# SPDX-License-Identifier: GPL-3.0-or-later
# The Amstrad CPC machine (src/sys/cpc), in a build of it (XSPE_MACHINE=cpc):
# - cpc_dev: Gate Array palette & Mode 0/1/2 rendering, 128 KiB RAM banking, CRTC, PPI-to-AY8912;
# - cpc_low / lower_cpc_low: runs a synthetic Z80 program programming Gate Array inks and Mode 1 VRAM,
#   playing AY-3-8912 audio through the PPI, handling 52-line IM 1 IRQs, verifying pixels, audio & hash;
# - cpc_mksna / cpc_kit: runs a generated .sna snapshot in kit.cpc.z80.hle.
if(XSPE_MACHINE STREQUAL "cpc")
    set(cpc_t ${CMAKE_CURRENT_LIST_DIR})
    set(cpc_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_Z80} ${XSPE_CPCGA}
                 ${XSPE_MC6845} ${XSPE_AY8910} ${XSPE_I8255} ${XSPE_CPC})
    xspe_picture_tests(cpc ${cpc_lisp})
    xspe_eval_test(cpc_dev ${cpc_lisp} ${cpc_t}/dev.lisp)
    xspe_eval_test(cpc_low ${cpc_lisp} ${cpc_t}/low.lisp ${cpc_t}/run.lisp)
    xspe_lower_test(cpc_low ${cpc_lisp} ${cpc_t}/low.lisp)
endif()
if(XSPE_MACHINE STREQUAL "cpc" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(cpc_out ${CMAKE_CURRENT_BINARY_DIR}/cpc)
        add_test(NAME cpc_mksna
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mksna.py ${cpc_out}/test.sna)
        set_tests_properties(cpc_mksna PROPERTIES FIXTURES_SETUP cpc_mksna)
        add_test(NAME cpc_kit
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x8000 ${cpc_out}/test.sna)
        set_tests_properties(cpc_kit PROPERTIES FIXTURES_REQUIRED cpc_mksna
            PASS_REGULAR_EXPRESSION "frame 2 hash 06D300E0105EB325 size 640x200.*peek 00008000 00000C3C")
    endif()
endif()
