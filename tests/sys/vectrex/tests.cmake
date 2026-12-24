# SPDX-License-Identifier: GPL-3.0-or-later
# GCE Vectrex vector console (src/sys/vectrex), in a build of it (XSPE_MACHINE=vectrex).
if(XSPE_MACHINE STREQUAL "vectrex")
    set(vec_t ${CMAKE_CURRENT_LIST_DIR})
    set(vec_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_M6809} ${XSPE_M6522} ${XSPE_AY8910} ${XSPE_VECBEAM} ${XSPE_VECTREX})
    xspe_eval_test(vectrex_dev ${vec_lisp} ${vec_t}/dev.lisp)
    xspe_eval_test(vectrex_low ${vec_lisp} ${vec_t}/low.lisp ${vec_t}/run.lisp)
    xspe_lower_test(vectrex_low ${vec_lisp} ${vec_t}/low.lisp)
    # the beam's instructions (src/isa/vecbeam) against the same drawn by hand (tests/isa/vecbeam)
    xspe_eval_test(vectrex_beam ${vec_lisp} ${PROJECT_SOURCE_DIR}/tests/isa/vecbeam/before.lisp
        ${PROJECT_SOURCE_DIR}/tests/isa/vecbeam/draw.lisp)
endif()
if(XSPE_MACHINE STREQUAL "vectrex" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(vec_out ${CMAKE_CURRENT_BINARY_DIR}/vectrex)
        add_test(NAME vectrex_mkrom
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mkrom.py ${vec_out}/test.vec)
        set_tests_properties(vectrex_mkrom PROPERTIES FIXTURES_SETUP vectrex_mkrom)
        add_test(NAME vectrex_kit
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0xC800 ${vec_out}/test.vec)
        set_tests_properties(vectrex_kit PROPERTIES FIXTURES_REQUIRED vectrex_mkrom
            PASS_REGULAR_EXPRESSION "frame 2 hash 8CD3EC4CF2E01525 size 256x320.*peek 0000C800 56030000")
    endif()
endif()
