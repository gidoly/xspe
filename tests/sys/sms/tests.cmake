# SPDX-License-Identifier: GPL-3.0-or-later
# Sega Master System (src/sys/sms), in a build of it (XSPE_MACHINE=sms).
if(XSPE_MACHINE STREQUAL "sms")
    set(sms_t ${CMAKE_CURRENT_LIST_DIR})
    set(sms_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_Z80} ${XSPE_SEGAVDP} ${XSPE_SN76489} ${XSPE_SMS})
    xspe_picture_tests(sms ${sms_lisp})
    xspe_eval_test(sms_dev ${sms_lisp} ${sms_t}/dev.lisp)
    xspe_eval_test(sms_low ${sms_lisp} ${sms_t}/low.lisp ${sms_t}/run.lisp)
    xspe_lower_test(sms_low ${sms_lisp} ${sms_t}/low.lisp)
endif()
if(XSPE_MACHINE STREQUAL "sms" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(sms_out ${CMAKE_CURRENT_BINARY_DIR}/sms)
        add_test(NAME sms_mkrom
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mkrom.py ${sms_out}/test.sms)
        set_tests_properties(sms_mkrom PROPERTIES FIXTURES_SETUP sms_mkrom)
        add_test(NAME sms_kit
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0xC000 ${sms_out}/test.sms)
        set_tests_properties(sms_kit PROPERTIES FIXTURES_REQUIRED sms_mkrom
            PASS_REGULAR_EXPRESSION "frame 2 hash F68F2EDD717A4635 size 256x192.*peek 0000C000 0000025A")
        # two sprites that meet: the one before in the table is in front (the other way round: C174EE8BAC881C19)
        add_test(NAME sms_mkmeet
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mkrom.py ${sms_out}/meet.sms meet)
        set_tests_properties(sms_mkmeet PROPERTIES FIXTURES_SETUP sms_mkmeet)
        add_test(NAME sms_meet
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 ${sms_out}/meet.sms)
        set_tests_properties(sms_meet PROPERTIES FIXTURES_REQUIRED sms_mkmeet
            PASS_REGULAR_EXPRESSION "frame 2 hash 96D5E7AF6D8A1219 size 256x192")
    endif()
endif()
