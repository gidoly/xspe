# SPDX-License-Identifier: GPL-3.0-or-later
# The Orbis area (src/os/orbis, shared by ps4 and ps5), in any build:
# - orbis_nid_regen: the committed table src/os/orbis/gen/nids.lisp against a fresh run of its generator on
#   the AnyPS5 and KytyPS5 trees XSPE_ANYPS5_DIR and XSPE_KYTY_DIR name (XSPE_REGEN, tools/isagen/sources.cmake)
# - orbis_hookdecl: the syntax check of the HLE declarations (hookdecl.cmake): every file of the machine read and
#   expanded by ctil with no kit, and the declarations that tools/ipclist collects all in ctil's table
if(XSPE_MACHINE STREQUAL "ps4" OR XSPE_MACHINE STREQUAL "ps5")
    find_program(XSPE_PYTHON3 python3)
    set(orbis_hle_dirs ${PROJECT_SOURCE_DIR}/src/os/orbis/hle)
    if(XSPE_MACHINE STREQUAL "ps5")
        list(APPEND orbis_hle_dirs ${PROJECT_SOURCE_DIR}/src/sys/ps5/hle)
    endif()
    # the machine's files without the recompiler's, whose plans are searched as they load
    set(orbis_hookdecl_in ${XSPE_LISP})
    list(FILTER orbis_hookdecl_in EXCLUDE REGEX "/src/rec/|/src/isel/(recplans|synth|stoke|search|egraph)")
    add_test(NAME orbis_hookdecl
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/orbis_hookdecl.rsp -DPYTHON=${XSPE_PYTHON3}
            -DIPCLIST=${PROJECT_SOURCE_DIR}/tools/ipclist/ipclist.py "-DDIR=${orbis_hle_dirs}"
            "-DINPUT=${orbis_hookdecl_in};${CMAKE_CURRENT_LIST_DIR}/hookdecl.lisp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR} -P ${CMAKE_CURRENT_LIST_DIR}/hookdecl.cmake)
    set_tests_properties(orbis_hookdecl PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
    # the pad's solve onto the abstract HID state, its transform proved (hidpad.lisp)
    xspe_eval_test(orbis_hidpad ${orbis_hookdecl_in} ${XSPE_HID_PROVE} ${CMAKE_CURRENT_LIST_DIR}/hidpad.lisp)
endif()
# - orbis_hleargs: the state and argument checks of ScreenShot, AppContent, UserService, NpProfileDialog and
#   NpParty as a game's code calls them, lowered and run (hleargs.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(orbis_hleargs hleargs NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/hleargs.lisp)
endif()
# - orbis_dmemalias, lower_orbis_dmemalias: one direct memory mapped at two addresses (MAP_FIXED and non-fixed),
#   evaluated on reference memory and lowered onto Unix host_fmem_alias, one golden
set(orbis_dmem_in ${XSPE_CORE} ${XSPE_LIB} ${XSPE_X86}
    ${PROJECT_SOURCE_DIR}/src/sys/x64/package.lisp ${PROJECT_SOURCE_DIR}/src/os/orbis/package.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/ps4/params.lisp ${PROJECT_SOURCE_DIR}/src/sys/x64/cpu.lisp
    ${PROJECT_SOURCE_DIR}/src/os/orbis/nid.lisp ${PROJECT_SOURCE_DIR}/src/os/orbis/self.lisp
    ${PROJECT_SOURCE_DIR}/src/os/orbis/module.lisp ${PROJECT_SOURCE_DIR}/src/os/orbis/link.lisp
    ${PROJECT_SOURCE_DIR}/src/os/orbis/cpu.lisp ${PROJECT_SOURCE_DIR}/src/os/orbis/display.lisp
    ${PROJECT_SOURCE_DIR}/src/os/orbis/boot.lisp ${PROJECT_SOURCE_DIR}/src/os/orbis/hle/hle.lisp
    ${PROJECT_SOURCE_DIR}/src/os/orbis/hle/kernel.lisp ${CMAKE_CURRENT_LIST_DIR}/dmemalias.lisp)
xspe_eval_test(orbis_dmemalias ${orbis_dmem_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_orbis_dmemalias orbis_dmemalias NO_ECL ${orbis_dmem_in})
# - orbis_ult_wait_phase: libSceUlt condition-variable retake marks its own thread phase 2 before the switch
set(orbis_ult_in ${XSPE_CORE} ${XSPE_LIB} ${XSPE_X86}
    ${PROJECT_SOURCE_DIR}/src/sys/x64/package.lisp ${PROJECT_SOURCE_DIR}/src/os/orbis/package.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/ps4/params.lisp ${PROJECT_SOURCE_DIR}/src/sys/x64/cpu.lisp
    ${PROJECT_SOURCE_DIR}/src/os/orbis/nid.lisp ${PROJECT_SOURCE_DIR}/src/os/orbis/self.lisp
    ${PROJECT_SOURCE_DIR}/src/os/orbis/module.lisp ${PROJECT_SOURCE_DIR}/src/os/orbis/link.lisp
    ${PROJECT_SOURCE_DIR}/src/os/orbis/cpu.lisp ${PROJECT_SOURCE_DIR}/src/os/orbis/display.lisp
    ${PROJECT_SOURCE_DIR}/src/os/orbis/boot.lisp ${PROJECT_SOURCE_DIR}/src/os/orbis/hle/hle.lisp
    ${PROJECT_SOURCE_DIR}/src/os/orbis/hle/kernel.lisp ${PROJECT_SOURCE_DIR}/src/os/orbis/hle/thread.lisp
    ${PROJECT_SOURCE_DIR}/src/os/orbis/hle/ult.lisp ${CMAKE_CURRENT_LIST_DIR}/ultwaitphase.lisp)
xspe_eval_test(orbis_ult_wait_phase ${orbis_ult_in})
