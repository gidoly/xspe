# SPDX-License-Identifier: GPL-3.0-or-later
# An emulator binary and SIGTERM (stop.lisp, stop.cmake): it ends, from its
# run loop or, when the run is stuck, after its grace period. A paced run
# (pace.lisp, pace.cmake) says whether it kept up with real time. Linked like the
# kit (the vulkan resolute), so only where Vulkan's headers and library are. A scripted run with a hand on the pad
# (padlive.lisp, padlive.cmake): the live press merged over the script, and the route it writes. The control mode
# (control.lisp, control.cmake): answers on lines of their own, and a close of the window ends the run.
# a window's title: the build's words, the frames a second, the host's words; its first part within 32 characters
# (title.lisp; the build model's words are this build's, so the test runs in every machine's build)
xspe_eval_test(run_title ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_SPIRV} ${XSPE_VK} ${XSPE_PRESENT} ${XSPE_RUN}
    ${CMAKE_CURRENT_LIST_DIR}/title.lisp)
# a boot failure names the IMAGE argument and its fmt-e-* reason (src/run/machine.lisp, src/lib/util.lisp)
xspe_eval_test(run_boot_error ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_SPIRV} ${XSPE_VK} ${XSPE_PRESENT} ${XSPE_RUN}
    ${CMAKE_CURRENT_LIST_DIR}/boot_error.lisp)
if(XSPE_VULKAN_INCLUDE AND XSPE_VULKAN_LIB)
    add_test(NAME run_boot_error_bin
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DVKINC=${XSPE_VULKAN_INCLUDE} -DVKLIB=${XSPE_VULKAN_LIB}
            "-DINPUT=${XSPE_CORE};${XSPE_LIB};${XSPE_SPIRV};${XSPE_VK};${XSPE_PRESENT};${XSPE_RUN};${CMAKE_CURRENT_LIST_DIR}/boot_error_bin.lisp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/boot_error_bin -P ${CMAKE_CURRENT_LIST_DIR}/boot_error_bin.cmake)
endif()
find_library(XSPE_VULKAN_LIB vulkan)
if(XSPE_VULKAN_INCLUDE AND XSPE_VULKAN_LIB)
    add_test(NAME run_stop
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DVKINC=${XSPE_VULKAN_INCLUDE} -DVKLIB=${XSPE_VULKAN_LIB}
            "-DINPUT=${XSPE_CORE};${XSPE_LIB};${XSPE_SPIRV};${XSPE_VK};${XSPE_PRESENT};${XSPE_RUN};${CMAKE_CURRENT_LIST_DIR}/stop.lisp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/stop -P ${CMAKE_CURRENT_LIST_DIR}/stop.cmake)
    set_tests_properties(run_stop PROPERTIES TIMEOUT 300)
    # a scripted run with a hand on the pad: the live press merged over the script, said and counted, and the
    # route as the guest got it, which replays alone
    add_test(NAME run_padlive
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DVKINC=${XSPE_VULKAN_INCLUDE} -DVKLIB=${XSPE_VULKAN_LIB}
            "-DINPUT=${XSPE_CORE};${XSPE_LIB};${XSPE_SPIRV};${XSPE_VK};${XSPE_PRESENT};${XSPE_RUN};${CMAKE_CURRENT_LIST_DIR}/padlive.lisp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/padlive -P ${CMAKE_CURRENT_LIST_DIR}/padlive.cmake)
    set_tests_properties(run_padlive PROPERTIES TIMEOUT 300)
    # the control mode: an answer on a line of its own after the guest's partial console line; a close of the window
    # while it waits for a command, and during a run, ends the run
    add_test(NAME run_control
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DVKINC=${XSPE_VULKAN_INCLUDE} -DVKLIB=${XSPE_VULKAN_LIB}
            "-DINPUT=${XSPE_CORE};${XSPE_LIB};${XSPE_SPIRV};${XSPE_VK};${XSPE_PRESENT};${XSPE_RUN};${CMAKE_CURRENT_LIST_DIR}/control.lisp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/control -P ${CMAKE_CURRENT_LIST_DIR}/control.cmake)
    set_tests_properties(run_control PROPERTIES TIMEOUT 300)
    # the watchdog: a run with no new frame gets its stall dump once, and goes on
    add_test(NAME run_watchdog
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DVKINC=${XSPE_VULKAN_INCLUDE} -DVKLIB=${XSPE_VULKAN_LIB}
            "-DINPUT=${XSPE_CORE};${XSPE_LIB};${XSPE_SPIRV};${XSPE_VK};${XSPE_PRESENT};${XSPE_RUN};${CMAKE_CURRENT_LIST_DIR}/watchdog.lisp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/watchdog -P ${CMAKE_CURRENT_LIST_DIR}/watchdog.cmake)
    set_tests_properties(run_watchdog PROPERTIES TIMEOUT 300)
    # a paced run's line: kept up, or fell behind with the fraction of real speed; none when deterministic
    add_test(NAME run_pace
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DVKINC=${XSPE_VULKAN_INCLUDE} -DVKLIB=${XSPE_VULKAN_LIB}
            "-DINPUT=${XSPE_CORE};${XSPE_LIB};${XSPE_SPIRV};${XSPE_VK};${XSPE_PRESENT};${XSPE_RUN};${CMAKE_CURRENT_LIST_DIR}/pace.lisp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/pace -P ${CMAKE_CURRENT_LIST_DIR}/pace.cmake)
    set_tests_properties(run_pace PROPERTIES TIMEOUT 300)
    # the command line: what it does not take is refused in one line on stderr; --help and a run's first line
    # say the build's machine and mode
    add_test(NAME run_options
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DVKINC=${XSPE_VULKAN_INCLUDE} -DVKLIB=${XSPE_VULKAN_LIB}
            "-DINPUT=${XSPE_CORE};${XSPE_LIB};${XSPE_SPIRV};${XSPE_VK};${XSPE_PRESENT};${XSPE_RUN};${CMAKE_CURRENT_LIST_DIR}/options.lisp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/options -P ${CMAKE_CURRENT_LIST_DIR}/options.cmake)
    set_tests_properties(run_options PROPERTIES TIMEOUT 300)
    # a shot that writes nothing says so; a window wanted from a build without SDL3 is refused
    add_test(NAME run_shot
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DVKINC=${XSPE_VULKAN_INCLUDE} -DVKLIB=${XSPE_VULKAN_LIB}
            "-DINPUT=${XSPE_CORE};${XSPE_LIB};${XSPE_SPIRV};${XSPE_VK};${XSPE_PRESENT};${XSPE_RUN};${CMAKE_CURRENT_LIST_DIR}/watchdog.lisp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/shot -P ${CMAKE_CURRENT_LIST_DIR}/shot.cmake)
    set_tests_properties(run_shot PROPERTIES TIMEOUT 300)
endif()

# The build's binary, whatever its machine: it refuses what it does not take in one line on stderr, and says
# its machine, mode, CPU, time and scheduler (kitopts.cmake); a machine's own refusals are its
# tests/sys/<machine>/kitopts.txt, when it has one. The CPU's words, without and with --interp, from the
# interp switch and the machine's recompiler pairs (cmake/switch.cmake), as docs/run.md has them.
if(TARGET ${XSPE_PREFIX} AND NOT XSPE_PLATFORM STREQUAL "dos")
    if(XSPE_MACHINE_REC_PAIRS AND NOT XSPE_MACHINE_INTERP)
        set(kit_cpu "cpu recompiled (--interp: interpreted)")
        set(kit_cpu_interp "cpu interpreted (--interp)")
    elseif(XSPE_MACHINE_REC_PAIRS)
        set(kit_cpu "cpu interpreted (-DXSPE_MACHINE_INTERP=ON)")
        set(kit_cpu_interp "${kit_cpu}")
    else()
        set(kit_cpu "cpu interpreted (no recompiler for this machine on ${XSPE_HOST})")
        set(kit_cpu_interp "${kit_cpu}")
    endif()
    add_test(NAME kit_options
        COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> -DMACHINE=${XSPE_MACHINE} -DMODE=${XSPE_MODE}
            "-DCPU=${kit_cpu}" "-DCPU_INTERP=${kit_cpu_interp}"
            "-DMODES=${XSPE_MACHINE_MODES}" -DCASES=${PROJECT_SOURCE_DIR}/tests/sys/${XSPE_MACHINE}/kitopts.txt
            -DEXPLORE=${XSPE_WITH_EXPLORE} -P ${CMAKE_CURRENT_LIST_DIR}/kitopts.cmake)
    set_tests_properties(kit_options PROPERTIES TIMEOUT 300)
endif()

# --explore (src/run/explore.lisp, docs/run.md "Explore"), in a kit with the explore switch: a program of the
# machine's main CPU (tests/run/explore/<machine>.s, ours, its words checked with llvm-mc) through the kit's
# recompiler, the host code it writes against a golden file (the host addresses a block holds, the interpreter's
# entries and its link cells, masked: they move from run to run), then a line it does not take, refused with
# FILE:LINE (explore.cmake)
if(TARGET ${XSPE_PREFIX} AND XSPE_WITH_EXPLORE AND EXISTS ${CMAKE_CURRENT_LIST_DIR}/explore/${XSPE_MACHINE}.s)
    add_test(NAME kit_explore
        COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}>
            -DPROGRAM=${CMAKE_CURRENT_LIST_DIR}/explore/${XSPE_MACHINE}.s
            -DEXPECTED=${XSPE_GOLDEN_DIR}/kit_explore_${XSPE_MACHINE}.out -DOUT=${CMAKE_CURRENT_BINARY_DIR}/kit_explore
            ${xspe_golden_args} -P ${CMAKE_CURRENT_LIST_DIR}/explore.cmake)
    set_tests_properties(kit_explore PROPERTIES TIMEOUT 300 LABELS golden)
endif()
