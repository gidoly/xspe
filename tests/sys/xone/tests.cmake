# SPDX-License-Identifier: GPL-3.0-or-later
# Microsoft Xbox One (src/sys/xone), in a build of it (XSPE_MACHINE=xone):
# - xone_hookdecl: every file of the xone build read and expanded by ctil (no kit), checking
#   every HLE declaration collected by tools/ipclist against ctil's hook table
# - xone_load: the native xone kit loads and runs a self-contained PE32+ executable written by
#   mkxone.c, checking the Gen8 Xbox One profile (device type 2, form "Xbox One", 5 GiB title
#   working set / 3 GiB GPU-optimal, XMemTransferMemory bounds), XMemAlloc/Free,
#   XMemVirtualAlloc/Query/Free, unknown/ordinal imports and DIR64 relocation
if(XSPE_MACHINE STREQUAL "xone")
    find_program(XSPE_PYTHON3 python3)
    set(xone_hookdecl_in ${XSPE_LISP})
    list(FILTER xone_hookdecl_in EXCLUDE REGEX "/src/rec/|/src/isel/(recplans|stoke|search|egraph)")
    xspe_write_rsp("${CMAKE_CURRENT_BINARY_DIR}/xone_hookdecl.in.rsp" ${xone_hookdecl_in} ${PROJECT_SOURCE_DIR}/tests/os/orbis/hookdecl.lisp)
    add_test(NAME xone_hookdecl
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/xone_hookdecl.rsp -DPYTHON=${XSPE_PYTHON3}
            -DIPCLIST=${PROJECT_SOURCE_DIR}/tools/ipclist/ipclist.py
            "-DDIR=${PROJECT_SOURCE_DIR}/src/os/xbox/hle;${PROJECT_SOURCE_DIR}/src/os/xbox/gen"
            "-DINPUT=@${CMAKE_CURRENT_BINARY_DIR}/xone_hookdecl.in.rsp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR} -P ${PROJECT_SOURCE_DIR}/tests/os/orbis/hookdecl.cmake)
    set_tests_properties(xone_hookdecl PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
if(XSPE_MACHINE STREQUAL "xone" AND TARGET ${XSPE_PREFIX})
    add_test(NAME xone_load
        COMMAND ${CMAKE_COMMAND} -DCC=${CMAKE_C_COMPILER} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}>
            -DSRC=${CMAKE_CURRENT_LIST_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xone_load -DNAME=xone.exe
            "-DWANT=xone: entry 00401000 of 1 modules;imports: 0 from modules, 12 HLE, 1 unknown;hle: unknown xgameruntime.dll!XNoSuchExportForTheTest;hle: TODO xaudio2_9.dll!XAudio2StartEngine;hle todo calls 1, unknown calls 1"
            -P ${CMAKE_CURRENT_LIST_DIR}/load.cmake)
    set_tests_properties(xone_load PROPERTIES TIMEOUT 120)
endif()
