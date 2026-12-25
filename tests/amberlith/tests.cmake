# SPDX-License-Identifier: GPL-3.0-or-later
# Amberlith (scarletnx/amberlith), a test program for consoles and their emulators, booted from the disc
# images of the release tests/amberlith/release.cmake pins, in the machine's own build (label amberlith):
# each image held to its sha256, then run headless and deterministic, its report against a file in
# tests/golden that names every case that did not pass (tests/amberlith/disc.cmake). An image is an
# input (tests/input.cmake): not registered when its variable is empty.
#  - amberlith_ps1_disc (XSPE_TEST_AMBERLITH_PS1_CUE, the release zip's amberlith.cue, unpacked beside its
#    BIN): its run to the summary. Amberlith's PS1 build writes its report on the BIOS's TTY in pieces of
#    254 bytes, which the test joins. Its memory cards are blank ones the kit makes in the test's folder, so
#    the suite of the card's files runs there on a card of its own.
#  - amberlith_ps2_disc (XSPE_TEST_AMBERLITH_PS2_ISO): its run to the summary. Amberlith's PS2 build
#    writes its report on the EE's serial port (the "tty:" lines) in pieces of 254 bytes, which the test
#    joins, and its files on the memory card in slot 1: blank cards the kit makes in the test's folder,
#    as the PS1's.
#  - amberlith_ps3_disc (XSPE_TEST_AMBERLITH_PS3_ISO): the judge's reference step runs in every mode and
#    its Wimsy references take hours in the binary, so the run stops after a fixed count of instructions
#    and every case it reported by then is checked; the golden file says which is the last.
#    amberlith_ps3_disc_full runs it to its summary in a quick mode file, hours long: registered only with
#    -DXSPE_TEST_AMBERLITH_PS3_FULL=ON, and configure says when it is not.
#  - amberlith_nds_card (nds; XSPE_TEST_AMBERLITH_NDS, the release's amberlith-1.30.0.nds): its run to the summary,
#    begun by a scripted press at its start screen, the report on no$gba's debug port. hle and mle, against one
#    golden file; lle needs a console's BIOSes and firmware.
#  - amberlith_gba_rom (gba; XSPE_TEST_AMBERLITH_GBA, the release's amberlith-1.30.0.gba): its run to the summary,
#    the report in the cartridge's SRAM, kept with --saves in the test's folder.
# On the Switch's machines the program is no disc but a Switch program, its report a file on the SD card
# (tests/amberlith/card.cmake), run with the families of XSPE_AMBERLITH_SWITCH_MODE in its mode file;
# each mode of the build (XSPE_MODE) has its own golden file, <name>_<mode>.out:
#  - amberlith_nx_nro (nx; XSPE_TEST_AMBERLITH_NRO, the release's amberlith-1.30.0.nro).
#  - amberlith_ounce_exefs (ounce; XSPE_TEST_AMBERLITH_OUNCE_EXEFS, the exefs folder of the release's
#    amberlith-ounce-1.30.0.zip, unpacked).
#  The judge's Wimsy references take tens of billions of instructions each, and the families of the mode file
#  come after them, so each run stops after XSPE_AMBERLITH_SWITCH_INSNS and every case reported by then is
#  checked.
# On the Vita the program is the release's VPK, its report a file on the memory card (card.cmake, at
# ux0:data), run on the device, headless, with no mode file (its default families, graphics and libc):
#  - amberlith_vita_vpk (vita; XSPE_TEST_AMBERLITH_VPK, the release's amberlith-1.30.0.vpk): the judge's
#    Wimsy references take tens of billions of instructions each, so the run stops after
#    XSPE_AMBERLITH_VITA_INSNS and every case reported by then is checked. A build with
#    -DXSPE_MACHINE_INTERP=OFF (the recompiler, a32x86) runs the same test against the same golden file:
#    the recompiler's check from end to end.
# On the 3DS the program is the release's 3DSX, its report a file on the SD card (card.cmake, at 3ds/sdmc), run
# with every family of the 3DS frontend in the mode file (XSPE_AMBERLITH_CTR_MODE):
#  - amberlith_ctr_3dsx (ctr; XSPE_TEST_AMBERLITH_3DSX, the release's amberlith-1.30.0.3dsx): the judge's Wimsy
#    references come before the 3DS's families and take tens of billions of instructions, so the run stops
#    after XSPE_AMBERLITH_CTR_INSNS and every case reported by then is checked. A build with
#    -DXSPE_MACHINE_INTERP=OFF (a32x86) runs the same test against the same golden file.
add_test(NAME amberlith_disc_check
    COMMAND ${CMAKE_COMMAND} -DSCRIPT=${CMAKE_CURRENT_LIST_DIR}/disc.cmake
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/amberlith_disc_check -P ${CMAKE_CURRENT_LIST_DIR}/check.cmake)
add_test(NAME amberlith_card_check
    COMMAND ${CMAKE_COMMAND} -DSCRIPT=${CMAKE_CURRENT_LIST_DIR}/card.cmake
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/amberlith_card_check -P ${CMAKE_CURRENT_LIST_DIR}/check.cmake)
set_property(TEST amberlith_card_check APPEND PROPERTY LABELS "amberlith;perf")
include(${PROJECT_SOURCE_DIR}/tests/input.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/release.cmake)
set(amberlith_t ${CMAKE_CURRENT_LIST_DIR})
function(amberlith_disc_test name image files)
    add_test(NAME ${name}
        COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> "-DIMAGE=${image}" "-DFILES=${files}"
            -DEXPECTED=${XSPE_GOLDEN_DIR}/${name}.out -DOUT=${CMAKE_CURRENT_BINARY_DIR}/${name} ${ARGN}
            ${xspe_golden_args} -P ${amberlith_t}/disc.cmake)
endfunction()
function(amberlith_card_test name image files)
    add_test(NAME ${name}
        COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> "-DIMAGE=${image}" "-DFILES=${files}"
            -DEXPECTED=${XSPE_GOLDEN_DIR}/${name}_${XSPE_MODE}.out -DOUT=${CMAKE_CURRENT_BINARY_DIR}/${name}
            ${ARGN} ${xspe_golden_args} -P ${amberlith_t}/card.cmake)
    set_tests_properties(${name} PROPERTIES TIMEOUT 700 LABELS amberlith)
endfunction()
function(amberlith_switch_test name image files)
    amberlith_card_test(${name} ${image} "${files}" "-DMODE=${XSPE_AMBERLITH_SWITCH_MODE}" -DFRAMES=36000
        -DINSNS=${XSPE_AMBERLITH_SWITCH_INSNS} -DTIMEOUT=600)
endfunction()
function(amberlith_switch_perf_suites prefix image files)
    # Fast, independently runnable per-bottleneck Amberlith suites (cpu, kernel, audio, display, graphics).
    # Each writes OUT/perf.txt and collects arch-neutral --stats=60 runtime counters without needing to run
    # the full multi-minute suite; graphics runs on whichever host GPU backend XSPE_GPU targets (vk, dx12, mtl, sw).
    foreach(suite IN ITEMS cpu kernel audio display graphics)
        string(TOUPPER "${suite}" suite_up)
        set(tname "${prefix}_perf_${suite}")
        set(gpu_args "")
        if(suite STREQUAL "graphics")
            set(gpu_args -DGPU=1)
        endif()
        add_test(NAME ${tname}
            COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> "-DIMAGE=${image}" "-DFILES=${files}"
                -DEXPECTED=${CMAKE_CURRENT_BINARY_DIR}/${tname}/unused.out -DOUT=${CMAKE_CURRENT_BINARY_DIR}/${tname}
                "-DMODE=${XSPE_AMBERLITH_PERF_${suite_up}_MODE}" -DFRAMES=3600
                -DINSNS=${XSPE_AMBERLITH_SWITCH_PERF_INSNS} -DTIMEOUT=180
                ${gpu_args} "-DEXTRA_ARGS=--stats=60" -DPERF_REPORT=1 -DNO_GOLDEN=1 -P ${amberlith_t}/card.cmake)
        set_tests_properties(${tname} PROPERTIES TIMEOUT 200)
        set_property(TEST ${tname} APPEND PROPERTY LABELS "amberlith;perf")
        if(suite STREQUAL "graphics")
            set_tests_properties(${tname} PROPERTIES RUN_SERIAL TRUE SKIP_REGULAR_EXPRESSION "run: no presenter")
        endif()
    endforeach()
endfunction()
if(XSPE_MACHINE STREQUAL "ps1")
    xspe_test_input(XSPE_TEST_AMBERLITH_PS1_CUE FILEPATH
        "Amberlith's PS1 disc, amberlith.cue from ${XSPE_AMBERLITH_RELEASE}'s zip, unpacked" amberlith_ps1_disc)
    if(TARGET ${XSPE_PREFIX} AND XSPE_TEST_AMBERLITH_PS1_CUE_GIVEN)
        amberlith_disc_test(amberlith_ps1_disc ${XSPE_TEST_AMBERLITH_PS1_CUE} "${XSPE_AMBERLITH_PS1}"
            -DFRAMES=36000 -DTIMEOUT=600 -DSUMMARY=1 -DPIECES=1 -DCARDS=1)
        set_tests_properties(amberlith_ps1_disc PROPERTIES TIMEOUT 700 LABELS amberlith)
    endif()
elseif(XSPE_MACHINE STREQUAL "ps2")
    xspe_test_input(XSPE_TEST_AMBERLITH_PS2_ISO FILEPATH
        "Amberlith's PS2 disc image from ${XSPE_AMBERLITH_RELEASE}" amberlith_ps2_disc)
    if(TARGET ${XSPE_PREFIX} AND XSPE_TEST_AMBERLITH_PS2_ISO_GIVEN)
        amberlith_disc_test(amberlith_ps2_disc ${XSPE_TEST_AMBERLITH_PS2_ISO} "${XSPE_AMBERLITH_PS2}"
            -DFRAMES=360000 -DTIMEOUT=600 -DSUMMARY=1 -DPIECES=1 -DCARDS=1)
        set_tests_properties(amberlith_ps2_disc PROPERTIES TIMEOUT 700 LABELS amberlith)
    endif()
elseif(XSPE_MACHINE STREQUAL "ps3")
    xspe_test_input(XSPE_TEST_AMBERLITH_PS3_ISO FILEPATH
        "Amberlith's PS3 disc image from ${XSPE_AMBERLITH_RELEASE}" amberlith_ps3_disc)
    if(TARGET ${XSPE_PREFIX} AND XSPE_TEST_AMBERLITH_PS3_ISO_GIVEN)
        amberlith_disc_test(amberlith_ps3_disc ${XSPE_TEST_AMBERLITH_PS3_ISO} "${XSPE_AMBERLITH_PS3}"
            -DFRAMES=1000000 -DINSNS=${XSPE_AMBERLITH_PS3_INSNS} -DTIMEOUT=600 -DTTY=1 -DMODE=quick)
        set_tests_properties(amberlith_ps3_disc PROPERTIES TIMEOUT 700 LABELS amberlith)
        option(XSPE_TEST_AMBERLITH_PS3_FULL "amberlith_ps3_disc_full: Amberlith's PS3 run to its summary, hours long" OFF)
        if(XSPE_TEST_AMBERLITH_PS3_FULL)
            amberlith_disc_test(amberlith_ps3_disc_full ${XSPE_TEST_AMBERLITH_PS3_ISO} "${XSPE_AMBERLITH_PS3}"
                -DFRAMES=100000000 -DTIMEOUT=43200 -DTTY=1 -DMODE=quick -DSUMMARY=1)
            set_tests_properties(amberlith_ps3_disc_full PROPERTIES TIMEOUT 43300 LABELS "amberlith;long")
        else()
            message(STATUS "amberlith_ps3_disc_full: not registered, XSPE_TEST_AMBERLITH_PS3_FULL is OFF (hours long)")
        endif()
    endif()
elseif(XSPE_MACHINE STREQUAL "nds")
    if(XSPE_SERVICES)
        xspe_test_input(XSPE_TEST_AMBERLITH_NDS FILEPATH
            "Amberlith's DS card image, amberlith-1.30.0.nds from ${XSPE_AMBERLITH_RELEASE}" amberlith_nds_card)
        if(TARGET ${XSPE_PREFIX} AND XSPE_TEST_AMBERLITH_NDS_GIVEN)
            amberlith_disc_test(amberlith_nds_card ${XSPE_TEST_AMBERLITH_NDS} "${XSPE_AMBERLITH_NDS}"
                -DFRAMES=1500 -DTIMEOUT=300 -DSUMMARY=1 "-DPAD=200 press circle,210 release circle")
            set_tests_properties(amberlith_nds_card PROPERTIES TIMEOUT 400 LABELS amberlith)
        endif()
    endif()
elseif(XSPE_MACHINE STREQUAL "gba")
    xspe_test_input(XSPE_TEST_AMBERLITH_GBA FILEPATH
        "Amberlith's GBA ROM, amberlith-1.30.0.gba from ${XSPE_AMBERLITH_RELEASE}" amberlith_gba_rom)
    if(TARGET ${XSPE_PREFIX} AND XSPE_TEST_AMBERLITH_GBA_GIVEN)
        amberlith_disc_test(amberlith_gba_rom ${XSPE_TEST_AMBERLITH_GBA} "${XSPE_AMBERLITH_GBA}"
            -DFRAMES=12000 -DTIMEOUT=300 -DSUMMARY=1 -DSAVE=gba/AMBR.sav)
        set_tests_properties(amberlith_gba_rom PROPERTIES TIMEOUT 400 LABELS amberlith)
    endif()
elseif(XSPE_MACHINE STREQUAL "nx")
    xspe_test_input(XSPE_TEST_AMBERLITH_NRO FILEPATH
        "Amberlith's NRO, amberlith-1.30.0.nro from ${XSPE_AMBERLITH_SWITCH_RELEASE}" amberlith_nx_nro)
    if(TARGET ${XSPE_PREFIX} AND XSPE_TEST_AMBERLITH_NRO_GIVEN)
        amberlith_switch_test(amberlith_nx_nro ${XSPE_TEST_AMBERLITH_NRO} "${XSPE_AMBERLITH_NRO}")
        amberlith_switch_perf_suites(amberlith_nx ${XSPE_TEST_AMBERLITH_NRO} "${XSPE_AMBERLITH_NRO}")
    endif()
elseif(XSPE_MACHINE STREQUAL "ounce")
    xspe_test_input(XSPE_TEST_AMBERLITH_OUNCE_EXEFS PATH
        "Amberlith's Switch 2 ExeFS, the exefs folder of amberlith-ounce-1.30.0.zip from ${XSPE_AMBERLITH_SWITCH_RELEASE}, unpacked"
        amberlith_ounce_exefs)
    if(TARGET ${XSPE_PREFIX} AND XSPE_TEST_AMBERLITH_OUNCE_EXEFS_GIVEN)
        amberlith_switch_test(amberlith_ounce_exefs ${XSPE_TEST_AMBERLITH_OUNCE_EXEFS} "${XSPE_AMBERLITH_OUNCE}")
        amberlith_switch_perf_suites(amberlith_ounce ${XSPE_TEST_AMBERLITH_OUNCE_EXEFS} "${XSPE_AMBERLITH_OUNCE}")
    endif()
elseif(XSPE_MACHINE STREQUAL "vita")
    xspe_test_input(XSPE_TEST_AMBERLITH_VPK FILEPATH
        "Amberlith's VPK, amberlith-1.30.0.vpk from ${XSPE_AMBERLITH_VITA_RELEASE}" amberlith_vita_vpk)
    if(TARGET ${XSPE_PREFIX} AND XSPE_TEST_AMBERLITH_VPK_GIVEN)
        amberlith_card_test(amberlith_vita_vpk ${XSPE_TEST_AMBERLITH_VPK} "${XSPE_AMBERLITH_VPK}" -DCARD=vita/ux0/data
            -DGPU=1 -DFRAMES=1000000 -DINSNS=${XSPE_AMBERLITH_VITA_INSNS} -DTIMEOUT=600
            "-DSTOP=^(cpu: exception |kernel: every thread waits)")
        set_tests_properties(amberlith_vita_vpk PROPERTIES RUN_SERIAL TRUE SKIP_REGULAR_EXPRESSION "run: no presenter")
    endif()
elseif(XSPE_MACHINE STREQUAL "ctr")
    xspe_test_input(XSPE_TEST_AMBERLITH_3DSX FILEPATH
        "Amberlith's 3DSX, amberlith-1.30.0.3dsx from ${XSPE_AMBERLITH_CTR_RELEASE}" amberlith_ctr_3dsx)
    if(TARGET ${XSPE_PREFIX} AND XSPE_TEST_AMBERLITH_3DSX_GIVEN)
        amberlith_card_test(amberlith_ctr_3dsx ${XSPE_TEST_AMBERLITH_3DSX} "${XSPE_AMBERLITH_3DSX}" -DCARD=3ds/sdmc
            "-DMODE=${XSPE_AMBERLITH_CTR_MODE}" -DFRAMES=100000000 -DINSNS=${XSPE_AMBERLITH_CTR_INSNS} -DTIMEOUT=600
            "-DSTOP=^(cpu: exception |ctr: SVC )")
    endif()
endif()
