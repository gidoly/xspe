# SPDX-License-Identifier: GPL-3.0-or-later
# Host unit test for DOS VBE ModeInfoBlock RGB field parsing and pixel packing (dosvbe.h, screen.h).
add_executable(dos_vbe_fields ${xspe_tests}/dos/vbe_fields.c)
target_include_directories(dos_vbe_fields PRIVATE
    ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/dos
    ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/screen
    ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
    ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/window)
if(CMAKE_C_COMPILER_ID MATCHES "GNU|Clang")
    target_compile_options(dos_vbe_fields PRIVATE -std=c99 -Wall -Wextra -Werror)
endif()
add_test(NAME dos_vbe_fields COMMAND dos_vbe_fields)

# Programs for MS-DOS (the dos resolute under the loader XSPE.COM, tools/dosload), run in 86Box under
# FreeDOS: what they write to port 0xE9 against golden files. Registered only when the loader is built
# and the inputs are given: an 86Box with [OPTN64]'s dos/86box.patch (port 0xE9 to a file, the exit
# port 0xEA), its ROM folder, and the FreeDOS 1.4 Lite USB zip (the boot disk is made from it, under
# XSPE_DOS_CACHE; nothing of it goes into the tree).
include(${xspe_tests}/input.cmake)
xspe_test_input(XSPE_86BOX FILEPATH "an 86Box binary with tools/dosload's debug ports (86box.patch of [OPTN64])" dos_hello lower_x87_dos lower_fltdiff_dos lower_hostmem_dos lower_fmalias_dos dos_vdcard dos_sbout_sb16 dos_sbout_sbprov2 dos_sbout_sb20 dos_clock dos_gusout dos_fmout_sb16 dos_fmout_sb20 dos_synout_opl2 dos_synout_opl3 dos_synout_opl3ad dos_synout_spkr dos_sbout_sbonly dos_gusout_gusonly dos_sbout_none dos_hid dos_kbdpath dos_vbe_one dos_vbe_two)
xspe_test_input(XSPE_86BOX_ROMS PATH "86Box's ROM folder" dos_hello lower_x87_dos lower_fltdiff_dos lower_hostmem_dos lower_fmalias_dos dos_vdcard dos_sbout_sb16 dos_sbout_sbprov2 dos_sbout_sb20 dos_clock dos_gusout dos_fmout_sb16 dos_fmout_sb20 dos_synout_opl2 dos_synout_opl3 dos_synout_opl3ad dos_synout_spkr dos_sbout_sbonly dos_gusout_gusonly dos_sbout_none dos_hid dos_kbdpath dos_vbe_one dos_vbe_two)
xspe_test_input(XSPE_FREEDOS_ZIP FILEPATH "FreeDOS 1.4 Lite USB (FD14-LiteUSB.zip)" dos_hello lower_x87_dos lower_fltdiff_dos lower_hostmem_dos lower_fmalias_dos dos_vdcard dos_sbout_sb16 dos_sbout_sbprov2 dos_sbout_sb20 dos_clock dos_gusout dos_fmout_sb16 dos_fmout_sb20 dos_synout_opl2 dos_synout_opl3 dos_synout_opl3ad dos_synout_spkr dos_sbout_sbonly dos_gusout_gusonly dos_sbout_none dos_hid dos_kbdpath dos_vbe_one dos_vbe_two)
set(XSPE_DOS_CACHE "$ENV{HOME}/.cache/xspe-dos" CACHE PATH "where the DOS tests keep their disks (not tmpfs: they are large)")
find_program(XSPE_PYTHON3 python3)
if(XSPE_86BOX_GIVEN AND XSPE_86BOX_ROMS_GIVEN AND XSPE_FREEDOS_ZIP_GIVEN AND XSPE_DOSLOAD AND XSPE_PYTHON3
        AND EXISTS /usr/lib32/libcompiler_rt.a)
    # a host file of 297900 bytes with a known pattern: read through the loader's file mapping (X_MAPFILE)
    set(dos_data ${CMAKE_CURRENT_BINARY_DIR}/dos/data.bin)
    string(REPEAT "xspe-dos 0123456789abcdef ABCDEFGHIJKLMNOPQRSTUV-\n" 5958 dos_text)
    file(MAKE_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/dos)
    file(WRITE ${dos_data} "${dos_text}")
    set(dos_args -DCTIL=$<TARGET_FILE:ctil> "${xspe_test_caches}" -DPREFIX=${XSPE_PREFIX} -DCC=${CMAKE_C_COMPILER} -DLLD=${XSPE_LLD}
        -DLIBDIR=/usr/lib32 -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DLOADER=${XSPE_DOSLOAD}
        -DDOS86=${PROJECT_SOURCE_DIR}/tools/dosload/dos86.py -DPYTHON=${XSPE_PYTHON3} -DBOX=${XSPE_86BOX}
        -DROMS=${XSPE_86BOX_ROMS} -DFREEDOS=${XSPE_FREEDOS_ZIP} -DCACHE=${XSPE_DOS_CACHE}
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dos ${xspe_golden_args})
    set(dos_hello_in ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/lib/package.lisp ${PROJECT_SOURCE_DIR}/src/lib/util.lisp
        ${PROJECT_SOURCE_DIR}/src/lib/gstruct.lisp ${PROJECT_SOURCE_DIR}/src/lib/hosts.lisp
        ${PROJECT_SOURCE_DIR}/src/run/package.lisp ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${xspe_tests}/dos/hello.lisp)
    add_test(NAME dos_hello
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/dos_hello.rsp "-DINPUT=${dos_hello_in}" -DNAME=hello
            "-DARGS=alpha;beta-gamma;@1" -DDATA=${dos_data} -DSTATUS=3
            -DEXPECTED=${XSPE_GOLDEN_DIR}/dos_hello.out -P ${xspe_tests}/doscmp.cmake)
    # the real clock read in a tight loop: never back (the loader's PIT clock, no TSC on the i486)
    set(dos_clock_in ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/lib/package.lisp ${PROJECT_SOURCE_DIR}/src/lib/util.lisp
        ${PROJECT_SOURCE_DIR}/src/lib/gstruct.lisp ${PROJECT_SOURCE_DIR}/src/lib/hosts.lisp
        ${PROJECT_SOURCE_DIR}/src/run/package.lisp ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${xspe_tests}/dos/clock.lisp)
    add_test(NAME dos_clock
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/dos_clock.rsp "-DINPUT=${dos_clock_in}" -DNAME=clock
            -DEXPECTED=${XSPE_GOLDEN_DIR}/dos_clock.out -P ${xspe_tests}/doscmp.cmake)
    # the dos input back end (hid.lisp, tools/ctil/resolute/dos/hiddos.c): keys typed into 86Box's keyboard come
    # back as HID usages through the 8042, the loader's IRQ 1 and X_KBREAD; no gameport on the board
    set(dos_hid_in ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/lib/package.lisp ${PROJECT_SOURCE_DIR}/src/lib/util.lisp
        ${PROJECT_SOURCE_DIR}/src/lib/gstruct.lisp ${PROJECT_SOURCE_DIR}/src/lib/hosts.lisp
        ${PROJECT_SOURCE_DIR}/src/lib/hid.lisp ${PROJECT_SOURCE_DIR}/src/run/package.lisp
        ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${xspe_tests}/dos/hid.lisp)
    add_test(NAME dos_hid
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/dos_hid.rsp "-DINPUT=${dos_hid_in}" -DNAME=hid "-DKEYS_AFTER=hid: ready"
            -DKEYS=1e,30,148,1c -DTIMEOUT=600 -DEXPECTED=${XSPE_GOLDEN_DIR}/dos_hid.out -P ${xspe_tests}/doscmp.cmake)
    # the PS/2 keyboard (src/dev/input/ps2) fed by the path solved for the dos host (kbdpath.lisp, src/dev/input/ps2/feed.lisp):
    # the 8042's own bytes into the guest keyboard's queue; the same keys as dos_hid, read back at port 60h; and the
    # three paths' bench (their times said, not compared)
    set(dos_kbdpath_in ${XSPE_CORE} ${xspe_tests}/dos/kbdbuild.lisp ${PROJECT_SOURCE_DIR}/src/lib/package.lisp
        ${PROJECT_SOURCE_DIR}/src/lib/util.lisp ${PROJECT_SOURCE_DIR}/src/lib/gstruct.lisp
        ${PROJECT_SOURCE_DIR}/src/lib/hosts.lisp ${PROJECT_SOURCE_DIR}/src/lib/hid.lisp
        ${PROJECT_SOURCE_DIR}/src/lib/hidkeys.lisp ${PROJECT_SOURCE_DIR}/src/lib/hidpc.lisp
        ${PROJECT_SOURCE_DIR}/src/lib/hidpath.lisp ${PROJECT_SOURCE_DIR}/src/run/package.lisp
        ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${PROJECT_SOURCE_DIR}/src/dev/dev/package.lisp
        ${PROJECT_SOURCE_DIR}/src/dev/dev/dev.lisp ${PROJECT_SOURCE_DIR}/src/dev/input/ps2/package.lisp
        ${PROJECT_SOURCE_DIR}/src/dev/input/ps2/ps2.lisp ${PROJECT_SOURCE_DIR}/src/dev/input/ps2/feed.lisp ${xspe_tests}/dos/kbdpath.lisp)
    add_test(NAME dos_kbdpath
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/dos_kbdpath.rsp "-DINPUT=${dos_kbdpath_in}" -DNAME=kbdpath "-DKEYS_AFTER=kbd: ready"
            -DKEYS=1e,30,148,1c -DTIMEOUT=600 -DEXPECTED=${XSPE_GOLDEN_DIR}/dos_kbdpath.out -P ${xspe_tests}/doscmp.cmake)
    # the x87 cases (tests/lower/x87.lisp) on the i486 under DOS: the resolute sets the precision control
    add_test(NAME lower_x87_dos
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/lower_x87_dos.rsp "-DINPUT=${XSPE_CORE};${xspe_tests}/lower/x87.lisp" -DNAME=x87
            -DEXPECTED=${XSPE_GOLDEN_DIR}/lower_x87.out -P ${xspe_tests}/doscmp.cmake)
    # the IEEE primitives on the i486 under DOS (tests/core/fltdiff.lisp): fmaf, sqrt, sqrtf and the
    # rest of dosrt.c's math.h, with no SSE (the host's 32-bit libm.a has it). (fltdir.lisp's cases
    # take longer than 15 minutes on the 486 in 86Box: not here.)
    add_test(NAME lower_fltdiff_dos
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/lower_fltdiff_dos.rsp "-DINPUT=${XSPE_CORE};${flt_cases};${xspe_tests}/core/fltdiff.lisp"
            -DNAME=fltdiff -DEXPECTED=${XSPE_GOLDEN_DIR}/lower_fltdiff.out -P ${xspe_tests}/doscmp.cmake)
    set_tests_properties(lower_fltdiff_dos PROPERTIES FIXTURES_REQUIRED flt_cases)
    # guest memory in the window (tests/core/hostmem.lisp): host-mem-zero gives whole pages back to
    # the loader (X_DISCARD), which come again as zero pages
    add_test(NAME lower_hostmem_dos
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/lower_hostmem_dos.rsp
            "-DINPUT=${XSPE_CORE};${xspe_tests}/core/hostmem-window.lisp;${xspe_tests}/core/hostmem.lisp"
            -DNAME=hostmem -DEXPECTED=${XSPE_GOLDEN_DIR}/lower_hostmem_window.out -P ${xspe_tests}/doscmp.cmake)
    # two views of guest memory's pages (tests/core/fmalias.lisp): the loader's page tables show a frame
    # twice (X_ALIAS); the same output as the reference's and the unix resolute's
    add_test(NAME lower_fmalias_dos
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/lower_fmalias_dos.rsp "-DINPUT=${XSPE_CORE};${xspe_tests}/core/fmalias.lisp"
            -DNAME=fmalias -DEXPECTED=${XSPE_GOLDEN_DIR}/lower_fmalias.out -P ${xspe_tests}/doscmp.cmake)
    # the Voodoo2 found (PCI configuration mechanism #2 on this board), set up, swapped
    add_test(NAME dos_vdcard
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/dos_vdcard.rsp "-DINPUT=${XSPE_CORE};${XSPE_VOODOO};${xspe_tests}/dos/vdcard.lisp"
            -DNAME=vdcard -DVOODOO=ON -DEXPECTED=${XSPE_GOLDEN_DIR}/dos_vdcard.out -P ${xspe_tests}/doscmp.cmake)
    # the audio state's ring on a Sound Blaster (tools/ctil/resolute/dos/sbhost.c), 86Box's card muted: the SB16
    # (16-bit stereo), the Pro 2 (8-bit stereo), the 2.0 (8-bit mono); guest memory regions 0 and 6 (the
    # staging area at 60000000h, where the ring is)
    set(dos_sbout_in ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/lib/package.lisp ${PROJECT_SOURCE_DIR}/src/lib/util.lisp
        ${PROJECT_SOURCE_DIR}/src/lib/gstruct.lisp ${PROJECT_SOURCE_DIR}/src/lib/hosts.lisp
        ${PROJECT_SOURCE_DIR}/src/lib/audout.lisp ${PROJECT_SOURCE_DIR}/src/run/package.lisp
        ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${xspe_tests}/dos/sbout.lisp)
    # BLASTER as 86Box's defaults for each card (snd_sb.c: the Pro v2 on IRQ 7, the others on 5)
    set(blaster_sb16 "A220 I5 D1 H5 T6")
    set(blaster_sbprov2 "A220 I7 D1 T4")
    set(blaster_sb20 "A220 I5 D1 T3")
    foreach(card sb16 sbprov2 sb2.0)
        string(REPLACE "." "" tname ${card})
        add_test(NAME dos_sbout_${tname}
            COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/dos_sbout_${tname}.rsp "-DINPUT=${dos_sbout_in}" -DNAME=sbout -DSOUND=${card} -DREGIONS=0x41u
                "-DENVS=BLASTER=${blaster_${tname}}" -DEXPECTED=${XSPE_GOLDEN_DIR}/dos_sbout_${tname}.out
                -P ${xspe_tests}/doscmp.cmake)
        list(APPEND dos_sbout_tests dos_sbout_${tname})
    endforeach()
    # the real OPL at 388h (oplhost.c): the SB16's YMF262, the 2.0's YM3812
    set(dos_fmout_in ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/lib/package.lisp ${PROJECT_SOURCE_DIR}/src/lib/util.lisp
        ${PROJECT_SOURCE_DIR}/src/lib/gstruct.lisp ${PROJECT_SOURCE_DIR}/src/lib/hosts.lisp
        ${PROJECT_SOURCE_DIR}/src/lib/audout.lisp ${PROJECT_SOURCE_DIR}/src/run/package.lisp
        ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${xspe_tests}/dos/fmout.lisp)
    foreach(card sb16 sb2.0)
        string(REPLACE "." "" tname ${card})
        add_test(NAME dos_fmout_${tname}
            COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/dos_fmout_${tname}.rsp "-DINPUT=${dos_fmout_in}" -DNAME=fmout -DSOUND=${card} -DREGIONS=0x41u
                "-DENVS=BLASTER=${blaster_${tname}}" -DEXPECTED=${XSPE_GOLDEN_DIR}/dos_fmout_${tname}.out
                -P ${xspe_tests}/doscmp.cmake)
        list(APPEND dos_sbout_tests dos_fmout_${tname})
    endforeach()
    # the same program on a classic GUS (tools/ctil/resolute/dos/gushost.c): 86Box's latches as ULTRASND sets them
    add_test(NAME dos_gusout
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/dos_gusout.rsp "-DINPUT=${dos_sbout_in}" -DNAME=sbout -DSOUND=gus -DREGIONS=0x41u
            "-DENVS=ULTRASND=220,1,1,5,5" -DEXPECTED=${XSPE_GOLDEN_DIR}/dos_gusout.out -P ${xspe_tests}/doscmp.cmake)
    list(APPEND dos_sbout_tests dos_gusout)
    # the same programs built for one card (XSPE_AUDIO_HOST=sb, gus: that card's file alone), and with no audio
    # (none: the output does not open)
    add_test(NAME dos_sbout_sbonly
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/dos_sbout_sbonly.rsp "-DINPUT=${dos_sbout_in}" -DNAME=sbonly -DAUDIO=sb -DSOUND=sb16
            -DREGIONS=0x41u "-DENVS=BLASTER=${blaster_sb16}" -DEXPECTED=${XSPE_GOLDEN_DIR}/dos_sbout_sb16.out
            -P ${xspe_tests}/doscmp.cmake)
    add_test(NAME dos_gusout_gusonly
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/dos_gusout_gusonly.rsp "-DINPUT=${dos_sbout_in}" -DNAME=gusonly -DAUDIO=gus -DSOUND=gus
            -DREGIONS=0x41u "-DENVS=ULTRASND=220,1,1,5,5" -DEXPECTED=${XSPE_GOLDEN_DIR}/dos_gusout.out
            -P ${xspe_tests}/doscmp.cmake)
    add_test(NAME dos_sbout_none
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/dos_sbout_none.rsp "-DINPUT=${dos_sbout_in}" -DNAME=sbnone -DAUDIO=none -DSOUND=sb16
            -DREGIONS=0x41u "-DENVS=BLASTER=${blaster_sb16}" -DEXPECTED=${XSPE_GOLDEN_DIR}/dos_sbout_none.out
            -P ${xspe_tests}/doscmp.cmake)
    list(APPEND dos_sbout_tests dos_sbout_sbonly dos_gusout_gusonly dos_sbout_none dos_hid dos_kbdpath)
    # the screen on the VBE linear framebuffer (tools/ctil/resolute/dos/dosscr.c, CTIL_DOS_VBE; docs/window.md, "The
    # direct display"), 86Box's Bochs VBE card (VBE 2.0, 32 bpp): vbe.lisp's picture stored in place, 86Box's display
    # written once it is shown and compared with it at the places the resolute said (vbeshot.py); one screen, and
    # the DS's two (CTIL_SCREEN_RECTS as src/sys/nds/machine.cmake's) arranged in the one framebuffer
    set(dos_vbe_in ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/lib/package.lisp ${PROJECT_SOURCE_DIR}/src/lib/util.lisp
        ${PROJECT_SOURCE_DIR}/src/lib/gstruct.lisp ${PROJECT_SOURCE_DIR}/src/lib/hosts.lisp
        ${PROJECT_SOURCE_DIR}/src/run/package.lisp ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${xspe_tests}/dos/vbe.lisp)
    set(dos_vbe_check ${XSPE_PYTHON3} ${xspe_tests}/dos/vbeshot.py)
    add_test(NAME dos_vbe_one
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/dos_vbe_one.rsp "-DINPUT=${dos_vbe_in}" -DNAME=vbeone "-DCFLAGS=-DCTIL_DOS_VBE"
            -DGFX=bochs_svga "-DSHOT_AFTER=vbe: shown" "-DCHECK=${dos_vbe_check}"
            -DEXPECTED=${XSPE_GOLDEN_DIR}/dos_vbe_one.out -P ${xspe_tests}/doscmp.cmake)
    add_test(NAME dos_vbe_two
        COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/dos_vbe_two.rsp "-DINPUT=${dos_vbe_in}" -DNAME=vbetwo -DARGS=two
            "-DCFLAGS=-DCTIL_DOS_VBE;-DCTIL_SCREENS=2;-DCTIL_SCREEN_RECTS={0,0,256,192},{0,192,256,192}"
            -DGFX=bochs_svga "-DSHOT_AFTER=vbe: shown" "-DCHECK=${dos_vbe_check}"
            -DEXPECTED=${XSPE_GOLDEN_DIR}/dos_vbe_two.out -P ${xspe_tests}/doscmp.cmake)
    list(APPEND dos_sbout_tests dos_vbe_one dos_vbe_two)
    # a chip build's audio (XSPE_AUDIO_HOST, tools/ctil/resolute/dos/synhost.c): an opl2 build on an AdLib alone, an
    # opl3 build on the SB16's OPL3 and refused on an AdLib, a speaker build with no card
    foreach(t opl2:opl2:adlib opl3:opl3:sb16 opl3ad:opl3:adlib spkr:speaker:)
        string(REPLACE ":" ";" t ${t})
        list(GET t 0 tname)
        list(GET t 1 host)
        list(GET t 2 card)
        string(REPLACE "speaker" "spkr" model ${host})
        set(dos_synout_in ${XSPE_CORE} ${xspe_tests}/lib/aud${model}.lisp ${PROJECT_SOURCE_DIR}/src/lib/package.lisp
            ${PROJECT_SOURCE_DIR}/src/lib/util.lisp ${PROJECT_SOURCE_DIR}/src/lib/gstruct.lisp
            ${PROJECT_SOURCE_DIR}/src/lib/hosts.lisp ${PROJECT_SOURCE_DIR}/src/lib/audout.lisp
            ${PROJECT_SOURCE_DIR}/src/lib/synchip.lisp ${PROJECT_SOURCE_DIR}/src/lib/synth.lisp
            ${PROJECT_SOURCE_DIR}/src/run/package.lisp ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${xspe_tests}/dos/synout.lisp)
        if(card)
            set(sound -DSOUND=${card} "-DENVS=BLASTER=${blaster_sb16}")
        else()
            set(sound)
        endif()
        add_test(NAME dos_synout_${tname}
            COMMAND ${CMAKE_COMMAND} ${dos_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/dos_synout_${tname}.rsp "-DINPUT=${dos_synout_in}" -DNAME=so${tname} -DAUDIO=${host}
                ${sound} -DREGIONS=0x41u -DEXPECTED=${XSPE_GOLDEN_DIR}/dos_synout_${tname}.out -P ${xspe_tests}/doscmp.cmake)
        list(APPEND dos_sbout_tests dos_synout_${tname})
    endforeach()
    # one 86Box at a time: they share the data disk's lock and the machine is slow
    set_tests_properties(dos_hello dos_clock lower_x87_dos lower_fltdiff_dos lower_hostmem_dos lower_fmalias_dos dos_vdcard
        ${dos_sbout_tests}
    PROPERTIES
        LABELS "golden;dos" TIMEOUT 1200 RESOURCE_LOCK xspe_86box)
endif()

# The game run of a DOS build (XSPE_PLATFORM=dos) of the N64: the cartridge XSPE_TEST_N64_ROM booted in
# 86Box on the 486 (16 MiB, 64 MiB for the recompiler's block table in a build with it: the default on
# IA-32; the Voodoo2 showing the frames), 60 frames, the run's lines, the ms a
# frame and the last frame's hash (tools/dosload/bench.py). The DOS builds are measured in hle
# (XSPE_MODE=hle, the machine's default).
if(XSPE_PLATFORM STREQUAL "dos" AND XSPE_MACHINE STREQUAL "n64" AND TARGET ${XSPE_PREFIX} AND XSPE_TEST_N64_ROM_GIVEN
        AND XSPE_86BOX_GIVEN AND XSPE_86BOX_ROMS_GIVEN AND XSPE_FREEDOS_ZIP_GIVEN AND XSPE_DOSLOAD AND XSPE_PYTHON3)
    if(NOT XSPE_MODE STREQUAL "hle")
        message(STATUS "gamerun_n64_dos: XSPE_MODE=${XSPE_MODE}; the DOS game run is measured in hle")
    endif()
    if(XSPE_MACHINE_INTERP)
        set(xspe_n64_dos_kib 16384)
    else()
        set(xspe_n64_dos_kib 65536)
    endif()
    add_custom_target(gamerun_n64_dos
        COMMAND ${CMAKE_COMMAND} -E env XSPE_86BOX=${XSPE_86BOX} XSPE_86BOX_ROMS=${XSPE_86BOX_ROMS}
            FREEDOS_ZIP=${XSPE_FREEDOS_ZIP} XSPE_DOS_CACHE=${XSPE_DOS_CACHE}
            ${XSPE_PYTHON3} ${PROJECT_SOURCE_DIR}/tools/dosload/bench.py --loader ${XSPE_DOSLOAD}
            --mem ${xspe_n64_dos_kib} -o ${CMAKE_BINARY_DIR}/gamerun_n64_dos $<TARGET_FILE:${XSPE_PREFIX}> ${XSPE_TEST_N64_ROM} 60
        DEPENDS ${XSPE_PREFIX} dosload USES_TERMINAL VERBATIM)
endif()

# A DOS kit for each chip XSPE_AUDIO_HOST may name (tests/doskit.cmake: configured and built in its own folder,
# the N64's interpreted hle build): it links with that chip's host alone. Long (a kit build each): label
# kit. XSPE_KIT_GATE: a command that holds a build slot (a kit build takes GBs).
set(XSPE_KIT_GATE "" CACHE STRING "a command (a list) the per-option kit builds run under, to limit how many run at once")
find_program(XSPE_CLANG clang)
find_program(XSPE_DOSKIT_LLD NAMES ld.lld ld.lld-19 ld.lld-18)
if(XSPE_CLANG AND XSPE_DOSKIT_LLD AND EXISTS /usr/lib32/libcompiler_rt.a)
    foreach(host opl2 opl3 speaker)
        add_test(NAME doskit_${host}
            COMMAND ${CMAKE_COMMAND} -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${CMAKE_BINARY_DIR}/doskit/${host}
                -DAUDIO=${host} -DCC=${XSPE_CLANG} "-DGATE=${XSPE_KIT_GATE}" -P ${xspe_tests}/doskit.cmake)
        set_tests_properties(doskit_${host} PROPERTIES LABELS "kit;dos" TIMEOUT 7200)
    endforeach()
endif()
