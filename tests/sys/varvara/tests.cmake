# SPDX-License-Identifier: GPL-3.0-or-later
# The Varvara computer (src/sys/varvara), in a build of it (XSPE_MACHINE=varvara). Each
# test's ROM is assembled at test time by src/isa/uxn/asm.lisp (rom.lisp, a fixture), then
# run by the kit, its output, errors and exit status checked by run.cmake:
#  - varvara_hello: Console/write and error, the debug ports, System/debug's stacks, the
#    exit status of System/state #85 (5);
#  - varvara_echo_args, varvara_echo_in: the console's events, from arguments (types 2, 3
#    and 4, after type 1 at boot) and from --input (type 1, then the end, type 4);
#  - varvara_files: a file written, appended to, read back, stat'ed, its directory listed,
#    the file deleted, a missing file read (in a fresh folder of the build);
#  - varvara_draw: the palette, a resize, fills, pixels, 1- and 2-bit sprites with auto,
#    flips, blends and a negative position, the screen's vector to the halt; the frame's
#    hash, the picture checked by eye against a trace by hand of [UXN11]'s rules.
# From XSPE_UXN_CACHE (tests/isa/uxn/fetch.sh, [UXN11]'s tests, not in git), where there:
# varvara_u_opctest, _console, _system, _datetime (with --deterministic: 2026-01-01),
# _file and the frame hashes of _screen, _screen.auto, _screen.pixel and _screen.bounds
# (each picture checked by eye: its program says what it should look like).
if(XSPE_MACHINE STREQUAL "varvara")
    # the Screen's instructions (src/isa/uxnscreen) against the same drawn by hand (tests/isa/uxnscreen)
    xspe_eval_test(varvara_screen ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_UXN} ${XSPE_UXNSCREEN} ${XSPE_VARVARA}
        ${PROJECT_SOURCE_DIR}/tests/isa/uxnscreen/before.lisp ${PROJECT_SOURCE_DIR}/tests/isa/uxnscreen/draw.lisp)
endif()

if(XSPE_MACHINE STREQUAL "varvara" AND TARGET ${XSPE_PREFIX})
    set(vv_t ${CMAKE_CURRENT_LIST_DIR})
    set(vv_b ${CMAKE_CURRENT_BINARY_DIR}/varvara)
    set(vv_kit $<TARGET_FILE:${XSPE_PREFIX}> --no-gpu --deterministic --log 0)

    # varvara_rom(NAME TAL): the fixture varvara_rom_NAME assembles TAL to vv_b/NAME.rom
    function(varvara_rom name tal)
        add_test(NAME varvara_rom_${name}
            COMMAND $<TARGET_FILE:ctil> --set tal=${tal} --set rom=${vv_b}/${name}.rom
                --eval ${xspe_ctil_cache_args} ${XSPE_CORE} ${XSPE_UXN} ${vv_t}/rom.lisp)
        set_tests_properties(varvara_rom_${name} PROPERTIES FIXTURES_SETUP varvara_rom_${name})
    endfunction()
    # varvara_run(TEST ROM ARGS...): the kit on vv_b/ROM.rom checked against vv_t/TEST.out
    function(varvara_run test rom)
        string(REPLACE ";" "|" args "${vv_kit};${vv_b}/${rom}.rom;${ARGN}")
        add_test(NAME varvara_${test}
            COMMAND ${CMAKE_COMMAND} "-DKIT=${args}" -DNAME=${test} -DDIR=${vv_t}
                -DWORK=${vv_b}/work_${test} -P ${vv_t}/run.cmake)
        set_tests_properties(varvara_${test} PROPERTIES FIXTURES_REQUIRED varvara_rom_${rom} TIMEOUT 60)
    endfunction()

    file(MAKE_DIRECTORY ${vv_b})
    foreach(t hello echo files draw)
        varvara_rom(${t} ${vv_t}/${t}.tal)
    endforeach()
    varvara_run(hello hello)
    varvara_run(echo_args echo -- ab c)
    varvara_run(echo_in echo --input ${vv_t}/echo_in.txt)
    varvara_run(files files)
    varvara_run(draw draw --frame-hash 3)

    if(EXISTS ${XSPE_UXN_CACHE}/opctest.tal)
        foreach(t opctest console system datetime file screen screen.auto screen.pixel screen.bounds)
            if(EXISTS ${XSPE_UXN_CACHE}/${t}.tal)
                varvara_rom(u_${t} ${XSPE_UXN_CACHE}/${t}.tal)
            endif()
        endforeach()
        file(WRITE ${vv_b}/u_console_in.txt "ghi")
        varvara_run(u_opctest u_opctest)
        varvara_run(u_console u_console --input ${vv_b}/u_console_in.txt -- abc def)
        varvara_run(u_system u_system)
        varvara_run(u_datetime u_datetime)
        varvara_run(u_file u_file)
        foreach(t screen screen.auto screen.pixel screen.bounds)
            varvara_run(u_${t} u_${t} --frames 1 --frame-hash 1)
        endforeach()
    endif()
endif()

# C on Uxn (src/isel/aot.lisp + src/isel/uxn.lisp), where xcc is built: each program lowered by xcc to the
# bitcode at #0200 (--base 0x200), by aot.lisp + uxn.lisp to Uxntal (gen.lisp: tests/isel/uxn/NAME.tal in
# the build, readable) and by src/isa/uxn/asm.lisp to a ROM (rom.lisp), at build time; the
# kit's run compared with the native build's output (cc_uxn_<name>, same.cmake):
# tests/isel/sq/hello.c, sqvm.c and edge.c (SUBLEQ's programs: arithmetic, calls through a
# table, a SUBLEQ interpreter, the operations at their edges) and tests/isel/uxn/ops.c (each
# operation at its edges in hex). float.c: its float words refused, named in the header and a
# trap when one runs (cc_uxn_float0, cc_uxn_float1: the message and the exit status 127).
# varvara_cbcuxn_stats: the lowering's counts of hello.c.
if(XSPE_MACHINE STREQUAL "varvara" AND TARGET ${XSPE_PREFIX} AND XSPE_BUILD_XCC AND TARGET xcc)
    set(cu_t ${PROJECT_SOURCE_DIR}/tests/isel/uxn)
    set(cu_b ${CMAKE_CURRENT_BINARY_DIR}/uxn)
    set(cu_lisp ${XSPE_CORE} ${XSPE_UXN} ${XSPE_CBC} ${XSPE_ISEL_CORE}
        ${PROJECT_SOURCE_DIR}/src/isel/aot.lisp ${PROJECT_SOURCE_DIR}/src/isel/uxn.lisp)
    file(MAKE_DIRECTORY ${cu_b})
    # cu_rom(NAME SOURCE ARG): xcc, cbcuxn and the assembler: cu_b/NAME.tal and cu_b/NAME.rom
    function(cu_rom name src arg)
        set(img ${cu_b}/${name}.lisp)
        add_custom_command(OUTPUT ${img}
            COMMAND xcc --base 0x200 --lisp -o ${img} ${src}
            DEPENDS xcc ${src}
            COMMENT "xcc: ${name} as bitcode at #0200" VERBATIM)
        add_custom_command(OUTPUT ${cu_b}/${name}.tal
            COMMAND ctil --set arg=${arg} --set name=${name} --eval ${cu_lisp} ${img} ${cu_t}/gen.lisp
                > ${cu_b}/${name}.tal
            DEPENDS ctil ${cu_lisp} ${img} ${cu_t}/gen.lisp
            COMMENT "cbcuxn: ${name} as Uxntal")
        add_custom_command(OUTPUT ${cu_b}/${name}.rom
            COMMAND ctil --set tal=${cu_b}/${name}.tal --set rom=${cu_b}/${name}.rom
                --eval ${cu_lisp} ${cu_t}/rom.lisp
            DEPENDS ctil ${cu_lisp} ${cu_b}/${name}.tal ${cu_t}/rom.lisp
            COMMENT "uxnasm: ${name}.tal as a ROM")
        add_custom_target(uxn_${name}_rom ALL DEPENDS ${cu_b}/${name}.rom)
    endfunction()
    foreach(prog_arg sq/hello:10 sq/sqvm:100000 sq/edge:0 uxn/ops:7)
        string(REGEX MATCH "^([a-z]+)/([a-z]+):([0-9]+)$" m ${prog_arg})
        set(dir ${CMAKE_MATCH_1})
        set(prog ${CMAKE_MATCH_2})
        set(arg ${CMAKE_MATCH_3})
        cu_rom(${prog} ${PROJECT_SOURCE_DIR}/tests/isel/${dir}/${prog}.c ${arg})
        add_executable(uxn_${prog}_native ${PROJECT_SOURCE_DIR}/tests/isel/${dir}/${prog}.c)
        target_compile_definitions(uxn_${prog}_native PRIVATE ARG=${arg})
        add_test(NAME cc_uxn_${prog}
            COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> -DROM=${cu_b}/${prog}.rom
                -DNATIVE=$<TARGET_FILE:uxn_${prog}_native> -P ${cu_t}/same.cmake)
        set_tests_properties(cc_uxn_${prog} PROPERTIES TIMEOUT 120)
    endforeach()
    foreach(arg 0 1)
        cu_rom(float${arg} ${cu_t}/float.c ${arg})
        add_test(NAME cc_uxn_float${arg}
            COMMAND ${CMAKE_COMMAND} "-DKIT=$<TARGET_FILE:${XSPE_PREFIX}>|--no-gpu|--deterministic|--log|0|${cu_b}/float${arg}.rom"
                -DNAME=float${arg} -DDIR=${cu_t} -P ${vv_t}/run.cmake)
    endforeach()
    xspe_eval_test(varvara_cbcuxn_stats ${cu_lisp} ${cu_b}/hello.lisp ${cu_t}/stats.lisp)
endif()
