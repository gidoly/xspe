# SPDX-License-Identifier: GPL-3.0-or-later
# The PPU recompiler (src/rec): emitters against their isel plans, and
# recompiled runs (the C ctil emits, whose blocks are real x86-64) against
# golden output (under XSPE_ECL_ORACLE also against ECL, which interprets).
# Only for a build whose CPU host has a recompiler (XSPE_REC, docs/isa.md)
# and whose guest is the PPU (the Vita's recompiler build has the AArch32
# guest's glue in XSPE_REC, which these tests do not load).
# The VR4300 recompiled onto IA-32 (src/rec/mips.lisp, mipsi386m.lisp) against its interpreter, in any build: lowered
# to C with -m32 -march=i486 where the compiler can (XSPE_HAVE_I486, tests/CMakeLists.txt), so the blocks
# are i486 code; the machine's part is tests/rec/vrn64.lisp's
if(NOT DEFINED XSPE_HAVE_I486)
    message(FATAL_ERROR "XSPE_HAVE_I486 is not defined: its check (tests/CMakeLists.txt, check_c_source_runs) must run before the i486 tests read it")
endif()
if(XSPE_HAVE_I486)
    xspe_mips_files(rec_vr vr4300 ON)
    i386_files(rec_vr_i386 i486 ${PROJECT_SOURCE_DIR}/tests/isa/i386/feat0.lisp)
    set(rec_vr_lisp ${XSPE_CORE} ${rec_vr} ${CMAKE_CURRENT_LIST_DIR}/vrn64.lisp ${rec_vr_i386}
        ${PROJECT_SOURCE_DIR}/src/isa/i386/cost/i486.lisp ${PROJECT_SOURCE_DIR}/src/isa/i386/cost.lisp
        ${XSPE_ISEL_CORE} ${XSPE_ISEL_I386} ${XSPE_ISEL_MIPSI386})
    foreach(f package regmap mipsi386m hosts emit vec space gen block mips)
        list(APPEND rec_vr_lisp ${PROJECT_SOURCE_DIR}/src/rec/${f}.lisp)
    endforeach()
    string(REPLACE ";" "\\;" rec_vr_cc "-DCC=${CMAKE_C_COMPILER};-m32;-march=i486")
    add_test(NAME rec_vr4300_i486
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${rec_vr_cc}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DOUT=${CMAKE_CURRENT_BINARY_DIR}/lower
            "-DINPUT=${rec_vr_lisp};${CMAKE_CURRENT_LIST_DIR}/vrdiff.lisp" -DNAME=rec_vr4300_i486
            -DEXPECTED=${XSPE_GOLDEN_DIR}/rec_vr4300_i486.out -P ${PROJECT_SOURCE_DIR}/tests/lowcmp.cmake)
    set_tests_properties(rec_vr4300_i486 PROPERTIES LABELS golden)
endif()
# The VR4300 recompiled onto x86-64 (src/rec/mips.lisp, mipsx86m.lisp) against its interpreter, the same
# programs (vrdiff.lisp), in any build on an x86-64 machine: the blocks are x86-64 code
if(CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64|amd64)$")
    xspe_mips_files(rec_vr vr4300 ON)
    set(rec_vr_x86_lisp ${XSPE_CORE} ${rec_vr} ${CMAKE_CURRENT_LIST_DIR}/vrn64.lisp ${XSPE_X86}
        ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86} ${XSPE_ISEL_MIPSX86})
    foreach(f package regmap mipsx86m hosts emit vec space gen block mips)
        list(APPEND rec_vr_x86_lisp ${PROJECT_SOURCE_DIR}/src/rec/${f}.lisp)
    endforeach()
    add_test(NAME rec_vr4300_x86
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DOUT=${CMAKE_CURRENT_BINARY_DIR}/lower
            "-DINPUT=${rec_vr_x86_lisp};${CMAKE_CURRENT_LIST_DIR}/vrdiff.lisp" -DNAME=rec_vr4300_x86
            -DEXPECTED=${XSPE_GOLDEN_DIR}/rec_vr4300_x86.out -P ${PROJECT_SOURCE_DIR}/tests/lowcmp.cmake)
    set_tests_properties(rec_vr4300_x86 PROPERTIES LABELS golden)
endif()

if(NOT XSPE_REC OR NOT "ppc" IN_LIST XSPE_GUESTS)
    return()
endif()
set(rec_t ${CMAKE_CURRENT_LIST_DIR})
set(rec_lisp ${XSPE_CORE} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_SPIRV} ${XSPE_X86} ${XSPE_ISEL_CORE} ${XSPE_ISEL_SPV} ${XSPE_ISEL_SPUSPV} ${XSPE_ISEL_X86} ${XSPE_ISEL_PPCX86} ${XSPE_ISEL_SPUX86} ${isel_ppu_plans} ${XSPE_REC})
xspe_eval_test(rec_enc ${rec_lisp} ${rec_t}/enc.lisp)
# each SPU instruction's price on the CPU host and on the GPU, and programs
# priced whole at a job chain's parallelism (place.lisp), in the
# pinned selection: the prices are the same on any building CPU
xspe_eval_test(rec_place ${rec_lisp} ${rec_t}/place.lisp)
# the tests below run the recompiled code: the build's own x86 selection
# (its cost model, the building CPU's features; tests/CMakeLists.txt), and
# so the kit's plans, searched once per build (cmake/kit.cmake), when the
# build makes them
set(rec_plans)
set(rec_build)
if(kit_plans)
    set(rec_plans ${kit_plans})
    # the kit's plans are searched in the build's selection (its mode: an hle build leaves FPSCR's flags
    # out of the float instructions, which its plans then compute alone): the interpreter they run against reads it too
    set(rec_build ${XSPE_BUILD_LISP})
endif()
# what the kit loads before the recompiler: the plans it makes ahead, then src/isel/recplans.lisp, which keeps
# them and searches the SPU's
set(rec_isel ${XSPE_CORE} ${rec_build} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_SPIRV} ${XSPE_X86_BUILD} ${XSPE_ISEL_CORE} ${XSPE_ISEL_SPV} ${XSPE_ISEL_SPUSPV} ${XSPE_ISEL_X86} ${XSPE_ISEL_PPCX86} ${XSPE_ISEL_SPUX86} ${rec_plans} ${XSPE_ISEL_RECPLANS})
set(rec_lisp ${rec_isel} ${XSPE_REC})
# the plans recplans.lisp keeps, which the recompiler's call takes as they are, with no second search
if(XSPE_ISEL_RECPLANS)
    xspe_eval_test(rec_recplans ${rec_isel} ${rec_t}/recplans.lisp)
endif()
xspe_lower_run(rec_diff rec_diff ${rec_lisp} ${rec_t}/diff.lisp)
# four host threads run one program's blocks at once, translating them as they meet them
xspe_lower_run(rec_threads rec_threads ${rec_lisp} ${rec_t}/threads.lisp ${rec_t}/threads.h ${rec_t}/threads.c)
# 128-bit operands and a declared space in recompiled code: every SPU instruction isel covers on the
# x86-64 table, emitted from its plan and run against the interpreter (the recompiler's core with the
# test's own SPU glue: the build's PowerPC pair is not in it)
set(rec_core ${PROJECT_SOURCE_DIR}/src/rec)
set(rec_spu ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86} ${XSPE_ISEL_SPUX86} ${rec_core}/package.lisp ${rec_core}/regmap.lisp
    ${rec_t}/spuvecm.lisp ${rec_core}/hosts.lisp ${rec_core}/emit.lisp ${rec_core}/vec.lisp ${rec_core}/space.lisp
    ${rec_core}/gen.lisp ${rec_core}/guest.lisp ${rec_t}/spuglue.lisp)
xspe_lower_run(rec_spuvec rec_spuvec ${XSPE_CORE} ${XSPE_SPU} ${XSPE_X86_BUILD} ${rec_spu} ${rec_t}/spuvec.lisp)
# the same emitters' bytes decoded and compared with their plans' forms
# the same on the single-precision instructions alone, in an hle build (no FPSCR flags): fm, fa and fs
# and fma on random states and on every pair of edge lanes, with squares and a result over an operand
set(rec_spuf_search ${XSPE_CORE} ${CMAKE_CURRENT_LIST_DIR}/../isa/spu/hlebuild.lisp ${XSPE_SPU} ${XSPE_X86_BUILD}
    ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86} ${XSPE_ISEL_SPUX86} ${rec_t}/spufloat.lisp)
xspe_lower_run(rec_spuvecf rec_spuvecf ${rec_spuf_search}
    ${rec_core}/package.lisp ${rec_core}/regmap.lisp ${rec_t}/spuvecm.lisp ${rec_core}/hosts.lisp
    ${rec_core}/emit.lisp ${rec_core}/vec.lisp ${rec_core}/space.lisp ${rec_core}/gen.lisp ${rec_core}/guest.lisp
    ${rec_t}/spuglue.lisp ${rec_t}/spuvec.lisp)
# its search (spufloat.lisp, PAIR-SEARCH) in XSPE_CTIL_WORKERS workers: the fixture rec_spuvecf_search reads the
# same files up to it and keeps the plans in the build's search cache, where the test reads them; with no cache
# the test searches in the workers itself
if(xspe_search_cache)
    add_test(NAME rec_spuvecf_search COMMAND $<TARGET_FILE:ctil> --eval ${rec_spuf_search})
    set_tests_properties(rec_spuvecf_search PROPERTIES FIXTURES_SETUP rec_spuvecf_search
        PROCESSORS ${XSPE_CTIL_WORKERS} ENVIRONMENT CTIL_WORKERS=${XSPE_CTIL_WORKERS})
    set_tests_properties(rec_spuvecf PROPERTIES FIXTURES_REQUIRED rec_spuvecf_search)
else()
    set_tests_properties(rec_spuvecf PROPERTIES PROCESSORS ${XSPE_CTIL_WORKERS}
        ENVIRONMENT CTIL_WORKERS=${XSPE_CTIL_WORKERS})
endif()
# the same on the double-precision instructions alone, in an hle build: each on every pair of edge doublewords,
# to nearest natively and, the arithmetic, with the FPSCR's modes toward zero (the seed's test, the interpreter); the
# model with the optional compares and dftsv (pxc8i), so that theirs are proved too
set(rec_spud_search ${XSPE_CORE} ${CMAKE_CURRENT_LIST_DIR}/../isa/spu/hlebuild.lisp ${XSPE_SPU_PXC8I} ${XSPE_X86_BUILD}
    ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86} ${XSPE_ISEL_SPUX86} ${rec_t}/spudouble.lisp)
xspe_lower_run(rec_spuvecd rec_spuvecd ${rec_spud_search}
    ${rec_core}/package.lisp ${rec_core}/regmap.lisp ${rec_t}/spuvecm.lisp ${rec_core}/hosts.lisp
    ${rec_core}/emit.lisp ${rec_core}/vec.lisp ${rec_core}/space.lisp ${rec_core}/gen.lisp ${rec_core}/guest.lisp
    ${rec_t}/spuglue.lisp ${rec_t}/spuvec.lisp)
if(xspe_search_cache)
    add_test(NAME rec_spuvecd_search COMMAND $<TARGET_FILE:ctil> --eval ${rec_spud_search})
    set_tests_properties(rec_spuvecd_search PROPERTIES FIXTURES_SETUP rec_spuvecd_search
        PROCESSORS ${XSPE_CTIL_WORKERS} ENVIRONMENT CTIL_WORKERS=${XSPE_CTIL_WORKERS})
    set_tests_properties(rec_spuvecd PROPERTIES FIXTURES_REQUIRED rec_spuvecd_search)
else()
    set_tests_properties(rec_spuvecd PROPERTIES PROCESSORS ${XSPE_CTIL_WORKERS}
        ENVIRONMENT CTIL_WORKERS=${XSPE_CTIL_WORKERS})
endif()
xspe_eval_test(rec_spuenc ${XSPE_CORE} ${XSPE_SPU} ${XSPE_X86} ${rec_spu} ${rec_t}/spuenc.lisp)
# SPU channel call lowering (rdch, wrch, rchcnt) through spux86.lisp: decode, block formation,
# stall/resume, outbound mbox, MFC DMA, halt, and lockstep checks against the interpreter
set(rec_spu_full ${XSPE_CORE} ${XSPE_SPU} ${XSPE_X86}
    ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86} ${XSPE_ISEL_SPUX86}
    ${rec_core}/package.lisp ${rec_core}/regmap.lisp ${rec_core}/spux86m.lisp
    ${rec_core}/hosts.lisp ${rec_core}/emit.lisp ${rec_core}/vec.lisp ${rec_core}/space.lisp
    ${rec_core}/gen.lisp ${rec_core}/block.lisp ${rec_core}/lcode.lisp
    ${rec_core}/guest.lisp ${rec_core}/place.lisp ${rec_core}/spux86.lisp)
xspe_eval_test(rec_spuchan ${rec_spu_full} ${rec_t}/spuchan.lisp)
# a full constant pool stops the run with its counts
xspe_eval_test(rec_poolfull ${XSPE_CORE} ${XSPE_SPU} ${XSPE_X86} ${XSPE_ISEL_CORE} ${rec_core}/package.lisp
    ${rec_core}/regmap.lisp ${rec_t}/spuvecm.lisp ${rec_core}/hosts.lisp ${rec_core}/emit.lisp ${rec_core}/vec.lisp
    ${rec_core}/space.lisp ${rec_t}/poolfull.lisp)
xspe_eval_test(rec_poolreads ${XSPE_CORE} ${XSPE_SPU} ${XSPE_X86} ${XSPE_ISEL_CORE} ${rec_core}/package.lisp
    ${rec_core}/regmap.lisp ${rec_t}/spuvecm.lisp ${rec_core}/hosts.lisp ${rec_core}/emit.lisp ${rec_core}/vec.lisp
    ${rec_core}/space.lisp ${rec_t}/poolreads.lisp)
# a covered instruction the map cannot hold says so, with the numbers
xspe_eval_test(rec_unfit ${XSPE_CORE} ${XSPE_SPU} ${XSPE_X86} ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86} ${rec_core}/package.lisp
    ${rec_core}/regmap.lisp ${rec_t}/unfitm.lisp ${rec_core}/hosts.lisp ${rec_core}/emit.lisp ${rec_core}/vec.lisp
    ${rec_core}/space.lisp ${rec_core}/gen.lisp ${rec_t}/unfit.lisp)
# how the emitter computes a variant's plans: the subplans it computes once, the order of the operands and the
# writes, no read of guest memory made twice
xspe_eval_test(rec_plans ${XSPE_CORE} ${XSPE_PPC} ${XSPE_X86} ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86} ${rec_core}/package.lisp
    ${rec_core}/regmap.lisp ${rec_core}/ppcx86m.lisp ${rec_core}/hosts.lisp ${rec_core}/emit.lisp ${rec_core}/vec.lisp
    ${rec_core}/space.lisp ${rec_core}/gen.lisp ${rec_t}/plans.lisp)
# which operands of a form may be read from the pool
xspe_eval_test(rec_poolops ${XSPE_CORE} ${XSPE_SPU} ${XSPE_X86} ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86} ${rec_core}/package.lisp
    ${rec_core}/regmap.lisp ${rec_t}/spuvecm.lisp ${rec_core}/hosts.lisp ${rec_core}/emit.lisp ${rec_core}/vec.lisp
    ${rec_core}/space.lisp ${rec_core}/gen.lisp ${rec_t}/poolops.lisp)
# a second guest's map that differs in a shared role: refused, both said
xspe_eval_test(rec_regmapmix ${rec_lisp} ${rec_t}/regmapmix.lisp)
# the vector scratch, all sixteen XMM registers, shared by the build's guests
xspe_eval_test(rec_regmapvec ${rec_lisp} ${rec_t}/regmapvec.lisp)

# the real disc (tests/sys/ps3/loader/tests.cmake's XSPE_TEST_DISC), compiled,
# interpreted and recompiled: both runs must end alike. A game run
# (gamerun_rec_disc), not a test, so the suite runs anywhere
include(${PROJECT_SOURCE_DIR}/tests/input.cmake)
xspe_test_input(XSPE_TEST_DISC FILEPATH "a PS3 disc image the game runs gamerun_kit_disc and gamerun_rec_disc boot" gamerun_rec_disc)
if(XSPE_TEST_DISC_GIVEN)
add_custom_target(gamerun_rec_disc
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DOUT=${CMAKE_CURRENT_BINARY_DIR}/disc
        "-DDISC=${XSPE_TEST_DISC}"
        "-DINPUT=${XSPE_CORE};${XSPE_LIB};${XSPE_PPC};${XSPE_SPU};${XSPE_SPIRV};${XSPE_X86_BUILD};${XSPE_RSX};${XSPE_LV2};${XSPE_LOADER};${XSPE_ISEL_CORE};${XSPE_ISEL_SPV};${XSPE_ISEL_SPUSPV};${XSPE_ISEL_X86};${XSPE_ISEL_PPCX86};${XSPE_ISEL_SPUX86};${rec_plans};${XSPE_REC};${rec_t}/disc.lisp"
        -P ${rec_t}/disc.cmake
    DEPENDS ctil USES_TERMINAL VERBATIM)
endif()

# the speed of recompiled code against the interpreter's: a target, not a test (`ninja rec_bench`), as nothing
# compares its times and its check, the end state recompiled against interpreted, is rec_diff's on more
# programs. It prints its times and fails when a loop ends in another state ("DIFFER"); it reads the build's
# search cache as the rec tests do
add_custom_target(rec_bench
    COMMAND ${CMAKE_COMMAND} -E env CTIL_WORKERS=${XSPE_CTIL_WORKERS} XSPE_SEARCH_CACHE=${xspe_search_cache}
        ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DOUT=${CMAKE_CURRENT_BINARY_DIR}/bench
        "-DINPUT=${rec_lisp};${rec_t}/bench.lisp" -P ${rec_t}/bench.cmake
    DEPENDS ctil USES_TERMINAL VERBATIM)
# ... and its script's failure: a program that says DIFFER
add_test(NAME rec_bench_differ
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DOUT=${CMAKE_CURRENT_BINARY_DIR}/benchdiffer
        "-DINPUT=${XSPE_CORE};${rec_t}/benchdiffer.lisp" -P ${rec_t}/bench.cmake)
set_tests_properties(rec_bench_differ PROPERTIES PASS_REGULAR_EXPRESSION "the benchmark failed \\(0\\)")

# blocks of code in a guest's own memory (lcode.lisp), found by content, on
# SPU local stores: jobs loaded over each other, writes told and not told
xspe_lower_run(rec_lcode rec_lcode ${rec_lisp} ${rec_t}/lcode.lisp)
# the same table found, filled and written by four host threads at once
xspe_lower_run(rec_lcode_threads rec_lcode_threads ${rec_lisp} ${rec_t}/lcodethreads.lisp ${rec_t}/threads.h ${rec_t}/threads.c)
# fewer instances in the table than the machine runs: refused, both counts said
xspe_eval_test(rec_lcodemach ${rec_lisp} ${rec_t}/lcodemach.lisp)
# the SPU recompiled (spux86.lisp) against interpreted: every slot of the
# state after each program, and each block in lockstep
xspe_lower_run(rec_spudiff rec_spudiff ${rec_lisp} ${rec_t}/spudiff.lisp)
# SPU block links survive writes to other pages and break on writes to either page of their target
xspe_lower_run(rec_spupagelinks rec_spupagelinks ${rec_lisp} ${rec_t}/spupagelinks.lisp)
# four SPUs' blocks run, translated and found by content on four host threads at once
xspe_lower_run(rec_sputhreads rec_sputhreads ${rec_lisp} ${rec_t}/sputhreads.lisp ${rec_t}/threads.h ${rec_t}/threads.c)

# the SPU plan search these tests share (src/isel/recplans.lisp's, or src/rec/spux86.lisp's define-rec-guest
# in a build without it), once a run: searched in XSPE_CTIL_WORKERS workers and kept in the build's search
# cache (docs/isel.md, "The search cache"), where each test's own search reads it. With no cache each test
# searches by itself
if(xspe_search_cache)
    if(XSPE_ISEL_RECPLANS)
        add_test(NAME rec_search COMMAND $<TARGET_FILE:ctil> --eval ${rec_isel})
        set_tests_properties(rec_recplans PROPERTIES FIXTURES_REQUIRED rec_search)
    else()
        add_test(NAME rec_search COMMAND $<TARGET_FILE:ctil> --eval ${rec_lisp})
    endif()
    set_tests_properties(rec_search PROPERTIES FIXTURES_SETUP rec_search PROCESSORS ${XSPE_CTIL_WORKERS}
        ENVIRONMENT CTIL_WORKERS=${XSPE_CTIL_WORKERS})
    set_tests_properties(rec_diff rec_threads rec_regmapmix rec_regmapvec rec_lcode rec_lcode_threads
        rec_lcodemach rec_place rec_spudiff rec_spupagelinks rec_sputhreads PROPERTIES FIXTURES_REQUIRED rec_search)
endif()
