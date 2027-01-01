# SPDX-License-Identifier: GPL-3.0-or-later
# The PS1 machine (src/sys/ps1), in a build of it (XSPE_MACHINE=ps1: its
# CPU accesses go through its memory map, src/isa/mips/bus.lisp): the
# devices on hand-made cases (ps1_dev), the MDEC against xps1emu's
# (ps1_mdecdiff), and a real disc in the emulator
# binary (ps1_disc, label disc, XSPE_TEST_PS1_CUE's .cue, not registered when
# empty): booted by the HLE BIOS, run headless and deterministic, the
# hashes of its displayed frames against ps1_disc.out; ps1_game the same
# into the first stage with a pad script (game.pad); ps1_game_raster the
# same with the primitives drawn on Vulkan too, VRAM compared.
if(XSPE_MACHINE STREQUAL "ps1")
    set(ps1_t ${CMAKE_CURRENT_LIST_DIR})
    set(ps1_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_MIPS} ${XSPE_PSXGPU} ${XSPE_RCNT} ${XSPE_DEV_AUDIO_SPU} ${XSPE_PS1})
    xspe_eval_test(ps1_dev ${ps1_lisp} ${ps1_t}/dev.lisp)
    # the pad's solve onto the abstract HID state, its transform proved (hidpad.lisp)
    xspe_eval_test(ps1_hidpad ${ps1_lisp} ${XSPE_HID_PROVE} ${ps1_t}/hidpad.lisp)
    # A PS-X EXE assembled from the CPU and GPU descriptions, compared at two VBlanks.
    if(TARGET ${XSPE_PREFIX} AND (XSPE_GPU_HAS_VK OR "mtl" IN_LIST XSPE_GPU_ISAS OR XSPE_GPU STREQUAL "amdgpu"))
        add_test(NAME ps1_raster
            COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DCTIL_OPTS=@${xspe_ctil_optdir}/ps1_raster.rsp
                "-DINPUT=${XSPE_CORE};${XSPE_LIB};${XSPE_MIPS};${XSPE_PSXGPU}" -DKIT=$<TARGET_FILE:${XSPE_PREFIX}>
                -DEXPECTED=${XSPE_GOLDEN_DIR}/ps1_raster.out -DOUT=${CMAKE_CURRENT_BINARY_DIR}/ps1_raster
                -DVALIDATE=${XSPE_GPU_HAS_VK} ${xspe_golden_args} -P ${ps1_t}/raster.cmake)
        set_tests_properties(ps1_raster PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: " RUN_SERIAL TRUE)
    endif()

    # the SPU's voices through its ports: every sample of the two captured voices, hashed
    xspe_eval_test(ps1_spuvoice ${ps1_lisp} ${ps1_t}/spuvoice.lisp)
    # the declared reverb (SPU1-REVERB-NET over RV-WORK), against the formula as spu.lisp spelled it before
    xspe_eval_test(ps1_reverb ${ps1_lisp} ${ps1_t}/reverb.lisp)
    # lazy video beam sync, hblank timer 1 scheduling, SPU silent/idle batching and 15-bit RGB555 parity
    xspe_eval_test(ps1_schedopt ${ps1_lisp} ${ps1_t}/schedopt.lisp)
    # R3000A busy-wait proving (waits.lisp): exact cycle/insn parity against --no-idle-skip
    xspe_eval_test(ps1_waits ${ps1_lisp} ${ps1_t}/waits.lisp)
    # R3000A busy-wait proving through the recompiler's run loop (waitsrec.cmake)
    if(TARGET ${XSPE_PREFIX})
        add_test(NAME ps1_waits_rec
            COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DRUN_CACHE=OFF
                -DCTIL_OPTS=@${xspe_ctil_optdir}/ps1_waits_rec.rsp
                "-DINPUT=${XSPE_CORE};${XSPE_LIB};${XSPE_MIPS}" -DKIT=$<TARGET_FILE:${XSPE_PREFIX}>
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/ps1_waits_rec -P ${ps1_t}/waitsrec.cmake)
    endif()
    # batched voice-outer SPU-BATCH-RUN bit-exact parity against scalar SPU-SAMPLE
    xspe_eval_test(ps1_spuopt ${ps1_lisp} ${ps1_t}/spuopt.lisp)
    xspe_lower_run(lower_ps1_spuopt ps1_spuopt ${ps1_lisp} ${ps1_t}/spuopt.lisp)
    # the CPU's instruction fetches through the memory map: the scratchpad, a port, nothing
    xspe_eval_test(ps1_fetch ${ps1_lisp} ${ps1_t}/fetch.lisp)
    # a store over code that a recompiler has read
    xspe_eval_test(ps1_codewatch ${ps1_lisp} ${ps1_t}/codewatch.lisp)
    # the HLE BIOS's functions on hand-made calls: the memory card sector functions with and without a card
    xspe_eval_test(ps1_bios ${ps1_lisp} ${XSPE_BIOS} ${ps1_t}/bios.lisp)
    # the memory cards' files: none, a card, one of another size, and when a change is written
    xspe_eval_test(ps1_cards ${ps1_lisp} ${ps1_t}/cards.lisp)
    # save states and the cards: a card is as its file is, whatever the state had (tests/run/cardstate.c)
    xspe_lower_test(ps1_cardstate ${PROJECT_SOURCE_DIR}/tests/run/cardstate.h ${ps1_lisp} ${XSPE_BIOS}
        ${ps1_t}/cardstate.lisp ${PROJECT_SOURCE_DIR}/tests/run/cardstate.c)
    # the BIOS's Kanji font: the glyphs the boot puts in the ROM, B(51h) Krom2RawAdd's addresses for them (fails
    # without the embedded font bytes, cmake/guests.cmake)
    xspe_eval_test(ps1_kanji ${ps1_lisp} ${XSPE_BIOS} ${ps1_t}/kanji.lisp)
    # relocated kit: B(51h) Krom2RawAdd serves both charsets after copying the kit binary alone into another folder
    if(TARGET ${XSPE_PREFIX})
        add_test(NAME ps1_kanji_reloc
            COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DRUN_CACHE=OFF
                -DCTIL_OPTS=@${xspe_ctil_optdir}/ps1_kanji_reloc.rsp
                "-DINPUT=${XSPE_CORE};${XSPE_LIB};${XSPE_MIPS}" -DKIT=$<TARGET_FILE:${XSPE_PREFIX}>
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/ps1_kanji_reloc -P ${ps1_t}/kanji_reloc.cmake)
    endif()
    # ps1_hookdecl: the BIOS's declarations (decl.lisp) read and expanded by ctil with no kit, and those
    # tools/ipclist collects all in ctil's table (tests/os/orbis/hookdecl.cmake); each entry's numbers and the
    # static bindings of a few selector values (hookdecl.lisp)
    find_program(XSPE_PYTHON3 python3)
    add_test(NAME ps1_hookdecl
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/ps1_hookdecl.rsp -DPYTHON=${XSPE_PYTHON3}
            -DIPCLIST=${PROJECT_SOURCE_DIR}/tools/ipclist/ipclist.py -DDIR=${PROJECT_SOURCE_DIR}/src/os/ps1
            "-DINPUT=${ps1_lisp};${XSPE_BIOS};${PROJECT_SOURCE_DIR}/tests/os/orbis/hookdecl.lisp;${ps1_t}/hookdecl.lisp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR} -P ${PROJECT_SOURCE_DIR}/tests/os/orbis/hookdecl.cmake)
    set_tests_properties(ps1_hookdecl PROPERTIES PASS_REGULAR_EXPRESSION "PASS")

    # the MDEC: declarative DEFCOMMANDS/DEFUN-IN-PLACE expansion, quant/scale loads, macroblock decode & status
    xspe_eval_test(ps1_mdec ${ps1_lisp} ${ps1_t}/mdec.lisp)
    # bit-exact parity of optimized MDEC (DC-only, sparse/dense AC, custom scale, all depths/modes) vs naive s64 ref
    xspe_eval_test(ps1_mdecopt ${ps1_lisp} ${ps1_t}/mdecopt.lisp)
    xspe_lower_run(lower_ps1_mdecopt ps1_mdecopt ${ps1_lisp} ${ps1_t}/mdecopt.lisp)
    # the MDEC against xps1emu's mdec.c (random colour macroblocks; mdecdiff.c)
    if(EXISTS ${XSPE_XPS1EMU_DIR}/mdec.c)
        set(cases ${CMAKE_CURRENT_BINARY_DIR}/ps1/mdeccases.lisp)
        add_test(NAME ps1_mdecdiff_cases
            COMMAND ${CMAKE_COMMAND} -DCC=${CMAKE_C_COMPILER} -DXPS1EMU=${XSPE_XPS1EMU_DIR}
                "-DSRCS=${ps1_t}/mdecdiff.c;${XSPE_XPS1EMU_DIR}/mdec.c" "-DARGS=12;1" -DOUT=${cases}
                -P ${PROJECT_SOURCE_DIR}/tests/isa/mips/refcases.cmake)
        set_tests_properties(ps1_mdecdiff_cases PROPERTIES FIXTURES_SETUP ps1_mdeccases)
        xspe_eval_test(ps1_mdecdiff ${ps1_lisp} ${cases} ${ps1_t}/mdecdiff.lisp ${ps1_t}/run.lisp)
        xspe_lower_test(ps1_mdecdiff ${ps1_lisp} ${cases} ${ps1_t}/mdecdiff.lisp)
        set_tests_properties(ps1_mdecdiff lower_ps1_mdecdiff PROPERTIES FIXTURES_REQUIRED ps1_mdeccases)
    endif()

    # batched DMA transfers: GP0 linked lists, LoadImage/StoreImage, OTC, SPU, and code-watch parity
    xspe_eval_test(ps1_dmabatch ${ps1_lisp} ${ps1_t}/dmabatch.lisp)
    xspe_lower_run(lower_ps1_dmabatch ps1_dmabatch ${ps1_lisp} ${ps1_t}/dmabatch.lisp)
    # bit-exact parity of optimized DMA-KICK/DMA-RUN across GP0 OT, LoadImage/StoreImage, MDEC, SPU, CDROM, OTC
    xspe_eval_test(ps1_dmaopt ${ps1_lisp} ${ps1_t}/dmaopt.lisp)
    xspe_lower_run(lower_ps1_dmaopt ps1_dmaopt ${ps1_lisp} ${ps1_t}/dmaopt.lisp)
    # a DMA burst and the CPU: the instruction after the start sees it complete
    xspe_eval_test(ps1_dmawait ${ps1_lisp} ${ps1_t}/dmawait.lisp)
    # PS1 disc reader over a multi-track MAME CHD v5 (cdzl + cdfl, ISO 9660 and CD-DA byte swap)
    xspe_eval_test(ps1_chd ${ps1_lisp} ${ps1_t}/chd.lisp)
    # PS1 :STREAM units (PS1-GPU & PS1-SPU) via CORE:CONCPLAN: bit-exact parity across inline, threaded, apart=0, and 1-core
    xspe_eval_test(ps1_units ${ps1_lisp} ${ps1_t}/units.lisp)
    xspe_lower_run(lower_ps1_units ps1_units WORD_WAIT ${ps1_lisp} ${ps1_t}/units.lisp)
    # PS1-GPU (:pass-op :gfx-raster) LV2/Cell pass-planner domain choice, fallback, and startup log
    set(ps1_passplan_lisp ${XSPE_CORE} ${ps1_t}/rsxfill_build.lisp ${XSPE_LIB}
        ${XSPE_PPC} ${XSPE_RSX} ${XSPE_LV2_CELLPLAN}
        ${XSPE_MIPS} ${XSPE_PSXGPU} ${XSPE_RCNT} ${XSPE_DEV_AUDIO_SPU} ${XSPE_PS1}
        ${ps1_t}/passplan.lisp)
    xspe_eval_test(ps1_passplan ${ps1_passplan_lisp})
    xspe_lower_run(lower_ps1_passplan ps1_passplan ${ps1_passplan_lisp})
    # PS1 2D VRAM ownership transitions through core:gpuown and show.lisp
    set(ps1_vramown_lisp ${ps1_lisp}
        ${PROJECT_SOURCE_DIR}/src/core/gfx/gpuown.lisp
        ${ps1_t}/vramown_mock.lisp
        ${PROJECT_SOURCE_DIR}/src/sys/ps1/show.lisp
        ${ps1_t}/vramown.lisp)
    xspe_eval_test(ps1_vramown ${ps1_vramown_lisp})
    xspe_lower_run(lower_ps1_vramown ps1_vramown ${ps1_vramown_lisp})
    # PS1 RSX hardware GP0(02h) Quick Rectangle Fill routing through show.lisp (:gpu-rsx build)
    set(ps1_rsxfill_lisp ${ps1_lisp}
        ${ps1_t}/rsxfill_build.lisp
        ${PROJECT_SOURCE_DIR}/src/core/gfx/gpuown.lisp
        ${ps1_t}/vramown_mock.lisp
        ${PROJECT_SOURCE_DIR}/src/sys/ps1/show.lisp
        ${ps1_t}/rsxfill.lisp)
    xspe_eval_test(ps1_rsxfill ${ps1_rsxfill_lisp})
    xspe_lower_run(lower_ps1_rsxfill ps1_rsxfill ${ps1_rsxfill_lisp})
    # PS1 Direct3D 12 presenter wiring through shared core:gfx + dx12gfx + noraster.lisp
    set(ps1_dx12_lisp ${ps1_lisp}
        ${ps1_t}/dx12wire_build.lisp
        ${XSPE_SPIRV} ${XSPE_DX12} ${XSPE_DXIL}
        ${XSPE_PRESENT_DX12}
        ${PROJECT_SOURCE_DIR}/src/core/gfx/noraster.lisp
        ${PROJECT_SOURCE_DIR}/src/present/nopixeldraws.lisp
        ${PROJECT_SOURCE_DIR}/src/sys/ps1/show.lisp
        ${ps1_t}/dx12wire.lisp)
    xspe_eval_test(ps1_dx12 ${ps1_dx12_lisp})

    include(${PROJECT_SOURCE_DIR}/tests/input.cmake)
    xspe_test_input(XSPE_TEST_PS1_CUE FILEPATH "a PS1 disc's CUE sheet for the game runs gamerun_ps1_disc, gamerun_ps1_game, gamerun_ps1_game_raster and gamerun_ps1_audio_* (their hashes: Vib-Ribbon (Europe)'s frames and sound)" gamerun_ps1_disc gamerun_ps1_game gamerun_ps1_game_raster gamerun_ps1_audio_48k gamerun_ps1_audio_44k gamerun_ps1_audio_sinc)
    if(TARGET ${XSPE_PREFIX} AND XSPE_TEST_PS1_CUE_GIVEN)
        add_custom_target(gamerun_ps1_disc
            COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> "-DDISC=${XSPE_TEST_PS1_CUE}"
                -DEXPECTED=${XSPE_GOLDEN_DIR}/ps1_disc.out -DOUT=${CMAKE_CURRENT_BINARY_DIR}/ps1_disc
                -DFRAMES=1000 -DEVERY=100 ${xspe_golden_args} -P ${ps1_t}/boot.cmake
            DEPENDS ${XSPE_PREFIX} USES_TERMINAL VERBATIM)
        # into the game: the menus by a pad script, the first stage (CD-DA
        # playing, the SPU's capture buffers feeding the level generator)
        add_custom_target(gamerun_ps1_game
            COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> "-DDISC=${XSPE_TEST_PS1_CUE}"
                -DEXPECTED=${XSPE_GOLDEN_DIR}/ps1_game.out -DOUT=${CMAKE_CURRENT_BINARY_DIR}/ps1_game
                -DFRAMES=3000 -DEVERY=250 -DPAD=${ps1_t}/game.pad ${xspe_golden_args} -P ${ps1_t}/boot.cmake
            DEPENDS ${XSPE_PREFIX} USES_TERMINAL VERBATIM)
        # the same with its sound to a file through the audio state (src/core/audio/audio.lisp): the reference host at
        # 48 kHz by HOLD, at 44.1 kHz (the SPU's own frames, none resampled) and at 48 kHz by SINC; each stream's hash
        foreach(a "48k;--audio-rate|48000" "44k;--audio-rate|44100" "sinc;--audio-rate|48000|--audio-resample|sinc")
            list(GET a 0 n)
            list(GET a 1 e)
            add_custom_target(gamerun_ps1_audio_${n}
                COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> "-DDISC=${XSPE_TEST_PS1_CUE}"
                    -DEXPECTED=${XSPE_GOLDEN_DIR}/ps1_audio_${n}.out -DOUT=${CMAKE_CURRENT_BINARY_DIR}/ps1_audio_${n}
                    -DFRAMES=3000 -DEVERY=250 -DPAD=${ps1_t}/game.pad "-DAUDIO=${e}" ${xspe_golden_args}
                    -P ${ps1_t}/boot.cmake
                DEPENDS ${XSPE_PREFIX} USES_TERMINAL VERBATIM)
        endforeach()
        # the same with the GPU's primitives drawn on Vulkan too: the presenter's VRAM equal to the
        # reference's at every frame hashed (src/present/raster.lisp)
        add_custom_target(gamerun_ps1_game_raster
            COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> "-DDISC=${XSPE_TEST_PS1_CUE}"
                -DEXPECTED=${XSPE_GOLDEN_DIR}/ps1_game_raster.out -DOUT=${CMAKE_CURRENT_BINARY_DIR}/ps1_game_raster
                -DFRAMES=3000 -DEVERY=250 -DPAD=${ps1_t}/game.pad -DRASTER=1 ${xspe_golden_args} -P ${ps1_t}/boot.cmake
            DEPENDS ${XSPE_PREFIX} USES_TERMINAL VERBATIM)
    endif()
endif()
