# SPDX-License-Identifier: GPL-3.0-or-later
# The N64 machine (src/sys/n64), in a build of it (XSPE_MACHINE=n64: its
# CPU accesses go through its memory map, src/isa/mips/bus.lisp): the
# hardware on hand-made cases (n64_dev; in an lle build n64_dev_lle, whose
# LLE-only cases differ), and the machine as a program, evaluated and
# lowered (n64_low, lower_n64_low); the run's stop at a refusal of the
# CPU's description (n64_refuse); an idle loop's turns counted at once
# against each one run (n64_idle); in an hle build, the graphics microcode
# in HLE on hand-made display lists (n64_gfx); the RSP on an SPU of a PS3
# (n64_rspspu); with host threads, the RSP on its own thread against the
# RSP in step (n64_rspthr, lower_n64_rspthr); without them, the RSP in
# turns with the CPU (lower_n64_rspturns).
if(XSPE_MACHINE STREQUAL "n64")
    set(n64_t ${CMAKE_CURRENT_LIST_DIR})
    set(n64_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_MIPS} ${XSPE_RDP} ${XSPE_N64})
    set(n64_concplan_in ${n64_lisp})
    foreach(f ${PROJECT_SOURCE_DIR}/src/core/cputopo.lisp ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
              ${XSPE_CORE_GRV} ${PROJECT_SOURCE_DIR}/src/isel/hostisa.lisp
              ${PROJECT_SOURCE_DIR}/src/hostisa/cpu.lisp ${PROJECT_SOURCE_DIR}/src/hostisa/platform/unix.lisp
              ${PROJECT_SOURCE_DIR}/src/hostisa/platform/dos.lisp ${PROJECT_SOURCE_DIR}/src/hostisa/platform/lv2.lisp
              ${PROJECT_SOURCE_DIR}/src/hostisa/conc.lisp)
        if(NOT "${f}" IN_LIST n64_concplan_in)
            list(APPEND n64_concplan_in ${f})
        endif()
    endforeach()
    xspe_eval_test(n64_concplan ${n64_concplan_in} ${n64_t}/concplan.lisp)
    xspe_lower_test(n64_concplan WORD_WAIT ${n64_lisp} ${n64_t}/concrun.lisp)
    if(XSPE_MODE STREQUAL "lle")
        xspe_eval_test(n64_dev_lle ${n64_lisp} ${n64_t}/dev.lisp)
    else()
        xspe_eval_test(n64_dev ${n64_lisp} ${n64_t}/dev.lisp)
    endif()
    # the AI's buffers as a stream of the audio state to the reference host's ring (n64_audio): the frames
    # against the AI's interpolation before it
    xspe_eval_test(n64_audio ${n64_lisp} ${n64_t}/audio.lisp)
    # opt-in subsystem time buckets (--stats-time): disabled zero-probe path and enabled step/dev-exit/draw/audio/present/other
    xspe_eval_test(n64_stats_time ${n64_lisp} ${n64_t}/stats_time.lisp)
    # N64 VI picture presentation through the shared core:gfx + DX12 presenter (src/sys/n64/show.lisp)
    xspe_eval_test(n64_dx12_show ${n64_lisp} ${XSPE_DX12} ${XSPE_DXIL} ${XSPE_PRESENT_DX12}
        ${PROJECT_SOURCE_DIR}/src/sys/n64/show.lisp ${n64_t}/dx12_show.lisp)
    # the save files at the boot, on a host that has none, has them, or cannot give them (saves.lisp)
    xspe_eval_test(n64_saves ${n64_lisp} ${n64_t}/saves.lisp)
    # every register of the MI, PI, SI, VI, AI and RI from its table, as the hand-written functions had it
    if(XSPE_MODE STREQUAL "lle")
        xspe_eval_test(n64_devregs_lle ${n64_lisp} ${xspe_tests}/core/devsweep.lisp ${n64_t}/devregs.lisp)
    else()
        xspe_eval_test(n64_devregs ${n64_lisp} ${xspe_tests}/core/devsweep.lisp ${n64_t}/devregs.lisp)
    endif()
    # the pad's solve onto the abstract HID state, its transform proved (hidpad.lisp)
    xspe_eval_test(n64_hidpad ${n64_lisp} ${XSPE_HID_PROVE} ${n64_t}/hidpad.lisp)
    # a save state with a picture the presenter's device holds alone (tests/run/gpustate.cmake, gpustate.s): the RDP
    # draws there in the raw presenters' builds (rdpgrv.lisp), and the Adreno's takes no shots yet
    if(TARGET ${XSPE_PREFIX} AND XSPE_RDP_GRV AND XSPE_GPU STREQUAL "amdgpu")
        find_program(XSPE_LLVM_MC llvm-mc)
        find_program(XSPE_LLVM_OBJCOPY llvm-objcopy)
        if(NOT XSPE_LLVM_MC OR NOT XSPE_LLVM_OBJCOPY)
            message(STATUS "n64_gpu_state: not registered, it needs llvm-mc and llvm-objcopy")
        else()
            add_test(NAME n64_gpu_state COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}>
                -DMC=${XSPE_LLVM_MC} -DOBJCOPY=${XSPE_LLVM_OBJCOPY} -DASM=${n64_t}/gpustate.s
                -DTRIPLE=mips-unknown-unknown -DMCPU=mips3 "-DDREW=rdpgrv: draws [^\n]*by the card [1-9][^\n]*direct [1-9]"
                "-DDEVICE=present: on the amdgpu" "-DOFF=it does not draw on a GFX9 card yet"
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/n64_gpustate -P ${PROJECT_SOURCE_DIR}/tests/run/gpustate.cmake)
            set_tests_properties(n64_gpu_state PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: " RUN_SERIAL TRUE TIMEOUT 600)
        endif()
    endif()
    # the same path in a synth build (the OPL2's solver: tests/sys/n64/audsyn.lisp adds its switches): the AI's
    # PCM through the analysis to the chip's writes (n64_synth)
    xspe_eval_test(n64_synth ${XSPE_CORE} ${XSPE_BUILD_LISP} ${n64_t}/audsyn.lisp ${XSPE_LIB} ${XSPE_MIPS} ${XSPE_RDP}
        ${XSPE_N64} ${n64_t}/synth.lisp)
    xspe_eval_test(n64_low ${n64_lisp} ${n64_t}/low.lisp ${n64_t}/run.lisp)
    xspe_lower_test(n64_low ${n64_lisp} ${n64_t}/low.lisp)
    if(NOT XSPE_MODE STREQUAL "lle")
        # an HLE build's refusal: an LLE build's pc is 64 bits
        xspe_eval_test(n64_refuse ${n64_lisp} ${n64_t}/refuse.lisp)
        # os/ultra default pattern-matching parity against VR4300 guest execution
        xspe_eval_test(n64_ultra_parity ${n64_lisp} ${n64_t}/ultra_parity.lisp)
        if(DEFINED xspe_rdp_nodes)
            # DEFINSN-derived RDP -> core:grv compute-shader card presenter: compute shaders, TMEM decode,
            # exact swgrvraster parity, and CPU/DMA/overlap/Z-buffer ownership coherence (#4642, #5302).
            set(n64_rdpcard_sw ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${XSPE_ISEL_GRV}
                ${PROJECT_SOURCE_DIR}/src/isel/grvrun.lisp ${XSPE_PRESENT_SW}
                ${PROJECT_SOURCE_DIR}/src/hostisa/body.lisp ${PROJECT_SOURCE_DIR}/src/present/sxgrv.lisp
                ${PROJECT_SOURCE_DIR}/src/present/swgrvraster.lisp ${XSPE_CORE_GRVPIXEL}
                ${PROJECT_SOURCE_DIR}/src/present/pixelpicture.lisp ${xspe_rdp_nodes}
                ${PROJECT_SOURCE_DIR}/src/sys/n64/rdpcard.lisp)
            xspe_eval_test(n64_rdpgrv ${XSPE_CORE} ${XSPE_CORE_GRV} ${XSPE_BUILD_LISP} ${n64_t}/rdpgrvsw.lisp
                ${XSPE_LIB} ${XSPE_RDP} ${n64_rdpcard_sw}
                ${PROJECT_SOURCE_DIR}/tests/isa/rdp/asm.lisp ${n64_t}/rdpgrv.lisp)
            xspe_eval_test(n64_rdpgrv_own ${XSPE_CORE} ${XSPE_CORE_GRV} ${XSPE_BUILD_LISP} ${n64_t}/rdpgrvsw.lisp
                ${XSPE_LIB} ${XSPE_MIPS} ${XSPE_RDP} ${XSPE_N64} ${n64_rdpcard_sw}
                ${PROJECT_SOURCE_DIR}/tests/isa/rdp/asm.lisp ${n64_t}/rdpgrvown.lisp)
        endif()
    endif()
    # an idle loop's turns counted at once against each one run (src/sys/n64/waits.lisp, *IDLE-SKIP*): the same end
    # Its case of a boot that the graphics HLE takes runs only with that in the build: without it, its own golden
    if(XSPE_HLE AND XSPE_N64_GFX_HLE)
        xspe_eval_test(n64_idle ${n64_lisp} ${n64_t}/idle.lisp)
    else()
        xspe_eval_test(n64_idle_nogfx ${n64_lisp} ${n64_t}/idle.lisp)
    endif()
    # a loop that only waits for a device (core/waitturn.lisp): one turn proved and the others counted, against each one run;
    # and loops of which no turn may be counted
    xspe_eval_test(n64_waits ${n64_lisp} ${n64_t}/waits.lisp)
    if(XSPE_HLE AND XSPE_N64_GFX_HLE)
        # the graphics microcode in HLE (src/sys/n64/gfx) on hand-made display lists
        xspe_eval_test(n64_gfx ${n64_lisp} ${XSPE_GFX} ${n64_t}/gfx.lisp)
    endif()
    # the RSP on one of the PS3's SPUs (DEFUNIT in sp.lisp) with an LV2 of the test's own: a kit's second recompiler, its loop of
    # jobs and its programs, the link and the machine, against the RSP's own steps; and what is said where there is no SPU
    set(n64_rec ${PROJECT_SOURCE_DIR}/src/rec)
    set(n64_rspspu ${n64_lisp} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_LV2_CELLPLAN} ${XSPE_ISEL_CORE} ${XSPE_ISEL_CELLVEC} ${PROJECT_SOURCE_DIR}/src/isel/guest-mips.lisp)
    list(REMOVE_DUPLICATES n64_rspspu)
    list(APPEND n64_rspspu --package-alias rec=rec-spu)
    foreach(f package ../isa/spu/abi emitspu spujobs spuguest genspu regmap spumap hosts emit spurun vec space gen merge spurungen)
        list(APPEND n64_rspspu ${n64_rec}/${f}.lisp)
    endforeach()
    include(${PROJECT_SOURCE_DIR}/tools/lv2/lv2prog.cmake)
    xspe_lv2_lisp_host(n64_lv2_host ${PROJECT_SOURCE_DIR})
    xspe_lv2_spu_link(n64_lv2_host ${PROJECT_SOURCE_DIR})
    # declarative static k*(n+c) planner for :isa units: wait-heavy -> PPU, compute-heavy -> SPU, --rsp-spu-check parity
    if(XSPE_MODE STREQUAL "lle")
        xspe_eval_test(n64_rspplan_lle ${n64_rspspu} ${PROJECT_SOURCE_DIR}/tests/rec/spukitplans.lisp ${n64_rec}/spuunit.lisp --package-alias-clear
            ${PROJECT_SOURCE_DIR}/src/run/package.lisp ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${n64_lv2_host} ${PROJECT_SOURCE_DIR}/src/run/unit.lisp ${PROJECT_SOURCE_DIR}/tests/rec/rspstate.lisp ${n64_t}/rspplan.lisp)
        xspe_eval_test(n64_rspspu_lle ${n64_rspspu} ${PROJECT_SOURCE_DIR}/tests/rec/spukitplans.lisp ${n64_rec}/spuunit.lisp --package-alias-clear
            ${PROJECT_SOURCE_DIR}/src/run/package.lisp ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${n64_lv2_host} ${PROJECT_SOURCE_DIR}/src/run/unit.lisp ${PROJECT_SOURCE_DIR}/tests/rec/rspstate.lisp ${n64_t}/rspspu.lisp)
    else()
        xspe_eval_test(n64_rspplan ${n64_rspspu} ${PROJECT_SOURCE_DIR}/tests/rec/spukitplans.lisp ${n64_rec}/spuunit.lisp --package-alias-clear
            ${PROJECT_SOURCE_DIR}/src/run/package.lisp ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${n64_lv2_host} ${PROJECT_SOURCE_DIR}/src/run/unit.lisp ${PROJECT_SOURCE_DIR}/tests/rec/rspstate.lisp ${n64_t}/rspplan.lisp)
        xspe_eval_test(n64_rspspu ${n64_rspspu} ${PROJECT_SOURCE_DIR}/tests/rec/spukitplans.lisp ${n64_rec}/spuunit.lisp --package-alias-clear
            ${PROJECT_SOURCE_DIR}/src/run/package.lisp ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${n64_lv2_host} ${PROJECT_SOURCE_DIR}/src/run/unit.lisp ${PROJECT_SOURCE_DIR}/tests/rec/rspstate.lisp ${n64_t}/rspspu.lisp)
    endif()
    if(XSPE_THREADS_HOST)
        # the RSP on its own thread ends where the RSP in step ends (src/core/sched/unit.lisp): evaluated, the
        # reference has no thread and says so; lowered, the RSP's thread runs
        xspe_eval_test(n64_rspthr ${n64_lisp} ${n64_t}/rspthr.lisp ${n64_t}/run.lisp)
        xspe_lower_test(n64_rspthr WORD_WAIT ${n64_lisp} ${n64_t}/rspthr.lisp)
        # the RSP's blocks on its thread (src/rec/n64x86.lisp) beside the VR4300's on the CPU's, the code region
        # cut so that they drop each other: the state of the RSP interpreted in step, a hundred times out of a
        # hundred (rsprec.lisp). Lowered only, with the kit's own recompiler and x86 selection (the blocks run)
        if(NOT XSPE_MACHINE_INTERP AND EXISTS ${PROJECT_SOURCE_DIR}/src/rec/n64.lisp)
            xspe_lower_test(n64_rsprec WORD_WAIT ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_MIPS} ${XSPE_RDP}
                ${XSPE_X86_BUILD} ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86} ${XSPE_ISEL_MIPSX86} ${XSPE_N64} ${XSPE_REC}
                ${n64_t}/rspturns.lisp ${n64_t}/rsprec.lisp)
            # a hundred runs of a few hundred thousand PClocks: seconds; a lock that never comes ends it
            set_tests_properties(lower_n64_rsprec PROPERTIES TIMEOUT 600)
        endif()
    elseif(NOT XSPE_MACHINE_INTERP AND EXISTS ${PROJECT_SOURCE_DIR}/src/rec/n64.lisp)
        # a build without host threads is the one whose RSP always takes turns: rsprec.lisp's last part alone
        xspe_lower_test(n64_rspturns ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_MIPS} ${XSPE_RDP}
            ${XSPE_X86_BUILD} ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86} ${XSPE_ISEL_MIPSX86} ${XSPE_N64} ${XSPE_REC}
            ${n64_t}/rspturns.lisp ${n64_t}/rspturnsrun.lisp)
    endif()
endif()

# a cartridge the user has (never in git): the binary boots it and runs
include(${PROJECT_SOURCE_DIR}/tests/input.cmake)
if(XSPE_MACHINE STREQUAL "n64")
    xspe_test_input(XSPE_TEST_N64_ROM FILEPATH "an N64 ROM image for the game runs gamerun_n64_rom and gamerun_n64_gfx" gamerun_n64_rom gamerun_n64_gfx)
endif()
if(XSPE_MACHINE STREQUAL "n64" AND TARGET ${XSPE_PREFIX} AND XSPE_TEST_N64_ROM_GIVEN
        AND XSPE_KIT_RUNS)
    add_custom_target(gamerun_n64_rom
        COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> "-DROM=${XSPE_TEST_N64_ROM}" -DFRAMES=60
            -P ${CMAKE_CURRENT_LIST_DIR}/rom.cmake
        DEPENDS ${XSPE_PREFIX} USES_TERMINAL VERBATIM)
    # the graphics HLE against the RSP, task by task (a build with n64-gfx-check)
    if(XSPE_N64_GFX_CHECK)
        add_custom_target(gamerun_n64_gfx
            COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> "-DROM=${XSPE_TEST_N64_ROM}" -DFRAMES=600
                -P ${CMAKE_CURRENT_LIST_DIR}/gfxrom.cmake
            DEPENDS ${XSPE_PREFIX} USES_TERMINAL VERBATIM)
    endif()
endif()
