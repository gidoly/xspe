# SPDX-License-Identifier: GPL-3.0-or-later
# The Wii U machine (src/sys/wiiu), in a build of it (XSPE_MACHINE=wiiu):
# - wiiu_dev: tri-core Espresso PIR/UPIR, MEM1/MEM0/LC mirrors, Latte/Hollywood MMIO & IPC, Cafe OS HLE;
# - wiiu_low / lower_wiiu_low: assembled Espresso program calls Cafe OS HLE thunks, pings Starbuck IPC,
#   renders a 64x48 TV framebuffer and exits cleanly;
# - wiiu_kit_rpx / wiiu_kit_elf: runs a zlib-compressed Cafe OS .rpx (with RPL imports/relocations)
#   and a big-endian PowerPC ELF32 through the compiled kit.wiiu.espresso.hle binary.
# The Wii U's backing RAM (MEM1 0, code 02000000h, MEM0+LC 08000000h, Cafe OS HLE 0F000000h,
# MEM2 10000000h) fits in a 1 GiB / 512 MiB window (XSPE_PLATFORM=lv2).
xspe_eval_test(wiiu_ownmem ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/tests/lib/win1g.lisp ${XSPE_LIB}
    ${PROJECT_SOURCE_DIR}/src/isa/ppc/package.lisp ${PROJECT_SOURCE_DIR}/src/os/cafe/package.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/wiiu/package.lisp ${XSPE_CORE_BUSMAP} ${PROJECT_SOURCE_DIR}/src/sys/wiiu/bus.lisp)
if(XSPE_MACHINE STREQUAL "wiiu")
    set(wiiu_t ${CMAKE_CURRENT_LIST_DIR})
    set(wiiu_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_PPC_MACHINE} ${XSPE_CAFE} ${XSPE_WIIU_BASE})
    xspe_eval_test(wiiu_dev ${wiiu_lisp} ${wiiu_t}/dev.lisp)
    xspe_eval_test(wiiu_wud ${wiiu_lisp} ${wiiu_t}/wud.lisp)
    xspe_eval_test(wiiu_low ${wiiu_lisp} ${wiiu_t}/low.lisp ${wiiu_t}/run.lisp)
    xspe_lower_test(wiiu_low ${wiiu_lisp} ${wiiu_t}/low.lisp)
    if(XSPE_GPU_HAS_VK)
        xspe_eval_test(wiiu_r700grv
            ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_R700} ${XSPE_SPIRV} ${XSPE_VK}
            ${XSPE_PRESENT_VK} ${XSPE_ISEL_CORE} ${XSPE_ISEL_SPV}
            ${PROJECT_SOURCE_DIR}/src/isel/grvop.lisp
            ${PROJECT_SOURCE_DIR}/src/sys/wiiu/r700grv.lisp
            ${wiiu_t}/r700grv.lisp)
        set_tests_properties(wiiu_r700grv PROPERTIES FIXTURES_REQUIRED "grvspv_plans_fix;texdec_spv_fix")
        xspe_eval_test(wiiu_gpu
            ${wiiu_lisp} ${XSPE_R700} ${XSPE_SPIRV} ${XSPE_VK} ${XSPE_PRESENT_VK} ${XSPE_ISEL_CORE}
            ${XSPE_ISEL_SPV} ${PROJECT_SOURCE_DIR}/src/isel/grvop.lisp
            ${PROJECT_SOURCE_DIR}/src/sys/wiiu/r700grv.lisp
            ${PROJECT_SOURCE_DIR}/src/sys/wiiu/gpu.lisp
            ${PROJECT_SOURCE_DIR}/src/sys/wiiu/gpupresent.lisp
            ${wiiu_t}/gpu.lisp)
        set_tests_properties(wiiu_gpu PROPERTIES FIXTURES_REQUIRED "grvspv_plans_fix;texdec_spv_fix")
    endif()
    if(TARGET grvdxil_plans)
        add_test(NAME wiiu_grvdxil_plans_build
            COMMAND ${CMAKE_COMMAND} --build ${CMAKE_BINARY_DIR} --target grvdxil_plans)
        set_tests_properties(wiiu_grvdxil_plans_build PROPERTIES FIXTURES_SETUP wiiu_grvdxil_plans_fix)
        xspe_eval_test(wiiu_gpu_dx12
            ${wiiu_lisp} ${XSPE_R700} ${XSPE_DX12} ${XSPE_DXIL} ${XSPE_CORE_GRV}
            ${XSPE_PRESENT_DX12} ${XSPE_ISEL_CORE} ${XSPE_ISEL_DXIL}
            ${PROJECT_SOURCE_DIR}/src/isel/grvop.lisp
            ${PROJECT_SOURCE_DIR}/src/isel/grvdxil.lisp
            ${CMAKE_BINARY_DIR}/tests/grvdxilpl_exact.lisp
            ${XSPE_PRESENT_DX12_GRV}
            ${PROJECT_SOURCE_DIR}/src/sys/wiiu/r700grv.lisp
            ${PROJECT_SOURCE_DIR}/src/sys/wiiu/gpu.lisp
            ${PROJECT_SOURCE_DIR}/src/sys/wiiu/gpugen.lisp
            ${wiiu_t}/gpu_parity.lisp)
        set_tests_properties(wiiu_gpu_dx12 PROPERTIES FIXTURES_REQUIRED "wiiu_grvdxil_plans_fix")
    endif()
endif()
if(XSPE_MACHINE STREQUAL "wiiu" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(wiiu_out ${CMAKE_CURRENT_BINARY_DIR}/wiiu)
        add_test(NAME wiiu_mkimg
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mkwiiu.py
                ${wiiu_out}/test.rpx ${wiiu_out}/test.elf ${wiiu_out}/overlay)
        set_tests_properties(wiiu_mkimg PROPERTIES FIXTURES_SETUP wiiu_mkimg)
        add_test(NAME wiiu_kit_rpx
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x10200000 ${wiiu_out}/test.rpx)
        set_tests_properties(wiiu_kit_rpx PROPERTIES FIXTURES_REQUIRED wiiu_mkimg
            PASS_REGULAR_EXPRESSION "size 64x48.*peek 10200000 70010201\npeek 10200004 CAFE0021\npeek 10200008 00000001\npeek 1020000C 00000003\npeek 10200010 12000000\npeek 10200014 600D600D\npeek 10200018 10568600\npeek 1020001C 10008000")
        add_test(NAME wiiu_kit_elf
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x10200000 ${wiiu_out}/test.elf)
        set_tests_properties(wiiu_kit_elf PROPERTIES FIXTURES_REQUIRED wiiu_mkimg
            PASS_REGULAR_EXPRESSION "size 64x48.*peek 10200000 70010201\npeek 10200004 CAFE0021\npeek 10200008 00000001\npeek 1020000C 00000003\npeek 10200010 12000000\npeek 10200014 600D600D")
        add_test(NAME wiiu_kit_overlay
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --content ${wiiu_out}/overlay/base --update-content ${wiiu_out}/overlay/upd
                --peek 0x10200000 ${wiiu_out}/overlay/overlay.elf)
        set_tests_properties(wiiu_kit_overlay PROPERTIES FIXTURES_REQUIRED wiiu_mkimg
            PASS_REGULAR_EXPRESSION "peek 10200000 00000000\npeek 10200004 00000008\npeek 10200008 55504441\npeek 1020000C 00000008\npeek 10200010 4F4E4C59\npeek 10200014 FFFFFFFA\npeek 10200018 FFFFFFFA")
        add_test(NAME wiiu_kit_recmem
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --peek 0x10200000 ${wiiu_out}/overlay/recmem.elf)
        set_tests_properties(wiiu_kit_recmem PROPERTIES FIXTURES_REQUIRED wiiu_mkimg
            PASS_REGULAR_EXPRESSION "run: blocks [0-9]+, entered [0-9]+, native [1-9][0-9]+, interpreted [0-3]\n.*peek 10200000 12345678\npeek 10200004 FFFF8001\npeek 10200008 3FC00000\npeek 1020000C 40000000\npeek 10200010 40400000\npeek 10200014 CAFEBABE\npeek 10200018 7C0802A6\npeek 1020001C 11112222")
    endif()
endif()
