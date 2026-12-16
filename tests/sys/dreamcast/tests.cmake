# SPDX-License-Identifier: GPL-3.0-or-later
# The Sega Dreamcast machine (src/sys/dreamcast), in a build of it (XSPE_MACHINE=dreamcast):
# - dreamcast_dev: RAM/VRAM mirrors, Holly IRQs/DMAs, PVR2 TA 3D rasterization & scanout, AICA PCM + ARM7DI, Maple DMA, GD-ROM SPI/DMA, Store Queues, TMU/SCIF;
# - dreamcast_low / lower_dreamcast_low: real assembled SH-4 1ST_READ.BIN rendering RGB565 bars + Holly VBlank IRQs;
# - dreamcast_kit_bin / dreamcast_kit_elf: runs generated 1ST_READ.BIN and SH-4 ELF32 images through the dreamcast binary.
if(XSPE_MACHINE STREQUAL "dreamcast")
    set(dreamcast_t ${CMAKE_CURRENT_LIST_DIR})
    set(dreamcast_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_SH_MACHINE} ${XSPE_A32} ${XSPE_DREAMCAST})
    xspe_eval_test(dreamcast_dev ${dreamcast_lisp} ${dreamcast_t}/dev.lisp)
    xspe_eval_test(dreamcast_low ${dreamcast_lisp} ${dreamcast_t}/low.lisp ${dreamcast_t}/run.lisp)
    xspe_lower_test(dreamcast_low ${dreamcast_lisp} ${dreamcast_t}/low.lisp)
endif()
if(XSPE_MACHINE STREQUAL "dreamcast" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(dreamcast_out ${CMAKE_CURRENT_BINARY_DIR}/dreamcast)
        add_test(NAME dreamcast_mkimg
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mkdreamcast.py ${dreamcast_out}/1st_read.bin ${dreamcast_out}/test.elf)
        set_tests_properties(dreamcast_mkimg PROPERTIES FIXTURES_SETUP dreamcast_mkimg)
        add_test(NAME dreamcast_kit_bin
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x0C200000 ${dreamcast_out}/1st_read.bin)
        set_tests_properties(dreamcast_kit_bin PROPERTIES FIXTURES_REQUIRED dreamcast_mkimg
            PASS_REGULAR_EXPRESSION "peek 0C200000 17FD11DB\npeek 0C200004 0000000B\npeek 0C200008 600D600D")
        add_test(NAME dreamcast_kit_elf
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x0C200000 ${dreamcast_out}/test.elf)
        set_tests_properties(dreamcast_kit_elf PROPERTIES FIXTURES_REQUIRED dreamcast_mkimg
            PASS_REGULAR_EXPRESSION "peek 0C200000 17FD11DB\npeek 0C200004 0000000B\npeek 0C200008 600D600D")
    endif()
endif()
