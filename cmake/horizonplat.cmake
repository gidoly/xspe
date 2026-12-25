# SPDX-License-Identifier: GPL-3.0-or-later
# horizonplat.cmake: the emulator binary for the Switch's Horizon, an NRO for the homebrew loader
# (XSPE_PLATFORM=horizon, XSPE_HOST=a64; docs/nx-host.md), included by cmake/kit.cmake in place of the unix binary.
# As for the PS3 (cmake/lv2plat.cmake), the build stays the building system's own and only the kit is compiled for the
# console, with no SDK: clang, ld.lld and llvm-objcopy. The machine is lowered with the horizon resolute
# (tools/ctil/resolute/horizon), whose SVCs and IPC requests tools/horizon/hzgen.lisp makes from src/os/horizon.
# Guest memory is a window of XSPE_HOST_MEM_WINDOW bytes of the heap.
# horizon_kit_target(<kit.c> <kit_host.h>): the target ${XSPE_PREFIX}, with <kit>.nro beside its ELF.
if(NOT CMAKE_C_COMPILER_ID STREQUAL "Clang")
    message(FATAL_ERROR "XSPE_PLATFORM=horizon needs clang (its AArch64 output), not ${CMAKE_C_COMPILER_ID}")
endif()
get_filename_component(xspe_hz_ccdir "${CMAKE_C_COMPILER}" DIRECTORY)
find_program(XSPE_LLD NAMES ld.lld ld.lld-23 HINTS "${xspe_hz_ccdir}")
find_program(XSPE_LLVM_OBJCOPY NAMES llvm-objcopy llvm-objcopy-23 HINTS "${xspe_hz_ccdir}")
if(NOT XSPE_LLD OR NOT XSPE_LLVM_OBJCOPY)
    message(FATAL_ERROR "XSPE_PLATFORM=horizon needs ld.lld (XSPE_LLD) and llvm-objcopy (XSPE_LLVM_OBJCOPY)")
endif()

include(${PROJECT_SOURCE_DIR}/tools/horizon/hzgen.cmake)

function(horizon_kit_target kit_c kit_host_h)
    set(rt ${PROJECT_SOURCE_DIR}/tools/ctil/resolute)
    set(srcs ${rt}/horizon/start.c ${rt}/horizon/horizon.c ${rt}/horizon/hzrt.c ${rt}/horizon/hzmath.c)
    set(hzsys ${XSPE_GEN_DIR}/hzsys.h)
    set(callers ${rt}/horizon/horizon.c ${rt}/horizon/hzsend.h)
    # the recompiler's code, mapped from the heap (horizon/codehz.c)
    if(NOT XSPE_MACHINE_INTERP)
        list(APPEND srcs ${rt}/horizon/codehz.c)
        list(APPEND callers ${rt}/horizon/codehz.c)
    endif()
    xspe_hzgen(${hzsys} "${callers}")

    add_executable(${XSPE_PREFIX} ${kit_c} ${srcs} ${hzsys} ${kit_host_h})
    set_target_properties(${XSPE_PREFIX} PROPERTIES OUTPUT_NAME ${XSPE_KIT_NAME} SUFFIX .elf)
    set_source_files_properties(${rt}/horizon/start.c ${rt}/horizon/hzrt.c ${rt}/horizon/hzmath.c
        PROPERTIES COMPILE_OPTIONS -fno-builtin)
    set_source_files_properties(${kit_c} PROPERTIES COMPILE_OPTIONS
        "-Wno-unused-variable;-Wno-unused-label;-Wno-unused-parameter;-Wno-unused-function;-Wno-unused-but-set-variable")
    # the building CPU's flags (XSPE_NATIVE_CFLAGS, add_compile_options) are another CPU's: off
    get_target_property(opts ${XSPE_PREFIX} COMPILE_OPTIONS)
    if(opts)
        list(REMOVE_ITEM opts ${XSPE_NATIVE_CFLAGS})
        set_target_properties(${XSPE_PREFIX} PROPERTIES COMPILE_OPTIONS "${opts}")
    endif()
    xspe_horizon_flags(cflags ldflags ${PROJECT_SOURCE_DIR} ${XSPE_LLD})
    target_compile_options(${XSPE_PREFIX} PRIVATE ${cflags})
    string(TOUPPER ${XSPE_AUDIO_HOST_IS} audio_u)
    string(TOUPPER ${XSPE_PREFIX} env_u)
    string(TOUPPER ${XSPE_INPUT_HOST_IS} input_u)
    string(TOUPPER ${XSPE_FILE_HOST_IS} file_u)
    target_compile_definitions(${XSPE_PREFIX} PRIVATE CTIL_PREFIX=${XSPE_PREFIX}
        "CTIL_ENV_PREFIX=\"${env_u}_\"" CTIL_ONE_THREAD CTIL_WINDOW_NO_VULKAN
        CTIL_MEM_WINDOW=${XSPE_HOST_MEM_WINDOW}u
        CTIL_AUDIO_HOST="${XSPE_AUDIO_HOST_IS}" CTIL_AUDIO_${audio_u} CTIL_INPUT_${input_u} CTIL_FILE_${file_u}
        "CTIL_HOST_H=\"${XSPE_PREFIX}_host.h\"")
    if(NOT XSPE_MACHINE_INTERP)
        target_compile_definitions(${XSPE_PREFIX} PRIVATE CTIL_HZ_CODE_MIB=${XSPE_HORIZON_CODE_MIB})
    endif()
    if(XSPE_MACHINE_KIND STREQUAL "handheld")
        target_compile_definitions(${XSPE_PREFIX} PRIVATE CTIL_HID_ONE_PLAYER)
    endif()
    if(XSPE_AUDIO_FREE)
        target_compile_definitions(${XSPE_PREFIX} PRIVATE CTIL_AUDIO_PACE_FREE)
    endif()
    if(XSPE_MEDIA_HOST_IS STREQUAL "lisp")
        target_compile_definitions(${XSPE_PREFIX} PRIVATE CTIL_MEDIA_LISP)
    endif()
    xspe_window_target(${XSPE_PREFIX} ${rt} ${rt} OFF)
    xspe_horizon_includes(incs ${PROJECT_SOURCE_DIR})
    target_include_directories(${XSPE_PREFIX} PRIVATE ${CMAKE_BINARY_DIR} ${incs} ${XSPE_GEN_DIR})
    target_include_directories(${XSPE_PREFIX} SYSTEM PRIVATE ${rt}/common/inc)
    target_link_options(${XSPE_PREFIX} PRIVATE ${ldflags})
    set_property(TARGET ${XSPE_PREFIX} APPEND PROPERTY LINK_DEPENDS ${rt}/horizon/nro.ld)
    add_custom_command(TARGET ${XSPE_PREFIX} POST_BUILD VERBATIM
        COMMAND ${XSPE_LLVM_OBJCOPY} -O binary $<TARGET_FILE:${XSPE_PREFIX}>
            ${CMAKE_BINARY_DIR}/${XSPE_KIT_NAME}.nro
        BYPRODUCTS ${CMAKE_BINARY_DIR}/${XSPE_KIT_NAME}.nro)
endfunction()
