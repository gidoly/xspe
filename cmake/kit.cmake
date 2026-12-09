# SPDX-License-Identifier: GPL-3.0-or-later
# The emulator binary (docs/run.md): ctil lowers the build's machine, the
# recompiler, the presenter and the machine's entry (XSPE_MAIN) to one C
# file, compiled with the unix and vulkan resolutes (and sdl3 when SDL 3 is
# installed: the window, input, audio). The target is named after the C
# prefix (XSPE_PREFIX, default kit); the binary is XSPE_KIT_NAME below.
include(${PROJECT_SOURCE_DIR}/src/files.cmake)
string(TOUPPER ${XSPE_PREFIX} xspe_env_prefix)
# The binary's name (docs/run.md, "The binary's name"): <prefix>.<console>.<model>.<mode> in lower case,
# kit.ps3.cell.hle. The console is XSPE_MACHINE and the mode XSPE_MODE. The model is the machine's main CPU,
# XSPE_MACHINE_CPU in its machine.cmake (the model its window's title gives); a machine that names none takes
# the first model of its first guest's XSPE_<ISA>_MODELS (the 2600's mos6507, the JVM's se21), and a guest
# without models gives its ISA's name (the PS4's x86). Several builds then sit in one folder without a clash.
# The target stays ${XSPE_PREFIX}: ninja's target, $<TARGET_FILE:kit> in the tests and the custom targets keep
# their names. On MS-DOS the binary has the same name and no suffix: DOS sees its 8.3 part, KIT.PS3.
set(xspe_kit_model ${XSPE_MACHINE_CPU})
if(NOT xspe_kit_model AND XSPE_GUESTS)
    list(GET XSPE_GUESTS 0 xspe_kit_guest)
    string(TOUPPER ${xspe_kit_guest} xspe_kit_isa)
    if(XSPE_${xspe_kit_isa}_MODELS)
        list(GET XSPE_${xspe_kit_isa}_MODELS 0 xspe_kit_model)
    else()
        set(xspe_kit_model ${xspe_kit_guest})
    endif()
endif()
if(NOT xspe_kit_model)
    message(FATAL_ERROR "the binary's name has no model: src/sys/${XSPE_MACHINE}/machine.cmake sets no "
        "XSPE_MACHINE_CPU and no XSPE_GUESTS")
endif()
string(TOLOWER "${XSPE_PREFIX}.${XSPE_MACHINE}.${xspe_kit_model}.${XSPE_MODE}" XSPE_KIT_NAME)
set(xspe_rt ${PROJECT_SOURCE_DIR}/tools/ctil/resolute)
# the compiler of kit.c: the build's (cc) or tools/xcc with tools/cbcaot (xcc)
include(${PROJECT_SOURCE_DIR}/cmake/kitcc.cmake)

find_path(XSPE_VULKAN_INCLUDE vulkan/vulkan.h HINTS "$ENV{VULKAN_SDK}/Include")
if(WIN32)
    find_library(XSPE_VULKAN_LIB NAMES vulkan-1 vulkan HINTS "$ENV{VULKAN_SDK}/Lib")
else()
    find_library(XSPE_VULKAN_LIB vulkan)
endif()
find_path(XSPE_SDL3_INCLUDE SDL3/SDL.h)
find_library(XSPE_SDL3_LIBRARY SDL3)
find_program(XSPE_RSVG_CONVERT rsvg-convert)
include(${PROJECT_SOURCE_DIR}/cmake/window.cmake)
option(XSPE_WITH_SDL3 "the binary opens a window, reads input and plays audio with SDL 3" ON)
option(XSPE_WITH_FFMPEG "the media layer decodes the consoles' audio and pictures with FFmpeg, built from the source cpmfile.json pins (cmake/ffmpeg.cmake)" ON)

option(XSPE_WITH_VULKAN "the binary has the Vulkan presenter (OFF: tools/ctil/resolute/nogpu, runs with --no-gpu only)" ON)
option(XSPE_WITH_METAL "the binary has the Metal presenter (OFF: tools/ctil/resolute/nogpu/nogpu_mtl.c, runs with --no-gpu only)" ON)
set(XSPE_HOST_C_FLAGS)
set(XSPE_HOST_LINK_FLAGS)
if(XSPE_HOST STREQUAL "i386")
    include(${PROJECT_SOURCE_DIR}/cmake/i386host.cmake)
endif()
# MS-DOS (XSPE_PLATFORM=dos): the dos resolute, a freestanding ELF for the loader XSPE.COM
# The GPU host's resolutes: vulkan (the device layer, with sdl3's window), or on the Voodoo
# (XSPE_GPU=voodoo) voodoo (the card through PCI: on MS-DOS the dos resolute's) and screen (the
# reference's picture in a window or offscreen, tools/ctil/resolute/screen)
if(XSPE_GPU STREQUAL "voodoo")
    set(xspe_gpu_resolutes voodoo,screen)
    set(xspe_dos_gpu_resolutes "")
elseif(XSPE_GPU STREQUAL "i915")
    # an Intel GPU: its kernel driver through the unix resolute's device primitives (src/isa/i915/drm.lisp),
    # pictures on screen
    set(xspe_gpu_resolutes screen)
elseif(XSPE_GPU STREQUAL "sw")
    # the CPU: the software rasterizer's pictures on screen (a window, or offscreen)
    set(xspe_gpu_resolutes screen)
elseif(XSPE_GPU STREQUAL "sgx")
    # the SGX: no resolute of a Vita yet, the reference SGX (src/isa/gxm/ref.lisp), its pictures on screen
    set(xspe_gpu_resolutes screen)
elseif(XSPE_GPU STREQUAL "pica")
    # the PICA200 (tools/ctil/resolute/pica: no GPU on unix) and screen, as on the Voodoo
    set(xspe_gpu_resolutes pica,screen)
    set(xspe_dos_gpu_resolutes "")
elseif(XSPE_GPU STREQUAL "mtl")
    if(XSPE_WITH_METAL AND NOT APPLE)
        message(FATAL_ERROR "XSPE_GPU=mtl with XSPE_WITH_METAL=ON requires an Apple platform")
    endif()
    set(xspe_gpu_resolutes metal)
    set(xspe_dos_gpu_resolutes "")
elseif(XSPE_GPU STREQUAL "dx12")
    if(NOT WIN32)
        message(FATAL_ERROR "XSPE_GPU=dx12 requires Windows")
    endif()
    set(xspe_gpu_resolutes dx12)
    set(xspe_dos_gpu_resolutes "")
else()
    set(xspe_gpu_resolutes vulkan)
    set(xspe_dos_gpu_resolutes ,vulkan)
endif()
# The ROCm host (XSPE_GPU=vk-rocm, rocm): the hsa resolute beside the others (src/isa/rdna/host.lisp's calls: ROCm's
# HSA runtime by dlopen, compiled against the headers of XSPE_ROCM_DIR)
set(xspe_rocm_rt OFF)
if(XSPE_GPU STREQUAL "vk-rocm" OR XSPE_GPU STREQUAL "rocm")
    if(NOT EXISTS "${XSPE_ROCM_DIR}/include/hsa/hsa.h")
        message(FATAL_ERROR "XSPE_GPU=${XSPE_GPU}: the kit's hsa resolute needs ROCm's headers, and XSPE_ROCM_DIR="
            "'${XSPE_ROCM_DIR}' has no include/hsa/hsa.h (give -DXSPE_ROCM_DIR=<a ROCm prefix>)")
    endif()
    set(xspe_rocm_rt ON)
    string(APPEND xspe_gpu_resolutes ,hsa)
endif()
if(XSPE_PLATFORM STREQUAL "dos" AND XSPE_WITH_EXPLORE)
    # --explore reads its FILE with the C library (host-arg-file-read), which the dos resolute has not
    message(FATAL_ERROR "XSPE_WITH_EXPLORE=ON on MS-DOS: the dos resolute does not read --explore's FILE "
        "(host-arg-file-read, src/run/explore.lisp); -DXSPE_WITH_EXPLORE=OFF")
endif()
if(XSPE_PLATFORM STREQUAL "dos")
    include(${PROJECT_SOURCE_DIR}/cmake/dosplat.cmake)
    set(xspe_resolutes dos${xspe_dos_gpu_resolutes})
elseif(WIN32)
    set(xspe_resolutes win32,${xspe_gpu_resolutes})
else()
    set(xspe_resolutes unix,${xspe_gpu_resolutes})
endif()

if(XSPE_HOST_MISSING)
    # src/files.cmake warned what the host lacks
    message(STATUS "XSPE_HOST=${XSPE_HOST} is incomplete: the emulator binary is not built")
elseif(XSPE_GPU STREQUAL "voodoo" OR XSPE_GPU STREQUAL "sgx" OR XSPE_GPU STREQUAL "pica" OR XSPE_GPU STREQUAL "i915" OR XSPE_GPU STREQUAL "sw" OR XSPE_GPU STREQUAL "dx12" OR (XSPE_GPU STREQUAL "mtl" AND (APPLE OR NOT XSPE_WITH_METAL)) OR NOT XSPE_WITH_VULKAN OR (XSPE_VULKAN_INCLUDE AND XSPE_VULKAN_LIB))
    set(kit_c ${CMAKE_BINARY_DIR}/${XSPE_PREFIX}.c)
    set(kit_lisp ${XSPE_LISP})
    # the PPU -> x86-64 plans, searched once per change of what they depend on
    # (cmake/isplans.cmake) and loaded right before src/isel/recplans.lisp, which keeps the
    # recompiler's plans before the machine's own areas
    if("ppcx86" IN_LIST xspe_isel_host_pairs)
        # the x86-64 tiles they are searched with, made once (cmake/x86tiles.lisp): making them
        # samples every flag pair
        set(kit_tiles ${XSPE_GEN_DIR}/x86tiles.lisp)
        set(kit_tiles_in ${XSPE_CORE} ${XSPE_X86} ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86})
        add_custom_command(OUTPUT ${kit_tiles}
            COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DINPUT=${kit_tiles_in}"
                -DSCRIPT=${PROJECT_SOURCE_DIR}/cmake/x86tiles.lisp -DOUT=${kit_tiles}
                ${xspe_isplans_cache} -P ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
            DEPENDS ctil ${kit_tiles_in} ${PROJECT_SOURCE_DIR}/cmake/x86tiles.lisp ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
                ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp
            COMMENT "isel: the x86-64 tiles"
            VERBATIM)
        set(kit_plans ${XSPE_GEN_DIR}/ppcx86pl.lisp)
        set(kit_plans_in ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_PPC} ${XSPE_X86} ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86} ${kit_tiles} ${XSPE_ISEL_PPCX86})
        add_custom_command(OUTPUT ${kit_plans}
            COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DINPUT=${kit_plans_in}"
                -DSCRIPT=${PROJECT_SOURCE_DIR}/cmake/isplans.lisp -DOUT=${kit_plans}
                -DWORKERS=${XSPE_CTIL_WORKERS} ${xspe_isplans_cache} -P ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
            DEPENDS ctil ${kit_plans_in} ${PROJECT_SOURCE_DIR}/cmake/isplans.lisp ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
                ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp
            COMMENT "isel: the PPU -> x86-64 plans"
            VERBATIM)
        list(FIND kit_lisp ${PROJECT_SOURCE_DIR}/src/isel/recplans.lisp at)
        if(at LESS 0)
            message(FATAL_ERROR "kit.cmake: no src/isel/recplans.lisp in XSPE_LISP")
        endif()
        list(INSERT kit_lisp ${at} ${kit_plans})
    endif()
    # the PPU -> IA-32 plans (src/isel/ppci386.lisp), the same way: searched with what the kit
    # loads up to that file
    if("ppci386" IN_LIST xspe_isel_host_pairs)
        list(FIND kit_lisp ${PROJECT_SOURCE_DIR}/src/isel/ppci386.lisp at)
        if(at LESS 0)
            message(FATAL_ERROR "kit.cmake: no src/isel/ppci386.lisp in XSPE_LISP")
        endif()
        math(EXPR n "${at} + 1")
        list(SUBLIST kit_lisp 0 ${n} kit_plans_in)
        set(kit_plans ${XSPE_GEN_DIR}/ppci386pl.lisp)
        set(script ${XSPE_GEN_DIR}/ppci386pl.in.lisp)
        file(WRITE ${script} "(in-package :isel)\n(dump-ppu-i386-tilings)\n")
        add_custom_command(OUTPUT ${kit_plans}
            COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DINPUT=${kit_plans_in}"
                -DSCRIPT=${script} -DOUT=${kit_plans}
                -DWORKERS=${XSPE_CTIL_WORKERS} -P ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
            DEPENDS ctil ${kit_plans_in} ${script} ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
                ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp
            COMMENT "isel: the PPU -> IA-32 plans"
            VERBATIM)
        list(FIND kit_lisp ${PROJECT_SOURCE_DIR}/src/isel/recplans.lisp at)
        if(at LESS 0)
            message(FATAL_ERROR "kit.cmake: no src/isel/recplans.lisp in XSPE_LISP")
        endif()
        list(INSERT kit_lisp ${at} ${kit_plans})
    endif()
    # the AArch32 -> x86-64 plans, the same way, searched in parts at once
    # (src/isel/a32x86.lisp, DUMP-A32-X86-TILINGS's SHARD)
    if("a32x86" IN_LIST xspe_isel_host_pairs)
        set(a32_shards 3)
        set(a32_plans)
        set(a32_plans_in ${XSPE_CORE} ${XSPE_A32} ${XSPE_X86} ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86}
            ${PROJECT_SOURCE_DIR}/src/isel/a32x86.lisp)
        math(EXPR a32_last "${a32_shards} - 1")
        # the parts run at once: the workers shared among them
        math(EXPR a32_workers "(${XSPE_CTIL_WORKERS} + ${a32_shards} - 1) / ${a32_shards}")
        foreach(k RANGE ${a32_last})
            set(out ${XSPE_GEN_DIR}/a32x86pl${k}.lisp)
            set(script ${XSPE_GEN_DIR}/a32x86pl${k}.in.lisp)
            file(WRITE ${script} "(in-package :isel)\n(dump-a32-x86-tilings ${k} ${a32_shards})\n")
            add_custom_command(OUTPUT ${out}
                COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DINPUT=${a32_plans_in}"
                    -DSCRIPT=${script} -DOUT=${out} -DWORKERS=${a32_workers}
                    ${xspe_isplans_cache} -P ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
                DEPENDS ctil ${a32_plans_in} ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
                    ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp
                COMMENT "isel: the AArch32 -> x86-64 plans, part ${k}"
                VERBATIM)
            list(APPEND a32_plans ${out})
        endforeach()
        list(FIND kit_lisp ${PROJECT_SOURCE_DIR}/src/rec/package.lisp at)
        if(at LESS 0)
            message(FATAL_ERROR "kit.cmake: no src/rec/package.lisp in XSPE_LISP")
        endif()
        list(INSERT kit_lisp ${at} ${a32_plans})
    endif()
    # the Voodoo2 pair's table of the units (src/isel/rdpvd.lisp), made once per change of what it
    # depends on (cmake/rdpvdkeys.lisp) and loaded before rdpvd.lisp
    list(FIND kit_lisp ${PROJECT_SOURCE_DIR}/src/isel/rdpvd.lisp at)
    if(at GREATER_EQUAL 0)
        set(kit_keys ${XSPE_GEN_DIR}/rdpvdkeys.lisp)
        set(kit_keys_in ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_RDP} ${XSPE_VOODOO} ${PROJECT_SOURCE_DIR}/src/isel/rdpvd.lisp)
        add_custom_command(OUTPUT ${kit_keys}
            COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DINPUT=${kit_keys_in}"
                -DSCRIPT=${PROJECT_SOURCE_DIR}/cmake/rdpvdkeys.lisp -DOUT=${kit_keys}
                ${xspe_isplans_cache} -P ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
            DEPENDS ctil ${kit_keys_in} ${PROJECT_SOURCE_DIR}/cmake/rdpvdkeys.lisp ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
                ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp
            COMMENT "isel: the Voodoo2 pair's table of the units"
            VERBATIM)
        list(INSERT kit_lisp ${at} ${kit_keys})
    endif()
    # the Voodoo's PCI and window (src/isa/voodoo/host.lisp): the dos resolute has them, on unix
    # the voodoo resolute
    if(XSPE_VOODOO_GPU AND NOT XSPE_PLATFORM STREQUAL "dos" AND NOT XSPE_GPU STREQUAL "voodoo")
        set(xspe_resolutes ${xspe_resolutes},voodoo)
    endif()
    if(XSPE_GPU STREQUAL "mtl")
        set(xspe_gpu_limits_target mtl_limits)
    else()
        set(xspe_gpu_limits_target vk_limits)
    endif()
    add_custom_command(OUTPUT ${kit_c}
        COMMAND ${CMAKE_COMMAND} -E env CTIL_WORKERS=${XSPE_CTIL_WORKERS} XSPE_SEARCH_CACHE=${xspe_search_cache}
            $<TARGET_FILE:ctil> --emit ${kit_c} ${xspe_ctil_cache_args} -R ${xspe_resolutes} --prefix ${XSPE_PREFIX} ${kit_lisp} ${XSPE_MAIN}
        DEPENDS ctil ${xspe_gpu_limits_target} ${kit_lisp} ${XSPE_MAIN} ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp
        COMMENT "ctil: the ${XSPE_MACHINE} machine to C"
        VERBATIM)
    if(XSPE_PLATFORM STREQUAL "dos")
        dos_kit_target(${kit_c})
        return()
    endif()
    if(XSPE_GPU STREQUAL "voodoo")
        set(xspe_gpu_rt ${xspe_rt}/voodoo/voodoo.c ${xspe_rt}/screen/screen.c)
    elseif(XSPE_GPU STREQUAL "sgx" OR XSPE_GPU STREQUAL "i915" OR XSPE_GPU STREQUAL "sw")
        set(xspe_gpu_rt ${xspe_rt}/screen/screen.c)
    elseif(XSPE_GPU STREQUAL "pica")
        set(xspe_gpu_rt ${xspe_rt}/pica/pica.c ${xspe_rt}/screen/screen.c)
    elseif(XSPE_GPU STREQUAL "mtl")
        if(XSPE_WITH_METAL)
            set(xspe_gpu_rt ${xspe_rt}/metal/metal.m ${xspe_rt}/metal/present.m ${xspe_rt}/metal/guest.c)
            set_source_files_properties(${xspe_rt}/metal/metal.m ${xspe_rt}/metal/present.m
                PROPERTIES COMPILE_OPTIONS "-fno-objc-arc")
        else()
            set(xspe_gpu_rt ${xspe_rt}/nogpu/nogpu_mtl.c)
        endif()
    elseif(XSPE_GPU STREQUAL "dx12")
        set(xspe_gpu_rt ${xspe_rt}/dx12/dx12.c ${xspe_rt}/dx12/present.c)
    elseif(XSPE_WITH_VULKAN)
        set(xspe_gpu_rt ${xspe_rt}/vulkan/vulkan.c ${xspe_rt}/vulkan/present.c)
    else()
        set(xspe_gpu_rt ${xspe_rt}/nogpu/nogpu.c)
    endif()
    if(XSPE_VOODOO_GPU AND NOT XSPE_GPU STREQUAL "voodoo")
        list(APPEND xspe_gpu_rt ${xspe_rt}/voodoo/voodoo.c)
    endif()
    if(xspe_rocm_rt)
        list(APPEND xspe_gpu_rt ${xspe_rt}/hsa/hsa.c)
    endif()
    if(WIN32)
        set(xspe_os_rt ${xspe_rt}/win32/win32.c ${xspe_rt}/unix/media.c ${xspe_rt}/win32/net.c)
    else()
        set(xspe_os_rt ${xspe_rt}/unix/unix.c ${xspe_rt}/unix/media.c ${xspe_rt}/unix/net.c)
    endif()
    # a cc build with tools/xcc, where tools/cbcaot builds: the kit's twin beside it, kit.c by xcc (below)
    set(kit_twin OFF)
    if(XSPE_KIT_CC STREQUAL "cc" AND XSPE_BUILD_XCC AND xspe_kit_cc_aot_here)
        set(kit_twin ON)
    endif()
    if(XSPE_KIT_CC STREQUAL "xcc" OR kit_twin)
        # kit.c by xcc and cbcaot (cmake/kitcc-aot.cmake): the object of its image's blocks in its place, made
        # with the definitions and include directories the C compiler would have given it
        set(kit_aot ${CMAKE_BINARY_DIR}/${XSPE_PREFIX}.aot.o)
        file(GLOB kit_rt_headers ${xspe_rt}/*/*.h)
        add_custom_command(OUTPUT ${kit_aot}
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> -DKITC=${kit_c}
                -DIMAGE=${CMAKE_BINARY_DIR}/${XSPE_PREFIX}.img -DOUT=${kit_aot}
                "-DDEFS=$<JOIN:$<TARGET_PROPERTY:${XSPE_PREFIX},COMPILE_DEFINITIONS>,|>"
                "-DINCS=$<JOIN:$<TARGET_PROPERTY:${XSPE_PREFIX},INCLUDE_DIRECTORIES>,|>"
                -P ${PROJECT_SOURCE_DIR}/cmake/kitcc-aot.cmake
            DEPENDS xcc cbcaot ${kit_c} ${kit_rt_headers} ${PROJECT_SOURCE_DIR}/cmake/kitcc-aot.cmake
            COMMENT "xcc and cbcaot: the ${XSPE_MACHINE} machine's C to an object"
            VERBATIM)
    endif()
    if(XSPE_KIT_CC STREQUAL "xcc")
        add_executable(${XSPE_PREFIX} ${kit_aot} ${xspe_os_rt} ${xspe_gpu_rt})
        target_link_libraries(${XSPE_PREFIX} PRIVATE cbcaot_lib)
    else()
        add_executable(${XSPE_PREFIX} ${kit_c} ${xspe_os_rt} ${xspe_gpu_rt})
    endif()
    set_target_properties(${XSPE_PREFIX} PROPERTIES OUTPUT_NAME ${XSPE_KIT_NAME})
    # Through ccache (cmake/ccache.cmake), kit.c's compile names no path outside the build tree: the resolutes'
    # headers by a link in the tree, so that the object is the same compilation in every tree whose kit.c
    # and headers hold the same bytes, and a tree takes the one another tree compiled
    set(xspe_rt_inc ${xspe_rt})
    if(xspe_ccache AND CMAKE_HOST_UNIX)
        file(CREATE_LINK ${xspe_rt} ${CMAKE_BINARY_DIR}/resolute SYMBOLIC)
        set(xspe_rt_inc ${CMAKE_BINARY_DIR}/resolute)
    endif()
    # the files the binary reads at run time from the build folder (the 3DS's shared font: cmake/ctr.cmake)
    if(TARGET ctr_shared_font)
        add_dependencies(${XSPE_PREFIX} ctr_shared_font)
    endif()
    # Horizon's shared fonts (cmake/plfont.cmake): their bytes, which the unix resolute copies (unix.h)
    if(XSPE_PL_FONTS_C)
        target_sources(${XSPE_PREFIX} PRIVATE ${XSPE_PL_FONTS_C})
        target_compile_definitions(${XSPE_PREFIX} PRIVATE CTIL_PL_FONTS)
    endif()
    target_compile_options(${XSPE_PREFIX} PRIVATE ${XSPE_HOST_C_FLAGS})
    target_link_options(${XSPE_PREFIX} PRIVATE ${XSPE_HOST_LINK_FLAGS})
    # the generated C: functions and variables it does not use are normal
    set_source_files_properties(${kit_c} PROPERTIES COMPILE_OPTIONS
        "-Wno-unused-variable;-Wno-unused-label;-Wno-unused-parameter;-Wno-unused-function;-Wno-unused-but-set-variable")
    target_compile_definitions(${XSPE_PREFIX} PRIVATE CTIL_PREFIX=${XSPE_PREFIX}
        "CTIL_ENV_PREFIX=\"${xspe_env_prefix}_\"")
    target_include_directories(${XSPE_PREFIX} PRIVATE ${xspe_rt_inc}/common ${xspe_rt_inc}/unix ${xspe_rt_inc}/win32
        ${xspe_rt_inc}/vulkan ${xspe_rt_inc}/dx12 ${xspe_rt_inc}/metal ${xspe_rt_inc}/voodoo ${xspe_rt_inc}/screen
        ${xspe_rt_inc}/pica ${xspe_rt_inc}/hsa ${XSPE_GEN_DIR})
    if(xspe_rocm_rt)
        target_include_directories(${XSPE_PREFIX} PRIVATE ${XSPE_ROCM_DIR}/include)
        target_link_libraries(${XSPE_PREFIX} PRIVATE ${CMAKE_DL_LIBS})
    endif()
    # the checkout's commit for the window's title, looked up at each build (cmake/commit.cmake)
    add_custom_target(${XSPE_PREFIX}_commit
        COMMAND ${CMAKE_COMMAND} -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${XSPE_GEN_DIR}/xspe_commit.h
            -P ${PROJECT_SOURCE_DIR}/cmake/commit.cmake
        BYPRODUCTS ${XSPE_GEN_DIR}/xspe_commit.h VERBATIM)
    add_dependencies(${XSPE_PREFIX} ${XSPE_PREFIX}_commit)
    if(XSPE_GPU STREQUAL "voodoo" OR XSPE_GPU STREQUAL "sgx" OR XSPE_GPU STREQUAL "pica" OR XSPE_GPU STREQUAL "i915" OR XSPE_GPU STREQUAL "sw" OR XSPE_GPU STREQUAL "mtl" OR XSPE_GPU STREQUAL "dx12")
        # the window without a Vulkan surface (tools/ctil/resolute/sdl3/sdl3.c)
        target_compile_definitions(${XSPE_PREFIX} PRIVATE CTIL_SDL3_NO_VULKAN)
        if(XSPE_GPU STREQUAL "mtl" AND XSPE_WITH_METAL)
            target_compile_definitions(${XSPE_PREFIX} PRIVATE CTIL_SDL3_METAL)
        endif()
    elseif(XSPE_WITH_VULKAN)
        target_include_directories(${XSPE_PREFIX} PRIVATE ${XSPE_VULKAN_INCLUDE})
    endif()
    # XSPE_NATIVE_CFLAGS come with add_compile_options (a build is for the system it is made on)
    target_compile_options(${XSPE_PREFIX} PRIVATE -O2 -Wall -Wextra)
    if(XSPE_VK_LIMITS STREQUAL "device")
        # the GPU the build's limits come from is the one the binary opens
        target_compile_definitions(${XSPE_PREFIX} PRIVATE CTIL_VK_GPU=${XSPE_VK_GPU})
    endif()
    add_dependencies(${XSPE_PREFIX} ${xspe_gpu_limits_target})
    # the unix resolute's host threads (src/sched, XSPE_THREADS_HOST)
    find_package(Threads REQUIRED)
    if(XSPE_GPU STREQUAL "mtl")
        if(XSPE_WITH_METAL)
            if(CMAKE_SYSTEM_NAME STREQUAL "iOS")
                target_link_libraries(${XSPE_PREFIX} PRIVATE "-framework Metal" "-framework QuartzCore"
                    "-framework Foundation" "-framework UIKit")
            else()
                target_link_libraries(${XSPE_PREFIX} PRIVATE "-framework Metal" "-framework QuartzCore"
                    "-framework Foundation" "-framework AppKit")
            endif()
        endif()
    elseif(XSPE_GPU STREQUAL "dx12")
        target_link_libraries(${XSPE_PREFIX} PRIVATE d3d12 dxgi dxguid)
    elseif(XSPE_WITH_VULKAN AND NOT XSPE_GPU STREQUAL "voodoo" AND NOT XSPE_GPU STREQUAL "sgx" AND NOT XSPE_GPU STREQUAL "pica" AND NOT XSPE_GPU STREQUAL "i915" AND NOT XSPE_GPU STREQUAL "sw")
        target_link_libraries(${XSPE_PREFIX} PRIVATE ${XSPE_VULKAN_LIB})
    endif()
    if(WIN32)
        target_link_libraries(${XSPE_PREFIX} PRIVATE ws2_32 iphlpapi)
    endif()
    target_link_libraries(${XSPE_PREFIX} PRIVATE m Threads::Threads)
    if(XSPE_WITH_FFMPEG)
        # the media layer's decoders (tools/ctil/resolute/unix/media.c)
        if(NOT DEFINED CPM_SOURCE_CACHE AND DEFINED ENV{CPM_SOURCE_CACHE})
            set(CPM_SOURCE_CACHE "$ENV{CPM_SOURCE_CACHE}" CACHE PATH "Directory to download CPM dependencies")
        endif()
        list(APPEND CMAKE_MODULE_PATH "${PROJECT_SOURCE_DIR}/cmake/cpmutil")
        include(CPMUtil)
        AddJsonPackage(NAME ffmpeg DOWNLOAD_ONLY FORCE_BUNDLED_PACKAGE ON)
        include(${PROJECT_SOURCE_DIR}/cmake/ffmpeg.cmake)
        target_compile_definitions(${XSPE_PREFIX} PRIVATE CTIL_HAVE_FFMPEG)
        target_link_libraries(${XSPE_PREFIX} PRIVATE FFmpeg::avcodec FFmpeg::swscale)
    endif()
    xspe_window_check(xspe_sdl3 xspe_icon xspe_window_warnings "${XSPE_WITH_SDL3}" "${XSPE_SDL3_INCLUDE}"
        "${XSPE_SDL3_LIBRARY}" "${XSPE_RSVG_CONVERT}")
    foreach(w IN LISTS xspe_window_warnings)
        message(WARNING "${w}")
    endforeach()
    if(xspe_sdl3)
        target_sources(${XSPE_PREFIX} PRIVATE ${xspe_rt}/sdl3/sdl3.c)
        target_compile_definitions(${XSPE_PREFIX} PRIVATE CTIL_HAVE_SDL3)
        target_include_directories(${XSPE_PREFIX} PRIVATE ${xspe_rt_inc}/sdl3 ${XSPE_SDL3_INCLUDE})
        target_link_libraries(${XSPE_PREFIX} PRIVATE ${XSPE_SDL3_LIBRARY})
    endif()
    if(xspe_icon)
        # the window's icon: dist/mascot.svg drawn when the binary is built (cmake/icon.cmake)
        add_custom_command(OUTPUT ${XSPE_GEN_DIR}/xspe_icon.h
            COMMAND ${CMAKE_COMMAND} -DRSVG=${XSPE_RSVG_CONVERT} -DSVG=${PROJECT_SOURCE_DIR}/dist/mascot.svg -DSIZE=256
                -DOUT=${XSPE_GEN_DIR}/xspe_icon.h -P ${PROJECT_SOURCE_DIR}/cmake/icon.cmake
            DEPENDS ${PROJECT_SOURCE_DIR}/dist/mascot.svg ${PROJECT_SOURCE_DIR}/cmake/icon.cmake VERBATIM)
        target_sources(${XSPE_PREFIX} PRIVATE ${XSPE_GEN_DIR}/xspe_icon.h)
        target_compile_definitions(${XSPE_PREFIX} PRIVATE CTIL_SDL3_ICON)
    endif()
    # The twin (docs/run.md, "The kit's compiler"): ${XSPE_PREFIX}_xcc, <binary>.xcc, the kit with kit.c's
    # object made by xcc and cbcaot, every other source, definition, include directory, option, library and
    # dependency the kit's own; xcc_kit_twin runs both and wants the same answers
    if(kit_twin)
        get_target_property(kit_srcs ${XSPE_PREFIX} SOURCES)
        list(FIND kit_srcs ${kit_c} at)
        list(REMOVE_AT kit_srcs ${at})
        add_executable(${XSPE_PREFIX}_xcc ${kit_aot} ${kit_srcs})
        set_target_properties(${XSPE_PREFIX}_xcc PROPERTIES OUTPUT_NAME ${XSPE_KIT_NAME}.xcc)
        foreach(p COMPILE_DEFINITIONS COMPILE_OPTIONS INCLUDE_DIRECTORIES LINK_OPTIONS LINK_LIBRARIES
                MANUALLY_ADDED_DEPENDENCIES)
            get_target_property(v ${XSPE_PREFIX} ${p})
            if(NOT v)
                continue()
            elseif(p STREQUAL "MANUALLY_ADDED_DEPENDENCIES")
                add_dependencies(${XSPE_PREFIX}_xcc ${v})
            else()
                set_property(TARGET ${XSPE_PREFIX}_xcc PROPERTY ${p} "${v}")
            endif()
        endforeach()
        target_link_libraries(${XSPE_PREFIX}_xcc PRIVATE cbcaot_lib)
    endif()
    # the kit compile report (tools/xcc/kitreport.py, tools/xcc/README.md): this kit.c by xcc and cbcaot, clang
    # -O2 and gcc -O2, with the kit's definitions, include directories and C flags, into <build>/kitcc-report
    if(XSPE_BUILD_XCC AND xspe_kit_cc_aot_here)
        find_program(XSPE_PYTHON3 python3)
        if(CMAKE_C_COMPILER_ID STREQUAL "Clang")
            set(kit_report_clang ${CMAKE_C_COMPILER})
        else()
            find_program(kit_report_clang clang)
        endif()
        if(CMAKE_C_COMPILER_ID STREQUAL "GNU")
            set(kit_report_gcc ${CMAKE_C_COMPILER})
        else()
            find_program(kit_report_gcc gcc)
        endif()
        add_custom_target(kit_cc_report
            COMMAND ${XSPE_PYTHON3} ${PROJECT_SOURCE_DIR}/tools/xcc/kitreport.py --kitc ${kit_c}
                --xcc $<TARGET_FILE:xcc> --cbcaot $<TARGET_FILE:cbcaot> --clang ${kit_report_clang}
                --gcc ${kit_report_gcc} --out ${CMAKE_BINARY_DIR}/kitcc-report --label ${XSPE_MACHINE}
                "-D$<JOIN:$<TARGET_PROPERTY:${XSPE_PREFIX},COMPILE_DEFINITIONS>,;-D>"
                "-I$<JOIN:$<TARGET_PROPERTY:${XSPE_PREFIX},INCLUDE_DIRECTORIES>,;-I>"
                --flag=-std=c99 --flag=-ffp-contract=off "$<LIST:TRANSFORM,${XSPE_NATIVE_CFLAGS},PREPEND,--flag=>"
            DEPENDS xcc cbcaot ${kit_c}
            COMMENT "the ${XSPE_MACHINE} kit's C by xcc, clang -O2 and gcc -O2: kitcc-report/report.md"
            COMMAND_EXPAND_LISTS VERBATIM)
    endif()
else()
    message(STATUS "no Vulkan headers or loader: the emulator binary is not built")
endif()
