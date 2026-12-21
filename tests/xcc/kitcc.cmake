# SPDX-License-Identifier: GPL-3.0-or-later
# XSPE_KIT_CC and XSPE_TOOLS_CC (cmake/kitcc.cmake, docs/run.md "The kit's compiler" and "The tools'
# compiler"): each value they refuse, refused with the value given and what they take (kitcc_refuse.cmake),
# each with a value that is not the default; and xcc taken where it builds. Script runs: no build of the kit,
# no xcc needed.
set(kitcc_run ${CMAKE_COMMAND} -DSCRIPT=${PROJECT_SOURCE_DIR}/cmake/kitcc.cmake)
set(kitcc_check -P ${CMAKE_CURRENT_LIST_DIR}/kitcc_refuse.cmake)
set(kitcc_x86 "-DPROCESSOR=x86_64|-DXSPE_PLATFORM=unix|-DCOMPILER=/usr/bin/cc")
foreach(o KIT TOOLS)
    if(o STREQUAL "KIT")
        set(n kit_cc)
    else()
        set(n tools_cc)
    endif()
    string(CONCAT kitcc_said "XSPE_${o}_CC=gcc is not one of: cc (the build's C compiler, /usr/bin/cc), "
        "xcc (tools/xcc and tools/cbcaot)")
    add_test(NAME ${n}_unknown
        COMMAND ${kitcc_run} "-DARGS=-DXSPE_${o}_CC=gcc|${kitcc_x86}" "-DEXPECT=${kitcc_said}" ${kitcc_check})
    add_test(NAME ${n}_no_xcc
        COMMAND ${kitcc_run} "-DARGS=-DXSPE_${o}_CC=xcc|-DXSPE_BUILD_XCC=OFF|${kitcc_x86}"
            "-DEXPECT=XSPE_${o}_CC=xcc needs -DXSPE_BUILD_XCC=ON (given OFF)" ${kitcc_check})
    string(CONCAT kitcc_said "XSPE_${o}_CC=xcc needs tools/cbcaot, which builds on x86-64, AArch64, or RISC-V 64 with the unix resolute"
        "|this build is ppc64le, XSPE_PLATFORM=unix")
    add_test(NAME ${n}_no_cbcaot
        COMMAND ${kitcc_run} "-DARGS=-DXSPE_${o}_CC=xcc|-DXSPE_BUILD_XCC=ON|-DPROCESSOR=ppc64le|-DXSPE_PLATFORM=unix"
            "-DEXPECT=${kitcc_said}" ${kitcc_check})
    add_test(NAME ${n}_taken
        COMMAND ${kitcc_run} "-DARGS=-DXSPE_${o}_CC=xcc|-DXSPE_BUILD_XCC=ON|${kitcc_x86}" ${kitcc_check})
    add_test(NAME ${n}_taken_a64
        COMMAND ${kitcc_run} "-DARGS=-DXSPE_${o}_CC=xcc|-DXSPE_BUILD_XCC=ON|-DPROCESSOR=aarch64|-DXSPE_PLATFORM=unix|-DCOMPILER=/usr/bin/cc" ${kitcc_check})
    add_test(NAME ${n}_taken_rv64
        COMMAND ${kitcc_run} "-DARGS=-DXSPE_${o}_CC=xcc|-DXSPE_BUILD_XCC=ON|-DPROCESSOR=riscv64|-DXSPE_PLATFORM=unix|-DCOMPILER=/usr/bin/cc" ${kitcc_check})
    add_test(NAME ${n}_taken_win64
        COMMAND ${kitcc_run} "-DARGS=-DXSPE_${o}_CC=xcc|-DXSPE_BUILD_XCC=ON|-DPROCESSOR=AMD64|-DXSPE_PLATFORM=win32|-DWIN32=1|-DCOMPILER=clang" ${kitcc_check})
    add_test(NAME ${n}_taken_win_arm64
        COMMAND ${kitcc_run} "-DARGS=-DXSPE_${o}_CC=xcc|-DXSPE_BUILD_XCC=ON|-DPROCESSOR=ARM64|-DXSPE_PLATFORM=win32|-DWIN32=1|-DCOMPILER=clang" ${kitcc_check})
endforeach()
add_test(NAME kit_cc_format_elf
    COMMAND ${CMAKE_COMMAND} -DXSPE_PLATFORM=unix -DAPPLE=0 -DWIN32=0 -DCHECK_OBJ_FORMAT=elf -P ${PROJECT_SOURCE_DIR}/cmake/kitcc.cmake)
add_test(NAME kit_cc_format_coff
    COMMAND ${CMAKE_COMMAND} -DXSPE_PLATFORM=win32 -DAPPLE=0 -DWIN32=1 -DCHECK_OBJ_FORMAT=coff -P ${PROJECT_SOURCE_DIR}/cmake/kitcc.cmake)
add_test(NAME kit_cc_format_macho
    COMMAND ${CMAKE_COMMAND} -DXSPE_PLATFORM=unix -DAPPLE=1 -DWIN32=0 -DCHECK_OBJ_FORMAT=macho -P ${PROJECT_SOURCE_DIR}/cmake/kitcc.cmake)
# K1: xspe_kit_cc_hosts_check refuses hosts requiring the system C library with standalone CMAKE_C_COMPILER_ID=XCC,
# accepts self-contained / raw hosts, and allows hybrid XSPE_KIT_CC=xcc + host cc linker builds (as kit_xcc does)
# to link against system C libraries.
set(kitcc_raw "-DCHECK_HOSTS=1|-DXSPE_GPU=sw|-DXSPE_AUDIO_HOST=tinyalsa|-DXSPE_WINDOW_HOST=x11_raw|-DXSPE_INPUT_HOST=evdev|-DXSPE_MEDIA_HOST=none")
add_test(NAME kit_cc_hosts_raw_ok
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|${kitcc_raw}" ${kitcc_check})
add_test(NAME kit_cc_hosts_xcc_id_raw_ok
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=cc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DXSPE_GPU=amdgpu|-DXSPE_AUDIO_HOST=oss|-DXSPE_WINDOW_HOST=wayland_raw|-DXSPE_INPUT_HOST=none|-DXSPE_MEDIA_HOST=i915" ${kitcc_check})
add_test(NAME kit_cc_hosts_cc_syslib_ok
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=cc|-DCOMPILER_ID=Clang|-DCHECK_HOSTS=1|-DXSPE_GPU=vk|-DXSPE_AUDIO_HOST=pipewire|-DXSPE_WINDOW_HOST=x11_xcb|-DXSPE_INPUT_HOST=x11_xinput|-DXSPE_MEDIA_HOST=ffmpeg" ${kitcc_check})
add_test(NAME kit_cc_hosts_xcc_hybrid_syslib_ok
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|-DCOMPILER_ID=Clang|-DCHECK_HOSTS=1|-DXSPE_GPU=vk|-DXSPE_AUDIO_HOST=pipewire|-DXSPE_WINDOW_HOST=x11_xcb|-DXSPE_INPUT_HOST=x11_xinput|-DXSPE_MEDIA_HOST=ffmpeg" ${kitcc_check})
add_test(NAME kit_cc_hosts_refuse_vk
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DXSPE_GPU=vk|-DXSPE_AUDIO_HOST=none|-DXSPE_WINDOW_HOST=none|-DXSPE_INPUT_HOST=none|-DXSPE_MEDIA_HOST=none"
        "-DEXPECT=CMAKE_C_COMPILER_ID=XCC cannot link host back ends|XSPE_GPU=vk needs the system Vulkan/ROCm loader" ${kitcc_check})
add_test(NAME kit_cc_hosts_refuse_pipewire
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DXSPE_GPU=sw|-DXSPE_AUDIO_HOST=pipewire|-DXSPE_WINDOW_HOST=none|-DXSPE_INPUT_HOST=none|-DXSPE_MEDIA_HOST=none"
        "-DEXPECT=XSPE_AUDIO_HOST=pipewire needs a system audio library|tinyalsa" ${kitcc_check})
add_test(NAME kit_cc_hosts_refuse_x11_xcb
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DXSPE_GPU=sw|-DXSPE_AUDIO_HOST=none|-DXSPE_WINDOW_HOST=x11_xcb|-DXSPE_INPUT_HOST=none|-DXSPE_MEDIA_HOST=none"
        "-DEXPECT=XSPE_WINDOW_HOST=x11_xcb needs a system window library|x11_raw" ${kitcc_check})
add_test(NAME kit_cc_hosts_refuse_sdl3_input
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DXSPE_GPU=sw|-DXSPE_AUDIO_HOST=none|-DXSPE_WINDOW_HOST=none|-DXSPE_INPUT_HOST=sdl3|-DXSPE_MEDIA_HOST=none"
        "-DEXPECT=XSPE_INPUT_HOST=sdl3 needs a system input library|evdev" ${kitcc_check})
add_test(NAME kit_cc_hosts_refuse_ffmpeg
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DXSPE_GPU=sw|-DXSPE_AUDIO_HOST=none|-DXSPE_WINDOW_HOST=none|-DXSPE_INPUT_HOST=none|-DXSPE_MEDIA_HOST=ffmpeg"
        "-DEXPECT=XSPE_MEDIA_HOST=ffmpeg needs FFmpeg/system C libraries|none" ${kitcc_check})
add_test(NAME kit_cc_hosts_refuse_xcc_compiler_id
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=cc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DXSPE_GPU=vk-rocm|-DXSPE_AUDIO_HOST=pulse|-DXSPE_WINDOW_HOST=x11_xlib|-DXSPE_INPUT_HOST=x11_core|-DXSPE_MEDIA_HOST=ffmpeg"
        "-DEXPECT=CMAKE_C_COMPILER_ID=XCC cannot link|XSPE_GPU=vk-rocm|XSPE_AUDIO_HOST=pulse|XSPE_WINDOW_HOST=x11_xlib|XSPE_INPUT_HOST=x11_core|XSPE_MEDIA_HOST=ffmpeg" ${kitcc_check})
# the ctil every step of this tree runs is XSPE_TOOLS_CC's (xcc itself is lowered from Lisp by ctil2)
set(toolscc_tools $<TARGET_FILE:ctil> $<TARGET_FILE:ctil_moved>)
if(CMAKE_NM)
    add_test(NAME tools_cc_built COMMAND ${CMAKE_COMMAND} -DNM=${CMAKE_NM} -DCC=${XSPE_TOOLS_CC}
        "-DTOOLS=${toolscc_tools}" -P ${CMAKE_CURRENT_LIST_DIR}/toolscc_built.cmake)
endif()
# regression: Win32-only headers (<io.h>, <process.h>, <windows.h>) in tools/btil/src must be guarded with !defined(__xspe_cc__)
if(TARGET xcc)
    add_test(NAME tools_cc_win32_pool_xcc
        COMMAND $<TARGET_FILE:xcc> --bitcode -o ${CMAKE_CURRENT_BINARY_DIR}/tools_cc_win32_pool.img
            -DCTIL_NO_POOL -DCTIL_NO_GPU -D_WIN32=1
            -I${PROJECT_SOURCE_DIR}/tools/btil/src -I${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
            ${PROJECT_SOURCE_DIR}/tools/btil/src/pool.c)
endif()
