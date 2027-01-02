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
        COMMAND ${kitcc_run} "-DARGS=-DXSPE_${o}_CC=xcc|-DXSPE_BUILD_XCC=ON|-DPROCESSOR=AMD64|-DXSPE_PLATFORM=win32|-DFOR_WIN32=1|-DCOMPILER=clang" ${kitcc_check})
    add_test(NAME ${n}_taken_win_arm64
        COMMAND ${kitcc_run} "-DARGS=-DXSPE_${o}_CC=xcc|-DXSPE_BUILD_XCC=ON|-DPROCESSOR=ARM64|-DXSPE_PLATFORM=win32|-DFOR_WIN32=1|-DCOMPILER=clang" ${kitcc_check})
    add_test(NAME ${n}_no_win98_cross
        COMMAND ${kitcc_run} "-DARGS=-DXSPE_${o}_CC=xcc|-DXSPE_BUILD_XCC=ON|-DPROCESSOR=x86_64|-DXSPE_PLATFORM=win32|-DFOR_WIN32=0|-DCOMPILER=/usr/bin/cc"
            "-DEXPECT=this build is x86_64, XSPE_PLATFORM=win32|-DXSPE_${o}_CC=cc takes" ${kitcc_check})
endforeach()
add_test(NAME tools_cc_macos
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_TOOLS_CC=xcc|-DXSPE_BUILD_XCC=ON|-DPROCESSOR=arm64|-DXSPE_PLATFORM=unix|-DFOR_MACOS=1|-DCOMPILER=/usr/bin/cc"
        "-DEXPECT=XSPE_TOOLS_CC=xcc: macOS gives a program none of its first 4 GiB|-DXSPE_TOOLS_CC=cc takes" ${kitcc_check})
add_test(NAME kit_cc_taken_macos
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|-DXSPE_BUILD_XCC=ON|-DPROCESSOR=arm64|-DXSPE_PLATFORM=unix|-DFOR_MACOS=1|-DCOMPILER=/usr/bin/cc" ${kitcc_check})
add_test(NAME kit_cc_format_elf
    COMMAND ${CMAKE_COMMAND} -DXSPE_PLATFORM=unix -DFOR_MACOS=0 -DWIN32=0 -DCHECK_OBJ_FORMAT=elf -P ${PROJECT_SOURCE_DIR}/cmake/kitcc.cmake)
add_test(NAME kit_cc_format_coff
    COMMAND ${CMAKE_COMMAND} -DXSPE_PLATFORM=win32 -DFOR_MACOS=0 -DWIN32=1 -DCHECK_OBJ_FORMAT=coff -P ${PROJECT_SOURCE_DIR}/cmake/kitcc.cmake)
add_test(NAME kit_cc_format_macho
    COMMAND ${CMAKE_COMMAND} -DXSPE_PLATFORM=unix -DFOR_MACOS=1 -DWIN32=0 -DCHECK_OBJ_FORMAT=macho -P ${PROJECT_SOURCE_DIR}/cmake/kitcc.cmake)
# K1: xspe_kit_cc_hosts_check refuses hosts requiring the system C library with standalone CMAKE_C_COMPILER_ID=XCC,
# accepts self-contained / raw hosts, and allows hybrid XSPE_KIT_CC=xcc + host cc linker builds (as kit_twin does)
# to link against system C libraries.
set(kitcc_raw "-DCHECK_HOSTS=1|-DXSPE_GPU=sw|-DXSPE_AUDIO_HOST=tinyalsa|-DXSPE_WINDOW_HOST=x11_raw|-DXSPE_INPUT_HOST=evdev|-DXSPE_MEDIA_HOST=none")
# a kit for another CPU than the machine's that builds is not cbcaot's: the IA-32 one on x86-64
foreach(kitcc_h "x86_64|i386|writes for x86 on this machine" "aarch64|x86|writes for a64 on this machine")
    string(REPLACE "|" ";" kitcc_h "${kitcc_h}")
    list(GET kitcc_h 0 kitcc_p)
    list(GET kitcc_h 1 kitcc_k)
    list(GET kitcc_h 2 kitcc_w)
    add_test(NAME kit_cc_host_${kitcc_p}_${kitcc_k}
        COMMAND ${CMAKE_COMMAND} -DXSPE_KIT_CC=xcc -DXSPE_BUILD_XCC=ON -DPROCESSOR=${kitcc_p} -DXSPE_PLATFORM=unix -DKIT_HOST=${kitcc_k}
            -DCOMPILER=cc -P ${PROJECT_SOURCE_DIR}/cmake/kitcc.cmake)
    set_tests_properties(kit_cc_host_${kitcc_p}_${kitcc_k} PROPERTIES PASS_REGULAR_EXPRESSION "${kitcc_w}")
endforeach()
foreach(kitcc_d "Clang|xcc" "GNU|xcc" "MSVC|xcc" "XCC|cc")
    string(REPLACE "|" ";" kitcc_d "${kitcc_d}")
    list(GET kitcc_d 0 kitcc_id)
    list(GET kitcc_d 1 kitcc_is)
    string(TOLOWER ${kitcc_id} kitcc_n)
    add_test(NAME kit_cc_default_${kitcc_n}
        COMMAND ${CMAKE_COMMAND} -DCOMPILER_ID=${kitcc_id} -DCHECK_DEFAULT=${kitcc_is} -P ${PROJECT_SOURCE_DIR}/cmake/kitcc.cmake)
endforeach()
add_test(NAME kit_cc_hosts_raw_ok
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|${kitcc_raw}" ${kitcc_check})
add_test(NAME kit_cc_hosts_xcc_id_raw_ok
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=cc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DXSPE_GPU=amdgpu|-DXSPE_AUDIO_HOST=oss|-DXSPE_WINDOW_HOST=x11_raw|-DXSPE_INPUT_HOST=none|-DXSPE_MEDIA_HOST=i915" ${kitcc_check})
add_test(NAME kit_cc_hosts_cc_syslib_ok
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=cc|-DCOMPILER_ID=Clang|-DCHECK_HOSTS=1|-DXSPE_GPU=vk|-DXSPE_AUDIO_HOST=pipewire|-DXSPE_WINDOW_HOST=x11_xcb|-DXSPE_INPUT_HOST=x11_xinput|-DXSPE_MEDIA_HOST=ffmpeg" ${kitcc_check})
add_test(NAME kit_cc_hosts_xcc_hybrid_syslib_ok
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|-DCOMPILER_ID=Clang|-DCHECK_HOSTS=1|-DXSPE_GPU=vk|-DXSPE_AUDIO_HOST=pipewire|-DXSPE_WINDOW_HOST=x11_xcb|-DXSPE_INPUT_HOST=x11_xinput|-DXSPE_MEDIA_HOST=ffmpeg" ${kitcc_check})
add_test(NAME kit_cc_hosts_refuse_vk
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DXSPE_GPU=vk|-DXSPE_AUDIO_HOST=none|-DXSPE_WINDOW_HOST=none|-DXSPE_INPUT_HOST=none|-DXSPE_MEDIA_HOST=none"
        "-DEXPECT=CMAKE_C_COMPILER_ID=XCC cannot link host back ends|XSPE_GPU=vk needs the system Vulkan/ROCm loader" ${kitcc_check})
add_test(NAME kit_cc_hosts_shared_vk_ok
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DXSPE_XCC_IMPORTS=ON|-DXSPE_GPU=vk|-DXSPE_AUDIO_HOST=none|-DXSPE_WINDOW_HOST=none|-DXSPE_INPUT_HOST=none|-DXSPE_MEDIA_HOST=none" ${kitcc_check})
add_test(NAME kit_cc_hosts_shared_refuse_rocm
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DXSPE_XCC_IMPORTS=ON|-DXSPE_GPU=vk-rocm|-DXSPE_AUDIO_HOST=none|-DXSPE_WINDOW_HOST=none|-DXSPE_INPUT_HOST=none|-DXSPE_MEDIA_HOST=none"
        "-DEXPECT=XSPE_GPU=vk-rocm needs the system Vulkan/ROCm loader" ${kitcc_check})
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
add_test(NAME kit_cc_hosts_xcc_win_ok
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=cc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DWIN32=1|-DXSPE_GPU=dx12|-DXSPE_AUDIO_HOST=wasapi|-DXSPE_WINDOW_HOST=win_raw|-DXSPE_INPUT_HOST=rawinput_hid_xinput|-DXSPE_MEDIA_HOST=lisp" ${kitcc_check})
add_test(NAME kit_cc_hosts_xcc_win_sw_ok
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=cc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DWIN32=1|-DXSPE_GPU=sw|-DXSPE_AUDIO_HOST=ks_raw|-DXSPE_WINDOW_HOST=win_gdi|-DXSPE_INPUT_HOST=none|-DXSPE_MEDIA_HOST=none" ${kitcc_check})
add_test(NAME kit_cc_hosts_xcc_win_refuse_external
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=cc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DWIN32=1|-DXSPE_GPU=vk|-DXSPE_AUDIO_HOST=sdl3|-DXSPE_WINDOW_HOST=sdl3|-DXSPE_INPUT_HOST=sdl3|-DXSPE_MEDIA_HOST=ffmpeg"
        "-DEXPECT=CMAKE_C_COMPILER_ID=XCC cannot link|XSPE_GPU=vk|dx12|XSPE_AUDIO_HOST=sdl3|wasapi|XSPE_WINDOW_HOST=sdl3|win_raw|XSPE_INPUT_HOST=sdl3|rawinput_hid_xinput|XSPE_MEDIA_HOST=ffmpeg|lisp" ${kitcc_check})
add_test(NAME kit_cc_hosts_refuse_xcc_compiler_id
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=cc|-DCOMPILER_ID=XCC|-DCHECK_HOSTS=1|-DXSPE_GPU=vk-rocm|-DXSPE_AUDIO_HOST=pulse|-DXSPE_WINDOW_HOST=x11_xlib|-DXSPE_INPUT_HOST=x11_core|-DXSPE_MEDIA_HOST=ffmpeg"
        "-DEXPECT=CMAKE_C_COMPILER_ID=XCC cannot link|XSPE_GPU=vk-rocm|XSPE_AUDIO_HOST=pulse|XSPE_WINDOW_HOST=x11_xlib|XSPE_INPUT_HOST=x11_core|XSPE_MEDIA_HOST=ffmpeg" ${kitcc_check})
# the ctil every step of this tree runs is XSPE_TOOLS_CC's (xcc itself is lowered from Lisp by ctil2)
set(toolscc_tools $<TARGET_FILE:ctil> $<TARGET_FILE:ctil_moved>)
if(CMAKE_NM)
    add_test(NAME tools_cc_built COMMAND ${CMAKE_COMMAND} -DNM=${CMAKE_NM} -DCC=${XSPE_TOOLS_CC}
        "-DTOOLS=${toolscc_tools}" -P ${CMAKE_CURRENT_LIST_DIR}/toolscc_built.cmake)
endif()
# regression: Win32-only headers (<io.h>, <process.h>, <windows.h>) in tools/btil/src and tools/ctil/c must be guarded with !defined(__xspe_cc__)
# and gpudisp.c must guard Vulkan/DRM/proc-lock blocks with !defined(__xspe_cc__)
if(TARGET xcc)
    add_test(NAME tools_cc_win32_pool_xcc
        COMMAND $<TARGET_FILE:xcc> --bitcode -o ${CMAKE_CURRENT_BINARY_DIR}/tools_cc_win32_pool.img
            -DCTIL_NO_POOL -DCTIL_NO_GPU -D_WIN32=1
            -I${PROJECT_SOURCE_DIR}/tools/btil/src -I${PROJECT_SOURCE_DIR}/tools/ctil/c -I${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
            ${PROJECT_SOURCE_DIR}/tools/ctil/c/pool.c)
    # builtin.c alone, not linked: its clock is Windows' own but under xcc, whose libc has clock_gettime
    add_test(NAME tools_cc_win32_builtin_xcc
        COMMAND $<TARGET_FILE:xcc> --syslib -c -o ${CMAKE_CURRENT_BINARY_DIR}/tools_cc_win32_builtin.o
            -DCTIL_NO_POOL -DCTIL_NO_GPU -D_WIN32=1
            -I${PROJECT_SOURCE_DIR}/tools/btil/src -I${PROJECT_SOURCE_DIR}/tools/ctil/c -I${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
            ${PROJECT_SOURCE_DIR}/tools/btil/src/builtin.c)
    add_test(NAME tools_cc_gpudisp_xcc
        COMMAND $<TARGET_FILE:xcc> --syslib -c -o ${CMAKE_CURRENT_BINARY_DIR}/tools_cc_gpudisp.o
            -DCTIL_HAVE_VULKAN_H=1 -D__linux__=1 -D__unix__=1
            -I${PROJECT_SOURCE_DIR}/tools/btil/src -I${PROJECT_SOURCE_DIR}/tools/ctil/c -I${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
            -I${PROJECT_SOURCE_DIR}/tools/ctil/resolute/vulkan
            ${PROJECT_SOURCE_DIR}/tools/ctil/c/gpudisp.c)
endif()
